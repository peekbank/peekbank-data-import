library(tidyverse)
library(here)
library(janitor)
source(here("helper_functions", "idless_import.R"))
source(here("helper_functions", "common.R"))
dataset_name <- "yoon_simpimp_2015"
data_path <- init(dataset_name)


eyetracking_path <- here(data_path, "eyetracking")

# SMI sample files: gaze is the mean of both eyes' POR (or the one tracked eye), in the tracker's
# coordinates, and every sample belongs to the stimulus whose message came last before it
read_smi <- function(file) {
  d <- read_tsv(file, comment = "##", col_types = cols(.default = "c")) |> clean_names()
  samples <- d |>
    filter(type == "SMP") |>
    mutate(
      across(c(time, contains("_por_")), as.numeric),
      # (0, 0) is this tracker's no-data code for an eye, not a gaze position - see the README
      l_lost = l_por_x_px == 0 & l_por_y_px == 0,
      r_lost = r_por_x_px == 0 & r_por_y_px == 0,
      across(starts_with("l_por_"), ~ if_else(l_lost, NA, .x)),
      across(starts_with("r_por_"), ~ if_else(r_lost, NA, .x))
    ) |>
    transmute(
      t = time / 1000,
      x = coalesce((l_por_x_px + r_por_x_px) / 2, l_por_x_px, r_por_x_px),
      y = coalesce((l_por_y_px + r_por_y_px) / 2, l_por_y_px, r_por_y_px)
    )
  # the message text sits in the fourth column, whatever that column is named
  messages <- d |>
    filter(type == "MSG") |>
    transmute(
      stimulus_onset = as.numeric(time) / 1000,
      stimulus = .data[[names(d)[4]]] |> str_remove("# Message: ") |> str_remove("\\.jpg")
    )
  samples |>
    left_join(messages, by = join_by(closest(t > stimulus_onset))) |>
    filter(!is.na(stimulus), !str_detect(stimulus, "\\.avi"), stimulus != "blank") |>
    mutate(subid = basename(file))
}

gaze_data <- list.files(here(eyetracking_path, c("old_data", "new_data")), full.names = TRUE) |>
  map(read_smi) |>
  bind_rows()

exclusion_data <- read_csv(here(eyetracking_path, "simpimp_et_log.csv")) |> clean_names() |>
  filter(!age %in% "adult") |>
  # the log has the wrong list for these two children; their files and stimuli are L2
  mutate(subid = recode(subid, "140628-07-L1.txt" = "140628-07-L2.txt", "140702-13-L1.txt" = "140702-13-L2.txt"))

order_data <- read_csv(here(eyetracking_path, "simpimp_et_order.csv"))|> clean_names()

stimulus_mapping <- read_csv(here(data_path, "stimuli_mapping.csv")) |> clean_names()


combined_data <- gaze_data |>
  inner_join(exclusion_data, by = "subid")

if (nrow(combined_data) == 0) {
  stop("Exclusion data join produced zero rows - check that subid columns match")
}

# add trial index based on change in stimulus
combined_data_index <- combined_data |>
  group_by(subid) |>
  mutate(
    change = stimulus != lag(stimulus, default = first(stimulus)), # Identify changes
    trial_index = cumsum(change) # Create a running index
  ) |>
  ungroup() |>
  select(-change) |>
  inner_join(order_data, by = "stimulus")

if (any(is.na(combined_data_index$trial_type))) {
  stop("Order data join failed - some trials lack trial_type (unmatched stimuli)")
}

# prep stimulus stuff

stimulus <- stimulus_mapping |> 
  mutate(source=str_sub(stimulus, 9, 14),
         left_image=str_c(source,"_left.png"),
         right_image=str_c(source,"_right.png"),
         target_stimulus_image_path=ifelse(target_pos=="R",
                                 str_c("stimuli/",right_image),
                                 str_c("stimuli/", left_image)),
         distractor_stimulus_image_path=ifelse(dist_pos=="R",
                                     str_c("stimuli/",right_image),
                                     str_c("stimuli/", left_image)),
         # exlude 2 missing images from the path column
         target_stimulus_image_path = ifelse(target_stimulus_image_path %in% c("stimuli/L2.048_left.png", "stimuli/L2.048_right.png"),NA,target_stimulus_image_path),
         distractor_stimulus_image_path = ifelse(distractor_stimulus_image_path %in% c("stimuli/L2.048_left.png", "stimuli/L2.048_right.png"),NA,distractor_stimulus_image_path),
         target_stimulus_label_original=target,
         target_stimulus_label_english=target,
         target_stimulus_novelty="familiar",
         target_image_description=target_image,
         target_image_description_source="Peekbank discretion",
         distractor_stimulus_label_original=case_when(
           str_detect(distractor_image, "-") ~ NA_character_,
           distractor_image == "bike" ~ "bicycle",
           TRUE ~ distractor_image
         ),
         distractor_stimulus_label_english=case_when(
           str_detect(distractor_image, "-") ~ NA_character_,
           distractor_image == "bike" ~ "bicycle",
           TRUE ~ distractor_image
         ),
         distractor_stimulus_novelty="familiar",
         distractor_image_description=distractor_image,
         distractor_image_description_source="Peekbank discretion",
         full_phrase=carrier_phrase) |> select(-order, -stimulus)


draft_data <- combined_data_index |> left_join(stimulus) |> 
  mutate(
    point_of_disambiguation = 1000 * target_onset
  ) |>
  mutate(
    target_side = ifelse(target_pos == "R", "right", "left"),
    condition = case_when(
      trial_type == "cs" ~ "control-single",
      trial_type == "cd" ~ "control-double",
      trial_type == "inf" ~ "inference"
    ),
    vanilla_trial = trial_type=="cs", # cs trials are vanilla, others are not
    excluded = keep_drop == "drop",
    exclusion_reason = ifelse(keep_drop == "drop", "unspecified participant level exclusion", NA)
  ) |>
  mutate(
    age_units = "years",
    age = as.numeric(age),
    #full_phrase = NA,
    native_language = "eng",
    full_phrase_language = "eng",
    session_num = 0,
    sample_rate = NA,
    tracker = NA,
    coding_method = "eyetracking",
  ) |>
  select(
    subject_id = subid,
    sex = sex,
    native_language,
    age = age,
    age_units,
    t,
    full_phrase,
    full_phrase_language,
    point_of_disambiguation,
    target_side,
    condition,
    vanilla_trial,
    excluded,
    exclusion_reason,
    session_num,
    sample_rate,
    tracker,
    coding_method,
    target_stimulus_label_original,
    target_stimulus_label_english,
    target_stimulus_novelty,
    target_stimulus_image_path,
    target_image_description,
    target_image_description_source,
    distractor_stimulus_label_original,
    distractor_stimulus_label_english,
    distractor_stimulus_novelty,
    distractor_stimulus_image_path,
    distractor_image_description,
    distractor_image_description_source,
    x,
    y,
    stimulus,
    expt,
    trial_index
  ) %>%
  mutate(
    l_x_max = 840,
    l_x_min = 0,
    l_y_max = 1000,
    l_y_min = 250,
    r_x_max = 1680,
    r_x_min = 840,
    r_y_max = 1000,
    r_y_min = 250,
    x = x,
    y = y,
    monitor_size_x = 1680,
    monitor_size_y = 1050,
    # if two subsequent trials can have the same stimuli combination,
    # use this to indicate the trial order within an administration
    # trial_index = NA,
    # lab specific name for trials
    trial_name = NA,
    # lab specific names for stimuli
    target_stimulus_name = NA,
    distractor_stimulus_name = NA
  )

wide.table <- draft_data |>
  select(-stimulus, -expt)

dataset_list <- digest.dataset(
  dataset_name = dataset_name,
  lab_dataset_id = NA,
  cite = "Yoon, E. J., Wu, Y. C., Frank, M. C. (2015). Children's Online Processing of Ad-Hoc Implicatures. Proceedings of the 37th Annual Conference of the Cognitive Science Society.",
  shortcite = "Yoon & Frank (2015)",
  wide.table = wide.table,
  rezero = T,
  resample = T,
  normalize = T
)

write_and_validate_list(dataset_list, cdi_expected = FALSE, upload = F)
