## 1. Initial Setup
library(here)

source(here("helper_functions", "idless_import.R"))
source(here("helper_functions", "common.R"))
dataset_name <- "mahr_coartic"
data_path <- init(dataset_name)

sample_rate_hertz <- 60
monitor_size_x <- 1920
monitor_size_y <- 1200
point_of_disambiguation <- 1015.93

gaze <- read_csv(here(data_path, "gazes.csv"))
trials <- read_csv(here(data_path, "trials.csv"))
# participants are already filtered out of gaze, so we can filter them here - Jess 8/19/2022
subjects <- read_csv(here(data_path, "subj.csv")) %>%
  filter(is.na(Exclude))

find_phrase_part <- function(file_part) {
  case_when(
    file_part == "Whe" ~ "Where's ",
    file_part == "See" ~ "See ",
    file_part == "Fin" ~ "Find ",
    file_part == "the" ~ "the ",
    file_part %in% c("hi", "lo", "faci", "neut", "B", "V", "D") ~ "",
    TRUE ~ tolower(file_part)
  )
}

find_full_phrase <- function(file_name) {
  phrase_parts <- unlist(lapply(str_split(file_name, "_")[[1]], find_phrase_part))
  new_phrase <- paste(phrase_parts, collapse = "")

  # Add question mark or exclamation mark based on whether it's a question
  if (startsWith(new_phrase, "Where's ")) {
    paste0(new_phrase, "?")
  } else {
    paste0(new_phrase, "!")
  }
}

# image files are named like book3, the label drops the trailing number
stimulus_label <- function(lab_stimulus_id) gsub(".{0,1}$", "", lab_stimulus_id)
stimulus_image_path <- function(lab_stimulus_id) {
  paste0("/stimuli/images/", toupper(substring(lab_stimulus_id, 1, 1)), tolower(substring(lab_stimulus_id, 2)), ".jpg")
}

trials <- trials %>%
  # get trial order after block randomization
  arrange(Subj, BlockOrder, TrialNo) %>%
  mutate(trial_index = row_number(), .by = Subj) %>%
  mutate(
    target_side = ifelse(TargetImage == "ImageL", "left", "right"),
    target = ifelse(TargetImage == "ImageL", ImageL, ImageR),
    distractor = ifelse(DistractorImage == "ImageL", ImageL, ImageR),
    full_phrase = sapply(Audio, find_full_phrase)
  )

## 2. Creating the wide.table

wide.table <- gaze %>%
  left_join(trials, by = join_by(Subj, Block, TrialNo)) %>%
  left_join(subjects, by = join_by(Subj)) %>%
  mutate(
    subject_id = Subj,
    sex = "unspecified",
    native_language = "eng",
    age = Age,
    age_units = "months",
    t = Time,
    full_phrase_language = "eng",
    point_of_disambiguation = point_of_disambiguation,
    condition = StimType,
    vanilla_trial = TRUE,
    excluded = FALSE,
    exclusion_reason = NA,
    session_num = 1,
    sample_rate = sample_rate_hertz,
    tracker = "Tobii",
    coding_method = "eyetracking",
    target_stimulus_label_original = stimulus_label(target),
    target_stimulus_label_english = str_replace(target_stimulus_label_original, "_", ""),
    target_stimulus_novelty = "familiar",
    target_stimulus_image_path = stimulus_image_path(target),
    target_image_description = target_stimulus_label_english,
    target_image_description_source = "experiment documentation",
    distractor_stimulus_label_original = stimulus_label(distractor),
    distractor_stimulus_label_english = str_replace(distractor_stimulus_label_original, "_", ""),
    distractor_stimulus_novelty = "familiar",
    distractor_stimulus_image_path = stimulus_image_path(distractor),
    distractor_image_description = distractor_stimulus_label_english,
    distractor_image_description_source = "experiment documentation",
    l_x_max = 700, l_x_min = 100,
    l_y_max = 900, l_y_min = 300,
    r_x_max = 1820, r_x_min = 1220,
    r_y_max = 900, r_y_min = 300,
    x = XMean * monitor_size_x,
    y = YMean * monitor_size_y,
    monitor_size_x = monitor_size_x,
    monitor_size_y = monitor_size_y,
    trial_name = paste(condition, target, distractor, target_side, sep = "-"),
    target_stimulus_name = target,
    distractor_stimulus_name = distractor
  )

## 3. Digest the wide.table

dataset_list <- digest.dataset(
  dataset_name = dataset_name,
  lab_dataset_id = NA,
  cite = "Mahr, T., McMillan, B. T. M., Saffran, J. R., Ellis Weismer, S., & Edwards, J. (2015). Anticipatory coarticulation facilitates word recognition in toddlers. Cognition, 142, 345-350.",
  shortcite = "Mahr et al. (2015)",
  wide.table = wide.table,
  rezero = TRUE,
  normalize = TRUE,
  resample = TRUE
)

## 4. Aux Data

cdi_data <- subjects %>%
  transmute(
    subject_id = Subj,
    instrument_type = "wsshort",
    measure = "prod",
    rawscore = CDI,
    age = Age,
    language = "English (American)",
    percentile = NA
  )

dataset_list[["subjects"]] <- dataset_list[["subjects"]] %>%
  digest.subject_aux_data(cdi = cdi_data)

## 5. Write and Validate the Data

write_and_validate_list(dataset_list, cdi_expected = TRUE, upload = FALSE)
