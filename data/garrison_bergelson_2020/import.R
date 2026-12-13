# Import script for peekbank
# Garrison et al. (2020), Infancy raw data
# https://doi.org/10.1111/infa.12333
# Mike Frank 12/8/202

library(tidyverse)
library(here)

source(here("helper_functions", "common.R"))
source(here("helper_functions", "idless_import.R")) # needed for cdi imports
dataset_name <- "garrison_bergelson_2020"
data_path <- init(dataset_name)

# this is their end of processing with excluded trials tagged but present
d_low <- readRDS(here(data_path, "eyetracking/yoursmy_test_taglowdata.Rds"))

# Uncomment to get report on magnitude of duplicate timestamps:
#duplicates <- report_duplicate_timepoints(d_low, time_col = "Time",
#  trial_cols = c("SubjectNumber", "Trial"),
#  xy_cols = c("CURRENT_FIX_X", "CURRENT_FIX_Y"), aoi_col = "gaze")
#
## every point where time goes backwards within a trial (overlapping fixation segments)
#overlap_context <- if (!is.null(duplicates)) {
#  d_low %>%
#    group_by(SubjectNumber, Trial) %>%
#    mutate(row = row_number(), t_diff = Time - lag(Time)) %>%
#    filter(any(t_diff < 0, na.rm = TRUE)) %>%
#    filter(row >= max(1, which(t_diff < 0) - 2) & row <= which(t_diff < 0) + 2) %>%
#    ungroup() %>%
#    select(SubjectNumber, Trial, row, Time, CURRENT_FIX_X, CURRENT_FIX_Y, gaze)
#}

# as the raw data has some overlapping fixation segments with duplicate timestamps per trial,
# we keep the first row per timepoint to ensure increasing t for resampling
d_low <- d_low %>%
  group_by(SubjectNumber, Trial) %>%
  arrange(Time) %>%
  distinct(Time, .keep_all = TRUE) %>%
  ungroup()

################## TABLE SETUP ##################

### 1. DATASET TABLE
dataset <- tibble(
  dataset_id = 0,
  lab_dataset_id = "yoursmy",
  dataset_name = "garrison_bergelson_2020",
  shortcite = "Garrison et al. (2020)",
  cite = "Garrison, H., Baudet, G., Breitfeld, E., Aberman, A., & Bergelson, E. (2020). Familiarity plays a small role in noun comprehension at 12–18 months. Infancy, 25(4), 458–477.",
  dataset_aux_data = NA
)

dataset <- digest.dataset_aux_data(dataset, cdi_item_map = list(eng = c(
  doggy = "dog",
  ducky = "duck",
  dolly = "doll",
  kittycat = "kitty",
  teddy = "teddybear",
  diapey = "diaper",
  shoes = "shoe",
  socks = "sock",
  blocks = "block",
  highchair = "high chair",
  phone = "telephone",
  bike = "bicycle",
  slide = "slide (object)",
  fish = "fish (animal)",
  water = "water (beverage)"
  # baba = "bottle",
  # garbage = "trash",
  # sippy = "cup",
  # sippycup = "cup",
  # waterbottle = "bottle",
  # sunglasses = "glasses"
)))

### 2. SUBJECTS TABLE
demographics <- read_csv(here(data_path, "yoursmy_ages.csv")) %>%
  left_join(read_csv(here(data_path, "yoursmy_demo_public.csv")) %>%
    rename(SubjectNumber = Name) %>%
    mutate(SubjectNumber = str_to_lower(SubjectNumber)))

raw_cdi_data <- read_csv(here(data_path, "yoursmy_CDI_data_b_clean.csv")) %>%
  mutate(subject_id = paste0("y", str_pad(subject_id, 2, pad = "0")))

cdi_totals <- raw_cdi_data %>%
  select(subject_id, age, comp = `Words Understood`, prod = `Words Produced`) %>%
  pivot_longer(c(comp, prod), names_to = "measure", values_to = "rawscore") %>%
  mutate(instrument_type = "wg", language = "English (American)", percentile = NA)

cdi_items <- raw_cdi_data %>%
  select(subject_id, age, `baa baa`:some) %>%
  pivot_longer(-c(subject_id, age), names_to = "item", values_to = "answer") %>%
  # Three deviations between the used Web-CDI form and Wordbank
  mutate(item = replace_values(
    item,
    "toy" ~ "toy (object)",
    "dress" ~ "dress (object)",
    "telephone/cellphone*" ~ "telephone"
  )) %>%
  code_cdi_answers(
    # "produces" is Web-CDI's "understands and says"
    coding = tribble(
      ~answer,       ~understands, ~produces,
      "understands", TRUE,         FALSE,
      "produces",    TRUE,         TRUE,
      NA,            FALSE,        FALSE
    ),
    instrument_type = "wg",
    language = "English (American)",
    wordbank_version = "v3.4"
  )

subjects <- demographics %>%
  select(SubjectNumber, Sex) %>%
  mutate(
    subject_id = 0:(n() - 1),
    native_language = "eng",
    Sex = ifelse(Sex == "M", "male", "female"),
    subject_aux_data = NA # added further down
  ) %>%
  rename(
    lab_subject_id = SubjectNumber,
    sex = Sex
  ) %>%
  digest.subject_aux_data(cdi = cdi_totals, cdi_items = cdi_items)

### 3. STIMULI TABLE
stimuli_prep <- d_low %>%
  select(TargetImage, DistractorImage) %>%
  pivot_longer(cols = c(TargetImage, DistractorImage), names_to = "type", values_to = "image") %>%
  distinct() |> 
  mutate(
    original_stimulus_label = str_replace(image,".jpg","") |> str_replace_all("[^a-zA-z]",""),
    english_stimulus_label = original_stimulus_label,
    stimulus_novelty = "familiar",
    lab_stimulus_id = image,
    stimulus_image_path = str_c("images/",image),
    # this specific stimulus is missing from the provided images
    stimulus_image_path = ifelse(stimulus_image_path == "images/shoe2.jpg", NA, stimulus_image_path),
    image_description = original_stimulus_label,
    image_description_source = "image path",
    dataset_id = 0
  ) %>%
  ungroup()  

#stimuli_unique <- stimuli_prep |> select(english_stimulus_label) |> unique()

# kids were given their-name-for-it names, here we attempt to partially group same-objects
relabel_generic <- function(stimuli){
  case_when(
    stimuli=="baba" ~ "bottle", 
    stimuli=="bath" ~ "bathtub",
    stimuli=="doggy" ~ "dog",
    stimuli=="kittycat" ~ "cat",
    stimuli=="bed" ~ "crib",
    stimuli=="diapey" ~ "diaper",
    stimuli=="dolly" ~ "doll",
    stimuli=="ducky" ~ "duck",
    stimuli=="kitty" ~ "cat",
    stimuli=="paci" ~ "pacifier",
    stimuli=="puppy" ~ "dog",
    stimuli=="block" ~ "blocks",
    stimuli=="sippy" ~ "sippycup",
    stimuli=="sunglasses"~ "glasses",
    stimuli=="shoe" ~ "shoes",
    stimuli=="sock" ~ "socks",
    stimuli=="teddy" ~ "teddybear",
    stimuli=="waterbottle" ~ "water",
    stimuli=="wubby" ~ "pacifier",
    T ~ stimuli)
}

stimuli <- stimuli_prep |> 
  select(
    original_stimulus_label, english_stimulus_label, stimulus_novelty,
    stimulus_image_path, lab_stimulus_id, dataset_id, image_description, image_description_source
  ) %>%
  distinct() %>%
  rowwise() |> 
  mutate(image_description=relabel_generic(english_stimulus_label)) |>
  ungroup() %>% 
  mutate(
    stimulus_id = 0:(n() - 1),
    stimulus_aux_data = NA
  )

#stimuli |> select(image_description) |> unique() |> View()

### 4. ADMINISTRATIONS TABLE

administrations <- demographics %>%
  mutate(
    administration_id = 0:(n() - 1),
    subject_id = 0:(n() - 1),
    dataset_id = 0,
    age = Age_Mo,
    lab_age = Age_Mo,
    lab_age_units = "months",
    monitor_size_x = 1280,
    monitor_size_y = 1024,
    sample_rate = 500,
    tracker = "Eyelink 1000+",
    coding_method = "eyetracking",
    administration_aux_data = NA
  ) %>%
  select(
    administration_id, dataset_id, subject_id, age, lab_age, lab_age_units,
    monitor_size_x, monitor_size_y, sample_rate, tracker, coding_method, administration_aux_data
  )

### 4.5 TRIAL TABLE PREP
trial_table <- d_low %>%
  select(
    AudioTarget,
    condition = TrialType,
    target_side = TargetSide,
    target_image_full = TargetImage,
    distractor_image_full = DistractorImage,
    point_of_disambiguation = TargetOnset,
    trial_order = Trial,
    lab_subject_id = SubjectNumber,
    lowdata_short
  ) %>%
  distinct() %>%
  ungroup() %>%
  separate(AudioTarget,
    into = c("full_phrase", "original_stimulus_label"),
    sep = "[_\\.]"
  ) %>%
  mutate(
    full_phrase = case_when(
      full_phrase == "can" ~ "Can you find the X?",
      full_phrase == "do" ~ "Do you see the X?",
      full_phrase == "look" ~ "Look at the X!",
      full_phrase == "where" ~ "Where is the X?"
    ),
    # the audio file names the word ("pacifier"), the image file not always ("paci3.jpg")
    full_phrase = str_replace(full_phrase, "X", original_stimulus_label),
    target_image = str_replace(target_image_full, "[0-9]*\\.jpg", ""),
    distractor_image = str_replace(distractor_image_full, "[0-9]*\\.jpg", "")
  ) %>%
  group_by(target_image, target_side, distractor_image, condition, point_of_disambiguation) %>%
  mutate(trial_type_id = cur_group_id() - 1) %>%
  ungroup()

### 5. TRIAL TYPES TABLE
trial_types <- trial_table %>%
  mutate(target_side = ifelse(target_side == "L", "left", "right")) %>%
  left_join(stimuli %>% # join in target IDs
    select(stimulus_id, lab_stimulus_id) %>%
    rename(target_image_full = lab_stimulus_id)) %>%
  rename(target_id = stimulus_id) %>%
  left_join(stimuli %>% # join in distractor IDs
    select(stimulus_id, lab_stimulus_id) %>%
    rename(distractor_image_full = lab_stimulus_id)) %>%
  rename(distractor_id = stimulus_id) |>
  select(
    trial_type_id, full_phrase, point_of_disambiguation,
    target_side, condition, distractor_id, target_id
  ) %>%
  mutate(
    lab_trial_id = NA,
    full_phrase_language = "eng",
    aoi_region_set_id = 0,
    dataset_id = 0,
    vanilla_trial = TRUE,
    trial_type_aux_data = NA
  )

### 6. TRIALS TABLE
trials_pre_exclude <- trial_table %>%
  distinct(trial_order, trial_type_id, lab_subject_id, lowdata_short) %>%
  mutate(
    trial_id = 0:(n() - 1),
    trial_aux_data = NA,
    exclusion_reason = ifelse(lowdata_short | is.na(lowdata_short), 
                              "trial level low data", NA)
  )

child_level_exclude <- trials_pre_exclude |>
  filter(!is.na(exclusion_reason)) |>
  group_by(lab_subject_id) |>
  tally() |>
  filter(n>15) |> pull(lab_subject_id)

trials <- trials_pre_exclude |> 
  mutate(exclusion_reason=case_when(
    !is.na(exclusion_reason)~exclusion_reason,
    lab_subject_id %in% child_level_exclude ~ "too few trials for child",
    T ~ NA
  ),
  excluded=!is.na(exclusion_reason)) |> 
  select(-lab_subject_id, -lowdata_short)

### 7. AOI REGION SETS TABLE
# Screen is 1280x1024, images 500x500 with 50 pixels aoi buffer in each direction, centers at (320, 512) and (960, 512).
aoi_region_sets <- tibble(
  aoi_region_set_id = 0,
  l_x_min = 20,
  l_x_max = 620,
  l_y_min = 212,
  l_y_max = 812,
  r_x_min = 660,
  r_x_max = 1260,
  r_y_min = 212,
  r_y_max = 812
)

### 8. XY TABLE
timepoints <- d_low %>%
  rename(
    x = CURRENT_FIX_X,
    y = CURRENT_FIX_Y,
    aoi = gaze,
    t = Time,
    lab_subject_id = SubjectNumber,
    trial_order = Trial
  ) %>%
  left_join(trial_table) %>%
  left_join(trials) %>%
  left_join(subjects) %>%
  left_join(administrations) %>%
  mutate(point_of_disambiguation = TargetOnset)

xy_timepoints <- timepoints %>%
  select(x, y, t, point_of_disambiguation, administration_id, trial_id) %>%
  # not using the rezeroing function because times are already relative to trial onset
  rename(t_zeroed = t) %>%
  peekbankr::ds.normalize_times() %>%
  peekbankr::ds.resample_times(table_type = "xy_timepoints")

### 9. AOI TIMEPOINTS TABLE
aoi_timepoints <- timepoints %>%
  mutate(!!!as.list(aoi_region_sets %>% select(-aoi_region_set_id))) %>%
  peekbankr::ds.compute_aois() %>%
  select(aoi, t, point_of_disambiguation, administration_id, trial_id) %>%
  # not using the rezeroing function because times are already relative to trial onset
  rename(t_zeroed = t) %>%
  peekbankr::ds.normalize_times() %>%
  peekbankr::ds.resample_times(table_type = "aoi_timepoints")



################## ENTERTAINING PLOT ##################
aoi_timepoints %>%
  left_join(trials) %>%
  left_join(trial_types) %>%
  group_by(t_norm, condition) %>%
  filter(aoi %in% c("target", "distractor")) %>%
  summarise(correct = mean(aoi == "target")) %>%
  ggplot(aes(x = t_norm, y = correct, col = condition)) +
  geom_line() +
  xlim(-3000, 4000) +
  ylim(.4, .75) +
  geom_hline(aes(yintercept = .5), lty = 2) +
  theme_bw()

write_and_validate(
  dataset_name = dataset_name,
  cdi_expected = TRUE,
  dataset,
  subjects,
  stimuli,
  administrations,
  trial_types,
  trials,
  aoi_region_sets,
  xy_timepoints,
  aoi_timepoints,
  upload = F
)
