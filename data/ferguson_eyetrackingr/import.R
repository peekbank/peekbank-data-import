## 1. Initial Setup
library(here)

source(here("helper_functions", "idless_import.R"))
source(here("helper_functions", "common.R"))
dataset_name <- "ferguson_eyetrackingr"
data_path <- init(dataset_name)

# target and distractor of each trial, manually transferred from ancat-aoi.txt
trial_stim <- tibble(
  trial = c(
    "FamiliarBottle", "FamiliarDog", "FamiliarHorse",
    "FamiliarSpoon", "FamiliarBird", "FamiliarCow"
  ),
  target_image = c("bottle", "dog", "horse", "spoon", "bird", "cow"),
  target_animacy = c(F, T, T, F, T, T),
  distractor_image = c("rabbit", "television", "car", "mouse", "shoe", "chair"),
  target_side = c("left", "right", "right", "left", "right", "left")
)

raw_data <- read.csv(here(data_path, "ferguson_eyetrackingr.csv"))

## 2. Creating the wide.table

# raw data does not include x/y locations, just AOI hits
# (the AOI regions themselves are in ancat-aoi.txt)
wide.table <- raw_data %>%
  # ignore the Preview window since
  # it doesn't even have the targets for much of the time
  filter(Subphase %in% c("Test", "Word Onset")) %>%
  left_join(trial_stim, by = join_by(Trial == trial)) %>%
  mutate(
    subject_id = ParticipantName,
    sex = Sex,
    native_language = "eng",
    age = Age,
    age_units = "months",
    t = TimeFromTrialOnset - 15500, # point of disambiguation
    aoi = case_when( # convert based on whether the target was animate
      target_animacy & AOI == "Inanimate" ~ "distractor",
      target_animacy & AOI == "Animate" ~ "target",
      (!target_animacy) & AOI == "Inanimate" ~ "target",
      (!target_animacy) & AOI == "Animate" ~ "distractor",
      AOI == "" ~ "missing", # see README
      AOI == "TrackLoss" ~ "missing",
      TRUE ~ "ERROR"
    ),
    full_phrase = paste0("Where is the ", target_image, "?"),
    full_phrase_language = "eng",
    point_of_disambiguation = 0, # since we already subtracted off the start time
    condition = "familiar", # we only have the 6 familiar trials
    vanilla_trial = FALSE, # double onset with the phases makes this non vanilla
    excluded = FALSE,
    exclusion_reason = NA,
    session_num = 1,
    sample_rate = 60, # Hz
    tracker = "Tobii T60XL", # from paper
    coding_method = "preprocessed eyetracking",
    target_stimulus_label_original = target_image,
    target_stimulus_label_english = target_image,
    target_stimulus_novelty = "familiar",
    target_stimulus_image_path = NA,
    target_image_description = target_image, # include animate / inanimate distinction?
    target_image_description_source = "experiment documentation",
    distractor_stimulus_label_original = distractor_image,
    distractor_stimulus_label_english = distractor_image,
    distractor_stimulus_novelty = "familiar",
    distractor_stimulus_image_path = NA,
    distractor_image_description = distractor_image,
    distractor_image_description_source = "experiment documentation",
    # monitor size from the tobii eyetracking documentation, see README
    monitor_size_x = 1920,
    monitor_size_y = 1080,
    trial_index = TrialNum,
    trial_name = Trial,
    target_stimulus_name = target_image,
    distractor_stimulus_name = distractor_image
  ) %>%
  arrange(subject_id, trial_index, t)

## 3. Digest the wide.table

dataset_list <- digest.dataset(
  dataset_name = dataset_name,
  lab_dataset_id = NA,
  cite = "Ferguson, B., Graf, E., & Waxman, S. R. (2014). Infants use known verbs to learn novel nouns: Evidence from 15- and 19-month-olds. Cognition, 131(1), 139-146.",
  shortcite = "Ferguson, Graf, & Waxman (2014)",
  wide.table = wide.table,
  rezero = FALSE,
  normalize = FALSE,
  resample = TRUE
)

## 4. Aux Data

cdi_data <- wide.table %>%
  distinct(subject_id, age, rawscore = MCDI_Total) %>%
  mutate(
    # MacArthur Short Form Vocabulary Checklist: Level II (Form A)
    instrument_type = "wsshort",
    short_form_version = "A",
    language = "English (American)",
    measure = "prod",
    percentile = NA
  )

dataset_list[["subjects"]] <- dataset_list[["subjects"]] %>%
  digest.subject_aux_data(cdi = cdi_data)

## 5. Write and Validate the Data

write_and_validate_list(dataset_list, cdi_expected = TRUE, upload = FALSE)
