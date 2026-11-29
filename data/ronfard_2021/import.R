## 1. Initial Setup
library(here)

source(here("helper_functions", "idless_import.R"))
source(here("helper_functions", "common.R"))
dataset_name <- "ronfard_2021"
data_path <- init(dataset_name)

sampling_rate_hz <- 30

d_raw <- read.csv(here(data_path, "LWLdata_Ronfard_Wei_Rowe_04272021.csv"))
d_subjects_raw <- read_csv(here(data_path, "converted_demographics_data.csv"))

# the images are not on OSF, so the description is the label, with birdie showing a bird
image_description <- function(label) ifelse(label == "birdie", "bird", label)

## 2. Creating the wide.table

wide.table <- d_raw %>%
  # remove duplicate timepoints (subject 252, trial 39 has duplicated/conflicting timepoints in raw data)
  # report_duplicate_timepoints() in common.R shows them
  distinct(id, trial_no, time_since_word_onset, .keep_all = TRUE) %>%
  mutate(
    # add distractor info and rename entries for some columns to match Peekbank codebook
    distractor = case_when(
      target == "baby" ~ "birdie",
      target == "dog" ~ "cat",
      target == "car" ~ "shoe",
      target == "book" ~ "ball",
      target == "birdie" ~ "baby",
      target == "cat" ~ "dog",
      target == "shoe" ~ "car",
      target == "ball" ~ "book"
    ),
    full_phrase = paste0(carrier_phrase, " ", target, ifelse(grepl("where", carrier_phrase), "?", "!")),
    full_phrase = paste0(toupper(substr(full_phrase, 1, 1)), substr(full_phrase, 2, nchar(full_phrase))),
    # info from the authors: "eyegaze" represents our coding; R = looking to the right, L = left, A = away, T = transitioning between the two images.
    # T = other (on-screen, but not on one of the two aois)
    # A = missing
    # otherwise: code based on accuracy
    aoi = case_when(
      eyegaze == "A" ~ "missing",
      eyegaze == "T" ~ "other",
      accuracy == 0 ~ "distractor",
      accuracy == 1 ~ "target"
    ),
    subject_id = id,
    sex = ifelse(female == 1, "female", "male"),
    native_language = "eng",
    age = age_months,
    age_units = "months",
    t = time_since_word_onset, # original data centered at point of disambiguation
    full_phrase_language = "eng",
    point_of_disambiguation = 0,
    # target_side is R/L, which the digest maps to right/left
    condition = NA, # no condition manipulation based on current documentation
    vanilla_trial = TRUE,
    # exclusions happened before the raw data was submitted, see README
    excluded = FALSE,
    exclusion_reason = NA,
    session_num = 1,
    sample_rate = sampling_rate_hz,
    tracker = "video_camera",
    coding_method = "manual gaze coding",
    target_stimulus_label_original = target,
    target_stimulus_label_english = target,
    target_stimulus_novelty = "familiar",
    target_stimulus_image_path = NA,
    target_image_description = image_description(target),
    target_image_description_source = "Peekbank discretion",
    distractor_stimulus_label_original = distractor,
    distractor_stimulus_label_english = distractor,
    distractor_stimulus_novelty = "familiar",
    distractor_stimulus_image_path = NA,
    distractor_image_description = image_description(distractor),
    distractor_image_description_source = "Peekbank discretion",
    trial_index = trial_no,
    target_stimulus_name = target,
    distractor_stimulus_name = distractor
  )

## 3. Digest the wide.table

dataset_list <- digest.dataset(
  dataset_name = dataset_name,
  lab_dataset_id = NA,
  cite = "Ronfard, S., Wei, R., & Rowe, M. L. (2022). Exploring the linguistic, cognitive, and social skills underlying lexical processing efficiency as measured by the looking-while-listening paradigm. Journal of Child Language, 49(2), 302–325.",
  shortcite = "Ronfard, Wei, & Rowe (2022)",
  wide.table = wide.table,
  rezero = FALSE,
  normalize = FALSE,
  resample = TRUE
)

## 4. Aux Data

# the scores were collected on the same date as the eyetracking according to the paper
subject_scores <- d_subjects_raw %>%
  left_join(distinct(d_raw, id, age_months), by = join_by(id))

cdi_data <- subject_scores %>%
  transmute(
    subject_id = id,
    instrument_type = "wsshort",
    measure = "prod",
    rawscore = cditotal,
    percentile = cdipct,
    age = age_months,
    language = "English (American)"
  )

lang_measures <- subject_scores %>%
  filter(!is.na(luitotal)) %>%
  transmute(
    subject_id = id,
    instrument_type = "LUI",
    rawscore = luitotal,
    age = age_months,
    language = "English (American)"
  )

dataset_list[["subjects"]] <- dataset_list[["subjects"]] %>%
  digest.subject_aux_data(cdi = cdi_data, lang_measures = lang_measures)

## 5. Write and Validate the Data

write_and_validate_list(dataset_list, cdi_expected = TRUE, upload = FALSE)
