## 1. Initial Setup
library(here)
library(janitor)

source(here("helper_functions", "idless_import.R"))
source(here("helper_functions", "common.R"))
dataset_name <- "swingley_aslin_2002"
data_path <- init(dataset_name)

sampling_rate_hz <- 30

# read raw icoder files
# looking data
d_raw <- read_delim(here(data_path, "swingley_mon2_peekbank_21mar25.txt"), delim = "\t")
# subject info
subj_raw <- read_delim(here(data_path, "subjdat_mon2_peekbank"), delim = "\t")

# Create clean column headers
d_processed <- d_raw %>%
  clean_names() %>%
  # rename column tracking looking to target during critical window
  # (helps ease column renaming below)
  rename(target_looking_crit = pct36to2)

# Relabel time bins
old_names <- colnames(d_processed)
metadata_names <- old_names[!str_detect(old_names, "tm|t\\d")]
pre_dis_names <- old_names[str_detect(old_names, "tm")]
post_dis_names <- old_names[str_detect(old_names, "t\\d") & !(old_names == "pct36to2")]

pre_dis_names_clean <- pre_dis_names %>%
  str_remove("t") %>%
  str_remove("sec") %>%
  str_replace("m", "-") %>%
  str_replace("_", ".") %>%
  as.numeric() * 1000

post_dis_names_clean <- post_dis_names %>%
  str_remove("t") %>%
  str_replace("_", ".") %>%
  as.numeric() * 1000

colnames(d_processed) <- c(metadata_names, pre_dis_names_clean, post_dis_names_clean)

# data cleanup: filter one unusual trial
## this trial is unusual in a few ways:
## mainly, it is the only instance in which a participant has the same trial number twice (which breaks the pipeline downstream)
## it also has a different order number (7) than the other trials for this participant (should be fixed within participant)
## it also has an odd looking pattern (target only, all 1s)
## decision is to remove this trial given its unusual features and the fact that it causes issues for the pipeline
d_processed <- d_processed %>%
  filter(!(subj == 44 & order == 7 & trial == 8))

d_tidy <- d_processed %>%
  pivot_longer(names_to = "t", cols = `-1000`:`3000`, values_to = "aoi_old") %>%
  mutate(
    t = as.numeric(t),
    aoi = case_when(
      aoi_old == "0" ~ "distractor",
      aoi_old == "1" ~ "target",
      is.na(aoi_old) ~ "missing"
    )
  ) %>%
  left_join(subj_raw, by = join_by(expt, subj)) %>%
  # based on readme, left-right is from participant perspective (consistent with schema)
  mutate(
    target_side = case_when(
      side == "r" ~ "right", # recode one target side inconsistency
      TRUE ~ side
    ),
    target_image = ifelse(target_side == "right", r_image, l_image),
    distractor_image = ifelse(target_side == "right", l_image, r_image),
    target_label = target,
    # ambiguous decision: make the distractor label match distractor image
    distractor_label = distractor_image
  )

## Fix mislabeled targets
## D. Swingley, 3/28, personal communication:
## Order 4 was, at some point, incorrectly coded for which MP variants it held,
## and I managed to fix the overarching label (m-h vs m-e) but did not spot
## that this would leave the wrong spellouts for the individual items.
## [...] It's the spellouts (opal/opple, "target") that are wrong, not the condition label (m-e/m-h, "type")
## --> relabel targets for order 4
d_tidy <- d_tidy %>%
  mutate(target_label = case_when(
    order == 4 & cond == "mp" & targ_wd == "apple" ~ "opple",
    order == 4 & cond == "mp" & targ_wd == "baby" ~ "vaby",
    order == 4 & cond == "mp" & targ_wd == "ball" ~ "gall",
    order == 4 & cond == "mp" & targ_wd == "car" ~ "cur",
    order == 4 & cond == "mp" & targ_wd == "dog" ~ "tog",
    order == 4 & cond == "mp" & targ_wd == "kitty" ~ "pity",
    TRUE ~ target_label
  ))

# one stimulus per label shown as a target; distractors are looked up by their
# label, which is the name of their image
stimuli <- d_tidy %>%
  distinct(target_image, target_label, cond) %>%
  transmute(
    label = target_label,
    # MZ decision point: make mispronounced stimuli "novel" - can revisit this decision if we get more options
    stimulus_novelty = ifelse(cond == "mp", "novel", "familiar"),
    image_description = target_image,
    stimulus_name = paste(cond, target_image, target_label, sep = "_")
  )

## 2. Creating the wide.table

wide.table <- d_tidy %>%
  left_join(rename_with(stimuli, ~ paste0("target_", .x)), by = "target_label") %>%
  left_join(rename_with(stimuli, ~ paste0("distractor_", .x)), by = "distractor_label") %>%
  mutate(
    subject_id = subj,
    native_language = "eng",
    age = days,
    age_units = "days",
    full_phrase = NA, # unknown
    full_phrase_language = "eng",
    point_of_disambiguation = 0, # data is re-centered to zero based on critonset in datawiz
    condition = type, # condition manipulation - taking into account mp - easy/ hard (close/distant)
    vanilla_trial = !(type %in% c("m-e", "m-h")),
    # no notes or exclusions
    excluded = FALSE,
    exclusion_reason = NA,
    session_num = 1, # no participant saw multiple sessions
    sample_rate = sampling_rate_hz,
    tracker = "video_camera",
    coding_method = "manual gaze coding",
    target_stimulus_label_original = target_label,
    target_stimulus_label_english = target_label,
    target_stimulus_image_path = NA,
    target_image_description_source = "experiment documentation",
    distractor_stimulus_label_original = distractor_label,
    distractor_stimulus_label_english = distractor_label,
    distractor_stimulus_image_path = NA,
    distractor_image_description_source = "experiment documentation",
    trial_index = trial,
    trial_name = paste(target_label, target_image, distractor_image, sep = "-")
  )

## 3. Digest the wide.table

dataset_list <- digest.dataset(
  dataset_name = dataset_name,
  lab_dataset_id = NA,
  cite = "Swingley, D., & Aslin, R. N. (2002). Lexical Neighborhoods and the Word-Form Representations of 14-Month-Olds. Psychological Science, 13(5), 480-484. https://doi.org/10.1111/1467-9280.00485",
  shortcite = "Swingley & Aslin (2002)",
  wide.table = wide.table,
  # the data is already centered at the point of disambiguation
  rezero = FALSE,
  normalize = FALSE,
  resample = TRUE
)

# the digest sets lab_dataset_id to the dataset name, this keeps the lab's internal name
dataset_list$datasets$lab_dataset_id <- unique(d_tidy$expt)

## 4. Aux Data

cdi_data <- subj_raw %>%
  pivot_longer(c(cdi.und, cdi.say), names_to = "measure", values_to = "rawscore") %>%
  transmute(
    subject_id = subj,
    instrument_type = "wg",
    language = "English (American)",
    measure = ifelse(measure == "cdi.und", "comp", "prod"),
    rawscore = rawscore,
    percentile = NA,
    age = days / 30.5
  )

dataset_list[["subjects"]] <- dataset_list[["subjects"]] %>%
  digest.subject_aux_data(cdi = cdi_data)

## 5. Write and Validate the Data

write_and_validate_list(dataset_list, cdi_expected = TRUE, upload = FALSE)
