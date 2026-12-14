library(here)

source(here("helper_functions", "idless_import.R"))
source(here("helper_functions", "common.R"))
dataset_name <- "weaver_saffran_2026"
data_path <- init(dataset_name)

data <- read_csv(file.path(data_path, "Data", "deidentified_LWL_data.csv"), show_col_types = FALSE)
demo <- read_csv(file.path(data_path, "Data", "deidentified_subjectLog.csv"), show_col_types = FALSE)
cdi <- read_csv(file.path(data_path, "Data", "cdi_percentiles.csv"), show_col_types = FALSE)
vocab <- read_csv(file.path(data_path, "Data", "deidentified_vocabulary_survey.csv"), show_col_types = FALSE)

vocab_long <- vocab %>%
  select(
    subject_id = `subject_id...9`,
    apple, ball, crayon, flower, glasses, peas, sock, toothbrush
  ) %>%
  pivot_longer(-subject_id, names_to = "word", values_to = "status") %>%
  mutate(comprehends = status %in% c("understands", "understands AND says"))

# Clean up subject IDs according to the analysis script of the paper
data <- data %>%
  mutate(Sub.Num = case_match(Sub.Num,
    "A115_real" ~ "A115", "a128" ~ "A128", "A150real" ~ "A150",
    "A159RE" ~ "A159", "A161real" ~ "A161", "A166r" ~ "A166",
    "A180real" ~ "A180",
    .default = Sub.Num
  ))

# The raw data contains duplicate rows at the same (Sub.Num, Tr.Num, Time).
# See README for details and uncomment below to verify:
#duplicates <- report_duplicate_timepoints(data, time_col = "Time",
#   trial_cols = c("Sub.Num", "Tr.Num"),
#   xy_cols = c("GazePointXMean", "GazePointYMean"), aoi_col = "AOI")

# Deduplicate: prefer rows with valid gaze data over NA
data <- data %>%
  arrange(Sub.Num, Tr.Num, Time, is.na(GazePointXMean)) %>%
  distinct(Sub.Num, Tr.Num, Time, .keep_all = TRUE)

# AOI bounding boxes (from communication with authors)
L_X_MIN <- 125
L_X_MAX <- 625
R_X_MIN <- 1295
R_X_MAX <- 1795
Y_MIN <- 541
Y_MAX <- 1041


INTERPOLATION_FRAMES <- 18 # 300ms at 60Hz

# recompute AOI from coordinates, now with "other" AOI
data <- data %>%
  mutate(
    AOI = case_when(
      is.na(GazePointXMean) | is.na(GazePointYMean) ~ NA_character_,
      GazePointXMean >= L_X_MIN & GazePointXMean <= L_X_MAX &
        GazePointYMean >= Y_MIN & GazePointYMean <= Y_MAX ~ "Left",
      GazePointXMean >= R_X_MIN & GazePointXMean <= R_X_MAX &
        GazePointYMean >= Y_MIN & GazePointYMean <= Y_MAX ~ "Right",
      TRUE ~ "other"
    )
  )


wide.table <- data %>%
  inner_join(demo, by = join_by(Sub.Num == `Sub Num`)) %>%
  mutate(
    subject_id = Sub.Num,
    sex = Sex,
    native_language = "eng",
    age = Age,
    age_units = "months",
    t = Time,
    aoi = case_when(
      is.na(AOI) ~ "missing",
      AOI == "other" ~ "other",
      AOI == Target.Side ~ "target",
      .default = "distractor"
    ),
    full_phrase = {
      parts <- str_split_fixed(Audio, "_", 3)
      carrier <- parts[, 1]
      noun <- parts[, 2]
      post <- parts[, 3]
      carrier_phrase <- case_when(
        carrier == "see" ~ paste0("Do you see the ", noun, "?"),
        carrier == "look" ~ paste0("Look at the ", noun, "."),
        carrier == "where" ~ paste0("Where's the ", noun, "?"),
        carrier == "find" ~ paste0("Find the ", noun, ".")
      )
      post_phrase <- case_when(
        post == "check" ~ "Check that out!",
        post == "cool" ~ "Wow, that's cool!"
      )
      paste(carrier_phrase, post_phrase)
    },
    full_phrase_language = "eng",
    point_of_disambiguation = 2850,
    target_side = tolower(Target.Side),
    vanilla_trial = TRUE,
    # usable is the lab's flag for the paper's final sample (52 children, 1606 trials)
    excluded = is.na(usable),
    exclusion_reason = case_when(
      !excluded ~ NA_character_,
      `Include?` == "N" ~ `Why?`,
      .default = "not in the paper's final sample"
    ),
    session_num = 1,
    sample_rate = 60,
    tracker = "Tobii x60",
    coding_method = "eyetracking",
    target_stimulus_label_original = Item,
    target_stimulus_label_english = Item,
    target_stimulus_novelty = "familiar",
    target_stimulus_image_path = glue("Stimuli/images/{Target}.png"),
    target_image_description = Item,
    target_image_description_source = "image path",
    distractor_stimulus_label_original = gsub("[0-9]+", "", Distractor),
    distractor_stimulus_label_english = gsub("[0-9]+", "", Distractor),
    distractor_stimulus_novelty = "familiar",
    distractor_stimulus_image_path = glue("Stimuli/images/{Distractor}.png"),
    distractor_image_description = gsub("[0-9]+", "", Distractor),
    distractor_image_description_source = "image path"
  ) %>%
  mutate(
    l_x_min = L_X_MIN,
    l_x_max = L_X_MAX,
    l_y_min = Y_MIN,
    l_y_max = Y_MAX,
    r_x_min = R_X_MIN,
    r_x_max = R_X_MAX,
    r_y_min = Y_MIN,
    r_y_max = Y_MAX,
    x = GazePointXMean,
    y = GazePointYMean,
    monitor_size_x = 1920,
    monitor_size_y = 1080,
    trial_index = Tr.Num,
  ) %>%
  left_join(
    vocab_long %>% select(subject_id, word, target_comprehends = comprehends),
    by = c("subject_id", "target_stimulus_label_original" = "word")
  ) %>%
  left_join(
    vocab_long %>% select(subject_id, word, distractor_comprehends = comprehends),
    by = c("subject_id", "distractor_stimulus_label_original" = "word")
  ) %>%
  mutate(
    condition = case_when(
      target_comprehends & distractor_comprehends ~ "both",
      target_comprehends & !distractor_comprehends ~ "target_only",
      !target_comprehends & distractor_comprehends ~ "distractor_only",
      !target_comprehends & !distractor_comprehends ~ "neither",
      TRUE ~ NA_character_
    )
  ) %>%
  select(-target_comprehends, -distractor_comprehends)


dataset_list <- digest.dataset(
  dataset_name = dataset_name,
  lab_dataset_id = NA,
  cite = "Weaver, H., & Saffran, J. R. (2026). Interrogating Early Word Knowledge: Factors That Influence the Alignment Between Caregiver-Report and Experimental Measures. Developmental Science, 29(1), e70088. https://doi.org/10.1111/desc.70088",
  shortcite = "Weaver & Saffran (2026)",
  wide.table = wide.table,
  rezero = TRUE,
  normalize = TRUE,
  resample = TRUE
)


cdi_data <- cdi %>%
  transmute(
    subject_id = Sub.Num,
    instrument_type = "wsshort",
    language = "English (American)",
    measure = "prod",
    rawscore = says_count,
    percentile = percentile,
    age = age
  )

dataset_list[["subjects"]] <- dataset_list[["subjects"]] %>%
  digest.subject_aux_data(cdi = cdi_data)


write_and_validate_list(dataset_list, cdi_expected = TRUE, upload = FALSE)
