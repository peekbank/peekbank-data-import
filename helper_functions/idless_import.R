library(peekbankr)
library(tidyverse)
library(stringr)
library(here)

source(here("helper_functions", "common.R"))
source(here("helper_functions", "wordbank.R"))

# Columns of the wide.table that digest.dataset() reads
WIDE_TABLE_REQUIRED_COLS <- c(
  "subject_id",
  "sex",
  "native_language",
  "age",
  "age_units",
  "t",
  "full_phrase",
  "full_phrase_language",
  "point_of_disambiguation",
  "target_side",
  "condition",
  "vanilla_trial",
  "excluded",
  "exclusion_reason",
  "session_num", # to distinguish administrations
  "sample_rate",
  "tracker",
  "coding_method",
  "target_stimulus_label_original",
  "target_stimulus_label_english",
  "target_stimulus_novelty",
  "target_stimulus_image_path",
  "target_image_description",
  "target_image_description_source",
  "distractor_stimulus_label_original",
  "distractor_stimulus_label_english",
  "distractor_stimulus_novelty",
  "distractor_stimulus_image_path",
  "distractor_image_description",
  "distractor_image_description_source"
)

WIDE_TABLE_OPTIONAL_COLS <- c(
  # computed from XY + region data when those are given
  "aoi",
  # separates two successive trials with the same trial type, which would
  # otherwise be merged into one
  "trial_index",
  "trial_name",
  "target_stimulus_name",
  "distractor_stimulus_name",
  "l_x_max",
  "l_x_min",
  "l_y_max",
  "l_y_min",
  "r_x_max",
  "r_x_min",
  "r_y_max",
  "r_y_min",
  "x",
  "y",
  "monitor_size_x",
  "monitor_size_y"
)

# Some output tables are built with distinct() on subsets of columns for a given (created) primary key for that entity (subject, administration etc.).
# i.e. a given administration has to have matching age values across all rows it belongs to in the wide.table
# Varying values here means something went wrong during import
stop_if_varying <- function(table, id_col, entity) {
  repeated <- table %>% filter(n() > 1, .by = all_of(id_col))
  if (nrow(repeated) == 0) return(invisible())

  # how many different values each column takes within each repeated id
  values_per_id <- repeated %>%
    summarise(across(everything(), n_distinct), .by = all_of(id_col)) %>%
    select(-all_of(id_col))
  varying_cols <- names(values_per_id)[sapply(values_per_id, max) > 1]

  # the importer knows these columns by their wide.table names
  wide_table_names <- c(lab_age = "age", lab_age_units = "age_units")
  renamed <- varying_cols %in% names(wide_table_names)
  varying_cols[renamed] <- wide_table_names[varying_cols[renamed]]

  columns <- paste(varying_cols, collapse = ", ")
  n_affected <- n_distinct(repeated[[id_col]])
  msg <- str_glue("Each {entity} needs a single value of {columns} in the wide.table ({n_affected} affected).")

  # trial types and trials have no lab id to point to
  if ("lab_subject_id" %in% names(repeated)) {
    lab_ids <- paste(unique(repeated$lab_subject_id), collapse = ", ")
    msg <- str_glue("{msg} Their subject_id: {lab_ids}")
  }

  stop(msg)
}

# important note: the digest function will not take aux data as input.
# Rather, it will output empty aux data columns that can be populated manually
digest.dataset <- function(
    dataset_name,
    lab_dataset_id = NA,
    cite,
    shortcite,
    wide.table,
    rezero = TRUE,
    normalize = TRUE,
    resample = TRUE,
    use_aoi_column = FALSE) {
  # Ensure tibble class once at the start - all dplyr operations preserve class
  wide.table <- wide.table %>% ungroup() %>% as_tibble()

  missing_cols <- setdiff(WIDE_TABLE_REQUIRED_COLS, colnames(wide.table))
  if (length(missing_cols) > 0) {
    stop("wide.table is missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  used_cols <- c(WIDE_TABLE_REQUIRED_COLS, intersect(WIDE_TABLE_OPTIONAL_COLS, names(wide.table)))
  unused_cols <- setdiff(WIDE_TABLE_OPTIONAL_COLS, names(wide.table))

  data <- wide.table %>%
    select(all_of(used_cols)) %>%
    mutate(!!!setNames(rep(list(NA), length(unused_cols)), unused_cols)) %>%
    rename(
      lab_subject_id = subject_id,
      lab_age = age,
      lab_age_units = age_units,
      lab_trial_id = trial_name,
      distractor_lab_stimulus_id = distractor_stimulus_name,
      target_lab_stimulus_id = target_stimulus_name,
      distractor_original_stimulus_label = distractor_stimulus_label_original,
      distractor_english_stimulus_label = distractor_stimulus_label_english,
      target_original_stimulus_label = target_stimulus_label_original,
      target_english_stimulus_label = target_stimulus_label_english
    )

  # remove non utf8 characters because they break the server import
  data[] <- lapply(data, function(x) {
    if(is.character(x)) {
      enc <- iconv(x, from = "", to = "UTF-8", sub = "")
      return(enc)
    }
    return(x)
  })

  # Convert character columns with little unique values to factors for memory efficiency
  # On 64-bit systems, factor integers (4 bytes) take up half the memory
  # of character pointers to the string pool (8 bytes)
  low_cardinality_cols <- sapply(data, function(col) {
    is.character(col) && n_distinct(col) < nrow(data) / 2
  })
  data <- data %>%
    mutate(across(all_of(names(low_cardinality_cols)[low_cardinality_cols]), factor))

  gc()

  data <- data %>%
    mutate(target_side = case_when(
      tolower(as.character(target_side)) %in% c("left", "l") ~ "left",
      tolower(as.character(target_side)) %in% c("right", "r") ~ "right",
      .default = "ERROR"
    ))

  # Determine whether AOI can be auto-computed from XY + region data
  xy_region_cols <- c("x", "y", "l_x_max", "l_x_min", "l_y_max", "l_y_min",
                      "r_x_max", "r_x_min", "r_y_max", "r_y_min")
  has_xy_regions <- all(xy_region_cols %in% colnames(data)) &&
    any(!is.na(data$x)) && any(!is.na(data$l_x_max))

  if (!has_xy_regions) {
    # No XY + region data, aoi column is required
    if (!"aoi" %in% colnames(data) || all(is.na(data$aoi))) {
      stop("No XY + region data available and no 'aoi' column found in wide.table. Please provide XY coordinates + region columns or an 'aoi' column.")
    }
  } else {
    # Only rows that carry region bounds can have their AOI
    # derived from the geometry, the rest keep their precomputed value.
    computable <- !is.na(data$l_x_max) & !is.na(data$r_x_max)

    if ("aoi" %in% colnames(data) && any(!is.na(data$aoi))) {
      if (use_aoi_column) {
        warning("Pre-computed 'aoi' column is being used, but XY + region data is available. Only use this behavior for comparing the computed aois and set use_aoi_column to FALSE for the actual data to be uploaded.")
      } else if (all(computable)) {
        warning("Pre-computed 'aoi' column found but will be ignored; AOI is being computed from XY + region data.")
      }
    } else if (!use_aoi_column && !all(computable)) {
      stop(sprintf("%d of %d rows have no AOI region bounds and there is no precomputed 'aoi' column to fall back on.", sum(!computable), length(computable)))
    }
    if (!use_aoi_column) {
      if (all(computable)) {
        data <- peekbankr::ds.compute_aois(data)
      } else {
        # as.character() because aoi was factorized above, and assigning a label
        # that is not already a level would silently produce NA
        data$aoi <- as.character(data$aoi)
        data$aoi[computable] <- peekbankr::ds.compute_aois(data[computable, ])$aoi
      }
    } else if (!"aoi" %in% colnames(data) || all(is.na(data$aoi))) {
      stop("use_aoi_column = TRUE but no 'aoi' column found in wide.table")
    }
  }

  data <- data %>%
    mutate(
      dataset_id = 0,
      xy_timepoint_id = row_number() - 1,
      aoi_timepoint_id = row_number() - 1
    ) %>%
    group_by(lab_subject_id) %>%
    mutate(subject_id = cur_group_id() - 1) %>%
    group_by(session_num, .add = TRUE) %>%
    mutate(administration_id = cur_group_id() - 1) %>%
    ungroup()
  
  gc()

  subjects <- data %>%
    distinct(subject_id, sex, native_language, lab_subject_id) %>%
    mutate(
      sex = tolower(sex),
      sex = case_when(
        sex == "male" ~ "male",
        sex == "m" ~ "male",
        sex == "boy" ~ "male",
        sex == "female" ~ "female",
        sex == "f" ~ "female",
        sex == "girl" ~ "female",
        sex == "other" ~ "other",
        sex == "o" ~ "other",
        .default = "unspecified"
      )
    ) %>%
    # spellings like "F" and "female" only become equal here
    distinct() %>%
    mutate(subject_aux_data = NA)

  stop_if_varying(subjects, "subject_id", "subject")

  administrations <- data %>%
    distinct(
      administration_id,
      dataset_id,
      subject_id,
      lab_age,
      lab_age_units,
      monitor_size_x,
      monitor_size_y,
      sample_rate,
      tracker,
      coding_method
    )

  stop_if_varying(
    left_join(administrations, select(subjects, subject_id, lab_subject_id), by = "subject_id"),
    "administration_id", "administration"
  )

  # When ages are given in whole years, we assume the lab rounded down and add 6 months
  # to land in the middle of the year.
  years_ages <- administrations %>%
    filter(lab_age_units == "years", !is.na(lab_age)) %>%
    pull(lab_age)
  years_given_full <- length(years_ages) > 0 && all(years_ages - floor(years_ages) == 0)

  administrations <- administrations %>%
    mutate(
      age = case_when(
        lab_age_units == "months" ~ lab_age,
        lab_age_units == "days" ~ lab_age / (365.25 / 12),
        lab_age_units == "years" ~ 12 * lab_age + ifelse(years_given_full, 6, 0),
        .default = NA
      ),
      administration_aux_data = NA
    )

  # Create integer proxy ids for both targets and distractors
  data <- data %>%
    group_by(
      target_original_stimulus_label,
      target_english_stimulus_label,
      target_stimulus_novelty,
      target_stimulus_image_path,
      target_lab_stimulus_id,
      target_image_description,
      target_image_description_source
    ) %>%
    mutate(target_proxy = cur_group_id()) %>%
    ungroup()

  max_target_proxy <- max(data$target_proxy)

  data <- data %>%
    group_by(
      distractor_original_stimulus_label,
      distractor_english_stimulus_label,
      distractor_stimulus_novelty,
      distractor_stimulus_image_path,
      distractor_lab_stimulus_id,
      distractor_image_description,
      distractor_image_description_source
    ) %>%
    mutate(distractor_proxy = cur_group_id() + max_target_proxy) %>%
    ungroup()

  # Stack target and distractor to create stimulus ids
  stimulus_data <- bind_rows(
    data %>%
      distinct(target_proxy, target_original_stimulus_label, target_english_stimulus_label,
               target_stimulus_novelty, target_stimulus_image_path, target_lab_stimulus_id,
               target_image_description, target_image_description_source) %>%
      transmute(
        proxy = target_proxy,
        original_stimulus_label = target_original_stimulus_label,
        english_stimulus_label = target_english_stimulus_label,
        stimulus_novelty = target_stimulus_novelty,
        stimulus_image_path = target_stimulus_image_path,
        lab_stimulus_id = target_lab_stimulus_id,
        image_description = target_image_description,
        image_description_source = target_image_description_source
      ),
    data %>%
      distinct(distractor_proxy, distractor_original_stimulus_label, distractor_english_stimulus_label,
               distractor_stimulus_novelty, distractor_stimulus_image_path, distractor_lab_stimulus_id,
               distractor_image_description, distractor_image_description_source) %>%
      transmute(
        proxy = distractor_proxy,
        original_stimulus_label = distractor_original_stimulus_label,
        english_stimulus_label = distractor_english_stimulus_label,
        stimulus_novelty = distractor_stimulus_novelty,
        stimulus_image_path = distractor_stimulus_image_path,
        lab_stimulus_id = distractor_lab_stimulus_id,
        image_description = distractor_image_description,
        image_description_source = distractor_image_description_source
      )
  ) %>%
    distinct() %>%
    group_by(original_stimulus_label, english_stimulus_label, stimulus_novelty,
             stimulus_image_path, lab_stimulus_id, image_description,
             image_description_source) %>%
    mutate(stimulus_id = cur_group_id() - 1) %>%
    ungroup()

  # Extract stimuli table
  stimuli <- stimulus_data %>%
    distinct(stimulus_id, original_stimulus_label, english_stimulus_label,
             stimulus_novelty, stimulus_image_path, lab_stimulus_id,
             image_description, image_description_source) %>%
    mutate(dataset_id = 0, stimulus_aux_data = NA)

  # Create minimal join table with only 2 integer columns (proxy, stimulus_id)
  proxy_to_id <- stimulus_data %>%
    distinct(proxy, stimulus_id)

  rm(stimulus_data)
  gc()

  # Drop columns joins to minimize memory usage during join 
  data <- data %>%
    select(
      -sex, -native_language, -lab_subject_id, -lab_age, -lab_age_units,
      -monitor_size_x, -monitor_size_y, -sample_rate, -tracker, -coding_method,
      -session_num,
      -target_original_stimulus_label, -target_english_stimulus_label,
      -target_stimulus_novelty, -target_stimulus_image_path,
      -target_lab_stimulus_id, -target_image_description,
      -target_image_description_source,
      -distractor_original_stimulus_label, -distractor_english_stimulus_label,
      -distractor_stimulus_novelty, -distractor_stimulus_image_path,
      -distractor_lab_stimulus_id, -distractor_image_description,
      -distractor_image_description_source
    )

  gc()

  # Join stimulus map twice (once for target, once for distractor)
  data <- data %>%
    left_join(proxy_to_id, by = c("target_proxy" = "proxy")) %>%
    rename(target_id = stimulus_id) %>%
    left_join(proxy_to_id, by = c("distractor_proxy" = "proxy")) %>%
    rename(distractor_id = stimulus_id) %>%
    select(-target_proxy, -distractor_proxy)

  rm(proxy_to_id)
  gc()

  data <- data %>%
    group_by(
      l_x_max, l_x_min, l_y_max, l_y_min,
      r_x_max, r_x_min, r_y_max, r_y_min
    ) %>%
    mutate(aoi_region_set_id = cur_group_id() - 1) %>%
    ungroup() %>%
    # a trial type has a single AOI region set, so the same trial shown with
    # different regions (e.g. on different screens) makes separate trial types
    group_by(
      full_phrase,
      full_phrase_language,
      point_of_disambiguation,
      target_side,
      lab_trial_id,
      condition,
      vanilla_trial,
      target_id,
      distractor_id,
      aoi_region_set_id
    ) %>%
    mutate(trial_type_id = cur_group_id() - 1) %>%
    ungroup() %>%
    group_by(administration_id) %>%
    # When trial_index is provided, use it directly (order-independent grouping).
    # Otherwise, fall back to consecutive_id which infers trial boundaries
    # from trial_type changes (order-dependent, requires rows in temporal order).
    mutate(trial_order = if (all(is.na(trial_index))) {
      consecutive_id(trial_type_id)
    } else {
      trial_index
    }) %>%
    ungroup() %>%
    group_by(administration_id, trial_type_id, trial_order) %>%
    mutate(trial_id = cur_group_id() - 1) %>%
    ungroup()

  gc()

  datasets <- tibble(
    dataset_id = 0,
    dataset_name = dataset_name,
    lab_dataset_id = if (is.na(lab_dataset_id)) dataset_name else lab_dataset_id,
    cite = cite,
    shortcite = shortcite,
    dataset_aux_data = NA
  )

  trial_types <- data %>%
    distinct(
      trial_type_id,
      full_phrase,
      full_phrase_language,
      point_of_disambiguation,
      target_side,
      lab_trial_id,
      condition,
      vanilla_trial,
      dataset_id,
      distractor_id,
      target_id,
      aoi_region_set_id
    ) %>%
    mutate(trial_type_aux_data = NA)

  trials <- data %>%
    distinct(
      trial_id,
      trial_order,
      excluded,
      exclusion_reason,
      trial_type_id
    ) %>%
    mutate(
      trial_aux_data = NA
    )

  stop_if_varying(trials, "trial_id", "trial")

  aoi_timepoints <- data %>%
    {
      if (rezero) peekbankr::ds.rezero_times(.) else rename(., t_zeroed = t)
    } %>%
    {
      if (normalize) peekbankr::ds.normalize_times(.) else rename(., t_norm = t_zeroed)
    } %>%
    {
      if (resample) peekbankr::ds.resample_times(., table_type = "aoi_timepoints") else .
    } %>%
    select(
      aoi_timepoint_id,
      aoi,
      t_norm,
      trial_id,
      administration_id
    ) %>%
    mutate(aoi = ifelse(!is.na(aoi), aoi, "missing"))

  xy_timepoints <- NA
  aoi_region_sets <- NA


  if (any(!is.na(data$l_x_max))) {
    aoi_region_sets <- data %>%
      filter(!is.na(l_x_max)) %>%
      distinct(
        l_x_max,
        l_x_min,
        l_y_max,
        l_y_min,
        r_x_max,
        r_x_min,
        r_y_max,
        r_y_min,
        aoi_region_set_id
      )

    xy_timepoints <- data %>%
      filter(!is.na(l_x_max)) %>%
      {
        if (rezero) peekbankr::ds.rezero_times(.) else rename(., t_zeroed = t)
      } %>%
      {
        if (normalize) peekbankr::ds.normalize_times(.) else rename(., t_norm = t_zeroed)
      } %>%
      {
        if (resample) peekbankr::ds.resample_times(., table_type = "xy_timepoints") else .
      } %>%
      select(
        xy_timepoint_id,
        x,
        y,
        t_norm,
        trial_id,
        administration_id
      )

    # set aoi_region_set_id to NA for trial_types that had no AOI region data
    na_region_ids <- data %>%
      filter(is.na(l_x_max)) %>%
      distinct(aoi_region_set_id) %>%
      pull(aoi_region_set_id)
    trial_types$aoi_region_set_id[trial_types$aoi_region_set_id %in% na_region_ids] <- NA
  } else {
    trial_types$aoi_region_set_id <- NA
  }

  gc()

  return(list(
    datasets = datasets,
    subjects = subjects,
    administrations = administrations,
    stimuli = stimuli,
    trial_types = trial_types,
    trials = trials,
    aoi_timepoints = aoi_timepoints,
    xy_timepoints = xy_timepoints,
    aoi_region_sets = aoi_region_sets
  ))
}

# There should probably be some deduplication in the future, but I haven't yet found a nice way to do the checking AND have non duplicate code
# There also is a lot of room for improvement here - why is json in R so terrible?
digest.subject_aux_data <- function(
    subjects,
    cdi = NA,
    lang_exposures = NA,
    lang_measures = NA,
    cdi_items = NA) {
  required_columns <- list(
    cdi = c(
      "subject_id", # this is referring to the lab subject id
      "instrument_type",
      "language",
      "measure",
      "rawscore",
      "percentile",
      "age"
    ),
    language_measures = c(
      "subject_id", # this is referring to the lab subject id
      "instrument_type",
      "language",
      "rawscore"
    ),
    language_exposures = c(
      "subject_id", # this is referring to the lab subject id
      "language",
      "exposure"
    ),
    cdi_items = c(
      "subject_id", # this is referring to the lab subject id
      "instrument_type",
      "language",
      "age",
      "source",
      "item",
      "understands",
      "produces"
    )
  )

  check_required_columns <- function(table, required_cols, table_name) {
    missing_cols <- setdiff(required_cols, colnames(table))
    if (length(missing_cols) > 0) {
      stop(sprintf(
        "Missing columns in %s: %s",
        table_name,
        paste(missing_cols, collapse = ", ")
      ))
    }
  }

  exists <- function(arg) {
    return(length(arg) >= 2 || !is.na(arg))
  }


  subject_aux_data <- subjects %>% select(subject_id = lab_subject_id)
  if (exists(cdi)) {
    check_required_columns(cdi, required_columns$cdi, "cdi")

    subject_aux_data <- subject_aux_data |>
      full_join(
        cdi %>% nest(cdi_responses = -subject_id),
        by = join_by(subject_id)
      )
  }

  if (exists(lang_exposures)) {
    check_required_columns(lang_exposures, required_columns$language_exposures, "language_exposures")

    subject_aux_data <- subject_aux_data |>
      full_join(
        lang_exposures %>% nest(lang_exposures = -subject_id),
        by = join_by(subject_id)
      )
  }

  if (exists(lang_measures)) {
    check_required_columns(lang_measures, required_columns$language_measures, "language_measures")
    subject_aux_data <- subject_aux_data |>
      full_join(
        lang_measures %>% nest(lang_measures = -subject_id),
        by = join_by(subject_id)
      )
  }

  if (exists(cdi_items)) {
    check_required_columns(cdi_items, required_columns$cdi_items, "cdi_items")

    # Children with forms from wordbank_items() get their Wordbank origin dataset name stored, which together with their
    # lab_subject_id (= study_internal_id) finds them in Wordbank
    if ("dataset_origin_name" %in% names(cdi_items)) {
      wordbank_links <- cdi_items %>%
        filter(source == "wordbank") %>%
        distinct(subject_id, dataset_origin_name)
      subject_aux_data <- subject_aux_data |>
        full_join(wordbank_links %>% nest(wordbank = -subject_id), by = join_by(subject_id))
    }

    form_cols <- c("subject_id", "instrument_type", "short_form_version", "language", "age", "source", "wordbank_version")
    word_cols <- c("item", "wordbank_item_id", "understands", "produces", "raw_value")
    cdi_items <- cdi_items %>% select(any_of(c(form_cols, word_cols)))

    # One record per form, its words as parallel arrays. wordbank_item_id and
    # raw_value only exist for some forms, so where one is all NA it is left out.
    # In rare cases parents fill in the same form twice at one age. Each word can only
    # come up once per form, so a second occurrence gets put into a second form
    forms <- cdi_items %>%
      group_by(across(any_of(c(form_cols, "item")))) %>%
      mutate(form_number = row_number()) %>% # add so that we nest duplicate words into different forms
      ungroup() %>%
      nest(items = any_of(word_cols)) %>% 
      select(-form_number) %>%
      mutate(items = lapply(items, function(words) {
        words <- as.list(words)
        if (all(is.na(words$wordbank_item_id))) words$wordbank_item_id <- NULL
        if (all(is.na(words$raw_value))) words$raw_value <- NULL
        words
      }))

    subject_aux_data <- subject_aux_data |>
      full_join(
        forms %>% nest(cdi_items = -subject_id),
        by = join_by(subject_id)
      )
  }

  unmatched <- setdiff(subject_aux_data$subject_id, subjects$lab_subject_id)
  if (length(unmatched) > 0) {
    warning(sprintf(
      "Aux data of %d subject_id(s) that are not in the wide.table is dropped: %s",
      length(unmatched), paste(unmatched, collapse = ", ")
    ))
  }

  if (ncol(subject_aux_data) == 0) {
    print("No aux data added, check your input data or the digest function")
    return(subjects)
  }

  return(
    subjects %>%
      select(-subject_aux_data) %>%
      left_join(
        subject_aux_data %>%
          nest(subject_aux_data = -subject_id) %>%
          rename(lab_subject_id = subject_id),
        by = "lab_subject_id"
      ) %>%
      # This gets really hacky here, so if someone knows how on earth you deal with edge cases when handling json in R, please bring us salvation
      mutate(subject_aux_data = sapply(subject_aux_data, function(x) {
        json_str <- jsonlite::toJSON(x)
        json_str <- substr(json_str, 2, nchar(json_str) - 1) # hacky, but works
        json_str <- gsub(',?\\"cdi_responses\\":\\{\\}', "", json_str) # even hackier, but worksier
        json_str <- gsub(',?\\"lang_exposures\\":\\{\\}', "", json_str) # even hackier, but worksier
        json_str <- gsub(',?\\"lang_measures\\":\\{\\}', "", json_str) # even hackier, but worksier
        json_str <- gsub(',?\\"cdi_items\\":\\{\\}', "", json_str)
        json_str <- gsub(',?\\"wordbank\\":\\{\\}', "", json_str)
        json_str <- gsub("{,", "{", json_str, fixed = T)
        ifelse(json_str == '{"cdi_responses":[{}]}' | json_str == '{}', NA, json_str)
      }))
  )
}

# Writes dataset-level aux data into the datasets table. Currently handles mappings for target names to cdi item
# names for the cases that differ (only needed for datasets with item level cdi data), one named vector per
# language, named by its ISO 639-2/B code (eng, fre, ...)
#
#   digest.dataset_aux_data(datasets, cdi_item_map = list(eng = c(doggy = "dog", fish = "fish (animal)")))
#
#   stores {"cdi_item_map": {"label": ["doggy", "fish"], "language": ["eng", "eng"], "item": ["dog", "fish (animal)"]}}
digest.dataset_aux_data <- function(datasets, cdi_item_map) {
  aux <- list(cdi_item_map = list(label = unlist(lapply(cdi_item_map, names), use.names = FALSE),
                                  language = rep(names(cdi_item_map), lengths(cdi_item_map)),
                                  item = unlist(cdi_item_map, use.names = FALSE)))
  datasets %>% mutate(dataset_aux_data = as.character(jsonlite::toJSON(aux)))
}

# Turns an import's raw item-level CDI answers into the cdi_items table that
# digest.subject_aux_data() takes, e.g. for a WG form:
#
#   answers
#   subject_id  age  item       answer
#   y01         15   baa baa    understands
#   y01         15   choo choo  NA
#   y01         15   dog        produces
#
#   coding
#   answer       understands  produces
#   understands  TRUE         FALSE
#   produces     TRUE         TRUE
#   NA           FALSE        FALSE
#
#   code_cdi_answers(answers, coding, instrument_type = "wg",
#                    language = "English (American)", wordbank_version = "v3.4")
#
# `coding` needs a row for every answer that occurs in `answers`, NA too if
# some are blank;
# A form whose answers are all NA was returned blank and gets no record.
code_cdi_answers <- function(answers, coding, instrument_type, language,
                             wordbank_version = NA, short_form_version = NA) {
  # a form returned blank gets no record
  answers <- answers %>%
    group_by(subject_id, age) %>%
    filter(any(!is.na(answer))) %>%
    ungroup()

  uncoded <- setdiff(answers$answer, coding$answer)
  if (length(uncoded) > 0) {
    stop("`coding` has no row for these answers: ", paste(uncoded, collapse = ", "))
  }
  answers <- answers %>% left_join(coding, by = "answer")

  if (instrument_type == "custom") {
    answers <- answers %>% mutate(raw_value = as.character(answer))
  } else {
    # short forms use the ids of their full form
    form <- if (instrument_type %in% c("wg", "wgshort")) "WG" else "WS"
    words <- wordbank_word_list(language, form, wordbank_version)
    unknown <- setdiff(answers$item, words$item)
    if (length(unknown) > 0) {
      stop("Not on Wordbank's ", language, " ", form, ": ", paste(unknown, collapse = ", "))
    }
    answers <- answers %>% left_join(words, by = "item")
  }

  answers %>%
    mutate(
      instrument_type = .env$instrument_type,
      short_form_version = .env$short_form_version,
      language = .env$language,
      source = "raw_data",
      wordbank_version = .env$wordbank_version
    )
}
