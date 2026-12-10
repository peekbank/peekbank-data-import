# a draft of some framework code possibly shared by all future imports

for (package in c("tidyverse", "here", "stringr", "peekbankr", "jsonlite")) {
  suppressWarnings(
    suppressPackageStartupMessages(
      library(package, character.only = TRUE)
    )
  )
}

options(dplyr.summarise.inform = FALSE)

source(here("helper_functions", "redivis.R"))

# While a dataset's folder holds this file, the pipeline and releases skip it.
# ./pbi new creates it during scaffolding, and the person who does the review should delete it when done.
PB_UNREVIEWED_FILE <- "ignored_by_pipeline_remove_after_review.txt"
PB_UNREVIEWED_TEXT <- c(
  "The pipeline and Peekbank releases skip this dataset while this file exists.",
  "",
  "Once someone other than the importer has reviewed the import (the import script",
  "against the paper, the validation summary and the plots), they delete this file",
  "and commit the deletion. The dataset is then part of the next release."
)

report_duplicate_timepoints <- function(data, time_col, trial_cols,
                                        xy_cols = NULL, aoi_col = NULL) {
  group_cols <- c(trial_cols, time_col)

  dupes <- data %>%
    group_by(across(all_of(group_cols))) %>%
    filter(n() > 1) %>%
    ungroup()

  n_pairs <- nrow(dupes) / 2
  if (n_pairs == 0) {
    cat("No duplicate timepoints found.\n")
    return(invisible(NULL))
  }

  max_group <- dupes %>%
    count(across(all_of(group_cols))) %>%
    pull(n) %>%
    max()

  dupe_summary <- dupes %>%
    group_by(across(all_of(group_cols))) %>%
    summarise(
      n = n(),
      is_exact = nrow(distinct(pick(everything()))) == 1,
      .groups = "drop"
    )

  pct <- round(nrow(dupes) / nrow(data) * 100, 3)
  cat("Duplicate timepoint groups:", nrow(dupe_summary), "\n")
  cat("Duplicate rows:", nrow(dupes), "/", nrow(data),
      paste0("(", pct, "%)"), "\n")
  cat("Max rows per timepoint:", max_group, "\n")
  cat("Exact duplicate groups:", sum(dupe_summary$is_exact), "\n")
  cat("Divergent groups:", sum(!dupe_summary$is_exact), "\n")

  result <- list(
    dupes = dupes,
    summary = dupe_summary
  )

  if (!is.null(aoi_col) && aoi_col %in% names(data)) {
    aoi_summary <- dupes %>%
      group_by(across(all_of(group_cols))) %>%
      summarise(
        aoi_divergent = n_distinct(.data[[aoi_col]]) > 1 |
          (any(is.na(.data[[aoi_col]])) & any(!is.na(.data[[aoi_col]]))),
        aoi_conflict = all(!is.na(.data[[aoi_col]])) & n_distinct(.data[[aoi_col]]) > 1,
        .groups = "drop"
      )
    cat("Divergent AOI groups (different values or one NA):", sum(aoi_summary$aoi_divergent), "\n")
    cat("True AOI conflicts (both non-NA, different label):", sum(aoi_summary$aoi_conflict), "\n")
    result$aoi_summary <- aoi_summary
  }

  if (!is.null(xy_cols) && all(xy_cols %in% names(data))) {
    coord_diffs <- dupes %>%
      group_by(across(all_of(group_cols))) %>%
      filter(nrow(distinct(pick(everything()))) > 1) %>%
      filter(all(!is.na(.data[[xy_cols[1]]])) & all(!is.na(.data[[xy_cols[2]]]))) %>%
      filter(n() == 2) %>%
      summarise(
        dx = abs(diff(.data[[xy_cols[1]]])),
        dy = abs(diff(.data[[xy_cols[2]]])),
        .groups = "drop"
      )
    if (nrow(coord_diffs) > 0) {
      cat("Both-valid divergent groups:", nrow(coord_diffs), "\n")
      cat("Median coordinate diff - ", xy_cols[1], ": ", median(coord_diffs$dx),
          " ", xy_cols[2], ": ", median(coord_diffs$dy), "\n", sep = "")
    }
    result$coord_diffs <- coord_diffs
  }

  invisible(result)
}

report_cdi_items <- function(output_path, administrations, trials, aoi_timepoints) {
  read <- function(table) read.csv(here(output_path, paste0(table, ".csv")))

  # self created pb object to match what nearest_cdi_items expects, a bit hacky but makes this code simpler
  pb <- list(datasets = read("datasets"), subjects = read("subjects"),
             trial_types = read("trial_types"), stimuli = read("stimuli"))

  items <- peekbankr::unnest_aux(pb$subjects, "cdi_items")
  if (!"item" %in% names(items)) return(invisible(NULL))

  # one row per form filled in, summarised per form type below.
  forms <- items %>%
    group_by(lab_subject_id, instrument_type, language, age, item) %>%
    mutate(form_number = row_number()) %>% # for two forms at the same age, which we allow
    group_by(lab_subject_id, instrument_type, language, age, form_number) %>%
    summarise(words = n(), comp = sum(understands, na.rm = TRUE), prod = sum(produces, na.rm = TRUE),
              .groups = "drop")
  cat("\n------ Item-level CDI ------\n")
  cat("Children with item-level CDI:", n_distinct(forms$lab_subject_id), "of", nrow(pb$subjects), "\n")
  print(forms %>%
    group_by(instrument_type, language) %>%
    summarise(forms = n(), children = n_distinct(lab_subject_id), ages = paste(min(age), max(age), sep = "-"),
              min_words = min(words), max_words = max(words), .groups = "drop"))

  # What target labels do not appear in any cdi item?
  # a label matching no CDI item gets NA answers unless cdi_item_map maps it.
  # That is correct for words that don't appear on the forms (standard or custom), so this just lists them
  # for manual checking if something slipped through
  unmatched <- aoi_timepoints %>%
    distinct(administration_id, trial_id) %>%
    left_join(administrations, by = "administration_id") %>%
    left_join(trials, by = "trial_id") %>%
    left_join(pb$trial_types, by = "trial_type_id") %>%
    peekbankr::nearest_cdi_items(pb, max_age_diff = Inf) %>%
    tidyr::pivot_longer(c(target_id, target_cdi_item, distractor_id, distractor_cdi_item),
                        names_to = c("role", ".value"), names_pattern = "(target|distractor)_(.*)") %>%
    inner_join(filter(pb$stimuli, stimulus_novelty == "familiar"), by = c(id = "stimulus_id")) %>%
    group_by(language = full_phrase_language, label = original_stimulus_label) %>%
    summarise(matched = any(!is.na(cdi_item)), .groups = "drop") %>%
    filter(!matched)
  cat("\nFamiliar labels no CDI item matches (add them to cdi_item_map if one fits):\n")
  print(select(unmatched, language, label), n = Inf)

  cdi_scores <- peekbankr::unnest_aux(pb$subjects, "cdi_responses")
  if (!"rawscore" %in% names(cdi_scores)) return(invisible(NULL))
  # the n-th score of a form type and age goes with the n-th form
  cdi_scores <- cdi_scores %>%
    group_by(lab_subject_id, instrument_type, language, age, measure) %>%
    mutate(form_number = row_number()) %>%
    ungroup()
  item_sums <- forms %>%
    tidyr::pivot_longer(c(comp, prod), names_to = "measure", values_to = "item_sum") %>%
    inner_join(select(cdi_scores, lab_subject_id, instrument_type, language, age, form_number, measure, rawscore),
               by = c("lab_subject_id", "instrument_type", "language", "age", "form_number", "measure"))
  differ <- filter(item_sums, item_sum != rawscore)
  cat("\nItem sums that differ from the lab's CDI scores in cdi_responses:", nrow(differ), "of", nrow(item_sums), "\n")
  if (nrow(differ) > 0) print(differ)
  invisible(NULL)
}

init <- function(dataset_name) {
  path <- here("data", dataset_name)
  data_path <- here(path, "raw_data")

  if (length(list.files(data_path)) == 0) {
    download_raw_data_redivis(dataset_name)
  } else {
    check_raw_data_redivis(dataset_name)
  }

  return(data_path)
}

validate_dataset <- function(dataset_name, output_path, cdi_expected, suppress_warnings = c()) {
  result <- peekbankr::ds.validate_for_db_import(dir_csv = output_path, cdi_expected = cdi_expected,
                                                  suppress_warnings = suppress_warnings)
  if (!file.exists(here("data", dataset_name, "README.md"))) {
    result$errors <- c(result$errors, "Missing README.md in dataset folder")
  }
  result
}

write_and_validate_list <- function(dataset_list, cdi_expected, upload=FALSE, suppress_warnings=c()){
  write_and_validate(
    dataset_name = dataset_list[["datasets"]]$dataset_name,
    cdi_expected = cdi_expected,
    dataset = dataset_list[["datasets"]],
    subjects = dataset_list[["subjects"]],
    stimuli = dataset_list[["stimuli"]],
    administrations = dataset_list[["administrations"]],
    trial_types = dataset_list[["trial_types"]],
    trials = dataset_list[["trials"]],
    aoi_region_sets = dataset_list[["aoi_region_sets"]],
    xy_timepoints = dataset_list[["xy_timepoints"]],
    aoi_timepoints = dataset_list[["aoi_timepoints"]],
    upload=upload,
    suppress_warnings=suppress_warnings
  )
}

write_and_validate <- function(
    dataset_name,
    cdi_expected,
    dataset,
    subjects,
    stimuli,
    administrations,
    trial_types,
    trials,
    aoi_region_sets = NA,
    xy_timepoints = NA,
    aoi_timepoints,
    upload = FALSE,
    suppress_warnings = c()) {
  if (missing(cdi_expected)) {
    stop("Need to specifiy cdi_expected argument of type logical to validator")
  }

  basepath <- here("data", dataset_name)
  output_path <- here(basepath, "processed_data")
  if (dir.exists(output_path)) unlink(output_path, recursive = TRUE)
  dir.create(here(output_path), showWarnings = FALSE)

  # We want validate_all() to be able to check the
  # processed_data without rerunning the import (e.g. after a --cache build
  # downloaded it from Redivis), so we save the metadata important for validation in a file we keep with the processed data
  jsonlite::write_json(list(cdi_expected = cdi_expected, suppress_warnings = I(as.character(suppress_warnings))),
                       here(output_path, "validation.json"), auto_unbox = TRUE)

  write_csv(dataset, file = here(output_path, "datasets.csv"))
  write_csv(subjects, file = here(output_path, "subjects.csv"))
  write_csv(stimuli, file = here(output_path, "stimuli.csv"))
  write_csv(administrations, file = here(output_path, "administrations.csv"))
  write_csv(trial_types, file = here(output_path, "trial_types.csv"))
  write_csv(trials, file = here(output_path, "trials.csv"))
  write_csv(aoi_timepoints, file = here(output_path, "aoi_timepoints.csv"))

  if (length(aoi_region_sets) != 1 || !is.na(aoi_region_sets)) {
    write_csv(aoi_region_sets, file = here(output_path, "aoi_region_sets.csv"))
  }

  if (length(xy_timepoints) != 1 || !is.na(xy_timepoints)) {
    write_csv(xy_timepoints, file = here(output_path, "xy_timepoints.csv"))
  }

  # run validator
  cat("\n\n------ Validating... ------\n\n")
  result <- validate_dataset(dataset_name, output_path, cdi_expected, suppress_warnings)
  has_warnings <- length(result$warnings) > 0
  has_errors <- length(result$errors) > 0
  if (has_warnings) {
    cat("Validation warnings (these block validation; add the warning name to the suppress_warnings argument if expected):\n")
    for (i in seq_along(result$warnings)) {
      cat(paste0("  [", names(result$warnings)[i], "] ", result$warnings[i], "\n"))
    }
  }
  if (!has_errors && !has_warnings) {
    print("Dataset fully passed the validation!")
  } else {
    print("Dataset did NOT pass the validation!")
    if (has_errors) print(result$errors)
  }

  # a way to stop the prints/plotting when running the scripts centralized
  # a bit hacky, but good enough for now
  if (!exists("global_block_peekbank_summary")) {
    # output some summary data about the processed data for sanity checking

    cat("\n\n------ Generating summary of processed data files... ------\n\n")


    cat("------ ID Info ------\n")

    print(paste("# of subjects:", nrow(subjects)))
    print(paste("# of administrations:", nrow(administrations)))
    print(paste("# of stimuli:", nrow(stimuli)))
    print(paste("# of trial_types:", nrow(trial_types)))
    print(paste("# of trials:", nrow(trials)))
    print(paste("# of aoi_timepoints:", nrow(aoi_timepoints)))
    if (length(xy_timepoints) != 1 || !is.na(xy_timepoints)) {
      print(paste("# of xy_timepoints", nrow(xy_timepoints)))
    }

    # min/max/average number of trials per administration
    cat("\n------ Trials per Administration ------\n")

    trials_per_admin_info <- administrations %>%
      left_join(aoi_timepoints, by = join_by(administration_id)) %>%
      left_join(trials, by = join_by(trial_id)) %>%
      group_by(administration_id) %>%
      summarize(distinct_trial_ids = n_distinct(trial_id)) %>%
      select(administration_id, distinct_trial_ids)

    print(paste("Average:", mean(trials_per_admin_info$distinct_trial_ids) %>% round(digits = 2)))
    print(paste("Min:", min(trials_per_admin_info$distinct_trial_ids)))
    print(paste("Max:", max(trials_per_admin_info$distinct_trial_ids)))
    
    hist(trials_per_admin_info$distinct_trial_ids)
    
    # subject data
    cat("\n------ Subject Data ------\n")
    print(paste("Average age in months:", mean(administrations$age, na.rm = TRUE) %>% round(digits = 2)))
    print(paste("Min age in months:", min(administrations$age, na.rm = TRUE)))
    print(paste("Max age in months:", max(administrations$age, na.rm = TRUE)))
    cat("Sex distribution:")
    print(table(subjects$sex))
    cat("Native languages:")
    print(table(subjects$native_language))

    # percentage of targets that appeared left
    cat("\n------ Percentage of trials where the target appeared left ------\n")
    print(paste(
      "Left Target:",
      ((trials %>%
        left_join(trial_types, by = join_by(trial_type_id)) %>%
        pull(target_side) == "left") %>%
        mean() * 100) %>%
        round(digits = 2),
      "%"
    ))

    # min/max/average trial duration
    cat("\n------ Trials Durations ------\n")

    trial_durations <- aoi_timepoints %>%
      group_by(trial_id) %>%
      summarise(trial_duration = (max(t_norm) - min(t_norm)) / 1000.0)

    print(paste("Average trial duration in seconds:", mean(trial_durations$trial_duration) %>% round(digits = 2)))
    print(paste("Shortest trial duration in seconds:", min(trial_durations$trial_duration)))
    print(paste("Longest trial duration in seconds:", max(trial_durations$trial_duration)))
    
    hist(trial_durations$trial_duration)

    # AOI distribution
    cat("\n------ AOI Distribution ------\n")
    aoi_counts <- table(aoi_timepoints$aoi)
    aoi_pcts <- round(prop.table(aoi_counts) * 100, 1)
    for (label in names(aoi_counts)) {
      print(paste0(label, ": ", aoi_counts[[label]], " (", aoi_pcts[[label]], "%)"))
    }

    # XY timepoints NA summary
    if (length(xy_timepoints) != 1 || !is.na(xy_timepoints)) {
      cat("\n------ XY Timepoints NA Summary ------\n")
      n_xy <- nrow(xy_timepoints)
      n_both_na <- sum(is.na(xy_timepoints$x) & is.na(xy_timepoints$y))
      n_partial_na <- sum(xor(is.na(xy_timepoints$x), is.na(xy_timepoints$y)))
      n_both_present <- sum(!is.na(xy_timepoints$x) & !is.na(xy_timepoints$y))
      print(paste0("Both present: ", n_both_present, " (", round(n_both_present / n_xy * 100, 1), "%)"))
      print(paste0("One NA: ", n_partial_na, " (", round(n_partial_na / n_xy * 100, 1), "%)"))
      print(paste0("Both NA: ", n_both_na, " (", round(n_both_na / n_xy * 100, 1), "%)"))

      if (any(!is.na(administrations$monitor_size_x) & !is.na(administrations$monitor_size_y))) {
        xy_with_mon <- xy_timepoints %>%
          left_join(administrations %>% select(administration_id, monitor_size_x, monitor_size_y),
                    by = join_by(administration_id))
        n_offscreen <- sum(!is.na(xy_with_mon$x) & !is.na(xy_with_mon$y) &
                           !is.na(xy_with_mon$monitor_size_x) &
                           (xy_with_mon$x < 0 | xy_with_mon$x > xy_with_mon$monitor_size_x |
                            xy_with_mon$y < 0 | xy_with_mon$y > xy_with_mon$monitor_size_y))
        print(paste0("Off-screen: ", n_offscreen, " / ", n_xy, " (", round(n_offscreen / n_xy * 100, 1), "%)"))
      }
    }

    # CDI data
    if (cdi_expected) {
      # a bit hacky, but the unpacking function works best with data read in
      # from the csv format to prevent NA vs character issues
      subjects_ <- read.csv(here(output_path, "subjects.csv"))
      sad <- subjects_ %>%
        filter(!is.na(subject_aux_data)) %>%
        dplyr::select(lab_subject_id, subject_aux_data) %>%
        peekbankr::unpack_aux_data() %>%
        tidyr::unnest(subject_aux_data)

      if (("cdi_responses" %in% colnames(sad))) {
        cdi <- sad %>%
          dplyr::filter(sapply(.data[["cdi_responses"]], class) == "data.frame") %>%
          tidyr::unnest(cdi_responses)

        cat("\n------ CDI Data Summary ------\n")

        print(cdi %>%
          group_by(measure, language, instrument_type) %>%
          summarize(
            count = n(),
            min_rawscore = min(rawscore, na.rm = TRUE),
            max_rawscore = max(rawscore, na.rm = TRUE),
            avg_rawscore = mean(rawscore, na.rm = TRUE)
          )) %>% ungroup()
      }
    }
    report_cdi_items(output_path, administrations, trials, aoi_timepoints)

    # exclusion info
    cat("\n------ Exclusion info ------\n")
    print(paste("Percentage of excluded trials:", as.character(round(mean(trials$excluded) * 100, digits = 2)), "%"))
    print(paste("These exclusion reasons are present:", as.character(paste(na.omit(unique(trials$exclusion_reason)), collapse = ", "))))


    cat("\n\n------ Plotting... ------\n")

    # Accuracy info and accuracy plotting prep (Part 1)
    # adapted from
    # https://github.com/mzettersten/peekbank-vignettes/blob/main/peekbank_items/peekbank_item_vignette.Rmd

    # build lookup tables
    trial_info <- trials %>%
      left_join(trial_types %>% select(trial_type_id, target_id, condition), by = join_by(trial_type_id)) %>%
      left_join(stimuli %>% select(stimulus_id, english_stimulus_label), by = c("target_id" = "stimulus_id")) %>%
      select(trial_id, target_id, english_stimulus_label, excluded, condition)

    admin_subj <- administrations %>%
      select(administration_id, subject_id)

    #### PARAMETERS TO SET ####
    # critical window dimensions roughly consistent with e.g., Swingley & Aslin, 2002
    t_min <- 300
    t_max <- 2000
    # proportion missing trials threshold (any trial in which over half of the critical window missing is looking data is excluded )
    # max_prop_missing <- 0.5
    # add baseline window for computing baseline-corrected means
    baseline_window <- c(-2000, 0)
    # minimum baseline duration in ms
    min_baseline <- 500


    # Aggregate, then join metadata
    by_trial_means <- aoi_timepoints %>%
      # window of analysis
      filter(t_norm >= t_min, t_norm <= t_max) %>%
      group_by(administration_id, trial_id) %>%
      summarise(
        prop_target_looking = sum(aoi == "target", na.rm = TRUE) /
          (sum(aoi == "target", na.rm = TRUE) +
            sum(aoi == "distractor", na.rm = TRUE)),
        prop_missing = mean(aoi %in% c("missing", "other"), na.rm = TRUE),
        .groups = "drop"
      ) %>%
      left_join(admin_subj, by = join_by(administration_id)) %>%
      left_join(trial_info %>% select(trial_id, english_stimulus_label), by = join_by(trial_id)) %>%
      rename(target_label = english_stimulus_label)

    # compute baseline looking (for baseline-corrected means)
    by_trial_baseline <- aoi_timepoints %>%
      # window of analysis
      filter(t_norm >= baseline_window[1], t_norm <= baseline_window[2]) %>%
      # bin ages (can adjust size of age bins here)
      group_by(administration_id, trial_id) %>%
      summarise(
        baseline_n = n(),
        baseline_ms = baseline_n * 25,
        baseline_looking = sum(aoi == "target", na.rm = TRUE) /
          (sum(aoi == "target", na.rm = TRUE) +
            sum(aoi == "distractor", na.rm = TRUE)),
        prop_baseline_missing = mean(aoi %in% c("missing", "other"), na.rm = TRUE),
        .groups = "drop"
      ) %>%
      left_join(admin_subj, by = join_by(administration_id)) %>%
      left_join(trial_info %>% select(trial_id, english_stimulus_label), by = join_by(trial_id)) %>%
      rename(target_label = english_stimulus_label)
    # remove trials with insufficient looking to target or distractor
    # filter(prop_baseline_missing<=max_prop_missing& baseline_ms>=500)

    # combine
    by_trial_target_means <- by_trial_means %>%
      left_join(by_trial_baseline, by = join_by(subject_id, trial_id, target_label)) %>%
      mutate(corrected_target_looking = prop_target_looking - baseline_looking)

    by_subj_item_means <- by_trial_target_means %>%
      group_by(subject_id, target_label) %>%
      summarise(
        trial_num = n(),
        avg_target_looking = mean(prop_target_looking, na.rm = TRUE),
        avg_corrected_target_looking = mean(corrected_target_looking, na.rm = TRUE),
        .groups = "drop"
      )

    by_subj_means <- by_trial_target_means %>%
      group_by(subject_id) %>%
      summarise(
        trial_num = n(),
        avg_target_looking = mean(prop_target_looking, na.rm = TRUE),
        avg_corrected_target_looking = mean(corrected_target_looking, na.rm = TRUE),
        .groups = "drop"
      )

    by_item_means <- by_subj_item_means %>%
      group_by(target_label) %>%
      summarise(
        subj_n = n(),
        target_looking = mean(avg_target_looking, na.rm = TRUE),
        corrected_looking = mean(avg_corrected_target_looking, na.rm = TRUE),
        .groups = "drop"
      )

    rm(by_trial_means, by_trial_baseline, by_trial_target_means)
    gc(verbose = FALSE)

    # show a timecourse plot for the looking data

    excluded_trial_ids <- trials %>% filter(as.logical(excluded)) %>% pull(trial_id)

    ##### summarize by subject (really: administrations) ####
    summarize_by_subj <- aoi_timepoints %>%
      filter(!(trial_id %in% excluded_trial_ids)) %>%
      mutate(aoi_new = case_when(
        aoi == "target" ~ 1,
        aoi == "distractor" ~ 0,
        TRUE ~ NA_real_
      )) %>%
      group_by(administration_id, t_norm) %>%
      summarize(
        N = sum(!is.na(aoi_new)),
        mean_accuracy = mean(aoi_new, na.rm = TRUE),
        .groups = "drop"
      )

    #### summarize across subjects ####
    n_administrations <- n_distinct(administrations$administration_id)

    summarize_across_subj <- summarize_by_subj %>%
      group_by(t_norm) %>%
      summarize(
        N = sum(!is.na(mean_accuracy)),
        accuracy = mean(mean_accuracy, na.rm = TRUE),
        sd_accuracy = sd(mean_accuracy, na.rm = TRUE),
        .groups = "drop"
      )

    # plot (remove data points where not a lot of subjects contributed, to avoid discontinuities in the slope)
    suppressMessages(plot(ggplot(filter(summarize_across_subj, N > n_administrations / 3), aes(t_norm, accuracy)) +
      geom_line(data = filter(summarize_by_subj, N > 9), aes(y = mean_accuracy, color = as.factor(administration_id), group = as.factor(administration_id)), alpha = 0.2) +
      geom_line() +
      geom_smooth(method = "gam", se = FALSE) +
      geom_vline(xintercept = 0) +
      geom_vline(xintercept = 300, linetype = "dotted") +
      geom_hline(yintercept = 0.5, linetype = "dashed") +
      theme(legend.position = "none")))

    print("Plotted proportional target looking timecourse averaged over the entire sample.")

    #### by condition plotting (only if applicable) ####

    trial_conditions <- trial_info %>%
      filter(!is.na(condition)) %>%
      select(trial_id, condition)

    if (nrow(trial_conditions) > 0) {
      ##### summarize by subject by condition ####
      summarize_by_subj_by_condition <- aoi_timepoints %>%
        filter(!(trial_id %in% excluded_trial_ids)) %>%
        inner_join(trial_conditions, by = join_by(trial_id)) %>%
        mutate(aoi_new = case_when(
          aoi == "target" ~ 1,
          aoi == "distractor" ~ 0,
          TRUE ~ NA_real_
        )) %>%
        group_by(administration_id, condition, t_norm) %>%
        summarize(
          N = sum(!is.na(aoi_new)),
          mean_accuracy = mean(aoi_new, na.rm = TRUE),
          .groups = "drop"
        )

      #### summarize across subjects ####
      summarize_across_subj_by_condition <- summarize_by_subj_by_condition %>%
        group_by(condition, t_norm) %>%
        summarize(
          N = sum(!is.na(mean_accuracy)),
          accuracy = mean(mean_accuracy, na.rm = TRUE),
          sd_accuracy = sd(mean_accuracy, na.rm = TRUE),
          se_accuracy = sd_accuracy / sqrt(N),
          .groups = "drop"
        )

      if (length(na.omit(unique(summarize_across_subj_by_condition$condition))) >= 2) {
        suppressMessages(plot(ggplot(filter(summarize_across_subj_by_condition, t_norm > -500 & t_norm <= 3500), aes(x = t_norm, y = accuracy, color = condition, group = condition)) +
          geom_smooth(data = filter(summarize_by_subj_by_condition, t_norm > -500 & t_norm <= 3500), aes(y = mean_accuracy), method = "gam") +
          geom_errorbar(aes(ymin = accuracy - se_accuracy, ymax = accuracy + se_accuracy), width = 0) +
          geom_point() +
          geom_vline(xintercept = 0) +
          geom_vline(xintercept = 300, linetype = "dotted") +
          geom_hline(yintercept = 0.5, linetype = "dashed")))

        print("Plotted proportional target looking timecourse for multiple conditions.")
      }

      rm(summarize_by_subj_by_condition, summarize_across_subj_by_condition)
      gc(verbose = FALSE)
    }

    suppressMessages(plot(ggplot(by_subj_means, aes(avg_target_looking)) +
      geom_histogram() +
      geom_vline(xintercept = 0.5, linetype = "dashed") +
      xlab("Proportion Target Looking") +
      theme_bw() +
      ylab("Number of Subjects")))
    print("Plotted proportional target looking information on a per-subject-level.")

    suppressMessages(plot(ggplot(by_subj_item_means, aes(reorder(target_label, avg_target_looking, mean), avg_target_looking, color = target_label)) +
      geom_hline(yintercept = 0.5, linetype = "dashed") +
      geom_boxplot() +
      # geom_point()+
      theme(legend.position = "none") +
      theme(axis.text.x = element_text(angle = 90, size = 10, vjust = 0.5)) +
      xlab("Target Label") +
      ylab("Proportion Target Looking")))
    print("Plotted proportional target looking information on a per-item-level.")

    # XY gaze plot: colors from aoi_timepoints (not bounding box geometry),
    # so mismatches between boxes and AOI classifications are visible
    has_xy <- is.data.frame(xy_timepoints) && nrow(xy_timepoints) > 0 &&
      any(!is.na(xy_timepoints$x))
    has_aoi_boxes <- is.data.frame(aoi_region_sets) && nrow(aoi_region_sets) > 0 &&
      any(!is.na(aoi_region_sets$l_x_min))

    if (has_xy) {
      # map aoi (target/distractor) + target_side -> screen side for coloring
      xy_joined <- xy_timepoints %>%
        filter(!is.na(x)) %>%
        left_join(aoi_timepoints %>% select(trial_id, administration_id, t_norm, aoi),
                  by = join_by(trial_id, administration_id, t_norm)) %>%
        left_join(trials %>% select(trial_id, trial_type_id), by = join_by(trial_id)) %>%
        left_join(trial_types %>% select(trial_type_id, target_side), by = join_by(trial_type_id)) %>%
        mutate(
          gaze_label = case_when(
            aoi == "target" & target_side == "left" ~ "left_target",
            aoi == "distractor" & target_side == "left" ~ "right_distractor",
            aoi == "target" & target_side == "right" ~ "right_target",
            aoi == "distractor" & target_side == "right" ~ "left_distractor",
            TRUE ~ "none"
          )
        )

      # subsample to keep plotting fast
      xy_sample <- xy_joined %>%
        slice_sample(n = min(50000, nrow(xy_joined)))

      monitor_x <- max(c(administrations$monitor_size_x), na.rm = TRUE)
      monitor_y <- max(c(administrations$monitor_size_y), na.rm = TRUE)
      x_limit <- if (is.finite(monitor_x) && monitor_x > 0) monitor_x else NA
      y_limit <- if (is.finite(monitor_y) && monitor_y > 0) monitor_y else NA

      p <- ggplot() +
        geom_point(data = xy_sample,
                   aes(x = x, y = y, color = gaze_label),
                   alpha = 0.3, size = 0.5) +
        scale_color_manual(values = c(
          "left_target" = "darkblue", "left_distractor" = "lightblue",
          "right_target" = "red", "right_distractor" = "orange",
          "none" = "green"
        )) +
        guides(color = guide_legend(override.aes = list(alpha = 1, size = 2))) +
        coord_fixed() +
        theme_bw() +
        labs(x = "X", y = "Y", color = "Gaze")

      if (has_aoi_boxes) {
        # reshape l_x_min/l_x_max/... columns into one row per box for geom_rect
        aoi_boxes <- aoi_region_sets %>%
          tidyr::pivot_longer(cols = everything() & !aoi_region_set_id,
                              names_to = c("side", "axis", "bound"),
                              names_pattern = "(l|r)_(x|y)_(min|max)") %>%
          tidyr::pivot_wider(names_from = c(axis, bound), values_from = value) %>%
          mutate(side_label = ifelse(side == "l", "left", "right"))

        aoi_x_max <- max(c(aoi_region_sets$l_x_max, aoi_region_sets$r_x_max), na.rm = TRUE)
        aoi_y_max <- max(c(aoi_region_sets$l_y_max, aoi_region_sets$r_y_max), na.rm = TRUE)
        x_limit <- if (!is.na(x_limit)) max(x_limit, aoi_x_max) else NA
        y_limit <- if (!is.na(y_limit)) max(y_limit, aoi_y_max) else NA

        p <- p + geom_rect(data = aoi_boxes,
                           aes(xmin = x_min, xmax = x_max, ymin = y_min, ymax = y_max),
                           fill = NA, color = "black", linewidth = 0.8)
      }

      if (!is.na(x_limit) && !is.na(y_limit)) {
        p <- p + scale_x_continuous(limits = c(0, x_limit)) +
          scale_y_continuous(limits = c(0, y_limit))
      }

      suppressMessages(suppressWarnings(plot(p)))
      print("Plotted XY gaze coordinates.")

      rm(xy_sample, xy_joined, p)
      if (has_aoi_boxes) rm(aoi_boxes)
      gc(verbose = FALSE)
    }

    rm(trial_info, admin_subj, excluded_trial_ids, trial_conditions,
       summarize_by_subj, summarize_across_subj, n_administrations,
       by_subj_means, by_subj_item_means, by_item_means)
    gc(verbose = FALSE)
  }
  
  # ./pbi import --up sets external_peekbank_upload, which behaves as if the
  # script said upload = TRUE (regardless of what flag the script set)
  if(upload || exists("external_peekbank_upload")){
    # run_all() uploads every dataset at the end, so the scripts it runs should not
    if (!exists("external_block_peekbank_separate_upload")) {
      if(length(result$errors) == 0 && length(result$warnings) == 0){
        upload_redivis(dataset_name)
      }else{
        print("Not uploading dataset as the validation failed")
      }
    }
  }
}
