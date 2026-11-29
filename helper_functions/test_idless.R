# Script to ensure that the idless import does not introduce artefacts compared to legacy
# Compares idless (digest-based) and legacy import outputs for every dataset that
# has both versions of an import script: data/<dataset>/import.R and
# data/<dataset>/legacy/import_legacy.R.
#
# The two approaches don't necessarily assign integer IDs (subject_id, stimulus_id, etc.)
# in the same order, so we can't compare them directly. Instead, we replace all
# IDs with natural keys and compare those.
#
# The natural keys we use are the same we use in group_by() calls in digest.dataset()
# (idless_import.R) that feed into cur_group_id() for ID assignment:
#   subjects:        lab_subject_id
#
#   administrations: lab_subject_id + session_num
#
#   stimuli:         original_stimulus_label + english_stimulus_label +
#                    stimulus_novelty + stimulus_image_path + lab_stimulus_id +
#                    image_description + image_description_source
#                    (all columns except stimulus_id, dataset_id, stimulus_aux_data)
#
#   trial_types:     full_phrase + full_phrase_language + point_of_disambiguation +
#                    target_side + lab_trial_id + condition + vanilla_trial +
#                    target_id + distractor_id (resolved to stimulus natural keys) +
#                    aoi_region_set_id (resolved to the region bounds)
#
#   trials:          administration_id + trial_type_id + trial_order
#                    (first two resolved to their natural keys)
#
#
# *_aux_data is compared by its parsed content, as hand-written JSON orders fields and
# entries differently. x/y may differ by up to a pixel, as legacy imports often
# truncate them to whole pixels.

library(here)
library(tidyverse)
library(glue)

ALL_TABLES <- c("datasets", "subjects", "stimuli", "administrations",
                "trial_types", "trials", "aoi_timepoints",
                "aoi_region_sets", "xy_timepoints")

# each import runs in its own R process, as a package one script attaches can change
# what another does (ronfard's legacy import attaches rjson, whose toJSON() then
# masks jsonlite's in later scripts)
run_import <- function(script_path) {
  callr::r(
    function(script) {
      global_block_peekbank_summary <- TRUE
      # nested source() calls share the same environment
      source <- function(file, local = parent.frame(), ...) base::source(file, local = local, ...)
      source(script, local = TRUE)
    },
    args = list(script = script_path),
    show = TRUE
  )
}

# sorts object fields and array entries so that equal content gives equal strings
canonical_json <- function(json) {
  sort_content <- function(x) {
    if (!is.list(x)) return(x)
    x <- lapply(x, sort_content)
    if (is.null(names(x))) x[order(map_chr(x, ~ jsonlite::toJSON(.x, auto_unbox = TRUE)))] else x[order(names(x))]
  }
  map_chr(json, function(j) {
    if (is.na(j)) return(NA_character_)
    as.character(jsonlite::toJSON(sort_content(jsonlite::fromJSON(j, simplifyVector = FALSE)), auto_unbox = TRUE, digits = NA))
  })
}

read_processed <- function(dataset_name) {
  path <- here("data", dataset_name, "processed_data")
  ALL_TABLES %>%
    set_names() %>%
    map(function(tbl) { f <- here(path, paste0(tbl, ".csv")); if (file.exists(f)) read_csv(f, show_col_types = FALSE) }) %>%
    compact() %>%
    map(~ mutate(.x, across(ends_with("_aux_data"), canonical_json)))
}

denormalize <- function(tables) {
  subj <- tables$subjects %>% select(subject_id, lab_subject_id)
  stim <- tables$stimuli %>% select(stimulus_id, original_stimulus_label, stimulus_image_path)
  admin <- tables$administrations %>%
    left_join(subj, by = "subject_id") %>%
    select(administration_id, lab_subject_id)

  # resolve stimulus IDs to labels + image paths
  tt <- tables$trial_types %>%
    left_join(stim %>% rename(target_label = original_stimulus_label, target_image = stimulus_image_path),
              by = c("target_id" = "stimulus_id")) %>%
    left_join(stim %>% rename(distractor_label = original_stimulus_label, distractor_image = stimulus_image_path),
              by = c("distractor_id" = "stimulus_id")) %>%
    select(-target_id, -distractor_id, -dataset_id)

  # resolve the AOI region set to its bounds
  if (!is.null(tables$aoi_region_sets)) {
    tt <- tt %>% left_join(tables$aoi_region_sets, by = "aoi_region_set_id")
  }
  tt <- tt %>% select(-aoi_region_set_id)

  tr <- tables$trials %>%
    left_join(tt, by = "trial_type_id") %>%
    select(-trial_type_id)

  # each table is sorted by its natural keys, then by all columns to break ties
  list(
    datasets = tables$datasets %>%
      select(-dataset_id),

    subjects = tables$subjects %>%
      select(-subject_id) %>%
      arrange(lab_subject_id, across(everything())),

    stimuli = tables$stimuli %>%
      select(-stimulus_id, -dataset_id) %>%
      arrange(original_stimulus_label, stimulus_image_path, across(everything())),

    administrations = tables$administrations %>%
      left_join(subj, by = "subject_id") %>%
      select(-administration_id, -subject_id, -dataset_id) %>%
      arrange(lab_subject_id, across(everything())),

    trial_types = tt %>%
      select(-trial_type_id) %>%
      arrange(full_phrase, point_of_disambiguation, target_side, target_label, distractor_label, across(everything())),

    # trials has no administration_id column, so we recover lab_subject_id
    # through the trial_id -> administration_id mapping in aoi_timepoints
    trials = tr %>%
      left_join(
        tables$aoi_timepoints %>%
          distinct(trial_id, administration_id) %>%
          left_join(admin, by = "administration_id") %>%
          select(trial_id, lab_subject_id),
        by = "trial_id"
      ) %>%
      select(-trial_id) %>%
      arrange(lab_subject_id, trial_order, across(everything())),

    aoi_timepoints = tables$aoi_timepoints %>%
      left_join(tr, by = "trial_id") %>%
      left_join(admin, by = "administration_id") %>%
      select(-trial_id, -administration_id, -aoi_timepoint_id) %>%
      arrange(lab_subject_id, trial_order, t_norm, across(everything())),

    xy_timepoints = if (!is.null(tables$xy_timepoints)) {
      tables$xy_timepoints %>%
        left_join(tr, by = "trial_id") %>%
        left_join(admin, by = "administration_id") %>%
        select(-trial_id, -administration_id, -xy_timepoint_id) %>%
        arrange(lab_subject_id, trial_order, t_norm, across(everything()))
    }
  ) %>%
    compact()
}

compare_tables <- function(a, b) {
  if (is.null(a) || is.null(b))
    return(glue("Only written by the {if (is.null(a)) 'legacy' else 'idless'} import"))
  if (nrow(a) != nrow(b))
    return(glue("Row count: idless={nrow(a)}, legacy={nrow(b)}"))

  errors <- character()
  for (col in intersect(names(a), names(b))) {
    va <- a[[col]]; vb <- b[[col]]
    # numeric: use tolerance for floating point; otherwise: compare as strings,
    # with NA as its own value so NA on one side only counts as a difference
    tolerance <- if (col %in% c("x", "y")) 1 else 1e-10
    diffs <- if (is.numeric(va) && is.numeric(vb))
      which(abs(va - vb) > tolerance | xor(is.na(va), is.na(vb)))
    else
      which(coalesce(as.character(va), "<NA>") != coalesce(as.character(vb), "<NA>"))

    if (length(diffs) > 0) {
      i <- diffs[1]
      errors <- c(errors, glue("'{col}': {length(diffs)} diffs (row {i}: '{va[i]}' vs '{vb[i]}')"))
    }
  }
  errors
}

test_datasets <- list.files(here("data")) %>%
  keep(~ file.exists(here("data", .x, "legacy", "import_legacy.R")))

results <- test_datasets %>% map(function(ds) {
  cat(glue("\n===== {ds} ====="), "\n")

  idless_path <- here("data", ds, "import.R")
  legacy_path <- here("data", ds, "legacy", "import_legacy.R")

  # legacy first, so processed_data is left with the output of the import in use
  cat("Running legacy import...\n")
  tryCatch(run_import(legacy_path), error = function(e) cat("ERROR:", conditionMessage(e), "\n"))
  legacy <- read_processed(ds) %>% denormalize()

  cat("Running idless import...\n")
  tryCatch(run_import(idless_path), error = function(e) cat("ERROR:", conditionMessage(e), "\n"))
  idless <- read_processed(ds) %>% denormalize()

  union(names(idless), names(legacy)) %>% map(function(name) {
    errs <- compare_tables(idless[[name]], legacy[[name]])
    if (length(errs) == 0) cat(glue("PASS [{name}]"), "\n")
    else cat(glue("FAIL [{name}]: {paste(errs, collapse = '; ')}"), "\n")
    tibble(dataset = ds, table = name, passed = length(errs) == 0)
  }) %>% list_rbind()
}) %>% list_rbind()

cat(glue("\n===== {if (all(results$passed)) 'ALL PASSED' else 'SOME FAILED'} ====="), "\n")
