check_wordbank_version <- function(version) {
  if (is.na(version) || version == "current") {
    stop("Name a Wordbank release, e.g. \"v3.4\", not ", version)
  }
}

# The words of one Wordbank form so we can check our items against them (catch typos etc.)
wordbank_word_list <- function(language, form, version) {
  check_wordbank_version(version)
  items <- wordbankr::get_item_data(language, form, version = version)
  # wordbankr returns NULL instead of failing when it can't reach Redivis
  if (is.null(items)) stop("Could not read Wordbank ", version)
  items %>%
    filter(item_kind == "word") %>%
    select(wordbank_item_id = item_id, item = item_definition)
}

# A Wordbank dataset's item-level CDI answers as cdi_items rows (the format we can feed to digest.subject_aux_data),
# with study_internal_id as subject_id (name from perspective of idless import, will turn into lab_subject_id in peekbank
# itself) and each child's forms in test-date order.
#
# we keep dataset_origin_name to link a child to wordbank, which the digest stores once per child
# (its lab_subject_id is wordbank's study_internal_id).
# we query Redivis ourselves as wordbankr can not narrow things to certain datasets of children;
# note: the table ids after the colon stay the same across Wordbank versions.
wordbank_items <- function(dataset_origin_name, version) {
  check_wordbank_version(version)
  wordbank <- DBI::dbConnect(redivis::RedivisDBI(),
    dataset = redivis::redivis$organization("datapages")$dataset("wordbank:627v", version = version))

  items <- tbl(wordbank, "item_responses:e3b4") %>%
    inner_join(tbl(wordbank, "administrations:xb60"), by = c("data_id", "language", "form")) %>%
    inner_join(tbl(wordbank, "children:1g7y"), by = "child_id") %>%
    inner_join(tbl(wordbank, "items:1mzm"), by = c("item_id", "language", "form")) %>%
    filter(dataset_origin_name == .env$dataset_origin_name, item_kind == "word") %>%
    select(dataset_origin_name, subject_id = study_internal_id, child_id, instrument_type = form, language, age, date_of_test,
           data_id, item = item_definition, wordbank_item_id = item_id, understands, produces) %>%
    collect()

  shared <- items %>% distinct(subject_id, child_id) %>% filter(duplicated(subject_id))
  if (nrow(shared) > 0) {
    stop("Several Wordbank children share a study_internal_id in ", dataset_origin_name, ": ",
         paste(unique(shared$subject_id), collapse = ", "))
  }

  items %>%
    arrange(subject_id, date_of_test, data_id, as.integer(sub("item_", "", wordbank_item_id))) %>%
    mutate(instrument_type = tolower(instrument_type), source = "wordbank", wordbank_version = version) %>%
    select(-child_id, -date_of_test, -data_id)
}
