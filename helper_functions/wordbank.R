# The words of one Wordbank form, as Wordbank prints them, with their ids
wordbank_word_list <- function(language, form, version) {
  if (is.na(version) || version == "current") {
    stop("Name a Wordbank release, e.g. \"v3.4\", not ", version)
  }
  items <- wordbankr::get_item_data(language, form, version = version)
  # wordbankr returns NULL instead of failing when it can't reach Redivis
  if (is.null(items)) stop("Could not read Wordbank ", version)
  items %>%
    filter(item_kind == "word") %>%
    select(wordbank_item_id = item_id, item = item_definition)
}
