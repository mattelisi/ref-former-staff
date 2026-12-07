add_deduplication_keys <- function(raw_records) {
  raw_records |>
    dplyr::mutate(
      doi = normalize_doi(doi),
      pmid = normalize_id(pmid),
      pmcid = normalize_id(pmcid),
      openalex_work_id = normalize_id(openalex_work_id),
      semantic_scholar_paper_id = normalize_id(semantic_scholar_paper_id),
      title_norm = normalize_title(title),
      deduplication_key = dplyr::case_when(
        !is.na(doi) ~ paste0("doi:", doi),
        !is.na(pmid) ~ paste0("pmid:", pmid),
        !is.na(pmcid) ~ paste0("pmcid:", pmcid),
        !is.na(openalex_work_id) ~ paste0("openalex:", openalex_work_id),
        !is.na(semantic_scholar_paper_id) ~ paste0("semantic_scholar:", semantic_scholar_paper_id),
        !is.na(title_norm) & !is.na(publication_year) ~ paste0("title_year:", title_norm, ":", publication_year),
        TRUE ~ paste0("source:", source_database, ":", source_record_id)
      )
    ) |>
    dplyr::select(-title_norm)
}

first_non_empty <- function(x) {
  x <- x[!is.na(x) & nzchar(as.character(x))]
  if (length(x) == 0) NA_character_ else as.character(x[[1]])
}

longest_non_empty <- function(x) {
  x <- x[!is.na(x) & nzchar(as.character(x))]
  if (length(x) == 0) NA_character_ else x[[which.max(nchar(x))]]
}

combine_unique <- function(x) {
  x <- unlist(strsplit(paste(stats::na.omit(as.character(x)), collapse = "; "), "\\s*;\\s*"))
  x <- unique(x[!is.na(x) & nzchar(x)])
  if (length(x) == 0) NA_character_ else paste(x, collapse = "; ")
}

any_true <- function(x) {
  any(x %in% TRUE, na.rm = TRUE)
}

all_true <- function(x) {
  all(x %in% TRUE, na.rm = TRUE)
}

field_conflicts <- function(df, fields) {
  notes <- purrr::map_chr(fields, function(field) {
    vals <- unique(stats::na.omit(as.character(df[[field]])))
    vals <- vals[nzchar(vals)]
    if (length(vals) > 1) {
      paste0(field, " conflict: ", paste(vals, collapse = " | "))
    } else {
      NA_character_
    }
  })
  combine_unique(notes)
}

dedup_confidence <- function(row) {
  has_multi_source <- length(strsplit(row$sources, "; ", fixed = TRUE)[[1]]) >= 2
  has_matched_author <- !is.na(row$matched_author_name) && nzchar(row$matched_author_name)
  has_relevant_affiliation <- nzchar(INSTITUTION_NAME) && has_matched_author &&
    stringr::str_detect(row$affiliations_string %||% "", stringr::fixed(INSTITUTION_NAME, ignore_case = TRUE))

  if (!isTRUE(row$is_within_eligibility_window)) {
    return(c(confidence = "exclude_likely_false_positive", reason = "Record is outside the computed eligibility window or has no usable date."))
  }
  if ((has_multi_source && has_matched_author) || isTRUE(has_relevant_affiliation)) {
    return(c(confidence = "high", reason = "Matched name supported by multiple sources or institution metadata."))
  }
  if (has_multi_source || has_matched_author) {
    return(c(confidence = "medium", reason = "Matched author name and/or cross-source corroboration, but identity still needs review."))
  }
  c(confidence = "low", reason = "Candidate was retrieved by source query but lacks author disambiguation evidence.")
}

merge_group <- function(df) {
  df <- df |>
    dplyr::arrange(dplyr::desc(!is.na(doi)), dplyr::desc(!is.na(pmid)), dplyr::desc(!is.na(publication_date_best)))

  notes <- field_conflicts(df, c("title", "publication_date_best", "publication_year", "journal_or_venue", "publisher"))
  source_count <- dplyr::n_distinct(paste(df$source_database, df$source_record_id))
  within <- any_true(df$is_within_eligibility_window)
  manual_date <- any_true(df$manual_date_check_required)
  manual_reasons <- combine_unique(c(df$manual_review_reason, if (!is.na(notes)) "deduplication conflicts require checking"))

  merged <- tibble::tibble(
    researcher_name = first_non_empty(df$researcher_name),
    employment_end_date = first_non_empty(df$employment_end_date),
    eligibility_start_date = first_non_empty(df$eligibility_start_date),
    eligibility_end_date = first_non_empty(df$eligibility_end_date),
    is_within_eligibility_window = within,
    manual_date_check_required = manual_date,
    manual_review_required = any_true(df$manual_review_required) || !is.na(notes),
    manual_review_reason = manual_reasons,
    match_confidence = first_non_empty(df$match_confidence),
    match_reason = combine_unique(df$match_reason),
    title = longest_non_empty(df$title),
    authors_string = longest_non_empty(df$authors_string),
    matched_author_name = first_non_empty(df$matched_author_name),
    matched_author_position = suppressWarnings(as.integer(first_non_empty(df$matched_author_position))),
    publication_date_best = first_non_empty(df$publication_date_best),
    publication_year = suppressWarnings(as.integer(first_non_empty(df$publication_year))),
    date_source_field = combine_unique(df$date_source_field),
    date_precision = first_non_empty(df$date_precision),
    journal_or_venue = longest_non_empty(df$journal_or_venue),
    publisher = first_non_empty(df$publisher),
    publication_type = combine_unique(df$publication_type),
    doi = first_non_empty(df$doi),
    pmid = first_non_empty(df$pmid),
    pmcid = first_non_empty(df$pmcid),
    openalex_work_id = combine_unique(df$openalex_work_id),
    openalex_author_id = combine_unique(df$openalex_author_id),
    orcid_id = combine_unique(df$orcid_id),
    semantic_scholar_paper_id = combine_unique(df$semantic_scholar_paper_id),
    semantic_scholar_author_id = combine_unique(df$semantic_scholar_author_id),
    crossref_url = combine_unique(df$crossref_url),
    pubmed_url = combine_unique(df$pubmed_url),
    openalex_url = combine_unique(df$openalex_url),
    orcid_url = combine_unique(df$orcid_url),
    semantic_scholar_url = combine_unique(df$semantic_scholar_url),
    landing_page_url = combine_unique(df$landing_page_url),
    sources = combine_unique(df$source_database),
    source_record_count = source_count,
    source_query_summary = combine_unique(df$source_query_summary),
    source_api_urls = combine_unique(df$source_api_urls),
    deduplication_key = first_non_empty(df$deduplication_key),
    deduplication_notes = notes,
    abstract_available = any_true(df$abstract_available),
    abstract_text = longest_non_empty(df$abstract_text),
    is_retracted = any_true(df$is_retracted),
    open_access_status = combine_unique(df$open_access_status),
    citation_count = suppressWarnings(max(as.integer(df$citation_count), na.rm = TRUE)),
    created_at = now_utc(),
    script_version = SCRIPT_VERSION,
    affiliations_string = combine_unique(df$affiliations_string)
  )
  if (is.infinite(merged$citation_count)) {
    merged$citation_count <- NA_integer_
  }

  conf <- dedup_confidence(merged[1, ])
  merged$match_confidence <- unname(conf[["confidence"]])
  merged$match_reason <- combine_unique(c(merged$match_reason, unname(conf[["reason"]])))
  if (merged$match_confidence != "high") {
    merged$manual_review_required <- TRUE
    merged$manual_review_reason <- combine_unique(c(merged$manual_review_reason, "confidence below high"))
  }
  merged
}

prepare_raw_records <- function(raw_records) {
  if (nrow(raw_records) == 0) {
    return(empty_records())
  }
  raw_records |>
    dplyr::mutate(
      publication_date_best = as.character(publication_date_best),
      source_record_count = 1L
    ) |>
    add_deduplication_keys()
}

deduplicate_records <- function(raw_records) {
  raw_records <- prepare_raw_records(raw_records)
  if (nrow(raw_records) == 0) {
    return(empty_records(final_output_columns))
  }
  raw_records |>
    dplyr::group_by(researcher_name, deduplication_key) |>
    dplyr::group_split(.keep = TRUE) |>
    purrr::map_dfr(merge_group) |>
    dplyr::select(dplyr::all_of(final_output_columns))
}

review_records <- function(deduplicated_records) {
  if (nrow(deduplicated_records) == 0) {
    return(empty_records(final_output_columns))
  }
  deduplicated_records |>
    dplyr::filter(
      is_within_eligibility_window,
      match_confidence %in% c("high", "medium", "low")
    ) |>
    dplyr::arrange(
      researcher_name,
      factor(match_confidence, levels = c("high", "medium", "low")),
      dplyr::desc(source_record_count),
      title
    )
}
