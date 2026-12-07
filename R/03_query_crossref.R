crossref_count_results <- function(body) {
  parsed <- jsonlite::fromJSON(body, simplifyVector = FALSE)
  length(null_coalesce(parsed$message$items, list()))
}

crossref_query_params <- function(researcher, variant, cursor = "*") {
  filter <- paste0(
    "from-pub-date:", researcher$eligibility_start_date,
    ",until-pub-date:", researcher$eligibility_end_date
  )
  query <- list(
    `query.author` = variant,
    filter = filter,
    rows = MAX_RECORDS_PER_QUERY,
    cursor = cursor
  )
  if (!is.na(CONTACT_EMAIL)) {
    query$mailto <- CONTACT_EMAIL
  }
  query
}

crossref_collect_pages <- function(researcher, variant, max_pages = MAX_API_PAGES) {
  cursor <- "*"
  pages <- list()
  for (page in seq_len(max_pages)) {
    url <- build_url("https://api.crossref.org/works", crossref_query_params(researcher, variant, cursor))
    response <- safe_api_get(
      url, researcher$researcher_name, "Crossref", "works",
      n_records_fun = crossref_count_results
    )
    parsed <- parse_json_body(response)
    items <- null_coalesce(parsed$message$items, list())
    if (length(items) == 0) {
      break
    }
    pages[[length(pages) + 1L]] <- list(items = items, response = response, variant = variant)
    next_cursor <- null_coalesce(parsed$message$`next-cursor`)
    if (is.na(next_cursor) || identical(next_cursor, cursor)) {
      break
    }
    cursor <- next_cursor
  }
  pages
}

crossref_best_date <- function(item) {
  if (!is.null(item$published) && !is.null(item$published$`date-parts`)) {
    return(date_from_parts(item$published$`date-parts`[[1]], "Crossref published"))
  }
  if (!is.null(item$`published-online`) && !is.null(item$`published-online`$`date-parts`)) {
    return(date_from_parts(item$`published-online`$`date-parts`[[1]], "Crossref published-online"))
  }
  if (!is.null(item$`published-print`) && !is.null(item$`published-print`$`date-parts`)) {
    return(date_from_parts(item$`published-print`$`date-parts`[[1]], "Crossref published-print"))
  }
  date_from_string(NA_character_, "Crossref date unavailable")
}

crossref_item_to_record <- function(item, researcher, response, variant) {
  authors <- purrr::map_chr(item$author %||% list(), function(a) {
    paste(null_coalesce(a$given, ""), null_coalesce(a$family, "")) |>
      stringr::str_squish()
  })
  affiliations <- purrr::map_chr(item$author %||% list(), function(a) {
    scalar_chr(purrr::map(a$affiliation %||% list(), "name"))
  })
  license_urls <- scalar_chr(purrr::map(item$license %||% list(), "URL"))
  relation <- if (!is.null(item$relation)) jsonlite::toJSON(item$relation, auto_unbox = TRUE) else NA_character_
  make_record(
    researcher = researcher,
    source_database = "Crossref",
    source_record_id = null_coalesce(item$DOI),
    title = scalar_chr(item$title, collapse = " "),
    authors_string = scalar_chr(authors),
    date_info = crossref_best_date(item),
    source_query_summary = paste("Crossref query.author", variant, "filters", researcher$eligibility_start_date, researcher$eligibility_end_date),
    source_api_url = response$url,
    source_status_code = response$status_code,
    source_raw_date_fields = paste("published=", jsonlite::toJSON(item$published %||% list(), auto_unbox = TRUE), "online=", jsonlite::toJSON(item$`published-online` %||% list(), auto_unbox = TRUE), "print=", jsonlite::toJSON(item$`published-print` %||% list(), auto_unbox = TRUE), "relation=", relation),
    journal_or_venue = scalar_chr(item$`container-title`),
    publisher = null_coalesce(item$publisher),
    publication_type = null_coalesce(item$type),
    doi = null_coalesce(item$DOI),
    crossref_url = null_coalesce(item$URL),
    landing_page_url = null_coalesce(item$URL),
    open_access_status = license_urls,
    affiliations_string = scalar_chr(affiliations)
  )
}

query_crossref <- function(researchers) {
  cli::cli_inform("Querying Crossref")
  all_records <- list()
  for (i in seq_len(nrow(researchers))) {
    researcher <- researchers[i, ]
    for (variant in name_variants(researcher$researcher_name)) {
      pages <- crossref_collect_pages(researcher, variant)
      for (page in pages) {
        all_records[[length(all_records) + 1L]] <- purrr::map_dfr(
          page$items,
          crossref_item_to_record,
          researcher = researcher,
          response = page$response,
          variant = page$variant
        )
      }
    }
  }
  if (length(all_records) == 0) empty_records() else dplyr::bind_rows(all_records)
}
