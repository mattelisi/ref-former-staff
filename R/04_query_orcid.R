orcid_headers <- list(Accept = "application/vnd.orcid+json")

orcid_search_query <- function(researcher) {
  parts <- unlist(strsplit(title_case_name(researcher$researcher_name), "\\s+"))
  if (length(parts) < 2) {
    return(researcher$researcher_name)
  }
  paste0('given-names:"', parts[[1]], '" AND family-name:"', parts[[length(parts)]], '"')
}

orcid_count_results <- function(body) {
  parsed <- jsonlite::fromJSON(body, simplifyVector = FALSE)
  length(parsed$`expanded-result` %||% list())
}

orcid_search <- function(researcher) {
  query <- orcid_search_query(researcher)
  url <- build_url("https://pub.orcid.org/v3.0/expanded-search/", list(q = query, rows = MAX_AUTHOR_PROFILES))
  response <- safe_api_get(
    url, researcher$researcher_name, "ORCID", "expanded_search",
    headers = orcid_headers,
    n_records_fun = orcid_count_results
  )
  parsed <- parse_json_body(response)
  results <- parsed$`expanded-result` %||% list()
  if (length(results) == 0) {
    return(tibble::tibble())
  }
  purrr::map_dfr(results, function(x) {
    tibble::tibble(
      orcid_id = null_coalesce(x$`orcid-id`),
      given_names = null_coalesce(x$`given-names`),
      family_names = null_coalesce(x$`family-names`),
      credit_name = null_coalesce(x$`credit-name`),
      institution = scalar_chr(x$`institution-name`),
      status_code = response$status_code,
      api_url = response$url
    )
  }) |>
    dplyr::filter(grepl("^[0-9]{4}(-[0-9]{4}){2}-[0-9]{3}[0-9X]$", orcid_id))
}

orcid_fetch_works <- function(researcher, orcid_id) {
  url <- paste0("https://pub.orcid.org/v3.0/", orcid_id, "/works")
  response <- safe_api_get(
    url, researcher$researcher_name, "ORCID", "works",
    headers = orcid_headers,
    n_records_fun = function(body) {
      parsed <- jsonlite::fromJSON(body, simplifyVector = FALSE)
      length(null_coalesce(parsed$group, list()))
    }
  )
  parsed <- parse_json_body(response)
  list(groups = null_coalesce(parsed$group, list()), response = response)
}

orcid_external_ids <- function(summary) {
  ids <- summary$`external-ids`$`external-id` %||% list()
  if (length(ids) == 0) {
    return(tibble::tibble(type = character(), value = character(), url = character()))
  }
  values <- purrr::map(ids, function(x) {
    tibble::tibble(
      type = tolower(null_coalesce(x$`external-id-type`)),
      value = null_coalesce(x$`external-id-value`),
      url = null_coalesce(x$`external-id-url`$value)
    )
  })
  dplyr::bind_rows(values)
}

orcid_work_summary_to_record <- function(summary, researcher, orcid_profile, response) {
  title <- null_coalesce(summary$title$title$value)
  subtitle <- null_coalesce(summary$title$subtitle$value)
  full_title <- scalar_chr(c(title, subtitle), collapse = ": ")
  ids <- orcid_external_ids(summary)
  doi <- ids$value[ids$type == "doi"][1]
  pmid <- ids$value[ids$type == "pmid"][1]
  pmcid <- ids$value[ids$type == "pmc"][1]
  source_name <- null_coalesce(summary$source$`source-name`$value)
  date_info <- if (!is.null(summary$`publication-date`)) {
    date_from_parts(
      c(
        summary$`publication-date`$year$value,
        summary$`publication-date`$month$value,
        summary$`publication-date`$day$value
      ),
      "ORCID publication-date"
    )
  } else {
    date_from_string(NA_character_, "ORCID publication-date unavailable")
  }
  profile_name <- scalar_chr(c(orcid_profile$credit_name, paste(orcid_profile$given_names, orcid_profile$family_names)))
  make_record(
    researcher = researcher,
    source_database = "ORCID",
    source_record_id = scalar_chr(c(doi, pmid, pmcid, null_coalesce(summary$`put-code`))),
    title = full_title,
    authors_string = profile_name,
    date_info = date_info,
    source_query_summary = paste("ORCID public works for", orcid_profile$orcid_id, "matched via expanded-search"),
    source_api_url = response$url,
    source_status_code = response$status_code,
    source_raw_date_fields = jsonlite::toJSON(summary$`publication-date` %||% list(), auto_unbox = TRUE),
    journal_or_venue = null_coalesce(summary$`journal-title`$value),
    publisher = source_name,
    publication_type = null_coalesce(summary$type),
    doi = doi,
    pmid = pmid,
    pmcid = pmcid,
    orcid_id = orcid_profile$orcid_id,
    orcid_url = paste0("https://orcid.org/", orcid_profile$orcid_id),
    landing_page_url = scalar_chr(ids$url),
    affiliations_string = orcid_profile$institution
  )
}

query_orcid <- function(researchers) {
  cli::cli_inform("Querying ORCID public API")
  if (nzchar(Sys.getenv("ORCID_CLIENT_ID")) || nzchar(Sys.getenv("ORCID_CLIENT_SECRET"))) {
    cli::cli_inform("ORCID_CLIENT_ID/ORCID_CLIENT_SECRET are set, but this workflow uses only the public ORCID API and does not request OAuth tokens.")
  }
  all_records <- list()
  for (i in seq_len(nrow(researchers))) {
    researcher <- researchers[i, ]
    profiles <- orcid_search(researcher)
    if (nrow(profiles) == 0) {
      next
    }
    for (j in seq_len(nrow(profiles))) {
      works <- orcid_fetch_works(researcher, profiles$orcid_id[[j]])
      if (length(works$groups) == 0) {
        next
      }
      summaries <- purrr::map(works$groups, function(g) {
        null_coalesce(g$`work-summary`[[1]], list())
      })
      summaries <- summaries[lengths(summaries) > 0]
      if (length(summaries) == 0) {
        next
      }
      all_records[[length(all_records) + 1L]] <- purrr::map_dfr(
        summaries,
        orcid_work_summary_to_record,
        researcher = researcher,
        orcid_profile = profiles[j, ],
        response = works$response
      )
    }
  }
  if (length(all_records) == 0) empty_records() else dplyr::bind_rows(all_records)
}
