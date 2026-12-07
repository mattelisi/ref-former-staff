openalex_base_query <- function(extra = list()) {
  query <- extra
  if (!is.na(CONTACT_EMAIL)) {
    query$mailto <- CONTACT_EMAIL
  }
  if (nzchar(Sys.getenv("OPENALEX_API_KEY"))) {
    query$api_key <- Sys.getenv("OPENALEX_API_KEY")
  }
  query
}

openalex_count_results <- function(body) {
  parsed <- jsonlite::fromJSON(body, simplifyVector = FALSE)
  length(null_coalesce(parsed$results, list()))
}

openalex_author_search <- function(researcher, variant) {
  url <- build_url(
    "https://api.openalex.org/authors",
    openalex_base_query(list(search = variant, `per-page` = MAX_AUTHOR_PROFILES))
  )
  response <- safe_api_get(
    url, researcher$researcher_name, "OpenAlex", "author_search",
    n_records_fun = openalex_count_results
  )
  parsed <- parse_json_body(response)
  if (length(parsed$results) == 0L) {
    return(tibble::tibble(
      author_id = character(), display_name = character(), works_count = integer(),
      last_known_institution = character(), status_code = integer(), api_url = character()
    ))
  }
  purrr::map_dfr(parsed$results, function(x) {
    tibble::tibble(
      author_id = null_coalesce(x$id),
      display_name = null_coalesce(x$display_name),
      works_count = scalar_int(x$works_count),
      last_known_institution = scalar_chr(purrr::map(x$last_known_institutions %||% list(), "display_name")),
      status_code = response$status_code,
      api_url = response$url
    )
  })
}

openalex_collect_pages <- function(base_url, query, researcher, query_type, max_pages = MAX_API_PAGES) {
  cursor <- "*"
  out <- list()
  for (page in seq_len(max_pages)) {
    url <- build_url(base_url, openalex_base_query(c(query, list(cursor = cursor, `per-page` = 50))))
    response <- safe_api_get(
      url, researcher$researcher_name, "OpenAlex", query_type,
      n_records_fun = openalex_count_results
    )
    parsed <- parse_json_body(response)
    if (is.null(parsed) || is.null(parsed$results) || length(parsed$results) == 0) {
      break
    }
    out[[length(out) + 1L]] <- list(results = parsed$results, response = response)
    next_cursor <- null_coalesce(parsed$meta$next_cursor)
    if (is.na(next_cursor) || identical(next_cursor, cursor)) {
      break
    }
    cursor <- next_cursor
  }
  out
}

openalex_work_to_record <- function(work, researcher, author_id, response, query_summary) {
  authors <- purrr::map_chr(work$authorships %||% list(), function(a) {
    null_coalesce(a$author$display_name)
  })
  institutions <- purrr::map_chr(work$authorships %||% list(), function(a) {
    scalar_chr(purrr::map(a$institutions %||% list(), "display_name"))
  })
  matched_author_id <- author_id
  if (is.na(matched_author_id)) {
    matched_author_id <- scalar_chr(purrr::map(work$authorships %||% list(), function(a) {
      if (tolower(null_coalesce(a$author$display_name, "")) %in% tolower(name_variants(researcher$researcher_name))) {
        null_coalesce(a$author$id)
      } else {
        NA_character_
      }
    }))
  }
  date_info <- date_from_string(null_coalesce(work$publication_date), "OpenAlex publication_date")
  make_record(
    researcher = researcher,
    source_database = "OpenAlex",
    source_record_id = null_coalesce(work$id),
    title = null_coalesce(work$title),
    authors_string = scalar_chr(authors),
    date_info = date_info,
    source_query_summary = query_summary,
    source_api_url = response$url,
    source_status_code = response$status_code,
    source_raw_date_fields = paste0("publication_date=", null_coalesce(work$publication_date), "; publication_year=", null_coalesce(work$publication_year)),
    journal_or_venue = null_coalesce(work$primary_location$source$display_name),
    publisher = null_coalesce(work$primary_location$source$host_organization_name),
    publication_type = null_coalesce(work$type),
    doi = null_coalesce(work$doi),
    openalex_work_id = null_coalesce(work$id),
    openalex_author_id = matched_author_id,
    openalex_url = null_coalesce(work$id),
    landing_page_url = null_coalesce(work$primary_location$landing_page_url),
    is_retracted = null_coalesce(work$is_retracted, NA),
    open_access_status = null_coalesce(work$open_access$oa_status),
    citation_count = scalar_int(work$cited_by_count),
    affiliations_string = scalar_chr(institutions)
  )
}

query_openalex <- function(researchers) {
  cli::cli_inform("Querying OpenAlex")
  all_records <- list()
  for (i in seq_len(nrow(researchers))) {
    researcher <- researchers[i, ]
    variants <- name_variants(researcher$researcher_name)
    author_hits <- purrr::map_dfr(variants, \(variant) openalex_author_search(researcher, variant)) |>
      dplyr::distinct(author_id, .keep_all = TRUE) |>
      utils::head(MAX_AUTHOR_PROFILES)

    if (nrow(author_hits) > 0) {
      for (j in seq_len(nrow(author_hits))) {
        filter <- paste(
          paste0("author.id:", author_hits$author_id[[j]]),
          paste0("from_publication_date:", researcher$eligibility_start_date),
          paste0("to_publication_date:", researcher$eligibility_end_date),
          sep = ","
        )
        pages <- openalex_collect_pages(
          "https://api.openalex.org/works",
          list(filter = filter),
          researcher,
          "works_by_author"
        )
        for (page in pages) {
          all_records[[length(all_records) + 1L]] <- purrr::map_dfr(
            page$results,
            openalex_work_to_record,
            researcher = researcher,
            author_id = author_hits$author_id[[j]],
            response = page$response,
            query_summary = paste("OpenAlex author.id", author_hits$author_id[[j]], "display_name", author_hits$display_name[[j]])
          )
        }
      }
    }

    for (variant in variants) {
      filter <- paste(
        paste0("raw_author_name.search:", variant),
        paste0("from_publication_date:", researcher$eligibility_start_date),
        paste0("to_publication_date:", researcher$eligibility_end_date),
        sep = ","
      )
      pages <- openalex_collect_pages(
        "https://api.openalex.org/works",
        list(filter = filter),
        researcher,
        "works_by_raw_author_name"
      )
      for (page in pages) {
        all_records[[length(all_records) + 1L]] <- purrr::map_dfr(
          page$results,
          openalex_work_to_record,
          researcher = researcher,
          author_id = NA_character_,
          response = page$response,
          query_summary = paste("OpenAlex raw_author_name.search", variant)
        )
      }
    }
  }
  if (length(all_records) == 0) empty_records() else dplyr::bind_rows(all_records)
}
