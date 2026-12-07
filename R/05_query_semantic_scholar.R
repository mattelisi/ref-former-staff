semantic_scholar_headers <- function() {
  key <- Sys.getenv("SEMANTIC_SCHOLAR_API_KEY")
  if (nzchar(key)) {
    list(`x-api-key` = key)
  } else {
    list()
  }
}

semantic_max_retries <- function() {
  if (nzchar(Sys.getenv("SEMANTIC_SCHOLAR_API_KEY"))) 3L else 1L
}

semantic_count_data <- function(body) {
  parsed <- jsonlite::fromJSON(body, simplifyVector = FALSE)
  length(null_coalesce(parsed$data, list()))
}

semantic_author_search <- function(researcher, variant) {
  fields <- "authorId,name,affiliations,paperCount,citationCount"
  url <- build_url(
    "https://api.semanticscholar.org/graph/v1/author/search",
    list(query = variant, fields = fields, limit = MAX_AUTHOR_PROFILES)
  )
  response <- safe_api_get(
    url, researcher$researcher_name, "Semantic Scholar", "author_search",
    headers = semantic_scholar_headers(),
    n_records_fun = semantic_count_data,
    sleep_seconds = ifelse(nzchar(Sys.getenv("SEMANTIC_SCHOLAR_API_KEY")), 0.2, 1.1),
    max_retries = semantic_max_retries()
  )
  parsed <- parse_json_body(response)
  hits <- null_coalesce(parsed$data, list())
  if (length(hits) == 0) {
    return(tibble::tibble(
      author_id = character(), name = character(), aliases = character(),
      affiliations = character(), paper_count = integer(), citation_count = integer(),
      status_code = integer(), api_url = character()
    ))
  }
  purrr::map_dfr(hits, function(x) {
    tibble::tibble(
      author_id = null_coalesce(x$authorId),
      name = null_coalesce(x$name),
      aliases = scalar_chr(x$aliases),
      affiliations = scalar_chr(x$affiliations),
      paper_count = scalar_int(x$paperCount),
      citation_count = scalar_int(x$citationCount),
      status_code = response$status_code,
      api_url = response$url
    )
  }) |>
    dplyr::filter(!is.na(author_id))
}

semantic_author_papers <- function(researcher, author_id) {
  fields <- paste(
    c(
      "paperId", "title", "externalIds", "year", "publicationDate", "venue", "publicationVenue",
      "journal", "authors", "abstract", "url", "citationCount", "fieldsOfStudy", "publicationTypes"
    ),
    collapse = ","
  )
  url <- build_url(
    paste0("https://api.semanticscholar.org/graph/v1/author/", author_id, "/papers"),
    list(fields = fields, limit = MAX_RECORDS_PER_QUERY)
  )
  response <- safe_api_get(
    url, researcher$researcher_name, "Semantic Scholar", "author_papers",
    headers = semantic_scholar_headers(),
    n_records_fun = semantic_count_data,
    sleep_seconds = ifelse(nzchar(Sys.getenv("SEMANTIC_SCHOLAR_API_KEY")), 0.2, 1.1),
    max_retries = semantic_max_retries()
  )
  parsed <- parse_json_body(response)
  list(papers = null_coalesce(parsed$data, list()), response = response)
}

semantic_paper_search <- function(researcher, variant) {
  fields <- paste(
    c("paperId", "title", "externalIds", "year", "publicationDate", "venue", "publicationVenue", "journal",
      "authors", "abstract", "url", "citationCount", "fieldsOfStudy", "publicationTypes"),
    collapse = ","
  )
  year_range <- paste0(date_year(researcher$eligibility_start_date), "-", date_year(researcher$eligibility_end_date))
  url <- build_url(
    "https://api.semanticscholar.org/graph/v1/paper/search",
    list(query = variant, fields = fields, limit = MAX_RECORDS_PER_QUERY, year = year_range)
  )
  response <- safe_api_get(
    url, researcher$researcher_name, "Semantic Scholar", "paper_search",
    headers = semantic_scholar_headers(),
    n_records_fun = semantic_count_data,
    sleep_seconds = ifelse(nzchar(Sys.getenv("SEMANTIC_SCHOLAR_API_KEY")), 0.2, 1.1),
    max_retries = semantic_max_retries()
  )
  parsed <- parse_json_body(response)
  list(papers = null_coalesce(parsed$data, list()), response = response)
}

semantic_paper_to_record <- function(paper, researcher, response, query_summary, author_id = NA_character_) {
  authors <- purrr::map_chr(paper$authors %||% list(), function(a) null_coalesce(a$name))
  matched_author_id <- author_id
  if (is.na(matched_author_id)) {
    matches <- purrr::map_chr(paper$authors %||% list(), function(a) {
      if (tolower(null_coalesce(a$name, "")) %in% tolower(name_variants(researcher$researcher_name))) {
        null_coalesce(a$authorId)
      } else {
        NA_character_
      }
    })
    matched_author_id <- scalar_chr(matches)
  }
  ids <- paper$externalIds %||% list()
  date_info <- if (!is.null(paper$publicationDate)) {
    date_from_string(paper$publicationDate, "Semantic Scholar publicationDate")
  } else {
    date_from_string(null_coalesce(paper$year), "Semantic Scholar year")
  }
  journal <- null_coalesce(paper$journal$name, null_coalesce(paper$venue))
  make_record(
    researcher = researcher,
    source_database = "Semantic Scholar",
    source_record_id = null_coalesce(paper$paperId),
    title = null_coalesce(paper$title),
    authors_string = scalar_chr(authors),
    date_info = date_info,
    source_query_summary = query_summary,
    source_api_url = response$url,
    source_status_code = response$status_code,
    source_raw_date_fields = paste0("publicationDate=", null_coalesce(paper$publicationDate), "; year=", null_coalesce(paper$year)),
    journal_or_venue = journal,
    publication_type = scalar_chr(paper$publicationTypes),
    doi = null_coalesce(ids$DOI),
    pmid = null_coalesce(ids$PubMed),
    pmcid = null_coalesce(ids$PubMedCentral),
    semantic_scholar_paper_id = null_coalesce(paper$paperId),
    semantic_scholar_author_id = matched_author_id,
    semantic_scholar_url = null_coalesce(paper$url),
    landing_page_url = null_coalesce(paper$url),
    abstract_text = null_coalesce(paper$abstract),
    citation_count = scalar_int(paper$citationCount),
    affiliations_string = scalar_chr(paper$fieldsOfStudy)
  )
}

query_semantic_scholar <- function(researchers) {
  cli::cli_inform("Querying Semantic Scholar")
  if (!nzchar(Sys.getenv("SEMANTIC_SCHOLAR_API_KEY"))) {
    cli::cli_inform("SEMANTIC_SCHOLAR_API_KEY is not set; using public unauthenticated rate limits.")
  }
  all_records <- list()
  for (i in seq_len(nrow(researchers))) {
    researcher <- researchers[i, ]
    author_hits <- purrr::map_dfr(name_variants(researcher$researcher_name), \(variant) semantic_author_search(researcher, variant)) |>
      dplyr::distinct(.data$author_id, .keep_all = TRUE) |>
      utils::head(MAX_AUTHOR_PROFILES)
    if (nrow(author_hits) > 0) {
      for (j in seq_len(nrow(author_hits))) {
        papers <- semantic_author_papers(researcher, author_hits$author_id[[j]])
        if (length(papers$papers) > 0) {
          all_records[[length(all_records) + 1L]] <- purrr::map_dfr(
            papers$papers,
            semantic_paper_to_record,
            researcher = researcher,
            response = papers$response,
            query_summary = paste("Semantic Scholar author", author_hits$author_id[[j]], author_hits$name[[j]]),
            author_id = author_hits$author_id[[j]]
          )
        }
      }
    }
    for (variant in name_variants(researcher$researcher_name)) {
      papers <- semantic_paper_search(researcher, variant)
      if (length(papers$papers) > 0) {
        all_records[[length(all_records) + 1L]] <- purrr::map_dfr(
          papers$papers,
          semantic_paper_to_record,
          researcher = researcher,
          response = papers$response,
          query_summary = paste("Semantic Scholar paper search", variant),
          author_id = NA_character_
        )
      }
    }
  }
  if (length(all_records) == 0) empty_records() else dplyr::bind_rows(all_records)
}
