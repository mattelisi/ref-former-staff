if (!nzchar(Sys.getenv("TZ"))) {
  Sys.setenv(TZ = "UTC")
}

required_packages <- c(
  "cli", "dplyr", "httr2", "jsonlite",
  "purrr", "readr", "stringr", "tibble", "xml2"
)

missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  stop(
    "Missing required R packages: ",
    paste(missing_packages, collapse = ", "),
    "\nInstall them with: install.packages(c(",
    paste(sprintf('"%s"', missing_packages), collapse = ", "),
    "))",
    call. = FALSE
  )
}

options(stringsAsFactors = FALSE)

PROJECT_ROOT <- normalizePath(getwd(), mustWork = TRUE)
DATA_DIR <- file.path(PROJECT_ROOT, "data")
OUTPUT_DIR <- file.path(PROJECT_ROOT, "outputs")
SCRIPT_VERSION <- "0.1.0"
INSTITUTION_NAME <- trimws(Sys.getenv("INSTITUTION_NAME"))
USER_AGENT <- "ref-former-staff-metadata-workflow/0.1.0"
CONTACT_EMAIL <- trimws(Sys.getenv("CONTACT_EMAIL"))
if (!nzchar(CONTACT_EMAIL)) CONTACT_EMAIL <- NA_character_
MAX_API_PAGES <- suppressWarnings(as.integer(Sys.getenv("MAX_API_PAGES", "1")))
MAX_AUTHOR_PROFILES <- suppressWarnings(as.integer(Sys.getenv("MAX_AUTHOR_PROFILES", "3")))
MAX_RECORDS_PER_QUERY <- suppressWarnings(as.integer(Sys.getenv("MAX_RECORDS_PER_QUERY", "50")))
if (is.na(MAX_API_PAGES) || MAX_API_PAGES < 1L) MAX_API_PAGES <- 1L
if (is.na(MAX_AUTHOR_PROFILES) || MAX_AUTHOR_PROFILES < 1L) MAX_AUTHOR_PROFILES <- 3L
if (is.na(MAX_RECORDS_PER_QUERY) || MAX_RECORDS_PER_QUERY < 1L) MAX_RECORDS_PER_QUERY <- 50L

dir.create(DATA_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

.workflow_state <- new.env(parent = emptyenv())
.workflow_state$query_log <- tibble::tibble(
  timestamp = character(),
  researcher_name = character(),
  source_database = character(),
  query_type = character(),
  query_string_or_url = character(),
  status_code = integer(),
  n_records_returned = integer(),
  success = logical(),
  error_message = character(),
  retry_count = integer()
)
.workflow_state$errors <- tibble::tibble(
  timestamp = character(),
  researcher_name = character(),
  source_database = character(),
  query = character(),
  error_message = character(),
  severity = character()
)

raw_output_columns <- c(
  "researcher_name", "employment_end_date", "eligibility_start_date", "eligibility_end_date",
  "is_within_eligibility_window", "manual_date_check_required", "manual_review_required",
  "manual_review_reason", "match_confidence", "match_reason", "title", "authors_string",
  "matched_author_name", "matched_author_position", "publication_date_best", "publication_year",
  "date_source_field", "date_precision", "journal_or_venue", "publisher", "publication_type",
  "doi", "pmid", "pmcid", "openalex_work_id", "openalex_author_id", "orcid_id",
  "semantic_scholar_paper_id", "semantic_scholar_author_id", "crossref_url", "pubmed_url",
  "openalex_url", "orcid_url", "semantic_scholar_url", "landing_page_url", "sources",
  "source_record_count", "source_query_summary", "source_api_urls", "deduplication_key",
  "deduplication_notes", "abstract_available", "abstract_text", "is_retracted",
  "open_access_status", "citation_count", "created_at", "script_version",
  "source_database", "source_record_id", "source_raw_date_fields", "source_status_code",
  "source_retrieved_at", "affiliations_string"
)

final_output_columns <- setdiff(
  raw_output_columns,
  c("source_database", "source_record_id", "source_raw_date_fields", "source_status_code", "source_retrieved_at")
)

empty_records <- function(columns = raw_output_columns) {
  logical_cols <- c(
    "is_within_eligibility_window", "manual_date_check_required",
    "manual_review_required", "abstract_available", "is_retracted"
  )
  integer_cols <- c(
    "matched_author_position", "publication_year", "source_record_count",
    "citation_count", "source_status_code"
  )
  out <- lapply(columns, function(nm) {
    if (nm %in% logical_cols) {
      logical()
    } else if (nm %in% integer_cols) {
      integer()
    } else {
      character()
    }
  })
  tibble::as_tibble(stats::setNames(out, columns))
}

now_utc <- function() {
  format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

null_coalesce <- function(x, default = NA_character_) {
  if (is.null(x) || length(x) == 0) {
    default
  } else {
    x
  }
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

scalar_chr <- function(x, collapse = "; ") {
  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }
  x <- unlist(x, recursive = TRUE, use.names = FALSE)
  x <- x[!is.na(x) & nzchar(as.character(x))]
  if (length(x) == 0) {
    NA_character_
  } else {
    paste(unique(as.character(x)), collapse = collapse)
  }
}

scalar_int <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) {
    NA_integer_
  } else {
    suppressWarnings(as.integer(x[[1]]))
  }
}

clean_text <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, "[[:cntrl:]]+", " ")
  x <- stringr::str_squish(x)
  x[!nzchar(x)] <- NA_character_
  x
}

date_year <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]])) {
    return(NA_integer_)
  }
  x1 <- x[1]
  if (inherits(x1, "Date")) {
    d <- x1
  } else if (is.numeric(x1) && !is.na(x1) && x1 >= 1000 && x1 <= 9999) {
    return(as.integer(x1))
  } else {
    d <- suppressWarnings(as.Date(as.character(x1)))
  }
  suppressWarnings(as.integer(format(d, "%Y")))
}

csv_safe_text <- function(x) {
  x <- clean_text(x)
  dangerous <- !is.na(x) & stringr::str_detect(x, "^[=+\\-@]")
  x[dangerous] <- paste0("'", x[dangerous])
  x
}

normalize_doi <- function(x) {
  x <- clean_text(tolower(x))
  x <- stringr::str_replace(x, "^https?://(dx\\.)?doi\\.org/", "")
  x <- stringr::str_replace(x, "^doi:\\s*", "")
  x <- stringr::str_trim(x)
  x[!nzchar(x)] <- NA_character_
  x
}

normalize_id <- function(x) {
  x <- clean_text(x)
  x[!nzchar(x)] <- NA_character_
  x
}

normalize_title <- function(x) {
  x <- clean_text(tolower(x))
  x <- stringr::str_replace_all(x, "[^a-z0-9]+", " ")
  stringr::str_squish(x)
}

title_case_name <- function(name) {
  tools::toTitleCase(tolower(clean_text(name)))
}

name_variants <- function(name) {
  full <- clean_text(name)
  title <- title_case_name(full)
  parts <- unlist(strsplit(title, "\\s+"))
  initial_surname <- character()
  if (length(parts) >= 2) {
    initial_surname <- paste(substr(parts[[1]], 1, 1), parts[[length(parts)]])
  }
  unique(stats::na.omit(c(full, title, initial_surname)))
}

author_name_regex <- function(name) {
  parts <- unlist(strsplit(title_case_name(name), "\\s+"))
  if (length(parts) < 2) {
    return(stringr::fixed(tolower(name)))
  }
  paste0("\\b", tolower(substr(parts[[1]], 1, 1)), "[a-z. -]*\\s+", tolower(parts[[length(parts)]]), "\\b")
}

find_matched_author <- function(authors_string, researcher_name) {
  authors <- unlist(strsplit(null_coalesce(authors_string, ""), "\\s*;\\s*"))
  authors <- clean_text(authors)
  authors <- authors[!is.na(authors)]
  if (length(authors) == 0) {
    return(list(name = NA_character_, position = NA_integer_))
  }
  variants <- tolower(name_variants(researcher_name))
  exact <- which(tolower(authors) %in% variants)
  if (length(exact) > 0) {
    return(list(name = authors[[exact[[1]]]], position = exact[[1]]))
  }
  pattern <- author_name_regex(researcher_name)
  fuzzy <- which(stringr::str_detect(tolower(authors), pattern))
  if (length(fuzzy) > 0) {
    return(list(name = authors[[fuzzy[[1]]]], position = fuzzy[[1]]))
  }
  list(name = NA_character_, position = NA_integer_)
}

date_from_string <- function(x, field = NA_character_) {
  x <- clean_text(x)
  if (is.na(x)) {
    return(list(date = as.Date(NA), year = NA_integer_, precision = NA_character_, field = field))
  }
  if (stringr::str_detect(x, "^\\d{4}-\\d{2}-\\d{2}$")) {
    d <- as.Date(x)
    return(list(date = d, year = date_year(d), precision = "day", field = field))
  }
  if (stringr::str_detect(x, "^\\d{4}-\\d{2}$")) {
    d <- as.Date(paste0(x, "-01"))
    return(list(date = d, year = date_year(d), precision = "month", field = field))
  }
  if (stringr::str_detect(x, "^\\d{4}$")) {
    d <- as.Date(paste0(x, "-01-01"))
    return(list(date = d, year = date_year(d), precision = "year", field = field))
  }
  list(date = as.Date(NA), year = NA_integer_, precision = NA_character_, field = field)
}

date_from_parts <- function(parts, field = NA_character_) {
  parts <- suppressWarnings(as.integer(unlist(parts, use.names = FALSE)))
  parts <- parts[!is.na(parts)]
  if (length(parts) == 0) {
    return(date_from_string(NA_character_, field))
  }
  if (length(parts) >= 3) {
    return(date_from_string(sprintf("%04d-%02d-%02d", parts[[1]], parts[[2]], parts[[3]]), field))
  }
  if (length(parts) == 2) {
    return(date_from_string(sprintf("%04d-%02d", parts[[1]], parts[[2]]), field))
  }
  date_from_string(sprintf("%04d", parts[[1]]), field)
}

date_flags <- function(date_info, start_date, end_date) {
  d <- date_info$date
  yr <- date_info$year
  precision <- date_info$precision
  within <- !is.na(d) && d >= start_date && d <= end_date
  boundary_year <- !is.na(yr) && yr %in% c(date_year(start_date), date_year(end_date))
  manual <- is.na(d) || !identical(precision, "day") || (boundary_year && !identical(precision, "day"))
  list(within = within, manual_date = manual)
}

append_query_log <- function(researcher_name, source_database, query_type, query_string_or_url,
                             status_code, n_records_returned, success, error_message = NA_character_,
                             retry_count = 0L) {
  .workflow_state$query_log <- dplyr::bind_rows(
    .workflow_state$query_log,
    tibble::tibble(
      timestamp = now_utc(),
      researcher_name = null_coalesce(researcher_name),
      source_database = source_database,
      query_type = query_type,
      query_string_or_url = query_string_or_url,
      status_code = suppressWarnings(as.integer(status_code)),
      n_records_returned = suppressWarnings(as.integer(n_records_returned)),
      success = isTRUE(success),
      error_message = null_coalesce(error_message),
      retry_count = suppressWarnings(as.integer(retry_count))
    )
  )
}

append_error <- function(researcher_name, source_database, query, error_message, severity = "error") {
  .workflow_state$errors <- dplyr::bind_rows(
    .workflow_state$errors,
    tibble::tibble(
      timestamp = now_utc(),
      researcher_name = null_coalesce(researcher_name),
      source_database = source_database,
      query = null_coalesce(query),
      error_message = null_coalesce(error_message),
      severity = severity
    )
  )
}

build_url <- function(base, query = list()) {
  query <- query[!vapply(query, function(x) is.null(x) || length(x) == 0 || is.na(x), logical(1))]
  if (length(query) == 0) {
    return(base)
  }
  encoded <- paste(
    utils::URLencode(names(query), reserved = TRUE),
    vapply(query, function(x) utils::URLencode(as.character(x[[1]]), reserved = TRUE), character(1)),
    sep = "="
  )
  paste0(base, "?", paste(encoded, collapse = "&"))
}

safe_api_get <- function(url, researcher_name, source_database, query_type,
                         headers = list(), n_records_fun = NULL,
                         sleep_seconds = 0.25, max_retries = 3L) {
  Sys.sleep(sleep_seconds)
  retry_count <- 0L
  last_error <- NA_character_
  status_code <- NA_integer_
  body <- NA_character_
  success <- FALSE

  while (retry_count <= max_retries) {
    response <- tryCatch({
      req <- httr2::request(url) |>
        httr2::req_user_agent(USER_AGENT) |>
        httr2::req_headers(Accept = "application/json") |>
        httr2::req_timeout(30) |>
        httr2::req_error(is_error = function(resp) FALSE)
      if (length(headers) > 0) {
        req <- do.call(httr2::req_headers, c(list(req), headers))
      }
      httr2::req_perform(req)
    }, error = function(e) e)

    if (inherits(response, "error")) {
      last_error <- conditionMessage(response)
      retry_count <- retry_count + 1L
      Sys.sleep(min(2 ^ retry_count, 30))
      next
    }

    status_code <- httr2::resp_status(response)
    body <- httr2::resp_body_string(response)
    success <- status_code >= 200 && status_code < 300
    if (!success && is.na(last_error)) {
      last_error <- substr(clean_text(body), 1, 500)
    }
    if (success || !status_code %in% c(408L, 429L, 500L, 502L, 503L, 504L)) {
      break
    }

    retry_after <- suppressWarnings(as.numeric(httr2::resp_header(response, "retry-after")))
    wait_seconds <- if (length(retry_after) == 0 || is.na(retry_after)) {
      min(2 ^ (retry_count + 1L), 60)
    } else {
      retry_after
    }
    Sys.sleep(wait_seconds)
    retry_count <- retry_count + 1L
  }

  n_records <- NA_integer_
  if (success && is.function(n_records_fun)) {
    n_records <- tryCatch(n_records_fun(body), error = function(e) NA_integer_)
  }

  public_url <- gsub("([?&](api_key|mailto|email)=)[^&]*", "\\1REDACTED", url)
  last_error <- redact_api_values(last_error)
  append_query_log(
    researcher_name = researcher_name,
    source_database = source_database,
    query_type = query_type,
    query_string_or_url = public_url,
    status_code = status_code,
    n_records_returned = n_records,
    success = success,
    error_message = if (success) NA_character_ else last_error,
    retry_count = retry_count
  )

  if (!success) {
    if (is.na(last_error)) last_error <- paste("HTTP", status_code)
    append_error(researcher_name, source_database, public_url, last_error)
  }

  list(success = success, status_code = status_code, body = body, url = public_url, retry_count = retry_count)
}

redact_api_values <- function(message) {
  values <- Sys.getenv(c("OPENALEX_API_KEY", "NCBI_API_KEY", "SEMANTIC_SCHOLAR_API_KEY",
                         "OPENAI_API_KEY", "ANTHROPIC_API_KEY", "GOOGLE_API_KEY",
                         "GEMINI_API_KEY", "CONTACT_EMAIL"))
  for (value in unique(values[nzchar(values)])) {
    message <- gsub(value, "REDACTED", message, fixed = TRUE)
    message <- gsub(utils::URLencode(value, reserved = TRUE), "REDACTED", message, fixed = TRUE)
  }
  gsub("sk-[[:alnum:]_*-]{8,}", "REDACTED", message)
}

parse_json_body <- function(response) {
  if (!isTRUE(response$success) || is.na(response$body)) {
    return(NULL)
  }
  jsonlite::fromJSON(response$body, simplifyVector = FALSE)
}

standard_record <- function(...) {
  values <- list(...)
  for (nm in setdiff(raw_output_columns, names(values))) {
    values[[nm]] <- NA
  }
  values <- values[raw_output_columns]
  tibble::as_tibble(values)
}

make_record <- function(researcher, source_database, source_record_id, title, authors_string,
                        date_info, source_query_summary, source_api_url, source_status_code,
                        source_raw_date_fields = NA_character_, journal_or_venue = NA_character_,
                        publisher = NA_character_, publication_type = NA_character_,
                        doi = NA_character_, pmid = NA_character_, pmcid = NA_character_,
                        openalex_work_id = NA_character_, openalex_author_id = NA_character_,
                        orcid_id = NA_character_, semantic_scholar_paper_id = NA_character_,
                        semantic_scholar_author_id = NA_character_, crossref_url = NA_character_,
                        pubmed_url = NA_character_, openalex_url = NA_character_,
                        orcid_url = NA_character_, semantic_scholar_url = NA_character_,
                        landing_page_url = NA_character_, abstract_text = NA_character_,
                        is_retracted = NA, open_access_status = NA_character_,
                        citation_count = NA_integer_, affiliations_string = NA_character_) {
  matched <- find_matched_author(authors_string, researcher$researcher_name)
  flags <- date_flags(date_info, researcher$eligibility_start_date, researcher$eligibility_end_date)
  exact_name <- !is.na(matched$name) && tolower(matched$name) %in% tolower(name_variants(researcher$researcher_name))
  confidence <- dplyr::case_when(
    !is.na(orcid_id) && source_database == "ORCID" ~ "high",
    exact_name ~ "medium",
    !is.na(matched$name) ~ "medium",
    TRUE ~ "low"
  )
  reason <- dplyr::case_when(
    !is.na(orcid_id) && source_database == "ORCID" ~ "Public ORCID work associated with a name-matched ORCID record; still requires human confirmation.",
    exact_name ~ "Author name matches supplied researcher name variant.",
    !is.na(matched$name) ~ "Author initial/surname pattern matches supplied researcher name.",
    TRUE ~ "Name or metadata match only; author identity is not disambiguated."
  )
  manual_reason <- c(
    if (flags$manual_date) "date precision or parsing requires checking" else character(),
    if (confidence != "high") "author identity requires checking" else character(),
    if (!flags$within) "outside computed eligibility window or date unavailable" else character()
  )

  standard_record(
    researcher_name = researcher$researcher_name,
    employment_end_date = as.character(researcher$employment_end_date),
    eligibility_start_date = as.character(researcher$eligibility_start_date),
    eligibility_end_date = as.character(researcher$eligibility_end_date),
    is_within_eligibility_window = flags$within,
    manual_date_check_required = flags$manual_date,
    manual_review_required = length(manual_reason) > 0,
    manual_review_reason = paste(manual_reason, collapse = "; "),
    match_confidence = confidence,
    match_reason = reason,
    title = clean_text(title),
    authors_string = clean_text(authors_string),
    matched_author_name = matched$name,
    matched_author_position = matched$position,
    publication_date_best = as.character(date_info$date),
    publication_year = date_info$year,
    date_source_field = date_info$field,
    date_precision = date_info$precision,
    journal_or_venue = clean_text(journal_or_venue),
    publisher = clean_text(publisher),
    publication_type = clean_text(publication_type),
    doi = normalize_doi(doi),
    pmid = normalize_id(pmid),
    pmcid = normalize_id(pmcid),
    openalex_work_id = normalize_id(openalex_work_id),
    openalex_author_id = normalize_id(openalex_author_id),
    orcid_id = normalize_id(orcid_id),
    semantic_scholar_paper_id = normalize_id(semantic_scholar_paper_id),
    semantic_scholar_author_id = normalize_id(semantic_scholar_author_id),
    crossref_url = clean_text(crossref_url),
    pubmed_url = clean_text(pubmed_url),
    openalex_url = clean_text(openalex_url),
    orcid_url = clean_text(orcid_url),
    semantic_scholar_url = clean_text(semantic_scholar_url),
    landing_page_url = clean_text(landing_page_url),
    sources = source_database,
    source_record_count = 1L,
    source_query_summary = clean_text(source_query_summary),
    source_api_urls = clean_text(source_api_url),
    deduplication_key = NA_character_,
    deduplication_notes = NA_character_,
    abstract_available = !is.na(clean_text(abstract_text)),
    abstract_text = clean_text(abstract_text),
    is_retracted = is_retracted,
    open_access_status = clean_text(open_access_status),
    citation_count = scalar_int(citation_count),
    created_at = now_utc(),
    script_version = SCRIPT_VERSION,
    source_database = source_database,
    source_record_id = normalize_id(source_record_id),
    source_raw_date_fields = clean_text(source_raw_date_fields),
    source_status_code = source_status_code,
    source_retrieved_at = now_utc(),
    affiliations_string = clean_text(affiliations_string)
  )
}

read_researchers <- function(path = file.path(DATA_DIR, "researchers.csv")) {
  if (!file.exists(path)) {
    file.copy(file.path(DATA_DIR, "researchers.example.csv"), path)
    stop("Created data/researchers.csv. Replace the fictional examples before running again.", call. = FALSE)
  }
  records <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()), na = "")
  readr::stop_for_problems(records)
  dates <- c("employment_end_date", "eligibility_start_date", "eligibility_end_date")
  required <- c("researcher_name", dates)
  if (!all(required %in% names(records)) || nrow(records) == 0L) {
    stop("Provide at least one row with columns: ", paste(required, collapse = ", "), call. = FALSE)
  }
  records$researcher_name <- stringr::str_squish(records$researcher_name)
  if (anyNA(records$researcher_name) || any(!nzchar(records$researcher_name)) ||
      anyDuplicated(tolower(records$researcher_name))) {
    stop("Researcher names must be nonempty and unique.", call. = FALSE)
  }
  for (field in dates) {
    original <- records[[field]]
    parsed <- as.Date(original, format = "%Y-%m-%d")
    if (anyNA(parsed) || any(format(parsed, "%Y-%m-%d") != original)) {
      stop(field, " must contain valid YYYY-MM-DD dates.", call. = FALSE)
    }
    records[[field]] <- parsed
  }
  if (any(records$eligibility_start_date > records$eligibility_end_date |
          records$employment_end_date > records$eligibility_end_date)) {
    stop("Eligibility end must be on or after both eligibility start and employment end.", call. = FALSE)
  }
  records
}

sanitize_for_csv <- function(df) {
  df |>
    dplyr::mutate(dplyr::across(where(is.character), csv_safe_text))
}
