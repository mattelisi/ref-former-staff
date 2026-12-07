source("R/00_setup.R")
source("R/01_query_openalex.R")
source("R/02_query_pubmed.R")
source("R/03_query_crossref.R")
source("R/04_query_orcid.R")
source("R/05_query_semantic_scholar.R")
source("R/06_merge_deduplicate_score.R")
source("R/07_export_outputs.R")

cli::cli_h1("Former-staff REF candidate output workflow")

researchers <- read_researchers()

if (!nzchar(Sys.getenv("OPENALEX_API_KEY"))) {
  cli::cli_inform("OPENALEX_API_KEY is not set. OpenAlex may reject requests or limit coverage.")
}
if (!nzchar(Sys.getenv("NCBI_API_KEY"))) {
  cli::cli_inform("NCBI_API_KEY is not set; using public unauthenticated NCBI rate limits.")
}
if (is.na(CONTACT_EMAIL)) {
  cli::cli_inform("CONTACT_EMAIL is not set; Crossref/OpenAlex/NCBI requests will omit contact email parameters where optional.")
}

source_functions <- list(
  OpenAlex = query_openalex,
  PubMed = query_pubmed,
  Crossref = query_crossref,
  ORCID = query_orcid,
  `Semantic Scholar` = query_semantic_scholar
)

raw_parts <- purrr::imap(source_functions, function(fn, source_name) {
  tryCatch(
    fn(researchers),
    error = function(e) {
      message <- redact_api_values(conditionMessage(e))
      append_error(NA_character_, source_name, "source module", message)
      cli::cli_warn("{source_name} failed. See errors_and_warnings.csv.")
      empty_records()
    }
  )
})

raw_records <- dplyr::bind_rows(raw_parts) |>
  prepare_raw_records()

deduplicated_records <- deduplicate_records(raw_records)
review_df <- review_records(deduplicated_records)

export_outputs(raw_records, deduplicated_records, review_df)

write_run_summary(researchers, raw_records, deduplicated_records, review_df)
