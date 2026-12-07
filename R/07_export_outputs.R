write_auditable_csv <- function(df, path, columns = NULL) {
  if (!is.null(columns)) {
    for (nm in setdiff(columns, names(df))) {
      df[[nm]] <- NA
    }
    df <- df |>
      dplyr::select(dplyr::all_of(columns))
  }
  readr::write_csv(sanitize_for_csv(df), path, na = "")
}

export_outputs <- function(raw_records, deduplicated_records, review_records_df) {
  cli::cli_inform("Writing output CSV files")
  write_auditable_csv(raw_records, file.path(OUTPUT_DIR, "candidate_outputs_raw.csv"), raw_output_columns)
  write_auditable_csv(deduplicated_records, file.path(OUTPUT_DIR, "candidate_outputs_deduplicated.csv"), final_output_columns)
  write_auditable_csv(review_records_df, file.path(OUTPUT_DIR, "candidate_outputs_for_review.csv"), final_output_columns)
  write_auditable_csv(.workflow_state$query_log, file.path(OUTPUT_DIR, "query_log.csv"))
  write_auditable_csv(.workflow_state$errors, file.path(OUTPUT_DIR, "errors_and_warnings.csv"))
  utils::capture.output(utils::sessionInfo(), file = file.path(OUTPUT_DIR, "session_info.txt"))
  invisible(TRUE)
}

write_run_summary <- function(researchers, raw, merged, review) {
  counts <- function(values, levels) {
    paste(paste(levels, as.integer(table(factor(values, levels = levels))), sep = "="), collapse = ", ")
  }
  sources <- c("OpenAlex", "PubMed", "Crossref", "ORCID", "Semantic Scholar")
  errors <- .workflow_state$errors
  summary <- c(
    paste("Researchers", nrow(researchers)),
    paste("Raw records by source", counts(raw$source_database, sources)),
    paste("Raw records inside eligibility windows", sum(raw$is_within_eligibility_window, na.rm = TRUE)),
    paste("Deduplicated candidates", nrow(merged)),
    paste("Review candidates", nrow(review)),
    paste("Confidence", counts(merged$match_confidence, c("high", "medium", "low", "exclude_likely_false_positive"))),
    paste("Manual date checks", sum(review$manual_date_check_required, na.rm = TRUE)),
    paste("Review candidates below high author confidence", sum(review$match_confidence %in% c("medium", "low"))),
    paste("Logged errors by source", counts(errors$source_database[errors$severity == "error"], sources))
  )
  writeLines(summary, file.path(OUTPUT_DIR, "run_summary.txt"))
  writeLines(summary)
}
