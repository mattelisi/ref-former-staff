pubmed_base_query <- function(extra = list()) {
  query <- c(extra, list(tool = "ref_former_staff_workflow", retmode = "json"))
  if (!is.na(CONTACT_EMAIL)) {
    query$email <- CONTACT_EMAIL
  }
  if (nzchar(Sys.getenv("NCBI_API_KEY"))) {
    query$api_key <- Sys.getenv("NCBI_API_KEY")
  }
  query
}

pubmed_count_esearch <- function(body) {
  parsed <- jsonlite::fromJSON(body, simplifyVector = FALSE)
  length(null_coalesce(parsed$esearchresult$idlist, list()))
}

pubmed_search_ids <- function(researcher, variant) {
  term <- sprintf(
    '(%s[Author]) AND ("%s"[Date - Publication] : "%s"[Date - Publication])',
    variant,
    format(researcher$eligibility_start_date, "%Y/%m/%d"),
    format(researcher$eligibility_end_date, "%Y/%m/%d")
  )
  url <- build_url(
    "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi",
    pubmed_base_query(list(db = "pubmed", term = term, retmax = MAX_RECORDS_PER_QUERY))
  )
  response <- safe_api_get(
    url, researcher$researcher_name, "PubMed", "esearch",
    n_records_fun = pubmed_count_esearch,
    sleep_seconds = ifelse(nzchar(Sys.getenv("NCBI_API_KEY")), 0.12, 0.35)
  )
  parsed <- parse_json_body(response)
  ids <- null_coalesce(parsed$esearchresult$idlist, character())
  list(ids = unique(as.character(ids)), response = response, term = term)
}

pubmed_fetch_xml <- function(researcher, ids, query_summary) {
  if (length(ids) == 0) {
    return(list())
  }
  query <- list(db = "pubmed", id = paste(ids, collapse = ","), retmode = "xml", rettype = "abstract")
  if (!is.na(CONTACT_EMAIL)) {
    query$email <- CONTACT_EMAIL
  }
  if (nzchar(Sys.getenv("NCBI_API_KEY"))) {
    query$api_key <- Sys.getenv("NCBI_API_KEY")
  }
  url <- build_url("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/efetch.fcgi", query)
  response <- safe_api_get(
    url, researcher$researcher_name, "PubMed", "efetch",
    sleep_seconds = ifelse(nzchar(Sys.getenv("NCBI_API_KEY")), 0.12, 0.35)
  )
  if (!isTRUE(response$success)) {
    return(list())
  }
  doc <- tryCatch(xml2::read_xml(response$body, options = "NONET"), error = function(e) {
    append_error(researcher$researcher_name, "PubMed", response$url, redact_api_values(conditionMessage(e)))
    NULL
  })
  if (is.null(doc)) {
    return(list())
  }
  list(articles = xml2::xml_find_all(doc, ".//PubmedArticle"), response = response, query_summary = query_summary)
}

pubmed_article_date <- function(article) {
  pub_date <- xml2::xml_find_first(article, ".//Journal/JournalIssue/PubDate")
  year <- xml2::xml_text(xml2::xml_find_first(pub_date, "./Year"))
  month <- xml2::xml_text(xml2::xml_find_first(pub_date, "./Month"))
  day <- xml2::xml_text(xml2::xml_find_first(pub_date, "./Day"))
  medline <- xml2::xml_text(xml2::xml_find_first(pub_date, "./MedlineDate"))
  month_num <- suppressWarnings(as.integer(month))
  if (is.na(month_num) && !is.na(month) && nzchar(month)) {
    month_num <- match(substr(month, 1, 3), month.abb)
  }
  day_num <- suppressWarnings(as.integer(day))
  has_year <- !is.na(year) && nzchar(year)
  if (has_year && !is.na(month_num) && !is.na(day_num)) {
    return(date_from_string(sprintf("%s-%02d-%02d", year, month_num, day_num), "PubMed Journal PubDate"))
  }
  if (has_year && !is.na(month_num)) {
    return(date_from_string(sprintf("%s-%02d", year, month_num), "PubMed Journal PubDate"))
  }
  if (has_year) {
    return(date_from_string(year, "PubMed Journal PubDate"))
  }
  date_from_string(stringr::str_extract(medline, "\\d{4}"), "PubMed MedlineDate")
}

pubmed_article_to_record <- function(article, researcher, response, query_summary) {
  pmid <- xml2::xml_text(xml2::xml_find_first(article, ".//MedlineCitation/PMID"))
  title <- xml2::xml_text(xml2::xml_find_first(article, ".//ArticleTitle"))
  journal <- xml2::xml_text(xml2::xml_find_first(article, ".//Journal/Title"))
  authors <- xml2::xml_find_all(article, ".//AuthorList/Author")
  author_names <- purrr::map_chr(authors, function(a) {
    collective <- xml2::xml_text(xml2::xml_find_first(a, "./CollectiveName"))
    if (!is.na(collective) && nzchar(collective)) return(collective)
    paste(
      xml2::xml_text(xml2::xml_find_first(a, "./ForeName")),
      xml2::xml_text(xml2::xml_find_first(a, "./LastName"))
    ) |>
      stringr::str_squish()
  })
  affiliations <- xml2::xml_text(xml2::xml_find_all(article, ".//AffiliationInfo/Affiliation"))
  ids <- xml2::xml_find_all(article, ".//ArticleIdList/ArticleId")
  id_types <- xml2::xml_attr(ids, "IdType")
  id_values <- xml2::xml_text(ids)
  doi <- id_values[id_types == "doi"][1]
  pmcid <- id_values[id_types == "pmc"][1]
  pub_types <- xml2::xml_text(xml2::xml_find_all(article, ".//PublicationTypeList/PublicationType"))
  abstract <- xml2::xml_text(xml2::xml_find_all(article, ".//Abstract/AbstractText"))
  date_info <- pubmed_article_date(article)
  make_record(
    researcher = researcher,
    source_database = "PubMed",
    source_record_id = pmid,
    title = title,
    authors_string = scalar_chr(author_names),
    date_info = date_info,
    source_query_summary = query_summary,
    source_api_url = response$url,
    source_status_code = response$status_code,
    source_raw_date_fields = scalar_chr(xml2::xml_text(xml2::xml_find_all(article, ".//Journal/JournalIssue/PubDate/*"))),
    journal_or_venue = journal,
    publication_type = scalar_chr(pub_types),
    doi = doi,
    pmid = pmid,
    pmcid = pmcid,
    pubmed_url = paste0("https://pubmed.ncbi.nlm.nih.gov/", pmid, "/"),
    abstract_text = scalar_chr(abstract, collapse = " "),
    affiliations_string = scalar_chr(affiliations)
  )
}

query_pubmed <- function(researchers) {
  cli::cli_inform("Querying PubMed / NCBI E-utilities")
  all_records <- list()
  for (i in seq_len(nrow(researchers))) {
    researcher <- researchers[i, ]
    searches <- purrr::map(name_variants(researcher$researcher_name), \(variant) pubmed_search_ids(researcher, variant))
    ids <- unique(unlist(purrr::map(searches, "ids"), use.names = FALSE))
    if (length(ids) == 0) {
      next
    }
    for (chunk in split(ids, ceiling(seq_along(ids) / 100))) {
      fetched <- pubmed_fetch_xml(researcher, chunk, paste("PubMed author/date search for", researcher$researcher_name))
      if (length(fetched) == 0 || length(fetched$articles) == 0) {
        next
      }
      all_records[[length(all_records) + 1L]] <- purrr::map_dfr(
        fetched$articles,
        pubmed_article_to_record,
        researcher = researcher,
        response = fetched$response,
        query_summary = fetched$query_summary
      )
    }
  }
  if (length(all_records) == 0) empty_records() else dplyr::bind_rows(all_records)
}
