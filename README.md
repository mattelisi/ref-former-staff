# REF publication search for former staff

This R workflow searches public scholarly metadata for former staff publications. It checks each researcher's eligibility window, merges duplicate records and flags uncertain dates and author matches for review. It queries OpenAlex, PubMed, Crossref, ORCID and Semantic Scholar through their official APIs. An optional AI screening step uses your choice of compatible `ellmer` provider and model to produce a shorter list with APA-style references.

## Set up

1. Download or clone this repository and open a terminal in the folder containing `run_all.R`.
2. Use R 4.1 or later and an internet connection. In R, install the packages below from CRAN.

```r
install.packages(c(
  "cli", "dplyr", "httr2", "jsonlite", "purrr", "readr",
  "stringr", "tibble", "xml2"
))
# Optional, for AI screening
install.packages("ellmer")
```

The AI stage uses the structured-output interface in `ellmer` 0.3.0 or later. The workflow has no `hablar` dependency.

3. Copy `data/researchers.example.csv` to `data/researchers.csv` and replace the fictional rows with your own data. If the input is missing, the search script creates a starter copy and prompts you to edit it.
4. Copy `.Renviron.example` to `.Renviron` in the repository root. Uncomment and fill in the settings you use. Start a new R process after editing it. Keep `.Renviron`, your researcher CSV and generated outputs local. Git ignores these paths.

| Setting | When to use it |
| --- | --- |
| `OPENALEX_API_KEY` | Recommended for departmental searches. A free key increases capacity and enables pagination beyond the first page. [OpenAlex authentication](https://help.openalex.org/api/authentication/) |
| `CONTACT_EMAIL` | Optional work contact for services that support it, including Crossref and NCBI. [Crossref REST API](https://www.crossref.org/documentation/retrieve-metadata/rest-api/) |
| `NCBI_API_KEY` | Optional for PubMed. Raises the request limit. [NCBI E-utilities](https://www.ncbi.nlm.nih.gov/books/NBK25497/) |
| `SEMANTIC_SCHOLAR_API_KEY` | Optional. Public requests can be rate-limited and coverage can be partial. [Semantic Scholar API](https://www.semanticscholar.org/product/api) |
| `INSTITUTION_NAME` | Optional literal institution name to look for in affiliation metadata. Keep it specific, such as your university's full name. Affiliations may refer to coauthors. |
| `AI_CHAT` | Optional AI provider and model, in `provider/model` format. Defaults to `openai/gpt-4.1-mini`. |
| Provider credentials | Configure the credentials for your chosen provider. `OPENAI_API_KEY` applies only to OpenAI. Hosted providers may charge for API usage. |

The ORCID module attempts public requests without credentials. ORCID documents a token requirement for registry search, so access or coverage can vary. Inspect the query log when the source yields no works. [ORCID search API](https://info.orcid.org/documentation/api-tutorials/api-tutorial-searching-the-orcid-registry/)

## Prepare the researcher CSV

Save a UTF-8, comma-separated file with the following header and one row per researcher. Names must be unique. Use full names as they appear in publications and keep any accents. The search generates full-name and initial-plus-surname variants.

```csv
researcher_name,employment_end_date,eligibility_start_date,eligibility_end_date
Alex Example,2023-06-30,2021-01-01,2025-06-30
```

| Column | Meaning |
| --- | --- |
| `researcher_name` | Full name to search for and attach to the returned candidates. |
| `employment_end_date` | Last day of employment, recorded for audit. |
| `eligibility_start_date` | First eligible publication date. Use `2021-01-01` to reproduce the original workflow's window. |
| `eligibility_end_date` | Last eligible publication date. The example uses two years after employment ended. Enter the date agreed for your review. |

Use `YYYY-MM-DD` for every date. Both eligibility bounds are inclusive. The scripts use the supplied dates directly. A match can predate the end of employment.

## Run the search

```sh
Rscript run_all.R
```

Start with a small researcher list. Searches are capped by default. `MAX_AUTHOR_PROFILES=3` limits profile lookups, `MAX_API_PAGES=1` controls cursor pagination for Crossref and OpenAlex, and `MAX_RECORDS_PER_QUERY=50` sets result limits for PubMed, Crossref and Semantic Scholar queries. Increase limits in `.Renviron` where needed, keeping service limits and runtime in mind. Rerunning the search replaces the metadata outputs in `outputs/`.

| Output in `outputs/` | How to use it |
| --- | --- |
| `candidate_outputs_for_review.csv` | Start here. It contains deduplicated candidates inside the computed eligibility window. |
| `candidate_outputs_deduplicated.csv` | Inspect merged identifiers, sources and conflicts before review filtering. |
| `candidate_outputs_raw.csv` | Trace each record to source metadata and the query that retrieved it. |
| `query_log.csv`, `errors_and_warnings.csv` | Check coverage and diagnose failed or rate-limited sources. |
| `run_summary.txt`, `session_info.txt` | Record counts and the R and package versions used. |

## Optional AI screening

AI screening uses `ellmer::chat()` and `chat_structured()`. Choose a provider supported by the generic `ellmer::chat()` interface and a model that can return structured output through that provider. For example, set `AI_CHAT=openai/gpt-4.1-mini` and `OPENAI_API_KEY` for OpenAI, or set `AI_CHAT=anthropic` and `ANTHROPIC_API_KEY` to use Anthropic's default model in your installed version of `ellmer`. To select a specific model, append `/MODEL_ID` to the provider name. Providers that require a specialised constructor can be configured by replacing the chat constructor in `R/08_ai_ref_filter_ellmer.R`. [ellmer provider documentation](https://ellmer.tidyverse.org/) and [structured output guide](https://ellmer.tidyverse.org/articles/structured-data.html)

Existing `OPENAI_MODEL` settings still apply when `AI_CHAT` is unset. After running the search, configure your provider in `.Renviron` and optionally set `AI_REVIEW_LIMIT=5` for a trial run.

```sh
Rscript run_ai_filter.R
```

The script sends selected bibliographic metadata, including names and available abstract excerpts, to the configured model. For hosted models, use a provider your institution permits for that transfer. The screening prompt checks likely authorship, English language, publication type, journal standing and signs of retraction. It screens out ordinary reviews and allows systematic reviews and meta-analyses as a local screening convention. Check the criteria against your institution's REF guidance.

The script saves decisions in `outputs/ref_ai_filter_decisions.csv` and writes `outputs/ref_ai_filtered_simple.csv` with `author`, `full_reference_apa` and `date_of_publication`. Remove the test limit to process the remaining candidates. Successful decisions are reused by researcher and publication key. An API or response error pauses the run after checkpointing and is retried on the next invocation. Archive the AI outputs and start a fresh screening run when changing the input metadata, model or criteria.

## Review and limitations

Use the confidence, manual-review flags, source records and original publication metadata to verify identity and eligibility. Common names, incomplete author profiles, stale metadata and disagreements between online, print and indexed dates can all affect results. Year-only dates have a placeholder day and need checking. Check APA references against the published bibliographic details, especially when volume, issue or page information was unavailable.

The workflow produces candidates for human review. Public search coverage is incomplete and a source can return zero records or fail. Institutional publication systems and databases such as Pure, Scopus and Web of Science may have further records. 

