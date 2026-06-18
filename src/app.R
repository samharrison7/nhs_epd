#!/usr/bin/env Rscript

# Download NHS English Prescribing Dataset (EPD) records for a given chemical
# substance across a range of months, and merge them into a single CSV file.
#
# Data sources:
#   * SNOMED-coded EPD (2020-11 onwards), preferred where available:
#       https://opendata.nhsbsa.net/dataset/english-prescribing-dataset-epd-with-snomed-code
#   * Plain EPD (2014-01 onwards), used as a fallback for months the SNOMED dataset
#     does not cover (i.e. before 2020-11):
#       https://opendata.nhsbsa.net/dataset/english-prescribing-data-epd
#
# Notes on the API (discovered by probing it):
#   * Monthly data live in separate resources named EPD_SNOMED_YYYYMM (SNOMED
#     dataset, from 2020-11) or EPD_YYYYMM (plain dataset, from 2014-01). For each
#     month in the requested range we use the SNOMED resource if it exists, else the
#     plain one. The plain dataset matches the older SNOMED schema but without
#     SNOMED_CODE (left blank in the output).
#   * The datastore_search_sql endpoint and the `filters` parameter both fail on
#     these very large tables, so we use the full-text `q` search instead.
#   * q={"FIELD": "value"} does a *word* match, not an exact match, so we post-filter
#     rows to an exact equality on the substance-name field.
#   * Max page size is 32000 rows; the reported `total` is unreliable, so we paginate
#     until a page returns fewer rows than requested.
#   * The column schema has changed over time, so we normalise every month onto one
#     canonical set of columns (the current naming). Three variants seen:
#       - 202011-202204: STP_*, name in CHEMICAL_SUBSTANCE_BNF_DESCR, BNF_CODE/BNF_DESCRIPTION, ADQUSAGE
#       - 202205-202502: as above but ICB_* instead of STP_*
#       - 202503-      : ICB_*, name in BNF_CHEMICAL_SUBSTANCE, BNF_PRESENTATION_*, ADQ_USAGE
#     Schema is detected per-resource from its field list, so future changes that
#     only rename back/forth between these are handled automatically.
#
# Dependencies: jsonlite (installed into a user library on first run if missing).
# HTTP is done with base R url()/readLines (libcurl-backed).

# --- ensure jsonlite is available ---------------------------------------------
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  user_lib <- Sys.getenv("R_LIBS_USER")
  if (user_lib == "") user_lib <- file.path(path.expand("~"), "R", "libs")
  dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
  .libPaths(user_lib)
  install.packages("jsonlite", lib = user_lib, repos = "https://cloud.r-project.org")
}

# ------------------------------------------------------------------------------
# Configuration
# ------------------------------------------------------------------------------
CHEMICAL_SUBSTANCE <- "Ibuprofen"   # exact substance name to keep
START_YEAR_MONTH   <- "202011"      # earliest month to include (YYYYMM)
END_YEAR_MONTH     <- ""            # latest month to include (YYYYMM); "" = no upper bound
OUTPUT_CSV         <- "ibuprofen_epd_2020_onwards.csv"

API_ROOT       <- "https://opendata.nhsbsa.net/api/3/action"
# Datasets to draw months from. The SNOMED-coded dataset is preferred; the plain
# EPD dataset fills in months it does not cover (before 2020-11).
SNOMED_PACKAGE <- "english-prescribing-dataset-epd-with-snomed-code"
EPD_PACKAGE    <- "english-prescribing-data-epd"
PAGE_SIZE      <- 32000L             # max rows the API returns per request
REQUEST_TIMEOUT <- 120               # seconds
MAX_RETRIES    <- 5L
RETRY_BACKOFF  <- 5                   # seconds, multiplied by attempt number
POLITE_DELAY   <- 0.5                 # seconds between requests

# Canonical output columns (current EPD naming). BNF_CHEMICAL_SUBSTANCE holds the
# substance *name*; BNF_CHEMICAL_SUBSTANCE_CODE holds its code.
CANONICAL_FIELDS <- c(
  "YEAR_MONTH",
  "REGIONAL_OFFICE_NAME", "REGIONAL_OFFICE_CODE",
  "ICB_NAME", "ICB_CODE",
  "PCO_NAME", "PCO_CODE",
  "PRACTICE_NAME", "PRACTICE_CODE",
  "ADDRESS_1", "ADDRESS_2", "ADDRESS_3", "ADDRESS_4", "POSTCODE",
  "BNF_CHEMICAL_SUBSTANCE_CODE", "BNF_CHEMICAL_SUBSTANCE",
  "BNF_PRESENTATION_CODE", "BNF_PRESENTATION_NAME",
  "BNF_CHAPTER_PLUS_CODE",
  "QUANTITY", "ITEMS", "TOTAL_QUANTITY",
  "ADQ_USAGE", "NIC", "ACTUAL_COST",
  "UNIDENTIFIED", "SNOMED_CODE"
)

# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------

# Build an encoded query string from a named list of parameters.
build_url <- function(action, params) {
  parts <- vapply(names(params), function(k) {
    paste0(utils::URLencode(k, reserved = TRUE), "=",
           utils::URLencode(as.character(params[[k]]), reserved = TRUE))
  }, character(1))
  paste0(API_ROOT, "/", action, "?", paste(parts, collapse = "&"))
}

# Call a CKAN API action with retry/backoff, returning the parsed `result`.
api_get <- function(action, params) {
  url <- build_url(action, params)
  options(timeout = REQUEST_TIMEOUT)
  last_err <- NULL
  for (attempt in seq_len(MAX_RETRIES)) {
    result <- tryCatch({
      con <- url(url, open = "rb")
      on.exit(close(con), add = TRUE)
      txt <- paste(readLines(con, warn = FALSE), collapse = "\n")
      payload <- jsonlite::fromJSON(txt, simplifyVector = TRUE)
      if (!isTRUE(payload$success)) stop("API reported failure")
      payload$result
    }, error = function(e) e)
    if (!inherits(result, "error")) return(result)
    last_err <- conditionMessage(result)
    wait <- RETRY_BACKOFF * attempt
    message(sprintf("    request failed (%s); retry %d/%d in %ds",
                    last_err, attempt, MAX_RETRIES, wait))
    Sys.sleep(wait)
  }
  stop(sprintf("giving up after %d retries: %s", MAX_RETRIES, last_err))
}

# Return {YYYYMM -> resource_name} (named vector) for monthly resources in a package.
package_month_resources <- function(package_id, prefix) {
  result <- api_get("package_show", list(id = package_id))
  names_vec <- result$resources$name
  res <- names_vec[grepl(paste0("^", prefix, "[0-9]{6}$"), names_vec)]
  stats::setNames(res, sub(paste0("^", prefix), "", res))
}

# Resource names within the configured range, oldest first. The SNOMED-coded
# dataset is preferred; the plain EPD dataset fills in months it does not cover
# (before 2020-11). Where a month exists in both, SNOMED wins.
list_month_resources <- function() {
  by_month <- package_month_resources(EPD_PACKAGE, "EPD_")
  snomed   <- package_month_resources(SNOMED_PACKAGE, "EPD_SNOMED_")
  by_month[names(snomed)] <- snomed  # overlay SNOMED (preferred)
  yyyymm <- names(by_month)
  keep <- yyyymm >= START_YEAR_MONTH
  if (nzchar(END_YEAR_MONTH)) keep <- keep & yyyymm <= END_YEAR_MONTH
  by_month <- by_month[keep]
  unname(by_month[order(names(by_month))])
}

# Return the column ids for a resource.
resource_fields <- function(resource_name) {
  result <- api_get("datastore_search", list(resource_id = resource_name, limit = 0))
  result$fields$id
}

# Which column holds the substance *name* in this schema.
name_field_for <- function(fields) {
  if ("CHEMICAL_SUBSTANCE_BNF_DESCR" %in% fields) "CHEMICAL_SUBSTANCE_BNF_DESCR" else "BNF_CHEMICAL_SUBSTANCE"
}

# Pull a column from a data.frame if present, else a recycled NA.
col_or_na <- function(df, name) if (name %in% names(df)) df[[name]] else NA

# First present column among `names`, else recycled NA.
coalesce_col <- function(df, names) {
  for (name in names) if (name %in% names(df)) return(df[[name]])
  NA
}

# Map a raw page (data.frame, any known schema) onto CANONICAL_FIELDS.
normalise <- function(df) {
  has_new <- "BNF_CHEMICAL_SUBSTANCE_CODE" %in% names(df)

  ym <- as.character(col_or_na(df, "YEAR_MONTH"))
  six <- grepl("^[0-9]{6}$", ym)
  ym[six] <- paste0(substr(ym[six], 1, 4), "-", substr(ym[six], 5, 6))  # 202011 -> 2020-11

  # In the old schema BNF_CHEMICAL_SUBSTANCE held the *code* and the name lived in
  # CHEMICAL_SUBSTANCE_BNF_DESCR; in the new schema those roles split into
  # BNF_CHEMICAL_SUBSTANCE_CODE (code) and BNF_CHEMICAL_SUBSTANCE (name).
  if (has_new) {
    sub_code <- col_or_na(df, "BNF_CHEMICAL_SUBSTANCE_CODE")
    sub_name <- col_or_na(df, "BNF_CHEMICAL_SUBSTANCE")
  } else {
    sub_code <- col_or_na(df, "BNF_CHEMICAL_SUBSTANCE")
    sub_name <- col_or_na(df, "CHEMICAL_SUBSTANCE_BNF_DESCR")
  }

  data.frame(
    YEAR_MONTH                  = ym,
    REGIONAL_OFFICE_NAME        = col_or_na(df, "REGIONAL_OFFICE_NAME"),
    REGIONAL_OFFICE_CODE        = col_or_na(df, "REGIONAL_OFFICE_CODE"),
    ICB_NAME                    = coalesce_col(df, c("ICB_NAME", "STP_NAME")),
    ICB_CODE                    = coalesce_col(df, c("ICB_CODE", "STP_CODE")),
    PCO_NAME                    = col_or_na(df, "PCO_NAME"),
    PCO_CODE                    = col_or_na(df, "PCO_CODE"),
    PRACTICE_NAME               = col_or_na(df, "PRACTICE_NAME"),
    PRACTICE_CODE               = col_or_na(df, "PRACTICE_CODE"),
    ADDRESS_1                   = col_or_na(df, "ADDRESS_1"),
    ADDRESS_2                   = col_or_na(df, "ADDRESS_2"),
    ADDRESS_3                   = col_or_na(df, "ADDRESS_3"),
    ADDRESS_4                   = col_or_na(df, "ADDRESS_4"),
    POSTCODE                    = col_or_na(df, "POSTCODE"),
    BNF_CHEMICAL_SUBSTANCE_CODE = sub_code,
    BNF_CHEMICAL_SUBSTANCE      = sub_name,
    BNF_PRESENTATION_CODE       = coalesce_col(df, c("BNF_PRESENTATION_CODE", "BNF_CODE")),
    BNF_PRESENTATION_NAME       = coalesce_col(df, c("BNF_PRESENTATION_NAME", "BNF_DESCRIPTION")),
    BNF_CHAPTER_PLUS_CODE       = col_or_na(df, "BNF_CHAPTER_PLUS_CODE"),
    QUANTITY                    = col_or_na(df, "QUANTITY"),
    ITEMS                       = col_or_na(df, "ITEMS"),
    TOTAL_QUANTITY              = col_or_na(df, "TOTAL_QUANTITY"),
    ADQ_USAGE                   = coalesce_col(df, c("ADQ_USAGE", "ADQUSAGE")),
    NIC                         = col_or_na(df, "NIC"),
    ACTUAL_COST                 = col_or_na(df, "ACTUAL_COST"),
    UNIDENTIFIED                = col_or_na(df, "UNIDENTIFIED"),
    SNOMED_CODE                 = col_or_na(df, "SNOMED_CODE"),
    stringsAsFactors            = FALSE,
    check.names                 = FALSE
  )
}

# Return all normalised rows for CHEMICAL_SUBSTANCE in one monthly resource
# (exact match), paging through the datastore.
fetch_month <- function(resource_name) {
  name_field <- name_field_for(resource_fields(resource_name))
  q <- jsonlite::toJSON(stats::setNames(list(CHEMICAL_SUBSTANCE), name_field),
                        auto_unbox = TRUE)
  offset <- 0L
  pages <- list()
  repeat {
    result <- api_get("datastore_search", list(
      resource_id = resource_name,
      q           = q,
      limit       = PAGE_SIZE,
      offset      = offset
    ))
    records <- result$records
    n_rec <- if (is.data.frame(records)) nrow(records) else length(records)
    if (n_rec > 0) {
      norm <- normalise(records)
      norm <- norm[!is.na(norm$BNF_CHEMICAL_SUBSTANCE) &
                     norm$BNF_CHEMICAL_SUBSTANCE == CHEMICAL_SUBSTANCE, , drop = FALSE]
      pages[[length(pages) + 1L]] <- norm
    }
    if (n_rec < PAGE_SIZE) break
    offset <- offset + PAGE_SIZE
    Sys.sleep(POLITE_DELAY)
  }
  if (length(pages) == 0L) return(NULL)
  do.call(rbind, pages)
}

# ------------------------------------------------------------------------------
# Main
# ------------------------------------------------------------------------------
main <- function() {
  months <- list_month_resources()
  message(sprintf("Found %d monthly resources (%s to %s)",
                  length(months), months[1], months[length(months)]))

  if (file.exists(OUTPUT_CSV)) file.remove(OUTPUT_CSV)
  header_written <- FALSE
  total_rows <- 0L

  for (resource_name in months) {
    message(sprintf("Fetching %s ...", resource_name))
    df <- fetch_month(resource_name)
    month_rows <- if (is.null(df)) 0L else nrow(df)
    if (month_rows > 0L) {
      write.table(df, OUTPUT_CSV, sep = ",", row.names = FALSE,
                  col.names = !header_written, append = header_written,
                  qmethod = "double", na = "")
      header_written <- TRUE
      total_rows <- total_rows + month_rows
    }
    message(sprintf("    %d rows", month_rows))
    Sys.sleep(POLITE_DELAY)
  }

  message(sprintf("Done. Wrote %d rows for '%s' to %s",
                  total_rows, CHEMICAL_SUBSTANCE, OUTPUT_CSV))
}

if (sys.nframe() == 0L) main()
