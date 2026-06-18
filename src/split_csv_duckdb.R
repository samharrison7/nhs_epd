#!/usr/bin/env Rscript

# Split the ibuprofen EPD CSV into 6-month period files using DuckDB.
#
# Periods: H1 = Jan-Jun, H2 = Jul-Dec, named e.g. ibuprofen_2020_H2.csv.
# DuckDB streams the CSV scan and the COPY write, so the 1.7 GB source never
# loads fully into memory (a modest memory_limit is set to enforce this).
#
# R port of split_csv.py. Dependencies: duckdb, DBI (both on conda-forge, so
# `pixi add r-duckdb` provides them). Run with: pixi run Rscript split_csv_duckdb.R
#
# Note: COPY ... (FORMAT CSV) uses minimal quoting (only fields containing the
# delimiter, a quote, or a newline), matching split_csv.py's polars output.

suppressPackageStartupMessages(library(duckdb))

SRC <- "ibuprofen_epd_2020_onwards.csv"

con <- dbConnect(duckdb::duckdb())
on.exit(dbDisconnect(con, shutdown = TRUE), add = TRUE)

invisible(dbExecute(con, "SET memory_limit = '2GB'"))

# Expose the CSV as a streaming view. YEAR_MONTH looks like "2020-11".
invisible(dbExecute(con, sprintf(
  "CREATE VIEW src AS SELECT * FROM read_csv_auto('%s', header = true)", SRC)))

# Distinct year + half-year periods present in the data.
periods <- dbGetQuery(con, "
  SELECT DISTINCT
    substr(YEAR_MONTH, 1, 4)                    AS year,
    CAST(substr(YEAR_MONTH, 6, 2) AS INTEGER) <= 6 AS h1
  FROM src
  ORDER BY year, h1")

for (i in seq_len(nrow(periods))) {
  year <- periods$year[i]
  h1   <- periods$h1[i]
  half <- if (isTRUE(h1)) "H1" else "H2"
  out  <- sprintf("ibuprofen_%s_%s.csv", year, half)

  # Half-year predicate: H1 = months 1-6, H2 = months 7-12.
  month_cond <- if (isTRUE(h1)) "<= 6" else "> 6"

  n <- dbExecute(con, sprintf(
    "COPY (
       SELECT * FROM src
       WHERE substr(YEAR_MONTH, 1, 4) = '%s'
         AND CAST(substr(YEAR_MONTH, 6, 2) AS INTEGER) %s
     ) TO '%s' (HEADER, FORMAT CSV)",
    year, month_cond, out))

  cat(sprintf("%s: %s rows\n", out, format(n, big.mark = ",")))
}
