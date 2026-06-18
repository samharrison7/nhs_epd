#!/usr/bin/env Rscript

# Split the ibuprofen EPD CSV into 6-month period files using polars (r-polars).
#
# Periods: H1 = Jan-Jun, H2 = Jul-Dec, named e.g. ibuprofen_2020_H2.csv.
# Uses lazy scanning so the 1.7 GB source never loads fully into memory.
#
# This is a direct port of split_csv.py. It needs the `polars` R package
# (https://pola-rs.github.io/r-polars/). That package compiles from Rust source
# unless a binary is available, so a Rust toolchain (cargo) may be required:
#   install.packages("polars", repos = "https://rpolars.r-universe.dev")
# It is NOT on conda-forge, so pixi cannot provide it.

library(polars)

SRC <- "ibuprofen_epd_2020_onwards.csv"

lf <- pl$scan_csv(SRC, infer_schema_length = 10000)

# YEAR_MONTH looks like "2020-11"; derive year and half-year period.
lf <- lf$with_columns(
  pl$col("YEAR_MONTH")$str$slice(0, 4)$alias("_year"),
  (pl$col("YEAR_MONTH")$str$slice(5, 2)$cast(pl$Int32) <= 6)$alias("_h1")
)

periods <- lf$select("_year", "_h1")$
  unique()$
  sort("_year", "_h1")$
  collect(streaming = TRUE)

periods_df <- as.data.frame(periods)

for (i in seq_len(nrow(periods_df))) {
  year <- periods_df[["_year"]][i]
  h1   <- periods_df[["_h1"]][i]
  half <- if (isTRUE(h1)) "H1" else "H2"
  out  <- sprintf("ibuprofen_%s_%s.csv", year, half)

  part <- lf$
    filter((pl$col("_year") == year) & (pl$col("_h1") == h1))$
    drop("_year", "_h1")$
    collect(streaming = TRUE)

  part$write_csv(out)
  cat(sprintf("%s: %s rows\n", out, format(part$height, big.mark = ",")))
}
