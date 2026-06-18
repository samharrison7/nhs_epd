"""Split the ibuprofen EPD CSV into 6-month period files using polars.

Periods: H1 = Jan-Jun, H2 = Jul-Dec, named e.g. ibuprofen_2020_H2.csv.
Uses lazy scanning so the 1.7 GB source never loads fully into memory.
"""

import polars as pl

SRC = "ibuprofen_epd_2020_onwards.csv"

lf = pl.scan_csv(SRC, infer_schema_length=10000)

# YEAR_MONTH looks like "2020-11"; derive year and half-year period.
lf = lf.with_columns(
    pl.col("YEAR_MONTH").str.slice(0, 4).alias("_year"),
    (pl.col("YEAR_MONTH").str.slice(5, 2).cast(pl.Int32) <= 6).alias("_h1"),
)

periods = (
    lf.select("_year", "_h1")
    .unique()
    .sort("_year", "_h1")
    .collect(streaming=True)
)

for year, h1 in periods.iter_rows():
    half = "H1" if h1 else "H2"
    out = f"ibuprofen_{year}_{half}.csv"
    part = (
        lf.filter((pl.col("_year") == year) & (pl.col("_h1") == h1))
        .drop("_year", "_h1")
        .collect(streaming=True)
    )
    part.write_csv(out)
    print(f"{out}: {part.height:,} rows")
