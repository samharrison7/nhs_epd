# NHS EPD — Ibuprofen prescribing

Tools to download and process NHS [English Prescribing Dataset (EPD, with SNOMED
code)](https://opendata.nhsbsa.net/dataset/english-prescribing-dataset-epd-with-snomed-code)
records for a single chemical substance across every available month
from 2020-11 onwards.

## Contents

| File | Purpose |
|------|---------|
| `app.py` | Download every monthly EPD resource for a substance and merge into one CSV (Python). |
| `app.R` | Equivalent downloader written in R. |
| `split_csv.py` | Split the merged CSV into 6-month period files (uses polars). |


## Setup

This project uses [pixi](https://pixi.sh) for its Python environment:

```bash
pixi install
```

## Usage

Download and merge all months for the substance:

```bash
pixi run python app.py
```

Split the merged CSV into 6-month files:

```bash
pixi run python split_csv.py
```
