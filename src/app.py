"""Download NHS English Prescribing Dataset (EPD) records for a given chemical
substance across a range of months, and merge them into a single CSV file.

Data sources:
  * SNOMED-coded EPD (2020-11 onwards), preferred where available:
      https://opendata.nhsbsa.net/dataset/english-prescribing-dataset-epd-with-snomed-code
  * Plain EPD (2014-01 onwards), used as a fallback for months the SNOMED dataset
    does not cover (i.e. before 2020-11):
      https://opendata.nhsbsa.net/dataset/english-prescribing-data-epd

Notes on the API (discovered by probing it):
  * Monthly data live in separate resources named EPD_SNOMED_YYYYMM (SNOMED dataset,
    from 2020-11) or EPD_YYYYMM (plain dataset, from 2014-01). For each month within
    the requested range we use the SNOMED resource if it exists, else the plain one.
    The plain dataset is identical to the older SNOMED schema but without SNOMED_CODE
    (left blank in the output).
  * The datastore_search_sql endpoint and the `filters` parameter both fail on these
    very large tables, so we use the full-text `q` search instead.
  * `q={"FIELD": "value"}` does a *word* match, not an exact match, so we post-filter
    rows to an exact equality on the substance-name field.
  * Max page size is 32000 rows; the reported `total` is unreliable, so we paginate
    until a page returns fewer rows than requested.

  * The column schema has changed over time, so we normalise every month onto one
    canonical set of columns (the current naming). Three variants seen:
      - 202011-202204: STP_*, name in CHEMICAL_SUBSTANCE_BNF_DESCR, BNF_CODE/BNF_DESCRIPTION, ADQUSAGE
      - 202205-202502: as above but ICB_* instead of STP_*
      - 202503-      : ICB_*, name in BNF_CHEMICAL_SUBSTANCE, BNF_PRESENTATION_*, ADQ_USAGE
    Schema is detected per-resource from its field list, so future changes that only
    rename back/forth between these are handled automatically.
"""

import csv
import json
import time
import urllib.error
import urllib.parse
import urllib.request

# ---------------------------------------------------------------------------
# Configuration
# ---------------------------------------------------------------------------
CHEMICAL_SUBSTANCE = "Ibuprofen"   # exact substance name to keep
START_YEAR_MONTH = "201401"        # earliest month to include (YYYYMM)
END_YEAR_MONTH = "201402"                # latest month to include (YYYYMM); "" = no upper bound
OUTPUT_CSV = f"{CHEMICAL_SUBSTANCE}_epd_{START_YEAR_MONTH}_to_{'present' if END_YEAR_MONTH=='' else END_YEAR_MONTH}.csv"

API_ROOT = "https://opendata.nhsbsa.net/api/3/action"
# Datasets to draw months from. The SNOMED-coded dataset is preferred; the plain
# EPD dataset fills in months it does not cover (before 2020-11).
SNOMED_PACKAGE = "english-prescribing-dataset-epd-with-snomed-code"
EPD_PACKAGE = "english-prescribing-data-epd"
PAGE_SIZE = 32000                  # max rows the API returns per request
REQUEST_TIMEOUT = 120              # seconds
MAX_RETRIES = 5
RETRY_BACKOFF = 5                  # seconds, multiplied by attempt number
POLITE_DELAY = 0.5                 # seconds between requests

# Canonical output columns (current EPD naming). BNF_CHEMICAL_SUBSTANCE holds the
# substance *name*; BNF_CHEMICAL_SUBSTANCE_CODE holds its code.
CANONICAL_FIELDS = [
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
    "UNIDENTIFIED", "SNOMED_CODE",
]


def api_get(action, params):
    """Call a CKAN API action with retry/backoff, returning the parsed `result`."""
    url = "{}/{}?{}".format(API_ROOT, action, urllib.parse.urlencode(params))
    last_err = None
    for attempt in range(1, MAX_RETRIES + 1):
        try:
            with urllib.request.urlopen(url, timeout=REQUEST_TIMEOUT) as response:
                payload = json.loads(response.read().decode("utf-8"))
            if not payload.get("success"):
                raise RuntimeError("API reported failure: {}".format(payload.get("error")))
            return payload["result"]
        except (urllib.error.URLError, urllib.error.HTTPError, TimeoutError, RuntimeError) as err:
            last_err = err
            wait = RETRY_BACKOFF * attempt
            print("    request failed ({}); retry {}/{} in {}s".format(err, attempt, MAX_RETRIES, wait))
            time.sleep(wait)
    raise RuntimeError("giving up after {} retries: {}".format(MAX_RETRIES, last_err))


def _package_month_resources(package_id, prefix):
    """Return {YYYYMM: resource_name} for monthly resources in a package."""
    result = api_get("package_show", {"id": package_id})
    months = {}
    for resource in result["resources"]:
        name = resource["name"]
        if name.startswith(prefix):
            yyyymm = name[len(prefix):]
            if yyyymm.isdigit() and len(yyyymm) == 6:
                months[yyyymm] = name
    return months


def list_month_resources():
    """Resource names within the configured range, oldest first.

    The SNOMED-coded dataset is preferred; the plain EPD dataset fills in months it
    does not cover (before 2020-11). Where a month exists in both, SNOMED wins.
    """
    by_month = _package_month_resources(EPD_PACKAGE, "EPD_")
    by_month.update(_package_month_resources(SNOMED_PACKAGE, "EPD_SNOMED_"))
    selected = [
        (yyyymm, name) for yyyymm, name in by_month.items()
        if yyyymm >= START_YEAR_MONTH and (not END_YEAR_MONTH or yyyymm <= END_YEAR_MONTH)
    ]
    return [name for _, name in sorted(selected)]


def resource_fields(resource_name):
    """Return the list of column ids for a resource."""
    result = api_get("datastore_search", {"resource_id": resource_name, "limit": 0})
    return [f["id"] for f in result["fields"]]


def name_field_for(fields):
    """Which column holds the substance *name* in this schema."""
    return "CHEMICAL_SUBSTANCE_BNF_DESCR" if "CHEMICAL_SUBSTANCE_BNF_DESCR" in fields else "BNF_CHEMICAL_SUBSTANCE"


def normalise(record):
    """Map a raw record (any of the known schemas) onto CANONICAL_FIELDS."""
    has_new = "BNF_CHEMICAL_SUBSTANCE_CODE" in record  # current-schema marker
    year_month = record.get("YEAR_MONTH")
    if isinstance(year_month, int) or (isinstance(year_month, str) and year_month.isdigit() and len(year_month) == 6):
        ym = str(year_month)
        year_month = "{}-{}".format(ym[:4], ym[4:])  # 202011 -> 2020-11
    return {
        "YEAR_MONTH": year_month,
        "REGIONAL_OFFICE_NAME": record.get("REGIONAL_OFFICE_NAME"),
        "REGIONAL_OFFICE_CODE": record.get("REGIONAL_OFFICE_CODE"),
        "ICB_NAME": record.get("ICB_NAME", record.get("STP_NAME")),
        "ICB_CODE": record.get("ICB_CODE", record.get("STP_CODE")),
        "PCO_NAME": record.get("PCO_NAME"),
        "PCO_CODE": record.get("PCO_CODE"),
        "PRACTICE_NAME": record.get("PRACTICE_NAME"),
        "PRACTICE_CODE": record.get("PRACTICE_CODE"),
        "ADDRESS_1": record.get("ADDRESS_1"),
        "ADDRESS_2": record.get("ADDRESS_2"),
        "ADDRESS_3": record.get("ADDRESS_3"),
        "ADDRESS_4": record.get("ADDRESS_4"),
        "POSTCODE": record.get("POSTCODE"),
        # In the old schema BNF_CHEMICAL_SUBSTANCE held the *code* and the name lived
        # in CHEMICAL_SUBSTANCE_BNF_DESCR; in the new schema those roles split into
        # BNF_CHEMICAL_SUBSTANCE_CODE (code) and BNF_CHEMICAL_SUBSTANCE (name).
        "BNF_CHEMICAL_SUBSTANCE_CODE": record.get("BNF_CHEMICAL_SUBSTANCE_CODE") if has_new else record.get("BNF_CHEMICAL_SUBSTANCE"),
        "BNF_CHEMICAL_SUBSTANCE": record.get("BNF_CHEMICAL_SUBSTANCE") if has_new else record.get("CHEMICAL_SUBSTANCE_BNF_DESCR"),
        "BNF_PRESENTATION_CODE": record.get("BNF_PRESENTATION_CODE", record.get("BNF_CODE")),
        "BNF_PRESENTATION_NAME": record.get("BNF_PRESENTATION_NAME", record.get("BNF_DESCRIPTION")),
        "BNF_CHAPTER_PLUS_CODE": record.get("BNF_CHAPTER_PLUS_CODE"),
        "QUANTITY": record.get("QUANTITY"),
        "ITEMS": record.get("ITEMS"),
        "TOTAL_QUANTITY": record.get("TOTAL_QUANTITY"),
        "ADQ_USAGE": record.get("ADQ_USAGE", record.get("ADQUSAGE")),
        "NIC": record.get("NIC"),
        "ACTUAL_COST": record.get("ACTUAL_COST"),
        "UNIDENTIFIED": record.get("UNIDENTIFIED"),
        "SNOMED_CODE": record.get("SNOMED_CODE"),
    }


def fetch_month(resource_name):
    """Yield normalised rows for CHEMICAL_SUBSTANCE in one monthly resource (exact match)."""
    name_field = name_field_for(resource_fields(resource_name))
    offset = 0
    while True:
        result = api_get("datastore_search", {
            "resource_id": resource_name,
            "q": json.dumps({name_field: CHEMICAL_SUBSTANCE}),
            "limit": PAGE_SIZE,
            "offset": offset,
        })
        records = result["records"]
        for record in records:
            if record.get(name_field) == CHEMICAL_SUBSTANCE:  # exact match (q is a word match)
                yield normalise(record)
        if len(records) < PAGE_SIZE:
            break
        offset += PAGE_SIZE
        time.sleep(POLITE_DELAY)


def main():
    months = list_month_resources()
    print("Found {} monthly resources ({} to {})".format(len(months), months[0], months[-1]))

    total_rows = 0
    with open(OUTPUT_CSV, "w", newline="", encoding="utf-8") as out_file:
        writer = csv.DictWriter(out_file, fieldnames=CANONICAL_FIELDS, extrasaction="ignore")
        writer.writeheader()
        for resource_name in months:
            print("Fetching {} ...".format(resource_name))
            month_rows = 0
            for record in fetch_month(resource_name):
                writer.writerow(record)
                month_rows += 1
                total_rows += 1
            print("    {} rows".format(month_rows))
            time.sleep(POLITE_DELAY)

    print("Done. Wrote {} rows for '{}' to {}".format(total_rows, CHEMICAL_SUBSTANCE, OUTPUT_CSV))


if __name__ == "__main__":
    main()
