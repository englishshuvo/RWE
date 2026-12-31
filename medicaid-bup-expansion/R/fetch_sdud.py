#!/usr/bin/env python3
"""Stream CMS SDUD yearly CSVs and keep buprenorphine-related rows only.

The yearly files are hundreds of megabytes. This script never writes the full
file to disk. It keeps rows whose product name matches an OUD or pain
buprenorphine token, plus the header. National XX rows are kept in the extract
and dropped later in R.
"""

from __future__ import annotations

import csv
import hashlib
import io
import json
import os
import sys
import time
import urllib.request
from datetime import datetime, timezone

# SDUD product names are often truncated to 10 characters, so the generic
# ingredient appears as BUPRENORPH, Buprenorph, BUPREN/NAL, and similar.
# BUPREN catches those truncated strings and BUPRENEX.
TOKENS = (
    "BUPREN",
    "SUBOXONE",
    "ZUBSOLV",
    "BUNAVAIL",
    "SUBLOCADE",
    "BRIXADI",
    "SUBUTEX",
    "BUTRANS",
    "BELBUCA",
    "PROBUPHINE",
)

YEARS = {
    2010: "https://download.medicaid.gov/data/StateDrugUtilizationData-2010.csv",
    2011: "https://download.medicaid.gov/data/StateDrugUtilizationData-2011.csv",
    2012: "https://download.medicaid.gov/data/StateDrugUtilizationData-2012.csv",
    2013: "https://download.medicaid.gov/data/StateDrugUtilizationData-2013.csv",
    2014: "https://download.medicaid.gov/data/StateDrugUtilizationData-2014.csv",
    2015: "https://download.medicaid.gov/data/StateDrugUtilizationData-2015.csv",
    2016: "https://download.medicaid.gov/data/StateDrugUtilizationData-2016.csv",
    2017: "https://download.medicaid.gov/data/StateDrugUtilizationData-2017.csv",
    2018: "https://download.medicaid.gov/data/StateDrugUtilizationData-2018.csv",
    2019: "https://download.medicaid.gov/data/StateDrugUtilizationData-2019.csv",
    2020: "https://download.medicaid.gov/data/sdud2020_updatedJuly2026.csv",
    2021: "https://download.medicaid.gov/data/sdud2021_updated11242026.csv",
    2022: "https://download.medicaid.gov/data/sdud2022_updated11242026.csv",
    2023: "https://download.medicaid.gov/data/sdud2023_updated11242026.csv",
    2024: "https://download.medicaid.gov/data/sdud2024_updated11242026.csv",
    2025: "https://download.medicaid.gov/data/sdud2025_updated11242026.csv",
}


def utc_now() -> str:
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def keep_name(name: str) -> bool:
    upper = (name or "").upper()
    return any(tok in upper for tok in TOKENS)


def fetch_year(year: int, url: str, out_dir: str) -> dict:
    os.makedirs(out_dir, exist_ok=True)
    out_path = os.path.join(out_dir, f"sdud-bup-{year}.csv")
    started = utc_now()
    t0 = time.time()
    req = urllib.request.Request(url, headers={"User-Agent": "RWE-medicaid-bup-expansion/1.0"})
    hasher = hashlib.sha256()
    n_in = 0
    n_keep = 0
    with urllib.request.urlopen(req, timeout=300) as resp:
        status = getattr(resp, "status", 200)
        raw = resp
        # Hash the full stream while decoding CSV.
        class HashingReader(io.RawIOBase):
            def __init__(self, fp):
                self.fp = fp

            def read(self, n=-1):
                chunk = self.fp.read(n)
                if chunk:
                    hasher.update(chunk)
                return chunk

            def readable(self):
                return True

        text = io.TextIOWrapper(HashingReader(raw), encoding="utf-8", newline="")
        reader = csv.DictReader(text)
        if reader.fieldnames is None:
            raise RuntimeError(f"No header in {url}")
        fieldnames = [f.strip() for f in reader.fieldnames]
        with open(out_path, "w", newline="", encoding="utf-8") as out:
            writer = csv.DictWriter(out, fieldnames=fieldnames, extrasaction="ignore")
            writer.writeheader()
            for row in reader:
                n_in += 1
                name = row.get("Product Name") or row.get("Product Name".strip()) or ""
                if keep_name(name):
                    writer.writerow({k.strip(): (row.get(k) or "") for k in reader.fieldnames})
                    n_keep += 1
    finished = utc_now()
    rec = {
        "year": year,
        "url": url,
        "http_status": status,
        "sha256_full_file": hasher.hexdigest(),
        "rows_read": n_in,
        "rows_kept": n_keep,
        "extract_path": out_path,
        "started_at": started,
        "finished_at": finished,
        "seconds": round(time.time() - t0, 1),
    }
    print(json.dumps(rec), flush=True)
    return rec


def main() -> int:
    root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    out_dir = os.path.join(root, "data", "sdud")
    log_path = os.path.join(root, "data", "sdud-fetch-log.json")
    years = YEARS
    if len(sys.argv) > 1:
        wanted = {int(x) for x in sys.argv[1:]}
        years = {y: u for y, u in YEARS.items() if y in wanted}
    records = []
    if os.path.exists(log_path):
        with open(log_path, encoding="utf-8") as f:
            records = json.load(f)
    done = {r["year"] for r in records if os.path.exists(r.get("extract_path", ""))}
    for year, url in years.items():
        extract = os.path.join(out_dir, f"sdud-bup-{year}.csv")
        if year in done and os.path.exists(extract):
            print(f"skip {year}", flush=True)
            continue
        rec = fetch_year(year, url, out_dir)
        records = [r for r in records if r.get("year") != year]
        records.append(rec)
        records.sort(key=lambda r: r["year"])
        with open(log_path, "w", encoding="utf-8") as f:
            json.dump(records, f, indent=2)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
