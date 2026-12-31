# Databricks notebook source
# MAGIC %md
# MAGIC # 01. Generate synthetic TAF-style files
# MAGIC These files are synthetic. They are not T-MSIS, not TAF, and not CMS data.
# MAGIC The layout copies the kinds of fields an analyst sees in TAF demographic
# MAGIC eligibility, other services, and pharmacy claims.

# COMMAND ----------

from __future__ import annotations

import csv
import os
import random
from datetime import date, timedelta

SEED = 20261007
N_BENEFICIARIES = 4000
YEAR = 2022

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, "data")

ELIG_GROUPS = [
    "CHILD",
    "ADULT",
    "EXPANSION_ADULT",
    "DISABLED",
    "AGED",
]

# A short NDC list for the demonstration. These are real NDC formats, but the
# claims themselves are invented.
BUP_NDCS = [
    "12496120203",  # Suboxone film example format
    "00054018813",  # buprenorphine-naloxone tablet example format
    "59385001201",  # Sublocade example format
]
OTHER_NDCS = ["00071015523", "00093721410", "00378018101"]

OUD_DX = ["F1120", "F1121", "F1110"]
OTHER_DX = ["E119", "I10", "J069", "M545"]


def month_starts(year: int) -> list[date]:
    return [date(year, m, 1) for m in range(1, 13)]


def write_csv(path: str, rows: list[dict], fieldnames: list[str]) -> None:
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fieldnames=fieldnames)
        writer.writeheader()
        writer.writerows(rows)


def main() -> None:
    rng = random.Random(SEED)
    months = month_starts(YEAR)
    demo_rows = []
    ot_rows = []
    rx_rows = []
    claim_id = 1

    for i in range(1, N_BENEFICIARIES + 1):
        bene_id = f"SYN{i:06d}"
        age = rng.choice(
            [rng.randint(0, 17)] * 3
            + [rng.randint(18, 64)] * 6
            + [rng.randint(65, 89)] * 1
        )
        sex = rng.choice(["F", "M"])
        if age < 18:
            group = "CHILD"
        elif age >= 65:
            group = "AGED"
        else:
            group = rng.choice(["ADULT", "EXPANSION_ADULT", "DISABLED"])
        # Enrollment pattern: most people are enrolled all year. Some have a gap.
        enrolled = [True] * 12
        if rng.random() < 0.12:
            gap_start = rng.randint(1, 9)
            gap_len = rng.randint(1, 3)
            for m in range(gap_start, min(12, gap_start + gap_len)):
                enrolled[m] = False
        for m_idx, start in enumerate(months):
            demo_rows.append(
                {
                    "MSIS_ID": bene_id,
                    "STATE_CD": "NE",
                    "ELGBL_YEAR": YEAR,
                    "ELGBL_MONTH": m_idx + 1,
                    "ENROLLED_FLAG": int(enrolled[m_idx]),
                    "ELIGIBILITY_GROUP": group if enrolled[m_idx] else "",
                    "AGE": age,
                    "SEX": sex,
                    "BIRTH_DATE": date(YEAR - age, 6, 15).isoformat(),
                }
            )

        has_oud = age >= 18 and age <= 64 and rng.random() < 0.08
        if has_oud:
            dx_month = rng.randint(1, 12)
            if enrolled[dx_month - 1]:
                ot_rows.append(
                    {
                        "CLM_ID": f"OT{claim_id:08d}",
                        "MSIS_ID": bene_id,
                        "SRVC_BGN_DT": date(YEAR, dx_month, rng.randint(1, 28)).isoformat(),
                        "DGNS_CD_1": rng.choice(OUD_DX),
                        "DGNS_CD_2": rng.choice(OTHER_DX),
                        "CLM_TYPE": "OT",
                    }
                )
                claim_id += 1
                if rng.random() < 0.62:
                    fill_month = min(12, dx_month + rng.randint(0, 2))
                    if enrolled[fill_month - 1]:
                        rx_rows.append(
                            {
                                "CLM_ID": f"RX{claim_id:08d}",
                                "MSIS_ID": bene_id,
                                "RX_FILL_DT": date(YEAR, fill_month, rng.randint(1, 28)).isoformat(),
                                "NDC": rng.choice(BUP_NDCS),
                                "DAYS_SUPPLY": rng.choice([7, 14, 28, 30]),
                                "CLM_TYPE": "RX",
                            }
                        )
                        claim_id += 1
        # Background pharmacy claims.
        for _ in range(rng.randint(0, 3)):
            m = rng.randint(1, 12)
            if enrolled[m - 1]:
                rx_rows.append(
                    {
                        "CLM_ID": f"RX{claim_id:08d}",
                        "MSIS_ID": bene_id,
                        "RX_FILL_DT": date(YEAR, m, rng.randint(1, 28)).isoformat(),
                        "NDC": rng.choice(OTHER_NDCS),
                        "DAYS_SUPPLY": rng.choice([15, 30, 90]),
                        "CLM_TYPE": "RX",
                    }
                )
                claim_id += 1

    # Inject a few QA problems on purpose so the checks have something to find.
    if rx_rows:
        dup = dict(rx_rows[0])
        rx_rows.append(dup)
    ot_rows.append(
        {
            "CLM_ID": "OTBAD0001",
            "MSIS_ID": "SYN000001",
            "SRVC_BGN_DT": "2022-03-04",
            "DGNS_CD_1": "ZZZZ",
            "DGNS_CD_2": "",
            "CLM_TYPE": "OT",
        }
    )

    write_csv(
        os.path.join(OUT, "taf_de_synthetic.csv"),
        demo_rows,
        [
            "MSIS_ID",
            "STATE_CD",
            "ELGBL_YEAR",
            "ELGBL_MONTH",
            "ENROLLED_FLAG",
            "ELIGIBILITY_GROUP",
            "AGE",
            "SEX",
            "BIRTH_DATE",
        ],
    )
    write_csv(
        os.path.join(OUT, "taf_ot_synthetic.csv"),
        ot_rows,
        ["CLM_ID", "MSIS_ID", "SRVC_BGN_DT", "DGNS_CD_1", "DGNS_CD_2", "CLM_TYPE"],
    )
    write_csv(
        os.path.join(OUT, "taf_rx_synthetic.csv"),
        rx_rows,
        ["CLM_ID", "MSIS_ID", "RX_FILL_DT", "NDC", "DAYS_SUPPLY", "CLM_TYPE"],
    )
    print(f"Wrote synthetic files for {N_BENEFICIARIES} beneficiaries to {OUT}")


if __name__ == "__main__":
    main()
