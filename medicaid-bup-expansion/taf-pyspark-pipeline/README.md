# Synthetic TAF-style pipeline for an OUD pharmacotherapy measure

This folder is a methods demonstration. The files are synthetic. They are not T-MSIS, not TAF, and not CMS data. Nothing here is a Core Set submission.

The point is to show the steps a Medicaid analyst would run on TAF: ingest, QA, continuous enrollment, and a Core Set-style pharmacotherapy measure.

## What the real TAF files are

| Demonstration file | Real TAF file | What it carries |
| --- | --- | --- |
| `taf_de_synthetic.csv` | TAF Demographic and Eligibility (DE) | Monthly enrollment, eligibility group, age, sex |
| `taf_ot_synthetic.csv` | TAF Other Services (OT) | Claim dates and diagnosis codes |
| `taf_rx_synthetic.csv` | TAF Pharmacy (RX) | Fill dates and NDCs |

A production run would also use the TAF annual files, the CMS DQ Atlas checks, and the official Adult Core Set value sets. This demonstration uses a short invented NDC list and ICD-10-CM codes that start with F11.

## Steps

1. `01_generate_synthetic.py` writes 4,000 synthetic beneficiaries for 2022, seed 20261007. A duplicate pharmacy claim and an invalid diagnosis are inserted so the QA checks have something to find.
2. `02_ingest_and_qa.py` reads the files in PySpark and writes row counts, duplicate claim IDs, enrollment gaps, invalid diagnosis codes, invalid NDCs, and pharmacy claims with no enrollment.
3. `03_measure_oud_ad.py` keeps adults 18 to 64 with at least 11 enrolled months, flags an F11 diagnosis, and computes the share with a buprenorphine NDC, by eligibility group. A cell under 11 is not written.
4. `04_figures.py` draws the QA flags, the measure by eligibility group, and the pipeline diagram.

The measure is Core Set-style. It is not the official Use of Pharmacotherapy for Opioid Use Disorder (OUD-AD) specification. The official measure has its own enrollment rules, value sets, and treatment of methadone and naltrexone.

## Result from this synthetic run

On the synthetic file, 191 continuously enrolled adults had an F11 diagnosis, and 115 of them had a buprenorphine fill. The demonstration rate is 60.2%. By eligibility group: adult 64.3% (56 people), disabled 60.6% (71 people), expansion adult 56.2% (64 people). These numbers describe the synthetic generator, not a Medicaid program.

## Run

```bash
pip install -r requirements.txt
python3 run_pipeline.py
```

The scripts are plain Python files with Databricks notebook headers, so they can be pasted into a Databricks notebook. Local runs use `SparkSession.builder.master("local[*]")`.

## Figures

- [QA flags](output/figure-qa-checks.png)
- [Measure by eligibility group](output/figure-oud-ad-by-group.png)
- [Pipeline](output/figure-pipeline.png)
