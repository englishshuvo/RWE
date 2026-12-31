# Databricks notebook source
# MAGIC %md
# MAGIC # 02. Ingest synthetic files and run QA checks
# MAGIC Local run: `python 02_ingest_and_qa.py`
# MAGIC On Databricks, point the paths at the mounted synthetic files or at real TAF tables.

# COMMAND ----------

from __future__ import annotations

import os

from pyspark.sql import SparkSession
from pyspark.sql import functions as F

HERE = os.path.dirname(os.path.abspath(__file__))
DATA = os.path.join(HERE, "data")
OUT = os.path.join(HERE, "output")


def spark_session() -> SparkSession:
    return (
        SparkSession.builder.master("local[*]")
        .appName("taf-oud-demo-qa")
        .config("spark.ui.enabled", "false")
        .config("spark.sql.shuffle.partitions", "8")
        .getOrCreate()
    )


def main() -> None:
    os.makedirs(OUT, exist_ok=True)
    spark = spark_session()
    de = spark.read.option("header", True).option("inferSchema", True).csv(
        os.path.join(DATA, "taf_de_synthetic.csv")
    )
    ot = spark.read.option("header", True).csv(os.path.join(DATA, "taf_ot_synthetic.csv"))
    rx = spark.read.option("header", True).csv(os.path.join(DATA, "taf_rx_synthetic.csv"))

    qa_rows = []

    def add(check: str, value: int, note: str) -> None:
        qa_rows.append({"check": check, "value": int(value), "note": note})

    add("de_rows", de.count(), "Demographic-eligibility rows")
    add("ot_rows", ot.count(), "Other-services claim rows")
    add("rx_rows", rx.count(), "Pharmacy claim rows")
    add("de_beneficiaries", de.select("MSIS_ID").distinct().count(), "Distinct MSIS_ID in DE")
    add(
        "rx_duplicate_claim_ids",
        rx.groupBy("CLM_ID").count().filter(F.col("count") > 1).count(),
        "Pharmacy claim IDs that appear more than once",
    )
    add(
        "ot_duplicate_claim_ids",
        ot.groupBy("CLM_ID").count().filter(F.col("count") > 1).count(),
        "Other-services claim IDs that appear more than once",
    )

    enrolled = de.filter(F.col("ENROLLED_FLAG") == 1)
    months = enrolled.groupBy("MSIS_ID").agg(F.countDistinct("ELGBL_MONTH").alias("n_months"))
    add(
        "beneficiaries_with_enrollment_gap",
        months.filter(F.col("n_months") < 12).count(),
        "Enrolled in fewer than 12 months",
    )

    valid_dx = F.col("DGNS_CD_1").rlike("^[A-TV-Z][0-9][0-9A-Z]{1,5}$")
    add(
        "ot_invalid_diagnosis",
        ot.filter(~valid_dx).count(),
        "Other-services rows whose first diagnosis is not an ICD-10-CM pattern",
    )
    add(
        "rx_invalid_ndc",
        rx.filter(~F.col("NDC").rlike("^[0-9]{11}$")).count(),
        "Pharmacy rows whose NDC is not 11 digits",
    )
    add(
        "rx_claims_without_enrollment",
        rx.join(
            enrolled.select("MSIS_ID").distinct(),
            on="MSIS_ID",
            how="left_anti",
        ).count(),
        "Pharmacy claims for IDs with no enrolled month",
    )

    qa = spark.createDataFrame(qa_rows)
    qa.coalesce(1).write.mode("overwrite").option("header", True).csv(
        os.path.join(OUT, "qa_table_spark")
    )
    # Also write a single CSV that is easy to open.
    pdf = qa.toPandas()
    pdf.to_csv(os.path.join(OUT, "qa-table.csv"), index=False)
    print(pdf.to_string(index=False))
    spark.stop()


if __name__ == "__main__":
    main()
