# Databricks notebook source
# MAGIC %md
# MAGIC # 03. Continuous enrollment and a Core Set-style OUD-AD measure
# MAGIC This is a methods demonstration. It is not the official CMS Adult Core Set
# MAGIC specification. The official OUD-AD measure has its own value sets, enrollment
# MAGIC rules, and reporting instructions.

# COMMAND ----------

from __future__ import annotations

import os

from pyspark.sql import SparkSession
from pyspark.sql import functions as F

HERE = os.path.dirname(os.path.abspath(__file__))
DATA = os.path.join(HERE, "data")
OUT = os.path.join(HERE, "output")

BUP_NDC_PREFIXES_NOTE = "NDC list is the synthetic demonstration list from 01_generate_synthetic.py"
BUP_NDCS = ["12496120203", "00054018813", "59385001201"]
MIN_CELL = 11


def spark_session() -> SparkSession:
    return (
        SparkSession.builder.master("local[*]")
        .appName("taf-oud-demo-measure")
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

    # Drop duplicate pharmacy claim IDs, keeping one row.
    rx = rx.dropDuplicates(["CLM_ID"])
    ot = ot.filter(F.col("DGNS_CD_1").rlike("^[A-TV-Z][0-9][0-9A-Z]{1,5}$"))

    enrolled = de.filter(F.col("ENROLLED_FLAG") == 1)
    months = enrolled.groupBy("MSIS_ID").agg(
        F.countDistinct("ELGBL_MONTH").alias("enrolled_months"),
        F.max("AGE").alias("age"),
        F.first("ELIGIBILITY_GROUP").alias("eligibility_group"),
    )
    # Continuous enrollment: at least 11 months in the measurement year.
    continuous = months.filter(
        (F.col("enrolled_months") >= 11) & (F.col("age") >= 18) & (F.col("age") <= 64)
    )

    oud = (
        ot.filter(F.col("DGNS_CD_1").rlike("^F11"))
        .select("MSIS_ID")
        .distinct()
        .withColumn("has_oud", F.lit(1))
    )
    treated = (
        rx.filter(F.col("NDC").isin(BUP_NDCS))
        .select("MSIS_ID")
        .distinct()
        .withColumn("has_bup", F.lit(1))
    )

    cohort = (
        continuous.join(oud, on="MSIS_ID", how="inner")
        .join(treated, on="MSIS_ID", how="left")
        .fillna({"has_bup": 0})
    )

    by_group = (
        cohort.groupBy("eligibility_group")
        .agg(
            F.count("*").alias("denominator"),
            F.sum("has_bup").alias("numerator"),
        )
        .withColumn("rate", F.col("numerator") / F.col("denominator"))
        .orderBy("eligibility_group")
    )
    pdf = by_group.toPandas()
    # Do not write a cell under 11.
    pdf.loc[pdf["denominator"] < MIN_CELL, ["denominator", "numerator", "rate"]] = None
    pdf.to_csv(os.path.join(OUT, "oud-ad-by-eligibility-group.csv"), index=False)
    print(pdf.to_string(index=False))

    overall_n = cohort.count()
    overall_d = cohort.agg(F.sum("has_bup")).collect()[0][0]
    overall = {
        "denominator": overall_n if overall_n >= MIN_CELL else None,
        "numerator": int(overall_d) if overall_n >= MIN_CELL else None,
        "rate": (float(overall_d) / overall_n) if overall_n >= MIN_CELL else None,
        "note": "Synthetic demonstration of a Core Set-style OUD pharmacotherapy measure",
    }
    import pandas as pd

    pd.DataFrame([overall]).to_csv(os.path.join(OUT, "oud-ad-overall.csv"), index=False)
    print(overall)
    spark.stop()


if __name__ == "__main__":
    main()
