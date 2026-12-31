# Databricks notebook source
# MAGIC %md
# MAGIC # 04. Figures for the synthetic TAF demonstration

# COMMAND ----------

from __future__ import annotations

import os

import matplotlib.pyplot as plt
import pandas as pd
from matplotlib.patches import FancyBboxPatch

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, "output")

INK = "#1c1917"
MUTED = "#57534e"
BLUE = "#0072B2"
VERMILLION = "#D55E00"
GREEN = "#009E73"
ORANGE = "#E69F00"
TILE = "#F4F1EC"


def style_ax(ax, title, subtitle=None):
    ax.set_title(title, loc="left", fontsize=13, color=INK, fontweight="bold", pad=8)
    if subtitle:
        ax.set_xlabel(subtitle, fontsize=8, color=MUTED, labelpad=8)
    ax.spines["top"].set_visible(False)
    ax.spines["right"].set_visible(False)
    ax.tick_params(colors=INK)
    ax.grid(axis="y", color="#e7e5e4", linewidth=0.6)
    ax.set_axisbelow(True)


def write_measure_figure() -> None:
    path = os.path.join(OUT, "oud-ad-by-eligibility-group.csv")
    df = pd.read_csv(path)
    df = df.dropna(subset=["rate"])
    fig, ax = plt.subplots(figsize=(8.8, 5.2), dpi=300)
    colors = [BLUE, GREEN, ORANGE, VERMILLION]
    bars = ax.bar(df["eligibility_group"], df["rate"] * 100, color=colors[: len(df)])
    for bar, rate, den in zip(bars, df["rate"], df["denominator"]):
        ax.text(
            bar.get_x() + bar.get_width() / 2,
            bar.get_height() + 1.2,
            f"{rate * 100:.1f}%\nn={int(den)}",
            ha="center",
            va="bottom",
            fontsize=8,
            color=INK,
        )
    ax.set_ylim(0, max(df["rate"] * 100) + 12)
    ax.set_ylabel("Percent with a buprenorphine fill")
    style_ax(
        ax,
        "Synthetic OUD-AD style rate by eligibility group",
        None,
    )
    ax.set_xlabel(
        "Adults 18 to 64, continuously enrolled, with an F11 diagnosis. Demonstration data only.",
        fontsize=8,
        color=MUTED,
    )
    fig.tight_layout()
    fig.savefig(os.path.join(OUT, "figure-oud-ad-by-group.png"), dpi=300, bbox_inches="tight")
    plt.close(fig)


def write_qa_figure() -> None:
    df = pd.read_csv(os.path.join(OUT, "qa-table.csv"))
    problems = df[~df["check"].isin(["de_rows", "ot_rows", "rx_rows", "de_beneficiaries"])].copy()
    fig, ax = plt.subplots(figsize=(9.2, 5.4), dpi=300)
    ax.barh(problems["check"], problems["value"], color=BLUE)
    ax.invert_yaxis()
    for y, val in enumerate(problems["value"]):
        ax.text(val + 0.4, y, str(int(val)), va="center", fontsize=8, color=INK)
    style_ax(ax, "QA flags on the synthetic TAF-style files", None)
    ax.set_xlabel("Problem counts from the local PySpark run. Row totals are in the QA table.", fontsize=8, color=MUTED)
    fig.tight_layout()
    fig.savefig(os.path.join(OUT, "figure-qa-checks.png"), dpi=300, bbox_inches="tight")
    plt.close(fig)


def write_pipeline_figure() -> None:
    fig, ax = plt.subplots(figsize=(11.2, 4.6), dpi=300)
    ax.set_xlim(0, 11.2)
    ax.set_ylim(0, 4.6)
    ax.axis("off")
    steps = [
        (0.3, "Synthetic\nTAF-style\nfiles"),
        (2.5, "Ingest\nand QA"),
        (4.7, "Continuous\nenrollment"),
        (6.9, "OUD-AD\nstyle measure"),
        (9.1, "QA table\nand figures"),
    ]
    for x, label in steps:
        box = FancyBboxPatch(
            (x, 1.6),
            1.8,
            1.5,
            boxstyle="round,pad=0.04,rounding_size=0.08",
            facecolor=TILE,
            edgecolor=BLUE,
            linewidth=1.4,
        )
        ax.add_patch(box)
        ax.text(x + 0.9, 2.35, label, ha="center", va="center", fontsize=9, color=INK)
    for x in (2.15, 4.35, 6.55, 8.75):
        ax.annotate(
            "",
            xy=(x + 0.3, 2.35),
            xytext=(x, 2.35),
            arrowprops=dict(arrowstyle="->", color=VERMILLION, lw=1.4),
        )
    ax.text(
        0.3,
        4.15,
        "Part B pipeline: synthetic TAF-style demonstration",
        fontsize=14,
        color=INK,
        fontweight="bold",
    )
    ax.text(
        0.3,
        0.7,
        "Maps to real TAF files: DE, OT, and RX. Not CMS data. Not for clinical or payment use.",
        fontsize=9,
        color=MUTED,
    )
    fig.savefig(os.path.join(OUT, "figure-pipeline.png"), dpi=300, bbox_inches="tight")
    plt.close(fig)


def main() -> None:
    os.makedirs(OUT, exist_ok=True)
    write_measure_figure()
    write_qa_figure()
    write_pipeline_figure()
    print("Wrote Part B figures to", OUT)


if __name__ == "__main__":
    main()
