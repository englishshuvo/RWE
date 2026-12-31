#!/usr/bin/env python3
"""Run the synthetic TAF demonstration end to end."""

from __future__ import annotations

import runpy
import os

HERE = os.path.dirname(os.path.abspath(__file__))


def main() -> None:
    for name in (
        "01_generate_synthetic.py",
        "02_ingest_and_qa.py",
        "03_measure_oud_ad.py",
        "04_figures.py",
    ):
        print("Running", name)
        runpy.run_path(os.path.join(HERE, name), run_name="__main__")


if __name__ == "__main__":
    main()
