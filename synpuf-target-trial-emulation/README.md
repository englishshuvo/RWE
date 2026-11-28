# DPP-4 inhibitors versus sulfonylureas in DE-SynPUF

Dr. Rishad Ahmed. PhD in Public Health, MBA.

A new-user, active-comparator cohort on the CMS 2008-2010 synthetic public use file, framed as a target trial. DPP-4 inhibitors (sitagliptin, saxagliptin) versus second-generation sulfonylureas, with a propensity score, inverse probability weights, and a matched sensitivity.

DE-SynPUF is synthetic. The hazard ratios are not clinical estimates and they are not a statement from CMS or from any company.

- [Case study](docs/case-study.qmd)
- [Plan](docs/protocol.qmd)

## The cohort

The cohort uses CMS DE-SynPUF sample 2 for 2008 through 2010, downloaded on 28 November 2026. DE-SynPUF is synthetic. Outcomes and associations in this file are not valid for clinical inference.

The outcome is all-cause inpatient hospitalization. A principal diagnosis of heart failure (ICD-9-CM 428) was not used, because the DPP-4 arm had fewer than 11 such events and that count is not shown.

The analysis set has 186 new DPP-4 inhibitor users and 7,396 new sulfonylurea users.

Intention to treat, stabilized inverse probability weights truncated at the 1st and 99th percentiles: hazard ratio 1.02 (95% CI 0.75 to 1.40), from 43 events in the DPP-4 arm (186 people) and 1,696 events in the sulfonylurea arm (7,396 people).

![Hazard ratios, DPP-4 inhibitor versus sulfonylurea](output/figure-forest.png)

The other figures are the attrition flow, the propensity score overlap, the balance plot, and the weighted cumulative incidence.

- [Attrition](output/figure-attrition.png)
- [Propensity score overlap](output/figure-ps-overlap.png)
- [Covariate balance](output/figure-love-smd.png)
- [Cumulative incidence](output/figure-cumulative-incidence.png)

## Run

From the repository root:

```bash
Rscript -e 'install.packages("renv", repos="https://cloud.r-project.org")'
Rscript -e 'renv::restore(project="synpuf-target-trial-emulation", prompt=FALSE)'
Rscript synpuf-target-trial-emulation/run.R
```

That command tests the estimators, downloads sample 2 and the RxNav crosswalk if they are not cached, and writes aggregate output to `output/`. The zips stay in `data/`, which is gitignored.

Stages:

```bash
Rscript synpuf-target-trial-emulation/run.R test
Rscript synpuf-target-trial-emulation/run.R fetch
Rscript synpuf-target-trial-emulation/run.R estimate
Rscript synpuf-target-trial-emulation/run.R check
```

`test` does not download CMS or RxNav. `check` confirms that the case study and the portfolio README still contain the sentences in `output/key-strings.txt` and `output/readme-strings.txt`.

`quarto render` reads `_quarto.yml` at the repository root.

## What is committed

Code, tests, the lockfile, the plan, the case study, and aggregate outputs (counts at or above 11, hazard ratios, figures, provenance). Not the claim files and not the NDC cache.
