# Medicaid expansion and buprenorphine for opioid use disorder

Dr. Rishad Ahmed. PhD in Public Health, MBA.

Did Medicaid expansion increase Medicaid-reimbursed buprenorphine for opioid use disorder? This study uses public CMS State Drug Utilization Data from 2010 through 2025, CMS enrollment files, and Census population estimates.

This is independent sample work. It is not a statement from CMS, Nebraska DHHS, Abt Global, or any employer.

![Buprenorphine rose faster in Medicaid expansion states](output/figure-trends.png)

## Question

Among the 50 states and the District of Columbia, did ACA Medicaid expansion increase Medicaid-reimbursed buprenorphine products used for opioid use disorder?

## Data

CMS State Drug Utilization Data for 2010 through 2025, retrieved 31 December 2026. Product Name is truncated to 10 characters in these files, so generic buprenorphine appears as BUPRENORPH and similar strings.

The 2026 SDUD file posted on 24 November 2026 contains only the first two quarters, so the panel stops at 2025, the latest full year.

OUD products are identified from the truncated product name and, where possible, from the FDA NDC Directory. Pain-indicated buprenorphine is excluded: Butrans, Belbuca, Buprenex, and products whose FDA route is transdermal, intramuscular, or intravenous. National XX rows are dropped. CMS suppresses SDUD cells with fewer than 11 prescriptions. A published prescription count under 11 is not written. Unsuppressed sums are lower bounds when some NDC rows are suppressed.

Unsuppressed OUD buprenorphine prescriptions summed across states were 1,773,029 in 2013 and 8,313,337 in 2025. These totals omit suppressed NDC rows and are lower bounds.

Denominators:

- Census July 1 state population, vintage 2020 for 2010-2019 and vintage 2025 for 2020-2025. This series covers the whole panel, including the years before the 2014 expansion.
- CMS Medicaid enrollment where a public monthly series exists. MBES enrollment starts in January 2014. The February 2026 MBES file ends in June 2025, so 2025 enrollment uses the CMS performance-indicator file. There is no continuous CMS monthly enrollment series for 2010-2013, so the causal model that needs a pre-2014 period uses population.

Expansion dates are the KFF ACA implementation dates, table dated November 2026. Nebraska expanded on 1 October 2020. California, Connecticut, the District of Columbia, Minnesota, New Jersey, and Washington had partial early expansions in 2010 or 2011. The primary treatment date for those six is still 1 January 2014. A sensitivity drops them.

Never-expanded controls: Alabama, Florida, Georgia, Kansas, Mississippi, South Carolina, Tennessee, Texas, Wisconsin, Wyoming.

## Methods

The outcome is quarterly OUD buprenorphine prescriptions per 100,000 residents. A second specification uses prescriptions per 1,000 Medicaid enrollees.

- Staggered difference-in-differences with Callaway and Sant'Anna, R package `did`, never-expanded states as controls.
- Event-study aggregation by quarters relative to expansion.
- Two-way fixed effects as a contrast, with a Goodman-Bacon decomposition on annual rates.
- Sensitivities: drop the six early expanders; drop states with high average suppression; enrollment denominator for expansions from 2015 onward.

The first treated quarter is the quarter that contains the KFF implementation date.

## Results

Callaway and Sant'Anna ATT, prescriptions per 100,000 residents, never-expanded states as controls: 637.40 (95% CI 368.71 to 906.09).

TWFE comparison on the same outcome: 524.66 (95% CI 320.77 to 728.55).

Nebraska mean rate was 28.97 per 100,000 in 2018 Q1 through 2020 Q3 and 91.57 in 2021 Q1 through 2022 Q4. Never-expanded states moved from 137.08 to 225.24. The difference in changes is -25.56.

Enrollment-rate Callaway and Sant'Anna ATT for expansions from 2015 onward: 22.35 (95% CI 9.17 to 35.53) prescriptions per 1,000 Medicaid enrollees.

Dropping the six early expanders, the population ATT is 727.58 (95% CI 405.40 to 1049.75). Dropping states above the 75th percentile of mean suppression share, the population ATT is 746.37 (95% CI 430.30 to 1062.43).

The event study is flat before expansion and rises after it. Nebraska's own rate rose after October 2020, and the never-expanded comparison states also rose, so the simple Nebraska difference in changes is negative. That spotlight is not the same estimand as the staggered ATT.

![Event study of expansion and buprenorphine](output/figure-event-study.png)

## Figures

- [Trend lines](output/figure-trends.png)
- [State choropleth, 2014, 2018, 2021, 2025](output/figure-choropleth.png)
- [Interactive 2025 map](output/figure-choropleth-interactive.html)
- [Event study](output/figure-event-study.png)
- [Nebraska spotlight](output/figure-nebraska.png)
- [Spending per prescription and formulation mix](output/figure-spending-mix.png)
- [One-page visual summary](output/figure-visual-summary.png)
- [Part B pipeline diagram](output/figure-pipeline.png)

## Limitations

SDUD counts reimbursed prescriptions, not unique patients. A state can have a high rate because people stay on treatment and fill often.

Suppression removes small NDC cells. State totals that include suppressed rows are lower bounds.

Enrollment grew with expansion, so a rate per enrollee and a rate per resident answer different questions. The main staggered estimate uses population because CMS monthly enrollment is not available for 2010-2013.

Early expanders already had partial adult coverage before 2014. Later policy changes, including the 2020 removal of the federal buprenorphine waiver, sit on the same calendar as later expansions.

This is an aggregate ecological analysis. It does not use T-MSIS or TAF microdata.

## Part B

`taf-pyspark-pipeline/` is a methods demonstration on synthetic files laid out like TAF demographic eligibility, other services, and pharmacy claims. It is not CMS data.

## Run

From the repository root:

```bash
Rscript -e 'install.packages("renv", repos="https://cloud.r-project.org")'
Rscript -e 'renv::restore(project="medicaid-bup-expansion", prompt=FALSE)'
Rscript medicaid-bup-expansion/run.R
```

The first run streams the yearly SDUD files and keeps buprenorphine-related rows. Full SDUD files and other downloads stay in `data/`, which is gitignored.

```bash
Rscript medicaid-bup-expansion/run.R test
Rscript medicaid-bup-expansion/run.R fetch
Rscript medicaid-bup-expansion/run.R estimate
Rscript medicaid-bup-expansion/run.R check
```

Part B:

```bash
pip install -r medicaid-bup-expansion/taf-pyspark-pipeline/requirements.txt
python3 medicaid-bup-expansion/taf-pyspark-pipeline/run_pipeline.py
```

## What is committed

Code, tests, the lockfile, the plan, the case study, aggregate outputs, and figures. Not the SDUD extracts, not the enrollment downloads, and not the FDA NDC zip.
