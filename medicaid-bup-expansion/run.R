# One command, from the repository root:
#   Rscript medicaid-bup-expansion/run.R
# Stages: test, fetch, estimate, all (default), check.

args <- commandArgs(trailingOnly = TRUE)
stage <- if (length(args)) args[[1]] else "all"
if (!stage %in% c("test", "fetch", "estimate", "all", "check")) {
  stop("Stage must be test, fetch, estimate, all, or check.")
}

cmd <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", cmd[grep("^--file=", cmd)])
root <- normalizePath(dirname(file_arg))
Sys.setenv(BUP_STUDY_ROOT = root)
extra_lib <- path.expand("~/R/library")
renv_libs <- Sys.glob(file.path(root, "renv", "library", "*", "*"))
.libPaths(unique(c(renv_libs, extra_lib, .libPaths())))
Sys.setlocale("LC_TIME", "C")

source(file.path(root, "R", "constants.R"))
source(file.path(root, "R", "products.R"))
source(file.path(root, "R", "fetch.R"))
source(file.path(root, "R", "prepare.R"))
source(file.path(root, "R", "estimate.R"))
source(file.path(root, "R", "report.R"))
source(file.path(root, "R", "figures.R"))

run_unit_tests <- function() {
  files <- c("tests/test_products.R", "tests/test_suppression.R")
  for (f in files) {
    message("Running ", f)
    status <- system2("Rscript", file.path(root, f))
    if (!identical(status, 0L)) stop("Test file failed: ", f)
  }
}

if (stage == "check") {
  check_case_study(root)
  quit(status = 0)
}
if (stage %in% c("test", "all")) run_unit_tests()
if (stage == "test") quit(status = 0)

need <- c("ggplot2", "maps", "viridis", "jsonlite", "did", "fixest", "bacondecomp", "plotly", "htmlwidgets", "patchwork")
missing_pkg <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkg)) {
  stop("Missing R packages: ", paste(missing_pkg, collapse = ", "))
}

if (stage %in% c("fetch", "all")) {
  ensure_sources(root)
}
if (stage == "fetch") quit(status = 0)

message("Building the state-quarter panel.")
prepared <- build_panel(root)
message("Estimating.")
estimates <- run_estimates(prepared)
out_dir <- file.path(root, "output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
message("Drawing figures.")
  write_figures(prepared, estimates, out_dir)
  pipeline_fig <- file.path(root, "taf-pyspark-pipeline", "output", "figure-pipeline.png")
  if (file.exists(pipeline_fig)) {
    file.copy(pipeline_fig, file.path(out_dir, "figure-pipeline.png"), overwrite = TRUE)
  }

retrieved_on <- format(Sys.Date(), "%d %B %Y")
# Drop a leading zero from the day, matching the other studies.
retrieved_on <- sub("^0", "", retrieved_on)
key_strings <- build_key_strings(prepared, estimates, retrieved_on)

fetch_log_path <- file.path(root, "data", "sdud-fetch-log.json")
fetch_log <- if (file.exists(fetch_log_path)) {
  jsonlite::fromJSON(fetch_log_path, simplifyDataFrame = TRUE)
} else {
  NULL
}

provenance <- list(
  study = "Medicaid expansion and buprenorphine for opioid use disorder",
  analyst = "Dr. Rishad Ahmed, PhD in Public Health, MBA",
  independent_sample_work = TRUE,
  employer_analysis = FALSE,
  speaks_for_company = FALSE,
  sdud_faq = SDUD_FAQ_URL,
  kff_expansion = KFF_EXPANSION_URL,
  mbes_url = MBES_URL,
  pi_url = PI_URL,
  census_2010_url = CENSUS_2010_URL,
  census_2020_url = CENSUS_2020_URL,
  ndc_url = NDC_URL,
  year_start = YEAR_START,
  year_end = YEAR_END,
  product_name_truncated_to_10 = TRUE,
  xx_rows_dropped = prepared$xx_rows,
  oud_rows = prepared$n_oud_rows,
  pain_rows_excluded = prepared$n_pain_rows,
  fda_matched_oud_rows = prepared$n_fda_matched_oud,
  small_cell_rule = "A prescription count under 11 is not written. CMS already suppresses SDUD cells under 11.",
  enrollment_note = "CMS monthly Medicaid enrollment is not a continuous public series from 2010. MBES starts in January 2014. The February 2026 MBES file ends in June 2025, so 2025 enrollment uses the CMS performance-indicator file. The causal model that needs a pre-2014 period uses Census population.",
  fetch_log = fetch_log,
  estimates = list(
    cs_pop = estimates$cs_pop[c("att", "se", "low", "high")],
    cs_enr = estimates$cs_enr[c("att", "se", "low", "high")],
    twfe_pop = estimates$twfe_pop,
    nebraska = estimates$nebraska$pop
  ),
  r_version = paste(R.version$major, R.version$minor, sep = "."),
  packages = list(
    did = as.character(utils::packageVersion("did")),
    fixest = as.character(utils::packageVersion("fixest")),
    bacondecomp = as.character(utils::packageVersion("bacondecomp")),
    ggplot2 = as.character(utils::packageVersion("ggplot2"))
  )
)

write_outputs(out_dir, prepared, estimates, key_strings, provenance)
message("Estimation complete. Outputs are in ", out_dir)
for (line in key_strings) message(line)
