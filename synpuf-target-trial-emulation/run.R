# One command, from the repository root:
#   Rscript synpuf-target-trial-emulation/run.R
# Stages: test, fetch, estimate, all (default), check.
# Claim rows stay under data/ and are not committed.

args <- commandArgs(trailingOnly = TRUE)
stage <- if (length(args)) args[[1]] else "all"
if (!stage %in% c("test", "fetch", "estimate", "all", "check")) {
  stop("Stage must be test, fetch, estimate, all, or check.")
}

cmd <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", cmd[grep("^--file=", cmd)])
root <- normalizePath(dirname(file_arg))
Sys.setenv(SYNPUF_STUDY_ROOT = root)
extra_lib <- path.expand("~/R/library")
if (dir.exists(extra_lib)) .libPaths(unique(c(extra_lib, .libPaths())))
invisible(Sys.setlocale("LC_TIME", "C"))
options(timeout = 600)

source(file.path(root, "R", "constants.R"))
source(file.path(root, "R", "ndc.R"))
source(file.path(root, "R", "cohort.R"))
source(file.path(root, "R", "estimate.R"))
source(file.path(root, "R", "report.R"))
source(file.path(root, "R", "figures.R"))
source(file.path(root, "R", "fetch.R"))
source(file.path(root, "R", "analysis.R"))

run_unit_tests <- function() {
  files <- c(
    "tests/test_ndc.R",
    "tests/test_cohort.R",
    "tests/test_estimate.R"
  )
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
if (stage %in% c("test", "all")) {
  run_unit_tests()
}
if (stage == "test") quit(status = 0)

need <- c("data.table", "jsonlite", "survival")
if (stage %in% c("estimate", "all")) need <- c(need, "ggplot2")
missing_pkg <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkg)) {
  stop(
    "Missing R packages: ", paste(missing_pkg, collapse = ", "),
    ". Install them, or restore the lockfile with renv::restore() from the study directory."
  )
}

if (stage %in% c("fetch", "all")) {
  message("Fetching DE-SynPUF sample 2 and the NDC crosswalk.")
  invisible(fetch_inputs(root))
}
if (stage == "fetch") quit(status = 0)

run_estimation(root)
message("Estimation complete. Outputs are in ", file.path(root, "output"))
