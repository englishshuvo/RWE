# Read the cached files, build both cohorts, fit the models, write output/.

year_from_name <- function(path) {
  hit <- regexpr("2008|2009|2010", basename(path))
  if (hit[[1]] < 0) stop("No year in ", path)
  as.integer(regmatches(basename(path), hit))
}

read_bene <- function(csv_dir) {
  paths <- list.files(csv_dir, pattern = "Beneficiary_Summary.*\\.csv$", full.names = TRUE)
  if (length(paths) != 3L) stop("Expected 3 beneficiary files, found ", length(paths))
  parts <- lapply(paths, function(path) {
    dt <- data.table::fread(path, colClasses = list(character = c(
      "DESYNPUF_ID", "BENE_BIRTH_DT", "BENE_DEATH_DT", "BENE_SEX_IDENT_CD",
      "BENE_RACE_CD", "BENE_ESRD_IND"
    )))
    dt$year <- year_from_name(path)
    prepare_bene(dt)
  })
  do.call(rbind, parts)
}

read_ip <- function(csv_dir) {
  path <- list.files(csv_dir, pattern = "Inpatient_Claims.*\\.csv$", full.names = TRUE)
  if (length(path) != 1L) stop("Expected 1 inpatient file.")
  dx <- paste0("ICD9_DGNS_CD_", 1:10)
  dt <- data.table::fread(path, select = c("DESYNPUF_ID", "CLM_ADMSN_DT", "CLM_FROM_DT", dx),
                          colClasses = list(character = c("DESYNPUF_ID", "CLM_ADMSN_DT", "CLM_FROM_DT", dx)))
  prepare_ip(dt)
}

read_fills <- function(csv_dir, crosswalk) {
  path <- list.files(csv_dir, pattern = "Prescription_Drug_Events.*\\.csv$", full.names = TRUE)
  if (length(path) != 1L) stop("Expected 1 prescription file.")
  message("Reading prescription events.")
  dt <- data.table::fread(
    path,
    select = c("DESYNPUF_ID", "SRVC_DT", "PROD_SRVC_ID", "DAYS_SUPLY_NUM"),
    colClasses = list(character = c("DESYNPUF_ID", "SRVC_DT", "PROD_SRVC_ID"))
  )
  prepare_fills(dt, crosswalk)
}

pkg_version <- function(name) {
  as.character(utils::packageVersion(name))
}

write_study <- function(root, fetched, models, primary_build) {
  out_dir <- file.path(root, "output")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  flow <- collapse_small_drops(primary_build$attrition)
  ndc_counts <- as.list(table(fetched$crosswalk$class))
  ndc_counts <- lapply(ndc_counts, function(x) if (x < MIN_CELL) "<11" else unname(x))
  if (models$n1 < MIN_CELL || models$n0 < MIN_CELL) {
    stop("An arm is below the cell threshold. No counts were written.")
  }
  provenance <- list(
    study = "DE-SynPUF target trial emulation, DPP-4 inhibitors versus sulfonylureas",
    analyst = "Dr. Rishad Ahmed, PhD in Public Health, MBA",
    independent_sample_work = TRUE,
    employer_analysis = FALSE,
    synthetic = TRUE,
    clinical_inference = FALSE,
    sample = SAMPLE_ID,
    why_sample_2 = "On 28 November 2026 the CMS Sample 1 download page linked the 2010 beneficiary summary to de1_0_2010_beneficiary_summary_file_sample_20.zip. The conventional Sample 1 2010 URL returned HTTP 404. Sample 2 links each beneficiary year, the inpatient file, and the prescription file to sample 2.",
    sample_1_2010_page_href = SAMPLE1_2010_PAGE_HREF,
    landing_page = CMS_LANDING,
    sample_page = CMS_SAMPLE_PAGE,
    codebook = CMS_CODEBOOK,
    users_guide = CMS_USERS_GUIDE,
    rxnav_drugs = RXNAV_DRUGS,
    rxnav_ndc = RXNAV_NDC,
    ingredients = INGREDIENTS,
    retrieved_on = fetched$stamp$retrieved_on,
    retrieved_on_long = fmt_date_long(fetched$stamp$retrieved_on),
    rxnav_retrieved_on = fetched$stamp$rxnav_retrieved_on,
    rxnav_retrieved_on_long = fmt_date_long(fetched$stamp$rxnav_retrieved_on),
    files = fetched$stamp$files,
    crosswalk_sha256 = fetched$crosswalk_sha256,
    ndc_class_counts = ndc_counts,
    outcome = models$outcome$name,
    outcome_noun = models$outcome$noun,
    used_fallback = models$outcome$used_fallback,
    covariates = models$kept,
    covariates_left_out = models$dropped,
    ps_converged = models$converged,
    washout_days = WASHOUT_PRIMARY,
    grace_days = GRACE_DAYS,
    caliper_sd = CALIPER_SD,
    weight_probs = WEIGHT_PROBS,
    trim_treated_quantile = TRIM_TREATED_QUANTILE,
    trim_control_quantile = TRIM_CONTROL_QUANTILE,
    r_version = paste(R.version$major, R.version$minor, sep = "."),
    packages = list(
      data.table = pkg_version("data.table"),
      ggplot2 = pkg_version("ggplot2"),
      jsonlite = pkg_version("jsonlite"),
      survival = pkg_version("survival")
    ),
    method = c(
      "DE-SynPUF is synthetic. The hazard ratios are a check that the design runs. They are not effects in Medicare patients.",
      "Exposure is a new fill of sitagliptin or saxagliptin, including metformin combinations, versus a new fill of glimepiride, glipizide, or glyburide, including metformin combinations. A thiazolidinedione combination is in neither arm.",
      "SGLT2 inhibitors are not in the contrast. Canagliflozin was approved on 29 March 2013, after this file ends. Linagliptin (2011) and alogliptin (2013) are outside the file as well.",
      "New use requires no fill of either exposure class in the prior 180 days. The 365-day washout is a sensitivity.",
      "Eligibility also requires the prior-year chronic condition diabetes flag, 12 months of Part A, 12 months of Part B, 12 months of Part D, and 0 HMO months in the prior year and the index year, age 65 or older, and being alive on the index date.",
      "The diabetes flag is the annual CCW indicator. It is not limited to type 2 diabetes. The codebook lists ICD-9-CM 249, 250, 357.2, 362.01, 362.02, and 366.41.",
      "Follow-up is intention to treat from the day after the index fill until the outcome, death, the end of the last fully enrolled year, or 31 December 2010. Death censors the cause-specific analysis. An admission on the death date counts.",
      "As-treated follow-up adds censoring at the end of a 30-day grace after the days supply, capped at 90 days per fill, or on the day before a fill of the other class.",
      "The propensity score is a logistic model. Binary covariates enter only when both arms have at least 11 people with the flag and 11 without it. Stabilized weights are truncated at the 1st and 99th percentiles in the primary analysis.",
      "The Cox interval uses the robust variance from a cluster term and the multiplier 1.96. The Kaplan-Meier band treats the weights as frequency weights.",
      "A count of people under 11 is not written. Principal-diagnosis heart failure is the outcome only when both arms have at least 11 events. Otherwise the outcome is all-cause hospitalization."
    )
  )
  sentences <- build_sentences(models, provenance)
  readme <- readme_sentences(sentences)
  jsonlite::write_json(provenance, file.path(out_dir, "provenance.json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
  flow_out <- data.frame(
    step = flow$label,
    remaining = vapply(flow$n, public_int, character(1)),
    stringsAsFactors = FALSE
  )
  utils::write.csv(flow_out, file.path(out_dir, "attrition.csv"), row.names = FALSE)
  utils::write.csv(estimates_table(models), file.path(out_dir, "estimates.csv"), row.names = FALSE)
  if (!is.null(models$balance)) {
    utils::write.csv(models$balance, file.path(out_dir, "balance.csv"), row.names = FALSE)
  }
  if (!is.null(models$km) && nrow(models$km)) {
    utils::write.csv(models$km, file.path(out_dir, "cumulative-incidence.csv"), row.names = FALSE)
  }
  writeLines(sentences, file.path(out_dir, "key-strings.txt"))
  writeLines(readme, file.path(out_dir, "readme-strings.txt"))
  writeLines(results_fragment(models, sentences, flow), file.path(out_dir, "results-fragment.md"))
  writeLines(utils::capture.output(utils::sessionInfo()), file.path(out_dir, "sessionInfo.txt"))
  message("Drawing figures.")
  write_figures(models, flow, out_dir)
  for (line in sentences) message(line)
  invisible(list(provenance = provenance, sentences = sentences, flow = flow))
}

run_estimation <- function(root) {
  fetched <- fetch_inputs(root)
  csv_dir <- file.path(root, "data", "csv")
  message("Building the cohort.")
  bene <- read_bene(csv_dir)
  ip <- read_ip(csv_dir)
  fills <- read_fills(csv_dir, fetched$crosswalk)
  primary_build <- build_cohort(fills, bene, ip, WASHOUT_PRIMARY)
  long_build <- build_cohort(fills, bene, ip, WASHOUT_LONG)
  message("Fitting propensity scores and Cox models.")
  models <- run_models(primary_build, long_build)
  if (!isTRUE(models$primary$reportable)) {
    stop("The primary analysis is not reportable under the cell-size rule. No counts were written.")
  }
  write_study(root, fetched, models, primary_build)
}
