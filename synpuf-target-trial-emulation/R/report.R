# Sentences and tables. A beneficiary count under 11 is not written as a number.

fmt_hr <- function(x) sprintf("%.2f", x)

fmt_num <- function(x, digits = 2) {
  sprintf(paste0("%.", digits, "f"), x)
}

fmt_pct <- function(x) sprintf("%.1f%%", 100 * x)

fmt_date_long <- function(x) {
  trimws(format(as.Date(x), "%e %B %Y"))
}

public_int <- function(x) {
  if (length(x) != 1L || is.na(x) || x < MIN_CELL) return("<11")
  format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
}

shown_int <- function(x) {
  if (length(x) != 1L || is.na(x) || x < MIN_CELL) {
    stop("Refusing to print a beneficiary count under 11.")
  }
  public_int(x)
}

spec_by <- function(models, key) {
  for (s in models$specs) if (identical(s$key, key)) return(s)
  NULL
}

hr_sentence <- function(prefix, est) {
  if (!isTRUE(est$reportable)) stop("Hazard ratio sentence requested for an unreported analysis.")
  sprintf(
    "%s: hazard ratio %s (95%% CI %s to %s), from %s events in the DPP-4 arm (%s people) and %s events in the sulfonylurea arm (%s people).",
    prefix,
    fmt_hr(est$hr), fmt_hr(est$low), fmt_hr(est$high),
    shown_int(est$e1), shown_int(est$n1),
    shown_int(est$e0), shown_int(est$n0)
  )
}

risk_row <- function(km, day, arm) {
  if (is.null(km) || !nrow(km)) return(NULL)
  hit <- km[km$time == day & km$arm == arm, , drop = FALSE]
  if (nrow(hit) != 1L) return(NULL)
  hit
}

build_sentences <- function(models, provenance) {
  outcome <- models$outcome
  why <- if (isTRUE(outcome$used_fallback)) {
    "The outcome is all-cause inpatient hospitalization. A principal diagnosis of heart failure (ICD-9-CM 428) was not used, because the DPP-4 arm had fewer than 11 such events and that count is not shown."
  } else {
    "The outcome is an inpatient claim with a principal diagnosis of heart failure (ICD-9-CM 428). Both arms had at least 11 such events."
  }
  data_sentence <- sprintf(
    "The cohort uses CMS DE-SynPUF sample %s for 2008 through 2010, downloaded on %s. DE-SynPUF is synthetic. Outcomes and associations in this file are not valid for clinical inference.",
    provenance$sample,
    provenance$retrieved_on_long
  )
  cohort_sentence <- sprintf(
    "The analysis set has %s new DPP-4 inhibitor users and %s new sulfonylurea users.",
    shown_int(models$n1), shown_int(models$n0)
  )
  primary_sentence <- hr_sentence(
    "Intention to treat, stabilized inverse probability weights truncated at the 1st and 99th percentiles",
    models$primary
  )
  weight_sentence <- sprintf(
    "Before truncation, stabilized weights ranged from %s to %s. Truncation at the 1st and 99th percentiles pulled the weights into %s to %s.",
    fmt_num(models$primary$weight_raw_low), fmt_num(models$primary$weight_raw_high),
    fmt_num(models$primary$weight_low), fmt_num(models$primary$weight_high)
  )
  kept_labels <- unname(COVAR_LABELS[setdiff(models$kept, "age")])
  kept_sentence <- sprintf(
    "The propensity model included age and these binary covariates: %s.",
    paste(kept_labels, collapse = "; ")
  )
  if (length(models$dropped)) {
    dropped_sentence <- sprintf(
      "These binary covariates were left out of the propensity model because one arm had fewer than 11 people with the flag or fewer than 11 without it: %s.",
      paste(unname(COVAR_LABELS[models$dropped]), collapse = "; ")
    )
  } else {
    dropped_sentence <- "No binary covariate was left out of the propensity model under the cell-size rule."
  }
  max_before <- max(abs(models$balance$smd_before), na.rm = TRUE)
  max_after <- max(abs(models$balance$smd_after), na.rm = TRUE)
  n_over <- sum(abs(models$balance$smd_after) > 0.1, na.rm = TRUE)
  over_phrase <- if (n_over == 0L) {
    "No covariate had an absolute standardized mean difference above 0.1 after weighting."
  } else if (n_over < MIN_CELL) {
    "Fewer than 11 covariates had an absolute standardized mean difference above 0.1 after weighting."
  } else {
    sprintf(
      "%s covariates had an absolute standardized mean difference above 0.1 after weighting.",
      shown_int(n_over)
    )
  }
  balance_sentence <- sprintf(
    "The largest absolute standardized mean difference was %s before weighting and %s after weighting. %s",
    fmt_num(max_before), fmt_num(max_after), over_phrase
  )
  sentences <- c(data_sentence, why, cohort_sentence, primary_sentence, weight_sentence, kept_sentence, dropped_sentence, balance_sentence)

  r365_d <- risk_row(models$km, 365L, "dpp4")
  r365_s <- risk_row(models$km, 365L, "su")
  r180_d <- risk_row(models$km, 180L, "dpp4")
  r180_s <- risk_row(models$km, 180L, "su")
  if (!is.null(r365_d) && !is.null(r365_s)) {
    sentences <- c(sentences, sprintf(
      "At 365 days, the weighted cumulative incidence of %s was %s (95%% CI %s to %s) in the DPP-4 arm and %s (95%% CI %s to %s) in the sulfonylurea arm.",
      outcome$noun,
      fmt_pct(r365_d$cuminc), fmt_pct(r365_d$low), fmt_pct(r365_d$high),
      fmt_pct(r365_s$cuminc), fmt_pct(r365_s$low), fmt_pct(r365_s$high)
    ))
  } else {
    sentences <- c(sentences, sprintf(
      "The weighted cumulative incidence at 365 days is not shown, because one arm had fewer than 11 people still at risk."
    ))
  }
  if (!is.null(r180_d) && !is.null(r180_s)) {
    sentences <- c(sentences, sprintf(
      "At 180 days, the weighted cumulative incidence of %s was %s (95%% CI %s to %s) in the DPP-4 arm and %s (95%% CI %s to %s) in the sulfonylurea arm.",
      outcome$noun,
      fmt_pct(r180_d$cuminc), fmt_pct(r180_d$low), fmt_pct(r180_d$high),
      fmt_pct(r180_s$cuminc), fmt_pct(r180_s$low), fmt_pct(r180_s$high)
    ))
  }

  add_spec <- function(key, prefix, unavailable) {
    est <- spec_by(models, key)
    if (is.null(est) || !isTRUE(est$reportable)) {
      sentences <<- c(sentences, unavailable)
    } else {
      sentences <<- c(sentences, hr_sentence(prefix, est))
    }
  }
  add_spec(
    "untruncated",
    "Intention to treat, stabilized inverse probability weights without truncation",
    "The untruncated weighted analysis is not shown."
  )
  add_spec(
    "trim",
    "Intention to treat after trimming the propensity score to the 5th percentile of the DPP-4 scores through the 95th percentile of the sulfonylurea scores, with truncated weights",
    "The trimmed propensity score analysis is not shown, because an arm had fewer than 11 people or fewer than 11 events after trimming."
  )
  add_spec(
    "washout_365",
    "Intention to treat with a 365-day washout, stabilized inverse probability weights truncated at the 1st and 99th percentiles",
    "The 365-day washout analysis is not shown, because an arm had fewer than 11 people or fewer than 11 events."
  )
  add_spec(
    "matched",
    "1:1 nearest-neighbor match on the logit propensity score, caliper 0.2 standard deviations, unweighted Cox model",
    "The 1:1 matched analysis is not shown, because a matched arm had fewer than 11 people or fewer than 11 events."
  )
  add_spec(
    "as_treated",
    "As treated, censoring at a 30-day grace after the days supply or on the day before a fill of the other class, with truncated weights",
    "The as-treated analysis is not shown, because an arm had fewer than 11 people or fewer than 11 events."
  )
  add_spec(
    "hf_any",
    "Inpatient heart failure in any diagnosis position (ICD-9-CM 428), intention to treat, truncated weights",
    "Heart failure in any diagnosis position is not shown, because an arm had fewer than 11 events."
  )
  add_spec(
    "hip",
    "Hip fracture negative control, principal diagnosis ICD-9-CM 820, intention to treat, truncated weights",
    "The hip fracture negative control is not shown, because an arm had fewer than 11 events."
  )
  sentences
}

readme_sentences <- function(sentences) {
  # The portfolio row carries the data note, the cohort, and the primary result.
  sentences[1:4]
}

estimates_table <- function(models) {
  rows <- lapply(models$specs, function(s) {
    if (!isTRUE(s$reportable)) return(NULL)
    data.frame(
      analysis = s$label,
      hazard_ratio = fmt_hr(s$hr),
      ci_low = fmt_hr(s$low),
      ci_high = fmt_hr(s$high),
      dpp4_events = shown_int(s$e1),
      dpp4_n = shown_int(s$n1),
      su_events = shown_int(s$e0),
      su_n = shown_int(s$n0),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

results_fragment <- function(models, sentences, flow) {
  lines <- c("### Attrition", "")
  lines <- c(lines, "| Step | People remaining |", "| --- | ---: |")
  for (i in seq_len(nrow(flow))) {
    lines <- c(lines, sprintf("| %s | %s |", flow$label[[i]], public_int(flow$n[[i]])))
  }
  lines <- c(
    lines,
    sprintf("| DPP-4 inhibitor | %s |", shown_int(models$n1)),
    sprintf("| Sulfonylurea | %s |", shown_int(models$n0)),
    "",
    "### Estimates",
    "",
    "| Analysis | Hazard ratio | 95% CI | DPP-4 events | DPP-4 people | Sulfonylurea events | Sulfonylurea people |",
    "| --- | ---: | --- | ---: | ---: | ---: | ---: |"
  )
  tab <- estimates_table(models)
  for (i in seq_len(nrow(tab))) {
    lines <- c(lines, sprintf(
      "| %s | %s | %s to %s | %s | %s | %s | %s |",
      tab$analysis[[i]], tab$hazard_ratio[[i]], tab$ci_low[[i]], tab$ci_high[[i]],
      tab$dpp4_events[[i]], tab$dpp4_n[[i]], tab$su_events[[i]], tab$su_n[[i]]
    ))
  }
  if (!is.null(models$balance)) {
    lines <- c(lines, "", "### Balance", "", "| Covariate | SMD before | SMD after |", "| --- | ---: | ---: |")
    bal <- models$balance
    for (i in seq_len(nrow(bal))) {
      lines <- c(lines, sprintf(
        "| %s | %s | %s |",
        bal$label[[i]], fmt_num(bal$smd_before[[i]]), fmt_num(bal$smd_after[[i]])
      ))
    }
  }
  paste(lines, collapse = "\n")
}

check_case_study <- function(root) {
  keys <- readLines(file.path(root, "output", "key-strings.txt"), warn = FALSE)
  keys <- keys[nzchar(keys)]
  case_path <- file.path(root, "docs", "case-study.qmd")
  case_txt <- paste(readLines(case_path, warn = FALSE), collapse = "\n")
  missing <- keys[!vapply(keys, function(k) grepl(k, case_txt, fixed = TRUE), logical(1))]
  if (length(missing)) {
    stop("Case study is missing ", length(missing), " key string(s). First: ", missing[[1]])
  }
  readme_keys <- readLines(file.path(root, "output", "readme-strings.txt"), warn = FALSE)
  readme_keys <- readme_keys[nzchar(readme_keys)]
  readme_path <- file.path(dirname(root), "README.md")
  readme <- paste(readLines(readme_path, warn = FALSE), collapse = "\n")
  missing_r <- readme_keys[!vapply(readme_keys, function(k) grepl(k, readme, fixed = TRUE), logical(1))]
  if (length(missing_r)) stop("Root README is missing: ", missing_r[[1]])
  study_readme <- paste(readLines(file.path(root, "README.md"), warn = FALSE), collapse = "\n")
  missing_s <- readme_keys[!vapply(readme_keys, function(k) grepl(k, study_readme, fixed = TRUE), logical(1))]
  if (length(missing_s)) stop("Study README is missing: ", missing_s[[1]])
  figs <- c(
    "figure-attrition.png",
    "figure-ps-overlap.png",
    "figure-love-smd.png",
    "figure-cumulative-incidence.png",
    "figure-forest.png"
  )
  for (fig in figs) {
    fig_path <- file.path(root, "output", fig)
    if (!file.exists(fig_path)) stop("Missing figure ", fig)
    info <- file.info(fig_path)
    if (is.na(info$size) || info$size < 10000) stop("Figure looks empty: ", fig)
    if (!grepl(fig, case_txt, fixed = TRUE)) stop("Case study does not embed ", fig)
  }
  if (!grepl("figure-forest.png", readme, fixed = TRUE)) {
    stop("Root README does not link the forest plot.")
  }
  if (!grepl("figure-forest.png", study_readme, fixed = TRUE)) {
    stop("Study README does not embed the forest plot.")
  }
  message("Case study and README contain the key strings and the figures.")
}
