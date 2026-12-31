# Sentences and tables. A prescription count under 11 is not written as a number.

fmt_num <- function(x, digits = 2) {
  sprintf(paste0("%.", digits, "f"), x)
}

fmt_int <- function(x) {
  format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
}

public_rx <- function(x) {
  if (length(x) != 1L || is.na(x) || x < MIN_CELL) return(NA_real_)
  x
}

ci_text <- function(est) {
  sprintf("%s (95%% CI %s to %s)", fmt_num(est$att, 2), fmt_num(est$low, 2), fmt_num(est$high, 2))
}

build_key_strings <- function(prepared, estimates, retrieved_on) {
  panel <- prepared$panel
  y2025 <- panel[panel$year == 2025, ]
  y2013 <- panel[panel$year == 2013, ]
  rx_2025 <- sum(y2025$prescriptions)
  rx_2013 <- sum(y2013$prescriptions)
  ne <- estimates$nebraska$pop
  c(
    sprintf(
      "CMS State Drug Utilization Data for 2010 through 2025, retrieved %s. Product Name is truncated to 10 characters in these files, so generic buprenorphine appears as BUPRENORPH and similar strings.",
      retrieved_on
    ),
    sprintf(
      "Unsuppressed OUD buprenorphine prescriptions summed across states were %s in 2013 and %s in 2025. These totals omit suppressed NDC rows and are lower bounds.",
      fmt_int(rx_2013), fmt_int(rx_2025)
    ),
    sprintf(
      "Callaway and Sant'Anna ATT, prescriptions per 100,000 residents, never-expanded states as controls: %s.",
      ci_text(estimates$cs_pop)
    ),
    sprintf(
      "TWFE comparison on the same outcome: %s.",
      ci_text(estimates$twfe_pop)
    ),
    sprintf(
      "Nebraska mean rate was %s per 100,000 in 2018 Q1 through 2020 Q3 and %s in 2021 Q1 through 2022 Q4. Never-expanded states moved from %s to %s. The difference in changes is %s.",
      fmt_num(ne$ne_pre, 2), fmt_num(ne$ne_post, 2),
      fmt_num(ne$cmp_pre, 2), fmt_num(ne$cmp_post, 2),
      fmt_num(ne$did, 2)
    ),
    sprintf(
      "Enrollment-rate Callaway and Sant'Anna ATT for expansions from 2015 onward: %s prescriptions per 1,000 Medicaid enrollees.",
      ci_text(estimates$cs_enr)
    )
  )
}

build_readme_strings <- function(key_strings) {
  key_strings
}

write_outputs <- function(out_dir, prepared, estimates, key_strings, provenance) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  panel_out <- prepared$panel
  # Do not write a prescription count under 11.
  panel_out$prescriptions_public <- ifelse(
    panel_out$prescriptions >= MIN_CELL,
    panel_out$prescriptions,
    NA_real_
  )
  keep <- c(
    "state", "year", "quarter", "prescriptions_public", "spending",
    "population", "enrollees", "rate_pop", "rate_enr", "spend_per_rx",
    "suppressed_rows", "oud_rows", "suppression_share", "never_expanded",
    "early_expander", "g", "treated"
  )
  utils::write.csv(panel_out[, keep], file.path(out_dir, "state-quarter-panel.csv"), row.names = FALSE)
  utils::write.csv(prepared$product_audit, file.path(out_dir, "product-audit.csv"), row.names = FALSE)
  utils::write.csv(prepared$form_q, file.path(out_dir, "formulation-quarter.csv"), row.names = FALSE)
  utils::write.csv(prepared$state_supp, file.path(out_dir, "state-suppression.csv"), row.names = FALSE)
  utils::write.csv(estimates$cs_pop$dynamic, file.path(out_dir, "event-study.csv"), row.names = FALSE)
  utils::write.csv(estimates$bacon, file.path(out_dir, "bacon-decomposition.csv"), row.names = FALSE)
  estimates_out <- data.frame(
    specification = c(
      estimates$cs_pop$label,
      estimates$cs_no_early$label,
      estimates$cs_enr$label,
      estimates$cs_supp$label,
      "TWFE population rate",
      "TWFE enrollment rate, 2014 onward"
    ),
    att = c(
      estimates$cs_pop$att, estimates$cs_no_early$att, estimates$cs_enr$att,
      estimates$cs_supp$att, estimates$twfe_pop$att, estimates$twfe_enr$att
    ),
    se = c(
      estimates$cs_pop$se, estimates$cs_no_early$se, estimates$cs_enr$se,
      estimates$cs_supp$se, estimates$twfe_pop$se, estimates$twfe_enr$se
    ),
    low = c(
      estimates$cs_pop$low, estimates$cs_no_early$low, estimates$cs_enr$low,
      estimates$cs_supp$low, estimates$twfe_pop$low, estimates$twfe_enr$low
    ),
    high = c(
      estimates$cs_pop$high, estimates$cs_no_early$high, estimates$cs_enr$high,
      estimates$cs_supp$high, estimates$twfe_pop$high, estimates$twfe_enr$high
    ),
    stringsAsFactors = FALSE
  )
  utils::write.csv(estimates_out, file.path(out_dir, "estimates.csv"), row.names = FALSE)
  writeLines(key_strings, file.path(out_dir, "key-strings.txt"))
  writeLines(build_readme_strings(key_strings), file.path(out_dir, "readme-strings.txt"))
  writeLines(c("# Results", "", key_strings), file.path(out_dir, "results-fragment.md"))
  jsonlite::write_json(provenance, file.path(out_dir, "provenance.json"), auto_unbox = TRUE, pretty = TRUE)
  capture.output(utils::sessionInfo(), file = file.path(out_dir, "sessionInfo.txt"))
  invisible(estimates_out)
}

check_case_study <- function(root) {
  keys <- readLines(file.path(root, "output", "key-strings.txt"), warn = FALSE)
  readme <- paste(readLines(file.path(root, "README.md"), warn = FALSE), collapse = "\n")
  missing <- keys[!vapply(keys, function(k) grepl(k, readme, fixed = TRUE), logical(1))]
  if (length(missing)) {
    stop("README is missing key sentences:\n", paste(missing, collapse = "\n"))
  }
  message("README contains the key sentences.")
  invisible(TRUE)
}
