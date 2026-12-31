# Staggered difference-in-differences, event study, TWFE, and sensitivities.

fit_cs <- function(panel, yname, control = "nevertreated") {
  dat <- panel[!is.na(panel[[yname]]), , drop = FALSE]
  # did expects a balanced panel for the estimation sample.
  did::att_gt(
    yname = yname,
    tname = "t",
    idname = "state_id",
    gname = "g",
    data = dat,
    control_group = control,
    est_method = "dr",
    bstrap = TRUE,
    biters = 999,
    cband = TRUE,
    clustervars = "state_id",
    print_details = FALSE
  )
}

summarise_cs <- function(att, label) {
  simple <- did::aggte(att, type = "simple", na.rm = TRUE)
  dynamic <- did::aggte(att, type = "dynamic", min_e = -12, max_e = 16, na.rm = TRUE)
  list(
    label = label,
    att = unname(simple$overall.att),
    se = unname(simple$overall.se),
    low = unname(simple$overall.att - 1.96 * simple$overall.se),
    high = unname(simple$overall.att + 1.96 * simple$overall.se),
    dynamic = data.frame(
      event_time = dynamic$egt,
      att = dynamic$att.egt,
      se = dynamic$se.egt,
      low = dynamic$att.egt - 1.96 * dynamic$se.egt,
      high = dynamic$att.egt + 1.96 * dynamic$se.egt,
      stringsAsFactors = FALSE
    )
  )
}

fit_twfe <- function(panel, yname) {
  dat <- panel[!is.na(panel[[yname]]), , drop = FALSE]
  form <- stats::as.formula(paste(yname, "~ treated | state + t"))
  fit <- fixest::feols(form, data = dat, cluster = ~state)
  ct <- fixest::coeftable(fit)
  est <- unname(ct["treated", "Estimate"])
  se <- unname(ct["treated", "Std. Error"])
  list(
    att = est,
    se = se,
    low = est - 1.96 * se,
    high = est + 1.96 * se,
    n = stats::nobs(fit)
  )
}

fit_bacon <- function(panel, yname) {
  annual <- stats::aggregate(
    cbind(rate = panel[[yname]], treated = panel$treated) ~ state + year,
    data = panel[!is.na(panel[[yname]]), , drop = FALSE],
    FUN = mean
  )
  # bacon needs a binary treatment. Annual mean of quarterly treatment can be
  # fractional in the expansion year. Code a state-year as treated if any
  # quarter in that year is treated.
  annual$treated <- as.integer(annual$treated > 0)
  fit <- bacondecomp::bacon(rate ~ treated, data = annual, id_var = "state", time_var = "year")
  fit
}

nebraska_spotlight <- function(panel) {
  ne <- panel[panel$state == "NE", , drop = FALSE]
  cmp <- panel[panel$state %in% NEVER_EXPANDED, , drop = FALSE]
  cmp_q <- stats::aggregate(
    cbind(rate_pop, rate_enr, prescriptions) ~ year + quarter + t + date,
    data = cmp,
    FUN = mean,
    na.rm = TRUE
  )
  # Pre window: 2018 Q1 through 2020 Q3. Post window: 2021 Q1 through 2022 Q4.
  # 2020 Q4 is the expansion quarter and is left out of both windows.
  pre <- panel$t >= quarter_index(2018, 1) & panel$t <= quarter_index(2020, 3)
  post <- panel$t >= quarter_index(2021, 1) & panel$t <= quarter_index(2022, 4)
  ne_pre <- mean(ne$rate_pop[ne$t >= quarter_index(2018, 1) & ne$t <= quarter_index(2020, 3)])
  ne_post <- mean(ne$rate_pop[ne$t >= quarter_index(2021, 1) & ne$t <= quarter_index(2022, 4)])
  cmp_pre <- mean(cmp$rate_pop[cmp$t >= quarter_index(2018, 1) & cmp$t <= quarter_index(2020, 3)])
  cmp_post <- mean(cmp$rate_pop[cmp$t >= quarter_index(2021, 1) & cmp$t <= quarter_index(2022, 4)])
  ne_pre_enr <- mean(ne$rate_enr[ne$t >= quarter_index(2018, 1) & ne$t <= quarter_index(2020, 3)], na.rm = TRUE)
  ne_post_enr <- mean(ne$rate_enr[ne$t >= quarter_index(2021, 1) & ne$t <= quarter_index(2022, 4)], na.rm = TRUE)
  cmp_pre_enr <- mean(cmp$rate_enr[cmp$t >= quarter_index(2018, 1) & cmp$t <= quarter_index(2020, 3)], na.rm = TRUE)
  cmp_post_enr <- mean(cmp$rate_enr[cmp$t >= quarter_index(2021, 1) & cmp$t <= quarter_index(2022, 4)], na.rm = TRUE)
  list(
    comparison = cmp_q,
    nebraska = ne,
    pop = list(
      ne_pre = ne_pre, ne_post = ne_post, cmp_pre = cmp_pre, cmp_post = cmp_post,
      did = (ne_post - ne_pre) - (cmp_post - cmp_pre)
    ),
    enr = list(
      ne_pre = ne_pre_enr, ne_post = ne_post_enr, cmp_pre = cmp_pre_enr, cmp_post = cmp_post_enr,
      did = (ne_post_enr - ne_pre_enr) - (cmp_post_enr - cmp_pre_enr)
    )
  )
}

run_estimates <- function(prepared) {
  panel <- prepared$panel
  set.seed(20261007)
  message("Fitting Callaway and Sant'Anna on prescriptions per 100,000 residents.")
  cs_pop <- fit_cs(panel, "rate_pop")
  cs_pop_sum <- summarise_cs(cs_pop, "Population rate, all expanders")

  message("Fitting the early-expander sensitivity.")
  panel_no_early <- panel[!panel$early_expander, , drop = FALSE]
  cs_no_early <- fit_cs(panel_no_early, "rate_pop")
  cs_no_early_sum <- summarise_cs(cs_no_early, "Population rate, early expanders dropped")

  message("Fitting the enrollment-rate model for expansions from 2015 onward.")
  # Enrollment is available from 2014. States that expanded in 2014 have no
  # enrollment pre-period, so this specification keeps never-expanded states
  # and states whose first treated quarter is 2015 Q1 or later.
  late <- panel$never_expanded | panel$g >= quarter_index(2015, 1)
  panel_enr <- panel[late & panel$year >= 2014 & !is.na(panel$rate_enr), , drop = FALSE]
  # Reindex time so the enrollment panel is contiguous from 2014 Q1.
  panel_enr$t <- quarter_index(panel_enr$year, panel_enr$quarter) - quarter_index(2014, 1) + 1L
  panel_enr$g <- ifelse(panel_enr$never_expanded, 0L, panel_enr$g - quarter_index(2014, 1) + 1L)
  cs_enr <- fit_cs(panel_enr, "rate_enr")
  cs_enr_sum <- summarise_cs(cs_enr, "Enrollment rate, expansions from 2015")

  message("Fitting TWFE comparisons.")
  twfe_pop <- fit_twfe(panel, "rate_pop")
  twfe_enr <- fit_twfe(panel[!is.na(panel$rate_enr) & panel$year >= 2014, , drop = FALSE], "rate_enr")

  message("Running the Goodman-Bacon decomposition on annual population rates.")
  bacon <- fit_bacon(panel, "rate_pop")

  message("Fitting the suppression sensitivity.")
  cutoff <- stats::quantile(prepared$state_supp$mean_suppression_share, 0.75, names = FALSE)
  heavy <- prepared$state_supp$state[prepared$state_supp$mean_suppression_share > cutoff]
  panel_supp <- panel[!panel$state %in% heavy, , drop = FALSE]
  # Keep at least one never-treated state. If the cutoff drops too many
  # controls, fall back to dropping only states above 50 percent mean suppression.
  if (sum(unique(panel_supp$state) %in% NEVER_EXPANDED) < 5) {
    heavy <- prepared$state_supp$state[prepared$state_supp$mean_suppression_share > 0.5]
    panel_supp <- panel[!panel$state %in% heavy, , drop = FALSE]
  }
  cs_supp <- fit_cs(panel_supp, "rate_pop")
  cs_supp_sum <- summarise_cs(cs_supp, "Population rate, high-suppression states dropped")

  ne <- nebraska_spotlight(panel)

  list(
    cs_pop = cs_pop_sum,
    cs_no_early = cs_no_early_sum,
    cs_enr = cs_enr_sum,
    cs_supp = cs_supp_sum,
    twfe_pop = twfe_pop,
    twfe_enr = twfe_enr,
    bacon = bacon,
    nebraska = ne,
    heavy_suppression_states = heavy,
    suppression_cutoff = cutoff
  )
}
