# Propensity scores, weights, balance, matching, Cox models, and Kaplan-Meier.

keep_binary <- function(cohort, cols) {
  kept <- character()
  dropped <- character()
  treated <- cohort$treated == 1
  for (col in cols) {
    x <- cohort[[col]]
    n1 <- sum(x[treated] == 1, na.rm = TRUE)
    n0 <- sum(x[!treated] == 1, na.rm = TRUE)
    m1 <- sum(x[treated] == 0, na.rm = TRUE)
    m0 <- sum(x[!treated] == 0, na.rm = TRUE)
    if (n1 >= MIN_CELL && n0 >= MIN_CELL && m1 >= MIN_CELL && m0 >= MIN_CELL) {
      kept <- c(kept, col)
    } else {
      dropped <- c(dropped, col)
    }
  }
  list(kept = kept, dropped = dropped)
}

fit_ps <- function(cohort, binaries) {
  cols <- c("age", binaries)
  formula <- stats::as.formula(paste("treated ~", paste(cols, collapse = " + ")))
  fit <- stats::glm(formula, data = cohort, family = stats::binomial())
  list(ps = as.numeric(stats::fitted(fit)), covariates = cols, converged = isTRUE(fit$converged))
}

stabilized_weights <- function(treated, ps) {
  p <- mean(treated == 1)
  ifelse(treated == 1, p / ps, (1 - p) / (1 - ps))
}

truncate_weights <- function(w, probs = WEIGHT_PROBS) {
  qs <- stats::quantile(w, probs = probs, na.rm = TRUE, names = FALSE, type = 7)
  list(w = pmin(pmax(w, qs[[1]]), qs[[2]]), low = unname(qs[[1]]), high = unname(qs[[2]]))
}

weighted_mean <- function(x, w) {
  sum(w * x) / sum(w)
}

weighted_var <- function(x, w) {
  m <- weighted_mean(x, w)
  sum(w * (x - m)^2) / sum(w)
}

smd_value <- function(x, treated, w = NULL) {
  if (is.null(w)) w <- rep(1, length(x))
  t <- treated == 1
  m1 <- weighted_mean(x[t], w[t])
  m0 <- weighted_mean(x[!t], w[!t])
  v1 <- weighted_var(x[t], w[t])
  v0 <- weighted_var(x[!t], w[!t])
  den <- sqrt((v1 + v0) / 2)
  if (!is.finite(den) || den == 0) {
    if (isTRUE(all.equal(m1, m0))) return(0)
    return(NA_real_)
  }
  (m1 - m0) / den
}

balance_table <- function(cohort, covariates, w) {
  rows <- lapply(covariates, function(col) {
    data.frame(
      covariate = col,
      label = unname(COVAR_LABELS[[col]]),
      smd_before = smd_value(cohort[[col]], cohort$treated),
      smd_after = smd_value(cohort[[col]], cohort$treated, w),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

ps_is_usable <- function(ps) {
  is.finite(ps) & ps > 0 & ps < 1
}

trim_keep <- function(ps, treated) {
  lo <- stats::quantile(ps[treated == 1], TRIM_TREATED_QUANTILE, names = FALSE, type = 7)
  hi <- stats::quantile(ps[treated == 0], TRIM_CONTROL_QUANTILE, names = FALSE, type = 7)
  list(lo = unname(lo), hi = unname(hi), keep = ps >= lo & ps <= hi)
}

match_pairs <- function(treated, ps, caliper_sd = CALIPER_SD, seed = MATCH_SEED) {
  ps_c <- pmin(pmax(ps, 1e-6), 1 - 1e-6)
  logit <- stats::qlogis(ps_c)
  caliper <- caliper_sd * stats::sd(logit)
  treated_i <- which(treated == 1)
  control_i <- which(treated == 0)
  set.seed(seed)
  treated_i <- sample(treated_i)
  used <- rep(FALSE, length(control_i))
  pair_t <- integer()
  pair_c <- integer()
  for (ti in treated_i) {
    dist <- abs(logit[control_i] - logit[[ti]])
    dist[used] <- Inf
    j <- which.min(dist)
    if (!length(j) || !is.finite(dist[[j]]) || dist[[j]] > caliper) next
    used[[j]] <- TRUE
    pair_t <- c(pair_t, ti)
    pair_c <- c(pair_c, control_i[[j]])
  }
  list(treated = pair_t, control = pair_c, caliper = caliper, n_pairs = length(pair_t))
}

arm_counts <- function(treated, event) {
  list(
    n1 = sum(treated == 1),
    n0 = sum(treated == 0),
    e1 = sum(event[treated == 1]),
    e0 = sum(event[treated == 0])
  )
}

counts_reportable <- function(counts) {
  counts$n1 >= MIN_CELL && counts$n0 >= MIN_CELL &&
    counts$e1 >= MIN_CELL && counts$e0 >= MIN_CELL
}

fit_cox_hr <- function(time, event, treated, weights = NULL) {
  counts <- arm_counts(treated, event)
  empty <- list(
    hr = NA_real_, low = NA_real_, high = NA_real_,
    n1 = counts$n1, n0 = counts$n0, e1 = counts$e1, e0 = counts$e0,
    reportable = FALSE
  )
  if (!counts_reportable(counts)) return(empty)
  d <- data.frame(
    time = time,
    event = event,
    treated = treated,
    id = seq_along(time),
    stringsAsFactors = FALSE
  )
  formula <- survival::Surv(time, event) ~ treated + cluster(id)
  fit <- tryCatch(
    if (is.null(weights)) {
      survival::coxph(formula, data = d, ties = "efron")
    } else {
      d$w <- weights
      survival::coxph(formula, data = d, weights = w, ties = "efron")
    },
    error = function(e) NULL
  )
  if (is.null(fit)) return(empty)
  est <- unname(stats::coef(fit)[["treated"]])
  se <- sqrt(unname(stats::vcov(fit)["treated", "treated"]))
  if (!is.finite(est) || !is.finite(se) || se <= 0) return(empty)
  empty$hr <- exp(est)
  empty$low <- exp(est - Z_95 * se)
  empty$high <- exp(est + Z_95 * se)
  empty$reportable <- TRUE
  empty
}

# Cumulative incidence from a weighted or unweighted Kaplan-Meier fit.
# A time is kept only when both arms still have at least MIN_CELL people at risk.
# The risk-set size is not returned.
km_curve <- function(time, event, treated, weights = NULL, times = NULL) {
  if (is.null(times)) {
    grid <- seq(0L, max(KM_TIMES), by = KM_BY)
    times <- sort(unique(c(grid[grid <= max(KM_TIMES)], KM_TIMES)))
  }
  d <- data.frame(
    time = time,
    event = event,
    arm = factor(ifelse(treated == 1, "dpp4", "su"), levels = c("dpp4", "su")),
    stringsAsFactors = FALSE
  )
  fit <- if (is.null(weights)) {
    survival::survfit(survival::Surv(time, event) ~ arm, data = d, conf.type = "log-log")
  } else {
    d$w <- weights
    survival::survfit(survival::Surv(time, event) ~ arm, data = d, weights = w, conf.type = "log-log")
  }
  at_risk_ok <- function(t) {
    sum(time[treated == 1] >= t) >= MIN_CELL && sum(time[treated == 0] >= t) >= MIN_CELL
  }
  times <- times[vapply(times, at_risk_ok, logical(1))]
  if (!length(times)) {
    return(data.frame(
      time = integer(), arm = character(), cuminc = numeric(),
      low = numeric(), high = numeric(), stringsAsFactors = FALSE
    ))
  }
  s <- summary(fit, times = times, extend = TRUE)
  arm <- sub("^arm=", "", as.character(s$strata))
  data.frame(
    time = as.integer(s$time),
    arm = arm,
    cuminc = 1 - s$surv,
    low = 1 - s$upper,
    high = 1 - s$lower,
    stringsAsFactors = FALSE
  )
}

blank_estimate <- function(key, label, counts = NULL) {
  if (is.null(counts)) counts <- list(n1 = NA, n0 = NA, e1 = NA, e0 = NA)
  list(
    key = key,
    label = label,
    hr = NA_real_,
    low = NA_real_,
    high = NA_real_,
    n1 = counts$n1,
    n0 = counts$n0,
    e1 = counts$e1,
    e0 = counts$e0,
    reportable = FALSE
  )
}

with_meta <- function(est, key, label) {
  est$key <- key
  est$label <- label
  est
}

# Fit one IPTW Cox model. mode is trunc, raw, or the caller passes weights.
iptw_estimate <- function(cohort, time_col, event_col, key, label, truncate = TRUE) {
  if (!nrow(cohort) || !all(ps_is_usable(cohort$ps))) {
    return(blank_estimate(key, label))
  }
  w <- stabilized_weights(cohort$treated, cohort$ps)
  if (!all(is.finite(w))) return(blank_estimate(key, label, arm_counts(cohort$treated, cohort[[event_col]])))
  raw <- w
  bounds <- list(low = min(w), high = max(w))
  if (truncate) {
    tr <- truncate_weights(w)
    w <- tr$w
    bounds <- list(low = tr$low, high = tr$high, raw_low = min(raw), raw_high = max(raw))
  }
  est <- fit_cox_hr(cohort[[time_col]], cohort[[event_col]], cohort$treated, w)
  est <- with_meta(est, key, label)
  est$weights <- w
  est$weight_low <- bounds$low
  est$weight_high <- bounds$high
  est$weight_raw_low <- if (truncate) bounds$raw_low else min(raw)
  est$weight_raw_high <- if (truncate) bounds$raw_high else max(raw)
  est
}

choose_primary_outcome <- function(cohort) {
  hf <- arm_counts(cohort$treated, cohort$event_hf_prin)
  hosp <- arm_counts(cohort$treated, cohort$event_hosp)
  if (counts_reportable(hf)) {
    return(list(
      name = "hf_prin",
      time = "time_hf_prin",
      event = "event_hf_prin",
      time_at = "time_hf_prin_at",
      event_at = "event_hf_prin_at",
      noun = "heart failure hospitalization",
      used_fallback = FALSE
    ))
  }
  if (counts_reportable(hosp)) {
    return(list(
      name = "hosp",
      time = "time_hosp",
      event = "event_hosp",
      time_at = "time_hosp_at",
      event_at = "event_hosp_at",
      noun = "all-cause hospitalization",
      used_fallback = TRUE
    ))
  }
  stop("The sample does not have 11 events in both arms for either outcome. No counts were written.")
}

prepare_ps <- function(cohort) {
  screen <- keep_binary(cohort, c(CCW_COVARS, UTIL_COVARS))
  ps <- fit_ps(cohort, screen$kept)
  cohort$ps <- ps$ps
  list(cohort = cohort, kept = ps$covariates, dropped = screen$dropped, converged = ps$converged)
}

run_models <- function(primary_build, long_build) {
  outcome <- choose_primary_outcome(primary_build$cohort)
  prepped <- prepare_ps(primary_build$cohort)
  cohort <- prepped$cohort
  primary <- iptw_estimate(
    cohort, outcome$time, outcome$event,
    key = "primary",
    label = "Primary IPTW, weights truncated",
    truncate = TRUE
  )
  raw <- iptw_estimate(
    cohort, outcome$time, outcome$event,
    key = "untruncated",
    label = "IPTW, weights not truncated",
    truncate = FALSE
  )
  # Percentile trim, then a new propensity score on the kept rows.
  trim <- blank_estimate("trim", "IPTW after propensity score trimming")
  bounds <- trim_keep(cohort$ps, cohort$treated)
  if (is.finite(bounds$lo) && is.finite(bounds$hi) && bounds$lo <= bounds$hi) {
    trimmed <- cohort[bounds$keep, , drop = FALSE]
    if (nrow(trimmed) && length(unique(trimmed$treated)) == 2L) {
      re <- prepare_ps(trimmed)
      trim <- iptw_estimate(
        re$cohort, outcome$time, outcome$event,
        key = "trim",
        label = "IPTW after propensity score trimming",
        truncate = TRUE
      )
    }
  }
  matched <- blank_estimate("matched", "1:1 match on the logit propensity score")
  if (all(ps_is_usable(cohort$ps))) {
    pairs <- match_pairs(cohort$treated, cohort$ps)
    if (pairs$n_pairs >= MIN_CELL) {
      idx <- c(pairs$treated, pairs$control)
      sub <- cohort[idx, , drop = FALSE]
      est <- fit_cox_hr(sub[[outcome$time]], sub[[outcome$event]], sub$treated, weights = NULL)
      matched <- with_meta(est, "matched", "1:1 match on the logit propensity score")
      matched$n_pairs <- pairs$n_pairs
      matched$caliper <- pairs$caliper
    }
  }
  as_treated <- blank_estimate("as_treated", "As treated, IPTW, weights truncated")
  at <- cohort[cohort$at_ok == 1L & !is.na(cohort[[outcome$time_at]]) & cohort[[outcome$time_at]] > 0, , drop = FALSE]
  if (nrow(at) && length(unique(at$treated)) == 2L && all(ps_is_usable(at$ps))) {
    as_treated <- iptw_estimate(
      at, outcome$time_at, outcome$event_at,
      key = "as_treated",
      label = "As treated, IPTW, weights truncated",
      truncate = TRUE
    )
  }
  long_est <- blank_estimate("washout_365", "IPTW, 365-day washout, weights truncated")
  long_prep <- NULL
  if (nrow(long_build$cohort) && length(unique(long_build$cohort$treated)) == 2L) {
    long_prep <- prepare_ps(long_build$cohort)
    long_est <- iptw_estimate(
      long_prep$cohort, outcome$time, outcome$event,
      key = "washout_365",
      label = "IPTW, 365-day washout, weights truncated",
      truncate = TRUE
    )
  }
  secondary <- list()
  if (outcome$name != "hf_any") {
    secondary$hf_any <- iptw_estimate(
      cohort, "time_hf_any", "event_hf_any",
      key = "hf_any",
      label = "Heart failure in any diagnosis position, IPTW",
      truncate = TRUE
    )
  }
  secondary$hip <- iptw_estimate(
    cohort, "time_hip", "event_hip",
    key = "hip",
    label = "Hip fracture negative control, IPTW",
    truncate = TRUE
  )

  km <- NULL
  if (isTRUE(primary$reportable)) {
    km <- km_curve(
      cohort[[outcome$time]],
      cohort[[outcome$event]],
      cohort$treated,
      primary$weights
    )
  }
  balance <- NULL
  if (isTRUE(primary$reportable)) {
    balance <- balance_table(cohort, prepped$kept, primary$weights)
  }

  list(
    outcome = outcome,
    kept = prepped$kept,
    dropped = prepped$dropped,
    converged = prepped$converged,
    primary = primary,
    specs = Filter(Negate(is.null), list(
      primary, raw, trim, matched, as_treated, long_est, secondary$hf_any, secondary$hip
    )),
    km = km,
    balance = balance,
    ps = cohort$ps,
    treated = cohort$treated,
    n1 = sum(cohort$treated == 1),
    n0 = sum(cohort$treated == 0),
    trim_lo = bounds$lo,
    trim_hi = bounds$hi,
    long_n1 = if (is.null(long_prep)) NA_integer_ else sum(long_prep$cohort$treated == 1),
    long_n0 = if (is.null(long_prep)) NA_integer_ else sum(long_prep$cohort$treated == 0)
  )
}
