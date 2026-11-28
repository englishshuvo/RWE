# Cohort construction. Inputs are already parsed tables, so the tests can
# pass a handful of fabricated rows.

parse_cms_date <- function(x) {
  x <- trimws(as.character(x))
  x[!nzchar(x) | x %in% c("NA", "0", "00000000")] <- NA_character_
  as.Date(x, format = "%Y%m%d")
}

completed_age <- function(birth, index) {
  by <- as.integer(format(birth, "%Y"))
  iy <- as.integer(format(index, "%Y"))
  bm <- as.integer(format(birth, "%m%d"))
  im <- as.integer(format(index, "%m%d"))
  iy - by - as.integer(im < bm)
}

flag_yes <- function(x) {
  as.integer(suppressWarnings(as.integer(x)) == 1L)
}

full_ffs <- function(hi, smi, hmo, ptd) {
  as.integer(hi) == 12L &
    as.integer(smi) == 12L &
    as.integer(hmo) == 0L &
    as.integer(ptd) == 12L
}

clean_dx <- function(x) {
  gsub(".", "", toupper(trimws(as.character(x))), fixed = TRUE)
}

dx_starts <- function(dx, prefix) {
  !is.na(dx) & nzchar(dx) & startsWith(dx, prefix)
}

# Days of supply used for as-treated censoring.
clean_days <- function(days, cap = DAYS_SUPPLY_CAP, default = DAYS_SUPPLY_DEFAULT) {
  days <- suppressWarnings(as.numeric(days))
  days[!is.finite(days) | days <= 0] <- default
  pmin(days, cap)
}

# End of as-treated follow-up for one person.
# Supply runs through the grace period. A fill of the other class censors
# on the day before that fill. The caller still takes the earlier of this
# date and the intention-to-treat censor date.
as_treated_end <- function(index, arm, fill_date, fill_class, fill_days, grace = GRACE_DAYS) {
  fill_date <- as.Date(fill_date)
  own <- which(fill_class == arm & fill_date >= index)
  if (!length(own)) return(as.Date(NA))
  ord <- own[order(fill_date[own])]
  days <- clean_days(fill_days[ord])
  dates <- fill_date[ord]
  covered_through <- index + days[[1]] - 1L
  if (length(ord) >= 2L) {
    for (i in 2:length(ord)) {
      if (dates[[i]] > covered_through + grace) break
      covered_through <- max(covered_through, dates[[i]] + days[[i]] - 1L)
    }
  }
  disc <- covered_through + grace
  other <- fill_date[fill_class %in% c("dpp4", "su") & fill_class != arm & fill_date > index]
  if (length(other)) {
    switch_on <- min(other)
    disc <- min(disc, switch_on - 1L)
  }
  disc
}

# Earliest event date strictly after index and on or before censor.
first_event_date <- function(ids, index_date, censor_date, event_ids, event_dates) {
  out <- as.Date(rep(NA, length(ids)))
  if (!length(event_ids)) return(out)
  event_dates <- as.Date(event_dates)
  sp <- split(event_dates, event_ids)
  for (i in seq_along(ids)) {
    ev <- sp[[ids[[i]]]]
    if (is.null(ev)) next
    hit <- ev[ev > index_date[[i]] & ev <= censor_date[[i]]]
    if (length(hit)) out[[i]] <- min(hit)
  }
  out
}

any_in_window <- function(ids, index_date, window_days, event_ids, event_dates) {
  out <- rep(FALSE, length(ids))
  if (!length(event_ids)) return(out)
  event_dates <- as.Date(event_dates)
  sp <- split(event_dates, event_ids)
  for (i in seq_along(ids)) {
    ev <- sp[[ids[[i]]]]
    if (is.null(ev)) next
    start <- index_date[[i]] - window_days
    out[[i]] <- any(ev >= start & ev < index_date[[i]])
  }
  out
}

# steps is a list of label/n. A drop of 1 to 10 beneficiaries is folded so
# the published flow does not show that cell, and does not show two counts
# that subtract to it.
collapse_small_drops <- function(steps) {
  steps <- data.frame(label = as.character(steps$label), n = as.integer(steps$n), stringsAsFactors = FALSE)
  guard <- 0L
  repeat {
    guard <- guard + 1L
    if (guard > 20L || nrow(steps) < 2L) break
    drop <- steps$n[-nrow(steps)] - steps$n[-1L]
    hit <- which(drop > 0L & drop < MIN_CELL)
    if (!length(hit)) break
    i <- hit[[1L]]
    if (i + 1L < nrow(steps)) {
      steps$label[i + 2L] <- paste(steps$label[i + 1L], steps$label[i + 2L], sep = "; ")
      steps <- steps[-(i + 1L), , drop = FALSE]
    } else {
      steps$label[i + 1L] <- paste(steps$label[i], steps$label[i + 1L], sep = "; ")
      steps <- steps[-i, , drop = FALSE]
    }
    rownames(steps) <- NULL
  }
  steps
}

prepare_bene <- function(dt) {
  data.frame(
    id = as.character(dt$DESYNPUF_ID),
    year = as.integer(dt$year),
    birth = parse_cms_date(dt$BENE_BIRTH_DT),
    death = parse_cms_date(dt$BENE_DEATH_DT),
    sex = as.character(dt$BENE_SEX_IDENT_CD),
    race = as.character(dt$BENE_RACE_CD),
    esrd = as.integer(toupper(trimws(as.character(dt$BENE_ESRD_IND))) == "Y"),
    hi = as.integer(dt$BENE_HI_CVRAGE_TOT_MONS),
    smi = as.integer(dt$BENE_SMI_CVRAGE_TOT_MONS),
    hmo = as.integer(dt$BENE_HMO_CVRAGE_TOT_MONS),
    ptd = as.integer(dt$PLAN_CVRG_MOS_NUM),
    diabetes = flag_yes(dt$SP_DIABETES),
    chf = flag_yes(dt$SP_CHF),
    ckd = flag_yes(dt$SP_CHRNKIDN),
    cancer = flag_yes(dt$SP_CNCR),
    copd = flag_yes(dt$SP_COPD),
    depression = flag_yes(dt$SP_DEPRESSN),
    ihd = flag_yes(dt$SP_ISCHMCHT),
    osteoporosis = flag_yes(dt$SP_OSTEOPRS),
    ra_oa = flag_yes(dt$SP_RA_OA),
    stroke = flag_yes(dt$SP_STRKETIA),
    alzheimer = flag_yes(dt$SP_ALZHDMTA),
    stringsAsFactors = FALSE
  )
}

prepare_fills <- function(pde, crosswalk) {
  ndc <- ndc_digits(pde$PROD_SRVC_ID)
  class <- crosswalk$class[match(ndc, crosswalk$ndc)]
  keep <- !is.na(class)
  data.frame(
    id = as.character(pde$DESYNPUF_ID)[keep],
    date = parse_cms_date(pde$SRVC_DT)[keep],
    class = class[keep],
    days = as.numeric(pde$DAYS_SUPLY_NUM)[keep],
    stringsAsFactors = FALSE
  )
}

prepare_ip <- function(dt) {
  dx <- lapply(paste0("ICD9_DGNS_CD_", 1:10), function(col) {
    if (!col %in% names(dt)) return(rep("", nrow(dt)))
    clean_dx(dt[[col]])
  })
  principal <- dx[[1]]
  any_hf <- rep(FALSE, nrow(dt))
  for (col in dx) any_hf <- any_hf | dx_starts(col, HF_PREFIX)
  admit <- parse_cms_date(dt$CLM_ADMSN_DT)
  missing_admit <- is.na(admit)
  if ("CLM_FROM_DT" %in% names(dt)) {
    admit[missing_admit] <- parse_cms_date(dt$CLM_FROM_DT)[missing_admit]
  }
  keep <- !is.na(admit)
  data.frame(
    id = as.character(dt$DESYNPUF_ID)[keep],
    date = admit[keep],
    hf_prin = dx_starts(principal, HF_PREFIX)[keep],
    hf_any = any_hf[keep],
    hip = dx_starts(principal, HIP_PREFIX)[keep],
    stringsAsFactors = FALSE
  )
}

build_cohort <- function(fills, bene, ip, washout_days) {
  fills <- as.data.frame(fills, stringsAsFactors = FALSE)
  bene <- as.data.frame(bene, stringsAsFactors = FALSE)
  ip <- as.data.frame(ip, stringsAsFactors = FALSE)
  fills$date <- as.Date(fills$date)
  ip$date <- as.Date(ip$date)
  bene$birth <- as.Date(bene$birth)
  bene$death <- as.Date(bene$death)

  steps <- list()
  record <- function(label, n) {
    steps[[length(steps) + 1L]] <<- data.frame(label = label, n = as.integer(n), stringsAsFactors = FALSE)
  }

  expo <- data.table::as.data.table(fills[fills$class %in% c("dpp4", "su") & !is.na(fills$date), , drop = FALSE])
  record("Any DPP-4 inhibitor or sulfonylurea fill", data.table::uniqueN(expo$id))

  if (!nrow(expo)) {
    return(list(cohort = fills[0, , drop = FALSE], attrition = do.call(rbind, steps), washout_days = washout_days))
  }

  daily <- expo[, .(n_class = data.table::uniqueN(class), arm = class[[1L]]), by = .(id, date)]
  daily <- daily[n_class == 1L & date >= INDEX_START & date <= INDEX_END]
  record("One class only, 1 Jan 2009 to 30 Dec 2010", data.table::uniqueN(daily$id))

  # A candidate is blocked when the same person has an either-class fill
  # on or after the washout start and strictly before the candidate date.
  expo_dates <- unique(expo[, .(id, fill_date = date)])
  daily[, w0 := date - washout_days]
  hits <- expo_dates[daily, on = .(id, fill_date >= w0, fill_date < date), nomatch = NULL,
                      .(id, date)]
  blocked_key <- if (nrow(hits)) unique(paste(hits$id, as.character(hits$date))) else character()
  daily[, blocked := paste(id, as.character(date)) %in% blocked_key]
  ok <- daily[blocked == FALSE][order(date)]
  ok <- ok[, .SD[1L], by = id]
  ok_id <- ok$id
  ok_date <- ok$date
  ok_arm <- ok$arm
  record(
    sprintf("New use: no either-class fill in the prior %s days", washout_days),
    length(ok_id)
  )

  prior_year <- as.integer(format(ok_date, "%Y")) - 1L
  index_year <- as.integer(format(ok_date, "%Y"))
  bene_key <- paste(bene$id, bene$year, sep = "\r")
  prior_i <- match(paste(ok_id, prior_year, sep = "\r"), bene_key)
  index_i <- match(paste(ok_id, index_year, sep = "\r"), bene_key)
  has_rows <- !is.na(prior_i) & !is.na(index_i)
  record("Beneficiary row in the prior year and the index year", sum(has_rows))

  take <- function(idx, col) {
    out <- rep(NA_character_, length(idx))
    known <- !is.na(idx)
    out[known] <- as.character(bene[[col]][idx[known]])
    out
  }
  # Dates need Date class on the way out.
  take_date <- function(idx, col) {
    out <- as.Date(rep(NA, length(idx)))
    known <- !is.na(idx)
    out[known] <- bene[[col]][idx[known]]
    out
  }

  diabetes <- rep(NA_integer_, length(ok_id))
  diabetes[has_rows] <- bene$diabetes[prior_i[has_rows]]
  has_dm <- has_rows & !is.na(diabetes) & diabetes == 1L
  record("Diabetes flag in the prior calendar year", sum(has_dm))

  covered <- rep(FALSE, length(ok_id))
  covered[has_dm] <- full_ffs(
    bene$hi[prior_i[has_dm]], bene$smi[prior_i[has_dm]],
    bene$hmo[prior_i[has_dm]], bene$ptd[prior_i[has_dm]]
  ) & full_ffs(
    bene$hi[index_i[has_dm]], bene$smi[index_i[has_dm]],
    bene$hmo[index_i[has_dm]], bene$ptd[index_i[has_dm]]
  )
  has_cov <- has_dm & covered
  record("Full Part A, B, and D, and no HMO, both years", sum(has_cov))

  birth <- take_date(prior_i, "birth")
  missing_birth <- is.na(birth)
  birth[missing_birth] <- take_date(index_i, "birth")[missing_birth]
  sex <- take(index_i, "sex")
  race <- take(prior_i, "race")
  age <- rep(NA_integer_, length(ok_id))
  can_age <- has_cov & !is.na(birth)
  age[can_age] <- completed_age(birth[can_age], ok_date[can_age])
  age_ok <- can_age & age >= 65L & sex %in% c("1", "2") & race %in% c("1", "2", "3", "5")
  record("Age 65 or older, sex and race recorded", sum(age_ok))

  death <- as.Date(rep(NA, length(ok_id)))
  known_death <- bene[!is.na(bene$death), c("id", "death"), drop = FALSE]
  if (nrow(known_death)) {
    death_rows <- stats::aggregate(death ~ id, known_death, min)
    death_map <- death_rows$death
    names(death_map) <- death_rows$id
    known <- ok_id %in% names(death_map)
    death[known] <- death_map[ok_id[known]]
  }
  alive <- age_ok & (is.na(death) | death > ok_date)
  record("Alive on the index date", sum(alive))

  use <- which(alive)
  if (!length(use)) {
    attrition <- do.call(rbind, steps)
    return(list(
      cohort = data.frame(),
      attrition = attrition,
      washout_days = washout_days
    ))
  }

  id <- ok_id[use]
  index_date <- ok_date[use]
  arm <- ok_arm[use]
  index_year <- index_year[use]
  prior_i <- prior_i[use]
  death <- death[use]
  age <- age[use]
  sex <- sex[use]
  race <- race[use]

  y2010 <- bene[bene$year == 2010L, , drop = FALSE]
  y2010 <- y2010[!duplicated(y2010$id), , drop = FALSE]
  full_2010_map <- full_ffs(y2010$hi, y2010$smi, y2010$hmo, y2010$ptd)
  names(full_2010_map) <- y2010$id
  full_2010 <- rep(FALSE, length(id))
  known_2010 <- id %in% names(full_2010_map)
  full_2010[known_2010] <- as.logical(full_2010_map[id[known_2010]])

  admin <- rep(YEAR_2009_END, length(id))
  extend <- index_year == 2010L | (index_year == 2009L & full_2010)
  admin[extend] <- ADMIN_END
  censor <- admin
  died_during <- !is.na(death) & death < admin
  censor[died_during] <- death[died_during]

  hosp <- first_event_date(id, index_date, censor, ip$id, ip$date)
  hf_prin <- first_event_date(id, index_date, censor, ip$id[ip$hf_prin], ip$date[ip$hf_prin])
  hf_any <- first_event_date(id, index_date, censor, ip$id[ip$hf_any], ip$date[ip$hf_any])
  hip <- first_event_date(id, index_date, censor, ip$id[ip$hip], ip$date[ip$hip])

  event_time <- function(event_date) {
    end <- censor
    hit <- !is.na(event_date)
    end[hit] <- event_date[hit]
    as.integer(end - index_date)
  }
  time_hosp <- event_time(hosp)
  follow <- time_hosp > 0L
  record("At least one follow-up day", sum(follow))

  keep <- follow
  id <- id[keep]
  index_date <- index_date[keep]
  arm <- arm[keep]
  index_year <- index_year[keep]
  prior_i <- prior_i[keep]
  death <- death[keep]
  age <- age[keep]
  sex <- sex[keep]
  race <- race[keep]
  censor <- censor[keep]
  hosp <- hosp[keep]
  hf_prin <- hf_prin[keep]
  hf_any <- hf_any[keep]
  hip <- hip[keep]

  pull_flag <- function(col) as.integer(bene[[col]][prior_i])
  base_ids_hosp <- ip$id
  base_dates_hosp <- ip$date
  base_ids_hf <- ip$id[ip$hf_any]
  base_dates_hf <- ip$date[ip$hf_any]
  drug_window <- function(classes) {
    sub <- fills$class %in% classes
    any_in_window(id, index_date, washout_days, fills$id[sub], fills$date[sub])
  }

  # As-treated end, then the earlier of that date and the ITT censor.
  fill_split_date <- split(fills$date, fills$id)
  fill_split_class <- split(fills$class, fills$id)
  fill_split_days <- split(fills$days, fills$id)
  at_end <- as.Date(rep(NA, length(id)))
  for (i in seq_along(id)) {
    end <- as_treated_end(
      index_date[[i]], arm[[i]],
      fill_split_date[[id[[i]]]],
      fill_split_class[[id[[i]]]],
      fill_split_days[[id[[i]]]]
    )
    if (is.na(end)) next
    at_end[[i]] <- min(end, censor[[i]])
  }
  at_ok <- !is.na(at_end) & at_end > index_date
  at_censor <- censor
  at_censor[at_ok] <- at_end[at_ok]

  clip_event <- function(event_date, at_censor_i, ok) {
    out <- as.Date(rep(NA, length(event_date)))
    use_at <- ok & !is.na(event_date) & event_date <= at_censor_i
    out[use_at] <- event_date[use_at]
    out
  }

  cohort <- data.frame(
    id = id,
    arm = arm,
    treated = as.integer(arm == "dpp4"),
    index_date = index_date,
    index_year = index_year,
    censor_date = censor,
    age = as.numeric(age),
    female = as.integer(sex == "2"),
    white = as.integer(race == "1"),
    esrd = pull_flag("esrd"),
    chf = pull_flag("chf"),
    ckd = pull_flag("ckd"),
    cancer = pull_flag("cancer"),
    copd = pull_flag("copd"),
    depression = pull_flag("depression"),
    ihd = pull_flag("ihd"),
    osteoporosis = pull_flag("osteoporosis"),
    ra_oa = pull_flag("ra_oa"),
    stroke = pull_flag("stroke"),
    alzheimer = pull_flag("alzheimer"),
    base_hosp = as.integer(any_in_window(id, index_date, washout_days, base_ids_hosp, base_dates_hosp)),
    base_hf = as.integer(any_in_window(id, index_date, washout_days, base_ids_hf, base_dates_hf)),
    base_metformin = as.integer(drug_window("metformin")),
    base_tzd = as.integer(drug_window(c("tzd", "tzd_su"))),
    base_insulin = as.integer(drug_window("insulin")),
    time_hosp = as.integer(ifelse(is.na(hosp), censor - index_date, hosp - index_date)),
    event_hosp = as.integer(!is.na(hosp)),
    time_hf_prin = as.integer(ifelse(is.na(hf_prin), censor - index_date, hf_prin - index_date)),
    event_hf_prin = as.integer(!is.na(hf_prin)),
    time_hf_any = as.integer(ifelse(is.na(hf_any), censor - index_date, hf_any - index_date)),
    event_hf_any = as.integer(!is.na(hf_any)),
    time_hip = as.integer(ifelse(is.na(hip), censor - index_date, hip - index_date)),
    event_hip = as.integer(!is.na(hip)),
    at_ok = as.integer(at_ok),
    stringsAsFactors = FALSE
  )
  cohort$time_hosp_at <- NA_integer_
  cohort$event_hosp_at <- NA_integer_
  cohort$time_hf_prin_at <- NA_integer_
  cohort$event_hf_prin_at <- NA_integer_
  cohort$time_hf_any_at <- NA_integer_
  cohort$event_hf_any_at <- NA_integer_
  cohort$time_hip_at <- NA_integer_
  cohort$event_hip_at <- NA_integer_
  if (any(at_ok)) {
    hosp_at <- clip_event(hosp, at_censor, at_ok)
    hf_prin_at <- clip_event(hf_prin, at_censor, at_ok)
    hf_at <- clip_event(hf_any, at_censor, at_ok)
    hip_at <- clip_event(hip, at_censor, at_ok)
    put_at <- function(event_date) {
      as.integer(ifelse(
        is.na(event_date[at_ok]),
        at_censor[at_ok] - index_date[at_ok],
        event_date[at_ok] - index_date[at_ok]
      ))
    }
    cohort$time_hosp_at[at_ok] <- put_at(hosp_at)
    cohort$event_hosp_at[at_ok] <- as.integer(!is.na(hosp_at[at_ok]))
    cohort$time_hf_prin_at[at_ok] <- put_at(hf_prin_at)
    cohort$event_hf_prin_at[at_ok] <- as.integer(!is.na(hf_prin_at[at_ok]))
    cohort$time_hf_any_at[at_ok] <- put_at(hf_at)
    cohort$event_hf_any_at[at_ok] <- as.integer(!is.na(hf_at[at_ok]))
    cohort$time_hip_at[at_ok] <- put_at(hip_at)
    cohort$event_hip_at[at_ok] <- as.integer(!is.na(hip_at[at_ok]))
  }

  list(
    cohort = cohort,
    attrition = do.call(rbind, steps),
    washout_days = washout_days
  )
}
