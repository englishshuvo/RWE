# Build the state-quarter analysis file from SDUD extracts and denominators.

read_sdud_extracts <- function(root) {
  files <- file.path(root, "data", "sdud", sprintf("sdud-bup-%d.csv", YEAR_START:YEAR_END))
  pieces <- lapply(files, function(path) {
    utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
  })
  raw <- do.call(rbind, pieces)
  names(raw) <- c(
    "utilization_type", "state", "ndc", "labeler_code", "product_code",
    "package_size", "year", "quarter", "suppression_used", "product_name",
    "units_reimbursed", "number_of_prescriptions", "total_amount_reimbursed",
    "medicaid_amount_reimbursed", "non_medicaid_amount_reimbursed"
  )
  raw$year <- as.integer(raw$year)
  raw$quarter <- as.integer(raw$quarter)
  raw$suppressed <- tolower(raw$suppression_used) %in% c("true", "t", "1")
  raw$prescriptions <- suppressWarnings(as.numeric(raw$number_of_prescriptions))
  raw$units <- suppressWarnings(as.numeric(raw$units_reimbursed))
  raw$spending <- suppressWarnings(as.numeric(raw$total_amount_reimbursed))
  raw
}

mbes_state_to_abbr <- function(x) {
  x <- trimws(gsub("\\*", "", x))
  key <- toupper(x)
  map <- c(
    "ALABAMA" = "AL", "ALASKA" = "AK", "ARIZONA" = "AZ", "ARKANSAS" = "AR",
    "CALIFORNIA" = "CA", "COLORADO" = "CO", "CONNECTICUT" = "CT", "DELAWARE" = "DE",
    "DIST. OF COL." = "DC", "DISTRICT OF COLUMBIA" = "DC", "DISTRICT OF COL." = "DC",
    "FLORIDA" = "FL", "GEORGIA" = "GA", "HAWAII" = "HI", "IDAHO" = "ID",
    "ILLINOIS" = "IL", "INDIANA" = "IN", "IOWA" = "IA", "KANSAS" = "KS",
    "KENTUCKY" = "KY", "LOUISIANA" = "LA", "MAINE" = "ME", "MARYLAND" = "MD",
    "MASSACHUSETTS" = "MA", "MICHIGAN" = "MI", "MINNESOTA" = "MN",
    "MISSISSIPPI" = "MS", "MISSOURI" = "MO", "MONTANA" = "MT", "NEBRASKA" = "NE",
    "NEVADA" = "NV", "NEW HAMPSHIRE" = "NH", "NEW JERSEY" = "NJ",
    "NEW MEXICO" = "NM", "NEW YORK" = "NY", "NORTH CAROLINA" = "NC",
    "NORTH DAKOTA" = "ND", "OHIO" = "OH", "OKLAHOMA" = "OK", "OREGON" = "OR",
    "PENNSYLVANIA" = "PA", "RHODE ISLAND" = "RI", "SOUTH CAROLINA" = "SC",
    "SOUTH DAKOTA" = "SD", "TENNESSEE" = "TN", "TEXAS" = "TX", "UTAH" = "UT",
    "VERMONT" = "VT", "VIRGINIA" = "VA", "WASHINGTON" = "WA",
    "WEST VIRGINIA" = "WV", "WISCONSIN" = "WI", "WYOMING" = "WY"
  )
  unname(map[key])
}

read_mbes_quarterly <- function(path) {
  raw <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  raw$state <- mbes_state_to_abbr(raw$State)
  raw <- raw[!is.na(raw$state), , drop = FALSE]
  raw$year <- as.integer(raw$`Enrollment Year`)
  raw$month <- as.integer(raw$`Enrollment Month`)
  raw$enrollees <- suppressWarnings(as.numeric(gsub(",", "", raw$`Total Medicaid Enrollees`)))
  raw$updated_year <- as.integer(raw$`Updated Year`)
  raw$updated_month <- as.integer(raw$`Updated Month`)
  raw <- raw[!is.na(raw$enrollees) & raw$year >= 2014 & raw$year <= YEAR_END, , drop = FALSE]
  raw <- raw[order(raw$state, raw$year, raw$month, raw$updated_year, raw$updated_month), , drop = FALSE]
  # Keep the latest published update for each state-month.
  key <- paste(raw$state, raw$year, raw$month, sep = "-")
  raw <- raw[!duplicated(key, fromLast = TRUE), , drop = FALSE]
  raw$quarter <- as.integer(ceiling(raw$month / 3))
  agg <- stats::aggregate(
    enrollees ~ state + year + quarter,
    data = raw,
    FUN = mean
  )
  names(agg)[names(agg) == "enrollees"] <- "mbes_enrollees"
  agg$mbes_months <- as.integer(stats::aggregate(
    month ~ state + year + quarter,
    data = raw,
    FUN = length
  )$month)
  agg
}

read_pi_quarterly <- function(path) {
  raw <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  raw <- raw[raw$`Preliminary or Updated` == "U", , drop = FALSE]
  raw$state <- raw$`State Abbreviation`
  raw <- raw[raw$state %in% names(STATE_NAMES), , drop = FALSE]
  period <- as.character(raw$`Reporting Period`)
  raw$year <- as.integer(substr(period, 1, 4))
  raw$month <- as.integer(substr(period, 5, 6))
  raw$enrollees <- suppressWarnings(as.numeric(gsub(",", "", raw$`Total Medicaid Enrollment`)))
  raw <- raw[!is.na(raw$enrollees) & raw$year >= 2014 & raw$year <= YEAR_END, , drop = FALSE]
  raw$quarter <- as.integer(ceiling(raw$month / 3))
  agg <- stats::aggregate(enrollees ~ state + year + quarter, data = raw, FUN = mean)
  names(agg)[names(agg) == "enrollees"] <- "pi_enrollees"
  agg$pi_months <- as.integer(stats::aggregate(
    month ~ state + year + quarter,
    data = raw,
    FUN = length
  )$month)
  agg
}

read_census_annual <- function(path_2010, path_2020) {
  a <- utils::read.csv(path_2010, stringsAsFactors = FALSE)
  b <- utils::read.csv(path_2020, stringsAsFactors = FALSE)
  a <- a[a$SUMLEV == 40, , drop = FALSE]
  b <- b[b$SUMLEV == 40, , drop = FALSE]
  rows <- list()
  for (year in 2010:2019) {
    col <- paste0("POPESTIMATE", year)
    rows[[length(rows) + 1]] <- data.frame(
      state_fips = sprintf("%02d", as.integer(a$STATE)),
      state_name = a$NAME,
      year = year,
      population = as.numeric(a[[col]]),
      stringsAsFactors = FALSE
    )
  }
  for (year in 2020:2025) {
    col <- paste0("POPESTIMATE", year)
    rows[[length(rows) + 1]] <- data.frame(
      state_fips = sprintf("%02d", as.integer(b$STATE)),
      state_name = b$NAME,
      year = year,
      population = as.numeric(b[[col]]),
      stringsAsFactors = FALSE
    )
  }
  pop <- do.call(rbind, rows)
  name_to_abbr <- setNames(names(STATE_NAMES), STATE_NAMES)
  pop$state <- unname(name_to_abbr[pop$state_name])
  pop <- pop[!is.na(pop$state), c("state", "year", "population")]
  pop
}

build_panel <- function(root) {
  raw <- read_sdud_extracts(root)
  n_raw <- nrow(raw)
  xx_rows <- sum(raw$state == "XX")
  raw <- raw[raw$state %in% names(STATE_NAMES), , drop = FALSE]
  crosswalk <- read_fda_ndc_crosswalk(file.path(root, "data", "ndc"))
  classified <- classify_sdud(raw, crosswalk)

  product_audit <- unique(classified[, c(
    "product_name", "ndc11", "pain", "oud", "formulation", "fda_matched", "fda_brand", "fda_form"
  )])
  product_audit <- product_audit[order(product_audit$product_name, product_audit$ndc11), ]

  oud <- classified[classified$oud, , drop = FALSE]
  pain <- classified[classified$pain, , drop = FALSE]

  # Aggregate OUD products to state-quarter. Suppressed NDC rows contribute
  # no prescription count. The unsuppressed sum is a lower bound.
  oud$rx_unsupp <- ifelse(oud$suppressed | is.na(oud$prescriptions), 0, oud$prescriptions)
  oud$spend_unsupp <- ifelse(oud$suppressed | is.na(oud$spending), 0, oud$spending)
  oud$units_unsupp <- ifelse(oud$suppressed | is.na(oud$units), 0, oud$units)

  keys <- c("state", "year", "quarter")
  rx <- stats::aggregate(rx_unsupp ~ state + year + quarter, data = oud, FUN = sum)
  spend <- stats::aggregate(spend_unsupp ~ state + year + quarter, data = oud, FUN = sum)
  units <- stats::aggregate(units_unsupp ~ state + year + quarter, data = oud, FUN = sum)
  n_rows <- stats::aggregate(ndc ~ state + year + quarter, data = oud, FUN = length)
  names(n_rows)[4] <- "oud_rows"
  n_supp <- stats::aggregate(suppressed ~ state + year + quarter, data = oud, FUN = sum)
  names(n_supp)[4] <- "suppressed_rows"

  grid <- expand.grid(
    state = names(STATE_NAMES),
    year = YEAR_START:YEAR_END,
    quarter = 1:4,
    stringsAsFactors = FALSE
  )
  panel <- merge(grid, rx, by = keys, all.x = TRUE)
  panel <- merge(panel, spend, by = keys, all.x = TRUE)
  panel <- merge(panel, units, by = keys, all.x = TRUE)
  panel <- merge(panel, n_rows, by = keys, all.x = TRUE)
  panel <- merge(panel, n_supp, by = keys, all.x = TRUE)
  panel$prescriptions <- ifelse(is.na(panel$rx_unsupp), 0, panel$rx_unsupp)
  panel$spending <- ifelse(is.na(panel$spend_unsupp), 0, panel$spend_unsupp)
  panel$units <- ifelse(is.na(panel$units_unsupp), 0, panel$units_unsupp)
  panel$oud_rows <- ifelse(is.na(panel$oud_rows), 0L, panel$oud_rows)
  panel$suppressed_rows <- ifelse(is.na(panel$suppressed_rows), 0L, panel$suppressed_rows)
  panel$suppression_share <- ifelse(panel$oud_rows > 0, panel$suppressed_rows / panel$oud_rows, 0)

  # Formulation counts, national, for the mix figure. Keep only unsuppressed rows.
  form <- oud[!oud$suppressed & !is.na(oud$prescriptions), , drop = FALSE]
  form$formulation <- ifelse(
    form$formulation %in% c("Film", "Tablet", "Long-acting injectable"),
    form$formulation,
    "Other OUD"
  )
  form_q <- stats::aggregate(
    prescriptions ~ year + quarter + formulation,
    data = form,
    FUN = sum
  )

  pop <- read_census_annual(
    file.path(root, "data", "denom", "nst-est2020-alldata.csv"),
    file.path(root, "data", "denom", "NST-EST2025-ALLDATA.csv")
  )
  mbes <- read_mbes_quarterly(file.path(root, "data", "denom", "mbes-enrollment.csv"))
  pi <- read_pi_quarterly(file.path(root, "data", "denom", "pi-enrollment.csv"))

  panel <- merge(panel, pop, by = c("state", "year"), all.x = TRUE)
  panel <- merge(panel, mbes, by = keys, all.x = TRUE)
  panel <- merge(panel, pi, by = keys, all.x = TRUE)

  # Enrollment denominator: MBES through 2024, PI updated enrollment for 2025
  # because the February 2026 MBES file ends in June 2025.
  panel$enrollees <- ifelse(
    panel$year <= 2024,
    panel$mbes_enrollees,
    panel$pi_enrollees
  )
  panel$enrollment_source <- ifelse(
    panel$year <= 2024,
    "CMS MBES monthly Medicaid enrollment, quarterly average",
    "CMS performance indicator updated monthly Medicaid enrollment, quarterly average"
  )

  exp <- expansion_table()
  panel <- merge(panel, exp[, c("state", "expansion_date", "never_expanded", "early_expander", "g")], by = "state", all.x = TRUE)
  panel$t <- quarter_index(panel$year, panel$quarter)
  panel$state_id <- as.integer(factor(panel$state, levels = names(STATE_NAMES)))
  panel$treated <- as.integer(!panel$never_expanded & panel$t >= panel$g)
  panel$rate_pop <- 1e5 * panel$prescriptions / panel$population
  panel$rate_enr <- ifelse(
    !is.na(panel$enrollees) & panel$enrollees > 0,
    1e3 * panel$prescriptions / panel$enrollees,
    NA_real_
  )
  panel$spend_per_rx <- ifelse(panel$prescriptions > 0, panel$spending / panel$prescriptions, NA_real_)
  panel$quarter_label <- sprintf("%d Q%d", panel$year, panel$quarter)
  panel$date <- as.Date(sprintf("%d-%02d-15", panel$year, (panel$quarter - 1L) * 3L + 2L))

  # Published prescription counts under 11 are blanked. Modeling uses the
  # unsuppressed sum, which can be a lower bound when some NDC rows are suppressed.
  panel$prescriptions_public <- ifelse(panel$prescriptions >= MIN_CELL, panel$prescriptions, NA_real_)

  state_supp <- stats::aggregate(suppression_share ~ state, data = panel, FUN = mean)
  names(state_supp)[2] <- "mean_suppression_share"

  list(
    panel = panel[order(panel$state, panel$year, panel$quarter), ],
    form_q = form_q,
    product_audit = product_audit,
    state_supp = state_supp,
    n_raw = n_raw,
    xx_rows = xx_rows,
    n_oud_rows = nrow(oud),
    n_pain_rows = nrow(pain),
    n_fda_matched_oud = sum(oud$fda_matched),
    pain_names = sort(unique(pain$product_name)),
    oud_names = sort(unique(oud$product_name))
  )
}
