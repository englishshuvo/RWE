# Cohort rules on a handful of fabricated people. Not DE-SynPUF results.
extra_lib <- path.expand("~/R/library")
if (dir.exists(extra_lib)) .libPaths(unique(c(extra_lib, .libPaths())))
root <- Sys.getenv("SYNPUF_STUDY_ROOT", unset = "")
if (!nzchar(root)) {
  cmd <- commandArgs(trailingOnly = FALSE)
  file_arg <- sub("^--file=", "", cmd[grep("^--file=", cmd)])
  root <- normalizePath(file.path(dirname(file_arg), ".."))
  Sys.setenv(SYNPUF_STUDY_ROOT = root)
}
source(file.path(root, "tests", "helper.R"))
boot_study()

message("Cohort tests on fabricated rows. Not DE-SynPUF results.")

expect_equal(completed_age(as.Date("1944-06-15"), as.Date("2009-06-14")), 64L, "the day before a birthday is still 64")
expect_equal(completed_age(as.Date("1944-06-15"), as.Date("2009-06-15")), 65L, "the birthday itself is 65")
expect_true(isTRUE(full_ffs(12, 12, 0, 12)), "12 months of A, B, and D and no HMO is full coverage")
expect_true(!isTRUE(full_ffs(12, 12, 0, 0)), "zero Part D months is not full coverage")
expect_equal(flag_yes(c("1", "2", 1, 2)), c(1L, 0L, 1L, 0L), "the codebook uses 1 for yes and 2 for no")

expect_equal(clean_dx("428.0"), "4280", "a decimal is removed before the prefix check")
expect_true(isTRUE(dx_starts("4280", "428")), "4280 is heart failure")
expect_true(!isTRUE(dx_starts("25000", "428")), "diabetes is not heart failure")

end <- as_treated_end(
  index = as.Date("2009-06-01"),
  arm = "dpp4",
  fill_date = as.Date("2009-06-01"),
  fill_class = "dpp4",
  fill_days = 30
)
expect_equal(end, as.Date("2009-07-30"), "30 days of supply plus a 30-day grace ends on 30 July")

switched <- as_treated_end(
  index = as.Date("2009-06-01"),
  arm = "dpp4",
  fill_date = as.Date(c("2009-06-01", "2009-06-20")),
  fill_class = c("dpp4", "su"),
  fill_days = c(30, 30)
)
expect_equal(switched, as.Date("2009-06-19"), "a fill of the other class censors on the day before")

capped <- as_treated_end(
  index = as.Date("2009-01-01"),
  arm = "su",
  fill_date = as.Date("2009-01-01"),
  fill_class = "su",
  fill_days = 180
)
expect_equal(capped, as.Date("2009-01-01") + 90L - 1L + 30L, "days of supply above 90 are capped, then the grace is added")

ids <- c("a", "b")
ev <- first_event_date(
  ids,
  as.Date(c("2009-06-01", "2009-06-01")),
  as.Date(c("2009-12-31", "2009-12-31")),
  c("a", "a", "b"),
  as.Date(c("2009-06-01", "2009-08-01", "2010-01-15"))
)
expect_equal(ev[[1]], as.Date("2009-08-01"), "an admission on the index date is not an outcome")
expect_true(is.na(ev[[2]]), "an admission after the censor date is not an outcome")

window <- any_in_window(
  "a",
  as.Date("2009-06-01"),
  180,
  c("a", "a"),
  as.Date(c("2009-03-01", "2009-06-01"))
)
expect_true(isTRUE(window[[1]]), "a claim inside the baseline window counts")
expect_true(!isTRUE(any_in_window(
  "a", as.Date("2009-06-01"), 180, "a", as.Date("2009-06-01")
)), "the index date itself is not inside the baseline window")

steps <- data.frame(label = c("start", "middle", "end"), n = c(100L, 97L, 50L), stringsAsFactors = FALSE)
collapsed <- collapse_small_drops(steps)
expect_equal(collapsed$n, c(100L, 50L), "a drop of 3 is not left as its own step")
expect_true(grepl("middle", collapsed$label[[2]], fixed = TRUE), "the folded step keeps its label")
unchanged <- collapse_small_drops(data.frame(label = c("a", "b"), n = c(100L, 80L), stringsAsFactors = FALSE))
expect_equal(unchanged$n, c(100L, 80L), "a drop of 20 stays")

bene_row <- function(id, year, birth = "1940-01-01", death = "", sex = "2", race = "1",
                     esrd = "0", hi = 12, smi = 12, hmo = 0, ptd = 12, diabetes = 1) {
  data.frame(
    id = id, year = year, birth = as.Date(birth),
    death = if (nzchar(death)) as.Date(death) else as.Date(NA),
    sex = sex, race = race, esrd = as.integer(toupper(esrd) == "Y"),
    hi = hi, smi = smi, hmo = hmo, ptd = ptd, diabetes = diabetes,
    chf = 0L, ckd = 0L, cancer = 0L, copd = 0L, depression = 0L,
    ihd = 0L, osteoporosis = 0L, ra_oa = 0L, stroke = 0L, alzheimer = 0L,
    stringsAsFactors = FALSE
  )
}

people <- c("A", "B", "C", "D", "E", "F", "G")
bene <- do.call(rbind, lapply(people, function(id) {
  rows <- list(bene_row(id, 2008), bene_row(id, 2009), bene_row(id, 2010))
  do.call(rbind, rows)
}))
bene$diabetes[bene$id == "F" & bene$year == 2008] <- 0L
bene$birth[bene$id == "E"] <- as.Date("1950-01-01")
bene$hmo[bene$id == "G"] <- 12L

fills <- data.frame(
  id = c("A", "A", "B", "B", "B", "C", "C", "D", "D", "E", "F", "G"),
  date = as.Date(c(
    "2009-06-01", "2009-04-01",
    "2008-12-01", "2009-03-01", "2009-06-01",
    "2009-06-01", "2008-01-01",
    "2009-06-01", "2009-06-01",
    "2009-06-01", "2009-06-01", "2009-06-01"
  )),
  class = c(
    "dpp4", "metformin",
    "su", "su", "su",
    "su", "su",
    "dpp4", "su",
    "dpp4", "su", "dpp4"
  ),
  days = 30,
  stringsAsFactors = FALSE
)
ip <- data.frame(
  id = c("A", "C"),
  date = as.Date(c("2009-08-01", "2009-01-15")),
  hf_prin = c(TRUE, FALSE),
  hf_any = c(TRUE, FALSE),
  hip = c(FALSE, FALSE),
  stringsAsFactors = FALSE
)

built <- build_cohort(fills, bene, ip, 180)
cohort <- built$cohort
expect_equal(sort(cohort$id), c("A", "C"), "only the two eligible new users remain")
a <- cohort[cohort$id == "A", ]
expect_equal(a$treated, 1L, "person A is in the DPP-4 arm")
expect_equal(a$event_hosp, 1L, "the August admission is the hospitalization")
expect_equal(a$event_hf_prin, 1L, "a principal 428 code is heart failure")
expect_equal(a$time_hosp, as.integer(as.Date("2009-08-01") - as.Date("2009-06-01")), "time is days from the fill to the admission")
expect_equal(a$base_metformin, 1L, "metformin in the baseline window is recorded")
expect_equal(a$event_hosp_at, 0L, "the admission is after the as-treated grace, so it is censored")
expect_equal(a$time_hosp_at, as.integer(as.Date("2009-07-30") - as.Date("2009-06-01")), "as-treated time stops at the end of the grace")
c_row <- cohort[cohort$id == "C", ]
expect_equal(c_row$treated, 0L, "person C is in the sulfonylurea arm")
expect_equal(c_row$base_hosp, 1L, "a January admission is baseline, not an outcome")
expect_equal(c_row$event_hosp, 0L, "person C has no admission after the index date")
expect_true(!any(cohort$id %in% c("B", "D", "E", "F", "G")), "washout, same-day dual use, age, diabetes, and HMO each exclude a person")

# A fill on the first day of a 180-day washout blocks new use. The day before does not.
boundary <- data.frame(
  id = c("P", "P", "Q", "Q"),
  date = as.Date(c("2009-06-01", "2008-12-03", "2009-06-01", "2008-12-02")),
  class = "su",
  days = 30,
  stringsAsFactors = FALSE
)
bene_pq <- do.call(rbind, lapply(c("P", "Q"), function(id) {
  rbind(bene_row(id, 2008), bene_row(id, 2009), bene_row(id, 2010))
}))
built_b <- build_cohort(boundary, bene_pq, ip[0, ], 180)
expect_equal(built_b$cohort$id, "Q", "the washout includes the day 180 days before the index and not the day before that")

finish_tests()
