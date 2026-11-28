# Weights, balance, matching, and the Cox wrapper on fabricated rows.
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

message("Estimator tests on fabricated rows. Not DE-SynPUF results.")

expect_equal(public_int(0), "<11", "zero is not shown as a cell")
expect_equal(public_int(10), "<11", "ten is not shown as a cell")
expect_equal(public_int(11), "11", "eleven is shown")
expect_equal(public_int(7582), "7,582", "thousands take a comma")
expect_error(shown_int(4), "a count of 4 is refused")

treated <- c(1, 1, 0, 0)
ps <- c(0.5, 0.5, 0.5, 0.5)
expect_equal(stabilized_weights(treated, ps), rep(1, 4), "weights are 1 when the score equals the marginal probability")
w <- stabilized_weights(c(1, 0), c(0.25, 0.25))
expect_equal(w, c(0.5 / 0.25, 0.5 / 0.75), "stabilized weights use the marginal probability over the score")

tw <- truncate_weights(c(1, 2, 3, 4, 100), probs = c(0.25, 0.75))
expect_true(max(tw$w) < 100, "truncation pulls in the extreme weight")
expect_true(min(tw$w) >= 1 && max(tw$w) <= 100, "truncated weights stay inside the original range")

x <- c(1, 0, 0, 0)
smd <- smd_value(x, treated)
expect_equal(smd, 0.5 / sqrt(0.125), "standardized mean difference for this four-row example")
expect_equal(smd_value(c(1, 1, 1, 1), treated), 0, "equal means and zero variance have difference 0")

# Both treated people should match the nearer control, not each other.
ps5 <- c(0.20, 0.80, 0.20, 0.21, 0.90)
tr5 <- c(1, 1, 0, 0, 0)
pairs <- match_pairs(tr5, ps5, caliper_sd = 1, seed = 1)
expect_equal(pairs$n_pairs, 2L, "both treated rows find a control inside a wide caliper")
# Row 2 (ps 0.80) is closer to row 5 (ps 0.90) than to row 3 or 4.
mate_of_2 <- pairs$control[pairs$treated == 2]
expect_equal(mate_of_2, 5L, "the higher score matches the control at 0.90")

# Cox wrapper matches the robust variance and the locked 1.96 multiplier.
set.seed(20261128)
n <- 80
treated_c <- rep(c(1, 0), each = 40)
time_c <- stats::rexp(n, rate = ifelse(treated_c == 1, 0.08, 0.03))
event_c <- rep(1L, n)
got <- fit_cox_hr(time_c, event_c, treated_c)
d <- data.frame(time = time_c, event = event_c, treated = treated_c, id = seq_len(n))
fit <- survival::coxph(survival::Surv(time, event) ~ treated + cluster(id), data = d, ties = "efron")
est <- unname(stats::coef(fit)[["treated"]])
se <- sqrt(unname(stats::vcov(fit)["treated", "treated"]))
expect_true(isTRUE(got$reportable), "40 events in each arm is reportable")
expect_equal(got$hr, exp(est), "the hazard ratio is exp(coef)")
expect_equal(got$low, exp(est - Z_95 * se), "the lower limit uses 1.96")
expect_equal(got$high, exp(est + Z_95 * se), "the upper limit uses 1.96")
expect_true(identical(Z_95, 1.96), "the interval uses the locked 1.96")

small <- fit_cox_hr(c(1, 2, 3, 4), c(1, 0, 1, 0), c(1, 1, 0, 0))
expect_true(!small$reportable, "fewer than 11 events is not reportable")
expect_true(is.na(small$hr), "an unreported analysis has no hazard ratio")

curve <- km_curve(
  time = c(rep(10, 15), rep(20, 15)),
  event = rep(1L, 30),
  treated = rep(c(1, 0), each = 15),
  times = c(0, 10, 20)
)
dpp <- curve[curve$arm == "dpp4" & curve$time == 10, ]
su <- curve[curve$arm == "su" & curve$time == 10, ]
expect_equal(dpp$cuminc, 1, "everyone treated has the event by day 10")
expect_equal(su$cuminc, 0, "the sulfonylurea arm has not had the event by day 10")
expect_true(!any(curve$time == 20), "day 20 is dropped because the DPP-4 arm has no one left at risk")

# Cell-size screen on a covariate that is rare in the treated arm.
cohort <- data.frame(
  treated = c(rep(1, 30), rep(0, 30)),
  rare = c(rep(1, 3), rep(0, 27), rep(1, 15), rep(0, 15)),
  common = c(rep(1, 15), rep(0, 15), rep(1, 15), rep(0, 15)),
  stringsAsFactors = FALSE
)
screen <- keep_binary(cohort, c("rare", "common"))
expect_equal(screen$kept, "common", "a flag with only 3 treated people is left out")
expect_equal(screen$dropped, "rare", "the rare flag is recorded as left out")

finish_tests()
