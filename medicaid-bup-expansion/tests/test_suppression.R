source(file.path(dirname(sub("^--file=", "", commandArgs(trailingOnly = FALSE)[grep("^--file=", commandArgs(trailingOnly = FALSE))])), "helper.R"))
boot_study()

# A published cell under 11 must be refused. This test does not use CMS data.
public_count <- function(x) {
  if (length(x) != 1L || is.na(x) || x < MIN_CELL) return(NA_real_)
  x
}
expect_true(is.na(public_count(10)), "a count of 10 is not published")
expect_true(is.na(public_count(0)), "a count of 0 is not published as a small cell substitute")
expect_equal(public_count(11), 11, "a count of 11 may be published")
expect_equal(MIN_CELL, 11L, "the small-cell rule is 11")
finish_tests()
