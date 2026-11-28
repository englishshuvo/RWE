# Class rules and RxNav parsers. None of these NDCs are a cohort result.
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

message("NDC class tests on fabricated names. Not DE-SynPUF results.")

expect_equal(class_from_names("sitagliptin 100 MG Oral Tablet"), "dpp4", "sitagliptin is a DPP-4 inhibitor")
expect_equal(class_from_names(c("Janumet", "sitagliptin / metformin")), "dpp4", "a metformin combination stays in the DPP-4 class")
expect_equal(class_from_names("saxagliptin 5 MG"), "dpp4", "saxagliptin is a DPP-4 inhibitor")
expect_equal(class_from_names("glipizide 10 MG"), "su", "glipizide is a sulfonylurea")
expect_equal(class_from_names("glyburide / metformin"), "su", "a glyburide combination stays in the sulfonylurea class")
expect_equal(class_from_names("glibenclamide"), "su", "glibenclamide is grouped with glyburide")
expect_equal(class_from_names("glimepiride"), "su", "glimepiride is a sulfonylurea")
expect_equal(class_from_names("pioglitazone / glimepiride"), "tzd_su", "a thiazolidinedione plus sulfonylurea is not an exposure class")
expect_equal(class_from_names("rosiglitazone / metformin"), "tzd", "a thiazolidinedione without a sulfonylurea is background therapy")
expect_equal(class_from_names("metformin hydrochloride"), "metformin", "metformin alone is background therapy")
expect_equal(class_from_names("insulin glargine"), "insulin", "insulin is background therapy")
expect_equal(class_from_names("lisinopril"), "other", "an unrelated name is not a study class")

expect_equal(ndc_digits("0006-0277-31"), "0006027731", "hyphens are removed")
expect_equal(ndc_digits("00006027731"), "00006027731", "an 11-digit code is unchanged")

parsed <- extract_historical_ndcs(list(
  historicalNdcConcept = list(
    historicalNdcTime = list(list(
      ndcTime = list(
        list(ndc = list("00006027731", "123")),
        list(ndc = "00071015523")
      )
    ))
  )
))
expect_equal(sort(parsed), c("00006027731", "00071015523"), "short codes are dropped and a bare string is kept")

concepts <- extract_concepts(list(
  drugGroup = list(
    conceptGroup = list(
      list(tty = "IN"),
      list(tty = "SCD", conceptProperties = list(
        list(rxcui = "1", name = "sitagliptin 100 MG"),
        list(rxcui = "2", name = "sitagliptin / metformin")
      ))
    )
  )
))
expect_equal(length(concepts), 2L, "empty concept groups are skipped")
expect_equal(concepts[[2]]$name, "sitagliptin / metformin", "the second concept name is kept")

finish_tests()
