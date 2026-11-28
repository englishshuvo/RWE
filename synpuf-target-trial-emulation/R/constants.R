# Locked design choices for the DE-SynPUF target trial emulation.
# The file is synthetic. Nothing in this study is a clinical estimate.

MIN_CELL <- 11L
SAMPLE_ID <- 2L

INDEX_START <- as.Date("2009-01-01")
INDEX_END <- as.Date("2010-12-30")
ADMIN_END <- as.Date("2010-12-31")
YEAR_2009_END <- as.Date("2009-12-31")

WASHOUT_PRIMARY <- 180L
WASHOUT_LONG <- 365L
GRACE_DAYS <- 30L
DAYS_SUPPLY_CAP <- 90L
DAYS_SUPPLY_DEFAULT <- 30L

CALIPER_SD <- 0.2
WEIGHT_PROBS <- c(0.01, 0.99)
TRIM_TREATED_QUANTILE <- 0.05
TRIM_CONTROL_QUANTILE <- 0.95
MATCH_SEED <- 20261128L
KM_TIMES <- c(180L, 365L)
KM_BY <- 15L
Z_95 <- 1.96

HF_PREFIX <- "428"
HIP_PREFIX <- "820"

CMS_LANDING <- "https://www.cms.gov/data-research/statistics-trends-and-reports/medicare-claims-synthetic-public-use-files/cms-2008-2010-data-entrepreneurs-synthetic-public-use-file-de-synpuf"
CMS_SAMPLE_PAGE <- "https://www.cms.gov/data-research/statistics-trends-and-reports/medicare-claims-synthetic-public-use-files/cms-2008-2010-data-entrepreneurs-synthetic-public-use-file-de-synpuf/de10-sample-2"
CMS_CODEBOOK <- "https://www.cms.gov/files/document/de-10-codebook.pdf-0"
CMS_USERS_GUIDE <- "https://www.cms.gov/research-statistics-data-and-systems/downloadable-public-use-files/synpufs/downloads/synpuf_dug.pdf"
RXNAV_DRUGS <- "https://rxnav.nlm.nih.gov/REST/drugs.json?name="
RXNAV_NDC <- "https://rxnav.nlm.nih.gov/REST/rxcui/%s/allhistoricalndcs.json"

# Sample 1 is not used. On 28 November 2026 the Sample 1 download page
# pointed the 2010 beneficiary summary at de1_0_2010_beneficiary_summary_file_sample_20.zip,
# and the conventional Sample 1 2010 URL returned HTTP 404.
SAMPLE1_2010_PAGE_HREF <- "https://www.cms.gov/research-statistics-data-and-systems/statistics-trends-and-reports/synpufs/downloads/de1_0_2010_beneficiary_summary_file_sample_20.zip"

FILE_SPEC <- list(
  list(
    key = "bene2008",
    url = "https://www.cms.gov/research-statistics-data-and-systems/downloadable-public-use-files/synpufs/downloads/de1_0_2008_beneficiary_summary_file_sample_2.zip"
  ),
  list(
    key = "bene2009",
    url = "https://www.cms.gov/research-statistics-data-and-systems/downloadable-public-use-files/synpufs/downloads/de1_0_2009_beneficiary_summary_file_sample_2.zip"
  ),
  list(
    key = "bene2010",
    url = "https://www.cms.gov/research-statistics-data-and-systems/downloadable-public-use-files/synpufs/downloads/de1_0_2010_beneficiary_summary_file_sample_2.zip"
  ),
  list(
    key = "inpatient",
    url = "https://www.cms.gov/research-statistics-data-and-systems/downloadable-public-use-files/synpufs/downloads/de1_0_2008_to_2010_inpatient_claims_sample_2.zip"
  ),
  list(
    key = "pde",
    url = "https://downloads.cms.gov/files/DE1_0_2008_to_2010_Prescription_Drug_Events_Sample_2.zip"
  )
)

INGREDIENTS <- c(
  "sitagliptin", "saxagliptin",
  "glimepiride", "glipizide", "glyburide",
  "pioglitazone", "rosiglitazone",
  "metformin",
  "insulin", "insulin glargine", "insulin lispro", "insulin aspart",
  "insulin detemir", "insulin glulisine", "insulin isophane"
)

CCW_COVARS <- c(
  "chf", "ckd", "cancer", "copd", "depression",
  "ihd", "osteoporosis", "ra_oa", "stroke", "alzheimer"
)

UTIL_COVARS <- c(
  "female", "white", "esrd",
  "base_hosp", "base_hf", "base_metformin", "base_tzd", "base_insulin"
)

COVAR_LABELS <- c(
  age = "Age at index",
  female = "Female",
  white = "White race",
  esrd = "End-stage renal disease",
  chf = "Heart failure flag, prior year",
  ckd = "Chronic kidney disease flag, prior year",
  cancer = "Cancer flag, prior year",
  copd = "COPD flag, prior year",
  depression = "Depression flag, prior year",
  ihd = "Ischemic heart disease flag, prior year",
  osteoporosis = "Osteoporosis flag, prior year",
  ra_oa = "RA or osteoarthritis flag, prior year",
  stroke = "Stroke or TIA flag, prior year",
  alzheimer = "Alzheimer flag, prior year",
  base_hosp = "Inpatient stay in the baseline window",
  base_hf = "Heart failure on an inpatient claim in the baseline window",
  base_metformin = "Metformin fill in the baseline window",
  base_tzd = "Thiazolidinedione fill in the baseline window",
  base_insulin = "Insulin fill in the baseline window"
)

COL <- list(
  ink = "#1c1917",
  muted = "#57534e",
  faint = "#e7e5e4",
  paper = "#ffffff",
  navy = "#0F4C5C",
  copper = "#C2410C",
  crimson = "#9F1239",
  tile = "#F4F1EC"
)
