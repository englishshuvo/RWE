# Locked choices for the Medicaid buprenorphine and expansion study.
# Public CMS State Drug Utilization Data, CMS enrollment files, and Census
# population estimates. No person-level records.

YEAR_START <- 2010L
YEAR_END <- 2025L
MIN_CELL <- 11L

SDUD_URLS <- c(
  "2010" = "https://download.medicaid.gov/data/StateDrugUtilizationData-2010.csv",
  "2011" = "https://download.medicaid.gov/data/StateDrugUtilizationData-2011.csv",
  "2012" = "https://download.medicaid.gov/data/StateDrugUtilizationData-2012.csv",
  "2013" = "https://download.medicaid.gov/data/StateDrugUtilizationData-2013.csv",
  "2014" = "https://download.medicaid.gov/data/StateDrugUtilizationData-2014.csv",
  "2015" = "https://download.medicaid.gov/data/StateDrugUtilizationData-2015.csv",
  "2016" = "https://download.medicaid.gov/data/StateDrugUtilizationData-2016.csv",
  "2017" = "https://download.medicaid.gov/data/StateDrugUtilizationData-2017.csv",
  "2018" = "https://download.medicaid.gov/data/StateDrugUtilizationData-2018.csv",
  "2019" = "https://download.medicaid.gov/data/StateDrugUtilizationData-2019.csv",
  "2020" = "https://download.medicaid.gov/data/sdud2020_updatedJuly2026.csv",
  "2021" = "https://download.medicaid.gov/data/sdud2021_updated11242026.csv",
  "2022" = "https://download.medicaid.gov/data/sdud2022_updated11242026.csv",
  "2023" = "https://download.medicaid.gov/data/sdud2023_updated11242026.csv",
  "2024" = "https://download.medicaid.gov/data/sdud2024_updated11242026.csv",
  "2025" = "https://download.medicaid.gov/data/sdud2025_updated11242026.csv"
)

MBES_URL <- "https://download.medicaid.gov/data/medicaid-enrollment-new-adult-group-02052026.csv"
PI_URL <- "https://download.medicaid.gov/data/pi-dataset-december-2026-release.csv"
CENSUS_2010_URL <- "https://www2.census.gov/programs-surveys/popest/datasets/2010-2020/state/totals/nst-est2020-alldata.csv"
CENSUS_2020_URL <- "https://www2.census.gov/programs-surveys/popest/datasets/2020-2025/state/totals/NST-EST2025-ALLDATA.csv"
NDC_URL <- "https://www.accessdata.fda.gov/cder/ndctext.zip"
KFF_EXPANSION_URL <- "https://www.kff.org/affordable-care-act/state-indicator/state-activity-around-expanding-medicaid-under-the-affordable-care-act/"
MEDICAID_GOV_EXPANSION_URL <- "https://www.medicaid.gov/medicaid/program-information/medicaid-and-chip-enrollment-data/report-highlights/index.html"
SDUD_FAQ_URL <- "https://www.medicaid.gov/medicaid/prescription-drugs/state-drug-utilization-data/state-drug-utilization-data-faq/index.html"

# ACA Medicaid expansion implementation dates from the KFF table dated
# November 2026. Early partial expansions in 2010 and 2011 are recorded
# separately and are not the primary treatment dates.
# First treated quarter is the quarter that contains the implementation date.
EXPANSION <- data.frame(
  state = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  expansion_date = as.Date(c(
    NA, "2015-09-01", "2014-01-01", "2014-01-01", "2014-01-01", "2014-01-01",
    "2014-01-01", "2014-01-01", "2014-01-01", NA, NA, "2014-01-01", "2020-01-01",
    "2014-01-01", "2015-02-01", "2014-01-01", NA, "2014-01-01", "2016-07-01",
    "2019-01-10", "2014-01-01", "2014-01-01", "2014-04-01", "2014-01-01", NA,
    "2021-10-01", "2016-01-01", "2020-10-01", "2014-01-01", "2014-08-15",
    "2014-01-01", "2014-01-01", "2014-01-01", "2023-12-01", "2014-01-01",
    "2014-01-01", "2021-07-01", "2014-01-01", "2015-01-01", "2014-01-01", NA,
    "2023-07-01", NA, NA, "2020-01-01", "2014-01-01", "2019-01-01", "2014-01-01",
    "2014-01-01", NA, NA
  )),
  early_expansion_date = as.Date(c(
    NA, NA, NA, NA, "2011-07-01", NA, "2010-04-01", NA, "2010-07-01", NA, NA,
    NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, "2011-03-01", NA, NA, NA,
    NA, NA, NA, "2011-04-14", NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA,
    NA, NA, NA, NA, "2011-01-03", NA, NA, NA
  )),
  stringsAsFactors = FALSE
)

NEVER_EXPANDED <- c("AL", "FL", "GA", "KS", "MS", "SC", "TN", "TX", "WI", "WY")
EARLY_EXPANDERS <- c("CA", "CT", "DC", "MN", "NJ", "WA")

STATE_NAMES <- c(
  AL = "Alabama", AK = "Alaska", AZ = "Arizona", AR = "Arkansas", CA = "California",
  CO = "Colorado", CT = "Connecticut", DE = "Delaware", DC = "District of Columbia",
  FL = "Florida", GA = "Georgia", HI = "Hawaii", ID = "Idaho", IL = "Illinois",
  IN = "Indiana", IA = "Iowa", KS = "Kansas", KY = "Kentucky", LA = "Louisiana",
  ME = "Maine", MD = "Maryland", MA = "Massachusetts", MI = "Michigan",
  MN = "Minnesota", MS = "Mississippi", MO = "Missouri", MT = "Montana",
  NE = "Nebraska", NV = "Nevada", NH = "New Hampshire", NJ = "New Jersey",
  NM = "New Mexico", NY = "New York", NC = "North Carolina", ND = "North Dakota",
  OH = "Ohio", OK = "Oklahoma", OR = "Oregon", PA = "Pennsylvania",
  RI = "Rhode Island", SC = "South Carolina", SD = "South Dakota", TN = "Tennessee",
  TX = "Texas", UT = "Utah", VT = "Vermont", VA = "Virginia", WA = "Washington",
  WV = "West Virginia", WI = "Wisconsin", WY = "Wyoming"
)

# Okabe-Ito colors. Safe for common forms of color vision deficiency.
COL <- list(
  ink = "#1c1917",
  muted = "#57534e",
  faint = "#e7e5e4",
  paper = "#ffffff",
  blue = "#0072B2",
  vermillion = "#D55E00",
  green = "#009E73",
  orange = "#E69F00",
  purple = "#CC79A7",
  sky = "#56B4E9",
  navy = "#0F4C5C",
  tile = "#F4F1EC"
)

quarter_index <- function(year, quarter) {
  (as.integer(year) - YEAR_START) * 4L + as.integer(quarter)
}

index_to_year_quarter <- function(t) {
  t <- as.integer(t)
  year <- YEAR_START + (t - 1L) %/% 4L
  quarter <- ((t - 1L) %% 4L) + 1L
  data.frame(year = year, quarter = quarter)
}

expansion_table <- function() {
  tab <- EXPANSION
  tab$state_name <- unname(STATE_NAMES[tab$state])
  tab$never_expanded <- tab$state %in% NEVER_EXPANDED
  tab$early_expander <- tab$state %in% EARLY_EXPANDERS
  tab$expansion_year <- as.integer(format(tab$expansion_date, "%Y"))
  tab$expansion_quarter <- as.integer(ceiling(as.integer(format(tab$expansion_date, "%m")) / 3))
  tab$g <- ifelse(
    tab$never_expanded,
    0L,
    quarter_index(tab$expansion_year, tab$expansion_quarter)
  )
  tab
}
