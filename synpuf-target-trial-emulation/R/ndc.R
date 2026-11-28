# Map a product name, or several names for one NDC, to a drug class.
# Exposure classes are dpp4 and su. A thiazolidinedione combination is not exposure.

class_from_names <- function(names) {
  text <- tolower(paste(names, collapse = " "))
  has <- function(token) grepl(token, text, fixed = TRUE)
  dpp4 <- has("sitagliptin") || has("saxagliptin")
  su <- has("glimepiride") || has("glipizide") || has("glyburide") || has("glibenclamide")
  tzd <- has("pioglitazone") || has("rosiglitazone")
  insulin <- has("insulin")
  metformin <- has("metformin")
  if (dpp4 && !tzd) return("dpp4")
  if (su && !tzd && !dpp4) return("su")
  if (tzd && su) return("tzd_su")
  if (tzd && !dpp4) return("tzd")
  if (insulin && !dpp4 && !su && !tzd) return("insulin")
  if (metformin && !dpp4 && !su && !tzd && !insulin) return("metformin")
  "other"
}

ndc_digits <- function(x) {
  gsub("[^0-9]", "", as.character(x))
}

# Historical NDC JSON from RxNav, with simplifyVector left off.
extract_historical_ndcs <- function(obj) {
  times <- obj$historicalNdcConcept$historicalNdcTime
  if (is.null(times)) return(character())
  out <- character()
  for (block in times) {
    slots <- block$ndcTime
    if (is.null(slots)) next
    for (slot in slots) {
      ndc <- slot$ndc
      if (is.null(ndc)) next
      out <- c(out, as.character(unlist(ndc, use.names = FALSE)))
    }
  }
  digits <- ndc_digits(out)
  unique(digits[nchar(digits) == 11L])
}

# drugs.json concept list, with simplifyVector left off.
extract_concepts <- function(obj) {
  groups <- obj$drugGroup$conceptGroup
  if (is.null(groups)) return(list())
  rows <- list()
  for (g in groups) {
    props <- g$conceptProperties
    if (is.null(props)) next
    if (!is.null(props$rxcui)) props <- list(props)
    for (p in props) {
      if (is.null(p$rxcui) || is.null(p$name)) next
      rows[[length(rows) + 1L]] <- list(rxcui = as.character(p$rxcui), name = as.character(p$name))
    }
  }
  rows
}

read_json_cached <- function(url, dest) {
  if (!file.exists(dest)) {
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(dest, ".partial")
    status <- utils::download.file(url, tmp, mode = "wb", quiet = TRUE, method = "libcurl")
    if (!identical(status, 0L)) stop("Download failed: ", url)
    if (!file.rename(tmp, dest)) stop("Could not store ", dest)
  }
  jsonlite::read_json(dest, simplifyVector = FALSE)
}

# One row per 11-digit NDC that falls in a class this study uses.
build_crosswalk <- function(cache_dir) {
  concept_names <- list()
  for (ingredient in INGREDIENTS) {
    slug <- gsub("[^a-z0-9]+", "-", tolower(ingredient))
    dest <- file.path(cache_dir, paste0("drugs_", slug, ".json"))
    url <- paste0(RXNAV_DRUGS, utils::URLencode(ingredient, reserved = TRUE))
    message("RxNav concepts: ", ingredient)
    obj <- read_json_cached(url, dest)
    for (concept in extract_concepts(obj)) {
      concept_names[[concept$rxcui]] <- c(concept_names[[concept$rxcui]], concept$name)
    }
  }
  ndc_names <- new.env(parent = emptyenv())
  rxcuis <- names(concept_names)
  for (i in seq_along(rxcuis)) {
    rxcui <- rxcuis[[i]]
    dest <- file.path(cache_dir, paste0("ndc_", rxcui, ".json"))
    url <- sprintf(RXNAV_NDC, rxcui)
    cached <- file.exists(dest)
    if (!cached && (i %% 25L == 1L)) {
      message("RxNav NDCs: ", i, " of ", length(rxcuis))
    }
    obj <- read_json_cached(url, dest)
    if (!cached) Sys.sleep(0.05)
    for (ndc in extract_historical_ndcs(obj)) {
      prev <- ndc_names[[ndc]]
      ndc_names[[ndc]] <- unique(c(prev, concept_names[[rxcui]]))
    }
  }
  ndcs <- ls(ndc_names, all.names = TRUE)
  if (!length(ndcs)) stop("RxNav returned no NDCs.")
  class <- vapply(ndcs, function(ndc) class_from_names(ndc_names[[ndc]]), character(1))
  keep <- class %in% c("dpp4", "su", "tzd", "tzd_su", "metformin", "insulin")
  data.frame(
    ndc = ndcs[keep],
    class = class[keep],
    stringsAsFactors = FALSE
  )
}
