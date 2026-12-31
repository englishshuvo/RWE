# Product classification for SDUD rows.
# Product Name in SDUD is often truncated to 10 characters, so generic
# buprenorphine appears as BUPRENORPH, Buprenorph, BUPREN/NAL, and similar.

normalize_name <- function(x) {
  toupper(trimws(as.character(x)))
}

ndc11 <- function(x) {
  digits <- gsub("[^0-9]", "", as.character(x))
  ifelse(nchar(digits) == 11, digits, NA_character_)
}

fda_ndc11 <- function(code) {
  code <- as.character(code)
  parts <- strsplit(code, "-", fixed = TRUE)
  vapply(parts, function(p) {
    if (length(p) != 3) return(NA_character_)
    lab <- p[[1]]
    prod <- p[[2]]
    pkg <- p[[3]]
    if (!nzchar(lab) || !nzchar(prod) || !nzchar(pkg)) return(NA_character_)
    # FDA segments are 4-4-2, 5-3-2, 5-4-1, or already 5-4-2.
    if (nchar(lab) == 4 && nchar(prod) == 4 && nchar(pkg) == 2) {
      lab <- paste0("0", lab)
    } else if (nchar(lab) == 5 && nchar(prod) == 3 && nchar(pkg) == 2) {
      prod <- paste0("0", prod)
    } else if (nchar(lab) == 5 && nchar(prod) == 4 && nchar(pkg) == 1) {
      pkg <- paste0("0", pkg)
    }
    out <- paste0(lab, prod, pkg)
    if (nchar(out) != 11) return(NA_character_)
    out
  }, character(1))
}

is_pain_name <- function(name) {
  nm <- normalize_name(name)
  grepl("BUTRANS|BELBUCA|BUPRENEX", nm)
}

is_oud_name <- function(name) {
  nm <- normalize_name(name)
  grepl("BUPREN|SUBOXONE|ZUBSOLV|BUNAVAIL|SUBLOCADE|BRIXADI|SUBUTEX|PROBUPHINE", nm) &
    !is_pain_name(nm)
}

name_formulation <- function(name) {
  nm <- normalize_name(name)
  ifelse(
    grepl("SUBLOCADE|BRIXADI", nm), "Long-acting injectable",
    ifelse(
      grepl("BUNAVAIL|SUBOXONE F|SUBOXONE S", nm), "Film",
      ifelse(
        grepl("ZUBSOLV|SUBUTEX", nm), "Tablet",
        ifelse(grepl("PROBUPHINE", nm), "Implant", "Unclassified oral")
      )
    )
  )
}

fda_formulation <- function(dosage_form, route, proprietary) {
  form <- toupper(paste(dosage_form, route, proprietary))
  ifelse(
    grepl("INJECT|SUBCUTANEOUS|SOLUTION", form) & grepl("SUBLOCADE|BRIXADI|SUBCUTANEOUS", form),
    "Long-acting injectable",
    ifelse(
      grepl("PATCH|TRANSDERMAL", form), "Pain patch",
      ifelse(
        grepl("FILM", form), "Film",
        ifelse(grepl("TABLET", form), "Tablet", "Other")
      )
    )
  )
}

read_fda_ndc_crosswalk <- function(ndc_dir) {
  product_path <- file.path(ndc_dir, "product.txt")
  package_path <- file.path(ndc_dir, "package.txt")
  if (!file.exists(product_path) || !file.exists(package_path)) {
    stop("FDA NDC product.txt or package.txt is missing.")
  }
  product <- utils::read.delim(
    product_path,
    sep = "\t",
    quote = "",
    stringsAsFactors = FALSE,
    fileEncoding = "latin1",
    colClasses = "character"
  )
  package <- utils::read.delim(
    package_path,
    sep = "\t",
    quote = "",
    stringsAsFactors = FALSE,
    fileEncoding = "latin1",
    colClasses = "character"
  )
  keep <- grepl(
    "BUPRENORPHINE|SUBOXONE|ZUBSOLV|BUNAVAIL|SUBLOCADE|BRIXADI|SUBUTEX|BUTRANS|BELBUCA|PROBUPHINE",
    toupper(paste(product$PROPRIETARYNAME, product$NONPROPRIETARYNAME, product$SUBSTANCENAME))
  )
  product <- product[keep, , drop = FALSE]
  merged <- merge(
    package[, c("PRODUCTID", "NDCPACKAGECODE")],
    product[, c(
      "PRODUCTID", "PROPRIETARYNAME", "NONPROPRIETARYNAME",
      "DOSAGEFORMNAME", "ROUTENAME", "SUBSTANCENAME"
    )],
    by = "PRODUCTID",
    all.x = FALSE,
    all.y = FALSE
  )
  merged$ndc11 <- fda_ndc11(merged$NDCPACKAGECODE)
  merged$ndc9 <- substr(merged$ndc11, 1, 9)
  merged$fda_form <- fda_formulation(merged$DOSAGEFORMNAME, merged$ROUTENAME, merged$PROPRIETARYNAME)
  merged <- merged[!is.na(merged$ndc11), , drop = FALSE]
  merged <- merged[!duplicated(merged$ndc11), , drop = FALSE]
  merged
}

read_openfda_crosswalk <- function(path) {
  if (!file.exists(path)) return(NULL)
  extra <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
  extra$ndc9 <- substr(extra$ndc11, 1, 9)
  extra
}

classify_sdud <- function(sdud, crosswalk) {
  sdud$product_name <- trimws(sdud$product_name)
  sdud$ndc11 <- ndc11(sdud$ndc)
  sdud$ndc9 <- substr(sdud$ndc11, 1, 9)
  sdud$pain_name <- is_pain_name(sdud$product_name)
  sdud$oud_name <- is_oud_name(sdud$product_name)
  idx <- match(sdud$ndc11, crosswalk$ndc11)
  # SDUD package codes often differ from the package codes still listed by FDA.
  # Fall back to the 9-digit product NDC, which carries the dosage form.
  miss <- is.na(idx)
  if ("ndc9" %in% names(crosswalk)) {
    prod_idx <- match(crosswalk$ndc9, crosswalk$ndc9)
    first_for_prod <- !duplicated(crosswalk$ndc9)
    prod_map <- crosswalk[first_for_prod, , drop = FALSE]
    idx9 <- match(sdud$ndc9, prod_map$ndc9)
    # Rebuild idx against the product-level table when the package is missing.
    if (any(miss & !is.na(idx9))) {
      # Store product-level fields directly for unmatched packages.
      sdud$fda_form_fallback <- prod_map$fda_form[idx9]
      sdud$fda_brand_fallback <- prod_map$PROPRIETARYNAME[idx9]
      sdud$fda_route_fallback <- prod_map$ROUTENAME[idx9]
    }
  }
  sdud$fda_form <- crosswalk$fda_form[idx]
  sdud$fda_brand <- crosswalk$PROPRIETARYNAME[idx]
  route <- crosswalk$ROUTENAME[idx]
  if ("fda_form_fallback" %in% names(sdud)) {
    fill <- is.na(sdud$fda_form) & !is.na(sdud$fda_form_fallback)
    sdud$fda_form[fill] <- sdud$fda_form_fallback[fill]
    sdud$fda_brand[fill] <- sdud$fda_brand_fallback[fill]
    route[fill] <- sdud$fda_route_fallback[fill]
  }
  sdud$fda_matched <- !is.na(sdud$fda_form) | !is.na(idx)
  # Pain products identified by truncated name or by an FDA pain form.
  pain_fda <- sdud$fda_form %in% c("Pain patch") |
    grepl("BELBUCA|BUTRANS|BUPRENEX", toupper(ifelse(is.na(sdud$fda_brand), "", sdud$fda_brand)))
  # Buprenex is an injection for pain. FDA route is intramuscular or intravenous.
  pain_route <- grepl("INTRAMUSCULAR|INTRAVENOUS", toupper(ifelse(is.na(route), "", route)))
  sdud$pain <- sdud$pain_name | pain_fda | pain_route
  sdud$oud <- (sdud$oud_name | sdud$fda_matched) & !sdud$pain
  form <- sdud$fda_form
  fallback <- name_formulation(sdud$product_name)
  form[is.na(form) | form %in% c("Other", "Pain patch")] <- fallback[is.na(form) | form %in% c("Other", "Pain patch")]
  form[form == "Pain patch"] <- "Unclassified oral"
  # Discontinued oral products, including Suboxone tablets withdrawn in 2013,
  # are often absent from the current FDA directory. Count those unmatched
  # oral OUD products as tablets unless the name already indicates film,
  # injection, or implant.
  oral_unclassified <- sdud$oud & (is.na(form) | form == "Unclassified oral")
  form[oral_unclassified] <- "Tablet"
  sdud$formulation <- form
  sdud
}
