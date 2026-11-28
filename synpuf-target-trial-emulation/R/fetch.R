# Download the public DE-SynPUF sample and the RxNav NDC crosswalk.
# Beneficiary-level files stay under data/ and are not committed.

sha256_file <- function(path) {
  line <- system2("sha256sum", path, stdout = TRUE)
  if (!length(line)) stop("sha256sum failed for ", path)
  sub(" .*", "", line[[1]])
}

fetch_zip <- function(url, dest) {
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(dest) || file.info(dest)$size <= 0) {
    message("Downloading ", url)
    tmp <- paste0(dest, ".partial")
    status <- utils::download.file(url, tmp, mode = "wb", quiet = TRUE, method = "libcurl")
    if (!identical(status, 0L)) stop("Download failed: ", url)
    if (!file.rename(tmp, dest)) stop("Could not store ", dest)
  } else {
    message("Using cached ", basename(dest))
  }
  list(
    url = url,
    sha256 = sha256_file(dest),
    bytes = unname(file.info(dest)$size)
  )
}

unzip_csv <- function(zip_path, csv_dir) {
  listing <- utils::unzip(zip_path, list = TRUE)
  names <- listing$Name[grepl("\\.csv$", listing$Name, ignore.case = TRUE)]
  if (length(names) < 1L) stop("No CSV in ", zip_path)
  utils::unzip(zip_path, files = names, exdir = csv_dir, junkpaths = TRUE)
  file.path(csv_dir, basename(names))
}

fetch_inputs <- function(root) {
  options(timeout = 600)
  raw_dir <- file.path(root, "data", "raw")
  csv_dir <- file.path(root, "data", "csv")
  rx_dir <- file.path(root, "data", "rxnav")
  dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(csv_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(rx_dir, recursive = TRUE, showWarnings = FALSE)
  stamp_path <- file.path(root, "data", "fetch-stamp.json")
  stamp <- if (file.exists(stamp_path)) {
    jsonlite::read_json(stamp_path, simplifyVector = FALSE)
  } else {
    list()
  }
  if (is.null(stamp$retrieved_on)) stamp$retrieved_on <- format(Sys.Date(), "%Y-%m-%d")

  files <- list()
  csv_paths <- list()
  for (spec in FILE_SPEC) {
    dest <- file.path(raw_dir, paste0(spec$key, ".zip"))
    info <- fetch_zip(spec$url, dest)
    info$key <- spec$key
    csv_paths[[spec$key]] <- unzip_csv(dest, csv_dir)
    files[[length(files) + 1L]] <- info
  }

  crosswalk_path <- file.path(rx_dir, "crosswalk.csv")
  if (!file.exists(crosswalk_path)) {
    if (is.null(stamp$rxnav_retrieved_on)) stamp$rxnav_retrieved_on <- format(Sys.Date(), "%Y-%m-%d")
    crosswalk <- build_crosswalk(rx_dir)
    utils::write.csv(crosswalk, crosswalk_path, row.names = FALSE)
  } else if (is.null(stamp$rxnav_retrieved_on)) {
    stamp$rxnav_retrieved_on <- format(as.Date(file.info(crosswalk_path)$mtime), "%Y-%m-%d")
  }
  crosswalk <- utils::read.csv(crosswalk_path, stringsAsFactors = FALSE, colClasses = c("character", "character"))
  stamp$files <- files
  jsonlite::write_json(stamp, stamp_path, auto_unbox = TRUE, pretty = TRUE)
  list(
    stamp = stamp,
    csv = csv_paths,
    crosswalk = crosswalk,
    crosswalk_sha256 = sha256_file(crosswalk_path)
  )
}
