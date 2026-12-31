# Download public source files into data/. Full SDUD files are streamed and
# filtered. Nothing in data/ is committed.

sha256_file <- function(path) {
  digest_ok <- requireNamespace("digest", quietly = TRUE)
  if (digest_ok) return(digest::digest(file = path, algo = "sha256"))
  # Fallback: sha256sum if digest is not installed.
  out <- system2("sha256sum", path, stdout = TRUE)
  sub(" .*", "", out[[1]])
}

download_if_missing <- function(url, dest) {
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(dest) && file.info(dest)$size > 0) {
    return(invisible(dest))
  }
  message("Downloading ", url)
  tmp <- paste0(dest, ".part")
  status <- tryCatch(
    {
      utils::download.file(url, tmp, mode = "wb", quiet = TRUE)
      0L
    },
    error = function(e) {
      message(conditionMessage(e))
      1L
    }
  )
  if (!identical(status, 0L) || !file.exists(tmp) || file.info(tmp)$size == 0) {
    if (file.exists(tmp)) unlink(tmp)
    stop("Download failed: ", url)
  }
  file.rename(tmp, dest)
  invisible(dest)
}

ensure_sdud_extracts <- function(root) {
  out_dir <- file.path(root, "data", "sdud")
  needed <- file.path(out_dir, sprintf("sdud-bup-%d.csv", YEAR_START:YEAR_END))
  if (all(file.exists(needed))) return(invisible(needed))
  py <- file.path(root, "R", "fetch_sdud.py")
  message("Streaming SDUD files and keeping buprenorphine-related rows.")
  status <- system2("python3", py)
  if (!identical(status, 0L)) stop("SDUD extract failed.")
  if (!all(file.exists(needed))) stop("SDUD extracts are incomplete.")
  invisible(needed)
}

ensure_sources <- function(root) {
  data_dir <- file.path(root, "data")
  denom <- file.path(data_dir, "denom")
  ndc_dir <- file.path(data_dir, "ndc")
  dir.create(denom, recursive = TRUE, showWarnings = FALSE)
  dir.create(ndc_dir, recursive = TRUE, showWarnings = FALSE)
  ensure_sdud_extracts(root)
  download_if_missing(MBES_URL, file.path(denom, "mbes-enrollment.csv"))
  download_if_missing(PI_URL, file.path(denom, "pi-enrollment.csv"))
  download_if_missing(CENSUS_2010_URL, file.path(denom, "nst-est2020-alldata.csv"))
  download_if_missing(CENSUS_2020_URL, file.path(denom, "NST-EST2025-ALLDATA.csv"))
  zip_path <- file.path(ndc_dir, "ndctext.zip")
  download_if_missing(NDC_URL, zip_path)
  if (!file.exists(file.path(ndc_dir, "product.txt"))) {
    utils::unzip(zip_path, exdir = ndc_dir)
  }
  invisible(TRUE)
}
