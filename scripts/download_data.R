#!/usr/bin/env Rscript
# Download the two Quantium files from Forage's CDN and check their SHA-256
# checksums. The data belongs to Quantium and Forage and is not redistributed
# here, so this script fetches it into data/ (which git ignores).
#
# Usage (from any folder):
#   Rscript scripts/download_data.R              # fetch what is missing, then verify
#   Rscript scripts/download_data.R --check      # verify the files already there
#   Rscript scripts/download_data.R --force      # fetch both files again
#   Rscript scripts/download_data.R --data-dir PATH

root <- local({
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  here <- if (length(arg)) dirname(normalizePath(sub("^--file=", "", arg[1]))) else "scripts"
  normalizePath(file.path(here, ".."))
})

usage <- "Usage: Rscript scripts/download_data.R [options]

  --data-dir DIR   where to put the files (default: data)
  --check          only verify the files already downloaded
  --force          download again even if a verified copy exists
  -h, --help       show this message
"

BASE_URL <- "https://cdn.theforage.com/vinternships/companyassets/32A6DqtsbF7LbKdcq/"
FILES <- data.frame(
  name = c("QVI_transaction_data.xlsx", "QVI_purchase_behaviour.csv"),
  sha256 = c(
    "8542b10cb507a7c355f167f94f9d4a15dd516c5c2e87761c4fb490a557b01b5f",
    "55a73ebd5e4c08da7607184143efe9990cc1db00bbde5c260cbaab88a7ea4e44"
  ),
  bytes = c(11979155, 2452463),
  stringsAsFactors = FALSE
)

source(file.path(root, "R", "cli.R"))
opts <- parse_cli(
  commandArgs(trailingOnly = TRUE),
  defaults = list(data_dir = file.path(root, "data")),
  flags = c("check", "force")
)
if (opts$help) {
  cat(usage)
  quit(status = 0)
}

sha256_file <- function(path) {
  if (exists("sha256sum", envir = asNamespace("tools"), inherits = FALSE)) {
    return(unname(tools::sha256sum(path)))
  }
  if (requireNamespace("digest", quietly = TRUE)) {
    return(digest::digest(file = path, algo = "sha256"))
  }
  if (requireNamespace("openssl", quietly = TRUE)) {
    con <- file(path, "rb")
    on.exit(close(con))
    return(as.character(openssl::sha256(con)))
  }
  NA_character_
}

# TRUE when the file matches its checksum, or only its size when no SHA-256
# implementation is available; the "check" attribute says which.
verified <- function(path, expected, bytes) {
  if (!file.exists(path)) return(FALSE)
  got <- sha256_file(path)
  if (is.na(got)) {
    return(structure(file.info(path)$size == bytes, check = "size"))
  }
  structure(identical(got, expected), check = "sha256")
}

if (!opts$check) dir.create(opts$data_dir, recursive = TRUE, showWarnings = FALSE)
options(timeout = max(300, getOption("timeout")))
ok <- TRUE
for (i in seq_len(nrow(FILES))) {
  f <- FILES[i, ]
  path <- file.path(opts$data_dir, f$name)
  if (!opts$check && (opts$force || !verified(path, f$sha256, f$bytes))) {
    cat("Downloading", f$name, "\n")
    part <- paste0(path, ".part")
    status <- tryCatch(
      utils::download.file(paste0(BASE_URL, f$name), part, mode = "wb", quiet = TRUE),
      error = function(e) {
        message("  ", conditionMessage(e))
        1
      }
    )
    if (status == 0) file.rename(part, path) else unlink(part)
  }
  v <- verified(path, f$sha256, f$bytes)
  good <- isTRUE(as.vector(v)) && file.info(path)$size == f$bytes
  result <- if (!good) {
    "MISSING OR CHANGED"
  } else if (identical(attr(v, "check"), "size")) {
    "ok (size matches; SHA-256 not checked: needs R 4.5, digest or openssl)"
  } else {
    "ok (SHA-256 matches)"
  }
  cat(sprintf("%-28s %s\n", f$name, result))
  ok <- ok && good
}
if (!ok) {
  message("At least one file is missing or differs from the version this analysis used.")
  quit(status = 1)
}
