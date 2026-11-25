#!/usr/bin/env Rscript
# Clean the chip transactions, check the calendar, profile the 21 customer
# segments, test price per packet and measure the target segment's brand and
# pack-size affinity.
#
# Usage (from any folder):
#   Rscript scripts/run_analysis.R
#   Rscript scripts/run_analysis.R --data-dir data --out-dir outputs --fig-dir docs/images
#   Rscript scripts/run_analysis.R --no-figures
#
# Reads QVI_transaction_data.xlsx and QVI_purchase_behaviour.csv from --data-dir
# (run scripts/download_data.R first), writes the tables and results_summary.json
# to --out-dir and the five README figures to --fig-dir.

root <- local({
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  here <- if (length(arg)) dirname(normalizePath(sub("^--file=", "", arg[1]))) else "scripts"
  normalizePath(file.path(here, ".."))
})

usage <- "Usage: Rscript scripts/run_analysis.R [options]

  --data-dir DIR   folder with the two data files (default: data)
  --out-dir DIR    folder for the tables and results_summary.json (default: outputs)
  --fig-dir DIR    folder for the figures (default: docs/images)
  --no-figures     skip the figures (needs only data.table, readxl and jsonlite)
  -h, --help       show this message
"

source(file.path(root, "R", "cli.R"))
opts <- parse_cli(
  commandArgs(trailingOnly = TRUE),
  defaults = list(
    data_dir = file.path(root, "data"),
    out_dir = file.path(root, "outputs"),
    fig_dir = file.path(root, "docs", "images")
  ),
  flags = "no_figures"
)
if (opts$help) {
  cat(usage)
  quit(status = 0)
}

needed <- c("data.table", "readxl", "jsonlite")
if (!opts$no_figures) needed <- c(needed, "ggplot2", "patchwork", "ragg")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop("Install the missing packages first: install.packages(c(\"",
       paste(missing, collapse = "\", \""), "\"), repos = \"https://cloud.r-project.org\")",
       call. = FALSE)
}
suppressPackageStartupMessages(library(data.table))
for (f in c("helpers.R", "cleaning.R", "analysis.R", "theme.R", "figures.R", "pipeline.R")) {
  source(file.path(root, "R", f))
}

res <- run_analysis(opts$data_dir, opts$out_dir, opts$fig_dir, figures = !opts$no_figures)
s <- results_summary(res)

cl <- s$cleaning
cat(sprintf("Cleaning: removed %s salsa rows (%d products) and %d rows from card %s\n",
            comma(cl$salsa_rows_removed), cl$salsa_products_removed, cl$bulk_rows_removed,
            paste(unlist(cl$bulk_cards_removed), collapse = ", ")))
cat(sprintf("Kept %s transactions, %s of sales, %s customers\n",
            comma(cl$transactions), dollars(cl$sales), comma(cl$customers)))
cal <- s$calendar
cat(sprintf("Calendar: %d of %d days have transactions; none on %s; busiest %s (%d)\n",
            cal$days_with_transactions, cal$days_in_period,
            paste(unlist(cal$days_without_transactions), collapse = ", "),
            cal$busiest_day, cal$busiest_day_transactions))
for (seg in s$segments$top) {
  cat(sprintf("Segment: %-36s %s (%s)\n", seg$segment, dollars(seg$sales), pct(seg$share)))
}
pt_tx <- s$price_per_packet$per_transaction
pt_cu <- s$price_per_packet$per_customer
cat(sprintf("Price per packet: per transaction %s vs %s (t = %.1f); per customer %s vs %s (t = %.1f)\n",
            dollars(pt_tx$mean_mainstream, 2), dollars(pt_tx$mean_budget_and_premium, 2), pt_tx$t,
            dollars(pt_cu$mean_mainstream, 2), dollars(pt_cu$mean_budget_and_premium, 2), pt_cu$t))
fmt_aff <- function(x, key, unit = "") sprintf("%s%s %s", x[[key]], unit, signed_pct(x$difference))
aff <- s$affinity
cat("Affinity, leading brands:", paste(vapply(aff$brands_leading, fmt_aff, "", key = "brand"), collapse = ", "),
    "| least:", fmt_aff(aff$brands_least[[1]], "brand"),
    "| leading packs:", paste(vapply(aff$pack_sizes_leading, fmt_aff, "", key = "pack_size", unit = "g"),
                              collapse = ", "), "\n")
cat("Wrote tables to", opts$out_dir, if (!opts$no_figures) paste("and figures to", opts$fig_dir), "\n")
