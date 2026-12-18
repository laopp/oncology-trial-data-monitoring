#!/usr/bin/env Rscript
# Command-line entry point for the trialdm ETL / monitoring pipeline.
#
# Usage:
#   Rscript inst/scripts/run_pipeline.R [--input DIR] [--output DIR] [--as-of YYYY-MM-DD]
#
# --input   Directory of raw CSV exports (default: bundled example data)
# --output  Directory for cleaned data and monitoring outputs (default: output)
# --as-of   Data cut-off date (default: 2025-06-30, the example data cut-off)
#
# Exit status is 0 on success and 1 on error, so the script can be scheduled
# or chained in a batch job.

suppressPackageStartupMessages(library(trialdm))

args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(flag, default) {
  i <- match(flag, args)
  if (is.na(i) || i == length(args)) default else args[i + 1]
}
if (any(args %in% c("-h", "--help"))) {
  cat("Usage: Rscript run_pipeline.R [--input DIR] [--output DIR] [--as-of YYYY-MM-DD]\n")
  quit(status = 0)
}
input <- get_arg("--input", example_data_dir())
output <- get_arg("--output", "output")
as_of <- as.Date(get_arg("--as-of", "2025-06-30"))

status <- tryCatch({
  message("Reading raw data from: ", input)
  res <- run_pipeline(input, as_of = as_of, output_dir = output)
  message(sprintf("Data cut-off:        %s", format(as_of)))
  message(sprintf("Patients screened:   %d", nrow(res$integrated$enrollment)))
  message(sprintf("Queries raised:      %d", nrow(res$queries)))
  message(sprintf("Overdue visits:      %d", nrow(res$overdue)))
  message(sprintf("Recon discrepancies: %d (IRT) / %d (SAE)",
                  sum(res$reconciliation$enrollment$status != "Match"),
                  sum(res$reconciliation$sae$status != "Match")))
  message("Site risk flags:")
  print(as.data.frame(res$sites[, c("site_id", "randomized", "pct_missing",
                                    "pct_overdue", "queries_per_100_records",
                                    "risk_flag")]), row.names = FALSE)
  message("Outputs written to: ", normalizePath(output))
  0L
}, error = function(e) {
  message("Pipeline failed: ", conditionMessage(e))
  1L
})
quit(status = status)
