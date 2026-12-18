#' Names of the datasets in a trial data list
#' @export
trial_datasets <- c("demographics", "enrollment", "visits", "labs",
                    "adverse_events", "irt", "safety_db")

#' Path to the bundled example raw data
#'
#' The package ships one simulated trial (`simulate_trial(seed = 2024)`)
#' as CSV files, the way an EDC export would arrive.
#'
#' @return Path to the directory holding the example CSV files.
#' @examples
#' list.files(example_data_dir())
#' @export
example_data_dir <- function() {
  system.file("extdata", "raw", package = "trialdm", mustWork = TRUE)
}

#' Import raw trial data from CSV files
#'
#' Reads one CSV per dataset. Every column is read as character and no
#' value is converted to `NA`, so that the raw content (including codes
#' such as `"UNK"` or `"ND"`) reaches the cleaning step untouched.
#'
#' @param dir Directory containing `<dataset>.csv` files.
#' @param datasets Datasets to read; files that do not exist are skipped
#'   with a warning.
#' @return Named list of tibbles.
#' @examples
#' raw <- read_trial_data(example_data_dir())
#' sapply(raw, nrow)
#' @export
read_trial_data <- function(dir, datasets = trial_datasets) {
  if (!dir.exists(dir)) stop("Directory not found: ", dir, call. = FALSE)
  out <- list()
  for (ds in datasets) {
    path <- file.path(dir, paste0(ds, ".csv"))
    if (!file.exists(path)) {
      warning("Missing file skipped: ", path, call. = FALSE)
      next
    }
    df <- utils::read.csv(path, colClasses = "character", na.strings = character(0),
                          check.names = FALSE, strip.white = FALSE,
                          encoding = "UTF-8")
    out[[ds]] <- tibble::as_tibble(df)
  }
  out
}

#' Export trial data to CSV files
#'
#' Writes each data frame in a named list to `<dir>/<name>.csv`. Dates are
#' written in ISO 8601 format and `NA` as an empty field.
#'
#' @param data Named list of data frames.
#' @param dir Output directory; created if needed.
#' @return The file paths written, invisibly.
#' @export
write_trial_data <- function(data, dir) {
  if (is.null(names(data)) || any(names(data) == ""))
    stop("`data` must be a named list.", call. = FALSE)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  paths <- character()
  for (nm in names(data)) {
    df <- as.data.frame(data[[nm]])
    for (col in names(df)) {
      if (inherits(df[[col]], "Date")) df[[col]] <- format(df[[col]], "%Y-%m-%d")
    }
    path <- file.path(dir, paste0(nm, ".csv"))
    utils::write.csv(df, path, row.names = FALSE, na = "")
    paths <- c(paths, path)
  }
  invisible(paths)
}

#' Run the full monitoring pipeline
#'
#' Import, clean, integrate, check, reconcile and summarise in one call.
#' This is the reusable ETL entry point used by the dashboard and by the
#' `data-raw/` scripts.
#'
#' @param input Either a directory of raw CSV files or a named list of raw
#'   data frames (as from [simulate_trial()]).
#' @param as_of Data cut-off date used for overdue visits and future-date
#'   checks.
#' @param output_dir Optional directory. When given, the cleaned datasets,
#'   integrated tables, query listing, reconciliation listings and site
#'   metrics are written there as CSV files.
#' @return A list with elements `raw`, `clean`, `integrated`, `queries`,
#'   `reconciliation`, `overdue` and `sites`.
#' @examples
#' res <- run_pipeline(example_data_dir(), as_of = "2025-06-30")
#' head(res$sites)
#' @export
run_pipeline <- function(input, as_of = Sys.Date(), output_dir = NULL) {
  as_of <- as.Date(as_of)
  raw <- if (is.character(input)) read_trial_data(input) else input
  clean <- clean_trial(raw)
  integrated <- integrate_trial(clean)
  queries <- run_edit_checks(clean, as_of = as_of)
  recon <- list(
    enrollment = reconcile_enrollment(integrated$enrollment, integrated$irt),
    sae = reconcile_sae(integrated$adverse_events, integrated$safety_db)
  )
  overdue <- overdue_visits(integrated, as_of = as_of)
  sites <- site_summary(integrated, queries, as_of = as_of, overdue = overdue)

  res <- list(raw = raw, clean = clean, integrated = integrated,
              queries = queries, reconciliation = recon,
              overdue = overdue, sites = sites, as_of = as_of)
  if (!is.null(output_dir)) {
    write_trial_data(clean[setdiff(names(clean), character())],
                     file.path(output_dir, "clean"))
    write_trial_data(list(patients = integrated$patients,
                          visit_level = integrated$visit_level),
                     file.path(output_dir, "integrated"))
    write_trial_data(list(queries = queries,
                          recon_enrollment = recon$enrollment,
                          recon_sae = recon$sae,
                          overdue_visits = overdue,
                          site_metrics = sites),
                     file.path(output_dir, "monitoring"))
  }
  res
}
