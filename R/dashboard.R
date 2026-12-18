#' Launch the monitoring dashboard
#'
#' Opens the interactive Shiny dashboard bundled with the package. By
#' default it runs the pipeline on the bundled example data.
#'
#' @param data_dir Directory of raw CSV files; defaults to
#'   [example_data_dir()].
#' @param as_of Data cut-off date.
#' @param ... Passed to [shiny::runApp()].
#' @return Called for its side effect.
#' @export
run_dashboard <- function(data_dir = example_data_dir(), as_of = "2025-06-30", ...) {
  for (p in c("shiny", "bslib", "DT", "ggplot2", "plotly")) {
    if (!requireNamespace(p, quietly = TRUE))
      stop("Package '", p, "' is required for the dashboard.", call. = FALSE)
  }
  app_dir <- system.file("app", package = "trialdm", mustWork = TRUE)
  options(trialdm.data_dir = data_dir, trialdm.as_of = as.Date(as_of))
  shiny::runApp(app_dir, ...)
}
