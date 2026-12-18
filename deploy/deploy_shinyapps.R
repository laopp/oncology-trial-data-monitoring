# Deploy the trialdm dashboard to shinyapps.io (Posit's hosted Shiny service).
#
# One-time setup on your computer:
#   1. Create a free account at https://www.shinyapps.io
#   2. In shinyapps.io go to Account > Tokens > Show, click "Show secret",
#      copy the rsconnect::setAccountInfo(...) line and run it once in R.
#      (Never commit that token to Git.)
#
# Then, from the repository root:
#   Rscript deploy/deploy_shinyapps.R
#
# How it works: the package is installed from GitHub, so rsconnect records it
# as a GitHub package and shinyapps.io installs the same version on the
# server. The app bundled in inst/app/ is then deployed.

# Rscript does not read a CRAN mirror from RStudio, so set one explicitly.
repos <- getOption("repos")
if (!"CRAN" %in% names(repos) || repos[["CRAN"]] %in% c("", "@CRAN@")) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}

for (p in c("remotes", "rsconnect", "shiny", "bslib", "DT", "ggplot2", "plotly")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
remotes::install_github("laopp/oncology-trial-data-monitoring", upgrade = "never", force = TRUE)

if (nrow(rsconnect::accounts(server = "shinyapps.io")) == 0) {
  stop("No shinyapps.io account configured. Run the rsconnect::setAccountInfo() ",
       "line from shinyapps.io > Account > Tokens first.", call. = FALSE)
}

app_dir <- system.file("app", package = "trialdm", mustWork = TRUE)
rsconnect::deployApp(
  appDir = app_dir,
  appName = "oncology-trial-data-monitoring",
  appTitle = "Oncology Trial Data Monitoring (synthetic data)",
  forceUpdate = TRUE,
  launch.browser = TRUE
)
