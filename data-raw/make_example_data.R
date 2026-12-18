# Regenerates the bundled example raw data in inst/extdata/raw/.
# Run from the package root:  Rscript data-raw/make_example_data.R
devtools::load_all(quiet = TRUE)
raw <- simulate_trial(n_patients = 240, seed = 2024,
                      study_start = as.Date("2024-01-15"),
                      as_of = as.Date("2025-06-30"))
write_trial_data(raw, "inst/extdata/raw")
write_trial_data(list(injected_issues = attr(raw, "issue_log")), "inst/extdata")
message("Wrote ", length(raw), " raw datasets and the injected-issue log.")
