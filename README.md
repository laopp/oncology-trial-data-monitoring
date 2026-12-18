# Oncology Trial Data Monitoring in R

**An end-to-end clinical data monitoring workflow for a mock oncology trial: ETL, cleaning, edit checks, reconciliation, site monitoring and a Shiny dashboard.**

The code is packaged as the R package **`trialdm`** (trial data monitoring). `trialdm` is an R package and Shiny dashboard that takes messy, multi-source
clinical trial data through the full data-monitoring workflow: import, cleaning,
integration, edit checks, cross-source reconciliation, site-level monitoring and
visual review. It runs on a **fully synthetic** two-arm NSCLC study (240 screened
patients, 8 sites in 6 countries), so there are no patient privacy concerns.

![Dashboard overview](man/figures/overview.png)

**Links**

- **Live dashboard:** [laoppwuz.shinyapps.io/oncology-trial-data-monitoring](https://laoppwuz.shinyapps.io/oncology-trial-data-monitoring/) (hosted on shinyapps.io; the first load can take ~30 s while the app wakes up)
- **Step-by-step guide to rebuilding this project:** [docs/guide.html](docs/guide.html) ([view rendered](https://htmlpreview.github.io/?https://github.com/laopp/oncology-trial-data-monitoring/blob/main/docs/guide.html))

## Why this project

Clinical data scientists in therapeutic trials spend much of their time making sure
data from sites and external systems are complete, consistent and reconciled before
analysis. This project demonstrates that workflow end to end in reproducible,
tested R code:

| Component | What is implemented | Where |
|---|---|---|
| Mock clinical datasets | Demographics, enrollment, visits (vitals), laboratory results, adverse events, plus IRT (randomization) and safety database extracts | `simulate_trial()`, `inst/extdata/raw/` |
| Data integration | Merge by patient ID, site ID and visit into a patient-level and a visit-level table | `integrate_trial()` |
| Data cleaning | Mixed date formats, SI vs conventional lab units, inconsistent category coding, missing-value codes, ID formatting | `standardize_dates()`, `standardize_units()`, `standardize_category()`, `standardize_missing()`, `clean_trial()` |
| Edit checks | Duplicate records, invalid/future/out-of-order dates, out-of-range and contradictory values, visit windows, missing required fields | `run_edit_checks()` and `check_*()` |
| Reconciliation | EDC vs IRT (site, randomization date, arm); EDC SAEs vs safety database (onset date, missing cases) | `reconcile_records()`, `reconcile_enrollment()`, `reconcile_sae()` |
| Site-level monitoring | Enrollment rate, screen-failure rate, % missing data, overdue visits, query rates, Red/Amber/Green risk flag | `site_summary()`, `overdue_visits()`, `site_query_rates()` |
| Visualization | Interactive Shiny dashboard (bslib, plotly, DT) | `run_dashboard()`, `inst/app/app.R` |
| ETL | Reusable import / transform / export functions and a command-line pipeline | `read_trial_data()`, `run_pipeline()`, `write_trial_data()`, `inst/scripts/run_pipeline.R` |
| R package | Documented, exported functions with roxygen2 help pages; passes `R CMD check` | `R/`, `man/` |
| GitHub | Version control, README, GitHub Actions CI running `R CMD check` | `.github/workflows/` |
| Validation | 75 `testthat` unit tests, including tests that every injected data issue is detected | `tests/testthat/` |

## Quick start

Requires R >= 4.1.

```r
# install.packages(c("remotes", "shiny", "bslib", "DT", "ggplot2", "plotly"))
remotes::install_github("laopp/oncology-trial-data-monitoring")

library(trialdm)

res <- run_pipeline(example_data_dir(), as_of = "2025-06-30")
res$sites                 # site monitoring table with risk flags
res$queries               # query listing from the edit checks
res$reconciliation$sae    # EDC vs safety database
res$overdue               # overdue visits

run_dashboard()           # launch the Shiny dashboard
```

Or from a clone of the repository:

```r
devtools::load_all()
devtools::test()
run_dashboard()
```

### Running from the command line with Rscript

The whole ETL pipeline runs without opening R, so it can be scheduled or chained
in a batch job:

```bash
Rscript inst/scripts/run_pipeline.R \
  --input  inst/extdata/raw \
  --output output \
  --as-of  2025-06-30
```

`--input` defaults to the bundled example data, `--output` to `./output`, and
`--as-of` to the example cut-off. It prints a summary and writes:

```
output/
  clean/        cleaned versions of each source dataset
  integrated/   patients.csv, visit_level.csv
  monitoring/   queries.csv, recon_enrollment.csv, recon_sae.csv,
                overdue_visits.csv, site_metrics.csv
```

It exits with status 1 if the pipeline fails. Example output:

```
Patients screened:   240
Queries raised:      503
Overdue visits:      66
Recon discrepancies: 9 (IRT) / 6 (SAE)
 site_id randomized pct_missing pct_overdue queries_per_100_records risk_flag
    S101         46         0.0         2.0                    2.16     Green
    ...
    S107          9         1.1        10.5                    2.55       Red
    S108         28        13.6        19.1                   23.61       Red
```

Other Rscript one-liners:

```bash
Rscript -e 'devtools::test()'                          # run the unit tests
Rscript -e 'trialdm::run_dashboard(port = 8080)'    # serve the dashboard
Rscript data-raw/make_example_data.R                   # regenerate the example data
```

## The data

`simulate_trial()` generates seven raw tables, every column as character, the way
they arrive in an export:

| Dataset | Source system | Key | Content |
|---|---|---|---|
| `demographics` | EDC | patient | birth date, age, sex, race, country, tumor type, stage, baseline ECOG |
| `enrollment` | EDC | patient | consent, screening, randomization and discontinuation dates, status, arm |
| `visits` | EDC | patient + visit | visit date, weight, blood pressure, ECOG (screening + 8 cycles of 21 days) |
| `labs` | EDC | patient + visit + test | HGB, PLT, ANC, ALT, creatinine with reported units |
| `adverse_events` | EDC | patient + AE sequence | term, start/end date, grade, serious, related, outcome |
| `irt` | IRT / IxRS | patient | randomization date and arm |
| `safety_db` | Pharmacovigilance | case | SAE term and onset date |

Sites differ the way real sites do: US sites export ISO dates, European sites
`DD/MM/YYYY`, others SAS-style `05MAR2024`; two sites report labs in SI units
(g/L, µmol/L); one site (S107) started late; one (S108) has poor data quality.

On top of that the simulator injects known problems and records each in
`attr(raw, "issue_log")` (also shipped as `inst/extdata/injected_issues.csv`), so
the tests can prove the checks catch them:

- inconsistent coding (`Male`, `male`, ` M`; `Yes`/`Y`; `Randomized`/`randomised`), badly formatted IDs
- missing-value codes (`UNK`, `ND`, `NOT DONE`, `-99`, blanks)
- impossible dates (`1958-02-30`), dates after cut-off, visits and randomization before consent, AE end before start
- age outside eligibility or inconsistent with birth date, diastolic ≥ systolic BP, implausible weight and lab values, unrecognised lab units
- AE grade outside 1-5, fatal outcome without grade 5, grade 4 event not marked serious
- exact duplicate records in four datasets
- missed visits, and visits outside their protocol window
- arm and date discrepancies between EDC and IRT, patients present in only one system, SAEs missing from either the EDC or the safety database

## How it maps to clinical data monitoring work

| Monitoring activity | In this project |
|---|---|
| Data Management Plan edit-check specification | Each check has a stable `check_id` (e.g. `AE_END_BEFORE_START`, `VIS_WINDOW`, `LAB_UNIT`) and category; limits live in data (`plausible_ranges`, `visit_schedule`) rather than code |
| EDC query generation | `run_edit_checks()` returns one row per discrepancy with patient, site, visit, field, value and message, i.e. a query listing ready for site follow-up |
| Data standardization before SDTM/analysis | Date parsing with traceability (`*_raw` columns), unit conversion with the reported value kept (`result_reported`, `unit_reported`), controlled terminology maps |
| External data reconciliation | `reconcile_records()` is generic; `reconcile_enrollment()` covers EDC vs IRT and `reconcile_sae()` covers EDC vs safety database SAE reconciliation |
| Central / risk-based monitoring | `site_summary()` computes key risk indicators per site (missing data, overdue visits, query rate, enrollment) and flags sites against configurable amber/red thresholds |
| Visit tracking | `overdue_visits()` lists scheduled visits whose window closed before the cut-off with no data, only while the patient is on study |
| Medical/data review | Patient profile tab: lab trends in standard units, AEs and queries for one patient |
| Reproducible, validated code | Package structure, roxygen documentation, `testthat` tests, `R CMD check` in CI |

## Dashboard

`run_dashboard()` opens a Shiny app with a data cut-off date and site filter:

- **Overview**: key counts, cumulative randomizations by site, site risk flags
- **Site monitoring**: query rate, % missing and % overdue by site against thresholds
- **Edit checks**: queries by category and site, counts per check, full query listing
- **Overdue visits**: visits past their window with no data
- **Reconciliation**: EDC vs IRT and EDC vs safety database discrepancies
- **Patient profile**: patient summary, lab trends, AEs and that patient's queries
- **Data**: browse and download any cleaned or integrated dataset

| | |
|---|---|
| ![Site monitoring](man/figures/site-monitoring.png) | ![Edit checks](man/figures/edit-checks.png) |
| ![Reconciliation](man/figures/reconciliation.png) | ![Patient profile](man/figures/patient-profile.png) |

## Deploy to shinyapps.io

The dashboard can be hosted for free on [shinyapps.io](https://www.shinyapps.io), Posit's Shiny hosting service.

1. Create an account at shinyapps.io.
2. In shinyapps.io open **Account > Tokens**, click **Show**, then **Show secret**, and run the `rsconnect::setAccountInfo(...)` line it gives you once in R. Keep the token out of Git.
3. From the repository root run:

```bash
Rscript deploy/deploy_shinyapps.R
```

The script installs `trialdm` from this GitHub repository, so shinyapps.io installs the same version, and deploys the app in `inst/app/` as `https://<your-account>.shinyapps.io/oncology-trial-data-monitoring/`. The live demo above was deployed this way.

## Package structure

```
R/
  simulate.R     synthetic trial generator, visit schedule, site reference data
  etl.R          read_trial_data(), write_trial_data(), run_pipeline()
  clean.R        standardize_*() helpers and clean_*() dataset cleaners
  integrate.R    integrate_trial()
  checks.R       check_duplicates(), check_invalid_dates(), check_consistency(),
                 check_missing(), run_edit_checks()
  reconcile.R    reconcile_records(), reconcile_enrollment(), reconcile_sae()
  monitoring.R   site_enrollment(), site_missing_data(), overdue_visits(),
                 site_query_rates(), site_summary()
  dashboard.R    run_dashboard()
inst/app/        Shiny app
inst/scripts/    run_pipeline.R command-line entry point
inst/extdata/    bundled example raw CSVs and injected-issue log
data-raw/        script that regenerates the example data
deploy/          shinyapps.io deployment script
docs/guide.html  step-by-step guide to rebuilding the project
tests/testthat/  unit tests
```

## Development

```r
devtools::document()   # rebuild help pages
devtools::test()       # run tests
devtools::check()      # full R CMD check
```

Every push and pull request runs `R CMD check` on GitHub Actions.

## Disclaimer

All data are simulated by `simulate_trial()`. No real patients, sites or studies
are represented. Plausibility limits and visit windows are illustrative, not
clinical reference ranges.

## License

MIT
