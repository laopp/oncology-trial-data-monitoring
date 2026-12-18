test_that("integrate_trial merges by patient, site and visit", {
  int <- integrate_trial(clean_trial(sim_small()))
  expect_equal(nrow(int$patients), length(unique(int$enrollment$patient_id)))
  expect_false(any(duplicated(int$visit_level[, c("patient_id", "visit")])))
  expect_true(all(c("HGB", "PLT", "ANC", "ALT", "CREAT", "arm", "study_day") %in%
                    names(int$visit_level)))
  clean_int <- integrate_trial(clean_trial(sim_small(inject_issues = FALSE)))
  c1 <- clean_int$visit_level[clean_int$visit_level$visit == "C1D1", ]
  expect_true(all(c1$study_day == 1))
})

test_that("overdue_visits finds visits whose window has closed", {
  int <- list(
    enrollment = tibble::tibble(patient_id = c("P1", "P2"), site_id = "S1",
                                randomization_date = as.Date(c("2025-01-01", "2025-01-01")),
                                discontinuation_date = as.Date(c(NA, "2025-01-10"))),
    visits = tibble::tibble(patient_id = c("P1", "P1", "P2"), site_id = "S1",
                            visit = c("C1D1", "C2D1", "C1D1"))
  )
  od <- overdue_visits(int, as_of = as.Date("2025-02-20"))
  # P1: C3D1 target Feb 12, window closes Feb 15 -> overdue 5 days; C4D1 not due yet
  # P2: discontinued before C2D1 -> nothing expected
  expect_equal(od$patient_id, "P1")
  expect_equal(od$visit, "C3D1")
  expect_equal(od$days_overdue, 5L)
})

test_that("site_summary returns one flagged row per site", {
  res <- run_pipeline(simulate_trial(seed = 2024), as_of = "2025-06-30")
  s <- res$sites
  expect_equal(nrow(s), length(unique(res$integrated$enrollment$site_id)))
  expect_true(all(s$risk_flag %in% c("Green", "Amber", "Red")))
  # the low-data-quality site is flagged red
  expect_equal(s$risk_flag[s$site_id == "S108"], "Red")
  expect_equal(sum(s$screened), nrow(res$integrated$enrollment))
  qr <- site_query_rates(res$queries, res$integrated)
  expect_equal(sum(qr$queries), sum(!is.na(res$queries$site_id)))
})
