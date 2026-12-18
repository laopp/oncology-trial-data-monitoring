test_that("reconcile_records classifies matches, mismatches and missing records", {
  a <- data.frame(id = c(1, 2, 3), arm = c("A", "B", "A"),
                  d = as.Date(c("2024-01-01", "2024-01-02", "2024-01-03")))
  b <- data.frame(id = c(1, 2, 4), arm = c("A", "A", "B"),
                  d = as.Date(c("2024-01-02", "2024-01-02", "2024-01-03")))
  r <- reconcile_records(a, b, "id", c("arm", "d"), "edc", "irt")
  st <- setNames(r$status, r$id)
  expect_equal(unname(st[c("1", "2", "3", "4")]),
               c("Mismatch", "Mismatch", "Missing in irt", "Missing in edc"))
  expect_equal(r$discrepancy[r$id == 1], "d")
  expect_equal(r$discrepancy[r$id == 2], "arm")
  r2 <- reconcile_records(a, b, "id", c("arm", "d"), "edc", "irt", date_tolerance = 1)
  expect_equal(r2$status[r2$id == 1], "Match")
})

test_that("EDC-IRT and SAE reconciliation detect the injected discrepancies", {
  raw <- simulate_trial(seed = 2024)
  int <- integrate_trial(clean_trial(raw))
  log <- attr(raw, "issue_log")
  enr <- reconcile_enrollment(int$enrollment, int$irt)
  irt_issues <- log[log$dataset == "irt", ]
  flagged <- enr$patient_id[enr$status != "Match"]
  expect_true(all(irt_issues$patient_id %in% flagged))
  expect_true("S105-099" %in% enr$patient_id[enr$status == "Missing in edc"])

  sae <- reconcile_sae(int$adverse_events, int$safety_db)
  expect_gte(sum(sae$status == "Missing in safety_db"),
             sum(log$issue == "SAE in EDC not reported to safety database"))
  expect_true(any(sae$status == "Mismatch" & grepl("onset_date", sae$discrepancy)))
})
