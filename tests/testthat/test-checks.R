test_that("check_duplicates distinguishes exact and conflicting duplicates", {
  df <- data.frame(patient_id = c("A", "A", "B", "B", "C"),
                   visit = c("C1D1", "C1D1", "C1D1", "C1D1", "C1D1"),
                   x = c(1, 1, 2, 3, 4))
  q <- check_duplicates(df, c("patient_id", "visit"), "visits")
  expect_equal(nrow(q), 2)
  expect_setequal(q$message, c("Exact duplicate record", "Duplicate key with conflicting values"))
  expect_equal(nrow(check_duplicates(df[c(1, 3, 5), ], c("patient_id", "visit"), "visits")), 0)
})

test_that("date checks catch invalid, future and out-of-order dates", {
  clean <- list(
    enrollment = clean_enrollment(data.frame(
      patient_id = c("S101-001", "S101-002"), site_id = "S101",
      consent_date = c("2024-01-10", "2024-01-10"), screening_date = "2024-01-12",
      status = "RANDOMIZED", randomization_date = c("2024-01-05", "2024-01-20"),
      arm = "ARM A", discontinuation_date = "", discontinuation_reason = "")),
    visits = clean_visits(data.frame(
      patient_id = c("S101-001", "S101-002", "S101-002"), site_id = "S101",
      visit = c("C1D1", "C2D1", "C3D1"),
      visit_date = c("2024-01-01", "2024-02-30", "2030-01-01"),
      weight_kg = "70", sbp = "120", dbp = "80", ecog = "1")),
    adverse_events = clean_adverse_events(data.frame(
      patient_id = "S101-002", site_id = "S101", ae_seq = "1", ae_term = "Nausea",
      start_date = "2024-02-01", end_date = "2024-01-25", grade = "2",
      serious = "N", related = "Y", outcome = "RECOVERED"))
  )
  q <- check_invalid_dates(clean, as_of = "2025-06-30")
  expect_setequal(q$check_id, c("DATE_INVALID", "DATE_FUTURE", "ENR_RAND_BEFORE_IC",
                                "VIS_BEFORE_IC", "AE_END_BEFORE_START"))
  expect_equal(q$value[q$check_id == "DATE_INVALID"], "2024-02-30")
})

test_that("consistency checks catch out-of-range and contradictory values", {
  clean <- list(
    visits = clean_visits(data.frame(
      patient_id = "S101-001", site_id = "S101", visit = c("C1D1", "C2D1"),
      visit_date = c("2024-01-01", "2024-01-22"), weight_kg = c("720", "70"),
      sbp = c("120", "110"), dbp = c("80", "120"), ecog = "1")),
    adverse_events = clean_adverse_events(data.frame(
      patient_id = "S101-001", site_id = "S101", ae_seq = c("1", "2", "3"),
      ae_term = "Rash", start_date = "2024-01-05", end_date = "",
      grade = c("7", "2", "4"), serious = c("N", "N", "No"), related = "N",
      outcome = c("RECOVERED", "FATAL", "RECOVERED"))),
    demographics = clean_demographics(data.frame(
      patient_id = "S101-001", site_id = "S101", birth_date = "1960-01-01",
      age = "17", sex = "Female", race = "WHITE", country = "US",
      tumor_type = "NSCLC", stage = "IV", ecog_baseline = "1"))
  )
  q <- check_consistency(clean)
  expect_true(all(c("VIS_WEIGHT_KG_RANGE", "VIS_BP_ORDER", "AE_GRADE",
                    "AE_FATAL_GRADE", "AE_SERIOUS", "DEM_AGE_RANGE") %in% q$check_id))
})

test_that("run_edit_checks finds every injected issue category", {
  raw <- simulate_trial(seed = 2024)
  q <- run_edit_checks(clean_trial(raw), as_of = attr(raw, "as_of"))
  log <- attr(raw, "issue_log")
  expect_true(all(c("Duplicate", "Invalid date", "Inconsistent value", "Missing data") %in% q$category))
  expect_equal(sum(q$check_id == "AE_END_BEFORE_START"),
               sum(log$issue == "AE end date before start date"))
  expect_equal(sum(q$check_id == "DATE_FUTURE" & q$dataset == "visits"),
               sum(log$issue == "visit date after data cut-off"))
  expect_equal(sum(q$check_id == "LAB_UNIT"), sum(log$issue == "unrecognised lab unit"))
  dup_patients <- log$patient_id[log$issue == "duplicate record"]
  expect_true(all(toupper(trimws(dup_patients)) %in% q$patient_id[q$category == "Duplicate"]))
  expect_false(any(duplicated(q$query_id)))
})
