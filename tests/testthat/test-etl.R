test_that("write and read round-trip preserves raw values", {
  raw <- sim_small()
  dir <- tempfile("raw")
  write_trial_data(raw, dir)
  back <- read_trial_data(dir)
  expect_named(back, names(raw))
  for (nm in names(raw)) {
    a <- as.data.frame(raw[[nm]]); b <- as.data.frame(back[[nm]])
    a[is.na(a)] <- ""
    expect_equal(b, a, ignore_attr = TRUE)
  }
  unlink(dir, recursive = TRUE)
})

test_that("read_trial_data errors on a missing directory and warns on missing files", {
  expect_error(read_trial_data(file.path(tempdir(), "does-not-exist")))
  dir <- tempfile("partial"); dir.create(dir)
  write_trial_data(list(irt = data.frame(patient_id = "S101-001")), dir)
  expect_warning(out <- read_trial_data(dir, c("irt", "labs")), "Missing file")
  expect_named(out, "irt")
  unlink(dir, recursive = TRUE)
})

test_that("run_pipeline works end to end on the bundled CSVs and writes outputs", {
  out <- tempfile("out")
  res <- run_pipeline(example_data_dir(), as_of = "2025-06-30", output_dir = out)
  expect_true(all(c("clean", "integrated", "queries", "reconciliation", "overdue", "sites") %in% names(res)))
  expect_true(file.exists(file.path(out, "monitoring", "queries.csv")))
  expect_true(file.exists(file.path(out, "monitoring", "site_metrics.csv")))
  expect_true(file.exists(file.path(out, "integrated", "visit_level.csv")))
  # CSV import gives the same result as the in-memory simulation
  res2 <- run_pipeline(simulate_trial(seed = 2024), as_of = "2025-06-30")
  expect_equal(nrow(res$queries), nrow(res2$queries))
  expect_equal(res$sites$risk_flag, res2$sites$risk_flag)
  unlink(out, recursive = TRUE)
})
