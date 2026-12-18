test_that("simulate_trial is reproducible and complete", {
  a <- sim_small(seed = 5)
  b <- sim_small(seed = 5)
  expect_identical(a, b)
  expect_named(a, trial_datasets)
  expect_true(all(vapply(a, function(d) all(vapply(d, is.character, logical(1))), logical(1))))
  expect_gt(nrow(attr(a, "issue_log")), 10)
})

test_that("inject_issues = FALSE produces no edit-check findings except missing data", {
  raw <- simulate_trial(n_patients = 60, seed = 3, inject_issues = FALSE)
  expect_equal(nrow(attr(raw, "issue_log")), 0)
  q <- run_edit_checks(clean_trial(raw), as_of = "2025-06-30")
  expect_false(any(q$category %in% c("Duplicate", "Invalid date")))
})
