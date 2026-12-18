test_that("standardize_missing converts missing codes", {
  x <- c("12", " UNK ", "", "-99", "nd", "Not done", "7", NA)
  expect_equal(standardize_missing(x), c("12", NA, NA, NA, NA, NA, "7", NA))
})

test_that("standardize_dates parses all supported formats", {
  x <- c("2024-03-05", "05/03/2024", "05MAR2024", "05-Mar-2024", "5 mar 2024", "20240305")
  expect_equal(standardize_dates(x), rep(as.Date("2024-03-05"), 6))
})

test_that("standardize_dates returns NA for impossible or unknown dates", {
  x <- c("2024-02-30", "31/13/2024", "2024-13-01", "32JAN2024", "hello", "UNK", "")
  expect_true(all(is.na(standardize_dates(x))))
  expect_equal(standardize_dates(as.Date("2024-01-01")), as.Date("2024-01-01"))
  expect_equal(standardize_dates("2024-02-29"), as.Date("2024-02-29"))
})

test_that("is_unparseable_date flags present-but-invalid values only", {
  expect_equal(is_unparseable_date(c("2024-01-01", "2024-02-30", "UNK", "", "31/31/2024")),
               c(FALSE, TRUE, FALSE, FALSE, TRUE))
})

test_that("standardize_category maps to controlled terms", {
  expect_equal(standardize_category(c("Male", "f", " FEMALE", "x", "UNK"), sex_map),
               c("M", "F", "F", NA, NA))
  expect_equal(standardize_category(c("Yes", "no", "x"), yes_no_map, strict = FALSE),
               c("Y", "N", "X"))
})

test_that("standardize_units converts SI units to conventional units", {
  labs <- data.frame(test_code = c("HGB", "CREAT", "PLT", "HGB", "ALT"),
                     result = c("135", "88.4", "250", "12", "ND"),
                     unit = c("g/L", "umol/l", "x10^9/L", "mg/mL", "U/L"))
  out <- standardize_units(labs)
  expect_equal(out$result[1:3], c(13.5, 1, 250))
  expect_equal(out$unit[1:3], c("g/dL", "mg/dL", "10^9/L"))
  expect_equal(out$unit_ok, c(TRUE, TRUE, TRUE, FALSE, TRUE))
  expect_true(is.na(out$result[5]))
  expect_equal(out$unit_reported, labs$unit)
})

test_that("clean_trial standardizes every dataset", {
  clean <- clean_trial(sim_small())
  expect_s3_class(clean$visits$visit_date, "Date")
  expect_true(all(clean$demographics$sex %in% c("M", "F")))
  expect_true(all(clean$adverse_events$serious %in% c("Y", "N")))
  expect_true(all(grepl("^S\\d{3}-\\d{3}$", clean$demographics$patient_id)))
  expect_true(all(clean$enrollment$status %in%
                    c("RANDOMIZED", "SCREEN FAILED", "SCREENING", "DISCONTINUED")))
  ok <- clean$labs$unit_ok
  expect_true(all(clean$labs$unit[ok] %in% unique(lab_unit_conversions$std_unit)))
  expect_true("visit_date_raw" %in% names(clean$visits))
})
