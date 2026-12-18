#' Missing-value codes treated as NA
#'
#' Codes commonly found in exported EDC and spreadsheet data that mean
#' "no value". Comparison is case-insensitive and ignores surrounding
#' whitespace.
#'
#' @export
missing_codes <- c("", "NA", "N/A", "NULL", "UNK", "UNKNOWN", "ND",
                   "NOT DONE", ".", "-99", "-999", "999")

#' Standardize missing values
#'
#' Converts the codes in [missing_codes] (or a custom set) to `NA`, trims
#' whitespace, and returns a character vector.
#'
#' @param x A vector.
#' @param codes Character vector of codes that mean "missing".
#' @return A character vector with missing codes replaced by `NA`.
#' @examples
#' standardize_missing(c("12", " UNK ", "", "-99", "ND", "7"))
#' @export
standardize_missing <- function(x, codes = missing_codes) {
  x <- trimws(as.character(x))
  x[toupper(x) %in% toupper(codes)] <- NA_character_
  x
}

#' Standardize dates written in mixed formats
#'
#' Parses character dates that arrive in different site or system formats
#' and returns a `Date` vector. Supported formats:
#'
#' * ISO 8601: `2024-03-05`
#' * Day/month/year with slashes: `05/03/2024` (European convention)
#' * SAS style: `05MAR2024`, `05-Mar-2024`, `5 Mar 2024`
#' * Compact: `20240305`
#'
#' Values that match none of these patterns, or that are not real calendar
#' dates (for example `2024-02-30`), become `NA`. Use [is_unparseable_date()]
#' to find them.
#'
#' @param x A character (or `Date`) vector.
#' @return A `Date` vector.
#' @examples
#' standardize_dates(c("2024-03-05", "05/03/2024", "05MAR2024", "2024-02-30"))
#' @export
standardize_dates <- function(x) {
  if (inherits(x, "Date")) return(x)
  x <- toupper(standardize_missing(x))
  out <- rep(as.Date(NA), length(x))

  parse_ymd <- function(y, m, d) {
    y <- as.integer(y); m <- as.integer(m); d <- as.integer(d)
    s <- sprintf("%04d-%02d-%02d", y, m, d)
    res <- as.Date(s, format = "%Y-%m-%d")
    # as.Date silently rolls some invalid dates; verify round-trip
    ok <- !is.na(res) & format(res, "%Y-%m-%d") == s
    res[!ok] <- NA
    res
  }

  iso <- grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", x)
  if (any(iso)) {
    p <- do.call(rbind, strsplit(x[iso], "-"))
    out[iso] <- parse_ymd(p[, 1], p[, 2], p[, 3])
  }
  dmy <- grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", x)
  if (any(dmy)) {
    p <- do.call(rbind, strsplit(x[dmy], "/"))
    out[dmy] <- parse_ymd(p[, 3], p[, 2], p[, 1])
  }
  mon_re <- "^(\\d{1,2})[ -]?([A-Z]{3})[ -]?(\\d{4})$"
  mon <- grepl(mon_re, x)
  if (any(mon)) {
    d <- sub(mon_re, "\\1", x[mon])
    m <- match(sub(mon_re, "\\2", x[mon]), toupper(month.abb))
    y <- sub(mon_re, "\\3", x[mon])
    res <- parse_ymd(y, ifelse(is.na(m), 0L, m), d)
    out[mon] <- res
  }
  compact <- grepl("^\\d{8}$", x)
  if (any(compact)) {
    out[compact] <- parse_ymd(substr(x[compact], 1, 4),
                              substr(x[compact], 5, 6),
                              substr(x[compact], 7, 8))
  }
  out
}

#' Identify non-missing dates that cannot be parsed
#'
#' @param x A character vector of raw dates.
#' @return Logical vector: `TRUE` where a value is present but is not a
#'   valid date in any supported format.
#' @examples
#' is_unparseable_date(c("2024-01-01", "2024-02-30", "UNK", "31/31/2024"))
#' @export
is_unparseable_date <- function(x) {
  !is.na(standardize_missing(x)) & is.na(standardize_dates(x))
}

#' Standardize categorical values
#'
#' Maps free-text or inconsistently coded categories onto controlled
#' terminology. Matching is case-insensitive and ignores whitespace.
#' Values not found in the map are returned as `NA` when `strict = TRUE`
#' or left unchanged (upper-cased) otherwise.
#'
#' @param x A vector.
#' @param map A named character vector: names are raw values, values are
#'   the standard terms, e.g. `c(m = "M", male = "M")`.
#' @param strict Logical; if `TRUE`, unmapped values become `NA`.
#' @return A character vector.
#' @examples
#' standardize_category(c("Male", "f", " FEMALE", "x"), sex_map)
#' @export
standardize_category <- function(x, map, strict = TRUE) {
  x <- standardize_missing(x)
  key <- toupper(gsub("\\s+", " ", trimws(x)))
  names(map) <- toupper(names(map))
  out <- unname(map[key])
  if (!strict) out[is.na(out) & !is.na(x)] <- key[is.na(out) & !is.na(x)]
  out
}

#' @rdname standardize_category
#' @export
sex_map <- c(M = "M", MALE = "M", MAN = "M", `1` = "M",
             F = "F", FEMALE = "F", WOMAN = "F", `2` = "F")

#' @rdname standardize_category
#' @export
status_map <- c(RANDOMIZED = "RANDOMIZED", RANDOMISED = "RANDOMIZED",
                `SCREEN FAILED` = "SCREEN FAILED", `SCREEN FAILURE` = "SCREEN FAILED",
                SCREENING = "SCREENING", DISCONTINUED = "DISCONTINUED")

#' @rdname standardize_category
#' @export
yes_no_map <- c(Y = "Y", YES = "Y", `TRUE` = "Y", `1` = "Y",
                N = "N", NO = "N", `FALSE` = "N", `0` = "N")

#' Lab unit conversion table
#'
#' Conversion factors from reported units to the standard unit used by
#' [standardize_units()]. `standard_value = reported_value * factor`.
#'
#' @export
lab_unit_conversions <- tibble::tribble(
  ~test_code, ~unit,     ~std_unit,  ~factor,
  "HGB",      "G/DL",    "g/dL",     1,
  "HGB",      "G/L",     "g/dL",     0.1,
  "HGB",      "MMOL/L",  "g/dL",     1.611,
  "PLT",      "10^9/L",  "10^9/L",   1,
  "PLT",      "X10^9/L", "10^9/L",   1,
  "PLT",      "10^3/UL", "10^9/L",   1,
  "ANC",      "10^9/L",  "10^9/L",   1,
  "ANC",      "X10^9/L", "10^9/L",   1,
  "ANC",      "10^3/UL", "10^9/L",   1,
  "ALT",      "U/L",     "U/L",      1,
  "ALT",      "IU/L",    "U/L",      1,
  "CREAT",    "MG/DL",   "mg/dL",    1,
  "CREAT",    "UMOL/L",  "mg/dL",    1 / 88.4
)

#' Standardize laboratory units
#'
#' Converts lab results to one standard unit per test using a conversion
#' table. Unit strings are normalised (case, spaces, the micro sign) before
#' lookup. Rows whose unit is not in the table keep their value but get
#' `std_unit = NA` and `unit_ok = FALSE`, so they can be raised as queries.
#'
#' @param labs Data frame with columns `test_code`, `result` and `unit`.
#' @param conversions Conversion table; defaults to [lab_unit_conversions].
#' @return `labs` with `result` and `unit` replaced by standardized values,
#'   the originals kept as `result_reported` and `unit_reported`, and a
#'   logical `unit_ok` column.
#' @export
standardize_units <- function(labs, conversions = lab_unit_conversions) {
  norm_unit <- function(u) {
    u <- toupper(gsub("\\s+", "", standardize_missing(u)))
    u <- gsub("\u00b5|MICRO", "U", u)
    u <- gsub("\\*", "", u)
    u
  }
  conv <- conversions
  conv$unit <- norm_unit(conv$unit)
  labs$result_reported <- labs$result
  labs$unit_reported <- labs$unit
  key_labs <- paste(toupper(labs$test_code), norm_unit(labs$unit))
  key_conv <- paste(conv$test_code, conv$unit)
  idx <- match(key_labs, key_conv)
  val <- suppressWarnings(as.numeric(standardize_missing(labs$result)))
  labs$result <- round(val * conv$factor[idx], 3)
  labs$result[is.na(idx)] <- val[is.na(idx)]
  labs$unit <- conv$std_unit[idx]
  labs$unit_ok <- !is.na(idx)
  labs
}

# ---- dataset-level cleaners ---------------------------------------------

clean_dates_in <- function(df, cols) {
  for (col in intersect(cols, names(df))) {
    df[[paste0(col, "_raw")]] <- standardize_missing(df[[col]])
    df[[col]] <- standardize_dates(df[[col]])
  }
  df
}

clean_numeric_in <- function(df, cols) {
  for (col in intersect(cols, names(df))) {
    df[[col]] <- suppressWarnings(as.numeric(standardize_missing(df[[col]])))
  }
  df
}

clean_ids <- function(df) {
  for (col in intersect(c("patient_id", "site_id"), names(df))) {
    df[[col]] <- toupper(gsub("\\s+", "", standardize_missing(df[[col]])))
  }
  df
}

clean_text_in <- function(df, cols) {
  for (col in intersect(cols, names(df))) {
    df[[col]] <- standardize_missing(df[[col]])
  }
  df
}

#' Clean individual trial datasets
#'
#' Dataset-specific wrappers that apply the generic standardization
#' functions: IDs are trimmed and upper-cased, missing-value codes become
#' `NA`, dates are parsed (raw strings are kept in `<column>_raw` for
#' traceability), numbers are coerced, categories mapped to controlled terms
#' and lab units converted.
#'
#' @param df A raw data frame as produced by [simulate_trial()] or
#'   [read_trial_data()].
#' @return A cleaned tibble.
#' @name clean_datasets
NULL

#' @rdname clean_datasets
#' @export
clean_demographics <- function(df) {
  df <- clean_ids(df)
  df <- clean_dates_in(df, "birth_date")
  df <- clean_numeric_in(df, c("age", "ecog_baseline"))
  df$sex <- standardize_category(df$sex, sex_map)
  df <- clean_text_in(df, c("race", "country", "tumor_type", "stage"))
  if ("race" %in% names(df)) df$race <- toupper(df$race)
  if ("stage" %in% names(df)) df$stage <- toupper(gsub("^STAGE\\s*", "", toupper(df$stage)))
  tibble::as_tibble(df)
}

#' @rdname clean_datasets
#' @export
clean_enrollment <- function(df) {
  df <- clean_ids(df)
  df <- clean_dates_in(df, c("consent_date", "screening_date",
                             "randomization_date", "discontinuation_date"))
  df <- clean_text_in(df, c("status", "arm", "discontinuation_reason"))
  df$status <- standardize_category(df$status, status_map, strict = FALSE)
  df$arm <- toupper(df$arm)
  tibble::as_tibble(df)
}

#' @rdname clean_datasets
#' @export
clean_visits <- function(df) {
  df <- clean_ids(df)
  df <- clean_dates_in(df, "visit_date")
  df$visit <- toupper(gsub("\\s+", "", standardize_missing(df$visit)))
  df <- clean_numeric_in(df, c("weight_kg", "sbp", "dbp", "ecog"))
  tibble::as_tibble(df)
}

#' @rdname clean_datasets
#' @export
clean_labs <- function(df) {
  df <- clean_ids(df)
  df <- clean_dates_in(df, "lab_date")
  df$visit <- toupper(gsub("\\s+", "", standardize_missing(df$visit)))
  df$test_code <- toupper(trimws(standardize_missing(df$test_code)))
  df <- standardize_units(df)
  tibble::as_tibble(df)
}

#' @rdname clean_datasets
#' @export
clean_adverse_events <- function(df) {
  df <- clean_ids(df)
  df <- clean_dates_in(df, c("start_date", "end_date"))
  df <- clean_numeric_in(df, "grade")
  df$serious <- standardize_category(df$serious, yes_no_map)
  df$related <- standardize_category(df$related, yes_no_map)
  df <- clean_text_in(df, c("ae_term", "outcome"))
  df$ae_term <- tools::toTitleCase(tolower(df$ae_term))
  df$outcome <- toupper(df$outcome)
  tibble::as_tibble(df)
}

#' @rdname clean_datasets
#' @export
clean_irt <- function(df) {
  df <- clean_ids(df)
  df <- clean_dates_in(df, "randomization_date")
  df$arm <- toupper(standardize_missing(df$arm))
  tibble::as_tibble(df)
}

#' @rdname clean_datasets
#' @export
clean_safety_db <- function(df) {
  df <- clean_ids(df)
  df <- clean_dates_in(df, "onset_date")
  df <- clean_text_in(df, c("case_id", "ae_term"))
  df$ae_term <- tools::toTitleCase(tolower(df$ae_term))
  tibble::as_tibble(df)
}

#' Clean all trial datasets
#'
#' Applies the matching cleaner from [clean_datasets] to each element of a
#' trial data list. Unknown elements are returned unchanged.
#'
#' @param raw Named list of raw data frames (see [simulate_trial()]).
#' @return Named list of cleaned tibbles.
#' @export
clean_trial <- function(raw) {
  cleaners <- list(
    demographics = clean_demographics,
    enrollment = clean_enrollment,
    visits = clean_visits,
    labs = clean_labs,
    adverse_events = clean_adverse_events,
    irt = clean_irt,
    safety_db = clean_safety_db
  )
  out <- raw
  for (nm in intersect(names(raw), names(cleaners))) {
    out[[nm]] <- cleaners[[nm]](raw[[nm]])
  }
  out
}
