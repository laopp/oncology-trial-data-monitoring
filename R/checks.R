query_template <- function(n = 0) {
  tibble::tibble(
    check_id = character(n), category = character(n), dataset = character(n),
    patient_id = character(n), site_id = character(n), visit = character(n),
    field = character(n), value = character(n), message = character(n)
  )
}

make_queries <- function(df, rows, check_id, category, dataset, field,
                         value, message) {
  if (!any(rows, na.rm = TRUE)) return(query_template())
  rows <- which(rows)
  pick <- function(col) if (col %in% names(df)) as.character(df[[col]][rows]) else NA_character_
  per_row <- function(x) {
    if (length(x) == nrow(df) && nrow(df) > 1) as.character(x[rows])
    else rep_len(as.character(x), length(rows))
  }
  tibble::tibble(
    check_id = check_id, category = category, dataset = dataset,
    patient_id = pick("patient_id"), site_id = pick("site_id"),
    visit = pick("visit"), field = per_row(field),
    value = per_row(value), message = per_row(message)
  )
}

#' Find duplicate records
#'
#' Flags every row whose key combination occurs more than once. Exact
#' duplicates (all columns identical) and key duplicates with conflicting
#' values are distinguished in the message.
#'
#' @param df A data frame.
#' @param keys Character vector of key columns.
#' @param dataset Dataset name used in the query listing.
#' @return A query tibble (see [run_edit_checks()]).
#' @examples
#' df <- data.frame(patient_id = c("A", "A", "B"), visit = "C1D1", x = c(1, 1, 2))
#' check_duplicates(df, c("patient_id", "visit"), "visits")
#' @export
check_duplicates <- function(df, keys, dataset) {
  if (nrow(df) == 0) return(query_template())
  key <- do.call(paste, c(lapply(df[keys], as.character), sep = "|"))
  dup_key <- key %in% key[duplicated(key)]
  if (!any(dup_key)) return(query_template())
  full <- do.call(paste, c(lapply(df, as.character), sep = "|"))
  exact <- full %in% full[duplicated(full)]
  first <- !duplicated(key)
  rows <- dup_key & !first
  msg <- ifelse(exact, "Exact duplicate record",
                "Duplicate key with conflicting values")
  make_queries(df, rows, paste0(toupper(substr(dataset, 1, 3)), "_DUP"),
               "Duplicate", dataset, paste(keys, collapse = "+"), key, msg)
}

#' Check dates for validity and logical order
#'
#' Runs date edit checks across the cleaned datasets:
#'
#' * values present in the source that are not valid dates (from the
#'   `*_raw` columns kept by the cleaners);
#' * dates after the data cut-off;
#' * visits and randomization before informed consent;
#' * AE end date before AE start date.
#'
#' @param clean Named list of cleaned datasets.
#' @param as_of Data cut-off date.
#' @return A query tibble.
#' @export
check_invalid_dates <- function(clean, as_of = Sys.Date()) {
  as_of <- as.Date(as_of)
  out <- list()
  for (ds in names(clean)) {
    df <- clean[[ds]]
    raw_cols <- grep("_raw$", names(df), value = TRUE)
    for (rc in raw_cols) {
      col <- sub("_raw$", "", rc)
      if (!inherits(df[[col]], "Date")) next
      bad <- !is.na(df[[rc]]) & is.na(df[[col]])
      out[[length(out) + 1]] <- make_queries(
        df, bad, "DATE_INVALID", "Invalid date", ds, col, df[[rc]],
        "Date is not a valid calendar date in a recognised format")
      fut <- !is.na(df[[col]]) & df[[col]] > as_of
      out[[length(out) + 1]] <- make_queries(
        df, fut, "DATE_FUTURE", "Invalid date", ds, col, df[[col]],
        paste("Date is after the data cut-off", format(as_of)))
    }
  }

  enr <- clean$enrollment
  if (!is.null(enr)) {
    bad <- !is.na(enr$randomization_date) & !is.na(enr$consent_date) &
      enr$randomization_date < enr$consent_date
    out[[length(out) + 1]] <- make_queries(
      enr, bad, "ENR_RAND_BEFORE_IC", "Invalid date", "enrollment",
      "randomization_date", enr$randomization_date,
      "Randomization date is before informed consent date")
  }
  vis <- clean$visits
  if (!is.null(vis) && !is.null(enr)) {
    ic <- enr$consent_date[match(vis$patient_id, enr$patient_id)]
    bad <- !is.na(vis$visit_date) & !is.na(ic) & vis$visit_date < ic
    out[[length(out) + 1]] <- make_queries(
      vis, bad, "VIS_BEFORE_IC", "Invalid date", "visits", "visit_date",
      vis$visit_date, paste("Visit date is before informed consent date", ic))
  }
  ae <- clean$adverse_events
  if (!is.null(ae)) {
    bad <- !is.na(ae$end_date) & !is.na(ae$start_date) & ae$end_date < ae$start_date
    out[[length(out) + 1]] <- make_queries(
      ae, bad, "AE_END_BEFORE_START", "Invalid date", "adverse_events",
      "end_date", ae$end_date,
      paste("AE end date is before start date", ae$start_date))
  }
  dplyr::bind_rows(query_template(), out)
}

#' Plausible ranges for numeric fields
#'
#' Limits used by [check_consistency()]. Values outside `[low, high]` are
#' queried as implausible (these are data-entry limits, not clinical
#' normal ranges).
#'
#' @export
plausible_ranges <- tibble::tribble(
  ~dataset, ~field,      ~low, ~high,
  "visits", "weight_kg",  30,   250,
  "visits", "sbp",        60,   250,
  "visits", "dbp",        30,   150,
  "visits", "ecog",        0,     4,
  "labs",   "HGB",         3,    25,
  "labs",   "PLT",         5,  1500,
  "labs",   "ANC",       0.1,    60,
  "labs",   "ALT",         1,  2000,
  "labs",   "CREAT",     0.1,    15
)

#' Check values for consistency and plausibility
#'
#' Cross-field and range edit checks:
#'
#' * age outside the 18-90 eligibility range, or inconsistent with birth
#'   date and screening date;
#' * vital signs and lab results outside [plausible_ranges];
#' * diastolic blood pressure not below systolic;
#' * unrecognised lab units;
#' * AE grade outside 1-5, fatal outcome without grade 5, grade 4-5
#'   events not marked serious;
#' * visits outside the protocol window (see [visit_schedule]);
#' * randomized patients without a randomization date or arm.
#'
#' @param clean Named list of cleaned datasets.
#' @param ranges Plausibility limits; defaults to [plausible_ranges].
#' @param schedule Visit schedule; defaults to [visit_schedule].
#' @return A query tibble.
#' @export
check_consistency <- function(clean, ranges = plausible_ranges,
                              schedule = visit_schedule) {
  out <- list()
  add <- function(q) out[[length(out) + 1]] <<- q

  dem <- clean$demographics
  enr <- clean$enrollment
  if (!is.null(dem)) {
    add(make_queries(dem, !is.na(dem$age) & (dem$age < 18 | dem$age > 90),
                     "DEM_AGE_RANGE", "Inconsistent value", "demographics",
                     "age", dem$age, "Age outside eligibility range 18-90"))
    if (!is.null(enr) && "birth_date" %in% names(dem)) {
      scr <- enr$screening_date[match(dem$patient_id, enr$patient_id)]
      calc <- floor(as.numeric(scr - dem$birth_date) / 365.25)
      bad <- !is.na(calc) & !is.na(dem$age) & abs(calc - dem$age) > 1
      add(make_queries(dem, bad, "DEM_AGE_DOB", "Inconsistent value",
                       "demographics", "age", dem$age,
                       paste("Reported age does not match birth date (calculated", calc, ")")))
    }
    add(make_queries(dem, is.na(dem$sex), "DEM_SEX_MISSING", "Missing data",
                     "demographics", "sex", NA, "Sex missing or not codable"))
  }

  vis <- clean$visits
  if (!is.null(vis)) {
    for (i in which(ranges$dataset == "visits")) {
      f <- ranges$field[i]
      x <- vis[[f]]
      bad <- !is.na(x) & (x < ranges$low[i] | x > ranges$high[i])
      add(make_queries(vis, bad, paste0("VIS_", toupper(f), "_RANGE"),
                       "Inconsistent value", "visits", f, x,
                       sprintf("%s outside plausible range %s-%s", f,
                               ranges$low[i], ranges$high[i])))
    }
    bad <- !is.na(vis$sbp) & !is.na(vis$dbp) & vis$dbp >= vis$sbp
    add(make_queries(vis, bad, "VIS_BP_ORDER", "Inconsistent value", "visits",
                     "dbp", paste0(vis$sbp, "/", vis$dbp),
                     "Diastolic BP is not below systolic BP"))
    if (!is.null(enr)) {
      sch <- match(vis$visit, schedule$visit)
      rd <- enr$randomization_date[match(vis$patient_id, enr$patient_id)]
      target <- rd + schedule$day[sch] - 1L
      dev <- as.integer(vis$visit_date - target)
      cyc <- !is.na(sch) & vis$visit != "SCR"
      bad <- cyc & !is.na(dev) & abs(dev) > schedule$window[sch]
      add(make_queries(vis, bad, "VIS_WINDOW", "Inconsistent value", "visits",
                       "visit_date", vis$visit_date,
                       sprintf("Visit %+d days from target (window +/-%d)",
                               dev, schedule$window[sch])))
      add(make_queries(vis, is.na(sch), "VIS_UNKNOWN", "Inconsistent value",
                       "visits", "visit", vis$visit, "Visit name not in schedule"))
    }
  }

  labs <- clean$labs
  if (!is.null(labs)) {
    lim <- ranges[ranges$dataset == "labs", ]
    j <- match(labs$test_code, lim$field)
    bad <- !is.na(j) & !is.na(labs$result) &
      (labs$result < lim$low[j] | labs$result > lim$high[j])
    add(make_queries(labs, bad, "LAB_RANGE", "Inconsistent value", "labs",
                     labs$test_code, labs$result,
                     sprintf("%s result outside plausible range %s-%s",
                             labs$test_code, lim$low[j], lim$high[j])))
    if ("unit_ok" %in% names(labs)) {
      bad <- !labs$unit_ok & !is.na(labs$unit_reported)
      add(make_queries(labs, bad, "LAB_UNIT", "Inconsistent value", "labs",
                       labs$test_code, labs$unit_reported,
                       "Lab unit not recognised; cannot convert to standard unit"))
    }
  }

  ae <- clean$adverse_events
  if (!is.null(ae)) {
    add(make_queries(ae, !is.na(ae$grade) & !(ae$grade %in% 1:5), "AE_GRADE",
                     "Inconsistent value", "adverse_events", "grade", ae$grade,
                     "AE grade must be 1-5"))
    add(make_queries(ae, !is.na(ae$outcome) & ae$outcome == "FATAL" &
                       !is.na(ae$grade) & ae$grade != 5,
                     "AE_FATAL_GRADE", "Inconsistent value", "adverse_events",
                     "outcome", paste(ae$outcome, "/ grade", ae$grade),
                     "Fatal outcome requires grade 5"))
    add(make_queries(ae, !is.na(ae$grade) & ae$grade >= 4 &
                       !is.na(ae$serious) & ae$serious == "N",
                     "AE_SERIOUS", "Inconsistent value", "adverse_events",
                     "serious", paste("grade", ae$grade, "/ serious", ae$serious),
                     "Grade 4-5 event not marked serious"))
  }

  if (!is.null(enr)) {
    rand <- enr$status %in% c("RANDOMIZED", "DISCONTINUED")
    add(make_queries(enr, rand & (is.na(enr$randomization_date) | is.na(enr$arm)),
                     "ENR_RAND_MISSING", "Missing data", "enrollment",
                     "randomization_date", enr$status,
                     "Randomized patient without randomization date or arm"))
  }
  dplyr::bind_rows(query_template(), out)
}

#' Check required fields for missing values
#'
#' @param clean Named list of cleaned datasets.
#' @param required Named list: dataset name -> required column names.
#' @return A query tibble with one query per missing required value.
#' @export
check_missing <- function(clean,
                          required = list(visits = c("visit_date", "weight_kg", "sbp", "dbp", "ecog"),
                                          labs = c("result"),
                                          adverse_events = c("ae_term", "start_date", "grade", "serious"))) {
  out <- list()
  for (ds in intersect(names(required), names(clean))) {
    df <- clean[[ds]]
    for (f in intersect(required[[ds]], names(df))) {
      field <- if (ds == "labs") df$test_code else f
      out[[length(out) + 1]] <- make_queries(
        df, is.na(df[[f]]), paste0(toupper(substr(ds, 1, 3)), "_MISSING"),
        "Missing data", ds, field, NA, paste("Required value missing:", f))
    }
  }
  dplyr::bind_rows(query_template(), out)
}

#' Run all edit checks
#'
#' Runs duplicate, date, consistency and missing-data checks and returns a
#' single query listing, one row per discrepancy, the way an EDC query
#' report would list them.
#'
#' @param clean Named list of cleaned datasets (see [clean_trial()]).
#' @param as_of Data cut-off date.
#' @return A tibble with columns `query_id`, `check_id`, `category`,
#'   `dataset`, `patient_id`, `site_id`, `visit`, `field`, `value` and
#'   `message`.
#' @examples
#' clean <- clean_trial(simulate_trial(n_patients = 60, seed = 1))
#' q <- run_edit_checks(clean, as_of = "2025-06-30")
#' table(q$category)
#' @export
run_edit_checks <- function(clean, as_of = Sys.Date()) {
  dup_keys <- list(
    demographics = "patient_id",
    enrollment = "patient_id",
    visits = c("patient_id", "visit"),
    labs = c("patient_id", "visit", "test_code"),
    adverse_events = c("patient_id", "ae_seq")
  )
  dups <- lapply(intersect(names(dup_keys), names(clean)), function(ds) {
    keys <- intersect(dup_keys[[ds]], names(clean[[ds]]))
    check_duplicates(clean[[ds]], keys, ds)
  })
  q <- dplyr::bind_rows(query_template(), dups,
                        check_invalid_dates(clean, as_of),
                        check_consistency(clean),
                        check_missing(clean))
  q <- q[order(q$site_id, q$patient_id, q$dataset), ]
  q$query_id <- sprintf("Q%05d", seq_len(nrow(q)))
  q[, c("query_id", setdiff(names(q), "query_id"))]
}
