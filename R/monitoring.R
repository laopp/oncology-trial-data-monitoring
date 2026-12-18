#' Site-level enrollment metrics
#'
#' @param integrated Output of [integrate_trial()].
#' @param as_of Data cut-off date.
#' @return One row per site: patients screened, randomized, screen
#'   failures, screen-failure rate, active and discontinued patients,
#'   date of first screening and randomizations per month since then.
#' @export
site_enrollment <- function(integrated, as_of = Sys.Date()) {
  as_of <- as.Date(as_of)
  enr <- integrated$enrollment
  dplyr::summarise(
    dplyr::group_by(enr, .data$site_id),
    screened = dplyr::n(),
    randomized = sum(!is.na(.data$randomization_date)),
    screen_failures = sum(.data$status == "SCREEN FAILED", na.rm = TRUE),
    screen_fail_rate = round(.data$screen_failures / .data$screened, 3),
    active = sum(.data$status == "RANDOMIZED", na.rm = TRUE),
    discontinued = sum(.data$status == "DISCONTINUED", na.rm = TRUE),
    first_screening = suppressWarnings(min(.data$screening_date, na.rm = TRUE)),
    months_active = round(as.numeric(as_of - .data$first_screening) / 30.44, 1),
    rand_per_month = round(.data$randomized / pmax(.data$months_active, 1), 2),
    .groups = "drop"
  )
}

#' Site-level missing data rates
#'
#' Percentage of missing values in required visit, lab and AE fields, by
#' site.
#'
#' @param integrated Output of [integrate_trial()].
#' @param fields Named list: dataset -> fields counted.
#' @return One row per site with `fields_expected`, `fields_missing` and
#'   `pct_missing`.
#' @export
site_missing_data <- function(integrated,
                              fields = list(visits = c("weight_kg", "sbp", "dbp", "ecog"),
                                            labs = "result",
                                            adverse_events = c("grade", "serious", "start_date"))) {
  parts <- list()
  for (ds in intersect(names(fields), names(integrated))) {
    df <- integrated[[ds]]
    for (f in intersect(fields[[ds]], names(df))) {
      parts[[length(parts) + 1]] <- data.frame(site_id = df$site_id,
                                               missing = is.na(df[[f]]))
    }
  }
  all <- do.call(rbind, parts)
  dplyr::summarise(dplyr::group_by(all, .data$site_id),
                   fields_expected = dplyr::n(),
                   fields_missing = sum(.data$missing),
                   pct_missing = round(100 * .data$fields_missing / .data$fields_expected, 1),
                   .groups = "drop")
}

#' Overdue visits
#'
#' Lists scheduled cycle visits whose window has closed before the cut-off
#' but that have no visit record. Visits are expected only while the
#' patient is on study (up to discontinuation or the cut-off).
#'
#' @param integrated Output of [integrate_trial()].
#' @param as_of Data cut-off date.
#' @param schedule Visit schedule; defaults to [visit_schedule].
#' @return One row per overdue visit with the target date, window end and
#'   days overdue.
#' @export
overdue_visits <- function(integrated, as_of = Sys.Date(), schedule = visit_schedule) {
  as_of <- as.Date(as_of)
  enr <- integrated$enrollment
  enr <- enr[!is.na(enr$randomization_date), ]
  sch <- schedule[schedule$visit != "SCR", ]
  exp <- merge(enr[, c("patient_id", "site_id", "randomization_date",
                       "discontinuation_date")], sch[, c("visit", "day", "window")])
  exp$target_date <- exp$randomization_date + exp$day - 1L
  exp$window_end <- exp$target_date + exp$window
  end <- exp$discontinuation_date
  end[is.na(end)] <- as_of
  end <- pmin(end, as_of)
  exp <- exp[exp$window_end < as_of & exp$target_date <= end, ]
  done <- paste(integrated$visits$patient_id, integrated$visits$visit)
  od <- exp[!paste(exp$patient_id, exp$visit) %in% done, ]
  od$days_overdue <- as.integer(as_of - od$window_end)
  od <- od[order(-od$days_overdue), c("site_id", "patient_id", "visit",
                                      "target_date", "window_end", "days_overdue")]
  rownames(od) <- NULL
  tibble::as_tibble(od)
}

#' Site-level query rates
#'
#' @param queries Query listing from [run_edit_checks()].
#' @param integrated Output of [integrate_trial()].
#' @return One row per site with total queries, queries per patient and
#'   queries per 100 CRF records (visit, lab and AE rows).
#' @export
site_query_rates <- function(queries, integrated) {
  rec <- dplyr::bind_rows(
    dplyr::count(integrated$visits, .data$site_id),
    dplyr::count(integrated$labs, .data$site_id),
    dplyr::count(integrated$adverse_events, .data$site_id)
  )
  rec <- dplyr::summarise(dplyr::group_by(rec, .data$site_id),
                          crf_records = sum(.data$n), .groups = "drop")
  pts <- dplyr::count(integrated$enrollment, .data$site_id, name = "patients")
  q <- dplyr::count(queries[!is.na(queries$site_id), ], .data$site_id, name = "queries")
  out <- dplyr::left_join(dplyr::left_join(pts, rec, by = "site_id"), q, by = "site_id")
  out$crf_records[is.na(out$crf_records)] <- 0L
  out$queries[is.na(out$queries)] <- 0L
  out$queries_per_patient <- round(out$queries / out$patients, 2)
  out$queries_per_100_records <- round(100 * out$queries / pmax(out$crf_records, 1), 2)
  out
}

#' Site monitoring summary with risk flags
#'
#' Combines enrollment, missing data, overdue visits and query rates into
#' one table per site and flags each site Red / Amber / Green, the way a
#' central monitoring or risk-based monitoring review would.
#'
#' @param integrated Output of [integrate_trial()].
#' @param queries Query listing from [run_edit_checks()].
#' @param as_of Data cut-off date.
#' @param overdue Optional output of [overdue_visits()].
#' @param thresholds Named list of amber/red limits for `pct_missing`,
#'   `pct_overdue` (overdue visits as a percentage of expected cycle
#'   visits) and `queries_per_100_records`.
#' @return One row per site.
#' @export
site_summary <- function(integrated, queries, as_of = Sys.Date(), overdue = NULL,
                         thresholds = list(pct_missing = c(3, 6),
                                           pct_overdue = c(5, 10),
                                           queries_per_100_records = c(5, 10))) {
  if (is.null(overdue)) overdue <- overdue_visits(integrated, as_of)
  enr <- site_enrollment(integrated, as_of)
  miss <- site_missing_data(integrated)
  qr <- site_query_rates(queries, integrated)
  od <- dplyr::count(overdue, .data$site_id, name = "overdue_visits")
  out <- dplyr::left_join(enr, miss[, c("site_id", "pct_missing")], by = "site_id")
  out <- dplyr::left_join(out, od, by = "site_id")
  out <- dplyr::left_join(out, qr[, c("site_id", "queries", "queries_per_patient",
                                      "queries_per_100_records")], by = "site_id")
  out$overdue_visits[is.na(out$overdue_visits)] <- 0L
  done <- integrated$visits[integrated$visits$visit != "SCR", ]
  done <- dplyr::count(done, .data$site_id, name = "cycle_visits_done")
  out <- dplyr::left_join(out, done, by = "site_id")
  out$cycle_visits_done[is.na(out$cycle_visits_done)] <- 0L
  out$pct_overdue <- round(100 * out$overdue_visits /
                             pmax(out$cycle_visits_done + out$overdue_visits, 1), 1)
  out$cycle_visits_done <- NULL
  rag <- function(x, lim) ifelse(is.na(x), NA, ifelse(x >= lim[2], 2L, ifelse(x >= lim[1], 1L, 0L)))
  score <- pmax(rag(out$pct_missing, thresholds$pct_missing),
                rag(out$pct_overdue, thresholds$pct_overdue),
                rag(out$queries_per_100_records, thresholds$queries_per_100_records),
                na.rm = TRUE)
  out$risk_flag <- c("Green", "Amber", "Red")[score + 1]
  out
}
