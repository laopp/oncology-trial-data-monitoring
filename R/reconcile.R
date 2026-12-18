#' Reconcile records between two data sources
#'
#' Generic record-level comparison of two tables that should describe the
#' same entities, for example the EDC and an external system. Rows are
#' matched on `by`; for matched rows the `compare` columns are compared.
#'
#' @param x,y Data frames to compare.
#' @param by Key columns present in both.
#' @param compare Columns to compare for matched records.
#' @param x_name,y_name Labels for the two sources used in the output.
#' @param date_tolerance Allowed absolute difference, in days, for `Date`
#'   columns before they count as a mismatch.
#' @return A tibble with the keys, a `status` column (`"Match"`,
#'   `"Mismatch"`, `"Missing in <y_name>"`, `"Missing in <x_name>"`), a
#'   `discrepancy` column naming the differing fields, and both sources'
#'   values (suffixed with the source names).
#' @examples
#' a <- data.frame(id = c(1, 2, 3), arm = c("A", "B", "A"))
#' b <- data.frame(id = c(1, 2, 4), arm = c("A", "A", "B"))
#' reconcile_records(a, b, by = "id", compare = "arm", "EDC", "IRT")
#' @export
reconcile_records <- function(x, y, by, compare, x_name = "x", y_name = "y",
                              date_tolerance = 0) {
  sx <- paste0("_", x_name)
  sy <- paste0("_", y_name)
  x <- x[, c(by, compare), drop = FALSE]
  y <- y[, c(by, compare), drop = FALSE]
  x$.in_x <- TRUE
  y$.in_y <- TRUE
  m <- dplyr::full_join(x, y, by = by, suffix = c(sx, sy))
  in_x <- !is.na(m$.in_x)
  in_y <- !is.na(m$.in_y)
  disc <- rep("", nrow(m))
  for (col in compare) {
    a <- m[[paste0(col, sx)]]
    b <- m[[paste0(col, sy)]]
    if (inherits(a, "Date") && inherits(b, "Date")) {
      diff <- abs(as.numeric(a - b))
      neq <- (is.na(a) != is.na(b)) | (!is.na(diff) & diff > date_tolerance)
    } else {
      a <- as.character(a); b <- as.character(b)
      neq <- (is.na(a) != is.na(b)) | (!is.na(a) & !is.na(b) & a != b)
    }
    neq <- neq & in_x & in_y
    disc[neq] <- ifelse(disc[neq] == "", col, paste(disc[neq], col, sep = ", "))
  }
  status <- ifelse(!in_y, paste("Missing in", y_name),
            ifelse(!in_x, paste("Missing in", x_name),
            ifelse(disc != "", "Mismatch", "Match")))
  m$.in_x <- NULL
  m$.in_y <- NULL
  out <- tibble::as_tibble(cbind(m[by], status = status, discrepancy = disc,
                                 m[setdiff(names(m), by)]))
  out[order(out$status == "Match", out[[by[1]]]), ]
}

#' Reconcile EDC enrollment with the randomization system (IRT)
#'
#' Compares randomized patients in the EDC with the IRT export on site,
#' randomization date and treatment arm.
#'
#' @param enrollment Cleaned EDC enrollment data.
#' @param irt Cleaned IRT data.
#' @return Reconciliation tibble (see [reconcile_records()]).
#' @export
reconcile_enrollment <- function(enrollment, irt) {
  edc <- enrollment[!is.na(enrollment$randomization_date) |
                      enrollment$status %in% c("RANDOMIZED", "DISCONTINUED"), ]
  reconcile_records(edc, irt, by = "patient_id",
                    compare = c("site_id", "randomization_date", "arm"),
                    x_name = "edc", y_name = "irt")
}

#' Reconcile serious adverse events between the EDC and the safety database
#'
#' Serious AEs recorded in the EDC are matched to safety database cases on
#' patient, AE term and occurrence number (the n-th event with that term
#' for that patient, in onset order), then onset dates are compared.
#'
#' @param adverse_events Cleaned EDC adverse events.
#' @param safety_db Cleaned safety database cases.
#' @param date_tolerance Allowed onset date difference in days.
#' @return Reconciliation tibble (see [reconcile_records()]).
#' @export
reconcile_sae <- function(adverse_events, safety_db, date_tolerance = 0) {
  edc <- adverse_events[!is.na(adverse_events$serious) & adverse_events$serious == "Y", ]
  edc <- data.frame(patient_id = edc$patient_id, site_id = edc$site_id,
                    ae_term = edc$ae_term, onset_date = edc$start_date)
  pv <- data.frame(patient_id = safety_db$patient_id, site_id = safety_db$site_id,
                   ae_term = safety_db$ae_term, onset_date = safety_db$onset_date)
  occ <- function(df) {
    df <- df[order(df$patient_id, df$ae_term, df$onset_date), ]
    df$occurrence <- stats::ave(seq_len(nrow(df)),
                                paste(df$patient_id, df$ae_term), FUN = seq_along)
    df
  }
  reconcile_records(occ(edc), occ(pv),
                    by = c("patient_id", "ae_term", "occurrence"),
                    compare = c("site_id", "onset_date"),
                    x_name = "edc", y_name = "safety_db",
                    date_tolerance = date_tolerance)
}
