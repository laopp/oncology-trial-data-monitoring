#' Integrate cleaned trial datasets
#'
#' Removes exact duplicate rows (duplicates are still reported by
#' [check_duplicates()]) and merges the datasets on patient ID, site ID and
#' visit:
#'
#' * `patients`: one row per patient, enrollment joined to demographics.
#' * `visit_level`: one row per patient visit, vital signs joined to the
#'   lab results (one column per test) and the patient's arm and
#'   randomization date, with the study day of the visit.
#'
#' @param clean Named list of cleaned datasets (see [clean_trial()]).
#' @return The de-duplicated input datasets plus `patients` and
#'   `visit_level`.
#' @export
integrate_trial <- function(clean) {
  dedup <- lapply(clean, function(df) dplyr::distinct(df))
  enr <- dedup$enrollment
  dem <- dedup$demographics
  dem <- dem[!duplicated(dem$patient_id), , drop = FALSE]

  patients <- dplyr::left_join(
    enr, dem[, setdiff(names(dem), c("site_id")), drop = FALSE],
    by = "patient_id"
  )

  labs <- dedup$labs
  labs <- labs[!duplicated(labs[, c("patient_id", "site_id", "visit", "test_code")]), ]
  lab_wide <- tidyr::pivot_wider(
    labs[, c("patient_id", "site_id", "visit", "test_code", "result")],
    names_from = "test_code", values_from = "result"
  )
  vis <- dedup$visits
  vis <- vis[!duplicated(vis[, c("patient_id", "site_id", "visit")]), ]
  visit_level <- dplyr::left_join(vis, lab_wide,
                                  by = c("patient_id", "site_id", "visit"))
  visit_level <- dplyr::left_join(
    visit_level,
    enr[, c("patient_id", "site_id", "arm", "consent_date", "randomization_date")],
    by = c("patient_id", "site_id")
  )
  visit_level$study_day <- as.integer(visit_level$visit_date -
                                        visit_level$randomization_date) + 1L

  dedup$patients <- patients
  dedup$visit_level <- visit_level
  dedup
}
