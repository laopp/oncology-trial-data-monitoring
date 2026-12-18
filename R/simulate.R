#' Protocol visit schedule
#'
#' Scheduled visits for the mock study: screening, then day 1 of each
#' 21-day treatment cycle. `day` is the study day of the target date
#' (randomization = day 1) and `window` the allowed deviation in days.
#'
#' @export
visit_schedule <- tibble::tibble(
  visit = c("SCR", paste0("C", 1:8, "D1")),
  day = c(-14L, 1L + 21L * (0:7)),
  window = c(14L, 0L, rep(3L, 7)),
  label = c("Screening", paste("Cycle", 1:8, "Day 1"))
)

#' Site reference data for the mock study
#'
#' @export
trial_sites <- tibble::tibble(
  site_id = sprintf("S%03d", 101:108),
  country = c("US", "US", "UK", "DE", "FR", "ES", "US", "IT"),
  date_style = c("iso", "iso", "dmy", "dmy", "dmy", "sas", "iso", "sas"),
  lab_units = c("conventional", "conventional", "conventional", "si",
                "conventional", "conventional", "conventional", "si"),
  enroll_weight = c(1.4, 1.2, 1.0, 1.0, 0.9, 0.8, 0.35, 1.0),
  data_quality = c(0.98, 0.97, 0.96, 0.95, 0.95, 0.93, 0.96, 0.82)
)

format_by_style <- function(d, style) {
  out <- character(length(d))
  for (i in seq_along(d)) {
    if (is.na(d[i])) { out[i] <- NA_character_; next }
    out[i] <- switch(style[i],
      iso = format(d[i], "%Y-%m-%d"),
      dmy = format(d[i], "%d/%m/%Y"),
      sas = paste0(format(d[i], "%d"),
                   toupper(month.abb[as.integer(format(d[i], "%m"))]),
                   format(d[i], "%Y")))
  }
  out
}

#' Simulate a messy mock oncology trial
#'
#' Generates synthetic source data for a two-arm oncology study, shaped like
#' exports from an EDC system plus two external systems used for
#' reconciliation. No real patient data are involved.
#'
#' The data deliberately contain the problems that clinical data monitoring
#' has to catch: mixed date formats by site, mixed lab units, inconsistent
#' category coding, missing-value codes, duplicate records, invalid and
#' illogical dates, out-of-range values, missed visits, and discrepancies
#' between the EDC and the external systems. Every injected problem is
#' recorded in the `"issue_log"` attribute of the result.
#'
#' @param n_patients Number of screened patients.
#' @param study_start First possible screening date.
#' @param as_of Data cut-off date.
#' @param seed Random seed, for reproducibility.
#' @param inject_issues Logical; if `FALSE`, returns clean-but-raw data
#'   (dates still formatted by site, units still mixed) without injected
#'   errors.
#' @return A named list of character data frames: `demographics`,
#'   `enrollment`, `visits`, `labs`, `adverse_events` (EDC), `irt`
#'   (randomization system) and `safety_db` (pharmacovigilance SAE cases).
#' @examples
#' raw <- simulate_trial(n_patients = 60, seed = 1)
#' names(raw)
#' head(attr(raw, "issue_log"))
#' @export
simulate_trial <- function(n_patients = 240,
                           study_start = as.Date("2024-01-15"),
                           as_of = as.Date("2025-06-30"),
                           seed = 2024,
                           inject_issues = TRUE) {
  set.seed(seed)
  sites <- trial_sites
  study_start <- as.Date(study_start)
  as_of <- as.Date(as_of)
  span <- as.integer(as_of - study_start) - 45L

  # ---- enrollment -------------------------------------------------------
  site_of <- sample(sites$site_id, n_patients, replace = TRUE,
                    prob = sites$enroll_weight)
  # slow site starts late
  scr_offset <- sample(0:span, n_patients, replace = TRUE)
  late <- site_of == "S107"
  scr_offset[late] <- sample(round(span * 0.6):span, sum(late), replace = TRUE)
  ord <- order(site_of, scr_offset)
  site_of <- site_of[ord]
  scr_offset <- scr_offset[ord]
  patient_id <- stats::ave(seq_along(site_of), site_of, FUN = seq_along)
  patient_id <- sprintf("%s-%03d", site_of, patient_id)
  site_idx <- match(site_of, sites$site_id)

  screening_date <- study_start + scr_offset
  consent_date <- screening_date - sample(0:3, n_patients, replace = TRUE)
  randomized <- stats::runif(n_patients) > 0.18
  rand_date <- screening_date + sample(7:25, n_patients, replace = TRUE)
  rand_date[!randomized] <- NA
  # patients screened very recently may still be in screening
  in_screening <- randomized & rand_date > as_of
  randomized[in_screening] <- FALSE
  rand_date[in_screening] <- NA
  status <- ifelse(randomized, "RANDOMIZED",
                   ifelse(in_screening, "SCREENING", "SCREEN FAILED"))
  arm <- ifelse(randomized, sample(c("ARM A", "ARM B"), n_patients, TRUE), NA)

  ttd <- round(stats::rexp(n_patients, 1 / 280))
  disc_date <- rand_date + ttd
  discontinued <- randomized & disc_date <= as_of
  disc_date[!discontinued] <- NA
  disc_reason <- ifelse(discontinued,
    sample(c("PROGRESSIVE DISEASE", "ADVERSE EVENT", "WITHDRAWAL BY SUBJECT",
             "DEATH", "PHYSICIAN DECISION"), n_patients, TRUE,
           prob = c(0.55, 0.15, 0.12, 0.08, 0.10)), NA)
  status[discontinued] <- "DISCONTINUED"

  enrollment <- data.frame(
    patient_id, site_id = site_of,
    consent_date, screening_date, status,
    randomization_date = rand_date, arm,
    discontinuation_date = disc_date,
    discontinuation_reason = disc_reason,
    stringsAsFactors = FALSE
  )

  # ---- demographics -----------------------------------------------------
  age <- pmin(pmax(round(stats::rnorm(n_patients, 63, 9)), 24), 86)
  birth_date <- screening_date - round(age * 365.25) -
    sample(1:360, n_patients, replace = TRUE)
  demographics <- data.frame(
    patient_id, site_id = site_of,
    birth_date, age,
    sex = sample(c("M", "F"), n_patients, TRUE, prob = c(0.56, 0.44)),
    race = sample(c("WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN", "OTHER"),
                  n_patients, TRUE, prob = c(0.68, 0.17, 0.10, 0.05)),
    country = sites$country[site_idx],
    tumor_type = "NSCLC",
    stage = sample(c("IIIB", "IIIC", "IV"), n_patients, TRUE,
                   prob = c(0.2, 0.15, 0.65)),
    ecog_baseline = sample(0:1, n_patients, TRUE, prob = c(0.45, 0.55)),
    stringsAsFactors = FALSE
  )

  # ---- visits -----------------------------------------------------------
  vis <- list()
  for (i in which(randomized)) {
    end_i <- min(c(disc_date[i], as_of), na.rm = TRUE)
    q <- sites$data_quality[site_idx[i]]
    vis[[length(vis) + 1]] <- data.frame(
      patient_id = patient_id[i], site_id = site_of[i], visit = "SCR",
      visit_date = screening_date[i], stringsAsFactors = FALSE)
    for (v in 2:nrow(visit_schedule)) {
      target <- rand_date[i] + visit_schedule$day[v] - 1L
      if (target > end_i) break
      # recent visits at low-quality sites are often not yet entered
      lag_days <- as.integer(as_of - target)
      p_missing <- (1 - q) * 0.5 + ifelse(lag_days < 45, (1 - q) * 5, 0)
      if (v > 2 && stats::runif(1) < p_missing) next
      shift <- if (stats::runif(1) < 0.05) sample(5:10, 1) else sample(-2:2, 1)
      if (v == 2) shift <- 0L
      vd <- target + shift
      if (vd > as_of) next
      vis[[length(vis) + 1]] <- data.frame(
        patient_id = patient_id[i], site_id = site_of[i],
        visit = visit_schedule$visit[v], visit_date = vd,
        stringsAsFactors = FALSE)
    }
  }
  visits <- do.call(rbind, vis)
  nv <- nrow(visits)
  visits$weight_kg <- round(stats::rnorm(nv, 72, 13), 1)
  visits$sbp <- round(stats::rnorm(nv, 128, 14))
  visits$dbp <- round(stats::rnorm(nv, 78, 9))
  visits$ecog <- sample(0:2, nv, TRUE, prob = c(0.4, 0.5, 0.1))

  # ---- labs -------------------------------------------------------------
  tests <- data.frame(
    test_code = c("HGB", "PLT", "ANC", "ALT", "CREAT"),
    mean = c(12.6, 240, 4.2, 26, 0.9),
    sd = c(1.5, 60, 1.4, 12, 0.2),
    unit_conv = c("g/dL", "10^9/L", "10^9/L", "U/L", "mg/dL"),
    unit_si = c("g/L", "10^9/L", "10^9/L", "U/L", "umol/L"),
    si_factor = c(10, 1, 1, 1, 88.4),
    stringsAsFactors = FALSE
  )
  lab_rows <- visits[rep(seq_len(nv), each = nrow(tests)),
                     c("patient_id", "site_id", "visit", "visit_date")]
  names(lab_rows)[4] <- "lab_date"
  ti <- rep(seq_len(nrow(tests)), times = nv)
  lab_rows$test_code <- tests$test_code[ti]
  val <- pmax(stats::rnorm(length(ti), tests$mean[ti], tests$sd[ti]),
              tests$mean[ti] * 0.15)
  si <- sites$lab_units[match(lab_rows$site_id, sites$site_id)] == "si"
  val[si] <- val[si] * tests$si_factor[ti][si]
  lab_rows$result <- signif(val, 3)
  lab_rows$unit <- ifelse(si, tests$unit_si[ti], tests$unit_conv[ti])
  labs <- lab_rows
  rownames(labs) <- NULL

  # ---- adverse events ---------------------------------------------------
  ae_terms <- c("Fatigue", "Nausea", "Anaemia", "Neutropenia", "Diarrhoea",
                "Rash", "Decreased appetite", "Pneumonitis", "Peripheral neuropathy",
                "Alanine aminotransferase increased", "Pyrexia", "Thrombocytopenia")
  aes <- list()
  for (i in which(randomized)) {
    end_i <- min(c(disc_date[i], as_of), na.rm = TRUE)
    days_on <- as.integer(end_i - rand_date[i])
    if (days_on < 1) next
    k <- stats::rpois(1, 0.6 + days_on / 90)
    if (k == 0) next
    start <- rand_date[i] + sample(0:days_on, k, replace = TRUE)
    grade <- sample(1:5, k, TRUE, prob = c(0.45, 0.33, 0.17, 0.04, 0.01))
    dur <- sample(2:40, k, replace = TRUE)
    end <- start + dur
    ongoing <- end > as_of | stats::runif(k) < 0.12
    end[ongoing] <- NA
    outcome <- ifelse(grade == 5, "FATAL",
               ifelse(ongoing, "NOT RECOVERED", "RECOVERED"))
    end[grade == 5] <- start[grade == 5]
    aes[[length(aes) + 1]] <- data.frame(
      patient_id = patient_id[i], site_id = site_of[i],
      ae_term = sample(ae_terms, k, replace = TRUE),
      start_date = start, end_date = end, grade = grade,
      serious = ifelse(grade >= 4 | (grade == 3 & stats::runif(k) < 0.4), "Y", "N"),
      related = sample(c("Y", "N"), k, TRUE, prob = c(0.55, 0.45)),
      outcome = outcome, stringsAsFactors = FALSE)
  }
  adverse_events <- do.call(rbind, aes)
  adverse_events$ae_seq <- stats::ave(seq_len(nrow(adverse_events)),
                                      adverse_events$patient_id, FUN = seq_along)
  adverse_events <- adverse_events[, c("patient_id", "site_id", "ae_seq",
                                       setdiff(names(adverse_events),
                                               c("patient_id", "site_id", "ae_seq")))]

  # ---- external systems -------------------------------------------------
  irt <- enrollment[randomized, c("patient_id", "site_id",
                                  "randomization_date", "arm")]
  sae <- adverse_events[adverse_events$serious == "Y", ]
  safety_db <- data.frame(
    case_id = sprintf("PV-%05d", seq_len(nrow(sae)) + 10000),
    patient_id = sae$patient_id, site_id = sae$site_id,
    ae_term = sae$ae_term, onset_date = sae$start_date,
    stringsAsFactors = FALSE)

  issues <- list()
  log_issue <- function(dataset, patient_id, issue) {
    issues[[length(issues) + 1]] <<- data.frame(
      dataset = dataset, patient_id = patient_id, issue = issue,
      stringsAsFactors = FALSE)
  }

  if (inject_issues) {
    pick <- function(n, k) sample(seq_len(n), min(k, n))
    # reconciliation discrepancies (on Date objects, before formatting)
    i <- pick(nrow(irt), 3)
    irt$arm[i] <- ifelse(irt$arm[i] == "ARM A", "ARM B", "ARM A")
    log_issue("irt", irt$patient_id[i], "arm differs from EDC")
    i <- setdiff(pick(nrow(irt), 6), i)[1:3]
    irt$randomization_date[i] <- irt$randomization_date[i] + c(1, -2, 3)
    log_issue("irt", irt$patient_id[i], "randomization date differs from EDC")
    i <- pick(nrow(irt), 1)
    log_issue("irt", irt$patient_id[i], "randomized in EDC but missing in IRT")
    irt <- irt[-i, ]
    irt <- rbind(irt, data.frame(patient_id = "S105-099", site_id = "S105",
                                 randomization_date = as_of - 20,
                                 arm = "ARM A", stringsAsFactors = FALSE))
    log_issue("irt", "S105-099", "randomized in IRT but missing in EDC")

    i <- pick(nrow(safety_db), 2)
    log_issue("safety_db", safety_db$patient_id[i], "SAE in EDC not reported to safety database")
    safety_db <- safety_db[-i, ]
    i <- pick(nrow(safety_db), 2)
    safety_db$onset_date[i] <- safety_db$onset_date[i] + c(4, -6)
    log_issue("safety_db", safety_db$patient_id[i], "SAE onset date differs from EDC")
    j <- which(randomized)[5]
    safety_db <- rbind(safety_db, data.frame(
      case_id = "PV-19999", patient_id = patient_id[j], site_id = site_of[j],
      ae_term = "Febrile neutropenia", onset_date = rand_date[j] + 30,
      stringsAsFactors = FALSE))
    log_issue("safety_db", patient_id[j], "SAE in safety database not in EDC")

    # illogical dates
    i <- pick(nrow(visits), 3)
    visits$visit_date[i] <- as_of + c(15, 40, 90)
    log_issue("visits", visits$patient_id[i], "visit date after data cut-off")
    cyc <- which(visits$visit == "C2D1")
    i <- sample(cyc, 2)
    p <- match(visits$patient_id[i], enrollment$patient_id)
    visits$visit_date[i] <- enrollment$consent_date[p] - c(3, 10)
    log_issue("visits", visits$patient_id[i], "visit date before informed consent")
    i <- which(!is.na(adverse_events$end_date))
    i <- sample(i, 4)
    adverse_events$end_date[i] <- adverse_events$start_date[i] - c(2, 5, 1, 9)
    log_issue("adverse_events", adverse_events$patient_id[i], "AE end date before start date")
    i <- which(!is.na(enrollment$randomization_date))[c(3, 17)]
    enrollment$randomization_date[i] <- enrollment$consent_date[i] - 5
    log_issue("enrollment", enrollment$patient_id[i], "randomization before informed consent")
  }

  # ---- format dates by site convention ---------------------------------
  style_of <- function(site) sites$date_style[match(site, sites$site_id)]
  for (col in c("consent_date", "screening_date", "randomization_date",
                "discontinuation_date")) {
    enrollment[[col]] <- format_by_style(enrollment[[col]], style_of(enrollment$site_id))
  }
  demographics$birth_date <- format_by_style(demographics$birth_date,
                                             style_of(demographics$site_id))
  visits$visit_date <- format_by_style(visits$visit_date, style_of(visits$site_id))
  labs$lab_date <- format_by_style(labs$lab_date, style_of(labs$site_id))
  for (col in c("start_date", "end_date")) {
    adverse_events[[col]] <- format_by_style(adverse_events[[col]],
                                             style_of(adverse_events$site_id))
  }
  irt$randomization_date <- format(irt$randomization_date, "%Y-%m-%d")
  safety_db$onset_date <- format(safety_db$onset_date, "%d-%b-%Y")
  safety_db$onset_date <- toupper(safety_db$onset_date)

  to_chr <- function(df) {
    df[] <- lapply(df, function(x) { x <- as.character(x); x })
    rownames(df) <- NULL
    df
  }
  out <- lapply(list(demographics = demographics, enrollment = enrollment,
                     visits = visits, labs = labs,
                     adverse_events = adverse_events, irt = irt,
                     safety_db = safety_db), to_chr)

  if (inject_issues) {
    d <- out$demographics
    # inconsistent category coding
    i <- pick(nrow(d), round(nrow(d) * 0.35))
    d$sex[i] <- ifelse(d$sex[i] == "M",
                       sample(c("Male", "male", " M"), length(i), TRUE),
                       sample(c("Female", "female", "f "), length(i), TRUE))
    i <- pick(nrow(d), round(nrow(d) * 0.1))
    d$stage[i] <- paste("Stage", d$stage[i])
    # unparseable / impossible date
    i <- pick(nrow(d), 2)
    d$birth_date[i] <- c("1958-02-30", "31/13/1961")
    log_issue("demographics", d$patient_id[i], "invalid birth date")
    # age inconsistent with birth date
    i <- setdiff(pick(nrow(d), 6), i)[1:2]
    d$age[i] <- as.character(as.numeric(d$age[i]) + c(12, -9))
    log_issue("demographics", d$patient_id[i], "age inconsistent with birth date")
    # out-of-range age
    i <- setdiff(pick(nrow(d), 8), i)[1]
    d$age[i] <- "17"
    log_issue("demographics", d$patient_id[i], "age outside eligibility range")
    # missing codes
    i <- pick(nrow(d), 6)
    d$race[i] <- sample(c("UNK", "", "Not done"), length(i), TRUE)
    # duplicate record
    i <- pick(nrow(d), 2)
    log_issue("demographics", d$patient_id[i], "duplicate record")
    d <- rbind(d, d[i, ])
    # badly formatted IDs
    i <- pick(nrow(d), 3)
    d$patient_id[i] <- paste0(" ", tolower(d$patient_id[i]))
    out$demographics <- d

    v <- out$visits
    q <- sites$data_quality[match(v$site_id, sites$site_id)]
    for (col in c("weight_kg", "sbp", "dbp", "ecog")) {
      miss <- stats::runif(nrow(v)) > (q + 0.02)
      v[[col]][miss] <- sample(c("", "ND", "UNK", "-99"), sum(miss), TRUE)
    }
    i <- pick(nrow(v), 4)
    v$dbp[i] <- as.character(as.numeric(v$sbp[i]) + 10)
    v$dbp[i][is.na(v$dbp[i])] <- "150"
    log_issue("visits", v$patient_id[i], "diastolic BP >= systolic BP")
    i <- pick(nrow(v), 3)
    v$weight_kg[i] <- c("720", "7.1", "350")
    log_issue("visits", v$patient_id[i], "weight out of plausible range")
    i <- pick(nrow(v), 4)
    log_issue("visits", v$patient_id[i], "duplicate record")
    v <- rbind(v, v[i, ])
    i <- pick(nrow(v), 6)
    v$visit[i] <- tolower(v$visit[i])
    out$visits <- v

    l <- out$labs
    q <- sites$data_quality[match(l$site_id, sites$site_id)]
    miss <- stats::runif(nrow(l)) > (q + 0.03)
    l$result[miss] <- sample(c("", "ND", "NOT DONE"), sum(miss), TRUE)
    i <- pick(nrow(l), round(nrow(l) * 0.15))
    l$unit[i] <- tolower(l$unit[i])
    i <- which(l$test_code == "PLT")
    i <- sample(i, round(length(i) * 0.2))
    l$unit[i] <- "x10^9/L"
    i <- which(l$test_code == "HGB")[1:2]
    l$unit[i] <- "mg/mL"
    log_issue("labs", l$patient_id[i], "unrecognised lab unit")
    i <- which(l$test_code == "ALT" & !is.na(suppressWarnings(as.numeric(l$result))))
    i <- sample(i, 3)
    l$result[i] <- c("-5", "9999", "0")
    log_issue("labs", l$patient_id[i], "lab result out of plausible range")
    i <- pick(nrow(l), 5)
    log_issue("labs", l$patient_id[i], "duplicate record")
    l <- rbind(l, l[i, ])
    out$labs <- l

    a <- out$adverse_events
    i <- which(a$serious == "Y")
    a$serious[i] <- sample(c("Y", "Yes", "YES"), length(i), TRUE)
    i <- which(a$serious == "N")
    a$serious[i] <- sample(c("N", "No", "no"), length(i), TRUE)
    i <- pick(nrow(a), 2)
    a$grade[i] <- c("7", "0")
    log_issue("adverse_events", a$patient_id[i], "invalid CTCAE grade")
    i <- which(a$grade %in% c("1", "2") & a$outcome != "FATAL")[1]
    a$outcome[i] <- "FATAL"
    log_issue("adverse_events", a$patient_id[i], "fatal outcome with non-fatal grade")
    i <- which(a$grade == "4")[1:2]
    i <- i[!is.na(i)]
    a$serious[i] <- "N"
    log_issue("adverse_events", a$patient_id[i], "grade 4 AE not marked serious")
    i <- pick(nrow(a), 3)
    a$ae_term[i] <- toupper(a$ae_term[i])
    i <- pick(nrow(a), 3)
    log_issue("adverse_events", a$patient_id[i], "duplicate record")
    a <- rbind(a, a[i, ])
    out$adverse_events <- a

    e <- out$enrollment
    i <- which(e$status == "RANDOMIZED")[c(4, 9)]
    e$status[i] <- c("Randomized", "randomised")
    out$enrollment <- e
  }

  out <- lapply(out, function(df) { rownames(df) <- NULL; tibble::as_tibble(df) })
  issue_log <- if (length(issues)) do.call(rbind, issues) else
    data.frame(dataset = character(), patient_id = character(), issue = character())
  attr(out, "issue_log") <- tibble::as_tibble(issue_log)
  attr(out, "as_of") <- as_of
  out
}
