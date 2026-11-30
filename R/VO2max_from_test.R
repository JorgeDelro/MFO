#' \VOmax{} of a graded test, with maximality criteria
#'
#' Computes \VOmax{} as the highest mean \VO{} over `window` seconds of
#' consecutive records (as `MFO()` does from `db_graded`) and checks whether
#' the test was maximal. The value is labelled `"VO2max"` when \VO{} reached
#' a plateau, or, without a plateau, when both the RER and the heart-rate
#' criteria are met; otherwise it is labelled `"VO2peak"` (SPEC 14).
#'
#' The criteria and their default thresholds are the ones most often used in
#' the literature, not validated thresholds: Midgley, McNaughton, Polman and
#' Marchant (2007, Sports Med 37(12): 1019-1028,
#' \doi{10.2165/00007256-200737120-00002}, Table I) counted the criteria used
#' in 29 studies of Med Sci Sports Exerc 1993-94 (the survey of Howley,
#' Bassett and Welch 1995, Med Sci Sports Exerc 27(9): 1292-1301,
#' \doi{10.1249/00005768-199509000-00009}), 39 of 2005-06 and 207 of four
#' journals in 2005-06, and these were the most frequent. The label
#' `"VO2max"` therefore means "the usual criteria are met", not that a true
#' maximum was proven.
#'
#' Criteria (thresholds are arguments):
#' \itemize{
#' \item plateau: the mean \VO{} of the final stage is at most
#'   `plateau_threshold` ml/min above that of the previous stage (150 ml/min,
#'   from Taylor et al. 1955 as reported by Howley et al. 1995; the most
#'   frequent plateau threshold in Midgley et al. 2007, Table I). Stages are
#'   runs of equal `Load` above 0, each averaged over its last `window` s; the
#'   final stage is the last one at the highest load, so rest pauses (load 0)
#'   and a recovery after it are ignored. Without a `Load` column the
#'   criterion is not evaluated.
#' \item RER: the highest `window`-s mean RER is at least `RER_threshold`
#'   (1.10, the most frequent RER criterion in Midgley et al. 2007, Table I).
#' \item HR: the highest `window`-s mean HR is within 10 bpm of the predicted
#'   HRmax, that is at least HRmax - 10 bpm (`hr_criterion = "within_10_bpm"`;
#'   the +/-10 bpm of Midgley et al., Table I, is read here as peak HR >= predicted
#'   HRmax - 10, so a peak HR above the prediction also meets it;
#'   the most frequent HR criterion in Midgley et al. 2007, Table I), or at
#'   least `hr_percent` \% of it (`"percent"`, 90 \% by default, the next
#'   most frequent). Needs `age`; without it the criterion is not evaluated
#'   and a warning says so.
#' }
#' Predicted HRmax: `"tanaka"` 208 - 0.7 x age (default; Tanaka, Monahan and
#' Seals 2001, J Am Coll Cardiol 37(1): 153-156,
#' \doi{10.1016/s0735-1097(00)01054-8}) or `"fox"` 220 - age, the equation
#' in common use that Tanaka et al. (2001) revisit.
#'
#' @param db_graded data frame of the graded test with `VO2` (ml/min) and,
#'   for the criteria, `RER`, `HR` (bpm) and `Load`.
#' @param step_time how often the data were collected (s).
#' @param window averaging window in seconds (default 30). If it is not a
#'   multiple of `step_time`, the number of records is rounded up and a
#'   message reports the effective window (as `vo2max_window` in [MFO()]).
#' @param age age in years, for the predicted HRmax (optional).
#' @param HRmax_formula `"tanaka"` (default) or `"fox"`.
#' @param plateau_threshold \VO{} increase between the last two stages below
#'   which there is a plateau, ml/min (default 150).
#' @param RER_threshold RER that the peak RER must reach (default 1.10).
#' @param hr_criterion heart-rate criterion: `"within_10_bpm"` (default),
#'   peak HR at least the predicted HRmax - 10 bpm; or `"percent"`, peak HR
#'   at least `hr_percent` \% of the predicted HRmax.
#' @param hr_percent percentage of the predicted HRmax for
#'   `hr_criterion = "percent"` (default 90).
#'
#' @return An object of class `MFO_VO2max`: a list with `VO2max` (ml/min),
#'   `type` (`"VO2max"` or `"VO2peak"`), `window` (effective, s),
#'   `window_requested`, `n_records`, `criteria` (a data frame with one row
#'   per criterion: `criterion`, `value`, `threshold`, `met`, `NA` when not
#'   evaluated; for HR, `value` and `threshold` are in bpm with
#'   `"within_10_bpm"` and in \% of the predicted HRmax with `"percent"`),
#'   `hr_criterion`, `HRmax_predicted`, `HRmax_formula`, `age` and `HR_peak`
#'   (highest mean HR over the same window as \VOmax{}, bpm; `NA` without HR).
#'   It can be passed to [MFO()] as `VO2max`.
#'
#' @seealso [MFO()]
#'
#' @export
#'
#' @examples
#' data(VO2max_df, package = "MFO")
#' VO2max_from_test(VO2max_df, step_time = 20, age = 30)
VO2max_from_test <- function(db_graded,
                             step_time,
                             window = 30,
                             age = NULL,
                             HRmax_formula = c("tanaka", "fox"),
                             plateau_threshold = 150,
                             RER_threshold = 1.10,
                             hr_criterion = c("within_10_bpm", "percent"),
                             hr_percent = 90) {
  .vo2max_test(db_graded, step_time, window, age, match.arg(HRmax_formula),
               plateau_threshold, RER_threshold, match.arg(hr_criterion),
               hr_percent, warn_age = TRUE)
}


#' @export
print.MFO_VO2max <- function(x, ...) {
  cat(sprintf("<MFO_VO2max> %s = %.1f ml/min (highest %g-s mean)\n",
              x$type, x$VO2max, x$window))
  for (i in seq_len(nrow(x$criteria))) {
    cr <- x$criteria[i, ]
    status <- if (is.na(cr$met)) "not evaluated" else if (cr$met) "met" else "not met"
    cat(sprintf("  %-8s %-14s value %s, threshold %s\n", cr$criterion, status,
                format(round(cr$value, 3)), format(cr$threshold)))
  }
  invisible(x)
}


# Core of VO2max_from_test(); MFO() calls it with warn_age = FALSE and gives
# a once-per-session message instead, so batches are not flooded
.vo2max_test <- function(db_graded, step_time, window, age, HRmax_formula,
                         plateau_threshold, RER_threshold, hr_criterion,
                         hr_percent, warn_age = TRUE) {
  if (!is.numeric(hr_percent) || length(hr_percent) != 1 || is.na(hr_percent) ||
      hr_percent <= 0 || hr_percent > 100) {
    stop("hr_percent must be a single percentage between 0 and 100.", call. = FALSE)
  }
  db_graded <- data.frame(db_graded)
  est <- .vo2max_rolling(db_graded[["VO2"]], step_time = step_time, window = window)
  n <- est$n_records

  # Plateau: the final stage (last run at the highest load) against the
  # previous stage with load > 0, each averaged over its last n records.
  # Recovery after the final stage and rest pauses (load 0) are skipped.
  plateau <- NA_real_
  load <- suppressWarnings(as.numeric(db_graded[["Load"]]))
  if (length(load) > 0 && sum(!is.na(load)) > 0) {
    stage <- cumsum(c(TRUE, diff(ifelse(is.na(load), -Inf, load)) != 0))
    stage_load <- tapply(load, stage, function(x) x[1])
    ok <- !is.na(stage_load) & stage_load > 0
    final <- max(which(ok & stage_load == max(stage_load[ok])))
    previous <- which(ok & seq_along(stage_load) < final)
    if (length(previous) > 0) {
      stage_mean <- vapply(c(max(previous), final), function(k) {
        v <- db_graded$VO2[stage == k]
        mean(utils::tail(v, n), na.rm = TRUE)
      }, numeric(1))
      plateau <- stage_mean[2] - stage_mean[1]
    }
  }

  peak_RER <- .rolling_max(db_graded[["RER"]], n)
  peak_HR <- .rolling_max(db_graded[["HR"]], n)
  HRmax_pred <- NA_real_
  HR_value <- NA_real_
  HR_threshold <- NA_real_
  if (is.null(age)) {
    if (warn_age) {
      warning("age not given: the heart-rate criterion of VO2max is not evaluated.",
              call. = FALSE)
    }
  } else {
    if (!is.numeric(age) || length(age) != 1 || is.na(age) || age <= 0) {
      stop("age must be a single positive number of years.", call. = FALSE)
    }
    HRmax_pred <- switch(HRmax_formula, tanaka = 208 - 0.7 * age, fox = 220 - age)
    if (hr_criterion == "within_10_bpm") {
      HR_value <- peak_HR
      HR_threshold <- HRmax_pred - 10
    } else {
      HR_value <- 100 * peak_HR / HRmax_pred
      HR_threshold <- hr_percent
    }
  }

  # inclusive thresholds (<= 150, >= 1.10) with a tolerance, so that a
  # rolling mean equal to the threshold up to rounding meets it
  eps <- sqrt(.Machine$double.eps)
  criteria <- data.frame(
    criterion = c("plateau", "RER", "HR"),
    value = c(plateau, peak_RER, HR_value),
    threshold = c(plateau_threshold, RER_threshold, HR_threshold),
    met = c(plateau <= plateau_threshold + eps, peak_RER >= RER_threshold - eps,
            HR_value >= HR_threshold - eps),
    stringsAsFactors = FALSE
  )
  met <- function(k) isTRUE(criteria$met[criteria$criterion == k])
  type <- if (met("plateau") || (met("RER") && met("HR"))) "VO2max" else "VO2peak"

  structure(list(VO2max = est$VO2max, type = type, window = est$window,
                 window_requested = window, n_records = n, criteria = criteria,
                 hr_criterion = hr_criterion, HRmax_predicted = HRmax_pred, HRmax_formula = HRmax_formula,
                 age = age, HR_peak = peak_HR),
            class = "MFO_VO2max")
}


# Highest mean of n consecutive records; NA if the column is missing or has
# no run of n records without NA
.rolling_max <- function(x, n) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) < n) return(NA_real_)
  r <- stats::filter(x, rep(1 / n, n), sides = 1)
  if (all(is.na(r))) return(NA_real_)
  max(r, na.rm = TRUE)
}
