
#' Maximal Fat Oxidation & Fatmax Function
#'
#' Calculate Maximal Fat Oxidation (MFO), the exercise intensity that elicits
#' MFO (Fatmax), the Fatmax zone, and the crossover point. Supports multiple
#' methods to locate MFO (P3, P2, MV, MRER) and stoichiometric equations
#' (Frayn, Jeukendrup, Peronnet).
#'
#' @param step_time how often the data was collected (in seconds).
#' @param db_MFO database containing MFO test. An optional `Load` column (W or
#'        km/h, in the unit of `protocol`) is averaged per step like \VO{} and gives
#'        Fatmax and the Fatmax zone in load units.
#' @param db_basal database containing basal test.
#' @param db_graded database containing incremental exercise test (optional if \VOmax{} provided).
#'        \VOmax{} is the highest mean \VO{} over `vo2max_window` seconds of consecutive records.
#' @param cv_var variable to estimate coefficient of variation. Can be: "VO2", "VCO2" or "RER".
#' @param author author to estimate MFO. Can be: "Frayn", "Jeukendrup" or "Peronnet".
#'        "Jeukendrup" warns when an exercise step is outside 40-75 \% \VOmax{}, the range
#'        of Jeukendrup & Wallis (2005, Table 5); the resting row never warns.
#' @param VO2max \VOmax{} can be passed directly (ml/min) instead of using db_graded,
#'        or as the result of [VO2max_from_test()] (to set its thresholds or HRmax
#'        equation). If both are given, `VO2max` is used as is and `db_graded` is
#'        ignored with a warning.
#' @param method method to locate MFO and Fatmax: "P3" (3rd-degree polynomial, default),
#'        "P2" (2nd-degree polynomial), "MV" (measured values) or "MRER" (RER method).
#'        See the section *Methods*.
#' @param step_duration duration of each exercise step in seconds (default 180 = 3 min).
#' @param steady_state_duration duration of steady-state period to average within each step, in seconds (default 60).
#' @param RER_cutoff RER value above which steps are excluded (default NULL = no cutoff),
#'        as a number or by name, following Amaro-Gahete et al. (2019, Front Physiol
#'        10: 909, \doi{10.3389/fphys.2019.00909}):
#'        "classic" = 1.00 (Cheneviere et al. 2009 averaged only steps with RER <= 1.0);
#'        "safe" = 0.95, the end-of-test RER they recommend as safe to capture MFO;
#'        "sedentary" = 0.93 and "trained" = 0.90, the mean RER at MFO they report in
#'        those groups. Low cutoffs leave few steps (SPEC 4, 19 finding 2).
#' @param negative_FAT how to handle negative fat oxidation values: "truncate" (set to 0, default),
#'        "exclude" (remove from fitting), or "keep" (include in fitting).
#' @param body_mass body mass in kg (optional, for relative MFO calculation).
#' @param fat_free_mass fat-free mass in kg (optional, for FFM-relative MFO calculation).
#' @param HRmax maximum heart rate in bpm (optional, for Fatmax as \%HRmax).
#' @param vo2max_window averaging window in seconds for \VOmax{} from `db_graded` (default 30).
#'        If it is not a multiple of `step_time`, the number of records is rounded up
#'        (30 s with 20-s records uses 2 records = 40 s). See SPEC 9.5 and 14.
#' @param include_basal logical. If `TRUE`, the resting row (from `db_basal`) enters
#'        `MFO_db` as step 0 and is part of the curve fit, as in Montes de Oca et al.
#'        (2021, Eur J Sport Sci, \doi{10.1080/17461391.2020.1788650}). Default `FALSE`
#'        fits exercise steps only and reproduces v0.1.0/v0.2.0, which dropped the
#'        resting row. With `TRUE` the P3/P2 fit changes; the resting row has `HR = NA`
#'        and `Load = "basal"`. See SPEC 9.5.
#' @param energy_equivalents kcal per g used for `Kcal` and `x_Kcal`: "classic"
#'        (4 kcal/g CHO, 9 kcal/g FAT, as in v0.2.0) or "source" (values of the
#'        source of `author`: Peronnet & Massicotte 1991 for "Peronnet" and, as a
#'        package decision, "Frayn"; Jeukendrup & Wallis 2005, Table 5, for
#'        "Jeukendrup"). Default "classic" in 0.2.x; it will change to "source" in
#'        0.3.0, and a message says so once per session when the argument is not
#'        set. MFO and Fatmax (g/min) do not depend on it. See
#'        [substrate_oxidation()] and SPEC 19 (finding 1).
#' @param use_incomplete_step logical. Records left after the last complete step
#'        (fewer than `step_duration` s) always give a warning stating "X s of Y s".
#'        With `FALSE` (default, as in v0.2.0) they are dropped. With `TRUE` that
#'        incomplete step is used only if it lasts at least `steady_state_duration`;
#'        its last `steady_state_duration` s are averaged, as for complete steps,
#'        although \VO{} may not have reached its plateau. See SPEC 9.5.
#' @param min_steps minimum number of exercise steps recommended for the fit
#'        (default 6). A warning is given when fewer steps remain after
#'        `RER_cutoff` and `negative_FAT = "exclude"`; the resting row of
#'        `include_basal = TRUE` does not count. See SPEC 14.
#' @param protocol optional [MFO_protocol()] describing the test: step
#'        durations (equal or variable), averaged segment, load and mode. If
#'        given, `step_duration` and `steady_state_duration` are not used (a
#'        warning says so if they were also supplied). Default `NULL` builds
#'        `MFO_protocol("step", step_duration, steady_state_duration)`, which
#'        gives the same results as v0.2.1. See SPEC 14.
#' @param age age in years (optional), for the heart-rate criterion of
#'        [VO2max_from_test()] when \VOmax{} comes from `db_graded`. Without it that
#'        criterion is not evaluated and a message says so once per session.
#' @param ci `"none"` (default), `"parametric"` or `"bootstrap"`: percentile
#'        intervals of the fit for MFO, Fatmax, the Fatmax zone and Fatmax in
#'        load units (see *Fit uncertainty*). `TRUE` means `"parametric"`, the
#'        recommended one. Not available for `method = "MV"`. Their coverage by
#'        method, number of steps and noise is in `vignette("validation")`.
#' @param B number of bootstrap replicates (default 2000).
#' @param conf confidence level of the intervals (default 0.95).
#' @param seed optional integer for reproducible intervals; the random state
#'        of the session is restored afterwards.
#' @param show_ci logical; with `ci = "bootstrap"`, show the interval in the
#'        plot subtitle and Fatmax's as a grey band (default `TRUE`).
#'
#' @section Fit uncertainty:
#' The curve is refitted to B replicates made of the fitted values plus new
#' errors (SPEC 13.1), and the interval is the percentile one.
#' \itemize{
#' \item `ci = "parametric"` (also `ci = TRUE`): for each replicate the error
#'   variance is drawn from its posterior, sigma^2 ~ Inv-chi^2(n - p, s^2) with
#'   s^2 = RSS / (n - p), and the errors are normal with that sigma. This is
#'   the posterior interval of normal regression with a flat prior (Gelman et
#'   al. 2013, Bayesian Data Analysis, 3rd ed., ch. 14), i.e. a parametric
#'   bootstrap that carries the uncertainty of sigma.
#' \item `ci = "bootstrap"`: residuals resampled with replacement, modified,
#'   r / sqrt(1 - h), with h the leverage of each step (diagonal of
#'   X (X'X)^-1 X'), and centred (Davison & Hinkley 1997, Bootstrap Methods
#'   and their Application, ch. 6).
#' }
#' For `"MRER"` its two regressions, 1 - RER and \VO{} on \% \VOmax{}, are
#' handled separately. Replicates in which the fit falls back to another
#' method (e.g. P3 to P2) are dropped and counted.
#'
#' With few steps the residual SD is estimated with few degrees of freedom,
#' and only `"parametric"` carries that uncertainty. In the ideal case (P2 on a
#' parabola, 8 steps, independent normal errors; 500 simulated tests,
#' B = 500) the 95 \% intervals covered Fatmax 94.4 \% (`"parametric"`)
#' and 88.2 \% (`"bootstrap"`), and MFO 95.4 \% and 89.2 \%; the bootstrap
#' behaves like a z interval with 5 degrees of freedom,
#' P(|t_5| < 1.96) = 0.893.
#'
#' **MRER.** Against SIN-shaped curves (the truth of the simulation study),
#' MRER overestimated Fatmax by 3-4 \% \VOmax{} and MFO by 3-7 \%, and its
#' interval is centred on that bias, so it covered the true Fatmax in only
#' 48-74 \% of tests. It is kept for comparability with the literature and
#' is not recommended as the main method. The study takes SIN curves as the
#' truth, which favours the models closest to a SIN (P3), see
#' `vignette("validation")`.
#'
#' **P2.** When the vertex of the parabola falls outside the measured
#' intensities, Fatmax is an extrapolation: a warning says so and the rows of
#' `ci` are flagged. P2 is not recommended with noisy data: the vertex,
#' -b / (2c), is unstable when the curvature is close to 0, and that warning
#' is the signal.
#'
#' This is the uncertainty of the fit within one test, not the day-to-day
#' error (see [MFO_reliability()]). It assumes exchangeable residuals; fat
#' oxidation errors grow with intensity (FAT is about 1.67 (\VO{} - \VCO{}), which
#' amplifies the error of \VCO{}), so the interval is approximate. A wild
#' bootstrap (Wu 1986, Ann Stat 14(4): 1261-1295,
#' \doi{10.1214/aos/1176350142}) would allow for it, but with 6-10 steps and
#' two-point weights it can produce only 2^n distinct samples, so it is not
#' offered.
#'
#' @section Load:
#' `Load` in `MFO_db` is the measured external load of each step (mean over
#' the averaged segment) when `db_MFO` has a `Load` column; otherwise the load
#' schedule of `protocol` (`load_start + (Step - 1) * load_increment`); otherwise
#' `NA` (`load_source` says which). Fatmax and the Fatmax zone are converted to
#' load units by linear interpolation of Load against \% \VOmax{} between steps,
#' as HR at Fatmax. With `MFO_protocol("relative")` a `Load` column is taken as
#' W and divided by `body_mass` to give W/kg; without `body_mass` it stays in W
#' with a warning. Up to v0.2.1 `Load` was a synthetic step label. See SPEC 14.
#'
#' @section Quality warnings:
#' Besides the warnings on inputs, `MFO()` warns when the result needs
#' checking (SPEC 9.5, 14):
#' \itemize{
#' \item fewer than `min_steps` exercise steps enter the fit;
#' \item Fatmax is at the edge: the exercise step nearest to Fatmax is the
#'   first or the last one (resting row excluded), so the maximum may lie
#'   outside the measured range (the test started too high or stopped too early);
#' \item the last step is incomplete (see `use_incomplete_step`);
#' \item HR is missing: `FAT_MAX_HR` and `FAT_MAX_porcHRmax` are `NA`, or
#'   interpolated from fewer steps. HR never removes steps from the fit.
#' }
#'
#' @section Methods:
#' \itemize{
#' \item `"P3"`, `"P2"`: least-squares polynomial of FAT on \% \VOmax{}; Fatmax is
#'   the maximum of the fitted curve within the measured range (SPEC 6.2, 6.3).
#' \item `"MV"` (measured values): Fatmax is the step with the highest observed
#'   FAT, computed with the `author` equations; MFO is that FAT. No model is
#'   fitted, so `R_squared` and `RMSE` are `NA`; the curve drawn and the Fatmax
#'   zone use linear interpolation between steps (`FatMax_zone_method =
#'   "linear interpolation"`). SPEC 6.1.
#' \item `"MRER"`: procedure of Cheneviere et al. (2009, p. 1617,
#'   \doi{10.1249/MSS.0b013e31819e2f91}), after Perez-Martin et al. (2001).
#'   (1 - RER) and \VO{} are fitted as straight lines of \% \VOmax{},
#'   1 - RER = a1 + b1 x and \VO{} = a2 + b2 x, so fat oxidation
#'   1.7 (1 - RER) \VO{} is a parabola whose vertex,
#'   x = -(a1 b2 + a2 b1) / (2 b1 b2), gives Fatmax, and its value MFO (g/min).
#'   This uses the 1.7 (1 - RER) \VO{} simplification of Peronnet & Massicotte
#'   whatever `author` is. If the parabola has no maximum or the vertex lies
#'   outside the measured range, `"MV"` is used with a warning. SPEC 3, 6.1.
#' }
#' Up to v0.2.0, `"MRER"` returned the step with the highest observed
#' 1.7 (1 - RER) \VO{}, which is a measured-values method: use `"MV"` for that
#' behaviour (same step; MFO from the `author` equation). SPEC 19, finding 4.
#'
#' @import ggplot2
#' @importFrom tibble tibble
#' @importFrom stats lm na.omit sd predict coef uniroot optimize approx
#'
#'
#' @return {Returns a list which contains:
#' \itemize{
#' \item MFO_db: database with Step, Load (see *Load*), VO2, VCO2, HR, RER, CHO, FAT, Kcal, porc_VO2
#'   (one row per exercise step, plus the resting row first if `include_basal = TRUE`).
#'   `Step` is the step number in the test (0 = resting row); steps removed by
#'   `RER_cutoff` or `negative_FAT = "exclude"` leave gaps in it.
#' \item MFO_plot: ggplot object with the MFO plot including FAT and CHO curves.
#' \item MFO: Maximal fat oxidation (g/min).
#' \item MFO_relative: MFO relative to body mass (mg/kg/min), if body_mass provided.
#' \item MFO_FFM: MFO relative to fat-free mass (mg/kgFFM/min), if fat_free_mass provided.
#' \item FAT_MAX: Intensity that elicits MFO (\% \VOmax{}).
#' \item FAT_MAX_HR: Heart rate at Fatmax (bpm), interpolated from data.
#' \item FAT_MAX_porcHRmax: Fatmax as \% HRmax, if HRmax provided.
#' \item FatMax_zone_lower: Lower bound of Fatmax zone (\% \VOmax{}).
#' \item FatMax_zone_upper: Upper bound of Fatmax zone (\% \VOmax{}).
#' \item FatMax_zone_method: "fitted curve", or "linear interpolation" for `method = "MV"`.
#' \item FatMax_zone_lower_HR, FatMax_zone_upper_HR: heart rate at the limits of
#'   the Fatmax zone (bpm), interpolated as `FAT_MAX_HR`.
#' \item HRmax: `HRmax` as given (`NA` if not given).
#' \item HR_peak: highest mean HR in `db_graded` over the \VOmax{} window (bpm;
#'   `NA` without `db_graded`, without HR, or with a numeric `VO2max`). Used by
#'   [MFO_zones()].
#' \item FAT_MAX_load, FatMax_zone_lower_load, FatMax_zone_upper_load: Fatmax and
#'   the Fatmax zone in `load_unit` (`NA` without load).
#' \item load_unit: "W", "km/h" or "W/kg" (`NA` without load).
#' \item load_source: "file", "protocol" or "none".
#' \item crossover_point: Intensity at which CHO > FAT (\% \VOmax{}).
#' \item R_squared: R-squared of the fitted model (`NA` for "MV").
#' \item RMSE: Root mean squared error of the fitted model (`NA` for "MV").
#' \item method: Method requested for curve fitting.
#' \item method_used: Method actually used: it differs from `method` when the
#'   fit falls back (P3 to P2, P2 or MRER to MV), with a warning.
#' \item energy_equivalents: energy equivalents used for `Kcal` ("classic" or "source").
#' \item author: stoichiometric equation used.
#' \item VO2max: \VOmax{} used to express intensity (ml/min).
#' \item VO2max_window: effective averaging window for \VOmax{} (s); NA if \VOmax{} was supplied.
#' \item VO2max_window_requested: `vo2max_window` as requested (s); NA if \VOmax{} was supplied.
#' \item VO2max_type: "VO2max" or "VO2peak" from the maximality criteria of
#'   [VO2max_from_test()]; NA if a number was supplied as \VOmax{}.
#' \item VO2max_criteria: data frame of those criteria (NULL if a number was supplied).
#' \item x_CHO: carbohydrates in basal metabolism (g/min), with the same `author` equations as the test.
#' \item x_FAT: fat in basal metabolism (g/min).
#' \item x_Kcal: Kcal in basal metabolism (kcal/min).
#' \item ci: with `ci = "bootstrap"`, a data frame with rows MFO, FAT_MAX,
#'   FatMax_zone_lower, FatMax_zone_upper and FAT_MAX_load and columns
#'   estimate, lower and upper; otherwise `NULL`.
#' \item bootstrap: with `ci = "bootstrap"`, a list with `B`, `kept`
#'   (replicates used), `conf` and the `replicates` matrix; otherwise `NULL`.
#' \item protocol: the [MFO_protocol()] used.
#' \item mode: exercise mode of the protocol ("cycling", "running" or "walking").
#' }}
#'
#' @section Warnings and messages:
#' Every warning and message of this function is a classed condition:
#' `mfo_warning_<id>` and `mfo_warning` (or `mfo_message_<id>` and
#' `mfo_message`), with the numbers of the text as fields (for example
#' `mfo_warning_negative_fat` has `n`, the number of steps). The text is
#' English; the classes let a program, such as [run_app()], handle a given
#' warning or word it in another language:
#' `withCallingHandlers(expr, mfo_warning_negative_fat = function(w) w$n)`.
#'
#' @export
#'
#' @examples
#'
#' \dontrun{
#' # Read dfs
#' data(list = c("basal_df", "MFO_df", "VO2max_df"), package = "MFO")
#'
#' # Convert to data.frame
#' basal_df <- data.frame(basal_df)
#' MFO_df <- data.frame(MFO_df)
#' VO2max_df <- data.frame(VO2max_df)
#'
#' # Calculate MFO and Fatmax (P3 method)
#' result_MFO <- MFO(step_time = 20,
#'                  db_MFO = MFO_df,
#'                  db_basal = basal_df,
#'                  db_graded = VO2max_df,
#'                  cv_var = "RER",
#'                  author = "Frayn",
#'                  method = "P3")
#'
#' # With all options
#' result_MFO <- MFO(step_time = 20,
#'                  db_MFO = MFO_df,
#'                  db_basal = basal_df,
#'                  db_graded = VO2max_df,
#'                  cv_var = "RER",
#'                  author = "Frayn",
#'                  method = "P3",
#'                  RER_cutoff = 1.0,
#'                  body_mass = 75,
#'                  fat_free_mass = 60,
#'                  HRmax = 190)
#' }
#'
MFO <- function(step_time,
                db_MFO,
                db_basal,
                db_graded = NULL,
                cv_var,
                author,
                VO2max = NULL,
                method = "P3",
                step_duration = 180,
                steady_state_duration = 60,
                RER_cutoff = NULL,
                negative_FAT = "truncate",
                body_mass = NULL,
                fat_free_mass = NULL,
                HRmax = NULL,
                vo2max_window = 30,
                include_basal = FALSE,
                energy_equivalents = c("classic", "source"),
                use_incomplete_step = FALSE,
                min_steps = 6,
                protocol = NULL,
                age = NULL,
                ci = c("none", "parametric", "bootstrap"),
                B = 2000,
                conf = 0.95,
                seed = NULL,
                show_ci = TRUE) {

  # Validate inputs
  method <- match.arg(method, c("P3", "P2", "MV", "MRER"))
  # ci = TRUE asks for the default interval, "parametric" (Jorge, 2026-11-17)
  if (isTRUE(ci)) ci <- "parametric"
  if (identical(ci, FALSE)) ci <- "none"
  ci <- match.arg(ci)
  if (ci != "none") {
    if (method == "MV") {
      stop('ci = "', ci, '" is not available for method = "MV": it fits no model. ',
           'Use "P3", "P2" or "MRER".', call. = FALSE)
    }
    if (!is.numeric(B) || length(B) != 1 || is.na(B) || B < 2 || B != round(B)) {
      stop("B must be a whole number >= 2.", call. = FALSE)
    }
    if (!is.numeric(conf) || length(conf) != 1 || is.na(conf) || conf <= 0 || conf >= 1) {
      stop("conf must be a single number between 0 and 1.", call. = FALSE)
    }
  }
  negative_FAT <- match.arg(negative_FAT, c("truncate", "exclude", "keep"))
  if (missing(energy_equivalents)) .energy_default_message()
  energy_equivalents <- match.arg(energy_equivalents)
  if (!is.numeric(min_steps) || length(min_steps) != 1 || is.na(min_steps) || min_steps < 1) {
    stop("min_steps must be a single number >= 1.", call. = FALSE)
  }
  protocol <- .resolve_protocol(protocol, step_duration, steady_state_duration,
                                durations_given = !missing(step_duration) ||
                                  !missing(steady_state_duration))

  # Solve error: 'list' object cannot be coerced to type 'double'
  db_basal <- data.frame(db_basal)
  db_MFO <- data.frame(db_MFO)

  if (protocol$type == "ramp" && method == "MV") {
    stop('method = "MV" needs steps; with a ramp protocol use "P3" (or "P2", "MRER").',
         call. = FALSE)
  }
  # Single-day test: records after cut_time are the graded test (SPEC 14)
  if (protocol$type == "single_day") {
    cut_rec <- as.integer(round(protocol$cut_time / step_time))
    if (cut_rec >= nrow(db_MFO)) {
      stop("cut_time is at or after the end of db_MFO; there is no graded test after it.",
           call. = FALSE)
    }
    graded_part <- db_MFO[(cut_rec + 1):nrow(db_MFO), , drop = FALSE]
    db_MFO <- db_MFO[seq_len(cut_rec), , drop = FALSE]
    if (is.null(db_graded) && is.null(VO2max)) db_graded <- graded_part
  }

  # Get VO2max: a value supplied by the lab (number or VO2max_from_test()
  # result) wins over db_graded (SPEC 14); otherwise the highest rolling mean
  # over vo2max_window s (SPEC 9.5) with the maximality criteria (SPEC 14)
  VO2max_window <- NA
  VO2max_window_requested <- NA
  VO2max_type <- NA_character_
  VO2max_criteria <- NULL
  HR_peak <- NA_real_
  vo2 <- NULL
  if (!is.null(VO2max)) {
    if (!is.null(db_graded)) {
      .mfo_warning("both_vo2max",
                   "Both VO2max and db_graded supplied; using VO2max and ignoring db_graded.",
                   call. = TRUE)
    }
    if (inherits(VO2max, "MFO_VO2max")) vo2 <- VO2max
  } else if (!is.null(db_graded)) {
    vo2 <- .vo2max_test(db_graded, step_time = step_time, window = vo2max_window,
                        age = age, HRmax_formula = "tanaka",
                        plateau_threshold = 150, RER_threshold = 1.10,
                        hr_criterion = "within_10_bpm", hr_percent = 90,
                        warn_age = FALSE)
    if (is.null(age)) .age_default_message()
  } else {
    stop("You must provide a VO2max value using db_graded or VO2max arguments.")
  }
  if (!is.null(vo2)) {
    VO2max <- vo2$VO2max
    VO2max_window <- vo2$window
    VO2max_window_requested <- vo2$window_requested
    VO2max_type <- vo2$type
    VO2max_criteria <- vo2$criteria
    if (!is.null(vo2$HR_peak)) HR_peak <- vo2$HR_peak
  }

  # Get basal data
  basal <- met_basal(step_time = step_time,
                     db = db_basal,
                     cv_var = cv_var,
                     author = author,
                     energy_equivalents = energy_equivalents)

  # Calculate CHO, FAT and Kcal for each step
  MFO_test <- calculate_vars(step_time = step_time,
                             db_MFO = db_MFO,
                             VO2max = VO2max,
                             author = author,
                             RER_cutoff = RER_cutoff,
                             energy_equivalents = energy_equivalents,
                             use_incomplete_step = use_incomplete_step,
                             protocol = protocol)

  # Load of each step: file > protocol schedule > NA (SPEC 14)
  loads <- .step_loads(MFO_test, protocol, body_mass, step_time)

  # Build database with basal + exercise steps

  VO2_vec <- c(basal$x_VO2, MFO_test$VO2)
  VCO2_vec <- c(mean(basal$db_5min$VCO2), MFO_test$VCO2)
  HR_vec <- c(NA, MFO_test$HR)
  RER_vec <- c(basal$x_RER, MFO_test$RER)
  FAT_vec <- c(basal$x_FAT, MFO_test$FAT)
  CHO_vec <- c(basal$x_CHO, MFO_test$CHO)
  Kcal_vec <- c(basal$x_Kcal, MFO_test$Kcal)

  MFO_db <- data.frame(
    Step = c(0L, MFO_test$Step),
    Load = c(NA_real_, loads$Load),
    VO2 = VO2_vec,
    VCO2 = VCO2_vec,
    HR = HR_vec,
    RER = RER_vec,
    CHO = CHO_vec,
    FAT = FAT_vec,
    Kcal = Kcal_vec,
    stringsAsFactors = FALSE
  )
  MFO_db$porc_VO2 <- (MFO_db$VO2 * 100) / VO2max

  # The resting row (row 1) is kept or dropped explicitly, not through its
  # missing HR; v0.2.0 lost it in na.omit(), i.e. include_basal = FALSE (SPEC 9.5).
  # HR never decides which steps are dropped (SPEC 9.5, HR ausente)
  basal_row <- MFO_db[1, , drop = FALSE]
  MFO_db <- MFO_db[-1, , drop = FALSE]
  # Neither HR nor Load decides which steps are dropped (both are optional)
  MFO_db <- MFO_db[stats::complete.cases(MFO_db[, setdiff(names(MFO_db), c("HR", "Load"))]), ,
                   drop = FALSE]
  .warn_missing_HR(MFO_db$HR, MFO_db$porc_VO2)
  if (isTRUE(include_basal)) {
    MFO_db <- rbind(basal_row, MFO_db)
  }

  # Handle negative FAT values
  n_negative <- sum(MFO_db$FAT < 0)
  if (n_negative > 0) {
    .mfo_warning("negative_fat",
                 sprintf("%d step(s) with negative fat oxidation detected (RER > 1.0 artifact).",
                         n_negative), n = n_negative, call. = TRUE)
    if (negative_FAT == "truncate") {
      MFO_db$FAT[MFO_db$FAT < 0] <- 0
    } else if (negative_FAT == "exclude") {
      MFO_db <- MFO_db[MFO_db$FAT >= 0, , drop = FALSE]
    }
    # "keep" does nothing
  }

  # Quality: number of exercise steps entering the fit (SPEC 14)
  .warn_min_steps(.independent_points(sum(MFO_db$Step != 0), protocol, step_time), min_steps,
                  ramp = protocol$type == "ramp")

  # --- Curve fitting ---
  if (method == "P3") {
    result <- .fit_P3(MFO_db)
  } else if (method == "P2") {
    result <- .fit_P2(MFO_db)
  } else if (method == "MV") {
    result <- .fit_MV(MFO_db)
  } else if (method == "MRER") {
    result <- .fit_MRER(MFO_db)
  }
  FatMax_zone_method <- if (result$method == "MV") "linear interpolation" else "fitted curve"

  # Quality: a P2 vertex outside the measured intensities is an extrapolation
  ex_range <- range(MFO_db$porc_VO2[MFO_db$Step != 0])
  p2_outside <- result$method == "P2" &&
    (result$FAT_MAX < ex_range[1] || result$FAT_MAX > ex_range[2])
  if (p2_outside) {
    .mfo_warning("p2_extrapolated",
                 sprintf(paste0("P2: the vertex (Fatmax %.1f %%VO2max) lies outside the measured ",
                                "range (%.1f-%.1f); Fatmax, MFO and their interval are ",
                                "extrapolated."), result$FAT_MAX, ex_range[1], ex_range[2]),
                 fatmax = result$FAT_MAX, lower = ex_range[1], upper = ex_range[2])
  }

  # Quality: Fatmax at the first or last exercise step (SPEC 14)
  .warn_fatmax_edge(result$FAT_MAX, MFO_db$porc_VO2[MFO_db$Step != 0])

  VAR_MFO <- result$MFO
  VO2_MFO <- result$FAT_MAX
  R_squared <- result$R_squared
  RMSE <- result$RMSE
  fat_predict_fn <- result$fat_predict_fn
  cho_predict_fn <- result$cho_predict_fn

  # --- FatMax zone (intensities within 10% of MFO) ---
  fatmax_zone <- .calculate_fatmax_zone(fat_predict_fn, VAR_MFO, VO2_MFO, MFO_db)

  # --- Fatmax and zone in load units: linear interpolation between steps ---
  FAT_MAX_load <- .load_at(MFO_db, VO2_MFO)
  FatMax_zone_lower_load <- .load_at(MFO_db, fatmax_zone$lower)
  FatMax_zone_upper_load <- .load_at(MFO_db, fatmax_zone$upper)

  # --- Crossover point (CHO > FAT) ---
  crossover <- .calculate_crossover(MFO_db)

  # --- HR at FatMax and at the zone limits (interpolation; SPEC 15.1) ---
  FAT_MAX_HR <- .hr_at(MFO_db, VO2_MFO)
  FAT_MAX_porcHRmax <- NA
  if (!is.null(HRmax) && !is.na(FAT_MAX_HR)) {
    FAT_MAX_porcHRmax <- (FAT_MAX_HR / HRmax) * 100
  }
  FatMax_zone_lower_HR <- .hr_at(MFO_db, fatmax_zone$lower)
  FatMax_zone_upper_HR <- .hr_at(MFO_db, fatmax_zone$upper)

  # --- Relative MFO ---
  MFO_relative <- NA
  MFO_FFM <- NA
  if (!is.null(body_mass)) {
    MFO_relative <- (VAR_MFO * 1000) / body_mass  # mg/kg/min
  }
  if (!is.null(fat_free_mass)) {
    MFO_FFM <- (VAR_MFO * 1000) / fat_free_mass  # mg/kgFFM/min
  }

  # --- Bootstrap CI of the fit (SPEC 13.1) ---
  ci_table <- NULL
  bootstrap <- NULL
  if (ci != "none") {
    if (result$method != method) {
      .mfo_warning("ci_fallback",
                   sprintf("The %s fit fell back to %s; no bootstrap CI.", method, result$method),
                   method = method, fallback = result$method)
    } else {
      reps <- .with_seed(seed, .bootstrap_fit(MFO_db, method, B, type = ci))
      if (nrow(reps) < B) {
        .mfo_warning("boot_dropped",
                     sprintf("%d of %d bootstrap replicates fell back to another method and were dropped.",
                             B - nrow(reps), B), dropped = B - nrow(reps), B = B)
      }
      bounds <- .percentile_ci(reps, conf)
      ci_table <- data.frame(
        estimate = c(VAR_MFO, VO2_MFO, fatmax_zone$lower, fatmax_zone$upper, FAT_MAX_load),
        lower = bounds[, 1], upper = bounds[, 2],
        flag = if (p2_outside) "P2 vertex outside the measured range" else NA_character_,
        row.names = colnames(reps), stringsAsFactors = FALSE)
      bootstrap <- list(type = ci, B = B, kept = nrow(reps), conf = conf, replicates = reps)
    }
  }

  # --- Plot ---
  MFO_plot <- .create_MFO_plot(MFO_db, fat_predict_fn, cho_predict_fn,
                               VO2_MFO, VAR_MFO, fatmax_zone, crossover,
                               if (result$method == method) method else
                                 paste0(result$method, " (", method, " requested)"),
                               FatMax_zone_method,
                               ci = if (isTRUE(show_ci)) ci_table, conf = conf,
                               ci_label = if (ci == "parametric") "parametric bootstrap" else "bootstrap")

  return(list(MFO_db = MFO_db,
              MFO_plot = MFO_plot,
              MFO = VAR_MFO,
              MFO_relative = MFO_relative,
              MFO_FFM = MFO_FFM,
              FAT_MAX = VO2_MFO,
              FAT_MAX_HR = FAT_MAX_HR,
              FAT_MAX_porcHRmax = FAT_MAX_porcHRmax,
              FatMax_zone_lower = fatmax_zone$lower,
              FatMax_zone_upper = fatmax_zone$upper,
              FatMax_zone_method = FatMax_zone_method,
              FatMax_zone_lower_HR = FatMax_zone_lower_HR,
              FatMax_zone_upper_HR = FatMax_zone_upper_HR,
              HRmax = if (is.null(HRmax)) NA_real_ else HRmax,
              HR_peak = HR_peak,
              FAT_MAX_load = FAT_MAX_load,
              FatMax_zone_lower_load = FatMax_zone_lower_load,
              FatMax_zone_upper_load = FatMax_zone_upper_load,
              load_unit = loads$unit,
              load_source = loads$source,
              crossover_point = crossover,
              R_squared = R_squared,
              RMSE = RMSE,
              method = method,
              method_used = result$method,
              energy_equivalents = energy_equivalents,
              author = author,
              VO2max = VO2max,
              VO2max_window = VO2max_window,
              VO2max_window_requested = VO2max_window_requested,
              VO2max_type = VO2max_type,
              VO2max_criteria = VO2max_criteria,
              x_CHO = basal$x_CHO,
              x_FAT = basal$x_FAT,
              x_Kcal = basal$x_Kcal,
              protocol = protocol,
              mode = protocol$mode,
              ci = ci_table,
              bootstrap = bootstrap))
}


# --- Internal helper: load of each step, file > protocol > NA (SPEC 14) ---
.step_loads <- function(steps, protocol, body_mass, step_time) {
  unit <- protocol$load_unit
  if (any(!is.na(steps$Load))) {
    load <- steps$Load
    source <- "file"
    if (protocol$type == "relative") {
      if (is.null(body_mass)) {
        .mfo_warning("relative_no_mass",
                     "Relative protocol without body_mass: the Load column is kept in W, not W/kg.")
        unit <- "W"
      } else {
        load <- load / body_mass
      }
    }
  } else if (!is.null(protocol$load_start)) {
    if (protocol$type == "ramp") {
      # load_increment per minute, taken at the midpoint of each window
      # (whole records, as the windows are cut)
      st <- suppressMessages(.ramp_records(protocol$ramp_step, step_time, "")) * step_time
      w <- suppressMessages(.ramp_records(protocol$ramp_window, step_time, "")) * step_time
      t_mid <- (steps$Step - 1) * st + w / 2
      load <- protocol$load_start + protocol$load_increment * t_mid / 60
    } else {
      load <- protocol$load_start + (steps$Step - 1) * protocol$load_increment
    }
    source <- "protocol"
  } else {
    load <- rep(NA_real_, nrow(steps))
    source <- "none"
    unit <- NA_character_
  }
  list(Load = load, source = source, unit = unit)
}


# --- Internal helper: load at an intensity (%VO2max), linear interpolation
# between exercise steps, as HR at Fatmax (SPEC 14) ---
.load_at <- function(MFO_db, x) {
  ex <- MFO_db[MFO_db$Step != 0 & !is.na(MFO_db$Load), , drop = FALSE]
  if (nrow(ex) < 2 || length(x) != 1 || is.na(x)) return(NA_real_)
  approx(ex$porc_VO2, ex$Load, xout = x, ties = mean)$y
}


# --- Internal helper: HR at an intensity (%VO2max), linear interpolation
# between the steps with HR; NA with fewer than 2 (SPEC 9.5, 15.1) ---
.hr_at <- function(MFO_db, x) {
  hr <- MFO_db[!is.na(MFO_db$HR), , drop = FALSE]
  if (nrow(hr) < 2 || length(x) != 1 || is.na(x)) return(NA_real_)
  approx(hr$porc_VO2, hr$HR, xout = x, ties = mean)$y
}


# --- Internal helper: too few exercise steps in the fit (SPEC 14) ---
.warn_min_steps <- function(n_steps, min_steps, ramp = FALSE) {
  if (n_steps < min_steps) {
    what <- if (ramp) "non-overlapping ramp window(s)" else "exercise step(s)"
    .mfo_warning(if (ramp) "min_windows" else "min_steps",
                 sprintf(paste0("The curve is fitted with %d %s; at least %s ",
                                "are recommended (min_steps). A low RER_cutoff or ",
                                "negative_FAT = \"exclude\" removes steps."),
                         n_steps, what, format(min_steps)),
                 n = n_steps, min_steps = min_steps)
  }
  invisible(n_steps < min_steps)
}


# --- Internal helper: Fatmax at the first or last exercise step (SPEC 14) ---
# Edge = the exercise step nearest to Fatmax is the first or the last one
.warn_fatmax_edge <- function(FAT_MAX, porc_VO2) {
  x <- sort(porc_VO2)
  if (length(x) == 0 || is.na(FAT_MAX)) return(invisible(NA_character_))
  nearest <- which.min(abs(x - FAT_MAX))
  edge <- if (nearest == length(x)) "last" else if (nearest == 1) "first" else NA_character_
  if (!is.na(edge)) {
    hint <- if (edge == "first") "the test may have started at too high an intensity"
            else "the test may have stopped too early"
    .mfo_warning(paste0("fatmax_", edge, "_step"),
                 sprintf(paste0("Fatmax (%.1f %%VO2max) is at the %s exercise step (%.1f %%VO2max): ",
                                "the maximum is at the edge of the measured range; %s."),
                         FAT_MAX, edge, x[nearest], hint),
                 fatmax = FAT_MAX, step = x[nearest])
  }
  invisible(edge)
}


# --- Internal helper: warn when HR is missing (SPEC 9.5) ---
# HR outputs become NA or are interpolated from fewer steps; the fit is unchanged
.warn_missing_HR <- function(HR, porc_VO2) {
  missing_hr <- which(is.na(HR))
  if (length(missing_hr) == length(HR)) {
    .mfo_warning("no_hr", paste0("No HR data in db_MFO: FAT_MAX_HR and FAT_MAX_porcHRmax are NA. ",
                                 "MFO and Fatmax are not affected."))
  } else if (length(missing_hr) > 0) {
    at <- paste(sprintf("%.1f", porc_VO2[missing_hr]), collapse = ", ")
    .mfo_warning("missing_hr",
                 sprintf(paste0("%d exercise step(s) without HR (at %s %%VO2max): kept in ",
                                "the fit; FAT_MAX_HR is interpolated from the steps with HR."),
                         length(missing_hr), at),
                 n = length(missing_hr), at = at)
  }
  invisible(missing_hr)
}


# --- Internal helper: Fit P3 (3rd-degree polynomial) ---
.fit_P3 <- function(MFO_db) {
  mod <- lm(FAT ~ porc_VO2 + I(porc_VO2^2) + I(porc_VO2^3), data = MFO_db)
  coeffs <- coef(mod)

  # FAT = a + b*x + c*x^2 + d*x^3
  a <- coeffs[1]; b <- coeffs[2]; c <- coeffs[3]; d <- coeffs[4]

  # Check for NA coefficients (can happen with insufficient data)
  if (any(is.na(c(a, b, c, d)))) {
    .mfo_warning("p3_na_coefficients", "P3 model has NA coefficients. Falling back to P2.",
                 call. = TRUE)
    return(.fit_P2(MFO_db))
  }

  # Derivative: b + 2c*x + 3d*x^2 = 0
  # Solve quadratic: 3d*x^2 + 2c*x + b = 0
  discriminant <- (2 * c)^2 - 4 * (3 * d) * b

  if (is.na(discriminant) || discriminant < 0) {
    # No real roots - fall back to P2
    .mfo_warning("p3_no_critical_points",
                 "P3 model has no real critical points. Falling back to P2.", call. = TRUE)
    return(.fit_P2(MFO_db))
  }

  x1 <- (-2 * c + sqrt(discriminant)) / (2 * 3 * d)
  x2 <- (-2 * c - sqrt(discriminant)) / (2 * 3 * d)

  # Select the root that gives the maximum (not minimum) and is within data range
  fat_at_x1 <- a + b * x1 + c * x1^2 + d * x1^3
  fat_at_x2 <- a + b * x2 + c * x2^2 + d * x2^3

  x_range <- range(MFO_db$porc_VO2)
  candidates <- data.frame(x = c(x1, x2), fat = c(fat_at_x1, fat_at_x2))
  candidates <- candidates[candidates$x >= x_range[1] & candidates$x <= x_range[2], ]

  if (nrow(candidates) == 0) {
    .mfo_warning("p3_outside_range",
                 "P3 critical points outside data range. Using point with highest observed FAT.",
                 call. = TRUE)
    VO2_MFO <- MFO_db$porc_VO2[which.max(MFO_db$FAT)]
    VAR_MFO <- max(MFO_db$FAT)
  } else {
    best <- which.max(candidates$fat)
    VO2_MFO <- candidates$x[best]
    VAR_MFO <- candidates$fat[best]
  }

  # Guard: if polynomial predicts negative MFO, use observed max
  if (VAR_MFO < 0) {
    VO2_MFO <- MFO_db$porc_VO2[which.max(MFO_db$FAT)]
    VAR_MFO <- max(MFO_db$FAT)
  }

  # Goodness of fit
  ss_res <- sum(residuals(mod)^2)
  ss_tot <- sum((MFO_db$FAT - mean(MFO_db$FAT))^2)
  R_squared <- 1 - ss_res / ss_tot
  RMSE <- sqrt(mean(residuals(mod)^2))

  # Prediction functions
  fat_predict_fn <- function(x) {
    predict(mod, newdata = data.frame(porc_VO2 = x))
  }

  # Fit CHO model too for crossover and plot
  mod_cho <- lm(CHO ~ porc_VO2 + I(porc_VO2^2) + I(porc_VO2^3), data = MFO_db)
  cho_predict_fn <- function(x) {
    predict(mod_cho, newdata = data.frame(porc_VO2 = x))
  }

  return(list(MFO = VAR_MFO, FAT_MAX = VO2_MFO,
              R_squared = R_squared, RMSE = RMSE,
              fat_predict_fn = fat_predict_fn,
              cho_predict_fn = cho_predict_fn, method = "P3"))
}


# --- Internal helper: Fit P2 (2nd-degree polynomial) ---
.fit_P2 <- function(MFO_db) {
  mod <- lm(FAT ~ porc_VO2 + I(porc_VO2^2), data = MFO_db)
  coeffs <- coef(mod)

  a <- coeffs[1]; b <- coeffs[2]; c <- coeffs[3]

  # No maximum: NA coefficients or c >= 0 (the vertex would be a minimum,
  # returned as Fatmax up to v0.2.1, #38). Use MV, as MRER does
  if (any(is.na(c(a, b, c))) || c >= 0) {
    .mfo_warning("p2_no_maximum",
                 "P2: the fitted parabola has no maximum (curvature >= 0). Using MV.")
    return(.fit_MV(MFO_db))
  }
  # Vertex of parabola: x = -b/(2c)
  VO2_MFO <- -b / (2 * c)
  VAR_MFO <- a + b * VO2_MFO + c * VO2_MFO^2

  # Guard: if polynomial predicts negative MFO, use observed max
  if (VAR_MFO < 0) {
    VO2_MFO <- MFO_db$porc_VO2[which.max(MFO_db$FAT)]
    VAR_MFO <- max(MFO_db$FAT)
  }

  # Goodness of fit
  ss_res <- sum(residuals(mod)^2)
  ss_tot <- sum((MFO_db$FAT - mean(MFO_db$FAT))^2)
  R_squared <- 1 - ss_res / ss_tot
  RMSE <- sqrt(mean(residuals(mod)^2))

  fat_predict_fn <- function(x) {
    predict(mod, newdata = data.frame(porc_VO2 = x))
  }

  mod_cho <- lm(CHO ~ porc_VO2 + I(porc_VO2^2), data = MFO_db)
  cho_predict_fn <- function(x) {
    predict(mod_cho, newdata = data.frame(porc_VO2 = x))
  }

  return(list(MFO = VAR_MFO, FAT_MAX = VO2_MFO,
              R_squared = R_squared, RMSE = RMSE,
              fat_predict_fn = fat_predict_fn,
              cho_predict_fn = cho_predict_fn, method = "P2"))
}


# --- Internal helper: measured values (MV), SPEC 6.1 ---
# Highest observed FAT (author equations); curve = linear interpolation
.fit_MV <- function(MFO_db) {
  idx_max <- which.max(MFO_db$FAT)
  ord <- order(MFO_db$porc_VO2)
  x <- MFO_db$porc_VO2[ord]
  interp <- function(y) function(xout) approx(x, y[ord], xout = xout, rule = 2)$y

  list(MFO = MFO_db$FAT[idx_max], FAT_MAX = MFO_db$porc_VO2[idx_max],
       R_squared = NA_real_, RMSE = NA_real_,
       fat_predict_fn = interp(MFO_db$FAT),
       cho_predict_fn = interp(MFO_db$CHO), method = "MV")
}


# --- Internal helper: MRER of Cheneviere et al. (2009, p. 1617), SPEC 6.1 ---
# 1 - RER = a1 + b1 x and VO2 = a2 + b2 x (straight lines of %VO2max);
# FAT = 1.7 (1 - RER) VO2 / 1000 is a parabola with vertex
# x = -(a1 b2 + a2 b1) / (2 b1 b2), a maximum when b1 b2 < 0.
.fit_MRER <- function(MFO_db) {
  x <- MFO_db$porc_VO2
  one_minus_rer <- 1 - MFO_db$RER
  l_rer <- coef(lm(one_minus_rer ~ x))
  l_vo2 <- coef(lm(MFO_db$VO2 ~ x))
  a1 <- l_rer[[1]]; b1 <- l_rer[[2]]
  a2 <- l_vo2[[1]]; b2 <- l_vo2[[2]]

  fat_predict_fn <- function(x) 1.7 * (a1 + b1 * x) * (a2 + b2 * x) / 1000

  if (any(is.na(c(a1, b1, a2, b2))) || b1 * b2 >= 0) {
    .mfo_warning("mrer_no_maximum",
                 "MRER: the product of the (1 - RER) and VO2 lines has no maximum. Using MV.")
    return(.fit_MV(MFO_db))
  }
  VO2_MFO <- -(a1 * b2 + a2 * b1) / (2 * b1 * b2)
  if (VO2_MFO < min(x) || VO2_MFO > max(x)) {
    .mfo_warning("mrer_outside_range",
                 sprintf(paste0("MRER: vertex at %.1f %%VO2max is outside the measured ",
                                "range (%.1f-%.1f). Using MV."), VO2_MFO, min(x), max(x)),
                 fatmax = VO2_MFO, lower = min(x), upper = max(x))
    return(.fit_MV(MFO_db))
  }

  # Goodness of fit of the parabola to the observed 1.7 (1 - RER) VO2
  fat_obs <- fat_oxidation_MRER(MFO_db$VO2, MFO_db$RER)
  resid <- fat_obs - fat_predict_fn(x)
  R_squared <- 1 - sum(resid^2) / sum((fat_obs - mean(fat_obs))^2)
  RMSE <- sqrt(mean(resid^2))

  mod_cho <- lm(CHO ~ porc_VO2 + I(porc_VO2^2) + I(porc_VO2^3), data = MFO_db)
  cho_predict_fn <- function(x) {
    predict(mod_cho, newdata = data.frame(porc_VO2 = x))
  }

  list(MFO = fat_predict_fn(VO2_MFO), FAT_MAX = VO2_MFO,
       R_squared = R_squared, RMSE = RMSE,
       fat_predict_fn = fat_predict_fn,
       cho_predict_fn = cho_predict_fn, method = "MRER")
}


# --- Internal helper: Calculate FatMax zone ---
.calculate_fatmax_zone <- function(fat_predict_fn, MFO_val, FatMax, MFO_db) {
  # FatMax zone: intensities where fat ox >= 90% of MFO (Achten et al., 2002)
  threshold <- MFO_val * 0.90
  x_range <- range(MFO_db$porc_VO2)
  x_seq <- seq(x_range[1], x_range[2], length.out = 1000)
  fat_pred <- fat_predict_fn(x_seq)

  above_threshold <- x_seq[fat_pred >= threshold]

  if (length(above_threshold) < 2) {
    return(list(lower = NA, upper = NA))
  }

  return(list(lower = min(above_threshold), upper = max(above_threshold)))
}


# --- Internal helper: Calculate crossover point ---
.calculate_crossover <- function(MFO_db) {
  # Crossover: intensity where CHO contribution exceeds FAT
  if (!"CHO" %in% colnames(MFO_db) || !"FAT" %in% colnames(MFO_db)) {
    return(NA)
  }

  diff_vals <- MFO_db$FAT - MFO_db$CHO

  # Find where diff changes sign (FAT > CHO to FAT < CHO)
  sign_changes <- which(diff(sign(diff_vals)) != 0)

  if (length(sign_changes) == 0) {
    return(NA)
  }

  # Linear interpolation at the first sign change
  i <- sign_changes[1]
  x1 <- MFO_db$porc_VO2[i]
  x2 <- MFO_db$porc_VO2[i + 1]
  y1 <- diff_vals[i]
  y2 <- diff_vals[i + 1]

  crossover <- x1 + (0 - y1) * (x2 - x1) / (y2 - y1)
  return(crossover)
}


# --- Internal helper: Create MFO plot ---
.create_MFO_plot <- function(MFO_db, fat_predict_fn, cho_predict_fn,
                              VO2_MFO, VAR_MFO, fatmax_zone, crossover, method,
                              zone_method = "fitted curve", ci = NULL, conf = 0.95,
                              ci_label = "bootstrap") {

  # Rule: no numeric annotation inside the panel; numbers go to the subtitle
  # and the caption, and FAT/CHO are a legend, so nothing covers the curves.
  x_seq <- seq(min(MFO_db$porc_VO2), max(MFO_db$porc_VO2), length.out = 200)
  curves <- rbind(
    data.frame(porc_VO2 = x_seq, value = fat_predict_fn(x_seq), substrate = "FAT"),
    data.frame(porc_VO2 = x_seq, value = cho_predict_fn(x_seq), substrate = "CHO"))
  points <- rbind(
    data.frame(porc_VO2 = MFO_db$porc_VO2, value = MFO_db$FAT, substrate = "FAT"),
    data.frame(porc_VO2 = MFO_db$porc_VO2, value = MFO_db$CHO, substrate = "CHO"))
  curves$substrate <- factor(curves$substrate, levels = c("FAT", "CHO"))
  points$substrate <- factor(points$substrate, levels = c("FAT", "CHO"))

  has_ci <- !is.null(ci) && !anyNA(ci[c("FAT_MAX", "MFO"), c("lower", "upper")])
  subtitle <- if (has_ci) {
    sprintf("Fatmax = %.1f (%.1f-%.1f) %% VO2max \u00b7 MFO = %.3f (%.3f-%.3f) g/min \u00b7 %s, %g %% %s CI",
            VO2_MFO, ci["FAT_MAX", "lower"], ci["FAT_MAX", "upper"],
            VAR_MFO, ci["MFO", "lower"], ci["MFO", "upper"], method, 100 * conf, ci_label)
  } else {
    sprintf("Fatmax = %.1f %% VO2max \u00b7 MFO = %.3f g/min \u00b7 %s",
            VO2_MFO, VAR_MFO, method)
  }

  has_zone <- !is.na(fatmax_zone$lower) && !is.na(fatmax_zone$upper)
  caption <- "Dotted line: Fatmax."
  if (has_ci) {
    caption <- paste0(caption, sprintf(" Grey band: %g %% %s CI of Fatmax.",
                                       100 * conf, ci_label))
  }
  if (has_zone) {
    zone_how <- if (zone_method == "linear interpolation") {
      "linear interpolation between steps"
    } else {
      "fitted curve"
    }
    caption <- paste0(caption, sprintf(
      "\nShaded: Fatmax zone, FAT >= 90 %% of MFO (%.1f-%.1f %% VO2max; %s).",
      fatmax_zone$lower, fatmax_zone$upper, zone_how))
  }
  if (!is.na(crossover)) {
    caption <- paste0(caption, sprintf(
      "\nDot-dash line: crossover point, where CHO exceeds FAT (%.1f %% VO2max).",
      crossover))
  }

  p <- ggplot() +
    # FatMax zone shading
    {if (has_zone)
      annotate("rect",
               xmin = fatmax_zone$lower, xmax = fatmax_zone$upper,
               ymin = -Inf, ymax = Inf,
               alpha = 0.15, fill = "darkorange")
    } +
    # Bootstrap CI of Fatmax, behind the curves
    {if (has_ci)
      annotate("rect",
               xmin = ci["FAT_MAX", "lower"], xmax = ci["FAT_MAX", "upper"],
               ymin = -Inf, ymax = Inf,
               alpha = 0.15, fill = "grey40")
    } +
    geom_line(data = curves,
              aes(x = porc_VO2, y = value, colour = substrate, linetype = substrate),
              linewidth = 0.9) +
    geom_point(data = points,
               aes(x = porc_VO2, y = value, colour = substrate, shape = substrate),
               size = 2.5) +
    scale_colour_manual(values = c(FAT = "darkorange", CHO = "steelblue")) +
    scale_linetype_manual(values = c(FAT = "solid", CHO = "dashed")) +
    scale_shape_manual(values = c(FAT = 16, CHO = 17)) +
    # FatMax vertical line
    geom_vline(xintercept = VO2_MFO, linetype = "dotted", color = "red", linewidth = 0.5) +
    # Crossover vertical line
    {if (!is.na(crossover))
      geom_vline(xintercept = crossover, linetype = "dotdash", color = "grey40", linewidth = 0.5)
    } +
    labs(subtitle = subtitle, caption = caption,
         colour = NULL, linetype = NULL, shape = NULL) +
    ylab(expression("Substrate oxidation (g" %.% "min"^{-1} * ")")) +
    xlab(expression("Exercise intensity (% " * VO[2] * "max)")) +
    theme_bw() +
    theme(legend.position = "bottom",
          plot.caption = element_text(hjust = 0, colour = "grey30"),
          axis.text.x = element_text(size = 11),
          axis.text.y = element_text(size = 11),
          axis.title = element_text(size = 12))

  return(p)
}
