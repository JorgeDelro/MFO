# VO2max_from_test() (SPEC 14). Expected values from the example graded test
# (VO2max_df, 20-s records; the 30-s window is rounded up to 2 records):
# computed by hand in each test from the same table, then compared exactly.

.graded <- function() {
  data(VO2max_df, package = "MFO", envir = environment())
  data.frame(VO2max_df)
}
.v <- function(...) suppressMessages(VO2max_from_test(.graded(), step_time = 20, ...))
.roll2 <- function(x) max(stats::filter(x, c(0.5, 0.5), sides = 1), na.rm = TRUE)

test_that("VO2max is the highest 40-s mean, as in MFO()", {
  g <- .graded()
  v <- .v(age = 30)
  expect_s3_class(v, "MFO_VO2max")
  expect_equal(v$VO2max, .roll2(g$VO2))
  expect_equal(v$VO2max, 3315)
  expect_equal(v$window, 40)
  expect_equal(v$window_requested, 30)
})

test_that("criteria are computed from the last stages, peak RER and peak HR", {
  g <- .graded()
  v <- .v(age = 30)
  # plateau: last 2 records of the last Load stage minus those of the previous one
  stage <- cumsum(c(TRUE, diff(g$Load) != 0))
  last <- max(stage)
  m <- function(k) mean(utils::tail(g$VO2[stage == k], 2))
  cr <- v$criteria
  expect_equal(cr$value[cr$criterion == "plateau"], m(last) - m(last - 1))
  expect_equal(cr$value[cr$criterion == "RER"], .roll2(g$RER))
  # Tanaka: 208 - 0.7 * 30 = 187 bpm
  expect_equal(v$HRmax_predicted, 187)
  # HR within 10 bpm (default): peak HR against 187 - 10 = 177 bpm
  expect_equal(v$hr_criterion, "within_10_bpm")
  expect_equal(cr$value[cr$criterion == "HR"], .roll2(g$HR))
  expect_equal(cr$threshold[cr$criterion == "HR"], 177)
  # HR as a percentage of the predicted HRmax
  p <- .v(age = 30, hr_criterion = "percent")$criteria
  expect_equal(p$value[p$criterion == "HR"], 100 * .roll2(g$HR) / 187)
  expect_equal(p$threshold[p$criterion == "HR"], 90)
  expect_equal(.v(age = 30, HRmax_formula = "fox")$HRmax_predicted, 190)
})

test_that("thresholds are inclusive, as in Midgley et al. (2007), Table I", {
  # Hand-made test: stages at 100 and 200 W, VO2 +150 ml/min between them
  # (plateau <= 150 met), peak RER exactly 1.10, peak HR exactly predicted
  # HRmax - 10 (Tanaka at 40 y: 208 - 28 = 180, so 170 bpm) or 90 % of it
  # (162 bpm). Expected values by hand from the definitions.
  g <- data.frame(Load = rep(c(100, 200), each = 3),
                  VO2 = rep(c(3000, 3150), each = 3),
                  RER = c(1, 1, 1, 1.1, 1.1, 1.1), HR = c(rep(150, 3), rep(170, 3)))
  v <- VO2max_from_test(g, step_time = 20, window = 60, age = 40)
  expect_equal(v$criteria$met, c(TRUE, TRUE, TRUE))
  g$HR[4:6] <- 162
  v <- VO2max_from_test(g, step_time = 20, window = 60, age = 40,
                        hr_criterion = "percent")
  expect_true(v$criteria$met[v$criteria$criterion == "HR"])
  expect_false(VO2max_from_test(g, step_time = 20, window = 60, age = 40)$criteria$met[3])
  expect_error(VO2max_from_test(g, 20, age = 40, hr_percent = 0), "hr_percent")
  expect_error(VO2max_from_test(g, 20, age = 40, hr_criterion = "x"), "should be one of")
})

test_that("the label follows the plateau, or RER and HR together", {
  # Example: plateau not met (+247 ml/min), RER and HR met at age 30
  expect_equal(.v(age = 30)$type, "VO2max")
  expect_equal(.v(age = 30, RER_threshold = 1.2)$type, "VO2peak")
  expect_equal(.v(age = 30, hr_criterion = "percent", hr_percent = 100)$type, "VO2peak")
  # peak HR 184.65 bpm: within 10 bpm of 187 (Tanaka, 30 y), not of
  # 195 (Fox, 25 y: threshold 185)
  expect_equal(.v(age = 25, HRmax_formula = "fox")$type, "VO2peak")
  # a looser plateau threshold labels VO2max without RER/HR
  expect_equal(suppressWarnings(.v(plateau_threshold = 300))$type, "VO2max")
})

test_that("without age the HR criterion is not evaluated, with a warning", {
  expect_warning(v <- .v(), "age not given")
  expect_true(is.na(v$criteria$met[v$criteria$criterion == "HR"]))
  expect_equal(v$type, "VO2peak")
  expect_error(.v(age = -1), "positive")
  expect_output(print(.v(age = 30)), "VO2max = 3315.0 ml/min")
  expect_output(print(v), "HR +not evaluated")
})

test_that("without Load the plateau is not evaluated", {
  g <- .graded()
  g$Load <- NULL
  v <- suppressMessages(VO2max_from_test(g, 20, age = 30))
  expect_true(is.na(v$criteria$value[v$criteria$criterion == "plateau"]))
  expect_equal(v$type, "VO2max")
})

test_that("MFO() reports the type and accepts a VO2max_from_test() result", {
  data(list = c("basal_df", "MFO_df"), package = "MFO", envir = environment())
  run <- function(...) suppressWarnings(suppressMessages(
    MFO(step_time = 20, db_MFO = MFO_df, db_basal = basal_df, cv_var = "RER",
        author = "Frayn", energy_equivalents = "classic", ...)))
  r <- run(db_graded = .graded(), age = 30)
  expect_equal(r$VO2max_type, "VO2max")
  expect_equal(r$VO2max_criteria, .v(age = 30)$criteria)
  v <- .v(age = 30, RER_threshold = 1.2)
  r2 <- run(VO2max = v)
  expect_equal(r2$VO2max_type, "VO2peak")
  expect_equal(r2$VO2max, r$VO2max)
  expect_equal(r2$VO2max_window, 40)
  expect_equal(r2$MFO, r$MFO)
  # a plain number has no type
  expect_true(is.na(run(VO2max = 3315)$VO2max_type))
})

test_that("MFO() without age gives a once-per-session message, not a warning", {
  old <- .mfo_state$age_message_shown
  withr::defer(.mfo_state$age_message_shown <- old)
  .mfo_state$age_message_shown <- NULL
  expect_message(.age_default_message(), "age not given")
  expect_no_message(.age_default_message())
})

test_that("the plateau ignores rest pauses and the recovery after the final stage", {
  # Stages of 3 records at 100, 150 and 200 W, separated by 1-record pauses at
  # 0 W, then 3 records of recovery at 50 W. VO2 is constant within a stage:
  # 2000, 2500 and 2600 ml/min, so the plateau is 2600 - 2500 = 100 ml/min
  # (met); the recovery (1500) and the pauses (800) must not enter.
  g <- data.frame(
    Load = c(100, 100, 100, 0, 150, 150, 150, 0, 200, 200, 200, 50, 50, 50),
    VO2 = c(2000, 2000, 2000, 800, 2500, 2500, 2500, 800, 2600, 2600, 2600,
            1500, 1500, 1500),
    RER = 1, HR = 180)
  v <- suppressWarnings(VO2max_from_test(g, step_time = 20, window = 40))
  expect_equal(v$criteria$value[v$criteria$criterion == "plateau"], 100)
  expect_equal(v$type, "VO2max")
  # a single loaded stage has no previous stage to compare with
  g1 <- g[g$Load %in% c(0, 200), ]
  v1 <- suppressWarnings(VO2max_from_test(g1, step_time = 20, window = 40))
  expect_true(is.na(v1$criteria$value[v1$criteria$criterion == "plateau"]))
})
