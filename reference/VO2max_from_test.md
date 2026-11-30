# VO₂max of a graded test, with maximality criteria

Computes VO₂max as the highest mean VO₂ over \`window\` seconds of
consecutive records (as \`MFO()\` does from \`db_graded\`) and checks
whether the test was maximal. The value is labelled \`"VO2max"\` when
VO₂ reached a plateau, or, without a plateau, when both the RER and the
heart-rate criteria are met; otherwise it is labelled \`"VO2peak"\`
(SPEC 14).

## Usage

``` r
VO2max_from_test(
  db_graded,
  step_time,
  window = 30,
  age = NULL,
  HRmax_formula = c("tanaka", "fox"),
  plateau_threshold = 150,
  RER_threshold = 1.1,
  hr_criterion = c("within_10_bpm", "percent"),
  hr_percent = 90
)
```

## Arguments

- db_graded:

  data frame of the graded test with \`VO2\` (ml/min) and, for the
  criteria, \`RER\`, \`HR\` (bpm) and \`Load\`.

- step_time:

  how often the data were collected (s).

- window:

  averaging window in seconds (default 30). If it is not a multiple of
  \`step_time\`, the number of records is rounded up and a message
  reports the effective window (as \`vo2max_window\` in \[MFO()\]).

- age:

  age in years, for the predicted HRmax (optional).

- HRmax_formula:

  \`"tanaka"\` (default) or \`"fox"\`.

- plateau_threshold:

  VO₂ increase between the last two stages below which there is a
  plateau, ml/min (default 150).

- RER_threshold:

  RER that the peak RER must reach (default 1.10).

- hr_criterion:

  heart-rate criterion: \`"within_10_bpm"\` (default), peak HR at least
  the predicted HRmax - 10 bpm; or \`"percent"\`, peak HR at least
  \`hr_percent\` % of the predicted HRmax.

- hr_percent:

  percentage of the predicted HRmax for \`hr_criterion = "percent"\`
  (default 90).

## Value

An object of class \`MFO_VO2max\`: a list with \`VO2max\` (ml/min),
\`type\` (\`"VO2max"\` or \`"VO2peak"\`), \`window\` (effective, s),
\`window_requested\`, \`n_records\`, \`criteria\` (a data frame with one
row per criterion: \`criterion\`, \`value\`, \`threshold\`, \`met\`,
\`NA\` when not evaluated; for HR, \`value\` and \`threshold\` are in
bpm with \`"within_10_bpm"\` and in % of the predicted HRmax with
\`"percent"\`), \`hr_criterion\`, \`HRmax_predicted\`,
\`HRmax_formula\`, \`age\` and \`HR_peak\` (highest mean HR over the
same window as VO₂max, bpm; \`NA\` without HR). It can be passed to
\[MFO()\] as \`VO2max\`.

## Details

The criteria and their default thresholds are the ones most often used
in the literature, not validated thresholds: Midgley, McNaughton, Polman
and Marchant (2007, Sports Med 37(12): 1019-1028,
[doi:10.2165/00007256-200737120-00002](https://doi.org/10.2165/00007256-200737120-00002)
, Table I) counted the criteria used in 29 studies of Med Sci Sports
Exerc 1993-94 (the survey of Howley, Bassett and Welch 1995, Med Sci
Sports Exerc 27(9): 1292-1301,
[doi:10.1249/00005768-199509000-00009](https://doi.org/10.1249/00005768-199509000-00009)
), 39 of 2005-06 and 207 of four journals in 2005-06, and these were the
most frequent. The label \`"VO2max"\` therefore means "the usual
criteria are met", not that a true maximum was proven.

Criteria (thresholds are arguments):

- plateau: the mean VO₂ of the final stage is at most
  \`plateau_threshold\` ml/min above that of the previous stage (150
  ml/min, from Taylor et al. 1955 as reported by Howley et al. 1995; the
  most frequent plateau threshold in Midgley et al. 2007, Table I).
  Stages are runs of equal \`Load\` above 0, each averaged over its last
  \`window\` s; the final stage is the last one at the highest load, so
  rest pauses (load 0) and a recovery after it are ignored. Without a
  \`Load\` column the criterion is not evaluated.

- RER: the highest \`window\`-s mean RER is at least \`RER_threshold\`
  (1.10, the most frequent RER criterion in Midgley et al. 2007, Table
  I).

- HR: the highest \`window\`-s mean HR is within 10 bpm of the predicted
  HRmax, that is at least HRmax - 10 bpm (\`hr_criterion =
  "within_10_bpm"\`; the +/-10 bpm of Midgley et al., Table I, is read
  here as peak HR \>= predicted HRmax - 10, so a peak HR above the
  prediction also meets it; the most frequent HR criterion in Midgley et
  al. 2007, Table I), or at least \`hr_percent\` % of it (\`"percent"\`,
  90 % by default, the next most frequent). Needs \`age\`; without it
  the criterion is not evaluated and a warning says so.

Predicted HRmax: \`"tanaka"\` 208 - 0.7 x age (default; Tanaka, Monahan
and Seals 2001, J Am Coll Cardiol 37(1): 153-156,
[doi:10.1016/s0735-1097(00)01054-8](https://doi.org/10.1016/s0735-1097%2800%2901054-8)
) or \`"fox"\` 220 - age, the equation in common use that Tanaka et al.
(2001) revisit.

## See also

\[MFO()\]

## Examples

``` r
data(VO2max_df, package = "MFO")
VO2max_from_test(VO2max_df, step_time = 20, age = 30)
#> VO2max: a 30-s window is not a multiple of step_time (20 s); using 2 record(s) = 40 s.
#> <MFO_VO2max> VO2max = 3315.0 ml/min (highest 40-s mean)
#>   plateau  not met        value 247, threshold 150
#>   RER      met            value 1.16, threshold 1.1
#>   HR       met            value 184.65, threshold 177
```
