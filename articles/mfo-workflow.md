# From gas exchange to Fatmax

``` r

library(MFO)
```

This vignette follows one participant of the example data from the raw
gas exchange to the numbers you would report in a paper. Every
intermediate object is computed in plain R, so you can see each formula
at work, and it is checked against what
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) returns.
Every number in the text is computed when the vignette is built.

## 1. What the test measures

Fat oxidation is not measured directly; it is inferred from oxygen
uptake (VO₂) and carbon dioxide output (VCO₂). Oxidising 1 g of glucose
consumes 0.746 L of O2 and produces 0.746 L of CO2, a respiratory
exchange ratio (RER) of 1.00; oxidising 1 g of fat consumes 2.03 L of O2
and produces 1.43 L of CO2, an RER of about 0.70 ([Frayn
1983](#ref-frayn1983), Table 1). Solving these two balances for the two
unknowns gives the stoichiometric equations that turn VO₂ and VCO₂ into
grams of carbohydrate (CHO) and fat (FAT) oxidised per minute ([Frayn
1983](#ref-frayn1983)). The package uses them with urinary nitrogen set
to zero, i.e. it ignores protein oxidation. The inference fails at high
intensity, when CO2 released from the bicarbonate pool to buffer lactate
adds to the CO2 produced by oxidation ([Jeukendrup and Wallis
2005](#ref-jeukendrup2005)).

In a graded test the participant exercises in steps of increasing
intensity, classically 3 min with 35 W increments ([Achten et al.
2002](#ref-achten2002)); Chenevière et al. ([2009](#ref-cheneviere2009))
used 3 min with 20 W. Plotted against intensity, fat oxidation rises,
reaches a peak, the **maximal fat oxidation** rate (MFO, g/min), and
falls towards zero. The intensity at the peak is **Fatmax**, expressed
as %VO₂max. In the sample of Achten et al. ([2002](#ref-achten2002))
Fatmax was 64 %VO₂max (74 %HRmax), and Fatmax usually lies between 45
and 65 %VO₂max ([Achten et al. 2002](#ref-achten2002); [Maunder et al.
2018](#ref-maunder2018)). The intensity at which fat oxidation becomes
negligible is **Fatmin**: 89 ± 3 %VO₂max in Achten et al.
([2002](#ref-achten2002)) and 90.1 ± 14.1 %VO₂max in Chenevière et al.
([2009](#ref-cheneviere2009)), who defined it as the second zero of
their SIN model.

Achten et al. ([2002](#ref-achten2002)) also defined the **Fatmax
zone**, the range of intensities at which fat oxidation is within 10 %
of the peak rate (mean zone 55–72 %VO₂max in their sample). The package
therefore needs three recordings per participant: a resting measurement
(the basal state), the graded MFO test, and a maximal test (or a known
VO₂max) to express every step as %VO₂max.

## 2. Input data

The three tables shipped with the package are anonymised recordings of
one participant, averaged every 20 s (`step_time = 20`).

``` r

head(basal_df)   # resting measurement, 45 records = 15 min
#>                  Time   HR VO2 VCO2  RER BF VE PETCO2
#> 1 1899-12-31 00:00:20 75.0 292  256 0.88 13  8   35.4
#> 2 1899-12-31 00:00:40 71.0 261  223 0.86 14  7   35.9
#> 3 1899-12-31 00:01:00 73.4 276  247 0.90 15  8   35.3
#> 4 1899-12-31 00:01:20 75.0 280  242 0.86 13  8   35.0
#> 5 1899-12-31 00:01:40 69.6 277  244 0.88 14  7   36.4
#> 6 1899-12-31 00:02:00 66.2 258  221 0.86 14  7   35.3
head(MFO_df)     # graded MFO test, 72 records = 8 steps of 3 min
#>                  Time   HR Load VO2 VCO2  RER BF VE PETCO2
#> 1 1899-12-31 00:00:20 90.2   25 635  487 0.77 17 18   35.8
#> 2 1899-12-31 00:00:40 94.9   25 627  479 0.76 16 19   35.6
#> 3 1899-12-31 00:01:00 93.3   25 634  468 0.74 14 17   36.1
#> 4 1899-12-31 00:01:20 95.6   25 646  486 0.75 16 18   35.3
#> 5 1899-12-31 00:01:40 93.5   25 630  483 0.77 17 18   36.6
#> 6 1899-12-31 00:02:00 99.4   25 679  517 0.76 16 17   35.7
head(VO2max_df)  # maximal graded test
#>                  Time    HR Load  VO2 VCO2  RER BF VE PETCO2
#> 1 1899-12-31 00:00:20 110.7   75  894  706 0.79 20 26   35.8
#> 2 1899-12-31 00:00:40 109.4   75  938  732 0.78 18 24   35.7
#> 3 1899-12-31 00:01:00 110.1   75  930  727 0.78 17 27   35.4
#> 4 1899-12-31 00:01:20 120.9  100 1191  994 0.83 19 31   37.4
#> 5 1899-12-31 00:01:40 117.4  100 1270 1061 0.84 20 29   36.9
#> 6 1899-12-31 00:02:00 119.0  100 1207 1030 0.85 20 29   36.6
```

Each table must have, at regular intervals of `step_time` seconds, the
columns

| Column | Unit         | Used for                        |
|--------|--------------|---------------------------------|
| `VO2`  | mL/min       | substrate oxidation, %VO₂max    |
| `VCO2` | mL/min       | substrate oxidation             |
| `RER`  | — (VCO₂/VO2) | basal window, `RER_cutoff`      |
| `HR`   | beats/min    | heart rate at Fatmax (optional) |

An optional `Load` column (W or km/h) gives Fatmax and the Fatmax zone
in load units. Other columns (`Time`, `BF`, `VE`, `PETCO2`) are ignored.
Columns with other names are mapped with the `col_name_*` arguments of
[`MFOs()`](https://jorgedelro.github.io/MFO/reference/MFOs.md). Heart
rate never decides which rows or steps are dropped: without HR,
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) warns and
returns `NA` for the heart-rate outputs, and MFO and Fatmax do not
change.

## 3. Step by step

[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) runs the
whole pipeline in one call. Here each step is rebuilt by hand, with the
same defaults: Frayn equations, 3-min steps, the last 60 s of each step,
P3 fit.

### 3.1 VO₂max

VO₂max is the highest rolling mean of VO₂ in the maximal test over
`vo2max_window` seconds (default 30). With 20-s records a 30-s window is
rounded up to 2 records (40 s). This averaging is a rule of the package.

``` r

step_time <- 20
n_vo2max <- ceiling(30 / step_time)                         # 2 records
VO2max <- max(stats::filter(VO2max_df$VO2, rep(1 / n_vo2max, n_vo2max), sides = 1),
              na.rm = TRUE)
c(VO2max = VO2max, instantaneous_max = max(VO2max_df$VO2))
#>            VO2max instantaneous_max 
#>              3315              3442
```

### 3.2 Basal window

The first 5 min of the resting recording are discarded. In the rest, the
package takes the 5-min window with the lowest coefficient of variation
(CV = SD / mean) of `cv_var`, here RER. Both durations are rules of the
package.

``` r

window <- 300 / step_time                                   # 15 records = 5 min
rest <- basal_df[-seq_len(window), ]                        # drop the first 5 min
cv <- sapply(seq_len(nrow(rest) - window + 1), function(i) {
  x <- rest$RER[i:(i + window - 1)]
  sd(x) / mean(x)
})
best <- which.min(cv)
basal_window <- rest[best:(best + window - 1), c("VO2", "VCO2", "RER", "HR")]
basal <- colMeans(basal_window)
round(basal, 3)
#>     VO2    VCO2     RER      HR 
#> 244.933 201.467   0.823  64.313
```

### 3.3 Step averaging

Each 3-min step has 9 records; only the last `steady_state_duration`
seconds (60 s = 3 records) are averaged, as Chenevière et al.
([2009](#ref-cheneviere2009)) did with the last minute of each step.

``` r

records_per_step <- 180 / step_time                         # 9
records_steady <- 60 / step_time                            # 3
mfo <- data.frame(MFO_df)
mfo$step <- rep(seq_len(nrow(mfo) %/% records_per_step), each = records_per_step)
position <- ave(mfo$step, mfo$step, FUN = seq_along)
steady <- mfo[position > records_per_step - records_steady, ]
steps <- aggregate(cbind(VO2, VCO2, RER, HR) ~ step, data = steady, FUN = mean)
steps$porc_VO2 <- steps$VO2 / VO2max * 100
round(steps, 2)
#>   step     VO2    VCO2  RER     HR porc_VO2
#> 1    1  660.00  509.33 0.77  95.13    19.91
#> 2    2  843.33  662.67 0.78 110.30    25.44
#> 3    3 1063.00  879.00 0.83 120.43    32.07
#> 4    4 1358.33 1162.67 0.85 137.60    40.98
#> 5    5 1626.67 1465.00 0.90 145.57    49.07
#> 6    6 1907.33 1787.67 0.94 154.87    57.54
#> 7    7 2233.00 2142.67 0.96 170.87    67.36
#> 8    8 2477.67 2550.67 1.03 178.30    74.74
```

If the recording ends in the middle of a step,
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) warns with
the length of that incomplete step and drops it, unless
`use_incomplete_step = TRUE`. Here 72 records are exactly 8 steps.

### 3.4 Stoichiometric equation

With VO₂ and VCO₂ in L/min, the equations of Frayn
([1983](#ref-frayn1983)) (the default, `author = "Frayn"`) are

``` math
\text{CHO} = 4.55\,\dot{V}\text{CO}_2 - 3.21\,\dot{V}\text{O}_2,
\qquad \text{FAT} = 1.67\,\dot{V}\text{O}_2 - 1.67\,\dot{V}\text{CO}_2 .
```

`author = "Peronnet"` uses the coefficients derived from Table 1 of
Péronnet and Massicotte ([1991](#ref-peronnet1991)) (4.58519 / 3.22597
and 1.69469 / 1.70130), because the article prints no equation.
`author = "Jeukendrup"` uses the exercise equations printed by
Jeukendrup and Wallis ([2005](#ref-jeukendrup2005)) (Table 5), one CHO
equation for 40–50 % and one for 50–75 %VO₂max; it needs VO₂max and
warns for steps outside 40–75 %VO₂max. The same equation is applied to
the basal window.

``` r

frayn <- function(VO2, VCO2) {
  data.frame(CHO = 4.55 * VCO2 / 1000 - 3.21 * VO2 / 1000,
             FAT = 1.67 * VO2 / 1000 - 1.67 * VCO2 / 1000)
}
steps <- cbind(steps, frayn(steps$VO2, steps$VCO2))
basal_ox <- frayn(basal[["VO2"]], basal[["VCO2"]])
round(steps[, c("step", "porc_VO2", "RER", "CHO", "FAT")], 3)
#>   step porc_VO2   RER   CHO    FAT
#> 1    1   19.910 0.773 0.199  0.252
#> 2    2   25.440 0.783 0.308  0.302
#> 3    3   32.066 0.827 0.587  0.307
#> 4    4   40.975 0.853 0.930  0.327
#> 5    5   49.070 0.903 1.444  0.270
#> 6    6   57.536 0.940 2.011  0.200
#> 7    7   67.360 0.960 2.581  0.151
#> 8    8   74.741 1.030 3.652 -0.122
round(basal_ox, 3)
#>    CHO   FAT
#> 1 0.13 0.073
```

Energy expenditure (`Kcal` in the output) uses 4 kcal/g CHO and 9 kcal/g
fat with `energy_equivalents = "classic"`, the default in 0.2.x. With
`"source"` it uses the values of the equation’s source: 3.8683 / 9.7460
kcal/g ([Péronnet and Massicotte 1991](#ref-peronnet1991)), also for
Frayn, who gives none, or 3.95 (40–50 %VO₂max) / 4.07 (50–75 %VO₂max)
and 9.75 kcal/g ([Jeukendrup and Wallis 2005](#ref-jeukendrup2005),
Table 5). MFO and Fatmax do not depend on this choice.

### 3.5 RER cutoff and negative fat oxidation

With Frayn’s coefficients FAT = 1.67 VO₂ (1 − RER), so any step with RER
\> 1 gives a negative fat oxidation, which is an artefact. Two arguments
handle it. `RER_cutoff` removes the steps above a threshold before
anything else (section 6). `negative_FAT` decides what happens to the
remaining negative values: `"truncate"` (default) sets them to 0,
`"exclude"` drops the step and `"keep"` leaves them.

``` r

steps[steps$FAT < 0, c("step", "RER", "FAT")]
#>   step  RER      FAT
#> 8    8 1.03 -0.12191
steps$FAT[steps$FAT < 0] <- 0                                # negative_FAT = "truncate"
```

By default the basal point is not part of the fit
(`include_basal = FALSE`, section 6).

### 3.6 Curve fit

The default method, P3, fits a third-degree polynomial of FAT on
%VO₂max. Fatmax is the root of its derivative that gives the highest FAT
within the measured range, and MFO is the fitted FAT at that root.

``` r

p3 <- lm(FAT ~ porc_VO2 + I(porc_VO2^2) + I(porc_VO2^3), data = steps)
b <- coef(p3)
roots <- Re(polyroot(c(b[2], 2 * b[3], 3 * b[4])))           # FAT'(x) = 0
roots <- roots[roots >= min(steps$porc_VO2) & roots <= max(steps$porc_VO2)]
fat_at <- function(x) predict(p3, newdata = data.frame(porc_VO2 = x))
Fatmax <- roots[which.max(fat_at(roots))]
MFO_hand <- unname(fat_at(Fatmax))
c(MFO = MFO_hand, Fatmax = Fatmax, R2 = summary(p3)$r.squared)
#>        MFO     Fatmax         R2 
#>  0.3167120 36.1703807  0.9711575
```

### 3.7 Outputs

The Fatmax zone is the range of fitted intensities with FAT ≥ 90 % of
MFO ([Achten et al. 2002](#ref-achten2002)), searched on a grid of 1000
points. The crossover point is the intensity at which CHO overtakes FAT,
interpolated linearly between the two steps where FAT − CHO changes
sign, following the crossover concept of Brooks and Mercier
([1994](#ref-brooks1994)). Heart rate at Fatmax is interpolated linearly
from the step values.

``` r

grid <- seq(min(steps$porc_VO2), max(steps$porc_VO2), length.out = 1000)
zone <- range(grid[fat_at(grid) >= 0.9 * MFO_hand])
diff_ox <- steps$FAT - steps$CHO
i <- which(diff(sign(diff_ox)) != 0)[1]
crossover <- approx(diff_ox[i:(i + 1)], steps$porc_VO2[i:(i + 1)], xout = 0)$y
HR_Fatmax <- approx(steps$porc_VO2, steps$HR, xout = Fatmax)$y
round(c(zone_lower = zone[1], zone_upper = zone[2],
        crossover = crossover, HR_Fatmax = HR_Fatmax), 2)
#> zone_lower zone_upper  crossover  HR_Fatmax 
#>      24.19      48.34      24.85     128.34
```

The same analysis in one call:

``` r

res <- MFO(step_time = 20, db_MFO = MFO_df, db_basal = basal_df,
           db_graded = VO2max_df, cv_var = "RER", author = "Frayn",
           energy_equivalents = "classic")
#> VO2max: a 30-s window is not a multiple of step_time (20 s); using 2 record(s) = 40 s.
#> VO2max_type: age not given, so the heart-rate criterion of VO2max is not evaluated and VO2max is labelled from the plateau only. Set age to evaluate it (shown once per session).
#> Warning in MFO(step_time = 20, db_MFO = MFO_df, db_basal = basal_df, db_graded
#> = VO2max_df, : 1 step(s) with negative fat oxidation detected (RER > 1.0
#> artifact).
hand <- c(VO2max, MFO_hand, Fatmax, zone, crossover, HR_Fatmax,
          basal_ox$CHO, basal_ox$FAT)
package <- c(res$VO2max, res$MFO, res$FAT_MAX, res$FatMax_zone_lower,
             res$FatMax_zone_upper, res$crossover_point, res$FAT_MAX_HR,
             res$x_CHO, res$x_FAT)
all.equal(unname(hand), unname(package))
#> [1] TRUE
```

The warning reports the step with RER \> 1 that was truncated (3.5); the
message reports the effective VO₂max window (3.1). `res$MFO_db` is the
step table that entered the fit: `Step` numbers the steps of the test
and `Load` is the measured load of each step (W). `res$FAT_MAX_load`
gives Fatmax in W, interpolated linearly between steps.

``` r

res$MFO_db
#>   Step Load       VO2      VCO2        HR       RER       CHO       FAT
#> 2    1   25  660.0000  509.3333  95.13333 0.7733333 0.1988667 0.2516133
#> 3    2   50  843.3333  662.6667 110.30000 0.7833333 0.3080333 0.3017133
#> 4    3   75 1063.0000  879.0000 120.43333 0.8266667 0.5872200 0.3072800
#> 5    4  100 1358.3333 1162.6667 137.60000 0.8533333 0.9298833 0.3267633
#> 6    5  125 1626.6667 1465.0000 145.56667 0.9033333 1.4441500 0.2699833
#> 7    6  150 1907.3333 1787.6667 154.86667 0.9400000 2.0113433 0.1998433
#> 8    7  175 2233.0000 2142.6667 170.86667 0.9600000 2.5812033 0.1508567
#> 9    8  200 2477.6667 2550.6667 178.30000 1.0300000 3.6522233 0.0000000
#>        Kcal porc_VO2
#> 2  3.059987 19.90950
#> 3  3.947553 25.43992
#> 4  5.114400 32.06637
#> 5  6.660403 40.97536
#> 6  8.206450 49.06988
#> 7  9.843963 57.53645
#> 8 11.682523 67.36048
#> 9 13.511703 74.74108
res$MFO_plot
```

![Fat and carbohydrate oxidation (g/min) against %VO2max for the example
participant: observed steps, fitted P3 curves, shaded Fatmax zone and
vertical lines at Fatmax and at the crossover
point.](mfo-workflow_files/figure-html/mfo-db-1.png)

## 4. Choosing a method

`method` chooses how the peak is located:

- **P3** (default): third-degree polynomial; it can fit an asymmetric
  curve.
- **P2**: second-degree polynomial; its vertex forces a symmetric curve.
- **MV** (measured values): the step with the highest observed FAT, no
  fit; its resolution is one step, and the Fatmax zone is interpolated
  linearly between steps.
- **MRER**: following Pérez-Martín et al.
  ([2001](#ref-perezmartin2001)), as described by Chenevière et al.
  ([2009](#ref-cheneviere2009)), (1 − RER) and VO₂ are fitted as
  straight lines of intensity and Fatmax is the vertex of FAT = 1.7 (1 −
  RER) VO₂, whatever `author` says. It falls back to MV with a warning
  if the vertex is not a maximum inside the measured range. Until v0.2.0
  the method called `"MRER"` was in fact MV.

To compare them, a small helper runs
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) with the
example data and keeps the warnings as text:

``` r

run_MFO <- function(...) {
  warnings <- character(0)
  out <- withCallingHandlers(
    suppressMessages(MFO(step_time = 20, db_MFO = MFO_df, db_basal = basal_df,
                         db_graded = VO2max_df, cv_var = "RER", author = "Frayn",
                         energy_equivalents = "classic", ...)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  out$warnings <- warnings
  out
}
```

``` r

methods <- c("P3", "P2", "MV", "MRER")
by_method <- lapply(methods, function(m) run_MFO(method = m))
knitr::kable(data.frame(
  method = methods,
  MFO = sapply(by_method, `[[`, "MFO"),
  Fatmax = sapply(by_method, `[[`, "FAT_MAX"),
  zone_lower = sapply(by_method, `[[`, "FatMax_zone_lower"),
  zone_upper = sapply(by_method, `[[`, "FatMax_zone_upper"),
  zone_method = sapply(by_method, `[[`, "FatMax_zone_method"),
  R2 = sapply(by_method, `[[`, "R_squared"),
  RMSE = sapply(by_method, `[[`, "RMSE")
), digits = 3, caption = "MFO (g/min) and Fatmax and zone (%VO2max) by method.")
```

| method |   MFO | Fatmax | zone_lower | zone_upper | zone_method          |    R2 |  RMSE |
|:-------|------:|-------:|-----------:|-----------:|:---------------------|------:|------:|
| P3     | 0.317 | 36.170 |     24.191 |     48.341 | fitted curve         | 0.971 | 0.017 |
| P2     | 0.315 | 36.336 |     23.971 |     48.725 | fitted curve         | 0.971 | 0.017 |
| MV     | 0.327 | 40.975 |     24.630 |     45.596 | linear interpolation |    NA |    NA |
| MRER   | 0.327 | 35.787 |     24.520 |     47.078 | fitted curve         | 0.927 | 0.038 |

MFO (g/min) and Fatmax and zone (%VO2max) by method. {.table}

In the comparison by Chenevière et al. ([2009](#ref-cheneviere2009)),
MRER was less accurate than SIN and P3. Whatever method you choose, look
at the observed steps next to the fitted value: the difference shows how
much the fit adds.

## 5. Fat oxidation kinetics with the SIN model

Chenevière et al. ([2009](#ref-cheneviere2009)) describe the whole
curve, normalised to %MFO, with a sine function of three parameters
(their eq. \[14\]):

``` math
\%\text{MFO}(x) = \sin\left\{\left[\frac{\pi^{1/s}}{\pi + 2d}\,(Kx + d + t)\right]^{s}\right\},
\qquad K = \frac{\pi}{100},\quad x = \%\dot{V}\text{O}_{2\max}.
```

With d = 0, s = 1 and t = 0 it is a half sine wave with its peak at 50
%VO₂max and zeros at 0 and 100 %VO₂max. **d** (dilatation) widens (d \>
0) or narrows (d \< 0) the curve; **s** (symmetry) skews it: s \> 1 is a
rightward asymmetry and 0 \< s \< 1 a leftward one ([Chenevière et al.
2009](#ref-cheneviere2009)); **t** (translation) shifts the whole curve
left (t \> 0) or right (t \< 0).
[`MFO_kinetics()`](https://jorgedelro.github.io/MFO/reference/MFO_kinetics.md)
fits the model by nonlinear least squares directly to the observed
steps, without smoothing. By default (`fit = "absolute"`) fat oxidation
is fitted in g/min with MFO as a fourth parameter; `fit = "normalised"`
first divides it by the highest observed step, as Chenevière et al.
([2009](#ref-cheneviere2009)) did, which biases the shape unless a step
falls exactly on Fatmax
([`vignette("validation")`](https://jorgedelro.github.io/MFO/articles/validation.md)).
Fatmax_SIN and Fatmin come from closed forms of eq. \[14\]; Fatmin is
the second zero of the curve (set `fatmin_threshold` to use a proportion
of MFO instead).

``` r

kin <- MFO_kinetics(res$MFO_db)
knitr::kable(data.frame(
  parameter = c("d", "s", "t"),
  estimate = c(kin$d, kin$s, kin$t),
  std_error = c(kin$d_se, kin$s_se, kin$t_se)
), digits = 3)
```

| parameter | estimate | std_error |
|:----------|---------:|----------:|
| d         |   -0.237 |     0.524 |
| s         |    1.102 |     0.698 |
| t         |    0.509 |     0.555 |

``` r

round(c(FatMax_SIN = kin$FatMax_SIN, Fatmin = kin$Fatmin, R2 = kin$R_squared), 2)
#> FatMax_SIN     Fatmin         R2 
#>      36.61      76.26       0.97
kin$MFO_kinetics_plot
```

![Fat oxidation as %MFO against %VO2max: observed steps, the basic SIN
curve in grey and the fitted SIN curve in orange between its two zeros;
d, s, t, Fatmin and R² in the
subtitle.](mfo-workflow_files/figure-html/sin-1.png)

[`MFO_kinetics()`](https://jorgedelro.github.io/MFO/reference/MFO_kinetics.md)
fits every row it receives, so the SIN inherits the choices made in
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md). In this
example the last step has RER \> 1: truncated to zero it is a point of
the curve, excluded it is not. `RER_cutoff = 1` gives the selection of
Chenevière et al. ([2009](#ref-cheneviere2009)), who averaged only the
steps with RER ≤ 1.0.

``` r

sin_row <- function(label, fit) {
  k <- suppressWarnings(MFO_kinetics(fit$MFO_db))
  data.frame(setting = label, steps = nrow(fit$MFO_db), d = k$d, s = k$s,
             t = k$t, FatMax_SIN = k$FatMax_SIN, Fatmin = k$Fatmin)
}
knitr::kable(rbind(
  sin_row("negative_FAT = \"truncate\"", res),
  sin_row("negative_FAT = \"exclude\"", run_MFO(negative_FAT = "exclude")),
  sin_row("RER_cutoff = 1", run_MFO(RER_cutoff = 1))
), digits = 3, caption = "SIN parameters; Fatmax_SIN and Fatmin in %VO2max.")
```

| setting                   | steps |      d |     s |     t | FatMax_SIN | Fatmin |
|:--------------------------|------:|-------:|------:|------:|-----------:|-------:|
| negative_FAT = “truncate” |     8 | -0.237 | 1.102 | 0.509 |     36.614 | 76.258 |
| negative_FAT = “exclude”  |     7 | -0.417 | 0.565 | 0.043 |     33.439 | 85.340 |
| RER_cutoff = 1            |     7 | -0.417 | 0.565 | 0.043 |     33.439 | 85.340 |

SIN parameters; Fatmax_SIN and Fatmin in %VO2max. {.table}

A single step moves Fatmin by several points here, which is why the
setting must be reported. The absolute fit needs 5 steps and the
normalised one 4; with fewer the SIN is not fitted
(`convergence = FALSE`); with 4–5 steps it is fitted with a warning, and
6 or more steps are recommended.

## 6. Sensitivity to protocol decisions

### RER cutoff

`RER_cutoff` accepts a number or a name. `"classic"` is 1.00; `"safe"`
is 0.95, the threshold Amaro-Gahete et al.
([2019](#ref-amarogahete2019)) recommend to end the test safely;
`"sedentary"` (0.93) and `"trained"` (0.90) are the mean RER at MFO they
found in sedentary and trained people. Lower cutoffs leave fewer steps:

``` r

cutoffs <- list(none = NULL, classic = "classic", safe = "safe",
                sedentary = "sedentary", trained = "trained")
by_cutoff <- lapply(cutoffs, function(cut) run_MFO(RER_cutoff = cut))
knitr::kable(data.frame(
  RER_cutoff = names(cutoffs),
  steps = sapply(by_cutoff, function(r) nrow(r$MFO_db)),
  MFO = sapply(by_cutoff, `[[`, "MFO"),
  Fatmax = sapply(by_cutoff, `[[`, "FAT_MAX"),
  R2 = sapply(by_cutoff, `[[`, "R_squared"),
  warnings = sapply(by_cutoff, function(r) length(r$warnings)),
  row.names = NULL
), digits = 3)
```

| RER_cutoff | steps |   MFO | Fatmax |    R2 | warnings |
|:-----------|------:|------:|-------:|------:|---------:|
| none       |     8 | 0.317 | 36.170 | 0.971 |        1 |
| classic    |     7 | 0.325 | 33.882 | 0.973 |        0 |
| safe       |     6 | 0.323 | 35.744 | 0.965 |        0 |
| sedentary  |     5 | 0.326 | 36.887 | 0.914 |        1 |
| trained    |     4 | 0.309 | 29.449 | 1.000 |        1 |

``` r

by_cutoff$trained$warnings
#> [1] "The curve is fitted with 4 exercise step(s); at least 6 are recommended (min_steps). A low RER_cutoff or negative_FAT = \"exclude\" removes steps."
```

With `"trained"` only 4 steps remain and
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) warns that
at least `min_steps` (default 6) are recommended. Its R² of 1 is not a
good fit: four points and four coefficients make the polynomial pass
through every point. A low cutoff only works if the protocol provides
enough steps below it.

### Basal point as step 0

`include_basal = TRUE` adds the resting point as step 0 of the fit, and
of the SIN model, which departs from Chenevière et al.
([2009](#ref-cheneviere2009)). The default `FALSE` reproduces the
results of MFO 0.1.0 and 0.2.0.

``` r

by_basal <- list(`FALSE` = res, `TRUE` = run_MFO(include_basal = TRUE))
knitr::kable(data.frame(
  include_basal = names(by_basal),
  rows = sapply(by_basal, function(r) nrow(r$MFO_db)),
  MFO = sapply(by_basal, `[[`, "MFO"),
  Fatmax = sapply(by_basal, `[[`, "FAT_MAX"),
  R2 = sapply(by_basal, `[[`, "R_squared"),
  FatMax_SIN = sapply(by_basal, function(r)
    suppressWarnings(MFO_kinetics(r$MFO_db))$FatMax_SIN),
  row.names = NULL
), digits = 3)
```

| include_basal | rows |   MFO | Fatmax |    R2 | FatMax_SIN |
|:--------------|-----:|------:|-------:|------:|-----------:|
| FALSE         |    8 | 0.317 | 36.170 | 0.971 |     36.614 |
| TRUE          |    9 | 0.322 | 36.112 | 0.975 |     35.819 |

## 7. Protocols, load and VO₂max

### 7.1 Describing the protocol

[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) cuts the
test into steps from `step_duration` and `steady_state_duration`.
[`MFO_protocol()`](https://jorgedelro.github.io/MFO/reference/MFO_protocol.md)
describes the test in one object and also covers steps of different
duration, loads relative to body mass, ramps and single-day tests. The
default reproduces the two arguments:

``` r

MFO_protocol()
#> <MFO_protocol> step 
#>   steps:        180 s 
#>   averaged:    last 60 s of each step
#>   load unit:    W 
#>   mode:         cycling
```

With `"step_variable"` each step has its own duration; the last one is
repeated until the data end. If the first two 3-min stages of the
example had been a single 6-min warm-up step, its last minute would be
the last minute of stage 2, so the 7 steps are stages 2 to 8:

``` r

warm_up <- MFO_protocol("step_variable", step_duration = c(360, 180))
r_var <- run_MFO(protocol = warm_up)
all.equal(r_var$MFO_db$VO2, res$MFO_db$VO2[2:8])
#> [1] TRUE
```

### 7.2 Load and Fatmax in watts

The example test has a `Load` column (25 W in the first stage, +25 W per
stage), averaged per step like VO₂. Fatmax and the Fatmax zone are
converted to watts by linear interpolation of load against %VO₂max
between steps, as heart rate at Fatmax:

``` r

res$MFO_db[, c("Step", "Load", "porc_VO2")]
#>   Step Load porc_VO2
#> 2    1   25 19.90950
#> 3    2   50 25.43992
#> 4    3   75 32.06637
#> 5    4  100 40.97536
#> 6    5  125 49.06988
#> 7    6  150 57.53645
#> 8    7  175 67.36048
#> 9    8  200 74.74108
c(Fatmax_W = res$FAT_MAX_load, zone_lower_W = res$FatMax_zone_lower_load,
  zone_upper_W = res$FatMax_zone_upper_load)
#>     Fatmax_W zone_lower_W zone_upper_W 
#>     86.51649     44.35272    122.74787
approx(res$MFO_db$porc_VO2, res$MFO_db$Load, xout = res$FAT_MAX)$y
#> [1] 86.51649
```

Without a `Load` column, the load schedule of the protocol is used
(`load_start + (Step - 1) * load_increment`), and `load_source` says so:

``` r

no_load <- MFO_df[, setdiff(names(MFO_df), "Load")]
r_sched <- suppressWarnings(suppressMessages(
  MFO(step_time = 20, db_MFO = no_load, db_basal = basal_df, db_graded = VO2max_df,
      cv_var = "RER", author = "Frayn", energy_equivalents = "classic",
      protocol = MFO_protocol(load_start = 25, load_increment = 25))))
c(r_sched$load_source, round(r_sched$FAT_MAX_load, 1))
#> [1] "protocol" "86.5"
```

With `MFO_protocol("relative")` a `Load` column in W is divided by
`body_mass` and the results are in W/kg.

### 7.3 VO₂max or VO₂peak

[`VO2max_from_test()`](https://jorgedelro.github.io/MFO/reference/VO2max_from_test.md)
takes the same rolling-mean VO₂max as
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) and checks
whether the graded test was maximal with three criteria: a plateau of
VO₂ between the last two stages (an increase of at most 150 mL/min, the
threshold of Taylor et al. 1955 as reported by Howley et al.
([1995](#ref-howley1995))), a peak RER of at least 1.10, and a peak
heart rate within 10 bpm of the predicted HRmax (208 − 0.7 × age by
default, Tanaka et al. ([2001](#ref-tanaka2001)); optionally 220 − age,
the equation in common use that Tanaka et al. ([2001](#ref-tanaka2001))
revisit). `hr_criterion = "percent"` uses instead at least `hr_percent`
% of the predicted HRmax (90 % by default). The value is labelled
“VO2max” with a plateau, or without one when both RER and heart rate
meet their thresholds, and “VO2peak” otherwise.

These are the criteria used most often in the literature, not validated
thresholds: Midgley et al. ([2007](#ref-midgley2007)) (Table I) counted
the criteria of 29 studies published in *Med Sci Sports Exerc* in
1993–94 (the survey of Howley et al. ([1995](#ref-howley1995))), 39
published there in 2005–06 and 207 published in four journals in
2005–06. RER ≥ 1.10 and a plateau ≤ 150 mL/min were the most frequent,
and for heart rate “within 10 bpm of the age-predicted HRmax”, followed
by “≥ 90 %”. A “VO2max” label therefore says that the usual criteria are
met, not that a true maximum was proven. The heart-rate criterion needs
`age`; the example participant is taken as 30 years old here.

``` r

VO2max_from_test(VO2max_df, step_time = 20, age = 30)
#> VO2max: a 30-s window is not a multiple of step_time (20 s); using 2 record(s) = 40 s.
#> <MFO_VO2max> VO2max = 3315.0 ml/min (highest 40-s mean)
#>   plateau  not met        value 247, threshold 150
#>   RER      met            value 1.16, threshold 1.1
#>   HR       met            value 184.65, threshold 177
```

[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) returns the
label as `VO2max_type`. Without `age` the heart-rate criterion is not
evaluated, so the example would be labelled “VO2peak”. Thresholds and
the HRmax equation are arguments of
[`VO2max_from_test()`](https://jorgedelro.github.io/MFO/reference/VO2max_from_test.md),
whose result can be passed to
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) as
`VO2max`.

### 7.4 Ramps and single-day tests

In a ramp the load rises continuously ([Teso et al.
2025](#ref-physiologia2025)). `MFO_protocol("ramp")` replaces steps by
windows of `ramp_window` s (30 s by default), one every `ramp_step` s.
Overlapping windows are not independent, so `min_steps` counts
non-overlapping windows, and `method = "MV"` is not available because
there are no steps to read a measured maximum from.

In a single-day test the maximal test follows the MFO test in the same
recording ([Marín-Galindo et al. 2026](#ref-smhs2026)).
`MFO_protocol("single_day", cut_time = )` gives the time at which the
MFO test ends; the records after it are used as the graded test. Joining
the two example tables reproduces the separate analysis:

``` r

cols <- c("HR", "Load", "VO2", "VCO2", "RER")
one_recording <- rbind(MFO_df[, cols], VO2max_df[, cols])
r_day <- suppressWarnings(suppressMessages(
  MFO(step_time = 20, db_MFO = one_recording, db_basal = basal_df,
      cv_var = "RER", author = "Frayn", energy_equivalents = "classic",
      protocol = MFO_protocol("single_day", cut_time = nrow(MFO_df) * 20))))
c(MFO = r_day$MFO - res$MFO, Fatmax = r_day$FAT_MAX - res$FAT_MAX)
#>    MFO Fatmax 
#>      0      0
```

Detecting the cut automatically from the analyser’s phase markers
belongs to the importers planned for MFO 0.3.0.

## 8. Reporting

The paragraph below is generated from the results of this example;
replace the protocol details (in brackets) with your own. HRmax is taken
here as the highest 20-s heart rate of the maximal test.

``` r

HRmax <- max(VO2max_df$HR)
final <- run_MFO(HRmax = HRmax)
n_steps <- sum(final$MFO_db$Step != 0)
```

> Substrate oxidation was computed from the mean VO2 and VCO2 of the
> last 60 s of each 3-min step with the equations of Frayn (1983), with
> urinary nitrogen set to zero. VO2max (3315 mL/min) was the highest
> 40-s rolling mean of VO2 in the maximal test. The resting value was
> the mean of the 5-min window with the lowest coefficient of variation
> of RER after discarding the first 5 min. Negative fat oxidation rates
> (RER \> 1) were set to zero and the resting point was not included in
> the fit. MFO and Fatmax were determined with a third-degree polynomial
> of fat oxidation on %VO2max fitted to 8 steps (R² = 0.97). The Fatmax
> zone was defined as the intensities eliciting at least 90% of MFO
> (Achten et al., 2002). Fat oxidation kinetics were described with the
> SIN model (Chenevière et al., 2009). MFO was 0.32 g/min at 36.2%
> VO2max (87 W, 128 bpm, 68.7% HRmax; Fatmax zone 24.2–48.3% VO2max);
> the SIN parameters were d = -0.24, s = 1.10 and t = 0.51, with Fatmin
> at 76.3% VO2max. Analyses were run with the R package MFO, version
> 0.2.1.9000, \[protocol: ergometer, initial load and increment, fasting
> and pre-test conditions\].

Add MFO relative to body mass or fat-free mass when you have them
(`body_mass`, `fat_free_mass`). Also report the day-to-day error of the
measure when you interpret individual values: in Chrzanowski-Smith et
al. ([2020](#ref-chrzanowski2020)) (n = 99) the coefficient of variation
was 21 % for MFO and 26 % for Fatmax, and in Croci et al.
([2014](#ref-croci2014)) (n = 15) the CV of Fatmax was 16.4 % with SIN,
18.6 % with P3 and 20.8 % with MV.

## 9. Batch processing with `MFOs()`

[`MFOs()`](https://jorgedelro.github.io/MFO/reference/MFOs.md) applies
the same analysis to many participants and returns one row per
participant. With `from = "folder"` each participant has a subfolder
with three xlsx files; with `from = "files"` each participant has one
xlsx file with three sheets. The example builds two participants in a
temporary folder: P01 is the example data and P02 the same data with VO₂
and VCO₂ scaled by 1.1 (same RER), so that the two rows differ.

``` r

root <- file.path(tempdir(), "mfo-batch")
dir.create(root, showWarnings = FALSE)
scale_gas <- function(db, k) transform(db, VO2 = VO2 * k, VCO2 = VCO2 * k)
for (id in c("P01", "P02")) {
  k <- if (id == "P01") 1 else 1.1
  dir.create(file.path(root, id), showWarnings = FALSE)
  openxlsx::write.xlsx(scale_gas(basal_df, k), file.path(root, id, "basal_df.xlsx"))
  openxlsx::write.xlsx(scale_gas(MFO_df, k), file.path(root, id, "MFO_df.xlsx"))
  openxlsx::write.xlsx(scale_gas(VO2max_df, k), file.path(root, id, "VO2max_df.xlsx"))
}
list.files(root, recursive = TRUE)
#> [1] "P01/basal_df.xlsx"  "P01/MFO_df.xlsx"    "P01/VO2max_df.xlsx"
#> [4] "P02/basal_df.xlsx"  "P02/MFO_df.xlsx"    "P02/VO2max_df.xlsx"
```

[`MFOs()`](https://jorgedelro.github.io/MFO/reference/MFOs.md) returns
the table and writes no files. To save the plots of each participant and
the table, give a folder with `output_dir` (for instance
`output_dir = "MFO_output"`); `save_plot`, `save_result` and
`output_format` choose what is written there. Every warning is repeated
with the participant ID in front.

``` r

batch <- MFOs(from = "folder", path = root,
              db_basal_name = "basal_df", db_MFO_name = "MFO_df",
              db_graded_name = "VO2max_df", step_time = 20, cv_var = "RER",
              author = "Frayn", energy_equivalents = "classic")
#> MFOs() returns the results and writes no files. To save the plots and the results table, give output_dir, e.g. output_dir = "MFO_output" (up to v0.2.1 they were written in the working directory; shown once per session).
#> Processing: P01
#> VO2max: a 30-s window is not a multiple of step_time (20 s); using 2 record(s) = 40 s.
#> Warning: P01: 1 step(s) with negative fat oxidation detected (RER > 1.0
#> artifact).
#> Processing: P02
#> VO2max: a 30-s window is not a multiple of step_time (20 s); using 2 record(s) = 40 s.
#> Warning: P02: 1 step(s) with negative fat oxidation detected (RER > 1.0
#> artifact).
knitr::kable(batch[, c("ID", "MFO_g_min", "FAT_MAX_perVO2max", "VO2max",
                       "FatMax_zone_lower", "FatMax_zone_upper", "d", "s", "t",
                       "Fatmin")], digits = 3)
```

| ID | MFO_g_min | FAT_MAX_perVO2max | VO2max | FatMax_zone_lower | FatMax_zone_upper | d | s | t | Fatmin |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| P01 | 0.317 | 36.17 | 3315.0 | 24.19 | 48.34 | -0.237 | 1.102 | 0.509 | 76.26 |
| P02 | 0.348 | 36.17 | 3646.5 | 24.19 | 48.34 | -0.237 | 1.102 | 0.509 | 76.26 |

## 10. Heart-rate zones and reference values

[`MFO_zones()`](https://jorgedelro.github.io/MFO/reference/MFO_zones.md)
turns a result into a prescription in heart rate and places MFO and
Fatmax among published reference values. It takes the result of
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) or the
table of [`MFOs()`](https://jorgedelro.github.io/MFO/reference/MFOs.md).

### 10.1 One participant

``` r

zones <- MFO_zones(res)
#> No percentile for 1 result(s) with mode "cycling": the reference (Amaro-Gahete et al. 2018) was measured walking on a treadmill, and the mode of exercise changes MFO and Fatmax. Set MFO_protocol(mode = ) if the test was walking or running.
zones
#> MFO zones
#>   Fatmax:      36.2% VO2max, 128 bpm, 69.5% HRmax
#>   Fatmax zone: 24.2-48.3% VO2max, 107-145 bpm, 57.9-78.4% HRmax
#>   HRmax:       185 bpm (measured)
#>   Reference:   Amaro-Gahete 2018: Sedentary adults (n = 167)
#>     MFO 0.32 g/min: no percentile
#>     Fatmax 36.2 % VO2max: no percentile
#>     Differences: mode: cycling (reference: treadmill walking, no percentile); method: P3 (reference: third-degree polynomial through (0;0), Croci et al. 2014); fasting: reference 5-6 h, not overnight
```

Fatmax and the limits of the Fatmax zone are given in % VO₂max, in bpm
(interpolated linearly between steps, as `FAT_MAX_HR`) and in % HRmax.
The HRmax is, in this order, the `HRmax` you give (here or in
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md)), the peak
HR measured in the graded test (`HR_peak`: the highest mean HR over the
same window as VO₂max, 40 s here) or, only if you ask with
`predicted_HRmax = TRUE` and `age`, the predicted HRmax of Tanaka et al.
([2001](#ref-tanaka2001)) (208 − 0.7 × age; `HRmax_formula = "fox"` for
220 − age). `HRmax_source` says which one was used. Here it is the
measured peak, 185 bpm.

### 10.2 No percentile for a cycling test

The reference values are the percentiles of Table 1 of Amaro-Gahete et
al. ([2018](#ref-amarogahete2018)) (dataset `reference_MFO`): 167
sedentary adults tested **walking on a treadmill**. The mode of exercise
changes MFO and Fatmax, so a result only gets a percentile when
`MFO_protocol(mode = )` is `"walking"` or `"running"`. The example data
come from a cycle ergometer (the default `mode = "cycling"`), so the
message above explains why `MFO_percentile` and `Fatmax_percentile` are
`NA`. The Fatmax zone in heart rate is still returned.

To show a percentile, the next chunk uses a **simulated** test, not the
example data: one participant walking (`MFO_protocol(mode = "walking")`)
from
[`simulate_MFO_sessions()`](https://jorgedelro.github.io/MFO/reference/simulate_MFO_sessions.md),
whose MFO and Fatmax are drawn from its sedentary defaults, the mean and
SD of the same Table 1 (0.34 ± 0.10 g/min, 44.2 ± 12.4 % VO₂max). VO₂max
has no default and must be given; its value (2500 ml/min here) is
arbitrary and does not change MFO in g/min or Fatmax in % VO₂max. The
protocol is passed on to
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md), which is
where the mode comes from.

``` r

sim <- simulate_MFO_sessions(n_participants = 1, n_sessions = 1,
                             population = list(VO2max = c(2500, 0)),
                             protocol = MFO_protocol(mode = "walking"),
                             seed = 4)
s1 <- sim$data$P01$S1
res_walk <- MFO(step_time = sim$settings$step_time, db_MFO = s1$db_MFO,
                db_basal = s1$db_basal, db_graded = s1$db_graded,
                cv_var = "RER", author = "Frayn",
                energy_equivalents = "classic", age = 30,
                protocol = sim$settings$protocol)
#> VO2max: a 30-s window is not a multiple of step_time (20 s); using 2 record(s) = 40 s.
z <- MFO_zones(res_walk, sex = "male", age_group = "young")
knitr::kable(z[, c("MFO", "MFO_percentile_label", "FAT_MAX",
                   "Fatmax_percentile_label", "reference", "reference_n")],
             digits = 2)
```

| MFO | MFO_percentile_label | FAT_MAX | Fatmax_percentile_label | reference | reference_n |
|---:|:---|---:|:---|:---|---:|
| 0.41 | P66 | 41.92 | P64 | Amaro-Gahete 2018: Sedentary young adult men | 41 |

The simulated truth was MFO = 0.409 g/min and Fatmax = 42.2 % VO₂max.
The seed was chosen for a clean example. With other seeds (for example
`seed = 15`) the simulated Fatmax lands on the last step, and
[`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md) warns that
Fatmax “is at the last exercise step … the maximum is at the edge of the
measured range”: see the section *Quality warnings* of
[`?MFO`](https://jorgedelro.github.io/MFO/reference/MFO.md).

The percentile is interpolated linearly between the published P20, P40,
P60 and P80. Below P20 or above P80 the label is `"< P20"` or `"> P80"`:
there is no extrapolation. A percentile always comes with its group
(`reference`) and its N (`reference_n`); with small groups, such as the
19 middle-aged men, read it with care. The group is chosen with `sex`,
`age_group` (`"young"`, 22.1 ± 2.2 years; `"middle-aged"`, 52.1 ± 4.6
years) and `weight_status` (`"normal"`, `"overweight"`, `"obese"`), only
in the combinations Table 1 prints. The source does not publish its age
or BMI cut-offs, so the group is never deduced from a numeric age or
BMI, and `weight_status` cannot be combined with `sex` or `age_group`.

### 10.3 Reading `reference_differences`

A percentile is only meaningful if the test was done in the same way.
`reference_differences` lists every way in which the result differs from
the reference test:

``` r

strsplit(z$reference_differences, "; ")[[1]]
#> [1] "method: P3 (reference: third-degree polynomial through (0;0), Croci et al. 2014)"
#> [2] "fasting: reference 5-6 h, not overnight"
```

- **mode**: running is compared with walking, and the difference is
  stated; cycling gets no percentile.
- **equation**: the reference used Frayn ([1983](#ref-frayn1983))
  without protein; another `author` is listed.
- **protocol**: the reference used 3-min steps averaged over the last 60
  s; other step lengths, ramps or relative protocols are listed.
- **method**: always listed. The reference fitted a third-degree
  polynomial through the origin (0;0) ([Croci et al.
  2014](#ref-croci2014)), unlike the unconstrained `"P3"` of
  [`MFO()`](https://jorgedelro.github.io/MFO/reference/MFO.md).
- **fasting**: always listed. The reference participants fasted 5–6 h,
  not overnight; check how long your participants fasted.

### 10.4 Recommendation for obesity

With `population = "obesity"` and `body_fat` (%), the zone in % HRmax is
compared with the range of the meta-regression of Chávez-Guevara et al.
([2023](#ref-chavezguevara2023)): 61–66 % HRpeak with more than 35 %
body fat and 57–64 % HRpeak with less than 35 %. The source does not
cover exactly 35.0 %, so then there is no range.

``` r

zo <- MFO_zones(res, population = "obesity", body_fat = 38)
knitr::kable(zo[, c("zone_lower_porcHRmax", "zone_upper_porcHRmax",
                    "obesity_range_lower", "obesity_range_upper", "obesity_zone")],
             digits = 1)
```

| zone_lower_porcHRmax | zone_upper_porcHRmax | obesity_range_lower | obesity_range_upper | obesity_zone |
|---:|---:|---:|---:|:---|
| 57.9 | 78.4 | 61 | 66 | partly overlaps |

`obesity_zone` is `"inside"` when the whole individual zone falls in the
range, `"partly overlaps"` or `"outside"`; read it with the numbers in %
HRpeak next to it. The range refers to the **measured** HRpeak: with a
predicted HRmax it is still shown, with a warning. % HRpeak is preferred
to % VO₂max in obesity because the HR–VO₂ relation is more stable than a
measured VO₂max, which is often submaximal in these patients. The
recommendation is only given when you ask for it with
`population = "obesity"`; `body_fat` alone does not trigger it.

### 10.5 Many participants

With the table of
[`MFOs()`](https://jorgedelro.github.io/MFO/reference/MFOs.md), `HRmax`,
`age`, `body_fat`, `sex`, `age_group` and `weight_status` take one
value, or one per participant (here the body fat of P01 and P02; the
message about cycling is the same as above):

``` r

zb <- MFO_zones(batch, sex = "male", population = "obesity",
                body_fat = c(38, 30))
knitr::kable(zb[, c("ID", "HRmax", "HRmax_source", "zone_lower_porcHRmax",
                    "zone_upper_porcHRmax", "obesity_range_lower",
                    "obesity_range_upper", "obesity_zone", "reference_n")],
             digits = 1)
```

| ID | HRmax | HRmax_source | zone_lower_porcHRmax | zone_upper_porcHRmax | obesity_range_lower | obesity_range_upper | obesity_zone | reference_n |
|:---|---:|:---|---:|---:|---:|---:|:---|---:|
| P01 | 184.6 | measured | 57.9 | 78.4 | 61 | 66 | partly overlaps | 60 |
| P02 | 184.6 | measured | 57.9 | 78.4 | 57 | 64 | partly overlaps | 60 |

## References

Achten, J., M. Gleeson, and A. E. Jeukendrup. 2002. “Determination of
the Exercise Intensity That Elicits Maximal Fat Oxidation.” *Medicine
and Science in Sports and Exercise* 34: 92–97.
<https://doi.org/10.1097/00005768-200201000-00015>.

Amaro-Gahete, F. J., G. Sanchez-Delgado, J. M. A. Alcantara, et al.
2019. “Optimizing Maximal Fat Oxidation Assessment by a Treadmill-Based
Graded Exercise Protocol: When Should the Test End?” *Frontiers in
Physiology* 10: 909. <https://doi.org/10.3389/fphys.2019.00909>.

Amaro-Gahete, F. J., G. Sanchez-Delgado, and J. R. Ruiz. 2018.
“Commentary: Contextualising Maximal Fat Oxidation During Exercise:
Determinants and Normative Values.” *Frontiers in Physiology* 9: 1460.
<https://doi.org/10.3389/fphys.2018.01460>.

Brooks, G. A., and J. Mercier. 1994. “Balance of Carbohydrate and Lipid
Utilization During Exercise: The ‘Crossover’ Concept.” *Journal of
Applied Physiology* 76 (6): 2253–61.
<https://doi.org/10.1152/jappl.1994.76.6.2253>.

Chávez-Guevara, I. A., F. J. Amaro-Gahete, A. Ramos-Jiménez, and J. F.
Brun. 2023. “Toward Exercise Guidelines for Optimizing Fat Oxidation
During Exercise in Obesity: A Systematic Review and Meta-Regression.”
*Sports Medicine* 53 (12): 2399–416.
<https://doi.org/10.1007/s40279-023-01897-y>.

Chenevière, X., D. Malatesta, E. M. Peters, and F. Borrani. 2009. “A
Mathematical Model to Describe Fat Oxidation Kinetics During Graded
Exercise.” *Medicine and Science in Sports and Exercise* 41: 1615–25.
<https://doi.org/10.1249/MSS.0b013e31819e2f91>.

Chrzanowski-Smith, O. J., R. M. Edinburgh, M. P. Thomas, et al. 2020.
“The Day-to-Day Reliability of Peak Fat Oxidation and FATMAX.” *European
Journal of Applied Physiology* 120: 1745–59.
<https://doi.org/10.1007/s00421-020-04397-3>.

Croci, I., F. Borrani, N. M. Byrne, et al. 2014. “Reproducibility of
Fatmax and Fat Oxidation Rates During Exercise in Recreationally Trained
Males.” *PLoS ONE* 9: e97930.
<https://doi.org/10.1371/journal.pone.0097930>.

Frayn, K. N. 1983. “Calculation of Substrate Oxidation Rates in Vivo
from Gaseous Exchange.” *Journal of Applied Physiology* 55: 628–34.

Howley, E. T., D. R. Bassett, and H. G. Welch. 1995. “Criteria for
Maximal Oxygen Uptake: Review and Commentary.” *Medicine and Science in
Sports and Exercise* 27 (9): 1292–301.
<https://doi.org/10.1249/00005768-199509000-00009>.

Jeukendrup, A. E., and G. A. Wallis. 2005. “Measurement of Substrate
Oxidation During Exercise by Means of Gas Exchange Measurements.”
*International Journal of Sports Medicine* 26 (Suppl 1): S28–37.

Marín-Galindo, A., E. Opazo-Díaz, M. Ramírez-Jiménez, et al. 2026.
“Validity and Reliability of VO2max Determination Immediately After a
Maximal Fat Oxidation Assessment in Pre-Diabetes/Type 2 Diabetes.”
*Sports Medicine and Health Science* 8 (3): 327–34.
<https://doi.org/10.1016/j.smhs.2025.02.004>.

Maunder, E., D. J. Plews, and A. E. Kilding. 2018. “Contextualising
Maximal Fat Oxidation During Exercise: Determinants and Normative
Values.” *Frontiers in Physiology* 9: 599.

Midgley, A. W., L. R. McNaughton, R. Polman, and D. Marchant. 2007.
“Criteria for Determination of Maximal Oxygen Uptake: A Brief Critique
and Recommendations for Future Research.” *Sports Medicine* 37 (12):
1019–28. <https://doi.org/10.2165/00007256-200737120-00002>.

Pérez-Martín, A., M. Dumortier, E. Raynaud, et al. 2001. “Balance of
Substrate Oxidation During Submaximal Exercise in Lean and Obese
People.” *Diabetes and Metabolism* 27: 466–74.

Péronnet, F., and D. Massicotte. 1991. “Table of Nonprotein Respiratory
Quotient: An Update.” *Canadian Journal of Sport Sciences* 16: 23–29.

Tanaka, H., K. D. Monahan, and D. R. Seals. 2001. “Age-Predicted Maximal
Heart Rate Revisited.” *Journal of the American College of Cardiology*
37 (1): 153–56. <https://doi.org/10.1016/s0735-1097(00)01054-8>.

Teso, M., L. Ferrari, A. L. Colosio, and S. Pogliaghi. 2025. “Indexes of
Fat Oxidation from Ramp Vs. Graded Incremental Protocols in
Postmenopausal Women.” *Physiologia* 5 (1): 3.
<https://doi.org/10.3390/physiologia5010003>.
