
<!-- README.md is generated from README.Rmd. Please edit that file -->

# msmobs

<!-- badges: start -->

[![Codecov test
coverage](https://codecov.io/gh/zabore/msmobs/graph/badge.svg)](https://app.codecov.io/gh/zabore/msmobs)
[![R-CMD-check](https://github.com/zabore/msmobs/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/zabore/msmobs/actions/workflows/R-CMD-check.yaml)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

msmobs is an R package under development for fitting marginal structural
models to observational data with right-censored time-to-event outcomes
using pooled logistic regression.

## Installation

You can install the development version of msmobs from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("zabore/msmobs")
```

## Development status

The package currently implements:

- Input validation and preparation of treatment-line data.
- Support for two or more treatment categories, baseline covariates, and
  an optional time-varying confounder.
- Construction of prior treatment histories.
- Estimation of denominator probabilities using separate multinomial
  logistic regression models at each treatment line.
- Treatment assignment model diagnostics, including convergence status
  and patients per degree of freedom (PPD).

Numerator estimation, weight construction and truncation, and weighted
outcome modeling have not yet been implemented. The current version
returns intermediate results for inspection and evaluation during
development. The structure of the returned object is subject to change.

## Example

### Example data

The package includes a simulated dataset, `msm_example`, containing 500
patients receiving up to three lines of treatment across three treatment
categories (A, B, and C).

``` r
library(msmobs)
library(survival)

head(msm_example)
#>   id       time status age comorbidity treatment    tstart          L
#> 1  1  0.2039969      1  54          No         C  0.000000  1.5384302
#> 2  2 24.6969299      1  58          No         C  0.000000 -0.1097103
#> 3  2 24.6969299      1  58          No         A  6.620502 -0.1477803
#> 4  2 24.6969299      1  58          No         B 10.672937  1.1465140
#> 5  3  5.8240091      1  76          No         B  0.000000  0.5114708
#> 6  3  5.8240091      1  76          No         A  5.579723 -0.3021256
```

This illustrates the expected input data structure: one row per patient
per treatment line, with baseline covariates and survival outcomes
repeated across treatment lines.

The dataset contains:

- `id`: Patient identifier.
- `time`, `status`: Observed survival time and event indicator.
- `age`, `comorbidity`: Baseline covariates.
- `treatment`: Treatment assignment at the current line.
- `tstart`: Start time of the current treatment line.
- `L`: Time-varying confounder measured at the current treatment line.

All times are measured relative to each patient’s initial treatment
assignment, which occurs at time zero. Treatment line numbers are
inferred from the ordering of treatment start times within each patient.

### Model specification

The `msmobs()` function accepts a survival formula with baseline
covariates on the right-hand side. Additional arguments identify the
patient, treatment, treatment start time, and optional time-varying
confounder columns.

``` r
fit <- msmobs(
  Surv(time, status) ~ age + comorbidity,
  data = msm_example,
  id = id,
  treatment = treatment,
  tstart = tstart,
  tv_conf = L
)
```

### Treatment-line data

Internally, the package constructs a treatment-line dataset containing
the original data alongside derived variables used for weight estimation
and subsequent outcome modeling.

``` r
head(fit$treatment_data)
#>   id       time status age comorbidity treatment    tstart          L .line
#> 1  1  0.2039969      1  54          No         C  0.000000  1.5384302     1
#> 2  2 24.6969299      1  58          No         C  0.000000 -0.1097103     1
#> 3  2 24.6969299      1  58          No         A  6.620502 -0.1477803     2
#> 4  2 24.6969299      1  58          No         B 10.672937  1.1465140     3
#> 5  3  5.8240091      1  76          No         B  0.000000  0.5114708     1
#> 6  3  5.8240091      1  76          No         A  5.579723 -0.3021256     2
#>   .prior_treatment     .tstop .event .prior_treatment1 .prior_treatment2
#> 1             <NA>  0.2039969      1              <NA>              <NA>
#> 2             <NA>  6.6205016      0              <NA>              <NA>
#> 3                C 10.6729365      0                 C              <NA>
#> 4                A 24.6969299      1                 C                 A
#> 5             <NA>  5.5797235      0              <NA>              <NA>
#> 6                B  5.8240091      1                 B              <NA>
```

The derived variables include:

- `.line`: Treatment line number.
- `.prior_treatment`: Immediately preceding treatment assignment.
- `.prior_treatment1`, `.prior_treatment2`, etc.: Treatment assignments
  at each preceding treatment line.
- `.tstop`: End time of the current treatment line.
- `.event`: Event indicator for the current treatment interval.

### Denominator models

A separate treatment assignment model is fitted at each treatment line.
Each model includes baseline covariates, the current time-varying
confounder (if specified), and prior treatment history.

The fitted models are currently accessible through
`fit$denominator_models$models`.

``` r
lapply(fit$denominator_models$models, formula)
#> $`1`
#> treatment ~ age + comorbidity + L
#> attr(,"variables")
#> list(treatment, age, comorbidity, L)
#> attr(,"factors")
#>             age comorbidity L
#> treatment     0           0 0
#> age           1           0 0
#> comorbidity   0           1 0
#> L             0           0 1
#> attr(,"term.labels")
#> [1] "age"         "comorbidity" "L"          
#> attr(,"order")
#> [1] 1 1 1
#> attr(,"intercept")
#> [1] 1
#> attr(,"response")
#> [1] 1
#> attr(,"predvars")
#> list(treatment, age, comorbidity, L)
#> attr(,"dataClasses")
#>   treatment         age comorbidity           L 
#>    "factor"   "numeric"    "factor"   "numeric" 
#> <environment: 0x7851661230>
#> 
#> $`2`
#> treatment ~ age + comorbidity + L + .prior_treatment1
#> attr(,"variables")
#> list(treatment, age, comorbidity, L, .prior_treatment1)
#> attr(,"factors")
#>                   age comorbidity L .prior_treatment1
#> treatment           0           0 0                 0
#> age                 1           0 0                 0
#> comorbidity         0           1 0                 0
#> L                   0           0 1                 0
#> .prior_treatment1   0           0 0                 1
#> attr(,"term.labels")
#> [1] "age"               "comorbidity"       "L"                
#> [4] ".prior_treatment1"
#> attr(,"order")
#> [1] 1 1 1 1
#> attr(,"intercept")
#> [1] 1
#> attr(,"response")
#> [1] 1
#> attr(,"predvars")
#> list(treatment, age, comorbidity, L, .prior_treatment1)
#> attr(,"dataClasses")
#>         treatment               age       comorbidity                 L 
#>          "factor"         "numeric"          "factor"         "numeric" 
#> .prior_treatment1 
#>          "factor" 
#> <environment: 0x7851a1bb60>
#> 
#> $`3`
#> treatment ~ age + comorbidity + L + .prior_treatment1 + .prior_treatment2
#> attr(,"variables")
#> list(treatment, age, comorbidity, L, .prior_treatment1, .prior_treatment2)
#> attr(,"factors")
#>                   age comorbidity L .prior_treatment1 .prior_treatment2
#> treatment           0           0 0                 0                 0
#> age                 1           0 0                 0                 0
#> comorbidity         0           1 0                 0                 0
#> L                   0           0 1                 0                 0
#> .prior_treatment1   0           0 0                 1                 0
#> .prior_treatment2   0           0 0                 0                 1
#> attr(,"term.labels")
#> [1] "age"               "comorbidity"       "L"                
#> [4] ".prior_treatment1" ".prior_treatment2"
#> attr(,"order")
#> [1] 1 1 1 1 1
#> attr(,"intercept")
#> [1] 1
#> attr(,"response")
#> [1] 1
#> attr(,"predvars")
#> list(treatment, age, comorbidity, L, .prior_treatment1, .prior_treatment2)
#> attr(,"dataClasses")
#>         treatment               age       comorbidity                 L 
#>          "factor"         "numeric"          "factor"         "numeric" 
#> .prior_treatment1 .prior_treatment2 
#>          "factor"          "factor" 
#> <environment: 0x7851bb6fc8>
```

By default, all preceding treatment assignments are included as separate
main effects.

The coefficients of an individual treatment assignment model can also be
inspected.

``` r
coef(fit$denominator_models$models[["1"]])
#>   (Intercept)         age comorbidityYes         L
#> B  -2.7833577  0.04262246     0.02929958 0.3870578
#> C   0.6213112 -0.01828654     0.34719012 0.4654605
```

### Denominator probabilities

The fitted models are used to estimate the probability of receiving each
treatment category for every treatment assignment in the dataset.

``` r
head(fit$denominator_models$probabilities)
#>              A         B          C
#> [1,] 0.2825351 0.3165620 0.40090295
#> [2,] 0.4320645 0.3033403 0.26459518
#> [3,] 0.3797493 0.3325557 0.28769498
#> [4,] 0.3786885 0.2561892 0.36512238
#> [5,] 0.2847841 0.5476570 0.16755893
#> [6,] 0.2801544 0.6400745 0.07977108
```

The denominator of the inverse probability weight is the estimated
probability corresponding to the treatment actually received.

``` r
head(
  cbind(
    fit$treatment_data[, c("id", ".line", "treatment")],
    fit$denominator_models$probabilities,
    denominator = fit$denominator
  )
)
#>   id .line treatment         A         B          C denominator
#> 1  1     1         C 0.2825351 0.3165620 0.40090295   0.4009029
#> 2  2     1         C 0.4320645 0.3033403 0.26459518   0.2645952
#> 3  2     2         A 0.3797493 0.3325557 0.28769498   0.3797493
#> 4  2     3         B 0.3786885 0.2561892 0.36512238   0.2561892
#> 5  3     1         B 0.2847841 0.5476570 0.16755893   0.5476570
#> 6  3     2         A 0.2801544 0.6400745 0.07977108   0.2801544
```

Each row of the probability matrix and each element of the denominator
vector corresponds to the same row in the treatment-line dataset.

### Model diagnostics

Patients per degree of freedom (PPD) is calculated for each treatment
category at each treatment line as the number of patients receiving that
treatment divided by the number of columns in the model design matrix,
including the intercept.

``` r
fit$denominator_models$ppd
#>   .line treatment   n df    ppd
#> 1     1         A 196  4 49.000
#> 2     1         B 165  4 41.250
#> 3     1         C 139  4 34.750
#> 4     2         A  78  6 13.000
#> 5     2         B  87  6 14.500
#> 6     2         C  51  6  8.500
#> 7     3         A  44  8  5.500
#> 8     3         B  33  8  4.125
#> 9     3         C  24  8  3.000
```

Model convergence status is also retained for each treatment line, where
a value of zero indicates successful convergence.

``` r
fit$denominator_models$convergence
#>   .line convergence
#> 1     1           0
#> 2     2           0
#> 3     3           0
```

The package issues warnings for treatment groups containing fewer than
ten patients and for treatment assignment models that do not converge.
Every treatment category must be represented at every observed treatment
line.

### Alternative treatment history specifications

The `treatment_history` argument controls how prior treatment
assignments enter the treatment assignment models:

- `"full"` (default): Separate main effects for all preceding treatment
  assignments.
- `"previous"`: Only the immediately preceding treatment assignment.

``` r
fit_previous <- msmobs(
  Surv(time, status) ~ age + comorbidity,
  data = msm_example,
  id = id,
  treatment = treatment,
  tstart = tstart,
  tv_conf = L,
  treatment_history = "previous"
)

lapply(fit_previous$denominator_models$models, formula)
#> $`1`
#> treatment ~ age + comorbidity + L
#> attr(,"variables")
#> list(treatment, age, comorbidity, L)
#> attr(,"factors")
#>             age comorbidity L
#> treatment     0           0 0
#> age           1           0 0
#> comorbidity   0           1 0
#> L             0           0 1
#> attr(,"term.labels")
#> [1] "age"         "comorbidity" "L"          
#> attr(,"order")
#> [1] 1 1 1
#> attr(,"intercept")
#> [1] 1
#> attr(,"response")
#> [1] 1
#> attr(,"predvars")
#> list(treatment, age, comorbidity, L)
#> attr(,"dataClasses")
#>   treatment         age comorbidity           L 
#>    "factor"   "numeric"    "factor"   "numeric" 
#> <environment: 0x78510bcac0>
#> 
#> $`2`
#> treatment ~ age + comorbidity + L + .prior_treatment
#> attr(,"variables")
#> list(treatment, age, comorbidity, L, .prior_treatment)
#> attr(,"factors")
#>                  age comorbidity L .prior_treatment
#> treatment          0           0 0                0
#> age                1           0 0                0
#> comorbidity        0           1 0                0
#> L                  0           0 1                0
#> .prior_treatment   0           0 0                1
#> attr(,"term.labels")
#> [1] "age"              "comorbidity"      "L"                ".prior_treatment"
#> attr(,"order")
#> [1] 1 1 1 1
#> attr(,"intercept")
#> [1] 1
#> attr(,"response")
#> [1] 1
#> attr(,"predvars")
#> list(treatment, age, comorbidity, L, .prior_treatment)
#> attr(,"dataClasses")
#>        treatment              age      comorbidity                L 
#>         "factor"        "numeric"         "factor"        "numeric" 
#> .prior_treatment 
#>         "factor" 
#> <environment: 0x78511d1498>
#> 
#> $`3`
#> treatment ~ age + comorbidity + L + .prior_treatment
#> attr(,"variables")
#> list(treatment, age, comorbidity, L, .prior_treatment)
#> attr(,"factors")
#>                  age comorbidity L .prior_treatment
#> treatment          0           0 0                0
#> age                1           0 0                0
#> comorbidity        0           1 0                0
#> L                  0           0 1                0
#> .prior_treatment   0           0 0                1
#> attr(,"term.labels")
#> [1] "age"              "comorbidity"      "L"                ".prior_treatment"
#> attr(,"order")
#> [1] 1 1 1 1
#> attr(,"intercept")
#> [1] 1
#> attr(,"response")
#> [1] 1
#> attr(,"predvars")
#> list(treatment, age, comorbidity, L, .prior_treatment)
#> attr(,"dataClasses")
#>        treatment              age      comorbidity                L 
#>         "factor"        "numeric"         "factor"        "numeric" 
#> .prior_treatment 
#>         "factor" 
#> <environment: 0x785131c890>
```

The two specifications are equivalent at the first and second treatment
lines but differ at the third and subsequent lines.

We can compare the resulting denominator probabilities by treatment
line.

``` r
aggregate(
  abs(fit$denominator - fit_previous$denominator),
  by = list(line = fit$treatment_data$.line),
  FUN = max
)
#>   line         x
#> 1    1 0.0000000
#> 2    2 0.0000000
#> 3    3 0.1962636
```

We can also examine how the reduced model specification affects patients
per degree of freedom.

``` r
fit_previous$denominator_models$ppd
#>   .line treatment   n df       ppd
#> 1     1         A 196  4 49.000000
#> 2     1         B 165  4 41.250000
#> 3     1         C 139  4 34.750000
#> 4     2         A  78  6 13.000000
#> 5     2         B  87  6 14.500000
#> 6     2         C  51  6  8.500000
#> 7     3         A  44  6  7.333333
#> 8     3         B  33  6  5.500000
#> 9     3         C  24  6  4.000000
```

### Optional time-varying confounder

The time-varying confounder can be omitted when fitting the model.

``` r
fit_no_tv <- msmobs(
  Surv(time, status) ~ age + comorbidity,
  data = msm_example,
  id = id,
  treatment = treatment,
  tstart = tstart
)

lapply(fit_no_tv$denominator_models$models, formula)
#> $`1`
#> treatment ~ age + comorbidity
#> attr(,"variables")
#> list(treatment, age, comorbidity)
#> attr(,"factors")
#>             age comorbidity
#> treatment     0           0
#> age           1           0
#> comorbidity   0           1
#> attr(,"term.labels")
#> [1] "age"         "comorbidity"
#> attr(,"order")
#> [1] 1 1
#> attr(,"intercept")
#> [1] 1
#> attr(,"response")
#> [1] 1
#> attr(,"predvars")
#> list(treatment, age, comorbidity)
#> attr(,"dataClasses")
#>   treatment         age comorbidity 
#>    "factor"   "numeric"    "factor" 
#> <environment: 0x784c20d4d0>
#> 
#> $`2`
#> treatment ~ age + comorbidity + .prior_treatment1
#> attr(,"variables")
#> list(treatment, age, comorbidity, .prior_treatment1)
#> attr(,"factors")
#>                   age comorbidity .prior_treatment1
#> treatment           0           0                 0
#> age                 1           0                 0
#> comorbidity         0           1                 0
#> .prior_treatment1   0           0                 1
#> attr(,"term.labels")
#> [1] "age"               "comorbidity"       ".prior_treatment1"
#> attr(,"order")
#> [1] 1 1 1
#> attr(,"intercept")
#> [1] 1
#> attr(,"response")
#> [1] 1
#> attr(,"predvars")
#> list(treatment, age, comorbidity, .prior_treatment1)
#> attr(,"dataClasses")
#>         treatment               age       comorbidity .prior_treatment1 
#>          "factor"         "numeric"          "factor"          "factor" 
#> <environment: 0x784a50db28>
#> 
#> $`3`
#> treatment ~ age + comorbidity + .prior_treatment1 + .prior_treatment2
#> attr(,"variables")
#> list(treatment, age, comorbidity, .prior_treatment1, .prior_treatment2)
#> attr(,"factors")
#>                   age comorbidity .prior_treatment1 .prior_treatment2
#> treatment           0           0                 0                 0
#> age                 1           0                 0                 0
#> comorbidity         0           1                 0                 0
#> .prior_treatment1   0           0                 1                 0
#> .prior_treatment2   0           0                 0                 1
#> attr(,"term.labels")
#> [1] "age"               "comorbidity"       ".prior_treatment1"
#> [4] ".prior_treatment2"
#> attr(,"order")
#> [1] 1 1 1 1
#> attr(,"intercept")
#> [1] 1
#> attr(,"response")
#> [1] 1
#> attr(,"predvars")
#> list(treatment, age, comorbidity, .prior_treatment1, .prior_treatment2)
#> attr(,"dataClasses")
#>         treatment               age       comorbidity .prior_treatment1 
#>          "factor"         "numeric"          "factor"          "factor" 
#> .prior_treatment2 
#>          "factor" 
#> <environment: 0x78502262a8>
```

In this case, the denominator models include only baseline covariates
and prior treatment history.
