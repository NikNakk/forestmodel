
<!-- README.md is generated from README.Rmd. Please edit that file -->

# forestmodel

<!-- badges: start -->

[![Build
Status](https://travis-ci.org/NikNakk/forestmodel.svg?branch=master)](https://travis-ci.org/NikNakk/forestmodel)
[![AppVeyor Build
Status](https://ci.appveyor.com/api/projects/status/github/NikNakk/forestmodel?branch=master&svg=true)](https://ci.appveyor.com/project/NikNakk/forestmodel)
[![](http://cranlogs.r-pkg.org/badges/grand-total/forestmodel?color=blue)](https://cran.r-project.org/package=forestmodel)
[![R build
status](https://github.com/NikNakk/forestmodel/workflows/R-CMD-check/badge.svg)](https://github.com/NikNakk/forestmodel/actions)
[![CRAN
status](https://www.r-pkg.org/badges/version/forestmodel)](https://CRAN.R-project.org/package=forestmodel)
<!-- badges: end -->

This is an R package to generate forest plots of the coefficients of
models produced by `lm`, `glm`, `survival::coxph`, etc.

The main function is `forest_model`, with a helper function
`default_forest_panels` to produce the necessary `panels` `data.frame`.

## Installation

The package can be installed using `install.packages`. It needs Hadley
Wickham’s `broom`, `dplyr`, `gpplot2` and `lazyeval` packages.

Development takes place on the github repository
<https://github.com/NikNakk/forestmodel/>.

## Installation

You can install the released version of forestmodel from
[CRAN](https://CRAN.R-project.org) with:

``` r
install.packages("forestmodel")
```

And the development version from [GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("NikNakk/forestmodel")
```

## Example

``` r
library(forestmodel)
library(survival)
library(dplyr)
pretty_lung <- lung %>%
  transmute(time,
            status,
            Age = age,
            Sex = factor(sex, labels = c("Male", "Female")),
            ECOG = factor(lung$ph.ecog),
            `Meal Cal` = meal.cal)

print(forest_model(coxph(Surv(time, status) ~ ., pretty_lung)))
```

<img src="man/figures/README-example-1.png" width="100%" />

Specifying the covariates to show:

``` r
print(forest_model(coxph(Surv(time, status) ~ ., pretty_lung), 
                   covariates = c("Age", "Sex")))
```

<img src="man/figures/README-select_variables-1.png" width="100%" />

<<<<<<< HEAD
### Continuous predictors

Display adjusted contrasts for a spline or other continuous predictor rather
than its individual basis coefficients:

```r
fit <- lm(mpg ~ splines::ns(wt, df = 3) + factor(am), data = mtcars)
forest_model(fit, continuous = list(
  wt = forest_continuous(at = 2:5, reference = 3, label = "Weight (1000 lb)")
))
forest_model(fit, continuous = list(
  wt = forest_continuous(at = 2:5, reference = 3, display = "curve")
))
```

Names in `continuous` refer to the original predictor. The curve shows the
predictor vertically and its contrast on the common forest axis, with a
pointwise confidence band. For logistic and Cox models, the log-scale
contrasts are exponentiated for display as usual. The joint Wald p-value
is reported on the heading row; it is not a test of non-linearity.
Use `return_data = TRUE` for extracted values (dense curve values are in
the `.curve` list-column). Supply `continuous_data` if original data cannot
be recovered, preserving original row names. `continuous_vcov` overrides
the covariance matrix only for the requested continuous contrasts.
The feature is opt-in and currently supports single fits using
`lm`, `glm` and ordinary `coxph`. Interactions involving the predictor require explicit conditioning. Offsets, special Cox terms and rank-deficient fits are not supported.
Curve ticks must be equally spaced, with the reference inside their range;
explicit limits must contain the full confidence band.

Conditional contrasts: use `forest_continuous(condition = list(sex = "Female"))` or `forest_continuous(by = "sex")` for a separate block per observed category. All blocks use the same reference value and the complete analysis-sample N; their joint Wald tests are conditional on the stated modifier values, not interaction tests.
=======
See the [publication customisation guide](inst/doc/customisation.md) for headings, custom p-values, model lists, limits and fixed-size exports.
>>>>>>> origin/feature/publication-quality
