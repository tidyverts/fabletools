
<!-- README.md is generated from README.Rmd. Please edit that file -->

# fabletools <a href="https://fabletools.tidyverts.org"><img src="man/figures/logo.svg" align="right" height="139" style="height: 139px; width: auto;" alt="fabletools website" /></a>

<!-- badges: start -->

[![R build
status](https://github.com/tidyverts/fabletools/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/tidyverts/fabletools/actions/workflows/R-CMD-check.yaml)
[![Code test
coverage](https://codecov.io/gh/tidyverts/fabletools/branch/master/graph/badge.svg)](https://app.codecov.io/gh/tidyverts/fabletools?branch=master)
[![lifecycle](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html)
[![CRAN
status](https://www.r-pkg.org/badges/version/fabletools)](https://CRAN.R-project.org/package=fabletools)
<!-- badges: end -->

fabletools is the foundation of the [tidyverts](https://tidyverts.org)
forecasting framework. It provides the lightweight infrastructure for
the forecasting workflow, including the shared interfaces that let
models, forecasts and evaluation tools from any package work together.
Models and methods are provided by extension packages, such as
[fable](https://fable.tidyverts.org) and
[feasts](https://feasts.tidyverts.org), which build on fabletools
without depending on models and methods they don’t need.

Most of this documentation is written for extension package developers.
To forecast with these tools, see [Using fabletools](#using-fabletools).

## Why build on fabletools?

Writing a forecasting method usually means writing far more than the
method. The user still needs a way to specify the model, apply it to
many series, transform the data and back-transform the forecasts,
represent forecast uncertainty, and evaluate accuracy. fabletools
handles this workflow once, for every model. An extension package
implements only what is specific to its method, mainly how to estimate
the model and how to forecast from it.

A model built on fabletools gets these features without any extra work:

- **A consistent formula interface.** Models are specified with a
  formula, like `lm()`, so users only need to learn your model’s
  specials (e.g. `pdq()` in `ARIMA()`, or `season()` and `trend()`).
- **Transformations handled outside the model.** Any transformation on
  the left side of the formula (`log(y)`, `box_cox(y, 0.3)`,
  `log(y + 1)`) is applied before your model sees the data. Forecasts
  are back-transformed into distributions automatically, so your model
  never needs its own transformation support.
- **Forecasting at scale.** Key variables identify each series
  throughout the workflow, so `model()` fits every model to every series
  in a single call. The independent work for each series and model can
  be run in parallel. A model that fails on one series becomes a
  `NULL model` with a warning, and the rest of the batch is kept.
- **Probabilistic forecasts.** Forecasts are full probability
  distributions, described in [Forecast
  distributions](#forecast-distributions) below.
- **Accuracy evaluation.** Point, interval, distributional and
  directional accuracy measures, skill scores, and cross-validation all
  work with any model. `score()` scores each individual forecast, and
  `accuracy()` summarises these scores across series, models and
  forecast origins.
- **Composite models.** Your model can be used as a component of
  `decomposition_model()` and of combinations (`(ets + my_model) / 2`),
  and these composites are themselves models.
- **Model modifiers.** Bootstrapped and simulated sample paths
  (`bootstrap_iid()`, `simulate_iid()`), conformal prediction intervals
  (`conformal_scp()`), and hierarchical and grouped forecast
  reconciliation (`reconcile_mint()`, `reconcile_bu()`, …) wrap any
  model.
- **Tidy outputs.** Fitted models are stored in a mable (model table),
  and forecasts in a fable (forecast table). Both are data frames, so
  they work with dplyr, tidyr and ggplot2
  ([ggtime](https://pkg.mitchelloharawild.com/ggtime/)), and with
  `tidy()`, `glance()` and `augment()` from broom.

## Forecast distributions

Forecasts in fabletools are probability distributions, not point
forecasts with fixed prediction intervals. They are stored as vectors
from the
[distributional](https://pkg.mitchelloharawild.com/distributional/)
package, in a column of the fable alongside the time index and keys. A
model only needs to return a forecast distribution for each future time
point. This can be any distribution that distributional supports, from
parametric families (normal, Student’s t, Poisson, negative binomial, …)
to mixtures and sample paths.

Everything else uses the distribution, so it works the same way for
every model:

- **Back-transformation.** Forecasts of a transformed response are
  transformed distributions (shown as `t(N(...))`), so their means,
  quantiles and intervals are computed on the original scale.
- **Summaries.** Point forecasts (`mean()`, `median()`), quantiles,
  prediction intervals (`hilo()`) and highest density regions (`hdr()`)
  are all computed from the distribution, at whatever levels the user
  needs.
- **Evaluation.** Distributional accuracy measures, such as CRPS and
  quantile scores, evaluate the whole forecast distribution.
- **Graphics.** Forecast distributions can be plotted with
  [ggtime](https://pkg.mitchelloharawild.com/ggtime/) and
  [ggdist](https://mjskay.github.io/ggdist/).

## Consistency by construction

Every stage of the workflow passes a standard object to the next: a
tsibble of data goes into `model()`, which returns a mable of models,
and `forecast()` returns a fable of forecast distributions. fabletools
defines the contracts for these objects. A contract fixes only the shape
of each stage’s inputs and outputs, and leaves you free to implement
your method however you like. Because every package follows the same
contracts, each verb works the same way whichever package provides the
method.

The parts of the workflow that you can extend include:

- **Models**: new models for estimating and forecasting time series,
  used with `model()` alongside models from any other package.
- **Accuracy measures**: any function of the forecast errors or forecast
  distribution can be passed to `accuracy()`.
- **Features**: functions that compute features of a time series can be
  registered with `register_feature()` for use with `features()`.
- **Transformations**: new invertible transformations can be created
  with `new_transformation()`.
- **Decompositions**: decomposition methods return a dable
  (decomposition table), so that their components can be modelled with
  `decomposition_model()`.

The [Extending fabletools:
Models](https://fabletools.tidyverts.org/articles/extension_models.html)
vignette walks through building a model package.

## Installation

You could install the **stable** version on
[CRAN](https://cran.r-project.org/package=fabletools):

``` r
install.packages("fabletools")
```

You can install the **development** version from
[GitHub](https://github.com/tidyverts/fabletools):

``` r
# install.packages("remotes")
remotes::install_github("tidyverts/fabletools")
```

## Using fabletools

To forecast with these tools, load fable (or another extension package
that provides models), which makes the fabletools workflow available.
The book [Forecasting: Principles and
Practice](https://otexts.com/fpp3/) is a complete introduction to the
workflow.

The example below forecasts the number of overnight trips in each
Australian state, and in Australia as a whole. Everything except the
model functions (`ETS()`, `ARIMA()` and `SNAIVE()` from fable) is
provided by fabletools, and works the same way with models from any
extension package.

``` r
library(fable)
library(tsibble)
library(dplyr)

# Add the national total to the state-level series
tourism_state <- tourism |>
  aggregate_key(State, Trips = sum(Trips))

# Fit three models to all nine series, then combine and reconcile them
fit <- tourism_state |>
  filter_index(~ "2015 Q4") |>
  model(
    ets = ETS(log(Trips)),
    arima = ARIMA(log(Trips)),
    snaive = SNAIVE(Trips)
  ) |>
  mutate(
    combination = (ets + arima) / 2,
    coherent = reconcile_mint(ets)
  )
fit
#> # A mable: 9 x 6
#> # Key:     State [9]
#>   State                       ets                             arima   snaive
#>   <chr*>                  <model>                           <model>  <model>
#> 1 ACT                <ETS(A,N,N)>            <ARIMA(0,0,2) w/ mean> <SNAIVE>
#> 2 New South Wales    <ETS(A,N,A)>          <ARIMA(1,0,1)(2,1,0)[4]> <SNAIVE>
#> 3 Northern Territory <ETS(M,N,M)>          <ARIMA(1,0,0)(2,1,0)[4]> <SNAIVE>
#> 4 Queensland         <ETS(A,N,A)> <ARIMA(0,1,1)(0,0,2)[4] w/ drift> <SNAIVE>
#> 5 South Australia    <ETS(M,N,M)>          <ARIMA(1,0,1)(0,1,1)[4]> <SNAIVE>
#> 6 Tasmania           <ETS(M,N,A)>          <ARIMA(0,0,0)(2,1,0)[4]> <SNAIVE>
#> 7 Victoria           <ETS(M,N,M)>          <ARIMA(1,0,1)(0,1,1)[4]> <SNAIVE>
#> 8 Western Australia  <ETS(M,N,M)>            <ARIMA(3,0,0) w/ mean> <SNAIVE>
#> 9 <aggregated>       <ETS(A,N,A)>          <ARIMA(1,0,1)(2,1,0)[4]> <SNAIVE>
#> # ℹ 2 more variables: combination <models>, coherent <model>

# Forecast distributions for the next two years
fc <- forecast(fit, h = "2 years")
fc
#> # A fable: 360 x 5 [1Q]
#> # Key:     State, .model [45]
#>    State  .model Quarter            Trips .mean
#>    <chr*> <chr>    <qtr>           <dist> <dbl>
#>  1 ACT    ets    2016 Q1 t(N(6.3, 0.017))  559.
#>  2 ACT    ets    2016 Q2 t(N(6.3, 0.017))  559.
#>  3 ACT    ets    2016 Q3 t(N(6.3, 0.017))  559.
#>  4 ACT    ets    2016 Q4 t(N(6.3, 0.018))  559.
#>  5 ACT    ets    2017 Q1 t(N(6.3, 0.018))  559.
#>  6 ACT    ets    2017 Q2 t(N(6.3, 0.018))  560.
#>  7 ACT    ets    2017 Q3 t(N(6.3, 0.019))  560.
#>  8 ACT    ets    2017 Q4 t(N(6.3, 0.019))  560.
#>  9 ACT    arima  2016 Q1 t(N(6.3, 0.016))  565.
#> 10 ACT    arima  2016 Q2 t(N(6.2, 0.017))  516.
#> # ℹ 350 more rows

# Evaluate point and distributional accuracy against the data held out
fc |>
  accuracy(tourism_state, measures = list(RMSE = RMSE, CRPS = CRPS)) |>
  group_by(.model) |>
  summarise(RMSE = mean(RMSE), CRPS = mean(CRPS))
#> # A tibble: 5 × 3
#>   .model       RMSE  CRPS
#>   <chr>       <dbl> <dbl>
#> 1 arima        381.  233.
#> 2 coherent     475.  397.
#> 3 combination  410.  344.
#> 4 ets          464.  273.
#> 5 snaive       490.  295.
```
