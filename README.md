
<!-- README.md is generated from README.Rmd. Please edit that file -->

# fcflow

Time series forecasting for R, built on
[tidymodels](https://www.tidymodels.org/).

`fcflow` puts classical time series models (ARIMA, exponential
smoothing, Prophet and others) and machine learning models from
`parsnip` into one workflow. You fit them the same way, compare them on
the same test set, and forecast with all of them at once.

## Installation

fcflow is not on CRAN. It installs from this GitHub repository, which is
private, so you need a GitHub personal access token that can read the
repository. Put the token in the `GITHUB_PAT` environment variable, for
example with a line `GITHUB_PAT=<your token>` in `~/.Renviron`, restart
R, and run:

``` r
# install.packages("remotes")
remotes::install_github("elkronos/forecast")
```

This leaves out the suggested packages that some models need: prophet
for `prophet_reg()` and `prophet_boost()`, xgboost for
`prophet_boost()`, `arima_boost()` and `boost_tree()` with the xgboost
engine, smooth for `adam_reg()` and the smooth_es engine of
`exp_smoothing()`, and thief for `temporal_hierarchy()`. The example
below uses prophet. Install the ones you need, or all of them:

``` r
install.packages(c("prophet", "xgboost", "smooth", "thief"))
```

The package installs and loads under the name `fcflow`. It cannot be
loaded in the same R session as upstream modeltime, because both
register the same models. After any error that names the other package,
restart R. See [NEWS.md](NEWS.md) for the changes and the table of
renamed functions.

## Models

Time series models included in `fcflow`:

| Function               | Engines                                                                                    |
|------------------------|--------------------------------------------------------------------------------------------|
| `arima_reg()`          | `auto_arima`, `arima`                                                                      |
| `arima_boost()`        | `auto_arima_xgboost`, `arima_xgboost`                                                      |
| `exp_smoothing()`      | `ets`, `croston`, `theta`, `smooth_es`, `brown`                                            |
| `prophet_reg()`        | `prophet`                                                                                  |
| `prophet_boost()`      | `prophet_xgboost`                                                                          |
| `seasonal_reg()`       | `tbats`, `stlm_ets`, `stlm_arima`                                                          |
| `nnetar_reg()`         | `nnetar`                                                                                   |
| `adam_reg()`           | `adam`, `auto_adam`                                                                        |
| `temporal_hierarchy()` | `thief`                                                                                    |
| `naive_reg()`          | `naive`, `snaive`, `drift`                                                                 |
| `window_reg()`         | `window_function` (the mean baseline: `window_size = "all"` with `window_function = mean`) |
| `intermittent_reg()`   | `croston`, `sba`, `tsb`, `adida` (intermittent demand)                                     |

Any `parsnip` regression model (for example `linear_reg()`,
`rand_forest()`, `boost_tree()`, `mars()`) can also be used, on its own
or inside a `workflow()`. `recursive()` turns a model with lagged
features into an autoregressive forecaster.

## Workflow

1.  Split the data into training and test sets.
2.  Fit one or more models on the training set.
3.  Add the fitted models to a table with `fc_table()`.
4.  Calibrate on the test set with `fc_calibrate()`.
5.  Check test accuracy and forecasts with `fc_accuracy()` and
    `fc_forecast()`.
6.  Refit on all the data with `fc_refit()` and forecast the future.

``` r
library(fcflow)
library(parsnip)
library(rsample)
library(timetk)
library(dplyr)

data <- m4_monthly %>% filter(id == "M750")

splits <- initial_time_split(data, prop = 0.9)

model_arima <- arima_reg() %>%
    set_engine("auto_arima") %>%
    fit(value ~ date, data = training(splits))

model_prophet <- prophet_reg() %>%
    set_engine("prophet") %>%
    fit(value ~ date, data = training(splits))

model_lm <- linear_reg() %>%
    set_engine("lm") %>%
    fit(value ~ as.numeric(date) + factor(format(date, "%m")),
        data = training(splits))

calibration_tbl <- fc_table(model_arima, model_prophet, model_lm) %>%
    fc_calibrate(new_data = testing(splits))

# Test set accuracy
calibration_tbl %>% fc_accuracy()

# Refit on all data and forecast 3 years ahead
calibration_tbl %>%
    fc_refit(data = data) %>%
    fc_forecast(h = "3 years", actual_data = data) %>%
    plot_fc_forecast(.interactive = FALSE)
```

## Many time series

- **Global models:** one model fit across all series (panel data).
  Calibrate with `fc_calibrate(id = ...)`, then use
  `fc_accuracy(acc_by_id = TRUE)` for accuracy per series and
  `fc_forecast(conf_by_id = TRUE)` for prediction intervals per series.
  Without these arguments both are computed over all series together.
- **Nested models:** separate models per series with `fc_nested_fit()`,
  `fc_nested_select_best()` and `fc_nested_refit()`.
- **Parallel processing:** set `allow_par = TRUE` in the control
  functions after registering a backend with `parallel_start()`.

## Documentation

The articles in [`vignettes/`](vignettes/) cover:

- Getting started
- Global (panel) models
- Nested forecasting
- Recursive forecasting
- Conformal prediction intervals
- Hyperparameter tuning and parallel processing
- Spark backend
- Extending `fcflow` with new models

## License

MIT. fcflow starts from modeltime 1.3.5 by Business Science, also under
the MIT license. See [LICENSE.md](LICENSE.md).
