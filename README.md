
<!-- README.md is generated from README.Rmd. Please edit that file -->

# fcflow

Forecast time series in R with ARIMA, exponential smoothing, Prophet,
and any [parsnip](https://parsnip.tidymodels.org/) regression model. You
fit them the same way, compare them on the same held-out data, and
forecast with all of them in one call.

``` r
library(fcflow)
library(parsnip)
library(dplyr)

train <- head(m750, -24)
test  <- tail(m750, 24)

fit_arima <- arima_reg() %>% set_engine("auto_arima") %>% fit(value ~ date, data = train)
fit_ets   <- exp_smoothing() %>% set_engine("ets") %>% fit(value ~ date, data = train)

calibrated <- fc_table(ARIMA = fit_arima, ETS = fit_ets) %>%
    fc_calibrate(new_data = test)

calibrated %>% fc_accuracy()
#> # A tibble: 2 × 9
#>   .model_id .model_desc .type   mae  mape  mase smape  rmse   rsq
#>       <int> <chr>       <chr> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1         1 ARIMA       Test   173. 1.61  0.591 1.63   212. 0.958
#> 2         2 ETS         Test   102. 0.952 0.347 0.956  124. 0.974

calibrated %>%
    fc_refit(data = m750) %>%
    fc_forecast(h = 12, actual_data = tail(m750, 96)) %>%
    plot_fc_forecast(.interactive = FALSE)
```

<img src="man/figures/README-example-1.png" alt="Forecasts of the M750 series by ARIMA and ETS with prediction intervals" width="100%" />

## Install

fcflow is not on CRAN. Install it from GitHub:

``` r
# install.packages("remotes")
remotes::install_github("elkronos/fcflow")
```

Prophet, boosted, ADAM and THIEF models and the `smooth_es` engine of
`exp_smoothing()` need extra packages:

``` r
install.packages(c("prophet", "xgboost", "smooth", "thief"))
```

Do not load fcflow and modeltime in one R session. Both register the
same models with parsnip. Restart R to switch.

## The workflow

| Step                                       | Function             |
|--------------------------------------------|----------------------|
| Collect fitted models in a table           | `fc_table()`         |
| Predict held-out data and store the errors | `fc_calibrate()`     |
| Compare the models                         | `fc_accuracy()`      |
| Train on the full data                     | `fc_refit()`         |
| Forecast with prediction intervals         | `fc_forecast()`      |
| Plot the result                            | `plot_fc_forecast()` |

## Guides

The [fcflow website](https://elkronos.github.io/fcflow/) has these
guides and the help pages.

For your first forecasts:

- [Get started](vignettes/fcflow.Rmd)
- [Choose a model](vignettes/models.Rmd)
- [Accuracy and intervals](vignettes/accuracy-and-intervals.Rmd)
- [Warnings and errors](vignettes/troubleshooting.Rmd)

For many series, lags and speed:

- [One model for many series](vignettes/panel.Rmd)
- [One model per series](vignettes/nested.Rmd)
- [Recursive forecasts](vignettes/recursive.Rmd)
- [Tuning and parallel processing](vignettes/parallel.Rmd)

To bring your own algorithm, read [Add your own
model](vignettes/extending.Rmd).

## License

MIT. fcflow starts from modeltime 1.3.5 by Business Science, also under
the MIT license. See [LICENSE.md](LICENSE.md) and the [change
history](NEWS.md).
