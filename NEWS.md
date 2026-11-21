# modeltime (development version)

Fixes for results that were wrong without any warning:

- `modeltime_nested_select_best()` gave each id its neighbour's model when any id had no best model. Tables are now matched by id, and the forecast logs no longer gain an all-NA row.
- `prophet_reg()` and `prophet_boost()` returned predictions in date order, so panel data in id order or unsorted `new_data` received another row's prediction.
- `adam_reg()` ignored `seasonal_period` and the seasonal ARIMA orders. Both ADAM engines now pass `lags = c(1, seasonal_period)` to smooth, rounding a non-integer period such as 52.18 to the nearest whole number, so seasonal ADAM forecasts change.
- `arima_boost()` with a Box-Cox `lambda` trained XGBoost on transformed-scale residuals. XGBoost now learns data-scale errors.
- In-sample (`.type = "Fitted"`) calibration reused residuals stored on a relative or Box-Cox scale for multiplicative ETS, smooth/ADAM, stlm and ARIMA with `lambda`, which made intervals about 300 times too narrow. Calibration now uses actual minus prediction.
- `naive_reg()` and `window_reg()` models store one-step-ahead in-sample fitted values, so calibrating them in-sample or after a refit no longer returns NA residuals, accuracy and intervals. Grouped models decide row by row: a row on or before its own series' last training date takes the stored fitted value for its series and date, and later rows are predicted. Ids go through the workflow's recipe first, so renamed or transformed ids still match. Other panel models calibrated on training dates are predicted instead of reusing stored rows matched by position; stored rows are only reused when the calibration dates follow the training rows and no `id` is requested.
- `conformal_split` used the `ceiling(level * n)` rank and under-covered. It now uses `ceiling(level * (n + 1))` as in Lei et al. (2018) and `probably`, and warns when the calibration set is too small for the requested level.
- One `NA` calibration residual made every interval for that model `NA`. Both interval methods drop `NA` and infinite residuals and warn when they do.
- `modeltime_forecast()` errors when `conf_interval` is not a single proportion between 0 and 1. A percentage such as 95 used to give `NA` or infinite intervals.

Fixes for errors and lost output:

- `modeltime_calibrate()` on a fitted workflow or `model_fit` now passes `id` on. `conf_by_id = TRUE` finds the id column by name and keeps the id when `new_data = NULL`. When the calibration data or the forecast rows (for example from `h`) have no id, it warns once and returns global intervals, and printing the forecast shows GLOBAL CONFIDENCE.
- `modeltime_forecast()` warns with each failed model's id and error message. Failed models are still left out of the results, but no longer without notice. The errors are stored in the `"error_tbl"` attribute, and the actual data stays in the results when model 1 fails.
- Workflow forecasts use the mold stored in the fitted workflow without a zero-row test, which failed for some valid recipes and every formula with inline `factor()`. Requires hardhat >= 1.1.0.
- `modeltime_residuals_test()` no longer stops for every model when one model's residuals are unusable. `shapiro_wilk` is `NA`, with a message, for models with fewer than 3 or more than 5000 residuals, and a failed model gets `NA` for every test.
- `control_*()` functions accept integer core counts such as `parallel::detectCores()`, reject `NA`, and name the right function in their errors.

# modeltime 1.3.5

- Recursive panel forecasts match each prediction to its own id and step. The old code wrote predictions back in sorted id order, which put them on the wrong rows when `new_data` was not sorted by id, or was sorted by date with `chunk_size` above 1.
- Speed: the recursive panel loop computes each id's row positions once instead of regrouping the data on every step.
- Speed: workflow forecasts use the mold stored in the fitted workflow instead of re-prepping the recipe on every `modeltime_forecast()` and `modeltime_calibrate()` call. It falls back to the old behavior if the stored blueprint cannot be used (for example, workflows fit with hardhat < 1.0.0). When you define a recipe on different data than you fit it on, forecasts use the preprocessing the model trained with.
- Fix `arima_boost()` example failure on R-devel by adding a default for `include.constant` in the ARIMA-XGBoost bridge.
- `exp_smoothing()` with the `smooth_es` engine now uses external regressors at predict time. The old code looked up the stored xreg recipe in the wrong place, so forecasts ignored `new_data` regressors.
- `arima_boost()` with the `arima_xgboost` engine now respects a user supplied `lambda`.
- `arima_boost()` with the `auto_arima_xgboost` engine now sets the default `approximation` from the outcome series, matching `forecast::auto.arima()`. The old default was `FALSE`.
- `modeltime_refit()` in parallel mode now passes `...` (for example `resamples`) through to each model, and sends each worker only the model it refits instead of the whole modeltime table.
- `modeltime_nested_forecast()` in parallel mode now records the actual error message for failed forecasts, and no longer sends actual data to workers when `include_actual = FALSE`.
- Add a print method for `control_nested_forecast()`. The previous definition overwrote the `control_nested_refit()` print method.
- Speed: `modeltime_forecast()` no longer forges `new_data` twice for workflows.
- Speed: recursive panel forecasting filters each step's transformed data in one pass instead of splitting by id.
- Speed: nested fit, refit and forecast collect per-id results in a list and bind them once, instead of growing a table inside the loop.
- Smaller fitted objects: `naive_reg()`, `window_reg()` and `smooth_es` fits no longer store an unused copy of the training data.
- `tidymodels`, `gt` and `reactable` move from Imports to Suggests, so installing and loading modeltime pulls in fewer packages. `table_modeltime_accuracy()` asks for `gt` or `reactable` when needed.
- Parallel processing no longer loads `tidymodels`, `tune` and `dials` on every worker.
- Import `%||%` from `rlang`. The xgboost model print for `arima_boost()` and `prophet_boost()` used it without an import, which failed on R versions before 4.4.
- `arima_boost()` and `prophet_boost()` print the xgboost model call on all xgboost versions.
- `predict()` for recursive models now passes `type` and `opts` through instead of dropping them.
- ARIMA and ETS predict read the point forecast from the forecast object instead of converting the whole object to a tibble.
