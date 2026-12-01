# fcflow (development version)

Breaking changes:

- fcflow starts from modeltime 1.3.5 by Business Science (MIT license). The package has a new name, and so do the functions, classes, columns, help topics and vignettes that were named after it. Names that did not include the package name, such as `control_refit()`, `parallel_start()`, `recursive()` and `update_model_description()`, keep theirs. The modeltime 1.3.5 section below also lists changes made in this repository before the rename; upstream 1.3.5 itself only fixed the `arima_boost()` example. The old and new names:
  <!-- rename:off -->
  | modeltime 1.3.5 | fcflow |
  |---|---|
  | package `modeltime` | package `fcflow` |
  | `modeltime_table()` | `fc_table()` |
  | `as_modeltime_table()` | `as_fc_table()` |
  | `modeltime_calibrate()` | `fc_calibrate()` |
  | `modeltime_forecast()` | `fc_forecast()` |
  | `modeltime_accuracy()` | `fc_accuracy()` |
  | `modeltime_refit()` | `fc_refit()` |
  | `modeltime_fit_workflowset()` | `fc_fit_workflowset()` |
  | `modeltime_residuals()` | `fc_residuals()` |
  | `modeltime_residuals_test()` | `fc_residuals_test()` |
  | `modeltime_nested_fit()` | `fc_nested_fit()` |
  | `modeltime_nested_select_best()` | `fc_nested_select_best()` |
  | `modeltime_nested_refit()` | `fc_nested_refit()` |
  | `modeltime_nested_forecast()` | `fc_nested_forecast()` |
  | `extract_nested_modeltime_table()` | `extract_nested_fc_table()` |
  | `plot_modeltime_forecast()` | `plot_fc_forecast()` |
  | `plot_modeltime_residuals()` | `plot_fc_residuals()` |
  | `table_modeltime_accuracy()` | `table_fc_accuracy()` |
  | `add_modeltime_model()` | `add_fc_model()` |
  | `drop_modeltime_model()` | `drop_fc_model()` |
  | `update_modeltime_model()` | `update_fc_model()` |
  | `pluck_modeltime_model()` | `pluck_fc_model()` |
  | `pull_modeltime_model()` | removed, use `pluck_fc_model()` |
  | `update_modeltime_description()` | removed, use `update_model_description()` |
  | `combine_modeltime_tables()` | `combine_fc_tables()` |
  | `pull_modeltime_residuals()` | `pull_fc_residuals()` |
  | `is_modeltime_model()` | `is_fc_model()` |
  | `is_modeltime_table()` | `is_fc_table()` |
  | `new_modeltime_bridge()` | `new_fc_bridge()` |
  | `mdl_time_forecast()` | `fc_model_forecast()` |
  | `mdl_time_refit()` | `fc_model_refit()` |
  | help topic `control_modeltime` | help topic `control_fc` |
  | class `mdl_time_tbl` | class `fc_tbl` |
  | class `nested_mdl_time` | class `fc_nested_tbl` |
  | class `mdl_forecast_tbl` | class `fc_forecast_tbl` |
  | class `mdl_nested_forecast_tbl` | class `fc_nested_forecast_tbl` |
  | class `modeltime_bridge` | class `fc_bridge` |
  | class `mdl_time_ensemble` | class `fc_ensemble` |
  | column type `model_time` in printed tibbles | column type `fc_tbl` |
  | nested column `.modeltime_tables` | nested column `.model_tables` |
  | "Modeltime Table" in help, messages and print headers | "Model Table" |
  | vignette `getting-started-with-modeltime` | vignette `getting-started-with-fcflow` |
  | vignette `extending-modeltime` | vignette `extending-fcflow` |
  | vignette `modeltime-conformal-prediction` | vignette `conformal-prediction` |
  | vignette `modeltime-spark` | vignette `spark-backend` |
  <!-- rename:on -->
- Objects saved with modeltime, such as a model table or a fitted model written with `saveRDS()`, do not work with fcflow. Their classes and the package recorded in their model specifications carry the old names, and predicting from them tries to load modeltime. Fit the models again with fcflow. <!-- rename:keep -->
- fcflow and upstream modeltime cannot be loaded in one R session. Both register the same parsnip models, so loading the second one fails. The failed load still replaces the first package's methods for the models both define (predict, print, translate and update), so after any error that names the other package, including one from predicting with an object saved by modeltime, restart R before you continue.
- Messages, errors and print headers no longer name the package. For example, a failed calibration says "All models failed calibration", and a model table prints under "# Model Table".
- `m750_models` holds two models, ARIMA and GLMNET, and no longer needs prophet. The PROPHET model is gone, so the GLMNET model is now model 2 (it was model 3). The script `data-raw/m750_models.R` in the source repository builds the dataset.

New models and engines:

- `exp_smoothing()` has a new engine, "brown": Brown's double exponential smoothing, implemented in fcflow. One weight, alpha (`smooth_level`), smooths a level and a linear trend, and the model has no season. When `smooth_level` is not set, alpha is the value of the grid 0.001 to 0.999 with the smallest sum of squared in-sample errors `lead` steps ahead, and `fc_refit()` searches it again on the new data. A value you set, or one chosen with `tune()` and `smooth_level()`, stays fixed, also in refits. The engine arguments `init` ("regression" or "first"), `init_k` and `lead` set the starting level and slope and the horizon of the errors that the search minimises, and `period` (default "auto") is the seasonal period used to tell calendars with closed periods, such as business days, from missing periods. The engine works with `tune_grid()`, the model table functions and nested forecasting. It is meant as a simple baseline, not a default: on the monthly M750 series its holdout error was far above that of the ets engine.
- The brown engine aborts with a clear message on `exp_smoothing()` arguments that contradict its model: a seasonal period, a season, a trend of "none", multiplicative components, a damped trend, `smooth_trend` or `smooth_seasonal`. It also aborts on a fixed `smooth_level` outside (0, 1), on missing or infinite outcome values, on rows without a date, on repeated dates or rows out of date order, and on missing periods in the dates, including rows that the formula interface drops for a missing outcome. Business-day, 6-day-week, intraday-session, semi-monthly and dekadal calendars are not taken for missing periods, while rows missing at random are, also when more than half of the periods are missing. In series of under four weeks, or with more than about 60% of the periods missing, a weekday or hour missed in every week by chance can look closed, and the series is then fit by row order. Time stamps with some jitter, such as bars a second off the hour, are put on the grid of their step first. External regressors are ignored without a message, as with the ets engine.
- `naive_reg()` has a new engine, "drift": the random walk with drift, with `id` support for panels. Each series is forecast from its last value along the average change per time step between its first and last values. On complete series the fitted values and forecasts match `forecast::rwf(drift = TRUE)`.
- The drift engine counts time steps from the dates of each series: calendar months for monthly, quarterly and yearly data, and the spacing of the dates otherwise. A row missing inside such a series does not change the drift, and each forecast is placed by its own date. Business-day, 6-day-week, intraday, semi-monthly and dekadal series follow the order of their dates. Missing values are left out, also when the formula interface drops more than half of the rows: the step is then the spacing of one period, not the median spacing. A series that ends with missing values is forecast from its last value, with a warning, and a series with fewer than two dates with a value forecasts `NA`, with a warning. A `seasonal_period` other than unset, "auto", "none" or 1 aborts, because the drift has no season.
- New `intermittent_reg()` for intermittent demand (series with many zeros), with four engines implemented in fcflow: "croston" (Croston's method), "sba" (the Syntetos-Boylan approximation: Croston's forecast times `1 - smooth_level / 2`), "tsb" (the Teunter-Syntetos-Babai method, whose forecast falls during runs of zeros) and "adida" (sums buckets of `aggregation_period` periods, smooths the sums and spreads the forecast evenly). Each engine fits one series, or each series of a panel when `id` is set. Forecasts are flat, and one-step fitted values are stored for in-sample calibration. The croston engine starts as `forecast::croston()` does and matches its fitted values after the first demand; with forecast 8.x it also matches its forecasts.
- The weights of `intermittent_reg()` are fixed at 0.1 unless set, as in `forecast::croston()`, and can be tuned with `tune()`. Two new dials parameters, `smooth_probability()` (0.001 to 0.999, for tsb) and `aggregation_period()` (1 to 12 periods, for adida), sit alongside `smooth_level()`. When `aggregation_period` is not set, each series uses its average inter-demand interval, rounded.
- `intermittent_reg()` stops with a clear message on negative or missing values, on dates repeated within a series, on dates that skip periods (pad them with zeros first, for example with `timetk::pad_by_time(.pad_value = 0)`), and on arguments that only another engine uses. Calendars with closed periods (business days, 6-day weeks, Mon/Wed/Fri, intraday sessions, semi-monthly and dekadal data) do not skip periods, and may lack up to one in 20 of their open periods, such as holidays. A series that follows such a calendar but lacks more of its open periods gets its own message, which names the first missing open period and asks for zero rows for the missing open periods only, not for the closed ones. A date a little off its period (time stamps with some jitter, or a Monday moved to Tuesday in Mon/Thu data) counts for the nearest open period of the calendar. In weekly data, a date that a holiday moved by up to three days, such as a Monday date on the Friday before, counts for its week. Prediction intervals come from the calibration residuals and are not limited to zero, so lower bounds can be negative.
- The brown and drift engines and the four engines of `intermittent_reg()` warn about engine arguments that they do not use, such as the misspelled `inti_k` in `set_engine("brown", inti_k = 5)`, and fit without them.

Speed and memory:

- Forecast intervals are computed for all rows at once instead of one group at a time. With 200 ids and 10 models, the intervals of `fc_forecast(conf_by_id = TRUE)` take 0.05 s instead of 7.7 s.
- `fc_calibrate()`, `fc_accuracy()` and `fc_forecast()` build their tables directly instead of running dplyr verbs for each model. Calibrating and forecasting 5 models on one series takes 0.21 s instead of 0.58 s, and a 7-id panel calibrated by id and forecast with `conf_by_id = TRUE` takes 0.26 s instead of 0.79 s.
- Workflows forge the calibration data once instead of twice, and forecasts with `h` make the future dates once per forecast instead of once per model. `fc_forecast(h = 12)` with 10 models takes 185 ms instead of 508 ms.
- `fc_nested_fit()` predicts each test split once per model instead of twice. A nested fit of 21 ids with 5 fast workflows takes 16 s instead of 21 s.
- With doFuture or forked workers, a parallel `fc_refit()` sends each worker the models it refits instead of the whole table. With 20 workflows of 6.4 MB on 2 workers, each worker receives 65 MB instead of 128 MB and the refit takes 1.6 s instead of 1.9 s. doParallel clusters, such as the one `parallel_start()` sets up, refit as before.
- Fitted models keep less of their training data. Regressor recipes keep a zero-row template, recursive models drop the unprepped recipe, and `arima_boost()` stores a shorter ARIMA call that holds the training series but no inlined function. An ARIMA model with regressors on 3,620 daily rows saves to 0.9 MB instead of 2.6 MB, and a recursive model with 30 lags to 3.0 MB instead of 4.0 MB.

Changes to defaults and results:

- `arima_reg()` without `set_engine()` uses the `auto_arima` engine, as its help page says. It used to use `arima` and fit a mean-only ARIMA(0,0,0).
- `exp_smoothing()` with the `theta` engine tests for seasonality and removes it at the series' period before fitting. On AirPassengers the 24-step MAE drops from 99.7 to 63.2. `seasonal_period = "none"` gives the old model.
- The `auto_adam` engine selects ARIMA orders when none are set, where it used to fit zero orders. It fits one error distribution, as before, unless `adam_reg(distribution = )` names several. Orders the user sets stay fixed, and `use_constant` applies to them.
- `naive_reg()`: NAIVE forecasts the last non-missing value of each series. SNAIVE places each forecast by its date within the season, takes each season position's latest non-missing value, and forecasts `NA` for a position with no training value. Business-day, intraday and other series whose calendar has recurring gaps are placed by row order. The gaps must fall mostly on weekdays or times of day that the series never uses, so rows missing at random keep date positions. Time stamps with some jitter are put on the grid of their step first. SNAIVE in-sample fitted values use the same positions.
- SNAIVE and `window_reg()` forecasts follow each row's date within its id. They used to depend on the row order of `new_data`; date-sorted input gives the same results as before.
- The default ranges of `smooth_level()`, `smooth_trend()` and `smooth_seasonal()` change from 0 to 1 to 0.001 to 0.999. Regular grids included the end points, which `forecast::ets()` rejects.
- `sample_size` for `arima_boost()` and `prophet_boost()` tunes as a proportion from 0.5 to 1 with `dials::sample_prop()`. Candidates used to be row counts, which xgboost rejects. Tuning `trees` works with tune 2.0 and later.
- Each model, and each id in nested runs, draws random numbers from its own seed. Results that use random numbers change, and with the same `set.seed()`, sequential and parallel runs give the same results. `doRNG` is no longer used.
- `fc_residuals_test()` returns one row per model and id for panel residuals, and `durbin_watson` is computed on centered residuals.
- `plot_fc_residuals()` draws ACF and seasonality plots with one panel per model and series. The new argument `.by_id = FALSE` pools the series of each model into one panel.
- `fc_nested_select_best()` takes the metric direction from the metric set, so `metric = "rsq"` picks the highest R squared. `minimize` defaults to `NULL`, and a value that contradicts the metric gives a warning.
- `fc_nested_forecast()` uses the interval settings logged by `fc_nested_fit()`. With `h = NULL`, a different `conf_interval` or `conf_method` recomputes the forecast from `.future_data` instead of being ignored.
- Loading fcflow no longer sets `OMP_THREAD_LIMIT=1` for the session and its child processes.
- The best-model report from `fc_nested_select_best()` and `extract_nested_best_model_report()` is a plain tibble. It no longer carries copies of the nested logs as attributes.
- `fc_nested_fit()` reuses the calibration predictions for the test forecast. Engines whose predictions change between calls without R's random number generator give the same values in both, where they used to differ.
- `fc_table()` and `as_fc_table()` use the names of their models as descriptions: `fc_table(trend = fit_lm)` gives the description "trend". Models without a name keep the description made from the model.
- `fc_nested_fit()` uses the names of the models in `...` or `model_list` as their descriptions, exactly as given, in the model tables, accuracy, forecasts and error report, and `fc_nested_refit()` keeps them. Models without a name keep the shortened description, such as "ETSMADM" for "ETS(M,AD,M)". The shortened description drops a part in brackets and the spaces around it, so "SNAIVE [12]" and "TSB [0.100, 0.100]" become "SNAIVE" and "TSB" instead of "SNAIVE " and "TSB  ".
- `fc_refit()` keeps a description you chose, as `fc_nested_refit()` does: a name given in `fc_table(my_arima = fit)`, a description set with `update_model_description()`, or a workflow id that `fc_fit_workflowset()` used. Only a description made from the model changes when the refit changes the model: it becomes "UPDATE: " and the new description, and in the model table of a nested fit the shortened description, such as "ETSMAA", becomes the shortened new description. Before, a refit that changed the model replaced any description. The `.model_desc` column of the refit table no longer carries the names given to the models.

Fixes for results that were wrong without any warning:

- `fc_nested_select_best()` gave each id its neighbour's model when any id had no best model. Tables are now matched by id, and the forecast logs no longer gain an all-NA row.
- `prophet_reg()` and `prophet_boost()` returned predictions in date order, so panel data in id order or unsorted `new_data` received another row's prediction.
- `adam_reg()` ignored `seasonal_period` and the seasonal ARIMA orders. Both ADAM engines now pass `lags = c(1, seasonal_period)` to smooth, rounding a non-integer period such as 52.18 to the nearest whole number, so seasonal ADAM forecasts change.
- `arima_boost()` with a Box-Cox `lambda` trained XGBoost on transformed-scale residuals. XGBoost now learns data-scale errors.
- In-sample (`.type = "Fitted"`) calibration reused residuals stored on a relative or Box-Cox scale for multiplicative ETS, smooth/ADAM, stlm and ARIMA with `lambda`, which made intervals about 300 times too narrow. Calibration now uses actual minus prediction.
- `naive_reg()` and `window_reg()` models store one-step-ahead in-sample fitted values, so calibrating them in-sample or after a refit no longer returns NA residuals, accuracy and intervals. Grouped models decide row by row: a row on or before its own series' last training date takes the stored fitted value for its series and date, and later rows are predicted. Ids go through the workflow's recipe first, so renamed or transformed ids still match. Other panel models calibrated on training dates are predicted instead of reusing stored rows matched by position; stored rows are only reused when the calibration dates follow the training rows and no `id` is requested.
- `conformal_split` used the `ceiling(level * n)` rank and under-covered. It now uses `ceiling(level * (n + 1))` as in Lei et al. (2018) and `probably`, and warns when the calibration set is too small for the requested level.
- One `NA` calibration residual made every interval for that model `NA`. Both interval methods drop `NA` and infinite residuals and warn when they do.
- `fc_forecast()` errors when `conf_interval` is not a single proportion between 0 and 1. A percentage such as 95 used to give `NA` or infinite intervals.
- Recursive models: with `chunk_size` larger than the smallest lag, `fc_calibrate()` on a `model_fit` read test actuals after the first chunk. Later chunks now use predictions only. Refit keeps the latest rows as history when the data are not sorted by date, and panel refits keep the longest tail for each id instead of the median, which dropped models or gave `NA` forecasts.
- Workflows whose recipe reorders rows (`step_arrange()`, `step_slice()`) attached forecasts, calibration rows, ids and `keep_data` columns to rows by position. Rows are now matched to their own dates and ids. A reordering that cannot be matched stops with an error.
- `update_fc_model()` kept the replaced model's calibration. The replaced model's predictions and residuals are removed with a message, and its accuracy is `NA` until the table is recalibrated.
- `prophet_reg()` and `prophet_boost()` passed no engine arguments to Stan. `seed`, `iter`, `algorithm` and `chains` now reach it, and `prophet_boost()` takes them through the new engine argument `stan_args`.
- The `smooth_es` engine failed with `model`, `phi` or `persistence` as engine arguments, and assigned a partial set of smoothing parameters by position. Both work, and the parameters go to the components they name.
- Croston, theta and thief forecasts past the stored horizon dropped the user's engine arguments when they refit. They keep them now, and errors in these paths are no longer hidden.
- `fc_forecast()` did not transform the actual data for `glm` and `gam` fits with a formula such as `log(value) ~ .`.
- `window_reg()` with `window_size = 0` or a negative size fitted and forecast `NaN` or a mean over the wrong rows. It now stops with an error, as it does for `NA`, fractions and vectors.
- `plot_fc_forecast()` drew the interval ribbon over the lines and moved a model with a few `NA` predictions into a separate `(ERROR)` series. Missing actual values now show as gaps, and `.legend_show = FALSE` hides the legend in residual plots.
- `predict()` on a recursive model with `type = "pred_int"` returned lower bounds as `.pred` for panels. It now errors for any type other than numeric.
- A second refit of a recursive workflow showed the description `UPDATE: RECURSIVE RECURSIVE LM`. It keeps the user's label.
- `fc_forecast()` gave wrong intervals when a column kept from `new_data` (with `keep_data = TRUE` or `conf_by_id = TRUE`) was named `s`, `q_val` or `conf_interval`. Those columns no longer change the intervals.
- `update()` on the ARIMA part of an `auto_arima_xgboost` model refit on any object named `outcome` in the user's workspace. It now stops with an error.
- A column named `.pred` in `new_data` or `actual_data` replaced the actual values in `fc_calibrate()` and `fc_forecast()`, which gave wrong residuals, accuracy and intervals. It no longer does, and a column named `.pred_res` no longer makes every model fail calibration.
- `fc_forecast()` with a whole number `h` now continues calendars that `timetk::future_frame()` cannot extend. Semi-monthly and dekadal dates keep their days of the month (also a month end), and business days, 6-day weeks, Mon/Wed/Fri or Tue/Thu data and intraday sessions skip the weekdays and hours that the data never use. Before, the future dates of semi-monthly and dekadal data were one repeated date before the end of the data, and the other calendars ran through weekends and nights, so the models forecast the wrong dates. The calendar is learned from the calibration data together with `actual_data`; a weekday or hour counts as closed only when the data skip it at least twice, so pass `actual_data` when the calibration data are short, and the closed weekdays and hours must account for at least half of the skipped periods, so that rows missing at random do not make a calendar. Time stamps with some jitter continue on the grid of their step, and daily dates or bars every two hours in a time zone with clock changes keep their time of day across a change. Regular calendars keep the dates of `timetk::future_frame()`, also weekly data with some dates moved to another weekday for holidays. When the last date of weekly data is such a moved one, the future dates continue on the weekday that most weeks use; before, they all fell on the weekday of the moved date. In Mon/Thu or Mon/Wed/Fri data, dates moved to a weekday used in fewer than half of the weeks, at most one in ten dates, do not add that weekday to the calendar. Arguments in `...` still go to `timetk::future_frame()`, which then makes the dates as before.
- Recursive models (`recursive()`) stop with a clear error when a prediction step gives more or fewer values than the rows of its chunk, or values that are not numeric. Before, a single-series step that gave one value for a chunk of several rows repeated it for every row without a warning, so `predict()` and `fc_calibrate()` succeeded with wrong values. Other wrong counts in a single series failed with an internal tibble assignment error, and panel models recycled the values with a base R warning.
- Recursive panel models whose transform drops rows of a chunk, for example `drop_na()` on a lag that points into the same chunk, now return `NA` for those rows with the usual warning about `NA` predictions after the first chunk. Before, those rows were 0 without any warning.
- SNAIVE with `seasonal_period = "auto"` or a phrase such as "1 week" counted the dates of the data, so rows missing at random lowered the period: a daily series with one in ten days missing got `SNAIVE [6]` and forecast each weekday from another one. The period now counts every period of the step from the first date to the last. Business days and other series that follow the order of their dates keep the period of their dates, and numeric periods are unchanged.

Fixes for errors and lost output:

- `fc_calibrate()` on a fitted workflow or `model_fit` now passes `id` on. `conf_by_id = TRUE` finds the id column by name and keeps the id when `new_data = NULL`. When the calibration data or the forecast rows (for example from `h`) have no id, it warns once and returns global intervals, and printing the forecast shows GLOBAL CONFIDENCE.
- `fc_forecast()` warns with each failed model's id and error message. Failed models are still left out of the results, but no longer without notice. The errors are stored in the `"error_tbl"` attribute, and the actual data stays in the results when model 1 fails.
- Workflow forecasts use the mold stored in the fitted workflow without a zero-row test, which failed for some valid recipes and every formula with inline `factor()`. Requires hardhat >= 1.1.0.
- `fc_residuals_test()` no longer stops for every model when one model's residuals are unusable. `shapiro_wilk` is `NA`, with a message, for models with fewer than 3 or more than 5000 residuals, and a failed model gets `NA` for every test.
- `control_*()` functions accept integer core counts such as `parallel::detectCores()`, reject `NA`, and name the right function in their errors.
- Regressors that are all constant crashed `arima`, `auto_arima`, `stlm_arima` and `arima_boost`. These models now fit without regressors, and a message says so at most once every 8 hours.
- `arima_boost()` and `prophet_boost()` fit when the outcome has missing values. XGBoost trains on the rows with finite residuals.
- Tuning the `outliers_ci`, `logistic_cap` and `logistic_floor` arguments failed because their dials functions did not exist. They are now exported.
- A logistic floor without a cap in `prophet_reg()` stops with a message naming `logistic_cap`.
- `seasonal_reg()` checked `seasonal_period_1` before parsing it, so a period that resolved to 1 (for example `"auto"` on a series with fewer than three cycles) gave a non-seasonal tbats model or a forecast package error. It now stops with a message that shows the resolved period.
- Recursive `predict()` works with integer outcomes and zero-row `new_data`. A panel whose ids all lack history and need more than `chunk_size` steps gets a clear error.
- `fc_accuracy()` warns with each failed model's id and error, and passes `quiet` and `id` on to `fc_calibrate()`. `fc_residuals()` does the same.
- `table_fc_accuracy(.round_digits = NULL)` works as documented.
- `fc_residuals()` works on tables with extra columns, such as a `.resample_results` list column. `fc_fit_workflowset()` works when the workflow set has reordered or extra columns.
- `fc_forecast()` and `fc_calibrate()` give targeted errors for a vector `conf_method` or `id`, list the available columns when `id` is not found, and suggest `0.95` for `conf_interval = 95`. Failure messages include the underlying cause.
- `fc_forecast()` with both `new_data` and `h` is an error. It used to drop `new_data` and its regressors.
- `fc_forecast()` stops on repeated `.model_id` values and on workflows with a tailor postprocessor. A workflow whose recipe builds predictors from the outcome (for example `step_lag(value)`) fails when `new_data` has no outcome, instead of forecasting from a placeholder value.
- `conf_by_id = TRUE` on an uncalibrated table no longer adds `new_data` columns or prints LOCAL CONFIDENCE.
- `update_model_description()` and `pluck_fc_model()` require one existing `.model_id`. `add_fc_model()` checks `location`. `create_model_grid()` accepts namespaced and local functions.
- `fc_forecast(conf_by_id = TRUE)` dropped an id column named `.ci`, and stopped with a duplicate-name error when the id or a kept column was named `data` or `..rowid`. These cases work.
- `fc_calibrate()`, `fc_accuracy()` and `fc_forecast()` failed, or gave row numbers as forecast dates, when the data had a column named `idx`. Tibbles and plain data frames with that column now give the same results as without it, and so does data with a column named `ids` or another name the package uses internally.
- `fc_forecast(keep_data = TRUE)` keeps columns of `new_data` and `actual_data` that have the name of a forecast column (`.model_id`, `.model_desc`, `.key`, `.index`, `.value`, `.conf_lo` or `.conf_hi`) under a new name with the prefix `data`, for example `data.value`, and warns about it. Before, the forecast failed, or for `.index` renamed its own index column. `conf_by_id = TRUE` no longer fails on such columns, and a column named `.nested.col` is kept as `data.nested.col` instead of being dropped.
- `naive_reg()` and `window_reg()` models with an `id` predict `NA`, with a warning, for an id they have no training data for: a new id, or one whose training values are all missing. The other ids keep their predictions. Before, the model failed for every id, or predicted `NA` without a warning.
- `fc_accuracy(acc_by_id = TRUE)` keeps one row per id when a metric cannot be computed for one series, for example `mase()` of a series with one row. That metric is `NA` for that series, with a warning, and the other series keep their metrics. Before, all metrics were `NA` and the table fell back to global accuracy. A model that failed calibration no longer gives the warning that the id column was not detected.
- `fc_fit_workflowset()` stops with an error that names each workflow with `tune()` placeholders and its parameters. Before, each such workflow became an empty model in the table with only a message.
- `adam_reg()` models saved with `saveRDS()` and read back with `readRDS()` forecast with smooth 4.5 and later. smooth 4.5 and later keep a C++ object in the fit that does not survive saving, so these models could not forecast. The predict method now rebuilds that object from the fitted model without estimating the model again.
- The print methods of model tables, forecasts, nested tables, nested forecasts and nested splits return the object invisibly. They returned a copy without its class, or for nested splits the printed text.
- `predict()` on a recursive object that is neither a parsnip model nor a workflow stops with a clear error instead of "object 'ret' not found".
- Printing an `arima_boost()` or `prophet_boost()` fit without regressors shows "None (no external regressors)" for the XGBoost model instead of a bare `NULL`.
- `predict()` on a single-series recursive workflow whose recipe removes every row of `new_data` returns zero rows, as `fc_forecast()` already did, instead of the error "subscript out of bounds".
- The predict methods of naive, snaive and window engine fits passed extra arguments on to `naive_predict_impl()`, `snaive_predict_impl()` and `window_function_predict_impl()`, which failed with "unused argument". These functions now accept extra arguments and ignore them.

New warnings and messages:

- `fc_calibrate()` and `fc_forecast()` warn when a single-series model (ARIMA, ETS, ADAM, TBATS, theta and others that forecast by position) gets `new_data` that overlaps its training dates, skips periods or is out of date order. Those forecasts carry the wrong dates. Calibrating on an rsample lag split and forecasting with `h` before a refit both trigger it. Models that forecast one constant value, such as NAIVE, warn only about overlapping dates.
- Recursive models warn when `new_data` is out of date order or starts on or before the last date of the stored history, for example when a refit table is recalibrated on its old test window.
- `fc_calibrate()` warns when a refit table is calibrated on dates used in the refit, comparing each series with its own range. `fc_accuracy()` and `fc_residuals()` say when the calibration predates the refit.
- `fc_forecast()` says when an `h` forecast starts inside observed data, and when a forecast reaches further than its calibration data. The help page states that intervals have one width across the horizon.
- `fc_calibrate()` and `fc_forecast()` warn when a recipe step (imputation, `step_ts_clean()`, smoothing) changed the actual values, naming the model, the step and the number of values changed.
- `fc_accuracy()` warns that MASE is pooled when panel data are calibrated without an `id`, once per R session. With `acc_by_id = TRUE` and an id that holds several series, it warns on each call.
- Residual tests and plots warn when the residuals of several series are pooled.
- NAIVE and SNAIVE warn about series that end with missing values and about season positions without a value.
- `nest_timeseries()` warns when `.length_future` exceeds the extension or ids are dropped, and `split_nested_timeseries()` warns for series too short to split.
- Model warnings from calibration no longer arrive wrapped in a `dplyr::mutate()` warning.
- `fc_forecast()` warns about arguments in `...` that it does not use: every argument when `h` is not used, and with `h` every argument other than the `timetk::future_frame()` arguments it passes on. A misspelled argument such as `conf_level` used to be ignored without a word.
- `fc_calibrate()` warns about any argument in `...`, which it never used. Its help page had said they were passed to `fc_forecast()`.
- `fc_accuracy()`, `fc_residuals()` and `fc_residuals_test()` warn under their own name about arguments in `...` that they do not use. They pass `id` to `fc_calibrate()`, and `fc_residuals_test()` also `quiet`, only when they calibrate `new_data`. A misspelled argument, such as `metric_sett` in `fc_accuracy()`, used to be ignored without a word.
- Two warnings now point to `fc_check_data()`: the warning about `new_data` that overlaps a model's training data or skips periods after it, and the warning about calibration data inside the data passed to `fc_refit()`. Both end with a note that `fc_check_data()` with `new_data` reports these problems for each series.

Parallel processing:

- `allow_par = TRUE` runs in parallel without doFuture installed. Workers started by a call are stopped at its end, also on error, and the previous foreach backend and future plan are restored. A future plan that already has several workers is reused. Each call that starts its own workers pays the start-up cost, so use `parallel_start()` for repeated calls.
- `control_*(allow_par = TRUE)` no longer attaches packages to the session. A package in `packages` that is not installed is an error.
- `parallel_start(.method = "parallel")` also sets a future cluster plan, and `.export_vars` stay available on the workers. A failed `parallel_start()` restores the previous plan. `.method = "future"` without doFuture sets the plan and warns that fcflow's loops need doFuture. `.method = "spark"` warns that `.packages` and `.export_vars` are ignored. A `cores` value above the number of available cores is reduced with a warning.
- Parallel loops set the doFuture option `doFuture.rng.onMisuse` to `"ignore"` while they run, since each task sets its own seed.

Nested forecasting:

- `fc_nested_fit()` and `fc_nested_refit()` log calibration and forecast failures, which were silent. `extract_nested_error_report()` gains a `.stage` column, and `.error_desc` holds the full condition message.
- `fc_nested_fit()` with no models, or with an element that is neither a workflow, a fitted parsnip model nor a class with its own `fc_model_refit()` method, stops with an error naming its position.
- Nested data store the id column name in an `"id"` attribute, so the id no longer has to be the first column.
- `fc_nested_fit()` no longer fails for every model when the data has a column named `x`, and `extract_nested_train_split()` and `extract_nested_test_split()` work when the data has a column named `split_list`. `fc_nested_forecast(id_subset =)` and the `.id_subset` argument of the nested extractors returned every id when the id column was named `id_subset` or `.id_subset`. They now return the ids asked for.

New functions, arguments and attributes:

- `outliers_ci()`, `logistic_cap()` and `logistic_floor()` dials parameter functions.
- `stan_args` engine argument for `prophet_boost()`.
- `.by_id` argument for `plot_fc_residuals()`.
- `fc_refit()` results carry a `"fc_refit"` attribute with the refit data's date range per series.
- `fc_residuals()` results carry an `"fc_id_cols"` attribute naming the series id columns, which `fc_residuals_test()` and `plot_fc_residuals()` use.
- `prophet_reg()` and `prophet_boost()` accept `growth = "flat"` for a constant trend, which needs prophet 1.0 or later. Before, "flat" was replaced by "linear" with a message. The `growth()` tuning parameter keeps its values, "linear" and "logistic", so existing grids do not change; to tune a flat trend, add it with `growth(values = c("linear", "logistic", "flat"))`.
- `fc_forecast()` passes the `timetk::future_frame()` arguments `.inspect_weekdays`, `.inspect_months`, `.skip_values` and `.insert_values` from `...` to the new data that `h` builds, for example to skip holidays. `.date_var` is not among them: the date column comes from the data.
- `arima_args` engine argument for `arima_boost()`: a named list passed to `forecast::Arima()` or `forecast::auto.arima()`, for example `optim.control` or `fixed`. `set_engine()` sends the arguments that the engine does not name to XGBoost, so these options had no way to reach the ARIMA model. A value in `arima_args` takes precedence over an engine argument of the same name. The `arima_xgboost` engine still fits with `method = "CSS-ML"`, so existing fits do not change; `arima_args = list(method = "ML")` matches the `arima` engine of `arima_reg()`.
- New `fc_check_data()` reports the data problems of each series before modelling, in one table with a row per series: start, end, time step and calendar, duplicated and missing dates, missing periods, irregular steps, missing and constant values, and short series (`min_n`, default 10). With future rows (`new_data`, or the `.future_data` of `nest_timeseries()` output) it also reports rows that overlap the history, a gap between the history and the first future date, ids without future rows, future ids without history, and regressors that are absent or missing. Business days, 6-day weeks, Mon/Wed/Fri, intraday sessions, month ends and fixed days of the month (semi-monthly, dekadal) count as calendars, not as missing periods. It accepts character, factor and numeric ids, Date and date-time columns, and grouped data, checks 10,000 series of 100 rows in one to two seconds (about one second for daily, weekly and monthly data), and prints a summary of the issues. It only reports: no other function calls it.
- The `.xregs` argument of `fc_check_data()` selects among the columns other than the date, id and value columns, so `.xregs = -promo`, `everything()` and `where(is.numeric)` pick regressors only. Naming the date, id or value column in `.xregs` is an error, and so is its position: positions count every column of the data.

Documentation:

- The global model vignette ("Forecasting with Global Models") checks the panel with `fc_check_data()` before modelling, and checks the future rows from `future_frame()` against the history before forecasting.
- The help of `window_reg()` and the README model table now say that `window_reg(window_size = "all")` with `set_engine("window_function", window_function = mean)` is the mean baseline: every forecast of a series is the mean of all its training values.
- The help of `naive_reg()` no longer calls snaive a default engine. The help of `window_reg()` names the window_function engine correctly and describes `window_size` as a number of recent observations, not a seasonal period.

Internal changes:

- `seasonal_reg()` with the `stlm_arima` engine passes future regressors to `forecast()` as `newxreg`, the name `forecast::forecast.stlm()` gives that argument. Predictions do not change.
- Printing an `arima_reg()` fit with the `auto_arima` engine and reading the description of a fitted model no longer rely on partial matching of `$`. A description comes only from an element named exactly `desc`, so an element such as `description` in another engine's fit object can no longer become the description.
- The prophet prior dials `prior_scale_changepoints()`, `prior_scale_seasonality()` and `prior_scale_holidays()` default to `trans = scales::transform_log10()`, the current name of `scales::log10_trans()`. The parameter values do not change.
- `create_xreg_recipe()` and the engines that use it turn ordered factor regressors into plain factors with `recipes::step_mutate(dplyr::across())` instead of the superseded `step_mutate_at()`. `juice_xreg_recipe()` uses `bake(new_data = NULL)` instead of `juice()`. Processed regressors and forecasts do not change.
- Every recursive prediction, single series or panel, parsnip model or workflow, now runs through one internal loop that takes a prediction function. Apart from the recursive fixes listed above, results, warnings and `chunk_size` handling are unchanged for numeric outcomes.
- Predictions of the naive engine read the index column by its full name instead of relying on partial matching of `$`, so they no longer warn under `options(warnPartialMatchDollar = TRUE)`.

Requirements and installation:

- prophet and xgboost move from Imports to Suggests, and StanHeaders is no longer a dependency. Installing fcflow no longer installs prophet, rstan, xgboost and the compiled packages they need. Install prophet for `prophet_reg()` and `prophet_boost()`, and xgboost for `prophet_boost()`, `arima_boost()` and parsnip's `boost_tree()` with the xgboost engine, which several vignettes use. The README shows the install command.
- When prophet or xgboost is missing, fitting or predicting with a model that needs it stops with an error that names the package. Direct calls of the engine functions, such as `prophet_fit_impl()` and `xgboost_impl()`, also check for the package: the message names the models that use it, and an interactive session offers to install it.
- With xgboost 2.0.0 or later, `arima_boost()` and `prophet_boost()` models with regressors, which train an XGBoost model, need parsnip 1.4.1 or later. fcflow checks this when it trains XGBoost and stops with an install prompt, so a setup with an older xgboost can keep an older parsnip.
- R 4.1.0 or later is required (modeltime 1.3.5 needed 3.5.0). recipes moves from Suggests to Imports. New minimum versions: yardstick 1.2.0, cli 3.4.0, scales 1.3.0 and purrr 1.0.0, and testthat 3.1.7 for the tests.
- `vctrs` (>= 0.5.2), `tidyselect` (>= 1.2.0, for `fc_check_data()`) and `withr` join Imports, `codetools` joins Suggests, and `doRNG` leaves Suggests.
- tidymodels, rstan, slider, webshot and qpdf are no longer suggested. The examples and vignettes attach the packages they use, such as parsnip, recipes, rsample and workflows, instead of tidymodels.
- `plot_fc_forecast(.trelliscope = TRUE)` checks for trelliscopejs first and stops with an install prompt when it is missing, instead of failing after the plot is built.
- The examples of the Model Table functions, such as `fc_table()`, `fc_calibrate()`, `fc_forecast()`, `fc_accuracy()`, `fc_refit()` and `fc_residuals()`, fit `arima_reg()` or `exp_smoothing()` instead of `prophet_reg()`, so they run without prophet. Examples that need prophet, xgboost, workflowsets or reactable run only when that package is installed.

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
