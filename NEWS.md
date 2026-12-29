# fcflow (development version)

Documentation:

- Nine new articles replace the eight from modeltime, the README and the help pages are rewritten, and the site has a new layout. Read it at <https://elkronos.github.io/fcflow/>, or start with `vignette("fcflow")`.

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

Speed and memory:

- Forecast intervals are computed for all rows at once instead of one group at a time. With 200 ids and 10 models, the intervals of `fc_forecast(conf_by_id = TRUE)` take 0.05 s instead of 7.7 s.
- `fc_calibrate()`, `fc_accuracy()` and `fc_forecast()` build their tables directly instead of running dplyr verbs for each model. Calibrating and forecasting 5 models on one series takes 0.21 s instead of 0.58 s, and a 7-id panel calibrated by id and forecast with `conf_by_id = TRUE` takes 0.26 s instead of 0.79 s.
- Workflows forge the calibration data once instead of twice, and forecasts with `h` make the future dates once per forecast instead of once per model. `fc_forecast(h = 12)` with 10 models takes 185 ms instead of 508 ms.
- `fc_nested_fit()` predicts each test split once per model instead of twice. A nested fit of 21 ids with 5 fast workflows takes 16 s instead of 21 s.
- `fc_calibrate()` on resamples starts its parallel workers once instead of once per resample.
- `fc_accuracy(acc_by_id = TRUE)` computes only the metric that failed one series at a time. With 300 series of which one has a single row it takes 1.8 s instead of 7 s.
- With doFuture or forked workers, a parallel `fc_refit()` sends each worker the models it refits instead of the whole table. With 20 workflows of 6.4 MB on 2 workers, each worker receives 65 MB instead of 128 MB and the refit takes 1.6 s instead of 1.9 s. doParallel clusters, such as the one `parallel_start()` sets up, refit as before.
- Fitted models keep less of their training data. Regressor recipes keep a zero-row template, recursive models drop the unprepped recipe, and `arima_boost()` stores a shorter ARIMA call that holds the training series but no inlined function. An ARIMA model with regressors on 3,620 daily rows saves to 0.9 MB instead of 2.6 MB, and a recursive model with 30 lags to 3.0 MB instead of 4.0 MB.

Changes to defaults and results:

- `arima_reg()` without `set_engine()` uses the `auto_arima` engine, as its help page says. It used to use `arima` and fit a mean-only ARIMA(0,0,0). All fcflow models now set their default engine themselves, because parsnip 1.7.0 stops with "argument is of length zero" for a model without one.
- `exp_smoothing()` with the `theta` engine tests for seasonality and removes it at the series' period before fitting. On AirPassengers the 24-step MAE drops from 99.7 to 63.2. `seasonal_period = "none"` gives the old model.
- The `auto_adam` engine selects ARIMA orders when none are set, where it used to fit zero orders. It fits one error distribution, as before, unless `adam_reg(distribution = )` names several. Orders the user sets stay fixed, and `use_constant` applies to them.
- `naive_reg()`: NAIVE forecasts the last non-missing value of each series. SNAIVE places each forecast by its date within the season, takes each season position's latest non-missing value, and forecasts `NA` for a position with no training value. Business-day, intraday and other series whose calendar has recurring gaps are placed by row order. SNAIVE in-sample fitted values use the same positions.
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
- `fc_nested_fit()` uses the names of the models in `...` or `model_list` as their descriptions, exactly as given, in the model tables, accuracy, forecasts and error report, and `fc_nested_refit()` keeps them. Models without a name keep the shortened description, such as "ETSMADM" for "ETS(M,AD,M)".
- `fc_refit()` keeps a description you chose, as `fc_nested_refit()` does: a name given in `fc_table(my_arima = fit)`, a description set with `update_model_description()`, or a workflow id that `fc_fit_workflowset()` used. Only a description made from the model changes when the refit changes the model: it becomes "UPDATE: " and the new description, and in the model table of a nested fit the shortened description, such as "ETSMAA", becomes the shortened new description. Before, a refit that changed the model replaced any description. The `.model_desc` column of the refit table no longer carries the names given to the models.
- The default range of `damping_smooth()` changes from 0 to 2 to 0.8 to 1. With a damping parameter above 1 the forecast grows without bound.
- Tuning `season` of `prophet_reg()` and `prophet_boost()` tries "additive" and "multiplicative". It also tried "none", which prophet fits as "additive".
- `recursive()` for panel data forecasts an id without rows in `train_tail` from its own earlier predictions, when they are all the lags need. These rows used to be `NA`.
- `"auto"` periods give 1 for yearly data, which has no season. They gave 5, timetk's span for smoothing, so ARIMA on the `lynx` series got a season of 5 years. Set `seasonal_period = 5` for the old models. Engines that need a season, such as `tbats`, now stop for yearly data. Half-yearly data gets 2 and 4-monthly data 3.
- `loss()` no longer offers "LASSO" and "RIDGE" by default. Without the engine argument `lambda` they do not shrink, and give the same models as "MSE".
- `extract_nested_*()` functions and `fc_nested_forecast()` return the logs of the series that are still in the table. After `dplyr::filter()` they returned every series.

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
- Recursive workflows preprocessed only the first `chunk_size` rows with their recipe. Later rows went to the model with raw lags, so a recipe with `step_normalize()` or another step on a lag gave wrong forecasts from the second step on. Each chunk now goes through the recipe, and forecasts match a recursion by hand. `recursive()` models also warn when the recipe removes future rows.
- `recursive()` warns when the model transforms its outcome, as `log(value) ~ .` or `step_log(value)` do. Its predictions then became lags next to the untransformed values of `train_tail`.
- `prophet_reg()` with `set_engine("prophet", holidays = )` ignored the holidays: R matched the argument to `holidays.prior.scale`.
- `seasonal_period` and `window_size` as "auto" or a phrase such as "1 year" counted the incomplete first and last calendar periods. A monthly series of 36 rows from July got a period of 9 instead of 12. With three or more calendar periods, the first and last are now left out. This changes models on short series that start or end inside a year, week or day. Phrases of several days or weeks, such as "28 days", count from the first date instead of starting again every month.
- `fc_calibrate()` and `fc_forecast()` estimated the parameters of an outcome transformation such as `standardize_vec(value) ~ date` or `box_cox_vec(value) ~ date` again from the test data, so the actual values were on another scale than the predictions. This applied to workflows with such a formula too. These actual values are now `NA`, with a warning that names the alternatives. They are kept when they equal the training outcome, which workflows, `lm()` fits and the forecast engines store.
- `fc_calibrate()` with a recipe that removes rows (`step_naomit(skip = FALSE)`) failed, or with one row left gave every row the same prediction. It now leaves the removed rows out, with a warning. Actual rows of a recipe that sorts and removes rows keep their own dates.
- `adam_reg(outliers_treatment = "use")` or `"select"`, and `outliers` for the `smooth_es` engine, repeated outliers from the end of the training data in the forecast, or failed with regressors.
- `prophet_reg()` and `prophet_boost()` mixed up rows in the hour that repeats when daylight saving time ends.
- Period-based models warn when the training data skips periods. `fit(value ~ date)` drops rows with a missing outcome, and the season after such a gap was shifted. Gaps that look like a calendar (weekends, nights, evenly spaced gaps, or gaps in more than a tenth of the rows) give no warning.
- `fc_accuracy()` warns when a model has no prediction for some test rows, and `fc_nested_fit()` logs it. Its metrics cover fewer rows than those of the other models, so it could be selected as the best model.
- In-sample calibration warns when `new_data` has other outcome values than the training data, because it uses the stored training values.
- `fc_refit()` warns when a parsnip model was trained with case weights, which the refit does not have. Workflows keep theirs. xgboost fits do not record their weights, so they give no warning.
- Engines that read rows as consecutive periods (ARIMA, ETS, smooth, ADAM, Croston, Theta, STLM, TBATS, NNETAR, THIEF and boosted ARIMA) sort the training rows by date. Rows in another order, such as newest first, were modeled backwards: on AirPassengers an ETS forecast had a MAE of 355 instead of 23.
- Panel `recursive()` models used wrong history for ids whose part of `train_tail` is shorter than the longest one, and a short `train_tail` could hide rows that a lag needs.
- `seasonal_reg()` with the stlm engines added a season twice when two periods resolve to the same number, such as "auto" and "weekly" for daily data.
- Period and window phrases of several months, quarters, hours or minutes count that many units. `window_size = "8 months"` used 6 rows of monthly data. "18 months" and "48 hours" gave an error.
- "1 year" and similar phrases count a whole year for a series that touches only two calendar years. 22 months from February gave a season of 11.
- A regressor named `t` was replaced by prophet's scaled time in `prophet_reg()`. Regressors with a name that prophet reserves, such as `trend`, now work.
- `fc_nested_select_best()` finds the direction of a metric made with `yardstick::metric_tweak()` under another name. It minimized such metrics and could select the worst model.
- `fc_nested_refit()` logs an error for an id without `.future_data`. It used to log a forecast of the test dates as the future forecast.
- `nest_timeseries()` with a quoted id and `.length_actual` dropped every id but the last.
- The `durbin_watson` statistic of `fc_residuals_test()` is not biased by missing residuals.
- MASE of a single series, and of each series with `acc_by_id = TRUE`, does not depend on the row order of `new_data` in `fc_accuracy()`. Rows out of date order changed its scale: on M750 it was 0.63 instead of 1.42.
- `arima_boost()` with the `auto_arima_xgboost` engine trained XGBoost on the errors of other rows when the outcome started with missing values and the model was fitted in a workflow with a recipe or with `fit_xy()`.
- `recursive()` with a `transform` that removes the rows to predict, for example with `drop_na()`, forecast 0 for panel data and the values of earlier rows for a single series. The panel rows are now `NA` with a warning, and a single series stops with an error.
- `fc_forecast(h = )` after a calibration on resamples finds the frequency from the training dates too. With one or two assessment dates it failed or skipped dates.
- Periods of hourly data count a day of a clock change as 24 hours. "weekly" could give 167 for a short series that spans the change in spring.
- `.horizon` was `NA` or wrong for resamples when the recipe changes the dates, for example to the first of the month, and so were the `normal_by_horizon` intervals.
- `fc_calibrate()` gave grouped `naive_reg()` and `window_reg()` workflows the values of another series when the recipe sorts the rows, as `step_arrange()` does, and `new_data` overlaps the training dates of a series. In a test, the MAE of one series was 304 instead of 5, and the intervals were 80 times too wide. With a recipe that removes rows, the calibration failed.
- "1 year", "1 week" and "1 day" count a whole period in a series that is not longer than one. 12 months from July gave a period of 6, so SNAIVE repeated half a year and `window_reg()` averaged 6 rows.
- `adam_reg()` with the `auto_adam` engine lost its season when only non-seasonal orders were set, because `smooth::auto.adam()` drops the seasonal period for the ETS part as well. On AirPassengers with `non_seasonal_ar = 1` the 24-step MAE drops from 86.8 to 22.1. Selecting orders with seasonal maximums of 0, or looking for outliers without seasonal orders, now warns about it.
- The `smooth_es` engine mixed up a regressor named `y` with the outcome when there was more than one regressor.
- `fc_nested_select_best()` chose the first model when a metric was infinite for all of them, for example `mape` with a test value of 0. The model of such a series is now chosen by `rmse`, `mae` or another metric, with a warning.
- Data with more than one date column: `fc_calibrate()` and `fc_forecast()` use the date column of the model, also with resamples and after `fc_refit()`. They took the first one for the actual values and for parsnip models. A refit `recursive()` model continued from the wrong rows.
- `fc_forecast(h = )` and `extend_timeseries()` gave `NA` for the hour that does not exist when clocks go forward, and left out the hour that repeats when they go back.
- `fc_forecast(h = )` after a calibration on fewer than 10 rows reads the frequency from the earlier dates too. A test set of a Friday and a Monday gave steps of three days, and a test set of one row failed.
- `fc_forecast(h = )` and `extend_timeseries()` continue series with an exact step in days or months. `timetk::future_frame()` guesses the step: dates every two months continued with every three, the ends of quarters moved by a month, and steps of two weeks or ten days gave one repeated date. `timetk::future_frame()` itself still does. A horizon given as text, such as `"1 year"`, now gets the right number of rows for these series.
- The stlm engines round their periods to whole numbers. With periods such as 4.348 and 52.18 the last forecasts were `NA`.
- `exp_smoothing(trend = "additive", damping = 0.8)` with the `smooth_es` engine describes its model as damped, which it is.
- The id 100000 is the same id whether it is integer, double or text. As a double it was compared as "1e+05", so its predictions or intervals were `NA`.
- `fc_calibrate()` with `id` matched ids by position when `new_data` had a column named `.key`, `.index` or `.value`.
- `fc_refit()`, `fc_nested_refit()` and `fc_calibrate()` on resamples refitted a model with the current value of a variable used in its arguments, so models built in a `for` loop all got the last value. They now keep the values the model was trained with. "Parameters" in `?fc_refit` lists the values that some engines do not record.
- `fc_forecast(h = )` and `extend_timeseries()` gave repeated, past or shifted dates for series with missing rows and for steps such as two weeks, ten days, two months, quarter ends, twice a month or 36 hours. The dates now continue the step of the series. With `.skip_values` or `.insert_values`, steps of two weeks, ten days and twice a month stop with an error. Dates without a regular step continue with the median step and a warning.
- `fc_forecast(h = )` and `extend_timeseries()` skipped or inserted another month or hour than `.skip_values` and `.insert_values` asked for, or none, when timetk read date-times outside UTC, or a text, in another way. They now stop with an error of class `fc_skip_values_misapplied`. For steps within the day in a series outside UTC, values in another time zone, such as UTC, are still used by their clock time when that fits, now with a warning of class `fc_skip_values_unclear`. When a recipe changes the dates, `fc_forecast()` on a calibrated table now applies the values as dates of the data. Values that are only dates after the recipe are still applied to those when they can be, now with this warning.
- Dates of class `POSIXlt`, as `strptime()` returns them, got future dates seconds apart. They now give the results of the same dates as `POSIXct`.
- Future dates of daily, weekly and longer date-time series were set to midnight, which could also shift seasonal forecasts by one position. They keep the time of the day.
- Workflow forecasts, actual values and ids could move to other rows when a recipe filters, sorts, drops or adds rows. They stay on their rows, or the call stops with an error; actual rows that cannot be matched are left out with a warning.
- A recipe that rescales the outcome with statistics of the new data, such as `step_mutate(value = value / max(value))`, gave a wrong accuracy. The actual values are now `NA`, with a warning.
- A model that returned fewer predictions than rows, such as kernlab with missing predictors, had a single prediction repeated. It is now reported as failed.
- `adam_reg()` moved all later forecasts up by one row when a regressor was missing in `new_data`, or when a term of the engine argument `formula`, such as a lag, had no value there. Only the affected rows are now `NA`, with a warning.
- The `adam`, `auto_adam` and `smooth_es` engines fitted another model when a regressor was named like a part of the model, such as `trend`, `level` or `seasonal`. Refit such models.
- The `adam`, `auto_adam` and `smooth_es` engines stored 0 instead of `NA` as the fitted value where the training outcome is missing, and `smooth_es` could drop a regressor from a matrix term. Factor levels that are equal as R names, such as `"A-"` and `"A+"`, made every engine fit without regressors.
- `arima_boost()` gave case weights to the wrong rows when the training data was not in date order.
- Seasonal periods given as text or `"auto"` were too small when a series misses rows or has a long hole, and wrong near clock changes. In panels, `naive_reg()` and `window_reg()` added up the rows of series on different dates, such as 24 instead of 12 a year. They now warn when series need different periods.
- Arguments for the window function of `window_reg()`, such as `w`, set `window_size` or `id` through partial matching.
- A factor level that is declared but absent from the training data was forecast as the first level. It is now a new level, with a warning.
- `nest_timeseries()` and `split_nested_timeseries()` trained on the future when the newest rows came first. They now sort each series by date.
- `fc_forecast(h = )` after a calibration no longer changes the future dates twice when the recipe changes the date, such as from UTC to local time or to a due date 30 days later. Run `fc_calibrate()` again for tables calibrated with an older version.
- `fc_nested_forecast(h = , include_actual = FALSE)` could differ from `include_actual = TRUE`.
- In-sample calibration gave `NA` predictions and an error of 0 when a recipe changes the date column in place, for example with `floor_date()`, and treated dates and date-times of the same days as different. It now finds the fitted values in both cases, also after `fc_refit()`, and grouped naive, snaive and window models always use the training outcome for them.
- `recursive()` skipped a tailor postprocessor. It now stops for workflows that have one.
- `fc_refit()` of a parsnip `glm` fitted with `value ~ .` took all columns of the refit data. It keeps the predictors of the fit.
- `fc_residuals_test()` tested models that share a `.model_id` as one series. It gives a row for each model when their descriptions differ, and otherwise stops.
- A factor `.model_desc` lost its labels in forecasts and plots, and an `id` or outcome named like a forecast column, such as `.index`, lost its values in calibration. An `id` named `.actual`, `.prediction` or `.residuals` is now an error.
- With `verbose = TRUE`, `fc_nested_fit()`, `fc_nested_refit()` and `fc_nested_forecast()` ran text between braces in the id of a series as R code. Ids are now shown as text.

Fixes for errors and lost output:

- `fc_nested_fit()` logs accuracy failures in the error report under the stage "accuracy". One failing metric, such as `mase()` with a single test row, no longer removes the other metrics, also in `fc_accuracy()`.
- `fc_nested_select_best()` stops when an earlier selection already removed the model it would choose. It used to leave empty models without a warning.
- `smooth_es` models can forecast after `saveRDS()`, and accept a period that is not a whole number.
- `arima_reg()`, `arima_boost()` and the `stlm_arima` engine accept logical regressors.
- `seasonal_reg()`: `tbats` stops with an explanation when its longest stretch without missing values is not at the end of the series. `tbats` and `stlm_arima` fit when the values are missing at the start. A second or third period that resolves to 1 is left out.
- `adam_reg(select_order = TRUE)` with the `adam` engine selects orders when none are set, and the `auto_adam` engine accepts `orders` as a numeric vector.
- `naive_reg()` with the `snaive` engine checks `seasonal_period` and rounds it to a whole number. A value of 0 used to forecast `NA`.
- Phrases of several weeks, such as "2 weeks" from the help pages, work as a period, and an unknown phrase shows the reason it failed.
- `loss()` no longer offers "TMSE", "GTMSE", "MSEh" and "MSCE" by default. They need the engine argument `h` and failed without it.
- `fc_calibrate()` and `fc_forecast()` accept grouped data for parsnip models, and find variables on the left-hand side of the formula, such as `box_cox_vec(value, lambda)`.
- `fc_residuals_test()` works with an id column named `data`.
- `split_nested_timeseries()` warns about arguments in `...`, which it never used, and `extend_timeseries()` accepts quoted column names.
- `combine_fc_tables()` keeps the refit dates of its tables in any order.
- `recursive()` checks `chunk_size` and `transform`, and recursive panel workflows accept a recipe that changes the id.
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
- A character or factor regressor with one level in the training data is dropped alone. It used to make the model drop every regressor.
- Combined ADAM and smooth models, models with a `probability_model` and models with a multistep loss forecast after `saveRDS()` and `readRDS()`, and when fitted on a parallel worker.
- A regressor named `drift` works with the `arima` and `auto_arima` engines.
- Dates of class `yearmon` and `yearqtr` work with "auto" and time-based periods.
- `predict()` with a zero-row `new_data` returns zero rows for the engines that forecast by horizon.
- `plot_fc_forecast()` shows one-step forecasts as points when the panels of a grouped plot end at different dates, and a small `.legend_max_width` no longer turns actual values into a model.
- `fc_nested_forecast()` keeps `conf_interval = NULL` from `fc_nested_fit()`.
- After a failed `parallel_start()`, no stopped workers stay registered, and `.export_vars` finds variables of the calling function.
- `fc_refit()` detects ranger `case.weights`, and a failed refit keeps its description.
- `arima_reg()` with the `auto_arima` engine fits in a workflow when the outcome starts with missing values.
- `recursive()` works with grouped data, also in a refit, and matches integer and double ids such as 100000. It stops for a model fitted with `fit_xy()`, which does not store the name of the outcome. The forecast used to fail.
- `fc_nested_refit()` prints its result at the console.
- A calibration on resamples gives the reason of a failed refit in its warning or error, and `control_refit(verbose = TRUE)` shows the progress of every resample.
- `transform` of a `recursive()` model can leave out columns that the model does not use. This failed after the first chunk, and for panel data always.
- Tuning grids made with `dials::grid_regular()` have the names of the arguments for `loss()`, `damping_smooth()`, `combination_method()`, `use_model()` and `seasonal_period()`. `tune_grid()` rejected the old names, and grids of two such parameters failed.
- `predict()` with a zero-row `new_data` returns zero rows for the prophet engines.
- `plot_fc_forecast()` shows the interval of a one-step forecast.
- A regressor named `intercept` works with the `arima` engine and differencing.
- The `theta` and `croston` engines accept `h`, and `holdout = TRUE` for the smooth engines stops with an explanation.
- `damping = "damped"` and `damping = "none"` work with the `smooth_es` engine when the trend is set. With other words it stops with a message that names the alternatives.
- Workflows with a transformed outcome in `add_formula()`, such as `log(value) ~ date`, can forecast with `h` and with new data that lack the outcome.
- `extend_timeseries()` with a text horizon such as `"1 year"` works for panels whose series have different steps, and gives each series the rows it gets alone.
- The `adam`, `auto_adam` and `smooth_es` engines leave out training rows with a missing regressor, with a warning that names it, and keep the later rows in their season. `auto_adam` also selects ARIMA orders when the outcome has missing values, and fits combined ETS models with ARIMA orders.
- Terms that make several columns, such as `poly(x, 2)` or `splines::ns(x, 3)`, work with the `prophet`, `adam` and `auto_adam` engines.
- `arima_boost()` and `prophet_boost()` accept a function as the xgboost `objective`.
- `fc_forecast()` works for a table with one model and a `yearmon` or `yearqtr` index.
- `fc_refit()` works for a parsnip `mlp()` with the default `hidden_units`.
- `predict()` of a recursive panel model works when an id is an empty string, and stops with a clear error when an id is `NA`.
- `table_fc_accuracy()` no longer rounds numeric series ids.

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
- Fitting one of the engines above on data that repeats dates, such as several series in one table, gives a warning. These engines fit one series.
- `fc_nested_fit()`, `fc_nested_refit()` and `fc_nested_forecast()` warn when dates or intervals of a result are not reliable. They used to drop every warning of the steps inside.
- `fc_calibrate()` and `fc_forecast()` warn when a recipe step with `skip = TRUE` transforms the outcome, because predictions and actual values can then be on different scales.
- `window_reg()` warns when its window gives `NA`, for example because of a missing value.
- `naive_reg()` warns about arguments in `set_engine()`, which it does not use.
- `fc_nested_forecast()` and the extractors warn about ids in `id_subset` that are not in the table.
- `fc_forecast(conf_by_id = TRUE)` names the ids without calibration rows.
- Failed calibrations give the reason, and warnings of `fc_refit()` and `fc_fit_workflowset()` name the model, also from parallel workers.
- `naive_reg()` and `window_reg()` name an id or date column that clashes with a column of the stored model.
- `fc_nested_fit()` checks `conf_interval` and `conf_method` before it fits models.
- `plot_fc_residuals()` says when a line of the time plot connects overlapping resamples.
- `fc_forecast()` reports a model whose recipe removes every row of `new_data`, which used to be missing from the result.
- `fc_accuracy()`, `fc_forecast()` and `fc_nested_select_best()` warn when a table has models with the outcome on different scales, such as `value` and `log(value)`.
- `predict()` of a `recursive()` model warns, and names the ids, when a model that accepts missing predictors, such as xgboost, used lags that `train_tail` has too few rows for. `?recursive` lists the features that combine several series and are not supported.
- `fc_forecast()` warns when a calibrated model gets no intervals because its calibration has no rows, or no horizons for `conf_method = "normal_by_horizon"`.
- `fc_forecast()` and `fc_calibrate()` also warn about rows on or before the last training date, out of order or after a gap when training dates repeat, for example after `floor_date()`.
- In-sample calibration of grouped naive, snaive and window models warns when `new_data` has other outcome values than the training data. The warning about MASE over pooled series looks at every resample.

Parallel processing:

- `allow_par = TRUE` runs in parallel without doFuture installed. Workers started by a call are stopped at its end, also on error, and the previous foreach backend and future plan are restored. A future plan that already has several workers is reused. Each call that starts its own workers pays the start-up cost, so use `parallel_start()` for repeated calls.
- `control_*(allow_par = TRUE)` no longer attaches packages to the session. A package in `packages` that is not installed is an error.
- `parallel_start(.method = "parallel")` also sets a future cluster plan, and `.export_vars` stay available on the workers. A failed `parallel_start()` restores the previous plan. `.method = "future"` without doFuture sets the plan and warns that fcflow's loops need doFuture. `.method = "spark"` warns that `.packages` and `.export_vars` are ignored. A `cores` value above the number of available cores is reduced with a warning.
- Parallel loops set the doFuture option `doFuture.rng.onMisuse` to `"ignore"` while they run, since each task sets its own seed.
- Per-task seeds also pass on the random number setting for `rbinom()` that R 4.7.0 adds, so sequential and parallel runs agree after `RNGversion()` or `RNGkind(binom.kind = )`.
- Parallel workers use the options `contrasts`, `na.action`, `lubridate.week.start` and `tk_time_scale_template` of your session, so parallel and sequential runs fit the same models.

Nested forecasting:

- `fc_nested_fit()` and `fc_nested_refit()` log calibration and forecast failures, which were silent. `extract_nested_error_report()` gains a `.stage` column, and `.error_desc` holds the full condition message.
- `fc_nested_fit()` with no models, or with an element that is neither a workflow, a fitted parsnip model nor a class with its own `fc_model_refit()` method, stops with an error naming its position.
- Nested data store the id column name in an `"id"` attribute, so the id no longer has to be the first column.
- `fc_nested_fit()` no longer fails for every model when the data has a column named `x`, and `extract_nested_train_split()` and `extract_nested_test_split()` work when the data has a column named `split_list`. `fc_nested_forecast(id_subset =)` and the `.id_subset` argument of the nested extractors returned every id when the id column was named `id_subset` or `.id_subset`. They now return the ids asked for.

New functions, arguments and attributes:

- `fc_calibrate()` accepts resamples, such as those of `timetk::time_series_cv()`, as `new_data`. It refits each model for every forecast origin and calibrates on the errors of all of them. `fc_accuracy()` then gives the mean over the resamples, and `fc_residuals()` has the columns `.resample` and `.horizon`. The new argument `control` sets the verbosity and parallel processing of the refits.
- `fc_forecast(conf_method = "normal_by_horizon")` gives intervals that widen with the horizon, for tables calibrated on resamples. In a test on 362 series of the M3 competition, the last third of the nominal 95% intervals covered 87 to 89% of the values, instead of 73 to 74% with one test set and the default method.
- `outliers_ci()`, `logistic_cap()` and `logistic_floor()` dials parameter functions.
- `stan_args` engine argument for `prophet_boost()`.
- `.by_id` argument for `plot_fc_residuals()`.
- `fc_refit()` results carry a `"fc_refit"` attribute with the refit data's date range per series.
- `fc_residuals()` results carry an `"fc_id_cols"` attribute naming the series id columns, which `fc_residuals_test()` and `plot_fc_residuals()` use.
- `prophet_reg()` and `prophet_boost()` accept `growth = "flat"` for a constant trend, which needs prophet 1.0 or later. Before, "flat" was replaced by "linear" with a message. The `growth()` tuning parameter keeps its values, "linear" and "logistic", so existing grids do not change; to tune a flat trend, add it with `growth(values = c("linear", "logistic", "flat"))`.
- `fc_forecast()` passes the `timetk::future_frame()` arguments `.inspect_weekdays`, `.inspect_months`, `.skip_values` and `.insert_values` from `...` to the new data that `h` builds, for example to skip holidays. `.date_var` is not among them: the date column comes from the data.
- `arima_args` engine argument for `arima_boost()`: a named list passed to `forecast::Arima()` or `forecast::auto.arima()`, for example `optim.control` or `fixed`. `set_engine()` sends the arguments that the engine does not name to XGBoost, so these options had no way to reach the ARIMA model. A value in `arima_args` takes precedence over an engine argument of the same name. The `arima_xgboost` engine still fits with `method = "CSS-ML"`, so existing fits do not change; `arima_args = list(method = "ML")` matches the `arima` engine of `arima_reg()`.
- `date_var` names the date column that forecast, actual and calibration rows show, and that `h` extends. `fc_table()`, `as_fc_table()`, `fc_calibrate()`, `fc_forecast()`, `fc_refit()`, `fc_fit_workflowset()`, `fc_nested_fit()` and `recursive()` have this argument, and `fc_accuracy()`, `fc_residuals()` and `fc_residuals_test()` pass it on when they calibrate `new_data`. Each model keeps the name, also in saved tables and refits. Without `date_var`, results do not change. If the column is not a date in the data and the recipe does not make it one, the call stops with an error of class `fc_date_var_not_a_date`. It names the column and its type, and shows how to convert it, such as `data$date <- as.Date(data$date)` for text like 2024-01-31. fcflow never converts the column itself. See `?fc_calibrate`.
- `extract_nested_warning_report()` returns the warnings of a nested fit, refit or forecast per id, model and stage.
- `window_function_fit()` is exported because parsnip calls it for the `window_function` engine. It is not meant to be called directly.

Internal changes:

- `seasonal_reg()` with the `stlm_arima` engine passes future regressors to `forecast()` as `newxreg`, the name `forecast::forecast.stlm()` gives that argument. Predictions do not change.
- Printing an `arima_reg()` fit with the `auto_arima` engine and reading the description of a fitted model no longer rely on partial matching of `$`. A description comes only from an element named exactly `desc`, so an element such as `description` in another engine's fit object can no longer become the description.
- The prophet prior dials `prior_scale_changepoints()`, `prior_scale_seasonality()` and `prior_scale_holidays()` default to `trans = scales::transform_log10()`, the current name of `scales::log10_trans()`. The parameter values do not change.
- `create_xreg_recipe()` and the engines that use it turn ordered factor regressors into plain factors with `recipes::step_mutate(dplyr::across())` instead of the superseded `step_mutate_at()`. `juice_xreg_recipe()` uses `bake(new_data = NULL)` instead of `juice()`. Processed regressors and forecasts do not change.

Requirements and installation:

- prophet and xgboost move from Imports to Suggests, and StanHeaders is no longer a dependency. Installing fcflow no longer installs prophet, rstan, xgboost and the compiled packages they need. Install prophet for `prophet_reg()` and `prophet_boost()`, and xgboost for `prophet_boost()`, `arima_boost()` and parsnip's `boost_tree()` with the xgboost engine, which several vignettes use. The README shows the install command.
- When prophet or xgboost is missing, fitting or predicting with a model that needs it stops with an error that names the package. Direct calls of the engine functions, such as `prophet_fit_impl()` and `xgboost_impl()`, also check for the package: the message names the models that use it, and an interactive session offers to install it.
- With xgboost 2.0.0 or later, `arima_boost()` and `prophet_boost()` models with regressors, which train an XGBoost model, need parsnip 1.4.1 or later. fcflow checks this when it trains XGBoost and stops with an install prompt, so a setup with an older xgboost can keep an older parsnip.
- R 4.1.0 or later is required (modeltime 1.3.5 needed 3.5.0). recipes moves from Suggests to Imports. New minimum versions: yardstick 1.2.0, cli 3.4.0, scales 1.3.0 and purrr 1.0.0, and testthat 3.1.7 for the tests.
- `vctrs` (>= 0.5.2) and `withr` join Imports, `codetools` joins Suggests, and `doRNG` leaves Suggests.
- tidymodels, rstan, slider, webshot and qpdf are no longer suggested. The examples and vignettes attach the packages they use, such as parsnip, recipes, rsample and workflows, instead of tidymodels.
- `plot_fc_forecast(.trelliscope = TRUE)` checks for trelliscopejs first and stops with an install prompt when it is missing, instead of failing after the plot is built.
- The examples of the Model Table functions, such as `fc_table()`, `fc_calibrate()`, `fc_forecast()`, `fc_accuracy()`, `fc_refit()` and `fc_residuals()`, fit `arima_reg()` or `exp_smoothing()` instead of `prophet_reg()`, so they run without prophet. Examples that need prophet, xgboost, workflowsets or reactable run only when that package is installed.

Known issues:

- Without `date_var`, fcflow can pick another date column than the one you mean, with no warning. Forecast and calibration rows get the first date column after the recipe. This can be a date that the recipe makes, such as `due = date + 30`, or an unrelated one, such as a load or launch date. Actual rows get a date column of the data, which can also be an unrelated one, for example when the recipe builds the real date from text. To avoid this, set `date_var` to the name of the real date, such as `date_var = "date"`.
- `h` cannot extend a date that the recipe builds from text. Use `new_data`, or make it a date column before the recipe.
- `.skip_values` and `.insert_values` do not work for many series of date-times outside UTC, such as Europe/Paris, and `fc_forecast()` and `extend_timeseries()` then stop with an error. Use `Date` columns for daily and longer series, and convert both the series and the values to UTC for steps within the day.
- A `Date` in `.skip_values` and `.insert_values` can change the date next to the one that you mean, often with no warning. This happens when the recipe gives date-times another day, such as midnights in Paris that are stored in UTC and that `lubridate::with_tz()` shows in Paris. The value is then read as the day in UTC. Use a `Date` column for daily and longer series.
- On a calibrated table, `.skip_values` and `.insert_values` given as a `Date` or text can change the wrong month, or none, with no warning. This happens when the date-times of the data have no time zone set, as from `as.POSIXct("2024-03-01")`, and the recipe uses `lubridate::with_tz()`. Set the time zone when you make them, such as with `as.POSIXct("2024-03-01", tz = "UTC")`.
- For monthly and quarterly date-times, a value that is midnight in another time zone can skip the month or quarter before the one that you mean, with no warning. For example, midnight on 1 March in Paris is still February in UTC. Use a `Date` column, or give the values in the time zone of the series.
- `fc_forecast()` on a calibrated table can warn with class `fc_skip_values_unclear` although the dates are right. This happens for the ends or middles of months and for ends of quarters that are local midnights stored in UTC, when the recipe gives the local day, such as `as.Date(date, tz = "Europe/Paris")`. A `Date` column avoids it.
- With a number of rows as `h`, a long run of skipped dates can give fewer rows than `h`, or none, with no warning. This happens when more than about three times `h` dates in a row are skipped, such as 11 skipped hours with `h = 3`. The dates that you get are right. Use a larger `h`.
- For monthly and longer steps, except every two months and ends of quarters, `.skip_values` and `.insert_values` stand for a month or quarter, not for a day. A date inserted into a month or quarter that already has one is left out. When you also skip that one, the skip is ignored too, and the existing date stays. An inserted date can get another day of its month when the step is four months or more. There is no error or warning.
- `fc_forecast()` and `fc_calibrate()` stop for recipes that drop rows, sort them and transform the outcome, because the rows can no longer be matched to their dates.
- `fc_calibrate()` reports a wrong accuracy, without a warning, for a recipe that rescales the outcome with a statistic per series, such as `value / ave(value, id, FUN = max)`, when the id is a number. Store the id as text or a factor.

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
