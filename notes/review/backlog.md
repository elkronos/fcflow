# modeltime fork review: final backlog (elkronos/modeltime @ b6fdc3a)

## 1. Summary

- **Coverage.** 11 file groups x 40 catalog patterns gives 440 grid cells: 223 hit, 189 clean, 28 not applicable. On top of the grid there were five deep dimensions (statistics and methods, performance, user needs, ecosystem drift, parallel state) and a critic pass. The critic checked NAMESPACE, codoc, Rd examples, vignettes, the dials and parsnip registry, and reviewed each fork fix.
- **Findings.** 283 findings were reviewed: 281 confirmed, 1 uncertain (G-forecast-core-24), 1 refuted (G-nwnt-12). The 282 that were kept have these severities after verification: 9 high, 70 medium, 203 low. Deduplication merged them into 103 backlog items: 13 in P0, 48 in P1, 8 in P2, 11 in P3 and 23 in P4.
- **Silent wrong results with the largest impact:**
  - modeltime_nested_select_best gives series their neighbour's model whenever any id has no best model.
  - prophet_reg and prophet_boost attach predictions to the wrong rows when data is not sorted by date. Panel data in id order is affected.
  - adam_reg ignores seasonal_period and the seasonal orders entirely.
  - arima_boost with a Box-Cox lambda trains XGBoost on the wrong scale.
  - In-sample ("Fitted") calibration reuses residuals stored on a relative or Box-Cox scale (ETS(M), smooth/ADAM, stlm, ARIMA with lambda), so the intervals collapse.
- **Prediction intervals.**
  - The per-series path (id / conf_by_id) breaks in three linked places.
  - One NA residual turns every interval for that model into NA.
  - Split conformal under-covers because the (n+1) correction is missing.
  - Interval width is constant across the horizon, and the docs claim intervals become conservative after refit.
- **Parallel processing.** future is always installed, but doFuture usually is not. In that state allow_par = TRUE starts worker sessions and then runs everything sequentially. It never tears the workers down, overwrites the user's future plan, attaches about 10 packages to the search path, and gives results that cannot be reproduced. Separately, .onLoad sets OMP_THREAD_LIMIT=1 for the whole session.
- **Performance.** For fast models, modeltime's own tibble plumbing costs about 10x the predictions. Vectorizing the interval mapping alone makes that step 40 to 280x faster with identical output.
- **Quality gates are weak.** The R-CMD-check workflow is in state disabled_fork, so the only CI is covr on R 4.6.1 / Linux with every Suggests package installed. Several tests cannot fail: a third positional argument to expect_equal becomes the tolerance, the parallel refit test checks only nrow, and the nested test hard-codes 313 rows, which locks in a bug.
- **Calibration lifecycle.** The chain still works mechanically and no fork change broke it. However, recalibrating after a refit silently produces in-sample residuals; section 2 has the details.

## 2. Calibration lifecycle

**Answer: yes, calibrate -> forecast -> refit -> forecast -> recalibrate still runs.** No change in this fork breaks it (D-statistics-methods-L5 diffed calibrate, accuracy, metric sets and residual tests against base f165411: none changed). What each step does:

- **Calibrate.** Recalibrating an already calibrated table drops and rebuilds .type and .calibration_data. Nothing is merged or cached (L1). A model that fails recalibration loses its previous calibration (it becomes NA and a warning is shown).
- **Forecast.** Forecasting never modifies the table, so calling calibrate again after a forecast is safe.
- **Refit.** Refit replaces only .model, plus .model_desc, which gets an "UPDATE:" prefix when the model description changes. It keeps the original holdout calibration (L2). Intervals after refit therefore come from the pre-refit model's holdout residuals, and modeltime_accuracy still reports the pre-refit holdout errors under the new label (G-calib-15). This is documented only in ?modeltime_forecast, and the "conservative" claim there is wrong (P1-16).
- **Forecast after refit.**
  - Workflows now use the refit workflow's stored mold (L3). Upstream re-prepped the recipe on its template, so this is an improvement. The exception is when the zero-row probe in get_workflow_mold fails; it then falls back to the template (P0-11).
  - With h, the forecast starts at the end of the old calibration window, not at the end of the refit data (P1-28).
  - Recursive models take their lag history from the tail of the refit data (P1-25).
- **Recalibrate after refit on the original test split.** Those rows are now in-sample, and nothing warns about it (P1-24):
  - Modeltime engines take the "Fitted" branch: in-sample one-step residuals, on the wrong scale for ETS(M), ADAM, stlm and lambda models (P0-5), and all NA for naive, snaive and window (P0-9).
  - parsnip and workflow models are labeled "Test" even though they were trained on those rows (L5).
  - Panel ids can be attached to the wrong series (P1-29).
  - Recursive models get the wrong lag history (P1-25).
  - The result is too-narrow or NA intervals and optimistic accuracy.
- **Nested.** Nested refit reattaches the fit-time test-split calibration with bind_cols (L4), and there is no nested recalibration. extract_nested_modeltime_table returns a plain tibble, which modeltime_calibrate rejects (G-nested-10).
- **Related trap.** update_modeltime_model swaps the model but keeps the old model's calibration (P1-7).

**Safe usage today:** calibrate on held-out data, then refit, then forecast. To refresh calibration later, calibrate on data that was not used in the refit. Fixing P0-5, P0-9 and P1-24 turns the unsafe path into a loud one.

## 3. Backlog

### P0 Fix now (wrong results or crashes users will hit)

#### P0-1. modeltime_nested_select_best gives series the wrong model when any id has no best model
- Where: R/nested-modeltime_select_best.R:136-148
- Problem: The function unnests the tables, right-joins them to the best-model table and re-nests. right_join puts ids whose best .model_id is NA at the end, and line 148 then assigns .modeltime_tables by position. Every id after the failing one gets its neighbour's workflow and calibration residuals. The last id gets an empty NA model, so refit later reports a failure on the wrong id. The best-model report stays correct, which hides the swap.
- Evidence: Sourcing the real file with ids A, B, C where B has all-NA rmse: B gets m2_C with calib2_C, and C gets a NULL model. Reproduced independently. The test misses it because the failing id (1_8) sorts last.
- Fix: Assign by key: `obj$.modeltime_tables <- tbl$.modeltime_tables[match(obj[[id_text]], tbl[[id_text]])]`. Inner-join only the non-NA best rows, and keep the original (or an empty mdl_time_tbl) for ids without a best model. Check that each selected .model_id exists. Add a test where the failing id sorts first.
- Effort: S
- Risk: low
- Status: Confirmed (high)
- Source ids: G-nested-01, D-performance-08

#### P0-2. prophet_reg and prophet_boost attach predictions to the wrong rows unless data is sorted by date
- Where: R/parsnip-prophet_reg.R:447, 574-577; R/parsnip-prophet_boost.R:539-540, 692-708
- Problem: predict.prophet sorts by ds and returns yhat in date order. modeltime uses that vector in input row order, both for in-sample fitted values and residuals and for forecasts. In prophet_boost, XGBoost is trained on residuals that pair one row's actual with another row's prophet fit, and at predict time date-ordered prophet output is added to row-ordered XGBoost output. Panel data in id-then-date order (m4_monthly, group_by(id) %>% future_frame()) is affected. A date-sorted single series is not, because the sort is stable.
- Evidence: prophet 1.1.7 R/prophet.R:351 `df <- df %>% dplyr::arrange(ds)`. A mock misaligns 6 of 8 rows for an id-ordered panel. test-panel-data.R fits prophet_boost on data sorted by desc(date) and only checks that MAE is not NA.
- Fix: In all four places, `ord <- order(df$ds, method = "radix"); out <- numeric(nrow(df)); out[ord] <- predict(model, df[ord, , drop = FALSE])$yhat`. Add a test that shuffled and sorted new_data give the same per-row values.
- Effort: S
- Risk: low
- Status: Confirmed (high)
- Source ids: G-ets-prophet-01, G-ets-prophet-02, D-statistics-methods-09

#### P0-3. adam_reg (adam and auto_adam) silently ignores seasonal_period and the seasonal ARIMA orders
- Where: R/parsnip-adam.R:443-464, 644-663
- Problem: The period is parsed but never passed on. smooth::adam and auto.adam receive a data.frame, so their default `lags = frequency(data)` is 1. Seasonal P/D/Q are cut off and ETS "ZXZ" cannot select a seasonal component. There is no warning, and the message "frequency = 12" suggests the period was applied.
- Evidence: frequency(data.frame) is 1. smooth's adam_arimaOrders with lags = 1 keeps only ar = 3, i = 1, ma = 3. Tests use seasonal_period = 12 with P = Q = 1, and their accuracy bounds were relaxed after failures.
- Fix: In both impls, `if (!any(names(args) == "lags")) args$lags <- if (period > 1) c(1, period) else 1`. A ts column inside a data.frame does not help, because frequency is still 1. Add a test that `12 %in% smooth::lags(fit)` and re-baseline the thresholds. Workaround today: `set_engine("adam", lags = 12)`.
- Effort: S
- Risk: medium (every ADAM fit changes)
- Status: Confirmed (high)
- Source ids: G-adam-seasonal-01, D-ecosystem-drift-01

#### P0-4. Per-series intervals break end to end: id is dropped, the conf_by_id fallback crashes, and new_data = NULL drops the id
- Where: R/modeltime-calibrate.R:208-209, 226-227; R/modeltime-forecast.R:371, 385, 390, 397-398
- Problem:
  - (a) modeltime_calibrate on a fitted workflow or model_fit drops `id`, because it is a named formal and is never forwarded.
  - (b) When the calibration data has no id column, modeltime_forecast(conf_by_id = TRUE) warns "Global Confidence Interval is being returned" and then errors with "argument conf_method is missing". This also happens when model 1's calibration failed, because detection looks only at `.calibration_data[[1]]`, column 5.
  - (c) With new_data = NULL, line 385 selects `all_of(names(NULL))`, which drops the id, and line 390 then errors. With keep_data = TRUE the id and every kept column silently disappear.
  - The README's global-model path runs straight into (a) and (b).
- Evidence: A dispatch replica prints "table method receives id = NULL". The sourced forecast code reproduces both errors.
- Fix:
  - Forward `id = id` in both calibrate methods.
  - Pass `conf_method = conf_method` at line 398.
  - Detect the id by name in the first calibration element that is a data frame.
  - Select `any_of(unique(c(id_col, kept_cols)))`, taking kept_cols from the data that was actually forecast.
  - Abort early when conf_by_id is combined with h.
  - Add tests for all three paths.
- Effort: S
- Risk: low
- Status: Confirmed (high)
- Source ids: D-user-needs-01, D-user-needs-02, G-forecast-core-03, G-forecast-core-04, D-statistics-methods-03, D-statistics-methods-04, D-performance-09, G-calib-02, G-infra-18

#### P0-5. In-sample ("Fitted") calibration reuses residuals on the wrong scale, so intervals collapse
- Where: R/modeltime-calibrate.R:314-333 (the stored-residual branch). Residuals are stored at R/parsnip-exp_smoothing.R:490, 665; R/parsnip-arima_reg.R:375, 466; R/parsnip-seasonal_reg.R:454, 593; R/parsnip-adam.R:481, 679. The nnetar, temporal_hierarchy and croston/theta bridges use the same pattern.
- Problem: When every calibration date is inside the training index (in-sample diagnostics, or recalibrating after refit), calc_residuals reuses the bridge's stored .residuals. Several engines store innovation residuals on a relative or Box-Cox scale while .actual and .fitted are on the data scale: ETS with multiplicative error, smooth_es and ADAM with M error, stlm_ets, and ARIMA or stlm_arima with lambda. Accuracy is still correct, but intervals and residual diagnostics are not.
- Evidence: ETS(M,Ad,M) on AirPassengers: sd(stored) 0.036 vs sd(y - fitted) 10.7, and the 95% half-width is 0.07 vs 21.1. ARIMA with lambda = 0: sd 0.035 vs 10.2. smooth's errorf returns (y - yfit)/yfit for E = "M" (read from source).
- Fix: In the Fitted branch, add `mutate(.residuals = .actual - .prediction)` after the rename, which protects every bridge. Also store `.residuals = .actual - .fitted` in the listed bridges. Add a test for an MAM ETS.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: D-statistics-methods-07, G-ets-prophet-03, G-ets-prophet-04, G-arima-xgboost-02, G-adam-seasonal-02a, G-adam-seasonal-02b

#### P0-6. One NA residual turns every interval for that model into NA, and the split method miscounts n
- Where: R/modeltime-forecast.R:606-607, 636-643
- Problem: conformal_default calls sd() without na.rm. conformal_split counts n with nrow(), which includes NAs, while sort() drops them, so q_ind can run past the end of the vector or pick the wrong rank. The errors are caught and turned into NA silently, while modeltime_accuracy (na_rm = TRUE) looks normal.
- Evidence: With 24 residuals plus 1 NA, every default interval is NA. The split method at 0.95 returns the largest residual, and with 2 NAs it returns NA.
- Fix: In both functions, `r <- data_2$.residuals; r <- r[is.finite(r)]; n <- length(r)`. Warn once, naming the model, when residuals were dropped or fewer than 2 remain.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-forecast-core-07, D-statistics-methods-02, D-user-needs-03

#### P0-7. Split conformal uses the n quantile instead of the (n+1) quantile and under-covers
- Where: R/modeltime-forecast.R:641-643
- Problem: The code uses `q_ind <- ceiling(conf_interval * n)`. The probably commit it cites and Lei et al. (2018) use ceiling(level * (n + 1)). Coverage is then ceil(level x n)/(n+1): 0.92 at n = 12 or 24, and 0.857 at n = 6, which conf_by_id often produces.
- Evidence: A simulation with the package's own function matches theory (n = 24: 0.913 vs 0.955 with the correction).
- Fix: `q_ind <- ceiling(conf_interval * (n + 1))`. When q_ind > n, warn that the calibration set is too small and return max(r) or NA (probably returns NA). Avoid Inf, which plots badly. Document the rule and add a NEWS entry. Do this together with P0-6.
- Effort: S
- Risk: medium (intervals visibly change when n < 19 at 95%)
- Status: Confirmed (medium)
- Source ids: G-forecast-core-02, G-packaging-docs-02, D-statistics-methods-01

#### P0-8. arima_boost with a Box-Cox lambda adds transformed-scale XGBoost corrections to original-scale values
- Where: R/parsnip-arima_boost.R:507-508, 548, 693-694, 734, 810-818
- Problem: forecast::Arima keeps residuals on the Box-Cox scale but back-transforms fitted values and the forecast mean. XGBoost learns corrections of about +/-0.1 log units, which are then added to values in the hundreds, so the boosting has almost no effect. The fork's lambda fix (e8542c4) made this reachable for arima_xgboost; auto_arima_xgboost always had it.
- Evidence: AirPassengers + 60*promo with lambda = 0: in-sample RMSE is 29.64 for ARIMA alone, 29.58 with the current code, and 19.85 when XGBoost is trained on response-scale residuals.
- Fix: In both fit impls, `arima_residuals <- as.numeric(outcome) - as.numeric(fit_arima$fitted)`. This is identical to today when lambda is NULL. Add a test with lambda = 0 and a strong regressor.
- Effort: S
- Risk: low
- Status: Confirmed (high)
- Source ids: G-arima-xgboost-01, D-statistics-methods-08

#### P0-9. naive, snaive and window models get all-NA calibration when recalibrated in-sample or after refit
- Where: R/parsnip-naive_reg.R:293-298, 434-439; R/parsnip-window_reg.R:378-383; R/modeltime-calibrate.R:320-333
- Problem: These bridges store `.fitted = NA`. The stored-residual branch then returns .type "Fitted" with all-NA predictions and residuals, and no warning, because the check only looks at .type. Intervals and accuracy become NA. yardstick aborts on the logical estimate, the error is swallowed, and the misleading intermittent-series alert fires. This hits calibrate(training) diagnostics and the refit-then-recalibrate flow.
- Evidence: The repo's calc_residuals with the real fit functions gives 0 of 12 non-NA residuals for all three models.
- Fix:
  - Store one-step in-sample fitted values in date order per id: naive uses lag 1, snaive uses lag period, and window applies window_function to the previous period when it returns a scalar.
  - Keep the 4-column bridge layout, because new_modeltime_bridge enforces it.
  - Warn when the stored branch yields only NA predictions.
  - Do not fall back to predict(), because these models ignore dates.
- Effort: M
- Risk: medium
- Status: Confirmed (medium)
- Source ids: G-calib-01, G-nwnt-01

#### P0-10. A model that fails to forecast disappears silently, and if it is model 1 the actual data disappears too
- Where: R/modeltime-forecast.R:315-331, 431-432, 470-496
- Problem: The safely() error is discarded. A failed model becomes one NA row, which the final filter drops. Only model 1 binds actual_data, so when it fails the ACTUAL rows vanish. Inside the nested functions, suppressMessages hides even purrr's message.
- Evidence: When model 1 fails, the output has 0 ACTUAL rows plus the warning "Unknown or uninitialised column: .key". When model 2 fails, it is missing with no message.
- Fix: Collect per-model errors and emit one rlang::warn naming each .model_id and message. Attach them as attr "error_tbl". Bind the actual rows independently of model 1. Check `.key` with names() instead of `$`. Optionally add `on_error = c("warn", "error", "quiet")`. Nested callers should copy error_tbl into their own logs (P1-21).
- Effort: M
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-forecast-core-05, D-user-needs-05

#### P0-11. Workflow forecasts can use a recipe re-prepped on the wrong data, and formula workflows with factor() or splines fail
- Where: R/modeltime-forecast.R:1220-1243 (get_workflow_mold); also used at R/modeltime-recursive.R:436, 597
- Problem: A zero-row forge probe validates the stored blueprint before using it. It fails for valid recipes:
  - recipes with steps that cannot bake zero rows: timetk step_ts_clean, step_ts_impute and step_smooth, and recipes step_window;
  - recipes where a column has two roles, because bind_cols renames it.

  On failure the code re-preps the recipe on preprocessor$template, which is the data given to recipe(), not the fit data. After refit, in nested fits, or when the template contains test rows, predictors are then scaled with the wrong statistics (leakage). For formula workflows, inline factor(), ns() and bs() fail on zero rows and the fallback calls mold(formula, NULL), so calibrate marks the model as failed and forecast drops it. The probe also adds one extra bake per call. Upstream modeltime always used the template fallback, so this is an incomplete fix rather than a regression.
- Evidence: stats::ts(numeric(0)) errors. The README-style term factor(format(date, "%m")) errors on zero rows. formula$template is NULL. hardhat issue #200 was fixed in 1.1.0.
- Fix: Require hardhat (>= 1.1.0) and return workflows::extract_mold(object) with no probe. If a safety net is wanted, forge the real new_data and re-mold only on error, only for recipe preprocessors, with rlang::warn(parent = e). Add tests:
  - step_ts_clean + step_normalize, refit on shifted data, expecting results equal to predict(refit_wflw);
  - an add_formula() workflow with factor(month);
  - an add_variables() workflow.
- Effort: S
- Risk: low
- Status: Confirmed (medium); the formula path was shown with a base R reproduction of the failing step plus dependency source.
- Source ids: G-forecast-core-01, C-workflow-mold-02, D-performance-04, D-statistics-methods-L3

#### P0-12. modeltime_residuals_test errors for more than 5000 residuals, fewer than 3, or any failed model
- Where: R/modeltime-residuals-tests.R:168
- Problem: The unguarded stats::shapiro.test call aborts the whole table, so every test for every model is lost. Long daily or panel in-sample residuals easily exceed 5000.
- Evidence: n = 6000 gives "sample size must be between 3 and 5000". A failed model (one all-NA row) gives the same error.
- Fix: Wrap each test in purrr::possibly(..., NA_real_) and use only finite residuals. For n > 5000, return NA with a message, or test a seeded subsample. Guard Box.test against n <= lag + fitdf.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-calib-04, D-statistics-methods-12, D-user-needs-17

#### P0-13. Every control_*() function rejects integer core counts
- Where: R/utils-control-par.R:496-498, 587-589
- Problem: inherits(4L, "numeric") is FALSE. parallel::detectCores() (suggested in the parallel vignette) and parallelly::availableCores() return integers, so they are rejected. The error always names control_refit(). NA logicals pass validation and fail later with a different error.
- Fix: Use `is.numeric(x) && length(x) == 1 && !is.na(x)`, pass `paste0(func, "()")` for the message, and reject NA verbose, allow_par and cores clearly.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-infra-01, D-parallel-state-09, G-infra-13

### P1 Fix soon (correctness or error handling in less common paths)

#### P1-1. allow_par = TRUE runs sequentially on a default install and never cleans up
- Where: R/utils-control-par.R:58-85, 184-206, 239-279. Callers: R/modeltime-refit.R:219, R/modeltime-fit-workflowset.R:153, R/nested-modeltime_fit.R:109, R/nested-modeltime_refit.R:53, R/nested-modeltime-forecast.R:274
- Problem:
  - Setup takes the future branch whenever future is installed, which is always (via timetk -> rsample -> furrr and tsfeatures).
  - It calls plan(multisession), which starts the workers, but registers a foreach backend only if doFuture is installed. doFuture is in Suggests and is not pulled in by tidymodels or tune.
  - get_operator() then returns %do%, so all work runs in the main process while N workers sit idle.
  - Nothing is torn down afterwards, and the user's previous future plan is overwritten.
  - No function uses on.exit, so the doParallel fallback leaks its cluster on error.
  - parallel_start(.method = "future") has the same gap.
  - The vignette promises that internal setup will "shutdown".
- Evidence: With future 1.76.0 and no doFuture, every loop iteration ran in the main process's pid. Worker processes went from 1 to 3 after setup and stayed at 3 after finish. A user plan with 3 workers became 2 workers.
- Fix: Take the future branch only when doFuture is also installed (or move doFuture to Imports); otherwise use doParallel. Save `old_plan <- future::plan(...)` and `old_dopar <- doFuture::registerDoFuture()`, and restore both in a teardown registered with `on.exit(teardown(), add = TRUE)` right after setup. Stop clusters created internally. Keep only backends started with parallel_start() alive.
- Effort: M
- Risk: medium
- Status: Confirmed (high)
- Source ids: D-parallel-state-01, D-parallel-state-02, G-infra-02, G-rtr-10, G-nested-12, G-packaging-docs-06, D-user-needs-06

#### P1-2. Tuning trees or sample_size fails for arima_boost and prophet_boost
- Where: R/parsnip-arima_boost_data.R:95, 129-136, 273, 307-314; R/parsnip-prophet_boost_data.R:141-148, 181-188
- Problem:
  - (a) trees is registered with has_submodel = TRUE, but there is no multi_predict method. tune 2.x calls parsnip::multi_predict when a grid has two or more trees values that share the other parameters (tuning trees alone, or a regular grid), and those configurations fail.
  - (b) sample_size maps to dials::sample_size(), an integer count finalized to 10% to 50% of the rows. xgboost subsample must be a proportion in [0, 1], so every candidate aborts in parsnip::xgb_train.
- Evidence: tune's schedule.R and grid_helpers.R route to multi_predict, and parsnip's multi_predict.default aborts. The finalized sample_size range is 12 to 60, which gives "subsample should be on [0, 1]". parsnip's own xgboost engine uses sample_prop with range c(0.5, 1). The tests tune only min_n.
- Fix: Set has_submodel = FALSE for trees in both models. Map sample_size to `list(pkg = "dials", fun = "sample_prop", range = c(0.5, 1))` and document it as a proportion. Add tune tests for both parameters.
- Effort: S
- Risk: low
- Status: Confirmed (medium); the trees failure was verified from tune and parsnip source, not run end to end.
- Source ids: G-arima-xgboost-03, C-prophet-boost-submodel-03, D-ecosystem-drift-02

#### P1-3. arima_reg without set_engine fits a mean-only model
- Where: R/parsnip-arima_reg_data.R:17, 132; docs at R/parsnip-arima_reg.R:30; translate at 302-305
- Problem: The "arima" engine is registered first, so fit() without an engine uses it. With all orders NULL that is ARIMA(0,0,0) with a non-zero mean, which gives a flat forecast. The docs and translate() both say auto_arima is the default. The only signal is parsnip's warning "Engine set to arima".
- Fix: Register auto_arima first, add a test, and add a NEWS entry. adam_reg has the same documentation problem (P4-10).
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-arima-xgboost-04

#### P1-4. The theta engine never models seasonality
- Where: R/parsnip-exp_smoothing.R:837; registration in R/parsnip-exp_smoothing_data.R:197-247; doc table at R/parsnip-exp_smoothing.R:51-52
- Problem: thetaf receives a plain numeric vector (frequency 1), so seasonal adjustment never runs. The doc table claims seasonal_period maps to ts(frequency) for theta and croston.
- Evidence: AirPassengers 24-step MAE is 99.7 now vs 63.2 with ts(frequency = 12).
- Fix: Parse the period, call `thetaf(ts(outcome, frequency = period))`, register seasonal_period for theta, and store `.residuals = .actual - .fitted` (forecast 9 returns seasonally adjusted SES residuals). Set croston's entry in the doc table to NA. Add a NEWS entry.
- Effort: S
- Risk: medium (forecasts change)
- Status: Confirmed (medium)
- Source ids: G-ets-prophet-07

#### P1-5. All-constant regressors produce a 0-column xreg matrix that crashes ARIMA, auto.arima and stlm
- Where: R/dev-xregs.R:140-160, 240-257. The `!is.null()` checks are in R/parsnip-arima_reg.R:355, 439, 519; R/parsnip-seasonal_reg.R:573, 658; R/parsnip-arima_boost.R:511, 697, 811; R/parsnip-adam.R:527, 725; R/parsnip-exp_smoothing.R:636
- Problem: When every regressor is constant in the training window (sparse event dummies are common in nested fits), step_zv removes them all. juice_xreg_recipe then returns a non-NULL n x 0 matrix, and the bridges fail with "xreg should be a numeric matrix". Separately, the catch-all tryCatch hides unrelated prep errors behind a message that blames zero variance.
- Evidence: A 60 x 0 logical matrix fails in Arima, auto.arima and stlm(arima); nnetar works. The test for this case is commented out (tests/testthat/test-developer-tools-xregs.R:5-22).
- Fix: After prep, and inside juice_xreg_recipe and bake_xreg_recipe, return NULL with the existing warning when ncol == 0. Add conditionMessage(e) to the catch-all warning. Re-enable the test.
- Effort: S
- Risk: low
- Status: Confirmed (medium); recipes behavior verified from source.
- Source ids: G-infra-06, G-arima-xgboost-08, G-adam-seasonal-09

#### P1-6. Workflow "actuals" come from the recipe-processed outcome
- Where: R/modeltime-forecast.R:1079-1083, 1139-1157
- Problem: The actual rows are taken from forge(..., outcomes = TRUE)$outcomes. Any non-skipped step on the outcome (step_ts_clean defaults to skip = FALSE; also imputation and smoothing steps) cleans the test actuals. .actual, the residuals, accuracy, the conformal intervals and the ACTUAL plot line all use the cleaned values, so accuracy looks better than it is. Using processed actuals is intended for invertible transforms such as step_log, so simply switching to raw actuals would break those.
- Fix: Detect non-invertible outcome steps in the prepped recipe and warn once in calibrate and forecast, recommending skip = TRUE. Optionally add a raw-actuals option. Document the behavior.
- Effort: M
- Risk: medium
- Status: Confirmed (medium)
- Source ids: G-forecast-core-11

#### P1-7. update_modeltime_model keeps the replaced model's calibration
- Where: R/helpers-modeltime_table.R:226-241
- Problem: It swaps .model and .model_desc but leaves .type and .calibration_data unchanged. The new model's accuracy row and intervals then come from the old model's residuals.
- Evidence: After updating model 2, its calibration still holds the replaced GLMNET model's residuals.
- Fix: When calibration columns exist, set .type = NA and .calibration_data = list(NA) for that row and message the user to recalibrate. Use index assignment instead of ifelse(). Add a test on a calibrated table.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-rtr-01

#### P1-8. Refitting a recursive panel model sizes the new history with the median tail length
- Where: R/modeltime-refit.R:415-424, 445-454
- Problem: Predict uses the maximum per-id tail length, but refit uses the median. With uneven tails, a .5 median makes slice_tail abort (the model becomes NULL). A smaller whole median cuts the long series short, so their lags are NA and forecasts are NA after refit.
- Evidence: With tails A = 6, B = 2, C = 2, A's predictions after refit are 27 NA NA NA. With A = 4, B = 3: "n must be a round number".
- Fix: Use `n <- as.integer(max(table(train_tail[[id]])))` in both branches.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-rtr-02

#### P1-9. Recursive predict with type = "pred_int" returns lower bounds as .pred (panel) or crashes (single series)
- Where: R/modeltime-recursive.R:329, 347, 393, 498-502
- Problem: The fork now passes type and opts through. In the panel path, ret[[1]] (the lower bound) becomes .pred and the recursion continues on it, so the whole path drifts downward. The single-series path fails with a recycling error.
- Evidence: With a mocked predict, the panel output equals the lower bounds; the single-series path errors with "Can't recycle input of size 2 to size 1".
- Fix: Accept only type NULL or "numeric" and abort otherwise. Take ret$.pred explicitly. Add a test.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: C-recursive-type-01

#### P1-10. Panel snaive and window forecasts depend on the row order of new_data within each id
- Where: R/utils-make_grouped_predictions.R:15-48 (called from R/parsnip-naive_reg.R:493 and R/parsnip-window_reg.R:436); ungrouped paths at R/parsnip-naive_reg.R:490 and R/parsnip-window_reg.R:434
- Problem: The stored last-season values are assigned with rep_len in the order of new_data rows, never sorted by date, so descending or shuffled rows reverse the seasonal pattern. Plain naive and scalar window functions are not affected.
- Evidence: Descending dates give Jan = 40, Apr = 30, Jul = 20, Oct = 10 instead of 10, 20, 30, 40.
- Fix: Order each id's rows by idx_col before assigning, then restore the original order by .row_id. Apply the same to the ungrouped path. Add a test with arrange(desc(date)). Implement together with the vectorized version in P2-6.
- Effort: S
- Risk: low
- Status: Confirmed (low to medium; G-tests-10 rated medium)
- Source ids: G-tests-10, G-forecast-core-06, G-nwnt-06, D-statistics-methods-13

#### P1-11. The auto_adam engine does almost no automatic selection
- Where: R/parsnip-adam.R:600-602, 628-630
- Problem: The engine always sends ARIMA orders of 0 with select = FALSE and distribution "default", taking only distribution[1]. auto.adam therefore fits a single model, which is close to what the adam engine fits. A user-supplied distribution vector is truncated to its first element, and non-zero orders are fitted as fixed orders even though the docs call them maximums.
- Fix: Use NULL defaults. Add orders only when the user sets them, with select = TRUE by default for this engine. Pass the full distribution vector, or omit it so smooth's own defaults apply. Update the docs.
- Effort: S
- Risk: medium (results change)
- Status: Confirmed (medium; from smooth source)
- Source ids: G-adam-seasonal-03

#### P1-12. smooth_es engine arguments: passing model errors, and smoothing parameters are assigned by position
- Where: R/parsnip-exp_smoothing.R:561, 625-649
- Problem:
  - (a) `set_engine("smooth_es", model = "MAdM")` always errors with "matched by multiple actual arguments", because model is removed only from a local copy of the dots while `...` is still forwarded. persistence and phi behave the same way.
  - (b) Persistence is built as `c(alpha, beta, gamma)`, so NULLs shift the positions. On a fixed model, a value for a missing component lands on another one (ANN with beta sets alpha). Partial specifications are discarded with a smooth warning, and with "auto" components every value is discarded.
- Fix: Build the call from the cleaned args with `do.call(smooth::es, c(list(outcome), args))`. Use `persistence <- purrr::compact(list(level = alpha, trend = beta, seasonal = gamma))`, or NULL when empty. Warn when smoothing parameters are set while any component is "auto". Add tests.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-ets-prophet-05, D-ecosystem-drift-03, G-ets-prophet-06, D-ecosystem-drift-08

#### P1-13. The tuning registry points to dials functions that do not exist
- Where: R/parsnip-adam_data.R:115-122, 324-331; R/parsnip-prophet_reg_data.R:112-128; R/parsnip-prophet_boost_data.R:113-129; R/parsnip-naive_reg_data.R:26, 95; R/parsnip-window_reg_data.R:26
- Problem: The registry references modeltime::outliers_ci, logistic_cap, logistic_floor and id, none of which exist. Any spec that tunes one of them aborts in extract_parameter_set_dials, and therefore in tune_grid, with "Error when calling outliers_ci()".
- Fix: Export dials constructors for outliers_ci (range c(0.9, 0.999)) and for logistic_cap and logistic_floor (unknown() range). Document id as not tunable.
- Effort: S
- Risk: low
- Status: Confirmed (medium; from parsnip source)
- Source ids: G-adam-seasonal-04, G-ets-prophet-11, G-nwnt-09

#### P1-14. Long-horizon refit fallbacks drop the user's engine arguments (croston, theta, thief)
- Where: R/parsnip-exp_smoothing.R:746, 803-814, 837, 893-904; R/parsnip-temporal_hierarchy.R:242, 259, 319, 355-369
- Problem: croston and theta are fit with h = n and thief with h = 2m. For longer horizons forecast.forecast errors, and a catch-all handler refits without the stored extras$others. croston's type (for example "sba"), thetaf's lambda and biasadj, and thief's aggregatelist are lost, so forecasts beyond the cutoff come from a different model than the one that was calibrated. Other errors are swallowed too.
- Evidence: With a stub thief, h = 24 uses aggregatelist c(1, 3, 12) and h = 25 refits with NULL. SBA and plain Croston differ by 5% at alpha = 0.1.
- Fix: Check `h > length(model$mean)` explicitly instead of using tryCatch, refit with `rlang::exec(..., !!!others)`, and let other errors propagate. With forecast >= 9, store croston_model() and theta_model() objects instead. Add tests.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-ets-prophet-08, G-nwnt-02, D-statistics-methods-16

#### P1-15. Default MASE is scaled by the test window's own lag-1 naive error and is meaningless on pooled panels
- Where: R/yardstick-metric-sets.R:75-83, 92-101; R/utils-calc-accuracy.R:26-31
- Problem: yardstick::mase is used with m = 1 and no mae_train, so it is scaled by an out-of-sample, non-seasonal naive, not the Hyndman-Koehler definition. It aborts when the test length is <= m. With panel calibration and acc_by_id = FALSE, the lag runs across different series and the value depends on row order. Ranking models within one calibration set is not affected.
- Evidence: Three series at levels 100, 1000 and 5000: pooled MASE is 0.0007 when sorted by date and 0.016 when sorted by id, while per-id values are about 0.9. MAE is unchanged.
- Fix: Document the denominator. Warn when the calibration data has an id or duplicate timestamps and acc_by_id = FALSE. Recommend `metric_tweak(mase, m = period)`. Offer in-sample seasonal scaling only as an opt-in.
- Effort: M
- Risk: medium
- Status: Confirmed (medium)
- Source ids: D-statistics-methods-10, D-user-needs-04, G-calib-14

#### P1-16. Interval assumptions: constant width across the horizon, a false "conservative" claim, and conformal_default is not conformal
- Where: R/modeltime-forecast.R:24-26, 136-140, 601-613
- Problem: Every horizon gets the same width, computed from single-origin residuals. The docs say intervals become conservative after refit, which is false for trending series. conformal_default is a symmetric normal band with RMSE width, while @param says "All CIs are Conformal Predictions".
- Evidence: Random walk with a 12-point holdout and nominal 0.95: coverage is 0.98 at h = 1, 0.74 at h = 12 and 0.52 at h = 36. With biased residuals every miss falls on one side.
- Fix: Rewrite the docs to state the assumptions (exchangeable residuals, horizon no longer than the calibration window), drop "conservative", and describe conformal_default as a normal approximation. Show a message when the per-id horizon exceeds the calibration length. The long-term fix is P3-10.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: D-statistics-methods-06, D-statistics-methods-05

#### P1-17. Univariate bridges ignore new_data dates and match forecasts to rows by position
- Where: R/parsnip-arima_reg.R:511-526; R/parsnip-arima_boost.R:798-818; R/parsnip-adam.R:521, 719; R/parsnip-seasonal_reg.R:371, 508, 650; binding at R/modeltime-forecast.R:733-762
- Problem: These bridges forecast nrow(new_data) steps from the end of training, and the predictions are bound to new_data's timestamps by position. A calibration window with a gap, a partial overlap with training, or unsorted rows is misaligned silently. idx_train is computed and never used.
- Evidence: Fit through 1958-12 and calibrate on 1960: prediction 1 is the 1959-01 forecast. MAE is 90.8 vs 66.5 with correct dating.
- Fix: Add one central check for bridge models. Split partial overlaps into stored-fitted and forecast parts, and warn (do not abort, because rsample lags create overlaps) on gaps or unsorted indexes.
- Effort: M
- Risk: medium
- Status: Confirmed (medium)
- Source ids: G-adam-seasonal-12, G-arima-xgboost-06

#### P1-18. control_*(allow_par = TRUE) attaches about 10 packages to the user's session
- Where: R/utils-control-par.R:500-512, 607-633
- Problem: load_namespace calls attachNamespace for modeltime, parsnip, workflows, dplyr, lubridate, timetk, rsample, recipes and yardstick, with no conflict message, and attach failures are swallowed. stats::filter, stats::lag and MASS::select get masked, so lag() on a ts object then errors. The workers already receive these packages through foreach .packages.
- Fix: Remove the attach and only check installation with requireNamespace(). Pass .packages only when the operator is %dopar% (foreach's %do% runs library() on them). Drop base and default packages from the list.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: D-parallel-state-04, G-infra-04, G-packaging-docs-05

#### P1-19. .onLoad sets OMP_THREAD_LIMIT=1 for every session and every child process
- Where: R/zzz.R:16-17
- Problem: The setting is unconditional and overwrites any value the user set. It is inherited by PSOCK, multisession, callr and system() children. data.table loaded afterwards uses 1 thread, and on platforms where OpenMP loads lazily the main process is capped as well.
- Evidence: A worker sees "1", and data.table's thread count drops from 2 to 1.
- Fix: Remove it from .onLoad. Set it in the test setup and in examples with withr::local_envvar, or pass nthread = 1 there. If it must stay, set it only when unset and `_R_CHECK_LIMIT_CORES_` is set.
- Effort: S
- Risk: low to medium (examples may hit CRAN's CPU-time NOTE)
- Status: Confirmed (medium)
- Source ids: D-parallel-state-07, G-infra-05, G-packaging-docs-11, D-ecosystem-drift-10

#### P1-20. Parallel results cannot be reproduced and never match sequential runs
- Where: R/utils-control-par.R:265-279; R/modeltime-refit.R:251; R/modeltime-fit-workflowset.R:173; the nested foreach calls
- Problem: %dorng% is used only when doRNG (Suggests) is installed. `.options.future = list(seed = TRUE)` is ignored by doFuture's %dopar% adapter, which hard-codes seed = FALSE and emits "UNRELIABLE VALUE" warnings. The nested functions pass no seed at all. Even with doRNG, the L'Ecuyer streams differ from the sequential path.
- Fix: Draw one seed per task in the main process and evaluate each task inside a seed scope (withr::with_seed, or save and restore .Random.seed) in both paths. Then drop the doRNG dependency and the ineffective option.
- Effort: M
- Risk: medium
- Status: Confirmed (medium; doFuture and doRNG were read from source because they could not be installed)
- Source ids: D-parallel-state-03, G-infra-14

#### P1-21. Nested fit and refit never log forecast or calibration failures
- Where: R/nested-modeltime_fit.R:211-221, 258-271, 457-467, 510-525; R/nested-modeltime_refit.R:163-177, 370-386
- Problem: The tryCatch handlers for the test and future forecasts are empty and sit inside suppressMessages/suppressWarnings. Calibration errors are never logged, and the handler's `ret <- ret0` is dead code. An id or model can be missing from extract_nested_future_forecast with no error-report row and no warning.
- Fix: Log id, .model_id, a stage ("calibration", "test_forecast" or "future_forecast") and conditionMessage(e) to the error table; in the parallel paths, return these rows from the foreach body. Log models missing from the forecast output, warn when any stage failed, and remove the dead assignment. This pairs with the error_tbl from P0-10.
- Effort: M
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-nested-03, G-nested-16

#### P1-22. modeltime_nested_forecast ignores the logged interval settings and cannot re-forecast models with regressors
- Where: R/nested-modeltime-forecast.R:52-55, 68-78, 181, 334
- Problem: The defaults are hard-coded to 0.95 and "conformal_default", while nested refit reads the logged values. With h = NULL it returns the logged forecast and ignores new interval arguments. `new_data = f` is commented out, so .future_data is never used and models with regressors silently drop out (through P0-10).
- Fix: Use `if (missing(conf_interval)) conf_interval <- attr(object, "conf_interval") %||% 0.95`, and the same for conf_method; this keeps an explicit NULL meaning "no intervals". When h is NULL and the interval arguments differ from the logged ones, recompute with .future_data as new_data. Warn when arguments are ignored.
- Effort: M
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-nested-04, D-user-needs-11

#### P1-23. The nested error report stores useless error text
- Where: R/nested-modeltime-forecast.R:188-195, 244, 343; the `pluck("error", 1)` calls in nested fit and refit
- Problem: The sequential path stores "<error/rlang_error>" (the first line of capture.output). The parallel path stores the whole printed condition, backtrace included. Fit and refit keep only the cli headline.
- Fix: Use cli::ansi_strip(conditionMessage(e)) everywhere, and conditionMessage(fit_list$error) in fit and refit.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: D-user-needs-07, G-nested-05

#### P1-24. No warning when a refit table is recalibrated on data used in the refit
- Where: R/modeltime-calibrate.R:309-355; R/modeltime-refit.R:123-141, 166, 284
- Problem: Recalibrating after refit gives in-sample residuals with no warning. Modeltime engines label them "Fitted", and parsnip or workflow models label them "Test" even though they were trained on those rows. Accuracy after refit also shows the new "UPDATE:" description next to the pre-refit errors.
- Fix: Have modeltime_refit set an attribute (refit flag and refit index range). modeltime_calibrate warns when that range overlaps new_data; modeltime_accuracy and modeltime_residuals show a one-time note when the calibration predates the refit. Documentation goes in P4-7.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: D-statistics-methods-L5, G-calib-15

#### P1-25. Recursive models assume sorted data that continues right after the stored tail
- Where: R/modeltime-recursive.R:402-421, 533-558; R/modeltime-refit.R:364-365, 384-385, 420-424, 450-454
- Problem: Predict never checks that new_data starts right after train_tail. Refit takes the new tail by row position, so data sorted descending stores the oldest rows as history.
- Evidence: Series y_t = t with model y = lag_2 + 2: recalibrating after refit gives 21 32 23 34 25 against actuals 21..25. A refit on descending data forecasts 31 5 33 7 35.
- Fix: Sort by the time index before taking the tail. Warn per id when new_data overlaps or leaves a gap after train_tail. Document the requirement.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-rtr-03, G-rtr-04

#### P1-26. Recursive calibration leaks test actuals when chunk_size is larger than the smallest lag
- Where: R/modeltime-recursive.R:381-421, 503-535
- Problem: Calibration reads the actual values of rows that have not been predicted yet, while a real forecast sees NA there. The model_fit and workflow paths therefore disagree.
- Fix: Set y to NA for rows outside the first chunk before building the window (single and panel). Warn when predictions after chunk 1 are NA. The precomputed lags in chunk 1 still leak, so document that chunk_size must not exceed the smallest lag.
- Effort: S
- Risk: medium
- Status: Confirmed (low)
- Source ids: G-rtr-05, D-statistics-methods-14

#### P1-27. Recursive predict fails on integer outcome columns, zero-row new_data and all-new panels
- Where: R/modeltime-recursive.R:373-418, 537-552
- Problem: Single-series predict fails when the outcome column is integer, because tibble's `[<-` refuses to put doubles into it (the panel path upcasts). Zero-row new_data and panels whose ids have no train_tail fail with cryptic errors.
- Fix: Coerce y to double in new_data and train_tail. Return an empty prediction for zero rows. Abort with a clear message when train_tail has no rows for the ids in new_data.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: D-performance-10, G-rtr-13

#### P1-28. h extends the old calibration window after refit, and h silently overrides new_data
- Where: R/modeltime-forecast.R:241-271, 707-727, 939-959; docs at 85-98
- Problem: h always extends .calibration_data, which refit keeps, even when actual_data or the refit data go further. After refitting on newer data, the forecast therefore overlaps observed data. Supplying both new_data and h silently discards new_data and its regressors.
- Fix: Abort when both are supplied. Show a message when actual_data ends after the calibration data. Reword the docs.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-forecast-core-09, G-rtr-11, G-forecast-core-08

#### P1-29. The stored-residual branch attaches panel ids by row position
- Where: R/modeltime-calibrate.R:324-330
- Problem: Stored rows are filtered by date only and the id column is pasted on by position. Date-ordered test data combined with id-ordered refit data gives the wrong ids. A subset of ids errors, and without id the calibration returns other series' rows.
- Fix: Skip the stored branch when the stored index has duplicated timestamps (panel data) and use the predict path instead.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-calib-03

#### P1-30. Residual tests and ACF plots pool all series, and Durbin-Watson is uncentered
- Where: R/modeltime-residuals-tests.R:104-108, 163-172, 191-195; R/modeltime-residuals-plot.R:119, 133
- Problem: Tests and plots group only by model, so series are concatenated or interleaved, and the default lag is 1. Durbin-Watson is computed on uncentered residuals, so forecast bias reads as autocorrelation. @return calls DW a p-value.
- Evidence: Two white-noise series offset by +/-3: pooled Ljung-Box p is 1.8e-15, per-id p values are 0.83 and 0.37. Residuals with mean 2: DW is 0.35 raw vs 1.85 centered.
- Fix: When an id is present, group by (.model_id, id) and order by .index (or add a by_id argument), otherwise warn. Center the residuals before DW and document DW as a statistic.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-calib-09, D-statistics-methods-11, D-user-needs-17, G-calib-08

#### P1-31. modeltime_nested_select_best ignores metric direction
- Where: R/nested-modeltime_select_best.R:31, 55-59
- Problem: minimize = TRUE is the default for every metric, so metric = "rsq" selects the worst model. ifelse() over closures also breaks when minimize is NA or a vector.
- Fix: Default minimize to NULL and take the direction attribute from attr(object, "metric_set"). Warn when an explicit value contradicts it. Validate with rlang::is_bool and use if/else.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-nested-11, D-statistics-methods-15, D-user-needs-10

#### P1-32. Nested forecast logs gain junk all-NA rows and duplicated ACTUAL rows
- Where: R/nested-modeltime_select_best.R:140, 161-170, 182-191; tests/testthat/test-nested-modeltime.R:155-161
- Problem: right_join with the default na_matches = "na" appends an all-NA row for ids with no forecasts and duplicates ACTUAL rows for ids whose best model is NA. The test hard-codes 313 rows, which is 312 plus the junk row.
- Fix: Filter the best table to non-NA .model_id before every join. Change the test to 312 and assert there are no NA .model_desc rows. Do this together with P0-1.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-nested-02, G-tests-03

#### P1-33. Nested data prep accepts series that are too short and a mismatched future length without warning
- Where: R/nested-modeltime_data_prep.R:150-160, 191-193, 279-284
- Problem: A series shorter than .length_test gets an empty training split and fails later. nest_timeseries takes the last .length_future rows by position, so a value different from the one used in extend_timeseries silently moves the latest actuals into .future_data. Its warning fires only when there are zero future rows. Ids with too few rows are dropped by a join.
- Fix: Abort in make_ts_splits when nrow <= .length_test or the training split has fewer than 2 rows; the existing tryCatch then names the id. Warn when the future rows have non-missing targets, or when an id ends up with no actual rows.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-nested-09, D-user-needs-08

#### P1-34. Accuracy and residual entry points hide failures and drop arguments
- Where: R/modeltime-accuracy.R:114, 118, 142-160; R/modeltime-residuals.R:86; R/modeltime-residuals-tests.R:149
- Problem:
  - Models whose metrics fail get NA silently and trigger the wrong "intermittent series" MAPE alert.
  - The single-observation MASE warning path errors when model 1's calibration is NA.
  - modeltime_accuracy does not pass quiet to calibrate, and modeltime_residuals ignores its documented quiet argument.
- Fix: Collect the safely() errors and warn with the model ids. Raise the MAPE alert only when MAPE is Inf, or NA while the other metrics are finite. Compute n_forecast with map_int() and check it with isTRUE(). Forward quiet and `...`.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-calib-10, G-calib-11, G-calib-13

#### P1-35. modeltime_forecast and modeltime_calibrate validate input poorly and hide error causes
- Where: R/modeltime-forecast.R:226-277, 709-721, 765-770, 941-953, 978-983; R/modeltime-calibrate.R:105-113
- Problem:
  - conf_interval = 95 gives NaN or NA intervals; the split method says nothing.
  - A vector conf_method errors with "condition has length > 1".
  - Errors flatten the parent error into text, and future_frame errors are replaced by a generic message.
  - The "id not found" error itself fails because of an unbalanced cli brace.
  - A tryCatch around id is dead code.
- Fix: Require conf_interval to be a single finite value in (0, 1), and suggest dividing by 100 when 1 < x <= 100. Use rlang::arg_match for conf_method and `cli_abort(c(...), parent = e)`. Use `{.val {names(new_data)}}` in the id message and check that id is a single string. Handling of `...` is in P3-1.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-forecast-core-19, D-user-needs-13, G-calib-05, D-user-needs-14

#### P1-36. table_modeltime_accuracy(.round_digits = NULL) crashes
- Where: R/modeltime-accuracy-table.R:113, 119
- Problem: The code tests `is.null(round)`, which checks the base function, so the documented NULL option errors. The error message also has the typo ".model_Desc".
- Fix: Use `if (!is.null(.round_digits))` and fix the typo.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-calib-06, G-packaging-docs-03, D-user-needs-19

#### P1-37. Plot bugs: ribbon drawn on top, NA rows relabeled as errors, .legend_show ignored
- Where: R/modeltime-forecast-plot.R:201-246, 268-271; R/modeltime-residuals-plot.R:12, 65
- Problem: A hard-coded swap of layers 1 and 2 leaves the ribbon on top when .smooth or intercept layers are added. Individual NA rows are relabeled "(ERROR) <model>", which splits series and turns NA actuals into a forecast series. plot_modeltime_residuals ignores .legend_show.
- Fix: Move the last layer to the front: `c(g$layers[n], g$layers[-n])`. Flag a model as failed only when all its values are NA, and drop NA ACTUAL rows. Pass .legend_show through.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-forecast-core-12, G-forecast-core-13, C-residuals-plot-legend-06

#### P1-38. Formula lookup helpers fail for glm and gam fits and return a bogus formula
- Where: R/utils-parsnip-helpers.R:69-99, 148
- Problem: find_formula requires exactly one formula element, so glm and gam fits return a NULL left-hand side and actual_data is not transformed for log(value) ~ ... (with a warning). The second-level search uses the wrong object path and `$` partial matching, returns an empty bogus formula, and errors when there is no formula at all.
- Fix: Use one shared helper: accept one or more matches, prefer "formula" then "terms", use exact lookup, and return NULL when there is no left-hand side.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-infra-07, G-infra-09

#### P1-39. Each refit of a recursive workflow adds another class and garbles the description
- Where: R/modeltime-recursive.R:266-267, 278-279; R/dev-model_descriptions.R:156-191
- Problem: Every refit prepends another "recursive" class. The description strips classes by position, so the second refit shows "UPDATE: RECURSIVE RECURSIVE LM" and the user's label is lost. indicate_training is ignored.
- Fix: Use setdiff() on the class vector when setting and when stripping, and forward indicate_training.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-rtr-08, G-infra-12

#### P1-40. Forecast edge cases: duplicate ids, positional keep_data, dummy outcome, uncalibrated conf_by_id, tailor
- Where: R/modeltime-forecast.R:296, 301-366, 529-540, 886-893, 968-976, 1031, 1057-1064, 1180-1189
- Problem:
  - (a) Duplicate .model_id values (for example from bind_rows of calibrated tables) duplicate rows and mix residuals across models.
  - (b) keep_data binds new_data by position, which fails or misaligns with recipes that drop or reorder rows.
  - (c) The placeholder outcome value 1000 silently feeds outcome-derived predictors such as step_lag(value).
  - (d) conf_by_id = TRUE on an uncalibrated table forces keep_data and prints "LOCAL CONFIDENCE" with no intervals.
  - (e) tailor postprocessors are bypassed.
- Fix: Abort on duplicated .model_id. Carry a row id through forge. Detect outcome-derived predictors by forging with two placeholder values, or document the limitation. Force keep_data only when intervals are computed. Abort for postprocessed workflows.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-forecast-core-14, G-forecast-core-15, G-forecast-core-23, C-forecast-uncalibrated-confbyid-05, G-forecast-core-10

#### P1-41. parallel_start and parallel loop failures
- Where: R/utils-control-par.R:22, 49, 99-148, 530-533; R/modeltime-refit.R:274-280
- Problem:
  - parallel_start loads .packages on the workers before setting their library paths, and on failure leaves a registered cluster that parallel_stop() does not track.
  - spark with .packages or .export_vars calls spark_apply on a function, so it always errors.
  - cores above the CPU count now aborts in parallelly when the load exceeds 300%.
  - Parallel refit reports errors by list position instead of .model_id.
  - The default "parallel" backend is ignored by tune 2.x.
- Fix: Set the library paths right after makeCluster, record the cluster immediately, and use tryCatch with stopCluster plus registerDoSEQ. Drop the spark_apply block and warn instead. Clamp cores to availableCores() with a warning. Name errors by .model_id. In the "parallel" method also set future::plan(cluster) and document the tune 2.x behavior.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: D-parallel-state-05, G-infra-03, D-parallel-state-08, G-infra-08, G-packaging-docs-07, D-parallel-state-06, G-rtr-06, D-user-needs-20, D-ecosystem-drift-09

#### P1-42. Prophet engines drop Stan arguments and accept a logistic floor without a cap
- Where: R/parsnip-prophet_reg.R:380-384, 408-420, 444; R/parsnip-prophet_boost.R:483-487
- Problem: chains, seed, iter and algorithm never reach Stan, because prophet() is called without df and fit.prophet() is called without the dots. The logistic guard accepts a floor alone, but prophet requires a cap.
- Fix: Split the dots by prophet()'s formals and pass the rest to fit.prophet(). Give prophet_boost a dedicated engine argument for these. Require logistic_cap.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-ets-prophet-09, G-ets-prophet-10

#### P1-43. ETS smoothing-parameter ranges produce failing tuning candidates
- Where: R/dials-ets_params.R:105-140
- Problem: The ranges are [0, 1] inclusive. forecast::ets rejects 0 and 1, and also beta > alpha and gamma > 1 - alpha.
- Fix: Use a range such as c(0.001, 0.999); the inclusive flags do not help. Document the constraints.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-ets-prophet-12

#### P1-44. NAIVE and SNAIVE mishandle trailing NAs and short series
- Where: R/parsnip-naive_reg.R:270-279, 410-421, 488-494
- Problem: The last value or season is taken by row, NAs included, so a trailing NA gives NA forecasts. A series shorter than one season, or one with rows dropped by the formula interface's na.omit, repeats an n-length cycle that is out of phase.
- Fix: Build SNAIVE from date-based seasonal positions using the last non-NA value at each position, and NAIVE from the last non-NA value per id. Warn when values are skipped.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-nwnt-05, G-nwnt-14

#### P1-45. arima_boost crashes when the outcome has gaps
- Where: R/parsnip-arima_boost.R:507-527, 693-713
- Problem: NA ARIMA residuals are passed to xgboost as labels, and xgboost rejects them. Plain ARIMA handles the same data.
- Fix: Train XGBoost only on finite residuals. Combine with P0-8.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-arima-xgboost-07

#### P1-46. Argument validation gaps in helpers and engines
- Where: R/helpers-modeltime_table.R:138-142, 233-239, 278-281, 325-329; R/modeltime-fit-workflowset.R:280-290; R/parsnip-seasonal_reg.R:288, 413, 550; R/parsnip-window_reg.R:322; R/nested-modeltime-forecast.R:58-61; R/nested-modeltime_fit.R:61-66; R/utils-is_modeltime.R:51; R/utils-checks-validations.R:124; R/dev-constructor.R:48
- Problem:
  - update and pluck helpers silently do nothing, or recycle, on a missing or vector .model_id.
  - add_modeltime_model(location = "Bottom") puts the model on top.
  - create_model_grid fails for pkg::fn and for local functions.
  - The seasonal_reg period guard runs before parsing, so "auto" resolving to 1 passes and tbats fits a non-seasonal model.
  - window_size = NA gives a cryptic error.
  - Nested checks use `!=` on a NULL attribute and `class()[1] == "list"`.
  - is_calibrated needs both columns, so dropping .type breaks recalibration.
  - The overlapping-date check uses model 1's calibration, so one failed model blocks forecasting with h.
  - new_modeltime_bridge accepts an unnamed models list.
- Fix: Validate a single existing id and use index assignment; use rlang::arg_match for location; use match.fun in create_model_grid; parse the period before validating; validate window_size; use inherits() and identical(); always drop calibration columns with any_of(); use the first calibration element that is a data frame; check names(models).
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-rtr-15, G-rtr-09, G-adam-seasonal-06, G-nwnt-10, G-nested-20, G-infra-17, G-infra-19, G-infra-23

#### P1-47. Columns are selected by position where the structure can vary
- Where: R/modeltime-residuals.R:95; R/modeltime-accuracy.R:155; R/nested-modeltime_fit.R:118-124, 358-361; R/nested-modeltime_data_prep.R:222; R/nested-modeltime_extractors.R:114; R/modeltime-fit-workflowset.R:69, 104-106, 177-179
- Problem: modeltime_residuals renames column 4 to .index, which breaks with modeltime.resample's extra column. The nested id is assumed to be column 1, so composite keys break the joins. modeltime_fit_workflowset uses pull(1) and pull(2).
- Fix: Select and rename by name. Store the id column name as an attribute. Use workflowsets::extract_workflow().
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-calib-07, G-nested-17, G-rtr-16

#### P1-48. Nested functions fail on zero-length inputs
- Where: R/nested-modeltime_fit.R:128, 374; R/nested-modeltime_data_prep.R:274-284; R/nested-modeltime_refit.R:416
- Problem: With no workflows, `1:length()` gives c(1, 0) and a tibble size error. Zero rows give idx_test c(1, 0). Sequential refit's drop_na on a 0x0 tibble errors.
- Fix: Abort when there are no workflows or an element is not a workflow. Use seq_len(). Guard with nrow > 0.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-nested-14

### P2 Performance (results preserved)

#### P2-1. Vectorize the confidence-interval mapping
- Where: R/modeltime-forecast.R:507-663 (safe_conf_interval_map and its by_id variant)
- Problem: The mapping does nest, left_join, map2, one dplyr::mutate per model group and unnest; the by_id variant also re-nests the whole calibration table. It costs about 45 ms per call for 5 models and runs once per id in nested forecast and refit.
- Evidence: Global: 45 ms down to 0.6 ms. by_id with 200 ids x 10 models: 7.0 s down to 0.17 s. Output is identical, including NA, zero-row and all-failed cases, once the prototype's logical-type rule was corrected.
- Fix: Compute one scale per calibration group and match it to rows (vctrs::vec_match on (model, id)), then use vectorized qnorm or +/- q. Track which groups error, and return logical NA only when no group succeeded. Do this after P0-6 and P0-7 so the math is settled.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: D-performance-01

#### P2-2. Replace per-model dplyr plumbing in forecast, calibrate and accuracy
- Where: R/modeltime-forecast.R:290-502, 734-878, 1066-1172; R/modeltime-calibrate.R:146-294; R/utils-parsnip-helpers.R:124-158; R/yardstick-metric-sets.R:138-154
- Problem: With stubbed predictions a 5-model forecast takes 79 ms, of which about 45 ms is P2-1. The safely map takes 21 ms against 8 ms for a lean version. Real ARIMA and ETS predictions take only 1.2 to 2.6 ms each.
- Fix: Use lapply plus vctrs::vec_rbind. Build the prediction tibbles directly, use base subsetting in residual extraction, cache find_formula_lhs, and pivot accuracy once. Gate the change on expect_identical snapshots covering ensembles, keep_data, conf_by_id and failed models.
- Effort: M
- Risk: medium
- Status: Confirmed (medium); the timings use stand-ins for timetk and parsnip.
- Source ids: D-performance-02

#### P2-3. Stop predicting the test split twice in modeltime_nested_fit (known open item)
- Where: R/nested-modeltime_fit.R:168, 215, 259-266, 409, 461, 511-518; R/modeltime-calibrate.R:296-368
- Problem: For each id, calibration forecasts the test split, and then modeltime_forecast predicts the same rows with the same models again. The training slice is also recomputed for every model.
- Fix: Hoist the train and test slices out of the model loop now (no risk). Then add calc_residuals_with_forecast(), which returns both the calibration and the raw forecast, plus assemble_modeltime_forecast(), and reuse the prediction rows for models 2..K (all K once actual-row binding is factored out). The test_forecast_tbl columns, row order, class and attributes must stay identical; the full contract is in D-performance-03.
- Effort: M
- Risk: medium
- Status: Confirmed (medium)
- Source ids: D-performance-03, G-nested-19

#### P2-4. Calibration forges the same test data twice for each workflow
- Where: R/modeltime-forecast.R:962-976, 1079
- Problem: calc_residuals passes the same object as new_data and actual_data, and both are forged with the same blueprint.
- Fix: Before the dummy outcome is added, record `same <- all(y_var %in% names(nd)) && identical(actual_data, nd)`, and reuse new_data_forged when it is TRUE.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: D-performance-05, G-forecast-core-20, G-calib-16

#### P2-5. future_frame is recomputed for every model when h is used
- Where: R/modeltime-forecast.R:707-727, 939-959
- Problem: Each model extends its own calibration index, and in nested tables all of these are identical. This costs at least 5 ms per call.
- Fix: Memoize within one modeltime_forecast call, keyed on the index column's name and values plus h.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: D-performance-06

#### P2-6. Vectorize grouped snaive and window predictions
- Where: R/utils-make_grouped_predictions.R:3-56
- Problem: The code uses nest, join, map2 and unnest per id. With 1000 ids, predict takes 0.4 s.
- Evidence: The vectorized version takes 4 ms and gives identical output in 9 edge cases.
- Fix: Use ave(seq_len(n), id, FUN = seq_along) and offset indexing. Implement together with the date-ordering fix in P1-10; that fix intentionally changes results for unsorted input.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: D-performance-07

#### P2-7. Parallel refit sends every model to every worker
- Where: R/modeltime-refit.R:209, 238-258
- Problem: `models` is a global of the loop body, so each worker receives all M models. The real trigger of the original globals error was a `..1` inside a stored call, scanned from a frame with an empty `...`.
- Fix: Move the foreach call into a helper without `...` and iterate `model = models`. Add a regression test with a stored call that contains `..1`.
- Effort: M
- Risk: medium
- Status: Confirmed (low)
- Source ids: D-performance-11, D-parallel-state-10

#### P2-8. Fitted objects carry extra copies of the training data
- Where: R/dev-xregs.R:243-246; R/modeltime-recursive.R:672-692; R/parsnip-arima_boost.R:675-691; R/parsnip-adam.R:460-464, 659-663; R/nested-modeltime_select_best.R:70-75, 129
- Problem:
  - Prepped xreg recipes keep the processed training set in their template.
  - Recursive recipe closures keep both the unprepped and the prepped recipe.
  - arima_xgboost's do.call embeds the series and the Arima closure in fit$call, and print shows the whole series.
  - ADAM's make_call embeds the data in the stored call.
  - best_selection_tbl inherits every nested log, which doubles saveRDS size.
- Fix:
  - Set `template <- template[0, ]` after juicing; do not prep with retain = FALSE, which warns when skip steps exist.
  - Remove the unprepped recipe from the recursive closure.
  - arima_xgboost: build the call with `rlang::call2("Arima", quote(outcome), ..., .ns = "forecast")`; do.call with the function object still embeds the closure.
  - ADAM: strip the data from the stored call after fitting; a symbol-bound call breaks the select = TRUE delegation.
  - Build the best-model report as a plain tibble.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-infra-11, G-rtr-12, G-arima-xgboost-05, G-adam-seasonal-10, G-nested-07

### P3 Quick-win features users want

#### P3-1. Forward `...` to future_frame and reject unknown arguments
- Where: R/modeltime-forecast.R:37, 318-348, 470-488, 711; R/modeltime-calibrate.R:15
- Problem: `...` is swallowed, so timetk future_frame options (.skip_values, .inspect_weekdays, .insert_values) cannot be used with h, and misspelled arguments such as conf_level pass silently. modeltime_calibrate documents `...` as "passed to modeltime_forecast()" but never forwards it.
- Fix: Forward the dots and document them. Start with rlang::check_dots_used() in warning mode. Fix the calibrate docs.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: D-user-needs-12

#### P3-2. Several interval levels per forecast
- Where: R/modeltime-forecast.R:226-228, 609-649; R/modeltime-forecast-plot.R:90-98
- Problem: conf_interval is a single value, so 80% and 95% bands need two full forecast runs.
- Fix: Accept a vector. Keep .conf_lo/.conf_hi for the first level and add suffixed columns for the others, predicting once. Quantile output for yardstick's interval scores can be a separate opt-in.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: D-user-needs-15

#### P3-3. Keep user-supplied model names
- Where: R/modeltime-table.R:76, 101; R/nested-modeltime_fit.R:164, 178, 201-202, 405, 419, 446-447
- Problem: modeltime_table() ignores list names. Nested fit strips descriptions ("ETS(M,AD,M)" becomes "ETSMADM"), and named model lists put names into the error report's .model_id as character values.
- Fix: Use non-empty names as .model_desc. Call unname() on model_list before imap so ids stay integers. Keep the normalization only for unnamed models.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: D-user-needs-16, G-nested-08

#### P3-4. Draw intervals for single-step forecasts
- Where: R/modeltime-forecast-plot.R:235-246
- Problem: With h = 1 only points are drawn, and the interval is not shown.
- Fix: Add geom_errorbar(ymin = .conf_lo, ymax = .conf_hi), filtering out NA ACTUAL rows.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-forecast-core-25

#### P3-5. Finalize tuned workflow sets in modeltime_fit_workflowset
- Where: R/modeltime-fit-workflowset.R:104-106, 177-179
- Problem: The raw workflow is fitted, so tune() placeholders become NULL models with only a message.
- Fix: Abort with a clear message when tune_args() is non-empty. Optionally add `metric =` to finalize with select_best when the result column holds tuning results.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: D-user-needs-18

#### P3-6. Combine and subset nested objects safely
- Where: R/nested-modeltime_fit.R:330-331, 570-571
- Problem: The logs live in attributes. bind_rows keeps only the first batch's logs and filter keeps stale ones, which breaks batch workflows (select_best then warns and leaves NA models).
- Fix: Export bind_nested_modeltime() to concatenate the attribute tables, plus a dplyr_reconstruct method or helper that subsets them.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: D-user-needs-09

#### P3-7. Make ARIMA options reachable in arima_boost
- Where: R/parsnip-arima_boost.R:418-460, 624-647
- Problem: Options such as optim.control, fixed, parallel and num.cores go to xgboost instead of the ARIMA stage.
- Fix: Add an `arima_args = list()` engine argument and splice it into the ARIMA call.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-arima-xgboost-12

#### P3-8. Support prophet growth = "flat"
- Where: R/parsnip-prophet_reg.R:370-373; R/parsnip-prophet_boost.R:473-476; R/dials-prophet_params.R:44
- Problem: "flat" is silently replaced by "linear".
- Fix: Allow "flat" and add a minimum prophet version or a version guard.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-ets-prophet-15

#### P3-9. Nested recalibration helper and an extractor that returns an mdl_time_tbl
- Where: R/nested-modeltime_refit.R:147-153, 352-358; R/nested-modeltime_extractors.R:111-116
- Problem: There is no way to recalibrate nested models, and the extracted table is a plain tibble that modeltime_calibrate rejects.
- Fix: Add modeltime_nested_calibrate(), and an opt-in argument (`.as_mdl_time_tbl`) that drops the id and restores the class.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-nested-10

#### P3-10. Larger feature: horizon-aware intervals, coverage metrics and backtesting
- Where: R/modeltime-calibrate.R:94-118; R/modeltime-forecast.R:601-663
- Problem: Calibration uses one origin and one width for every horizon, and interval coverage cannot be measured.
- Fix: First check in CI that modeltime.resample works with this fork. Then store .h with residuals and compute per-step quantiles, and add coverage, width and interval-score metrics evaluated on folds that were not used for calibration.
- Effort: L
- Risk: medium
- Status: Confirmed (low)
- Source ids: D-user-needs-21, D-statistics-methods-06

#### P3-11. Larger feature: shrink stored models for persistence
- Where: R/dev-constructor.R:40-80; R/modeltime-forecast.R:969; R/modeltime-recursive.R:251
- Problem: There is no helper to remove training-data copies before saving. Axing the mold outcomes currently breaks forecasting, because `y_var` is read from mld$outcomes.
- Fix: First read y_var from blueprint$ptypes$outcomes. Then add modeltime_shrink() using butcher-style axing. Never drop .actual_data from nested objects that will be forecast.
- Effort: L
- Risk: medium
- Status: Confirmed (low); size impact not measured.
- Source ids: D-user-needs-22

### P4 Maintenance, docs, tests and packaging

#### P4-1. Enable R-CMD-check, refresh CI, and clear the new NOTE
- Where: .github/workflows/R-CMD-check.yaml, pkgdown.yaml; R/modeltime-refit.R:248, 257
- Problem: R-CMD-check is in state disabled_fork, so examples, codoc, dependency checks and other R versions and operating systems have never been checked. The workflows use checkout@v3, Python 3.8 and an old Spark setup, which accounts for 37 of the 42 minutes of the pkgdown job. The fork also added a NOTE: the foreach index `i` has no visible binding.
- Fix: Enable the workflow and add workflow_dispatch. Move to r-lib/actions v2 with checkout@v4. Move Python, Java and Spark into an optional job, or run the Spark vignette only when Spark is available. Run release, devel, oldrel-1 and macOS with error-on warning. Add "i" to globalVariables.
- Effort: S
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-packaging-docs-01, D-ecosystem-drift-06, G-packaging-docs-16, C-globals-04

#### P4-2. Fix DESCRIPTION version floors and move recipes to Imports
- Where: DESCRIPTION:22-52
- Problem:
  - maape needs yardstick >= 1.2.0.
  - xgboost 3 needs parsnip >= 1.4.0; older parsnip only produces deprecation warnings and fails under xgboost strict mode.
  - {.obj_type_friendly} needs cli >= 3.4.0, already enforced through dplyr.
  - ets with NAs needs forecast >= 9.
  - recipes is used unconditionally but listed only in Suggests.
  - The declared R floor of 3.5 cannot be met with current dependencies.
- Fix: Set yardstick (>= 1.2.0), parsnip (>= 1.4.1), hardhat (>= 1.1.0) (P0-11), forecast (>= 9.0.0), cli (>= 3.4.0) and, optionally, R (>= 4.1.0). Move recipes to Imports.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-calib-12, G-packaging-docs-08, D-ecosystem-drift-04, D-ecosystem-drift-05, D-ecosystem-drift-07, G-infra-15, G-ets-prophet-14

#### P4-3. Suggests packages are used unconditionally in examples and tests
- Where: R/modeltime-accuracy.R:40 and other roxygen examples; tests/testthat.R:3-19; tests/testthat/test-results-accuracy-tables.R:115-120, 176-181; R/modeltime-forecast-plot.R:156
- Problem:
  - Examples still call library(tidymodels) after it moved to Suggests.
  - testthat.R attaches about 10 Suggests packages, including an unused slider.
  - The table tests do not skip when gt or reactable is missing.
  - trelliscopejs is used without check_installed.
- Fix: Name the specific packages in examples and wrap them with @examplesIf. Guard tests with skip_if_not_installed(). Add check_installed("trelliscopejs").
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-packaging-docs-09, G-tests-07, G-forecast-core-21

#### P4-4. .onLoad cannot run twice in one session
- Where: R/zzz.R:22-47
- Problem: set_new_model aborts with "already exists" when the namespace is reloaded.
- Fix: Guard each make_*() call with a check against parsnip::get_model_env()$models.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-infra-10, D-ecosystem-drift-11

#### P4-5. The fork reuses upstream's CRAN version number
- Where: DESCRIPTION:3; NEWS.md:1
- Problem: Version 1.3.5 is identical to CRAN, so the two cannot be told apart.
- Fix: Use 1.3.5.9000 or 1.4.0, and put the fork's changes under "development version" in NEWS.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-packaging-docs-10

#### P4-6. The pr-commands workflow runs PR code with the repository token
- Where: .github/workflows/pr-commands.yaml
- Problem: A maintainer comment "/document" installs and runs roxygenise on PR code with GITHUB_TOKEN, and no permissions block is set.
- Fix: Delete the workflow, or restrict it to same-repository PRs and add minimal permissions.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: C-ci-pr-commands-08

#### P4-7. Document the calibration lifecycle
- Where: R/modeltime-refit.R roxygen; R/modeltime-calibrate.R:34; R/nested-modeltime_refit.R; R/nested-modeltime-forecast.R; R/modeltime-forecast.R:85-98, 136-140
- Problem: Several facts are undocumented or misdocumented:
  - refit keeps the holdout calibration;
  - nested refit reuses the test-split calibration;
  - h extends from the calibration window;
  - "Fitted" means every test date falls inside the training index;
  - after refit, accuracy describes the pre-refit model.
- Fix: Add one lifecycle section that is referenced from each function: calibrate before refit, and recalibrate only on data not used in the refit.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: D-statistics-methods-L2, D-statistics-methods-L4, D-statistics-methods-L1, G-calib-15, G-nested-10

#### P4-8. The README overstates per-series results
- Where: README.Rmd (Many time series section), README.md
- Problem: The README says calibrating with id gives per-series accuracy and intervals, but both still require acc_by_id = TRUE and conf_by_id = TRUE.
- Fix: Reword and re-knit.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: C-readme-by-id-07

#### P4-9. Reference docs drift for forecast, calibrate, refit and table helpers
- Where: R/modeltime-forecast.R:132-134, 167-168, 675; R/modeltime-forecast-plot.R:30-31; R/modeltime-accuracy-table.R:113; R/modeltime-residuals-plot.R:79-80; R/nested-modeltime_data_prep.R:57-63, 244, 267; R/modeltime-refit.R:78; R/helpers-modeltime_table.R:8, 26, 77-79, 108
- Problem:
  - The docs claim parity with probably, though it holds only after P0-7.
  - bind_actual's description is inverted.
  - Comments say "80/20" next to prop = 0.9.
  - The first date column is used as the index without this being documented.
  - Error messages list the wrong required columns.
  - split_nested_timeseries drops `...` and has wrong @return names plus the typo "Returing".
  - Refit and table-helper comments are wrong, and the combine message says "Models:" where it means tables.
- Fix: Correct the text, add rlang::check_dots_empty() to split_nested_timeseries, and regenerate the Rd files with roxygen.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-forecast-core-18, G-forecast-core-22, G-calib-18, G-nested-06, G-rtr-14

#### P4-10. Engine reference docs drift
- Where: R/utils-xgboost.R:7-22; R/parsnip-arima_boost.R:403-406, 611-614; R/dials-arima_params.R:17; R/parsnip-arima_reg.R:503; R/parsnip-adam.R:51, 92-99, 161, 512, 710; R/parsnip-seasonal_reg.R:55, 91-97, 271-274, 360, 497, 639; R/parsnip-exp_smoothing.R:51-52, 735, 790, 826, 881; R/parsnip-prophet_reg.R:84, 167, 541; R/parsnip-prophet_boost.R:82, 183, 205-223, 303, 667; R/parsnip-window_reg.R:96; R/parsnip-naive_reg.R:43; R/parsnip-nnetar_reg.R:351; R/parsnip-temporal_hierarchy.R:224, 232, 344
- Problem: Typical errors:
  - xgboost `validation` documented as a count, but it is a proportion and the split is random;
  - `objective` undocumented;
  - auto_adam and snaive described as the default engine;
  - arima text copied into ADAM;
  - seasonal_period "none" described as allowed, but it aborts;
  - wrong `...` targets;
  - "changepoints.range" instead of changepoint.range;
  - window_size "all" described as seasonal, but it uses the full history;
  - copied titles ("Bridge prediction function for ARIMA models"), the typo "Temporaral", and the PROPHET print header.
- Fix: Correct the text and regenerate the Rd files.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-arima-xgboost-09, G-arima-xgboost-10, G-adam-seasonal-05, G-ets-prophet-16, G-nwnt-08

#### P4-11. Vignettes, datasets and Rd links
- Where: vignettes/extending-modeltime.Rmd:276, 378; vignettes/getting-started-with-modeltime.Rmd:42, 109, 286, 302; vignettes/recursive-forecasting.Rmd:121, 174, 192; R/data.R:85-87; R/utils-control-par.R:313; R/dev-xregs.R:12, 18-26
- Problem:
  - The extending vignette's bridge stores a column literally named idx_col, which breaks in-sample calibration.
  - The vignettes reference a function that does not exist, state wrong percentages and lag ranges, and use T/F.
  - The model list article is empty.
  - The m750_models format describes a resample object, and there is no data-raw script.
  - [parallel_stop())] renders as a broken link.
  - The dummy_encode parameter description is cut off.
- Fix: Use `!! idx_col := idx`. Correct the text. Point the model list to the README table. Add data-raw/m750_models.R and regenerate the data. Fix the links and regenerate.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-packaging-docs-04, G-packaging-docs-12, G-packaging-docs-13, G-packaging-docs-14, G-infra-20

#### P4-12. Tests for interval math, calibration paths and table helpers
- Where: tests/testthat/test-conf_by_id.R; tests/testthat/test-results-accuracy-tables.R; tests/testthat/test-helpers-update-modeltime-tables.R
- Problem: No test covers conformal_split, the conf_by_id fallbacks, NA residuals, the get_workflow_mold fallback, a failing model 1, or calibrate(model_fit, id). There is no numeric check of intervals or metrics. test-conf_by_id uses the same model twice. Table helpers and plot_modeltime_residuals are never called.
- Fix: Add focused unit tests. Assert `.conf_lo <= .value <= .conf_hi`, that 95% bands are wider than 80% bands, and that yardstick MAE matches. Use two different models. Test the add, drop and update helpers on a calibrated table.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-forecast-core-17, G-calib-17, G-tests-12, G-tests-17

#### P4-13. Nested tests
- Where: tests/testthat/test-nested-modeltime.R
- Problem: There is no modeltime_nested_forecast test, no parallel or non-verbose run, and the failing id always sorts last.
- Fix: Put the failing id first and assert that each id's refit .model_id matches the best-model report. Run forecast both sequentially and in parallel (cores = 2), check error-report content, and change the expected row count to 312.
- Effort: M
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-nested-15, G-tests-04

#### P4-14. Engine tests cannot catch known bugs
- Where: tests/testthat/test-regressions.R:39-56; tests/testthat/test-tune_workflows.R:38; tests/testthat/test-algo-adam_reg-Adam.R:20-27, 188-196; tests/testthat/test-algo-exp_smoothing-ets.R:397-447; tests/testthat/test-panel-data.R:59-96; tests/testthat/test-algo-window_reg.R:295-354; tests/testthat/test-algo-temporal_hierarchy.R:48, 109; tests/testthat/test-recursive-chunk-uneven.R
- Problem:
  - The lambda test fits no regressors.
  - The tune test tunes only min_n.
  - ADAM bounds use max() even though the comment says "stricter"; even a forecast of all zeros passes.
  - smooth_es assertions are commented out.
  - The prophet panel test checks only MAE not NA.
  - Window refit results are never asserted.
  - thief expect_null() cannot fail.
  - Recursive tests keep the true values in new_data and never compare chunk_size 3 with chunk_size 1.
- Fix: Add the specific assertions named in each source finding. Investigate why ADAM's MAE is about 9x worse than snaive (this is likely P0-3).
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-arima-xgboost-15, G-ets-prophet-17, G-adam-seasonal-07, G-nwnt-11, G-tests-05, G-tests-06, G-tests-09, G-tests-16

#### P4-15. Parallel tests
- Where: tests/testthat/test-refit-parallel.R:41-66; tests/testthat/test-fit_workflowsets.R:134-137; tests/testthat/test-tune_workflows.R:50-67; tests/testthat/test-parallel-start-stop.R
- Problem: The tests check nrow only, so all-NULL refits pass. Nothing checks that state is restored. Backends leak between test files. CI never runs without doFuture or doRNG. No nested parallel test exists.
- Fix: Assert that no model is NULL, compare results with a sequential run, snapshot getDoParName() and future::plan() before and after, use withr::defer(parallel_stop()), add a seed-reproducibility test, and add a CI leg without doFuture and doRNG.
- Effort: M
- Risk: low
- Status: Confirmed (medium)
- Source ids: G-rtr-07, G-tests-02, G-tests-11, D-parallel-state-11, G-infra-21

#### P4-16. Length assertions that cannot fail
- Where: tests/testthat/test-recursive.R:272-276, 319-323; tests/testthat/test-recursive-chunk.R:276-280, 322-326; tests/testthat/test-recursive-chunk-uneven.R:271-275, 317-321, 593-597, 639-643
- Problem: Under testthat edition 2, the third positional argument to expect_equal becomes the tolerance, so these checks always pass.
- Fix: Use `expect_length(preds, nrow(future_data))` and `expect_false(anyNA(preds))`.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-tests-01

#### P4-17. Test hygiene
- Where: tests/testthat/test-algo-prophet_boost.R:112-120; tests/testthat/test-algo-window_reg.R:400; tests/testthat/test-nested-modeltime.R; tests/testthat/test-developer-tools-constructor.R:44-140; tests/testthat/test-modeltime_table-forecast-accuracy-refitting.R:241-485
- Problem:
  - Unqualified lubridate calls depend on another file's library() call.
  - Test names are copied or misleading.
  - One model-fitting test has no skip_on_cran().
  - Engine results are hard-coded, a model is excluded by numeric id, and earth/kernlab skips sit in the middle of a test.
  - F is used instead of FALSE, calls are made without expectations, a test is commented out, and 42 expect_error/expect_warning calls have no class or regexp.
- Fix: Qualify the calls, rename tests, add the skip, build model lists conditionally, assert "UPDATE:" rather than exact orders, and add regexp or class to the expectations.
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-tests-08, G-tests-13, G-tests-14, G-tests-15, G-tests-18

#### P4-18. Superseded APIs
- Where: R/utils-checks-validations.R:76-109; R/utils-parsnip-helpers.R:69-88, 142-145; R/dev-xregs.R:129, 217; R/nested-modeltime_refit.R:65, 259; R/nested-modeltime-forecast.R:137, 287; R/dials-prophet_params.R:118-156
- Problem: The code uses gather, map_dfr, juice, step_mutate_at, one_of and log10_trans. step_rename_at is NOT superseded.
- Fix: Use pivot_longer, list_rbind(map()), bake(new_data = NULL), step_mutate(across()), all_of, and transform_log10 (with scales >= 1.3.0).
- Effort: M
- Risk: low
- Status: Confirmed (low)
- Source ids: G-infra-22, G-packaging-docs-15, D-ecosystem-drift-12, G-nested-18, G-ets-prophet-18

#### P4-19. Return types and print methods
- Where: R/modeltime-forecast.R:446-465; R/modeltime-table.R:80-84; R/nested-modeltime-forecast.R:227-229, 251-254, 371, 400-430; R/nested-modeltime_refit.R:26-41; R/modeltime-recursive.R:325-357
- Problem:
  - The print methods return the class-stripped object.
  - The nested refit result is invisible.
  - The nested forecast lacks fit_column.
  - Sequential and parallel nested forecasts return different classes.
  - predict.recursive has no else branch.
- Fix: End print methods with invisible(original). Return refit results visibly. Set fit_column. Normalize both paths to the sequential contract. Add a cli_abort else branch.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-forecast-core-16, G-rtr-17, G-nested-13, D-performance-12

#### P4-20. Partial matching with `$`
- Where: R/parsnip-arima_reg.R:482; R/parsnip-arima_boost.R:581, 768; R/parsnip-naive_reg.R:343, 485; R/parsnip-window_reg.R:429; R/dev-model_descriptions.R:48-52, 106-110
- Problem: Lookups such as model vs models, idx_col vs idx_column, and desc on engine objects work only through partial matching. The boosted models print a bare NULL when there are no regressors.
- Fix: Use exact names or `[[..., exact = TRUE]]`, and print "None" when there are no regressors.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-arima-xgboost-11, G-nwnt-04, G-infra-16

#### P4-21. Dead code and unused arguments
- Where: R/parsnip-arima_boost.R:472-473, 559, 659-660, 745, 798; R/parsnip-arima_reg.R:440, 511; R/parsnip-exp_smoothing.R:526, 701; R/parsnip-nnetar_reg.R:362; R/parsnip-naive_reg.R:246, 254, 387, 395; R/parsnip-window_reg.R:310, 329; R/utils-checks-validations.R:72-118, 173-193, 311-368; R/parsnip-prophet_boost.R:432, 651-653
- Problem:
  - idx_train, idx, idx_col and outcome are computed and unused; `predictor` is used and must stay.
  - ifelse() is used on scalars.
  - Validators are dead.
  - prophet_boost has an overwritten `df` formal.
  - naive and window predict methods forward `...` to impl functions that do not accept it.
- Fix: Remove them, after checking reverse dependencies for ::: use. Add `...` to the impl signatures.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-arima-xgboost-14, G-nwnt-13, G-nwnt-07, G-ets-prophet-18, G-infra-22

#### P4-22. dials parameter metadata
- Where: R/dials-adam_params.R:76; R/dials-temporal_hierarchy_params.R:25-37; R/dials-ets_params.R:62, 93-101
- Problem:
  - Labels are named after the wrong parameter: loss() uses ets_model, both temporal_hierarchy params use method, and trend_smooth uses trend. Manual grids therefore get wrong or duplicate ids.
  - use_model() has no values argument.
  - damping_smooth drops `trans`.
- Fix: Correct the labels, add `values`, and pass `trans`.
- Effort: S
- Risk: low
- Status: Confirmed (low)
- Source ids: G-adam-seasonal-11, G-nwnt-03, G-ets-prophet-13

#### P4-23. Engine consistency items
- Where: R/parsnip-arima_boost.R:632; R/parsnip-seasonal_reg.R:659; R/modeltime-forecast.R:876-878 vs 1164-1168
- Problem:
  - arima_xgboost estimates with CSS-ML while arima_reg uses ML.
  - stlm_arima passes xreg= instead of newxreg=, which works today only through `...`.
  - The model_fit path renames .pred_res only when actual data is present.
- Fix: Use method = "ML". Use newxreg=. Do the rename right after predict in both paths.
- Effort: S
- Risk: low
- Status: Confirmed for G-arima-xgboost-13 and G-adam-seasonal-08. Uncertain for G-forecast-core-24; verifier's note: "The code inconsistency is real ... I could not find any current trigger ... no other engine is known to produce .pred_res. This is a latent maintainability issue only."
- Source ids: G-arima-xgboost-13, G-adam-seasonal-08, G-forecast-core-24

## 4. Grid matrix

| Pattern | forecast | calib | refit/rec | nested | arima-xgb | ets-prophet | adam-seas | naive-win | infra | tests | pkg-docs | Finding ids |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| P01 wrong object path | **hit** | clean | clean | **hit** | clean | **hit** | clean | clean | **hit** | clean | **hit** | fc-01, fc-03, cal-06, nst-13, ep-11, nw-09, nw-11, inf-09, pd-03, pd-04, pd-07, un-19 |
| P02 partial $ matching | clean | clean | clean | clean | **hit** | clean | clean | **hit** | **hit** | clean | clean | ax-11, nw-04, inf-09, inf-16 |
| P03 lazy default wrong scope | clean | clean | clean | clean | clean | clean | **hit** | clean | clean | n/a | clean | as-01, tst-04 |
| P04 arg not forwarded | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | clean | fc-03, fc-04, fc-08, fc-19, cal-02, cal-13, rtr-09, nst-04, nst-06, ax-01, ax-12, ep-05, ep-06, ep-08, ep-09, ep-13, ep-18, as-01, as-03, nw-02, inf-08, inf-12, inf-18, tst-01, tst-02, C1, C5, C6, st-03, st-04, st-16, pf-09, un-01, un-02, un-11, un-12, eco-01, eco-03 |
| P05 row-order positional assign | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | clean | **hit** | clean | **hit** | n/a | fc-06, fc-15, cal-03, cal-09, rtr-04, nst-01, nst-09, ax-06, ep-01, ep-02, nw-06, tst-10, st-09, st-13, pf-08, un-08 |
| P06 local assign in handler | clean | clean | clean | **hit** | clean | clean | clean | clean | clean | **hit** | n/a | nst-16, tst-04 |
| P07 growing objects in loops | clean | clean | clean | clean | clean | clean | clean | clean | clean | clean | n/a | none |
| P08 duplicate computation | **hit** | **hit** | clean | **hit** | **hit** | **hit** | **hit** | **hit** | clean | clean | clean | fc-20, cal-16, nst-19, ax-06, ax-14, ep-18, as-01, nw-02, nw-13, pf-01, pf-02, pf-03, pf-04, pf-05, pf-06, pf-07 |
| P09 large stored objects | clean | clean | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | n/a | clean | rtr-12, nst-07, ax-05, ep-18, as-10, nw-13, inf-11, un-22 |
| P10 NAMESPACE/roxygen drift | clean | clean | clean | clean | **hit** | **hit** | **hit** | **hit** | clean | clean | **hit** | ax-10, ep-11, as-04, nw-09, pd-12, pd-13, C4 |
| P11 undeclared/unconditional deps | **hit** | **hit** | clean | clean | clean | clean | clean | **hit** | **hit** | **hit** | **hit** | fc-21, cal-12, inf-15, tst-07, tst-08, pd-08, pd-09, eco-04, eco-05, eco-07 (naive-win hit came from refuted nw-12) |
| P12 copy-paste divergence | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | fc-03, fc-06, fc-24, cal-02, cal-13, rtr-05, rtr-06, nst-05, nst-14, ax-04, ax-11, ax-13, ep-08, ep-09, ep-13, ep-18, as-01, as-02a, as-11, nw-03, nw-08, inf-07, inf-12, tst-07, tst-13, tst-16, pd-12, pf-12, un-07 |
| P13 parallel/foreach hazards | n/a | n/a | **hit** | **hit** | n/a | n/a | n/a | n/a | **hit** | **hit** | **hit** | rtr-10, nst-12, inf-02, inf-03, inf-08, inf-14, tst-02, tst-04, tst-11, pd-06, par-01, par-02, par-03, par-05, par-08, par-10, pf-11, un-06 |
| P14 external API drift | **hit** | **hit** | **hit** | clean | **hit** | **hit** | **hit** | clean | **hit** | **hit** | **hit** | fc-10, cal-12, rtr-02, rtr-08, ax-03, ax-09, ax-10, ep-08, ep-14, ep-15, as-03, as-08, inf-10, tst-15, pd-08, pd-15, pd-16, C3, eco-01, eco-02, eco-04, eco-08, eco-09 |
| P15 dimension dropping | clean | clean | clean | clean | clean | clean | clean | clean | clean | clean | n/a | none |
| P16 zero-length indexing | clean | clean | **hit** | **hit** | clean | clean | clean | clean | **hit** | clean | clean | rtr-13, nst-14, inf-12 |
| P17 ifelse pitfalls | **hit** | clean | **hit** | **hit** | **hit** | clean | clean | clean | clean | clean | clean | fc-13, rtr-15, nst-05, nst-11, ax-14 |
| P18 if() length > 1 or NA | **hit** | **hit** | clean | **hit** | clean | clean | **hit** | **hit** | **hit** | clean | clean | fc-19, cal-05, cal-11, nst-20, as-06, nw-10, inf-13 |
| P19 T/F, class() == | clean | clean | clean | **hit** | clean | clean | clean | clean | **hit** | **hit** | **hit** | nst-20, inf-01, tst-18, pd-14, par-09 |
| P20 type instability | clean | clean | clean | clean | clean | clean | clean | clean | clean | clean | n/a | inf-01, pf-10, par-09 (tagged by findings, grid recorded clean) |
| P21 factor vs character ids | clean | clean | clean | clean | n/a | n/a | n/a | **hit** | clean | clean | clean | nw-01 |
| P22 date/time handling | **hit** | clean | **hit** | clean | clean | clean | **hit** | clean | clean | clean | clean | fc-22, rtr-03, rtr-04, as-12 |
| P23 NA handling | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | clean | **hit** | clean | **hit** | clean | fc-07, fc-13, cal-01, rtr-02, nst-02, ax-07, ep-14, nw-01, nw-14, tst-03, st-02, un-03 |
| P24 data leakage | **hit** | **hit** | **hit** | clean | **hit** | clean | clean | clean | clean | **hit** | clean | fc-01, fc-11, cal-01, rtr-03, rtr-05, ax-09, tst-16, st-14, pf-04 |
| P25 silent failure | **hit** | **hit** | **hit** | **hit** | clean | **hit** | clean | **hit** | **hit** | **hit** | **hit** | fc-01, fc-05, fc-07, fc-19, cal-04, cal-05, cal-10, rtr-07, rtr-15, nst-03, nst-05, nst-09, nst-16, ep-08, nw-02, inf-02, inf-04, inf-06, tst-02, tst-06, pd-05, C2, un-05, par-01 |
| P26 global state mutation | clean | clean | **hit** | **hit** | clean | clean | clean | clean | **hit** | **hit** | **hit** | rtr-10, nst-12, ep-16, inf-02, inf-04, inf-05, tst-08, tst-11, pd-05, pd-06, pd-11, par-02, par-04, par-07, eco-10 |
| P27 hard-coded magic values | **hit** | **hit** | **hit** | clean | clean | **hit** | clean | **hit** | **hit** | **hit** | **hit** | fc-12, fc-23, cal-07, rtr-02, ep-08, ep-12, ep-18, nw-02, nw-03, inf-05, tst-03, tst-05, tst-15, pd-11, pd-16 |
| P28 columns by position | **hit** | **hit** | **hit** | **hit** | clean | clean | clean | clean | clean | **hit** | clean | fc-03, fc-12, cal-07, rtr-16, nst-17, tst-12, tst-15, eco-12 |
| P29 statistical formula errors | **hit** | **hit** | n/a | **hit** | **hit** | **hit** | **hit** | **hit** | clean | **hit** | **hit** | fc-02, fc-11, cal-08, cal-09, cal-14, nst-11, ax-01, ax-02, ep-01, ep-03, ep-04, ep-06, ep-07, as-02a, as-02b, nw-01, nw-05, tst-12, pd-02, st-01, st-05, st-06, st-07, st-08, st-10, st-11, st-15, un-04, un-10, eco-02 |
| P30 edge cases | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | clean | **hit** | fc-02, fc-19, fc-25, cal-04, cal-11, cal-14, rtr-13, nst-14, ax-08, ep-06, ep-10, ep-12, as-06, as-09, nw-05, nw-10, inf-06, inf-19, inf-23, pd-02, st-12, un-13, un-17, par-06 |
| P31 recursive/lag issues | n/a | n/a | **hit** | n/a | n/a | n/a | n/a | n/a | n/a | **hit** | **hit** | rtr-02, rtr-03, rtr-04, rtr-05, tst-16, pd-14, st-14, C1 |
| P32 docs vs behavior | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | fc-02, fc-04, fc-09, fc-18, cal-01, cal-02, cal-06, cal-18, rtr-09, rtr-14, nst-04, nst-06, ax-04, ax-09, ax-10, ep-07, ep-16, as-01, as-03, as-05, nw-03, nw-08, inf-20, tst-05, tst-13, pd-02 to pd-07, pd-10, pd-12, pd-13, pd-14, C5, C6, C7, st-05, st-06, eco-09 |
| P33 tests that cannot fail | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | fc-17, cal-17, rtr-07, nst-02, nst-15, ax-03, ax-15, ep-05, ep-17, as-07, nw-11, inf-21, tst-01 to tst-06, tst-09, tst-10, tst-12, tst-14 to tst-18, pd-01, eco-06, par-11 |
| P34 misleading messages | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | fc-03, fc-05, fc-19, cal-05, cal-10, cal-18, rtr-06, rtr-14, nst-06, nst-09, ax-04, ep-10, ep-15, as-01, as-06, nw-10, inf-02, inf-06, inf-13, tst-13, tst-18, pd-03, pd-14, un-07, un-14, un-20 |
| P35 deprecated/superseded APIs | clean | clean | clean | **hit** | clean | **hit** | clean | clean | **hit** | clean | **hit** | nst-18, ep-18, inf-22, pd-15, eco-12 |
| P36 return types / print methods | **hit** | clean | **hit** | **hit** | **hit** | clean | clean | **hit** | clean | n/a | clean | fc-04, fc-16, rtr-17, nst-07, nst-13, ax-11, nw-07, pf-12 |
| P37 unsafe code | clean | clean | clean | clean | clean | clean | clean | clean | **hit** | clean | clean | inf-04, inf-05 |
| P38 calibration lifecycle | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | **hit** | clean | fc-01, fc-09, cal-01, cal-15, rtr-01, rtr-03, rtr-11, nst-01, nst-04, nst-10, ax-01, ax-02, ax-06, ep-01 to ep-04, ep-08, as-02a, as-02b, as-12, nw-01, nw-02, inf-17, inf-18, inf-19, tst-17, C2, st-06, st-07, st-08, st-L1 to st-L5, pf-04, un-11 |
| P39 model id/desc misalignment | **hit** | **hit** | **hit** | **hit** | clean | n/a | clean | clean | **hit** | **hit** | n/a | fc-14, cal-15, rtr-01, rtr-06, rtr-08, nst-01, nst-08, inf-12, inf-16, tst-03, tst-12, tst-17, pf-08, un-16, un-20 |
| P40 reproducibility | clean | clean | clean | clean | clean | clean | clean | clean | **hit** | clean | **hit** | ep-09, inf-14, pd-12, par-03 |
| OTHER |  |  |  |  |  |  |  |  |  | **hit** |  | rtr-08, inf-08, inf-10, inf-22, tst-14, pd-01, pd-10, C8, eco-11 |

Legend: **hit** = at least one finding in that group; clean = checked, nothing found; n/a = pattern does not apply; empty = not recorded. Totals: 223 hit, 189 clean, 28 n/a. G-* and C-* ids come from the findings' own pattern tags. D-* ids were mapped to the catalog during synthesis, because deep findings used free-text labels.

Id key: fc = G-forecast-core, cal = G-calib, rtr = G-rtr, nst = G-nested, ax = G-arima-xgboost, ep = G-ets-prophet, as = G-adam-seasonal, nw = G-nwnt, inf = G-infra, tst = G-tests, pd = G-packaging-docs, st = D-statistics-methods, pf = D-performance, un = D-user-needs, eco = D-ecosystem-drift, par = D-parallel-state. C1 to C8 are the critic findings in order: recursive-type-01, workflow-mold-02, prophet-boost-submodel-03, globals-04, forecast-uncalibrated-confbyid-05, residuals-plot-legend-06, readme-by-id-07, ci-pr-commands-08.

## 5. Refuted or already handled

**Refuted**
- G-nwnt-12 (thief used without an availability check): every predict path runs parsnip's check_installs() and load_libs() first, and the thief engine declares set_dependency("thief"). The test-suite half of the finding is generic and is covered by P4-3.

**Sub-claims corrected during verification (the findings themselves stand)**
- G-calib-10: missing TSrepr makes every model fail, so the existing warning does fire.
- G-forecast-core-04: the h path errors only for single-id calibration data.
- G-forecast-core-13: NA actuals prevent single-timestamp mode rather than trigger it.
- G-rtr-07: the globals bug was caught by CI; the weak test misses only failures inside workers.
- G-tests-11 vs D-parallel-state-11: test-parallel-start-stop.R runs between the two parallel test files, so the refit test does exercise setup.
- G-nwnt-01: in-sample residuals for nnetar and thief are the documented "Fitted" behavior, not a bug. new_modeltime_bridge forbids adding an id column.
- G-nwnt-13: `predictor` is used.
- G-arima-xgboost-14: arima_reg.R lines 428-429 are used.
- G-arima-xgboost-10: R CMD check does not flag internal Rd files.
- G-arima-xgboost-05: the do.call alternative still embeds the closure.
- G-adam-seasonal-10: the symbol-bound fix would break select = TRUE.
- D-ecosystem-drift-01: building a ts inside a data.frame does not fix lags.
- D-ecosystem-drift-04: xgboost 3 fits still succeed outside strict mode.
- D-ecosystem-drift-07: the cli floor is already enforced through dplyr.
- G-infra-15: recipes cannot actually be missing in practice.
- G-infra-09: the mgcv trigger does not reach the buggy branch.
- G-ets-prophet-14: the formula interface drops NAs before ets is called.
- G-ets-prophet-06: only the misassignment case is silent.
- D-user-needs-08: extend_timeseries sorts by date.
- D-user-needs-22: axing mold outcomes breaks forecasting until line 969 changes.
- D-parallel-state-05: library paths set in .Rprofile do reach workers.
- D-performance-01: the first prototype differed in two edge cases, and the corrected one matches.
- D-performance-10: the recursive loop is not a performance hotspot.
- G-packaging-docs-05: foreach already receives .packages.
- G-tests-14: no Stan compilation happens at check time.
- G-tests-18: the cited line range was wrong; there are 42 bare expectations, not about 30.

**Fork fixes checked and found correct**
- smooth_es single-xreg rename.
- ARIMA/ETS predict using $mean.
- arima_boost print with %||% (except when there are no regressors, P4-20).
- The .prepare_panel_transform rewrite (same rows, same order).
- The recursive panel write-back by id and rowid (except type passthrough, P1-9).
- The refit globals fix (498a2c7).
- Forging once.
- Nested list accumulation.
- The parallel nested forecast with include_actual = FALSE.
- The get_workflow_mold stored-mold path, when the probe succeeds.

**Areas checked with no findings**
- NAMESPACE matches roxygen.
- No unqualified call fails to resolve, and removing import(tidymodels) is safe.
- codetools reports only the one new global (P4-1).
- Every function called in Rd examples is exported or attached in that example.
- Vignette and README argument names are valid.
- Rd \usage matches the formals, apart from xgboost_impl objective.
- update.<model>() argument lists mirror the constructors.
- modeltime.ensemble and modeltime.resample use only exported API whose signatures are unchanged. Outside this repo, modeltime.ensemble's recursive panel ensemble still writes predictions by position.

**Known open items folded into the backlog**
- The nested fit duplicate test prediction (P2-3).
- Hand-edited Rd files (regenerate with roxygen in P4-9 to P4-11).
- The Spark vignette in CI (P4-1).

## 6. Coverage limits

- **Packages missing in review environments.** parsnip, workflows, hardhat, recipes, timetk, tune, dials, yardstick (in some), smooth, prophet, sparklyr, doFuture and doRNG were not installed, and CRAN installs were blocked. Most of the affected findings were verified by sourcing repo functions with mocks, by base R reproductions of the failing step, or by reading the dependency source from GitHub or CRAN mirrors.
- **Verified from source only, not run end to end:**
  - the tune_grid failures for trees, sample_size and the missing dials functions (P1-2, P1-13);
  - modeltime_calibrate failing for formula workflows (P0-11);
  - smooth/ADAM residual scales and persistence handling (P0-5, P1-12);
  - doFuture's seed handling and doRNG behavior (P1-20);
  - the spark_apply failure (P1-41);
  - the 0-column xreg output from recipes (P1-5);
  - prophet's internal sort (mocked, P0-2).
- **Performance numbers** come from pipelines with stubbed timetk and parsnip pieces. Relative gains are solid; absolute timings in a full install will differ.
- **CI scope.** CI ran only R 4.6.1 on Linux with every Suggests installed and TZ=UTC (904 expectations pass). Other R versions, macOS, Windows, time zones, R CMD check --as-cran and no-Suggests installs have never been exercised in this fork.
- **Extension packages.** Compatibility with modeltime.ensemble and modeltime.resample was assessed by reading their use of the exported API, not by running them.
- **Parallel behavior** was tested with future 1.76.0, foreach 1.5.2, doParallel 1.0.17 and parallelly 1.48.0 under R 4.6.1 (Nix). Behavior with doFuture installed relies on its source.
