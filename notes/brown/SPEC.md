# Brown engine for exp_smoothing() (after P2 and the rename to fcflow)

Names follow the fcflow rename (branch b-rename; old to new names in
review/rename-map-paths.md).

Source: user's exponential_smoother.R (copy in this folder). Use its recursion and
initialization as the core; do not ship its print/plot methods, its interval code,
or its test helpers (its expect_error() would mask testthat's).

Interface
- exp_smoothing() %>% set_engine("brown"); smooth_level is alpha.
- smooth_level NULL: search alpha (deterministic; document the search and bounds).
- smooth_level set or tuned: fixed alpha. Tunable with tune through the existing
  dials smooth_level() (range 0.001 to 0.999) via set_model_arg for the engine.
- Engine args: init = c("regression", "first"), init_k = 10, lead = 1 (scoring lead).
- Other exp_smoothing() args (seasonal_period, error, trend, season, damping,
  smooth_trend, smooth_seasonal): reject values that contradict Brown's model
  (seasonal, multiplicative, damped, a separate trend weight) with a clear error;
  ignore NULL or "auto".
- External regressors: not supported; handle like the ets engine does.
- Registry: set_dependency() and set_fit() name the package fcflow (pkg = "fcflow"),
  as every engine does after the rename.

Behavior
- Missing values in the outcome: error with a clear message (no silent omit).
- Store one-step in-sample fitted values and residuals (calibration in-sample and
  after refit must work, as for P0-9).
- Predict nrow(new_data) steps. The fit returns a bridge made with
  new_fc_bridge(class = "brown_fit_impl", ...), which also carries the class
  fc_bridge; add "brown_fit_impl" to positional_bridge_classes for the P1-17
  positional-date warnings (warn_positional_bridge_dates).
- Refit keeps the engine arguments; a fixed alpha stays fixed.

Tests
- Forecasts equal forecast::ets(model = "AAN", damped = FALSE,
  alpha = a * (2 - a), beta = a^2) on a long series (M750) for several a
  (difference below 1e-8).
- tune_grid() over smooth_level on time-series CV splits.
- fc_table() -> fc_calibrate() -> fc_accuracy() -> fc_refit() -> fc_forecast()
  (h and new_data); fc_nested_fit(); workflow with recipe; NA error; n = 1, 2, 3;
  contradicting args error.
- Docs: exp_smoothing roxygen and Rd engine section; NEWS entry.
