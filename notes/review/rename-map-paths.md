# Old to new map of paths and identifiers (modeltime to fcflow)

The backlog (`review/backlog.md`) and the older notes cite modeltime file
paths, `file:line` references and modeltime names. This file maps them to the
fcflow names on branch `b-rename` (head c0df56d, PR "Rename the package to
fcflow"). It is built from `git diff --name-status -M c523bfc c0df56d` and the
frozen map `tools/rename-map.tsv` (owner decisions of memo 1). Use the new
names in every new prompt, spec and review note.

## Which commit the backlog's line numbers refer to

- The backlog was written on elkronos/modeltime at b6fdc3a. Its `R/` and
  `tests/` trees are identical to elkronos/forecast commit **c4a8445** (the
  first commit; `diff -rq` of `R/` and `tests/` is empty, `man/` differs only
  by `man/figures`). So read every backlog `file:line` as a line of c4a8445.
- P0 to P2 (c4a8445..c523bfc) changed many lines but moved no file. They added
  `R/utils-model-results.R`, `tests/testthat/setup.R` and the eight
  `test-p1-*`/`test-p2-*` files, and deleted
  `.github/workflows/pr-commands.yaml`.
- B (c523bfc..c0df56d) moved the files listed below and rewrote the names.

To find a backlog line on the renamed branch, compare the old file at c4a8445
with the new file at b-rename. This prints the new line number, or the diff
hunk when P0 to P2 or B changed the line itself:

```sh
# map_line <old path> <new path> <line> [<to rev>]
map_line() {
  local r=${FCFLOW_REPO:-/home/user/forecast}
  diff -U0 <(git -C "$r" show "c4a8445:$1") <(git -C "$r" show "${4:-b-rename}:$2") |
  awk -v n="$3" '
    /^@@/ { split(substr($2, 2), a, ","); split(substr($3, 2), b, ",")
            os = a[1] + 0; oc = (a[2] == "" ? 1 : a[2] + 0); nc = (b[2] == "" ? 1 : b[2] + 0)
            if (oc == 0) { if (os < n) d += nc; else exit; next }
            if (n < os) exit
            if (n < os + oc) { print "changed: " $0; hit = 1; exit }
            d += nc - oc }
    END { if (!hit) print n + d }'
}
map_line R/nested-modeltime_fit.R R/nested-fc_fit.R 61      # 72
map_line R/modeltime-calibrate.R R/fc-calibrate.R 314       # changed: @@ -314,2 +637,9 @@
```

With "changed", the hunk's `+start,count` is where the code is now; read it
there. After b-rename merges, use `main` as the fourth argument.

## File paths

### R/

| Old (c4a8445 to c523bfc) | New (b-rename) |
|---|---|
| `R/helpers-modeltime_residuals.R` | `R/helpers-fc_residuals.R` |
| `R/helpers-modeltime_table.R` | `R/helpers-fc_table.R` |
| `R/modeltime-accuracy-table.R` | `R/fc-accuracy-table.R` |
| `R/modeltime-accuracy.R` | `R/fc-accuracy.R` |
| `R/modeltime-calibrate.R` | `R/fc-calibrate.R` |
| `R/modeltime-fit-workflowset.R` | `R/fc-fit-workflowset.R` |
| `R/modeltime-forecast-plot.R` | `R/fc-forecast-plot.R` |
| `R/modeltime-forecast.R` | `R/fc-forecast.R` |
| `R/modeltime-recursive.R` | `R/fc-recursive.R` |
| `R/modeltime-refit.R` | `R/fc-refit.R` |
| `R/modeltime-residuals-plot.R` | `R/fc-residuals-plot.R` |
| `R/modeltime-residuals-tests.R` | `R/fc-residuals-tests.R` |
| `R/modeltime-residuals.R` | `R/fc-residuals.R` |
| `R/modeltime-table.R` | `R/fc-table.R` |
| `R/nested-modeltime-forecast.R` | `R/nested-fc-forecast.R` |
| `R/nested-modeltime_data_prep.R` | `R/nested-fc_data_prep.R` |
| `R/nested-modeltime_extractors.R` | `R/nested-fc_extractors.R` |
| `R/nested-modeltime_fit.R` | `R/nested-fc_fit.R` |
| `R/nested-modeltime_refit.R` | `R/nested-fc_refit.R` |
| `R/nested-modeltime_select_best.R` | `R/nested-fc_select_best.R` |
| `R/utils-is_modeltime.R` | `R/utils-is_fc.R` |

Every other file under `R/` keeps its name (`R/parsnip-*.R`, `R/utils-*.R`,
`R/dev-*.R`, `R/dials-*.R`, `R/zzz.R` and the rest).

### tests/testthat/

| Old | New | Note |
|---|---|---|
| `tests/testthat/test-helpers-combine-modeltime-tables.R` | `tests/testthat/test-helpers-combine-fc-tables.R` |  |
| `tests/testthat/test-helpers-update-modeltime-tables.R` | `tests/testthat/test-helpers-update-fc-tables.R` |  |
| `tests/testthat/test-modeltime_residuals.R` | `tests/testthat/test-fc_residuals.R` |  |
| `tests/testthat/test-modeltime_table-forecast-accuracy-refitting.R` | `tests/testthat/test-fc_table-forecast-accuracy-refitting.R` |  |
| `tests/testthat/test-modeltime_table-no-calib-refit.R` | `tests/testthat/test-fc_table-no-calib-refit.R` |  |
| `tests/testthat/test-nested-modeltime.R` | `tests/testthat/test-nested-fc.R` |  |
| `tests/testthat/test-p1-accuracy-helpers.R` | `tests/testthat/test-accuracy-table-helpers.R` | P1/P2 file renamed by topic (not in the backlog) |
| `tests/testthat/test-p1-engines.R` | `tests/testthat/test-engines.R` | P1/P2 file renamed by topic (not in the backlog) |
| `tests/testthat/test-p1-forecast-core.R` | `tests/testthat/test-forecast-core.R` | P1/P2 file renamed by topic (not in the backlog) |
| `tests/testthat/test-p1-parallel-nested.R` | `tests/testthat/test-parallel-nested.R` | P1/P2 file renamed by topic (not in the backlog) |
| `tests/testthat/test-p1-recursive.R` | `tests/testthat/test-recursive-refit.R` | P1/P2 file renamed by topic (not in the backlog) |
| `tests/testthat/test-p2-forecast-core.R` | `tests/testthat/test-forecast-intervals.R` | P1/P2 file renamed by topic (not in the backlog) |
| `tests/testthat/test-p2-refit-memory.R` | `tests/testthat/test-refit-memory.R` | P1/P2 file renamed by topic (not in the backlog) |
| `tests/testthat/test-p2-verb-fallbacks.R` | `tests/testthat/test-verb-fallbacks.R` | P1/P2 file renamed by topic (not in the backlog) |
| (none) | `tests/testthat/test-data.R` | new in B: classes saved in `m750_models` |
| (none) | `tests/testthat/test-registry.R` | new in B: parsnip registry, `.onLoad` next to other registrations, fit without attaching |

`tests/testthat.R` now calls `library(fcflow)` and `test_check("fcflow")`.
Every other test file keeps its name.

### vignettes/

| Old | New |
|---|---|
| `vignettes/extending-modeltime.Rmd` | `vignettes/extending-fcflow.Rmd` |
| `vignettes/getting-started-with-modeltime.Rmd` | `vignettes/getting-started-with-fcflow.Rmd` |
| `vignettes/modeltime-conformal-prediction.Rmd` | `vignettes/conformal-prediction.Rmd` |
| `vignettes/modeltime-spark.Rmd` | `vignettes/spark-backend.Rmd` |

The other vignettes keep their names (`modeling-panel-data.Rmd`,
`nested-forecasting.Rmd`, `parallel-processing.Rmd`,
`recursive-forecasting.Rmd` and the rest).

### man/

Help files follow the exported names. 19 were detected as renames and 9 as
a delete plus an add (the content changed too much for git), all listed here:

| Old | New |
|---|---|
| `man/add_modeltime_model.Rd` | `man/add_fc_model.Rd` |
| `man/combine_modeltime_tables.Rd` | `man/combine_fc_tables.Rd` |
| `man/control_modeltime.Rd` | `man/control_fc.Rd` |
| `man/drop_modeltime_model.Rd` | `man/drop_fc_model.Rd` |
| `man/is_modeltime_model.Rd` | `man/is_fc_model.Rd` |
| `man/is_modeltime_table.Rd` | `man/is_fc_table.Rd` |
| `man/mdl_time_forecast.Rd` | `man/fc_model_forecast.Rd` |
| `man/mdl_time_refit.Rd` | `man/fc_model_refit.Rd` |
| `man/modeltime_accuracy.Rd` | `man/fc_accuracy.Rd` |
| `man/modeltime_calibrate.Rd` | `man/fc_calibrate.Rd` |
| `man/modeltime_fit_workflowset.Rd` | `man/fc_fit_workflowset.Rd` |
| `man/modeltime_forecast.Rd` | `man/fc_forecast.Rd` |
| `man/modeltime_nested_fit.Rd` | `man/fc_nested_fit.Rd` |
| `man/modeltime_nested_forecast.Rd` | `man/fc_nested_forecast.Rd` |
| `man/modeltime_nested_refit.Rd` | `man/fc_nested_refit.Rd` |
| `man/modeltime_nested_select_best.Rd` | `man/fc_nested_select_best.Rd` |
| `man/modeltime_refit.Rd` | `man/fc_refit.Rd` |
| `man/modeltime_residuals.Rd` | `man/fc_residuals.Rd` |
| `man/modeltime_residuals_test.Rd` | `man/fc_residuals_test.Rd` |
| `man/modeltime_table.Rd` | `man/fc_table.Rd` |
| `man/new_modeltime_bridge.Rd` | `man/new_fc_bridge.Rd` |
| `man/plot_modeltime_forecast.Rd` | `man/plot_fc_forecast.Rd` |
| `man/plot_modeltime_residuals.Rd` | `man/plot_fc_residuals.Rd` |
| `man/pluck_modeltime_model.Rd` | `man/pluck_fc_model.Rd` |
| `man/pull_modeltime_residuals.Rd` | `man/pull_fc_residuals.Rd` |
| `man/table_modeltime_accuracy.Rd` | `man/table_fc_accuracy.Rd` |
| `man/type_sum.mdl_time_tbl.Rd` | `man/type_sum.fc_tbl.Rd` |
| `man/update_modeltime_model.Rd` | `man/update_fc_model.Rd` |

The aliases `pull_modeltime_model` and `update_modeltime_description` had no
help file of their own; they were `@rdname` entries of `pluck_modeltime_model`
and `update_model_description` and are gone (see "Dropped").

### Other files

| Old | New |
|---|---|
| `modeltime.Rproj` | `fcflow.Rproj` |
| `DESCRIPTION` `Package: modeltime`, `Version: 1.3.5` | `Package: fcflow`, `Version: 0.1.0.9000` |
| `data/m750_models.rda` (class `mdl_time_tbl`, `modeltime` in `spec$method$libs`, class `modeltime_bridge`) | same file, values rewritten to `fc_tbl`, `fcflow`, `fc_bridge` |

`data-raw/m750_models.R` is not in the tree; its regeneration moves to C2
(P4-11).

## Identifiers

`<generic>.<class>` S3 methods follow both columns of the tables below.
Names that the map does not list keep their names.

### Exports

| Old | New | |
|---|---|---|
| `add_modeltime_model()` | `add_fc_model()` |  |
| `as_modeltime_table()` | `as_fc_table()` |  |
| `combine_modeltime_tables()` | `combine_fc_tables()` |  |
| `drop_modeltime_model()` | `drop_fc_model()` |  |
| `extract_nested_modeltime_table()` | `extract_nested_fc_table()` |  |
| `is_modeltime_model()` | `is_fc_model()` | generic |
| `is_modeltime_table()` | `is_fc_table()` |  |
| `mdl_time_forecast()` | `fc_model_forecast()` | generic |
| `mdl_time_refit()` | `fc_model_refit()` | generic |
| `modeltime_accuracy()` | `fc_accuracy()` | generic |
| `modeltime_calibrate()` | `fc_calibrate()` | generic |
| `modeltime_fit_workflowset()` | `fc_fit_workflowset()` |  |
| `modeltime_forecast()` | `fc_forecast()` | generic |
| `modeltime_nested_fit()` | `fc_nested_fit()` |  |
| `modeltime_nested_forecast()` | `fc_nested_forecast()` | generic |
| `modeltime_nested_refit()` | `fc_nested_refit()` | generic |
| `modeltime_nested_select_best()` | `fc_nested_select_best()` |  |
| `modeltime_refit()` | `fc_refit()` | generic |
| `modeltime_residuals()` | `fc_residuals()` | generic |
| `modeltime_residuals_test()` | `fc_residuals_test()` | generic |
| `modeltime_table()` | `fc_table()` |  |
| `new_modeltime_bridge()` | `new_fc_bridge()` |  |
| `plot_modeltime_forecast()` | `plot_fc_forecast()` |  |
| `plot_modeltime_residuals()` | `plot_fc_residuals()` |  |
| `pluck_modeltime_model()` | `pluck_fc_model()` | generic |
| `pull_modeltime_residuals()` | `pull_fc_residuals()` | generic |
| `table_modeltime_accuracy()` | `table_fc_accuracy()` |  |
| `update_modeltime_model()` | `update_fc_model()` | generic |

### Dropped (no aliases)

| Old | Use instead |
|---|---|
| `pull_modeltime_model()` | `pluck_fc_model()` |
| `update_modeltime_description()` | `update_model_description()` |
| `modeltime_refit_xy.mdl_time_tbl` (commented-out code) | deleted |

### Classes, columns, attributes and strings

| Old | New | Kind |
|---|---|---|
| `mdl_time_tbl` | `fc_tbl` | class |
| `nested_mdl_time` | `fc_nested_tbl` | class |
| `mdl_forecast_tbl` | `fc_forecast_tbl` | class |
| `mdl_nested_forecast_tbl` | `fc_nested_forecast_tbl` | class |
| `modeltime_bridge` | `fc_bridge` | class |
| `mdl_time_ensemble` | `fc_ensemble` | class |
| `mdl_time_ensmble` | `fc_ensemble` | roxygen typo |
| `mdl_time_residuals` | `fc_residuals_tbl` | class (tests only) |
| `modeltime_keep_data_unmatched` | `fc_keep_data_unmatched` | condition class |
| `.modeltime_tables` | `.model_tables` | nested data column |
| attribute `modeltime_id_cols` | attribute `fc_id_cols` | attribute (added in P1/P2, so not in the backlog) |
| attribute `"modeltime_refit"` | attribute `"fc_refit"` | attribute set by refit (the same word as the generic) |
| tibble type `model_time` (`type_sum.mdl_time_tbl`) | `fc_tbl` (`type_sum.fc_tbl`) | printed column type |
| `.modeltime_parallel` | `.fc_parallel` | internal environment |
| `modeltime_export_vars` | `fcflow_export_vars` | worker environment name |
| `modeltime_calibration_before_refit`, `modeltime_no_xregs`, `modeltime_pooled_mase` | `fcflow_calibration_before_refit`, `fcflow_no_xregs`, `fcflow_pooled_mase` | rlang `.frequency_id` |
| help topic `control_modeltime` (`?control_modeltime`) | `control_fc` | `@rdname` of `control_refit()`, `control_fit_workflowset()`, `control_nested_*()` |
| pkgdown prefixes `plot_modeltime`, `table_modeltime` | `plot_fc`, `table_fc` | `_pkgdown.yml` `starts_with()` |

### S3 methods registered in NAMESPACE

37 of the 142 registrations changed name; the count is the same on both sides.

| Old | New |
|---|---|
| `is_modeltime_model.default` | `is_fc_model.default` |
| `is_modeltime_model.model_fit` | `is_fc_model.model_fit` |
| `is_modeltime_model.workflow` | `is_fc_model.workflow` |
| `mdl_time_forecast.model_fit` | `fc_model_forecast.model_fit` |
| `mdl_time_forecast.workflow` | `fc_model_forecast.workflow` |
| `mdl_time_refit.default` | `fc_model_refit.default` |
| `mdl_time_refit.model_fit` | `fc_model_refit.model_fit` |
| `mdl_time_refit.recursive` | `fc_model_refit.recursive` |
| `mdl_time_refit.recursive_panel` | `fc_model_refit.recursive_panel` |
| `mdl_time_refit.workflow` | `fc_model_refit.workflow` |
| `modeltime_accuracy.default` | `fc_accuracy.default` |
| `modeltime_accuracy.mdl_time_tbl` | `fc_accuracy.fc_tbl` |
| `modeltime_calibrate.default` | `fc_calibrate.default` |
| `modeltime_calibrate.mdl_time_tbl` | `fc_calibrate.fc_tbl` |
| `modeltime_calibrate.model_fit` | `fc_calibrate.model_fit` |
| `modeltime_calibrate.model_spec` | `fc_calibrate.model_spec` |
| `modeltime_calibrate.workflow` | `fc_calibrate.workflow` |
| `modeltime_forecast.default` | `fc_forecast.default` |
| `modeltime_forecast.mdl_time_tbl` | `fc_forecast.fc_tbl` |
| `modeltime_nested_forecast.nested_mdl_time` | `fc_nested_forecast.fc_nested_tbl` |
| `modeltime_nested_refit.nested_mdl_time` | `fc_nested_refit.fc_nested_tbl` |
| `modeltime_refit.mdl_time_tbl` | `fc_refit.fc_tbl` |
| `modeltime_residuals.default` | `fc_residuals.default` |
| `modeltime_residuals.mdl_time_tbl` | `fc_residuals.fc_tbl` |
| `modeltime_residuals_test.default` | `fc_residuals_test.default` |
| `modeltime_residuals_test.tbl_df` | `fc_residuals_test.tbl_df` |
| `pluck_modeltime_model.mdl_time_tbl` | `pluck_fc_model.fc_tbl` |
| `print.mdl_forecast_tbl` | `print.fc_forecast_tbl` |
| `print.mdl_nested_forecast_tbl` | `print.fc_nested_forecast_tbl` |
| `print.mdl_time_tbl` | `print.fc_tbl` |
| `print.modeltime_bridge` | `print.fc_bridge` |
| `print.nested_mdl_time` | `print.fc_nested_tbl` |
| `pull_modeltime_residuals.model_fit` | `pull_fc_residuals.model_fit` |
| `pull_modeltime_residuals.workflow` | `pull_fc_residuals.workflow` |
| `type_sum.mdl_time_tbl` | `type_sum.fc_tbl` |
| `update_model_description.mdl_time_tbl` | `update_model_description.fc_tbl` |
| `update_modeltime_model.mdl_time_tbl` | `update_fc_model.fc_tbl` |

### Internal functions and variables

| Old | New | Kind |
|---|---|---|
| `alert_modeltime_calibration` | `alert_fc_calibration` | internal |
| `as_modeltime_table_from_workflowset` | `as_fc_table_from_workflowset` | internal |
| `best_nested_modeltime_tbl` | `best_nested_fc_tbl` | internal variable |
| `combine_modeltime_table` | `combine_fc_table` | internal |
| `control_modeltime_objects` | `control_fc_objects` | internal |
| `has_mdl_time_refit_method` | `has_fc_model_refit_method` | internal |
| `local_modeltime_s3_method` | `local_fc_s3_method` | internal (tests) |
| `mdl_time_forecast_to_residuals` | `fc_model_forecast_to_residuals` | internal |
| `mdl_time_list` | `fc_list` | internal variable |
| `mdl_time_refit_xy` | `fc_model_refit_xy` | internal generic |
| `mdl_time_residuals_to_calibration` | `fc_residuals_to_calibration` | internal |
| `model_desc_modeltime_old_vec` | `model_desc_fc_old_vec` | internal variable |
| `modeltime_fit_workflowset_parallel` | `fc_fit_workflowset_parallel` | internal |
| `modeltime_fit_workflowset_sequential` | `fc_fit_workflowset_sequential` | internal |
| `modeltime_nested_fit_parallel` | `fc_nested_fit_parallel` | internal |
| `modeltime_nested_fit_sequential` | `fc_nested_fit_sequential` | internal |
| `modeltime_nested_forecast_parallel` | `fc_nested_forecast_parallel` | internal |
| `modeltime_nested_forecast_sequential` | `fc_nested_forecast_sequential` | internal |
| `modeltime_nested_refit_parallel` | `fc_nested_refit_parallel` | internal |
| `modeltime_nested_refit_sequential` | `fc_nested_refit_sequential` | internal |
| `plot_modeltime_forecast_multi` | `plot_fc_forecast_multi` | internal |
| `modeltime_refit_parallel` | `fc_refit_parallel` | internal |
| `modeltime_refit_sequential` | `fc_refit_sequential` | internal |
| `modeltime_tables_tbl` | `fc_tables_tbl` | internal variable |
| `modeltime_tbl` | `fc_table_obj` | internal variable |
| `modeltime_tbls` | `fc_tables_list` | internal variable |
| `nested_modeltime` | `nested_fc_object` | internal variable |
| `nested_modeltime_refit_tbl` | `nested_fc_refit_tbl` | internal variable |
| `nested_modeltime_tbl` | `nested_fc_table` | internal variable |
| `safe_modeltime_forecast` | `safe_fc_forecast` | internal |
| `safe_modeltime_forecast_map` | `safe_fc_forecast_map` | internal |
| `safe_modeltime_refit` | `safe_fc_refit` | internal |
| `validate_modeltime_calibration` | `validate_fc_calibration` | internal |
| `validate_modeltime_table_classes` | `validate_fc_table_classes` | internal |

### Collision fix in tests

Tests used `fc_refit` as a variable name; it now names the exported function,
so that variable became `fcst_refit`.

### Reserved for later phases (G and H)

| Upstream name | fcflow name |
|---|---|
| `modeltime_fit_resamples()` | `fc_fit_resamples()` |
| `modeltime_resample_accuracy()` | `fc_resample_accuracy()` |
| `plot_modeltime_resamples()` | `plot_fc_resamples()` |
| class `mdl_time_ensemble` | `fc_ensemble` |
| column `.resample_results` | `.resample_results` (unchanged) |

The ensemble subclasses of modeltime.ensemble (`mdl_time_ensemble_avg`,
`mdl_time_ensemble_wt`, `mdl_time_ensemble_model_spec` and their print
methods) have no row in the map; the leftover scan lists them as missed when
the ext sources are converted (run 2 fix round, `fix-r1/scan-mainren.tsv`).
H names them.

### Names that the backlog or the plan proposes for new code

| Backlog | Use |
|---|---|
| `modeltime_nested_calibrate()` | `fc_nested_calibrate()` (PLAN-v2 M2) |
| `bind_nested_modeltime()` | `bind_nested_fc()` (PLAN-v2 M2) |
| `.as_mdl_time_tbl` argument | `extract_nested_fc_table(.as_fc_table = TRUE)` (PLAN-v2 M2) |
| `modeltime_shrink()` | `fc_shrink()` (PLAN-v2 P3-11) |
| `assemble_modeltime_forecast()` (internal) | `assemble_fc_forecast()` (suggested; not in the map) |

### Names that stay

`control_refit()`, `control_fit_workflowset()`, `control_nested_fit()`,
`control_nested_refit()`, `control_nested_forecast()`, `parallel_start()`,
`parallel_stop()`, `recursive()`, `extend_timeseries()`,
`extract_nested_*()` other than the table one, `update_model_description()`,
`default_forecast_accuracy_metric_set()` and the other metric sets, every
parsnip model (`arima_reg()`, `exp_smoothing()`, `prophet_reg()` and the rest)
and its engines, the dials parameters, the `*_fit_impl()` and
`*_predict_impl()` functions, and `warn_positional_bridge_dates()`. The
upstream package names `modeltime.resample`, `modeltime.ensemble`,
`modeltime.gluonts` and `modeltime.h2o` stay as they are wherever they name
the upstream packages.

## Registry, strings and messages

- `parsnip::set_dependency(..., "modeltime")` became `"fcflow"`; tunable
  `pkg = "modeltime"` became `"fcflow"`.
- Every `parsnip::set_fit()` now passes `pkg = "fcflow"` (new in B: fitting
  without `library(fcflow)` failed with "could not find function").
- `control_fc_objects()` (was `control_modeltime_objects()`) takes the worker
  package from `utils::packageName()`.
- `R/zzz.R` `.onLoad` skips models that fcflow registered earlier and aborts
  when another package (upstream modeltime) registered them.
- Every `modeltime::` and `modeltime:::` in `R/` and `tests/` is `fcflow::`
  and `fcflow:::`; `asNamespace("modeltime")` is `asNamespace("fcflow")`.
- Prose and messages: "Modeltime Table" is "Model Table" (print headers
  `# Model Table` and `# Nested Model Table`). Messages, abort texts and print
  headers drop the package name ("All models failed calibration", "Models
  failed refit", "Could not update the model.", "The object must be trained
  on `.actual_data`."). Docs prose that names the package says fcflow, in
  lower case.
- NEWS.md: the development section is "fcflow (development version)" with a
  table of old and new names; the 1.3.5 history keeps the old names.
