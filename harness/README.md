# Results-equivalence harness and test runner (B0 port)

Ported from the P2 harness. The harness runs a fixed
set of scenarios and four edge-case matrices on a source tree, saves every
user-visible result, and compares two such snapshots value by value. It works
for modeltime trees now and for fcflow trees after the rename: the package
name is read from `DESCRIPTION`, and `compare.R --map` rewrites the old names
of a modeltime baseline so it can be compared with an fcflow tree.

The baseline is `<state>/main-snap/`, a snapshot of `main` that
`bootstrap.sh` makes (step 7) and records in `main-snap/_gate-base.txt`.
`<state>` is `$FCTOOLS_STATE`, by default
`${XDG_STATE_HOME:-$HOME/.local/state}/fcflow-tools` (see the top-level
README). Snapshots depend on the R version and the package versions, so the
baseline is not part of the tools branch: each machine makes its own.

In run 1 the baseline was made from `main` at 7ae1be1 (post-P2; tree
bc9b01e) with R 4.3.3 and the 2024 package library. A second run of the same
tree compared 15 of 15 identical with it, and the renamed dry-run tree
compared 15 of 15 identical with `--map=../rename-map.tsv`.

After B (the rename) every later phase compares against a baseline of the
renamed tree, made with a worker library that holds fcflow only, and without
`--map`. A modeltime baseline serves only the comparison of the rename
itself. In run 2 that baseline was made from `b-rename` at c0df56d (tree
efc1634) with `bootstrap.sh --baseline-only --main b-rename`: 195 s of
scenarios, about 205 s with the worker library. A second run compared 15 of
15 identical with it, and the run 1 modeltime baseline compared 15 of 15
identical with it under `--map=../rename-map.tsv` (no allow file). gate.sh
uses such a baseline as `main-snap` once `main` has the tree it was made
from; until then it snapshots the base itself.

The scenario files are still written for modeltime and converted on each
run (see "Package name and scenario conversion"). Converting them for good
changes the `scenario_files` hashes in `_run-info.rds`, so every baseline
and cached base snapshot must be made again after that change.

## Files

| File | Purpose |
|---|---|
| `snapshot.R` | `Rscript snapshot.R [--rename=FILE] [--map=FILE] <tree> <outdir> [scenario-regex]`: runs the scenarios on `<tree>` and writes `<outdir>/<scenario>.rds` |
| `scenarios.R` | Scenarios s01 to s09 (from P2). `SCENARIO_PACKAGE` says which package's function names they use |
| `matrices.R` | The four edge-case matrices m1 to m4 (JOBS.md section 8) |
| `compare.R` | `Rscript compare.R <dirA> <dirB> [--map=TSV] [--allow=FILE] [--strict-allow] [--rewrap \| --exact-text] [--common] [--max-diffs=N]` |
| `show.R` | `Rscript show.R <file.rds> [step-regex] [--values]`: prints one result for reading |
| `make-worker-lib.sh` | `make-worker-lib.sh <tree> <libdir>`: installs the tree's package into a fresh library for parallel workers |
| `run-tests.R` | The test runner: package name from DESCRIPTION, per-file timing, shards, `FCFLOW_QUICK_TESTS` |
| `<state>/main-snap/` | Baseline: snapshot of main, made by `bootstrap.sh`. `_gate-base.txt` names the tree it was made from, the `snapshot.R` it was made with and its mode (`full`, or `quick` for the matrices only), for gate.sh |

`test-times-main.tsv` (per-file test times on main, columns file and
seconds) is read from the harness folder when present; the tools branch does
not carry one, so the shards are balanced by the newest full suite in the
gate cache, else by file sizes.

## Running

Every R process goes through `rsafe.sh` (memory cap and the machine-wide
token pool). A full harness run holds up to 4 R processes at once (the
driver, one scenario process and, in s05_nested_par and s07_refit_par, 2
workers), about 1.4 GB in all; take 4 tokens. A run of sequential scenarios
only (for example `'^m'`, the matrices) holds 2.

```sh
T=<tools>                        # the folder that holds rsafe.sh and rename.R
H=$T/harness
STATE=${FCTOOLS_STATE:-${XDG_STATE_HOME:-$HOME/.local/state}/fcflow-tools}
TREE=<worktree or git archive copy>
OUT=<scratch>/snap-<name>        # a new folder per tree
LIB=<scratch>/worker-lib-<name>  # one worker library per tree

# 1. Worker library for the parallel scenarios (about 10 s). Rebuild it after
#    every change under R/ of the tree.
$T/rsafe.sh -n worker-lib -t 1 bash $H/make-worker-lib.sh $TREE $LIB

# 2. Snapshot (about 225 s)
LC_ALL=C.UTF-8 R_LIBS=$LIB $T/rsafe.sh -n harness -t 4 Rscript $H/snapshot.R $TREE $OUT

# 3. Compare with main (a few seconds)
$T/rsafe.sh -t 1 Rscript $H/compare.R $STATE/main-snap $OUT
#    after the rename, against the modeltime baseline:
$T/rsafe.sh -t 1 Rscript $H/compare.R $STATE/main-snap $OUT --map=$T/rename-map.tsv
#    with expected differences:
$T/rsafe.sh -t 1 Rscript $H/compare.R $STATE/main-snap $OUT --allow=<phase>-allow.tsv
```

Exit status: `snapshot.R` gives 0 when every selected scenario ran to the
end, 1 when a scenario failed outside its recorded steps (a crash, or the
worker-library check below), 2 for usage errors (including a failed scenario
conversion). Errors inside steps are part of the snapshot. `compare.R` gives 0
when every compared result is identical or its differences are allowed, 1
otherwise, 2 for usage errors.

A subset: `snapshot.R $TREE <outdir> '^m'` rewrites only those files in
`<outdir>`; compare it with `compare.R $STATE/main-snap <outdir> --common`.

`snapshot.R` refuses to write into a folder that holds a snapshot of another
tree (`<outdir>/_run-info.rds`). It does not stop a partial run of the same
tree from replacing files there, so never point it at `main-snap` except to
rebuild the baseline.

Rebuilding the baseline (after a merge to main, after B, or when the harness
changes): `bootstrap.sh` does it whenever `_gate-base.txt` names another tree
or another `snapshot.R`, or the R or package versions in `_run-info.rds`
differ from the R that runs it. To make only the baseline:

```sh
$T/bootstrap.sh --baseline-only [--main <rev>] [--quick-baseline]
```

It snapshots `git archive <main>` into `$STATE/main-snap.new` (with a fresh
worker library for the full mode) and replaces `main-snap` only when
`snapshot.R` exits with 0. To check that a baseline is stable, snapshot the
same tree a second time into another folder and compare the two: every
result must be identical.

## The harness in gate.sh

`gate.sh` runs the harness as its `harness` step (`--quick-harness`: the four
matrices only, 2 tokens; default: every scenario, 4 tokens, with the gate's
worker library). It compares the tree's snapshot with the base's:

- `main-snap` when `_gate-base.txt` names the base tree and the current
  `snapshot.R`, and the R version, the package versions (other than the
  trees' own packages) and the scenario files in `_run-info.rds` match the
  tree's snapshot;
- else a cached snapshot of the base tree (any earlier gate's snapshot of that
  tree, in `<gate cache>/snaps/`);
- else a new snapshot made from `git archive <base>` (with its own worker
  library), which is then cached.

`--map=rename-map.tsv` is added when the base's `DESCRIPTION` names another
package (the rename), and `--allow=<file>` when the gate gets `--allow`. With
`--quick-harness` the compare runs with `--common`. DIFFERENT or MISSING fail
the step; allow entries that matched nothing make it WARN. A rebuilt
`main-snap` without a new `_gate-base.txt` is never used by the gate (the
gate then snapshots the base itself), so write the file after each rebuild.

## Package name and scenario conversion

`snapshot.R` reads the package name from `<tree>/DESCRIPTION` and uses it for
the worker-library check and the run information; scenarios see it as
`.H$pkg`. The scenario files call the package's functions by name
(`modeltime_table()` today). `scenarios.R` says which package that is:

```r
SCENARIO_PACKAGE <- "modeltime"
```

When the tree is another package (fcflow while the scenarios still use
modeltime names), `snapshot.R` copies `scenarios.R` and `matrices.R` into
`<outdir>/_scenarios/pkg/R/`, runs `rename.R --pass=content --no-git` on that
copy with the rename map, checks that the converted `SCENARIO_PACKAGE` is the
tree's package, and runs the converted copy. The log is
`<outdir>/_logs/_scenarios-rename.log`; `_run-info.txt` records the sha256 of
the source and converted files. `--rename=FILE` and `--map=FILE` (or
`HARNESS_RENAME` and `HARNESS_MAP`) name the script and map; the defaults are
`../rename.R` and `../rename-map.tsv`. The conversion changes function names,
the class `mdl_time_ensemble` (to `fc_ensemble`), the S3 generic names given
to `registerS3method()`, `SCENARIO_PACKAGE` and comments; step names stay.

In B, run the rename script on `scenarios.R` and `matrices.R` themselves (the
same command on a folder holding them under `R/` with a modeltime
`DESCRIPTION`), then rebuild the baseline from the renamed main. From then on
no conversion happens. There is no reverse conversion: an fcflow harness
cannot snapshot a modeltime tree.

## compare.R

For each `<scenario>.rds`: `IDENTICAL`, `MISSING` (only on one side),
`ALLOWED` (every difference matches an allow entry) or `DIFFERENT`, with the
`waldo::compare()` output of each differing part of each step and whether
`all.equal(tolerance = 1e-12)` holds. `all.equal` TRUE means the difference
is floating-point only; it still counts. `sizes-*.rds` files and run times
are shown for information only.

`--map=TSV` rewrites the old names in A (the baseline) the way `rename.R`
rewrites the sources, then compares:

- `word` rows, plus the paths of `file` rows, are matched as tokens: an old
  name with no letter, digit or underscore next to it (`.`, `$`, `/` and
  `::` count as boundaries), longest first. They apply to class attributes,
  attribute names, names (columns, list elements, step names), character
  values, factor levels and condition text.
- `prose` rows apply to text only (character values and conditions), not to
  classes and names. `rstring` rows apply only to a character value equal to
  the old string.
- `keep` rows are masked first (`modeltime.resample::...` stays); a line of
  text that matches a `keepline` row is left as it is. `collision`, `none`
  and `file` rows (other than their paths) are not used.
- A map without a `scope` column is read as `word` rows.

With `--map`, condition text (warnings, messages, errors) is compared with
every run of white space made one space, on both sides. cli wraps condition
messages at 80 columns, so names of another length move the line breaks
(`modeltime_calibrate()` is 7 characters longer than `fc_calibrate()`). The
first comparison of the renamed dry-run tree found 13 steps that differed
only there. `--exact-text` turns this off; `--rewrap` turns it on without a
map. Character values are always compared exactly.

`--allow=FILE` lists the expected differences of a phase (M1 P3-3 and P3-7,
I1 multi-level intervals and others), tab separated, with a header line:

```
scenario	step	part	reason
# P3-3: conformal intervals now use the n+1 quantile
s0[1-3]_.*	forecast_.*	value	P3-3 changes interval widths
m1_columns	single/\.conf_lo:forecast	error,value	P3-7 renames the user column instead of failing
s01_single_series	new_entry_.*	missing	step added by the phase
s03_failures	-	other_warnings	P3-x adds a warning outside steps
```

- `scenario` and `step` are regular expressions matched against the whole
  name. `step` is `-` for the scenario-level parts and for a scenario file
  missing on one side.
- `part` is a comma list of `value`, `warnings`, `messages`, `error`,
  `normalized`, `missing` (a step or file present on one side only),
  `scenario_error`, `other_warnings`, `other_messages`, or `*`.
- `reason` is required.

A step is ALLOWED when every one of its differing parts is matched; its
details are still printed, with the reason, so that a reviewer checks them.
Entries that matched no difference, in a scenario that was compared, are
listed as unused; `--strict-allow` makes them fail the comparison (the
expected change did not happen). A malformed allow file (unknown part,
missing reason, bad regex) exits with 2.

## Scenarios

Times are for one scenario process (about 5 s of it is start-up), from the
baseline run on this machine (4 CPUs shared with another agent). Full run:
222 to 225 s in three runs (two of main, one of the renamed tree).

| Scenario | Steps | Time | What it runs |
|---|---|---|---|
| `s01_single_series` | 35 | 14 s | M750: auto_arima, ets, prophet, lm workflow, snaive, window. Calibrate, accuracy (default, custom, extended metric sets, `new_data`), gt and reactable tables, residuals and tests, forecasts (keep_data, conformal_split, 80 percent, calibration data), refit, forecasts with `h`, log outcomes |
| `s02_panel` | 42 | 9 s | walmart, 7 ids: global lm and xgboost, grouped snaive and window. Calibrate global and by id, accuracy by id, forecasts with `conf_by_id`, grouped predictions in several row orders, unknown ids, refit |
| `s03_failures` | 33 | 7 s | Models that need a regressor: some or all fail, zero-row `new_data`, uncalibrated tables, NA actuals, input errors |
| `s04_custom_class` | 15 | 8 s | A mean ensemble class registered with `registerS3method()` (stand-in for an extension package) |
| `s05_nested_seq` | 17 | 10 s | Nested fit, select best, refit, forecast, error and best-model reports |
| `s05_nested_par` | 17 | 31 s | The same with `allow_par = TRUE, cores = 2`. Needs `R_LIBS` |
| `s06_recursive` | 16 | 12 s | Recursive lm model_fit and workflow, single series and panel |
| `s07_refit_seq` | 14 | 12 s | Refit of the s01 models plus xgboost, calibrated and uncalibrated |
| `s07_refit_par` | 14 | 25 s | The same with `control_refit(allow_par = TRUE, cores = 2)`. Needs `R_LIBS` |
| `s08_workflowset` | 4 | 7 s | `modeltime_fit_workflowset()` of 2 recipes x 3 models |
| `s09_fitted_objects` | 62 | 31 to 35 s | Objects P2-8 slims: predictions before and after `saveRDS()`/`readRDS()`, sizes |
| `m1_columns` | 552 | 25 s | Column-name collisions |
| `m2_calendars` | 89 | 14 s | Calendars |
| `m3_id_types` | 80 | 10 s | Id types |
| `m4_failures` | 70 | 10 s | Failure cases |

The s01 to s09 details, the parallel-library check and the seeds follow
the P2 harness: parallel scenarios need `R_LIBS` with a worker library, and
every scenario sets its own seeds.

### The edge-case matrices

Each matrix is one scenario; each cell records the four entry points as
`<cell>:calibrate` (with `quiet = FALSE`, so the causes of failures are
kept), `<cell>:accuracy`, `<cell>:forecast` (test rows, with `actual_data`
and `keep_data = TRUE`), `<cell>:forecast_plain` (test rows alone, without
`actual_data` or `keep_data`, so that a zero-row `new_data` reaches the
zero-row branch of the forecast code), `<cell>:refit` and
`<cell>:forecast_refit` (future rows or `h`). Panel cells use `id`, `acc_by_id = TRUE` and `conf_by_id =
TRUE`. The data are small synthetic series built from fixed seeds; the
models are lm, naive, snaive, window and ets.

- `m1_columns`: user data holding a column named like one that R/ creates
  (from JOBS.md section 8 and a scan of R/ for column names made by dplyr
  verbs, `tibble()` and strings: `idx`, `.conf_lo`, `.conf_hi`, `.value`,
  `..rowid`, `s`, `q_val`, `conf_interval`, `.set`, `x`, `.model_id`,
  `.key`, `.index`, `.pred_res`, `.nested.col`, `value.x` and 50 more). 66
  names on a single series (lm, snaive) plus a baseline cell without an
  extra column, 23 of them also on a 2-id panel (lm, grouped window). The column is in the test, actual,
  refit and future data. From I1 on, add `.conf_lo_80` and `.conf_hi_95`.
- `m2_calendars`: daily, business day, 6-day week, weekly, semi-monthly,
  dekadal, monthly, intraday sessions (8 hours on business days), each with
  lm, snaive and ets on automatic periods and a forecast with `h = 10` after
  the refit; and a ragged weekly panel (3 ids with different starts and
  ends, lm and grouped window).
- `m3_id_types`: character, factor (with an unused level), integer, double
  and renamed (`store`) ids; a series with one row; a series with only NA
  values; rows for an unknown id in the forecast data. Each also records
  global accuracy.
- `m4_failures`: some models fail (data without the regressor), every model
  fails, zero rows at every entry point, NA actuals in the calibration and
  refit data, and a refit whose data lack the regressor; on a single series
  and on a 2-id panel.

What the matrices show on main 7ae1be1 (recorded in the baseline as they
are; these are findings for later phases, not harness errors):

- Column collisions: user columns named `.conf_lo`, `.conf_hi`, `.value`,
  `.model_id`, `.model_desc` or `.key` make `modeltime_forecast(keep_data =
  TRUE)` fail; with `conf_by_id = TRUE` (panel) `.conf_lo`, `.conf_hi`,
  `.value`, `.model_id`, `.key` and `.index` fail even without `keep_data`.
  `.index` on a single series gives a warning and drops the user column;
  `.nested.col` is dropped silently. A `.pred_res` column makes every model
  fail calibration.
- Zero rows: `modeltime_forecast()` with a zero-row `new_data` and no
  `actual_data` fails with "Column `.value` doesn't exist" on a single
  series and on a panel (`forecast_plain` of the `zero_rows` cells).
- Calendars, forecast with `h` after the refit: for semi-monthly and
  dekadal data all 10 future dates are one repeated date before the last
  training date (2021-12-08 after 2021-12-15; 2020-12-11 after 2020-12-21),
  and snaive warns. Business-day and 6-day-week futures include weekend
  days; intraday futures run hourly through the night.
- Id types: a series with one row (not in the training data) or with only
  NA values makes the grouped window model fail calibration as a whole
  ("factor id has new levels"); accuracy by id then falls back to global
  accuracy with a warning that the id column was not detected, and the lm
  model's metrics become NA because `mase()` fails on the short series.

## What is saved

As in P2: each `<scenario>.rds` holds `scenario`, `steps` (each with
`value`, `warnings`, `messages`, `error`, `normalized`), `scenario_error`,
`other_warnings` and `other_messages`. Fitted models are never saved; the
`.model` column becomes the model's classes, environments and functions
become text, `time_elapsed` becomes a placeholder, condition text loses ANSI
colours and elapsed times. New in the port: the paths of the tree and of the
output folder in condition text become `<tree>` and `<outdir>`, so a
baseline and a branch in other folders compare equal.

Each scenario runs in its own R process with `LC_ALL=C.UTF-8`, `TZ=UTC`,
`OMP_THREAD_LIMIT=1`, `TMPDIR=<outdir>/_tmp`, `options(width = 80,
cli.unicode = FALSE, cli.num_colors = 1)`, progress bars off, and rlang's
once-per-session conditions shown every time.

## make-worker-lib.sh

Reads the package name and version from `<tree>/DESCRIPTION` and installs
the tree into a fresh `<libdir>`:

- It empties `<libdir>` first, but only when the folder does not exist, is
  empty, or holds `.worker-lib` (made by this script), so a wrong path can
  not wipe another library.
- After the install the library must hold exactly the tree's package, with
  the tree's version; otherwise it exits with 1. An old modeltime next to
  fcflow can therefore never let the workers pass.
- `.worker-lib` records the package, version, tree, origin (git commit, or
  plain copy) and a hash of R/.
- It warns when a copy of the package, or of modeltime or fcflow, is
  installed in a library that workers reach when `R_LIBS` is not set (none
  on this machine today).

`snapshot.R` checks the installed code against the loaded tree before each
parallel scenario (deparsed functions), as in P2.

## run-tests.R

```sh
LC_ALL=C.UTF-8 R_LIBS=<worker-lib> TEST_WORKDIR=<scratch>/testrun \
  $T/rsafe.sh -w 2 Rscript $H/run-tests.R --tree=<tree> [options] [filter-regex]
```

- The tree: `--tree=DIR`, else `TEST_TREE`, else the line
  `repo <- "/home/user/forecast"`, which gate.sh rewrites with sed. The
  package name comes from DESCRIPTION; the packages to attach come from the
  `library()` calls in `tests/testthat.R`.
- Per-file timing: after the counts, the time per file and the 15 slowest
  tests. `--times-out=TSV` writes the per-file times there and the per-test
  times to `<name>-tests.tsv`.
- Shards: `--shard=K/N` runs shard K of N. Files that start workers go to
  shard 1, the others, longest first, to the shard with the least time so
  far, using `--times=TSV` (default `test-times-main.tsv` next to the
  runner when present, else file sizes).
  `--list` prints the selected files with their weights and stops. A file
  starts workers when it sets `allow_par` to TRUE or an expression, or calls
  `parallel_start()`, `makeCluster()`, `registerDo*()`, `plan()` or
  `multisession`. On main: 8 such files; the split is 13 files (201 s of
  tests, run with `rsafe.sh -w 2`) and 34 files (201 s, 1 token).
- A filtered or sharded run attaches the packages that the skipped earlier
  test files attach (`test-algo-arima_boost-Arima.R` attaches lubridate,
  and later files call `month()` and `wday()`). Without this, shard 1 had 4
  errors; the old runner has the same problem with a filter such as
  `seasonal_reg_tbats`.
- `--quick` sets `FCFLOW_QUICK_TESTS=true` for the tests, so that tests
  guarded by `skip_if_quick()` (the helper of run 3 step 0) are skipped. Until
  a tree has the helper, the runner says that quick mode skips nothing.
- `--status` exits with 1 when a test fails or errors. The output keeps the
  COUNTS line that gate.sh parses, and the results stay in `df` for the code
  gate.sh appends.

Shard runs on main 7ae1be1, one after the other, with the time-balanced
split: shard 1 (13 files) 151 tests, 856 expectations, 200 s, at most 3 R
processes; shard 2 (34 files) 192 tests, 1903 expectations, 189 s, 1 R
process. Together the 343 tests with 0 failures, warnings and skips; side by
side the suite takes about 200 s instead of about 390 s. (The first pair of
runs, split by file size, took 264 s and 151 s.) The slowest tests are in
`test-p1-parallel-nested.R` (21, 14, 12 and 12 s), `test-algo-adam_reg-Adam.R`
(18 s), `test-fit_workflowsets.R` (17 s) and
`test-modeltime_table-forecast-accuracy-refitting.R` (13 s).

gate.sh uses this runner and `make-worker-lib.sh` by default
(`GATE_RUN_TESTS` and `GATE_MAKE_WORKER_LIB` name others). With `--shards 2`
it runs the runner twice, `--shard=1/2` with 3 tokens and `--shard=2/2` with
1, so the split above (the files that start workers, `test-p2-forecast-core.R`
with `allow_par = cores > 1` among them, in shard 1) and the attaching of
packages for a subset apply to the gate too. The times come from the newest
unfiltered suite in the gate cache, else from `test-times-main.tsv` when
present, else from file sizes. The old
gate split the shards itself with the pattern `allow_par *= *TRUE|...`, which
put `test-p2-forecast-core.R` in the 1-token shard, and ran the old runner,
which stops on a renamed tree ("there is no package called modeltime").

## Not covered

- Printed output (`print()` of tables and models) and plots.
- CI's R 4.6.2 with current CRAN packages: snapshots are only comparable on
  the same machine and package versions.
- The nested entry points are in s05 only, not in the matrices.
- Exact error calls of internal functions are part of the error text; the
  map rewrites renamed internal function names in them.
