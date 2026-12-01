# fcflow work plan, version 2

Done: P0 (PR 1), P1 (PR 2), CI test fix (PR 3). P2 on branch p2, being finished.
This replaces scratchpad/PLAN.md. Lines starting with "Change:" mark a difference from PLAN.md and give the reason.
How each run is executed (templates, guards, caches, CI, hosts to allow) is in JOBS.md next to this file.
Analyst reports behind this plan: plan-review/analysts/*.json, plus features-backlog-JKLMN-notes.txt and rename-map-draft.tsv.
Version 2.1 applies the critic review. The section "Critic review" at the end lists what changed and the issues not applied, with reasons.

## Order at a glance

| Run | Phases (lanes) | Needs first | Independent lanes | Agent-hours | Wall time |
|---|---|---|---|---|---|
| 0 | A: merge P2. Owner: decision memo 1, settings, environment | - | - | 0 | owner |
| 1 | C0 CI first; B0 tooling outside the repo | A merged, memo 1 | 2 | 8-13 | 5-11 h |
| 2 | B rename (scripted) | C0 merged, B0, memo 1 | 1 | 5-8 | 4-7 h |
| 3 | Step 0 shared test edits; then C2 packaging, M1 bug batch, N1 tests and cleanup | B merged, memo 2 | 3 after step 0 | 18-26 | 11-18 h |
| 4 | S shared helpers; then D Brown followed by J1 engines; E fc_check_data; R recursive loop | run 3 merged, memo 2 | 3 after S | 22-33 | 13-22 h |
| 5 | F tailor (F1, F2); prep lane for G and H | run 4 merged, current R library, memo 3 | 2 | 16-26 | 11-22 h |
| 6 | G resampling; M2 nested helpers | run 5 merged, memo 3 | 2 | 17-23 | 11-19 h |
| 7 | H ensembles (H1, then H2); I1 interval levels | run 6 merged | 2 | 26-39 | 17-33 h |
| 8 | I2 horizon intervals and scores; L1 point reconciliation | run 7 merged, memo 4 | 2 | 28-39 | 19-33 h |
| 9 | K direct multi-step; L2 reconciled intervals; J2 skill scores | run 8 merged | 3 | 15-23 | 9-15 h |
| 10 | N2 docs and remaining cleanup; P3-11 (measure first) | all features merged | 2 | 8-16 | 5-13 h |

How the wall time is computed. Agent-hours are the analysts' figures at about 1 hour per step, adjusted for the items moved in version 2.1. Wall time uses measured slot use, not a target:
- Runs with 1 or 2 independent lanes: 60-75 percent of 2 slots. P2 measured 60 percent with an owner-requested 2.76 h pause and 75 percent without it; P1 design-integrate measured 62 percent.
- Runs with 3 or more independent lanes: 75-85 percent. P1 review-remaining reached 98 percent with 4 lanes in a pipeline.
- Low end: agent-hours / (2 x the high rate). High end: agent-hours / (2 x the low rate). Never shorter than the longest lane's chain of steps.

Totals: about 165-245 agent-hours and 105-195 hours of workflow time from the table. JOBS.md changes save about 10-20 percent net, re-derived from the P2 timings: the gate cache about 10 percent, verify folded into the fixer about 5 percent, fewer rounds about 5-10 percent, less the new costs (bootstrap, merger and CI agents, a Design follow-up step per phase, the matrices and the second-library gate, about 5-8 percent). That gives roughly 130-220 agent-hours and 85-175 hours of workflow time. Add 0.5-1.5 h of in-run CI waits per run, and owner time at each of the 10 handovers (memo answers, PR review and merge), which only the owner can shorten. Re-measure the gate after B0 and the first two runs, and replan with those numbers. One workflow runs at a time.

How runs and PRs connect:
- Each run starts from main with the previous run's PRs merged. The owner's merge is a hard stop between runs and is part of the timeline.
- Inside a run, lanes branch from the run branch (for example run 4's lanes branch after S lands on it) and merge back into it. Default (memo 18): one PR per run, from the run branch. If the owner prefers one PR per phase, they are stacked with a merge order fixed per run (for example run 4: S and D first, then E, J1 and R rebased onto main by script), and the owner merges them in that order.
- The result JSON records each PR's base SHA and head SHA.
- B's "freeze every other branch" means run 3 cannot start until B is merged.
- Change: PLAN.md gives every phase its own PR. The recommended default is one PR per run, with each phase still on its own branch and its own review rounds. Reason: lanes in one run depend on each other (E and J1 branch after S, J1 after D), so per-phase PRs would carry each other's commits or need a strict merge order, and per-phase PRs cost about twice the CI minutes (JOBS.md section 10). The owner decides in memo 18.

Fallback schedule if the current R library does not exist by run 5 (memo 3, item 20). F moves after H. Runs 1-4 and 8-10 do not change.

| Run | Phases (lanes) | Needs first | Agent-hours | Wall time |
|---|---|---|---|---|
| 5f | G resampling (patched-floor fidelity harness); M2 nested helpers; prep lane for G and H | run 4 merged, memo 3 | 19-27 | 11-18 h |
| 6f | H ensembles (H1, then H2); I1 interval levels | run 5f merged | 26-39 | 17-33 h |
| 7f | F tailor (F1, F2), each test iteration a CI run; spec drafts for memo 4 beside it | run 6f merged, memo 3 | 16-25 | 15-30 h (CI waits of 20-40 min per test iteration) |

In the fallback, G and H route through fc_model_refit and fc_model_forecast, so F checks them in run 7f. F never runs in parallel with I or K in either schedule.

Change: C is split into C0 (before B) and C2 (after B). Reason: B touches every help file, NAMESPACE and vignette. Today nothing on CI checks those, and local checks skip vignettes. C0 makes B's PR the first one checked by R CMD check on current CRAN.
Change: M and N are split by timing instead of waiting until the end. Reason: P3-12 and P3-13 are wrong results on main in the same entry points F, G and I edit. P4-12 and P4-16 guard the interval code I rewrites.
Change: F moves before G only if the current R library exists (see F). Reason: F cannot be tested locally without workflows >= 1.3.0 and tailor.
Change: K and the interval part of L move after I2. Reason: K needs the horizon index and per-horizon intervals from I2, and the model-class contract from H. L's point methods need only S and residuals, so L1 runs beside I2 in run 8.
Change: the recursive loop becomes pluggable once, in run 4 (lane R), before F, H1 and K use it. Reason: F's per-step tailor and H1's recursive ensembles would otherwise edit predict_recursive_* twice, each with its own review rounds.
Change: I1 moves from run 6 to run 7, after M2 merges. Reason: both edit the nested forecast attributes and extractors, and run 7 had only one lane chain.

## Phases

### A. P2 performance (running)
- Goal: merge p2 into main with CI green, then close every p2 worktree and branch.
- After merge: rebuild the harness baseline on post-P2 main. Every later phase branches from post-P2 main.
- Ships as: the P2 PR (owner).

### C0. CI first (P4-1, P4-6, part of P4-2)
- Goal: PRs get an R CMD check on current CRAN before the rename.
- Edits:
  - Replace .github/workflows R-CMD-check.yaml, test-coverage.yaml and pkgdown.yaml with the drafts in plan-review/ci/proposed/. The drafts set these jobs by event:
    - PR: "check (ubuntu, release)" with tests and examples but no vignettes, and "roxygen up to date".
    - Push to main: a full check with vignettes (skipped on an already green tree, below).
    - Weekly: release and oldrel-1, and coverage.
    - Manual dispatch on any branch: set = pr | full | matrix | all-os.
    - All jobs: permissions contents: read, concurrency groups, timeouts, cache: always. No Python, Java or Spark steps.
    - The concurrency group includes the dispatch input (`-${{ inputs.set || 'auto' }}`), so a set = pr dispatch does not cancel a set = full dispatch on the same branch. The top-level env sets NOT_CRAN: true. Both are now in the draft.
    - "roxygen up to date" fails only when NAMESPACE differs or when the list of Rd file names differs. It installs all Suggests (roxygen needs them to resolve links such as smooth::adam, gt, reactable and workflowsets, and @inheritParams prophet::prophet after C2), and uploads the man/ text diff as an artifact without failing. It is not a required check. Reason: inherited Rd text depends on the installed versions of other packages (see the roxygen sync below).
    - The push-to-main full check is skipped when a set = full dispatch already passed on the same tree (the job compares HEAD^{tree} with the head commit tree of the last green full dispatch, read with gh api). Coverage runs weekly and on dispatch, not on every push to main.
  - Before relying on actions/checkout@v5 and upload-artifact@v6, confirm both versions on their release pages.
  - Delete pr-commands.yaml (P4-6).
  - Seven vignettes call library(tidyverse), which DESCRIPTION does not declare. Replace it with the packages actually used (dplyr, tidyr, ggplot2, purrr, lubridate, stringr, tibble). Without this fix, the full check and the pkgdown build fail at the first chunk.
  - Roxygen drift sync, NAMESPACE only:
    - Change the roxygen comments so the hand edits made to Rd files in P0 to P2 survive, and regenerate NAMESPACE with roxygen2 7.3.3 (the RoxygenNote version).
    - Do not regenerate man/ with the 2024 library. 19 uses of @inheritParams parsnip::predict.model_fit render the object param from the installed parsnip: 18 Rd files on main carry parsnip 1.3+ text, and local parsnip 1.2.1 would flip them to "An object of class model_fit" (checked with tools::Rd_db), and CI on current CRAN would flip them back.
    - man/ is regenerated once with the current library (B0's, if the hosts are approved). Without it, B step 7 regenerates man/ locally and the docs job's man/ diff is informational.
    - Optional, if C0 has time (otherwise N2): replace the 41 cross-package @inheritParams (parsnip 25, forecast 6, dials 5, timetk 2, prophet 2, stats 1) with local @param text, so man/ no longer depends on other packages' versions.
    - Reword the two lines that say workflowsets::workflow_set made the object in R/modeltime-fit-workflowset.R (roxygen and the abort text) to "created with workflowsets::workflow_set()", so later edits near them pass the commit guard.
    - Commit it as "Sync roxygen comments with the Rd files".
  - Inventory: the main session pushes the branch and dispatches the new R-CMD-check with set = full on it (agents do not push or dispatch). Fix what the first current-CRAN check reports (examples, vignettes, codoc). Only small fixes belong here.
- Change: do not dispatch the existing R-CMD-check.yaml for the inventory, as one analyst suggested. Reason: it installs Spark (37 min per job) and runs macOS. One dispatch costs about 650 Linux-equivalent minutes, a third of the Free plan's month. Dispatching the new file on the C0 branch gives the same inventory.
- Change: P4-1's "add i to globalVariables" is already done on main (R/00_global_variables.R). "Enable the workflow" now means PR triggers.
- Change: P4-1 asks for release, devel, oldrel-1 and macOS checks. The weekly run covers release and oldrel-1; devel, macOS and Windows run only on manual dispatch (set = matrix or all-os). Reason: cost. macOS minutes are billed at about 10 times Linux on a private repo, and devel adds about 25 min per run on the Free plan's 2,000 minutes.
- Note: an analyst worried that skip_on_cran tests would not run in the PR check. The CI log shows setup-r already sets NOT_CRAN=true. The PR check runs them; the draft now also sets NOT_CRAN in env.
- Scripted: the YAML (drafts exist) and the vignette library swap. Judgment: fixes for first-check failures.
- Review: one CI and security lens (triggers, permissions, token use, cost). The gate is a green PR check plus one dispatched full run, matched to the pushed commit (JOBS.md section 10).
- Estimate: 3-5 agent-hours plus 2-4 CI iterations of 15-25 min.
- Ships as: branch c0-ci, PR "Check pull requests with R CMD check".

### B0. Tooling, outside the repo (runs beside C0)
- Goal: the scripts that make B and every later phase cheap and checkable. Details in JOBS.md, section "Scripts".
- Edits (none in the repo):
  - Tools library: install roxygen2 7.3.3 from Posit Package Manager once the host is allowed. Until then, copy it from scratchpad/p1/review-p1-r2-both/roxlib (the only copy; /tmp can be reclaimed). Public GitHub works over git (checked: git ls-remote of r-lib/roxygen2 and tidymodels/tailor), so a source rebuild is the last fallback. apt offers only 7.3.1, which would rewrite RoxygenNote.
  - Rename script plus the frozen map: an idempotent R script that rewrites tokens found with getParseData() in R files, plus word-boundary regex for Rd, Rmd, md and yml, longest token first. The rule, exactly:
    - Rewrite modeltime:: and modeltime::: to fcflow:: and fcflow::: everywhere, in R/ and in tests. On post-P2 code, R/ has 14 such uses (for example modeltime::parse_index_from_data and modeltime::new_modeltime_bridge in R/parsnip-exp_smoothing.R), and a package that calls itself under a name that is not installed fails to fit.
    - Leave alone only the tokens modeltime.resample and modeltime.ensemble, the upstream attribution text, and the NEWS sections for 1.3.5 and earlier.
    - Dry-run it on post-P2 main and keep the diff for review.
  - The leftover scan prints its counts from the post-P2 tree (files touched, modeltime:: uses, test files). Do not write fixed counts into prompts; the counts in B below were taken before P2 and are already stale (P2 has 68 R files, 46 test files plus setup.R, and 61 modeltime:: uses in tests).
  - Harness port:
    - snapshot.R reads the package name from DESCRIPTION.
    - compare.R takes --map=<tsv> and rewrites old names in the baseline (classes, attributes, names, strings, condition text) before identical().
    - Apply the rename script to scenarios.R.
  - Add four edge-case matrices to the harness: column-name collisions, calendars, id types, failure cases.
  - Ported runners: env/run-tests.R and make-worker-lib.sh read the package name. They gain per-file timing, two shards and FCFLOW_QUICK_TESTS.
  - gate.sh, guard.sh, git hooks (if the owner approves), news.R, dupdefs.R and pkgdown-index.R.
  - If the hosts are approved, the current R library (R 4.6.2 and current CRAN).
- Estimate: 5-8 agent-hours.

### B. Rename to fcflow (keeps the owner's decisions: fcflow, fc_ prefix, no aliases)
- Goal: the package, its API and its docs use fcflow names, with identical results under the name map.
- Starts when: A and C0 are merged and memo 1 is answered. Freeze every other branch until B lands. B touches most R and test files; the leftover scan prints the exact counts from the post-P2 tree.
- Edits, one commit each, in this order:
  1. File moves only (git mv), so git keeps rename detection: R/modeltime-*.R, R/helpers-modeltime_*.R, R/nested-modeltime*.R, R/utils-is_modeltime.R, the 6 tests/testthat/*modeltime*.R files and 4 vignettes. There is no Collate field; the analyst checked that the alphabetical load order stays safe.
     The same commit renames the seven P1 and P2 test files by topic, so run 3's lanes never rename files another lane edits. There are no p0 test files.
     - test-p1-accuracy-helpers.R to test-accuracy-table-helpers.R
     - test-p1-engines.R to test-engines.R
     - test-p1-forecast-core.R to test-forecast-core.R
     - test-p1-parallel-nested.R to test-parallel-nested.R (split by topic in run 3, step 0)
     - test-p1-recursive.R to test-recursive-refit.R
     - test-p2-forecast-core.R to test-forecast-intervals.R
     - test-p2-refit-memory.R to test-refit-memory.R
     Record these in the rename map.
  2. Scripted rename with the frozen map (127 tokens in the draft, 30 exports). It covers:
     - Classes and every S3 method keyed on them: mdl_time_tbl to fc_tbl, plus print, type_sum and update_model_description methods.
     - Generics: mdl_time_forecast, mdl_time_refit and mdl_time_refit_xy become fc_model_*.
     - Internals: about 45.
     - Strings: rlang frequency ids, the attributes modeltime_id_cols and modeltime_refit, the nested column .modeltime_tables, cli help links, print headers, abort texts, and getS3method("mdl_time_refit", ...).
     - R/: every modeltime:: and modeltime::: call (14 on post-P2 code) becomes fcflow:: and fcflow:::.
     - Tests: testthat.R, every modeltime::: and modeltime:: use (61 on post-P2 code), asNamespace("modeltime"), rd_arguments(...), and class strings.
  3. Registry fixes:
     - set_dependency(..., "modeltime") becomes "fcflow" (about 25 calls).
     - tunable pkg = "modeltime" becomes "fcflow".
     - required_pkgs in control_modeltime_objects() uses utils::packageName().
     - Add pkg = "fcflow" to all 21 set_fit() registrations.
     Change: the set_fit fix is a new bug that is not in the backlog. Fitting without library(modeltime) fails with "could not find function theta_fit_impl" (checked). Add a test that fits with the package unattached.
  4. zzz.R coexistence (P4-4, moved here from N). .onLoad skips only fcflow's own earlier registrations. It aborts with a clear message when another package (upstream modeltime) registered the same models.
     Change: P4-4 is the .onLoad reload guard, not docs as PLAN.md listed it. The rename creates the clash when modeltime and fcflow load in one session.
  5. Drop the duplicate exports pull_modeltime_model and update_modeltime_description instead of renaming them, as "no aliases" implies. Delete the commented-out modeltime_refit_xy.mdl_time_tbl and fix the typo mdl_time_ensmble.
  6. data/m750_models.rda holds an mdl_time_tbl (checked) with ARIMA, PROPHET and GLMNET models. Rewrite its class attributes with the map, so B's results stay identical under the map. Gate: loading it must not load a namespace named modeltime. The data-raw script and the regeneration move to C2 (P4-11), where prophet leaves Imports.
     Change: PLAN.md does not mention datasets.
  7. Regenerate NAMESPACE and man/ with roxygen2 7.3.3, on the current library if it exists (see C0's roxygen sync).
  8. Prose and metadata:
     - DESCRIPTION: Package fcflow, Version 0.1.0.9000 (P4-5), new Title and Description, and URL and BugReports if the repo is renamed.
     - fcflow.Rproj, .Rbuildignore and .gitignore.
     - README.Rmd and README.md: title, install text, and the P4-8 wording fix (moved here because the README is rewritten anyway).
     - Vignette names and VignetteIndexEntry titles. _pkgdown.yml topics and articles.
     - Drop the github.io URL unless the owner publishes a site.
     - Remove mentions of the upstream extension packages.
     - NEWS.md: an "fcflow (development version)" section saying fcflow starts from modeltime 1.3.5 (Business Science, MIT), a table of old and new names, and two notes: objects saved with modeltime cannot be read, and the two packages cannot be loaded in one session. Do not rewrite the 1.3.5 history. LICENSE files stay as they are.
       The leftover scan covers NEWS.md, README, .github/ and inst/, so text that keeps old names on purpose must be marked: put the name table between a `<!-- rename:off -->` line and a `<!-- rename:on -->` line, and end a single line that names modeltime (the "objects saved with modeltime" note) with `<!-- rename:keep -->`. "fcflow starts from modeltime 1.3.5" passes as it is (a keepline row).
- The map reserves names for G and H now: fc_fit_resamples, fc_resample_accuracy, plot_fc_resamples, the fc_ensemble class and the .resample_results column. Names without "modeltime" keep their names (control_*, parallel_start, recursive, extend_timeseries, extract_nested_*). Record that in the map.
- Change: PLAN.md's list ("Options, message ids, docs ...") missed the registry strings, class and attribute strings, the worker package list, file renames, the dataset and the tooling port. The package defines no options.
- Scripted gates (the main review):
  - A leftover scan for modeltime, mdl_time, mdl_forecast and Modeltime, against an allowlist.
  - The export set equals the mapped old export set.
  - methods(class = new) on the branch equals methods(class = old) on main.
  - After load_all, every parsnip dependency and tunable pkg is fcflow.
  - No collisions with existing identifiers. Tests already use fc_refit, fc_h and others as variables.
  - The mapped harness, including s05_nested_par and s07_refit_par with an fcflow-only worker library, is identical except for listed prose message changes.
  - R CMD check, the full suite with 0 failures and 0 warnings, and a green CI check.
- Judgment (agent drafts, owner signs off): the map, the prose term for "Modeltime Table", Title and Description, the README, NEWS and vignette text.
- Review: one round, two lenses in parallel:
  1. Completeness: rerun the gates; read registry, dispatch, worker and Rd paths.
  2. User-facing names and prose. The owner should skim this one.
  Then a fixer. A second round only if round 1 finds misses in code.
- Estimate: 5-8 agent-hours (B0 counted separately).
- Ships as: branch b-rename, PR "Rename the package to fcflow".
- After B: rebuild the harness baseline. Add an old-to-new path and identifier map next to review/backlog.md, whose file:line references are stale. Update brown/SPEC.md and every workflow prompt to fc names.

### Run 3, step 0. Shared scripted test edits (before the lanes branch)
- Goal: every bulk edit to existing test files lands once, on the run branch, before C2, M1 and N1 branch off. After this step, N1 is the only lane that edits existing test files; M1 and C2 put their new tests in new files named by topic. Reason: a file split or a sed pass cannot be merged with edits made to the same lines in another lane.
- Edits, scripted, one commit each:
  - Split tests/testthat/test-parallel-nested.R (renamed in B) by topic: parallel backends and teardown (P1-1, P1-5, P1-41), seeds and sequential against parallel (P1-20), nested logging and settings (P1-21, P1-22, P1-23, P1-31, P1-33, P1-46, P1-47, P1-48).
  - P4-16: the third positional argument of expect_equal in the recursive tests becomes expect_length(preds, nrow(future_data)) plus expect_false(anyNA(preds)).
  - P4-17, scripted part: drop the 40 context() calls; add a regexp or class to the 42 bare expect_error and expect_warning calls (the script lists each call with the message it currently gets, and the agent fills in the pattern); qualify the unqualified lubridate calls (month() in the prophet_reg and prophet_boost tests). The month() qualification is what fixes the "could not find function month" quirk.
  - Test setup: keep the attaches the tests rely on, made conditional. Test files call rsample, recipes, tune, dials, yardstick and others without a namespace, and skip_if_not_installed() attaches nothing. tests/testthat/setup.R loops over the packages testthat.R attaches today, with tidymodels replaced by the members the tests use (parsnip, workflows, rsample, recipes, tune, dials, yardstick, dplyr, tidyr, purrr, tibble, ggplot2), plus timetk and the engine packages (xgboost, randomForest, thief, smooth, greybox). It attaches each with library() only when requireNamespace() finds it. tests/testthat.R keeps library(testthat), library(fcflow) and test_check("fcflow"). Remove the slider line (slider leaves Suggests in C2).
  - skip_if_not_installed() for the engine packages, per file or per block (24 test files on post-P2 code use prophet or xgboost).
  - The FCFLOW_QUICK_TESTS helper (moved here from C2): a helper file with skip_if_quick(), called at the top of the slowest tests that B0's per-file timing lists.
- Gate: the full suite gives the same pass, skip and fail counts as before the step, on the 2024 library. A new failure from a stricter assertion (P4-16, P4-17) is reported as a finding for M1, not fixed in step 0. C2's packaging lens later runs the suite without the engine packages.
- Estimate: 1-2 agent-hours.
- Ships as: the first commits of the run's PR (or of C2's PR if the owner wants one PR per phase).
- Change: new step. The critic found C2, M1 and N1 rewriting the same test files in parallel.

### C2. Packaging (P4-2, P4-3, rest of suggestion 2; P3-8 folded in)
- Goal: a lighter install with guarded engines, and correct DESCRIPTION metadata.
- Edits:
  - Move prophet and xgboost to Suggests. Remove StanHeaders and the @import StanHeaders hack in zzz.R; the analyst checked that prophet fits without it. Recursive hard dependencies drop from 162 to 141.
    Change: limit "other engine-only packages" to these three. timetk already imports forecast, plotly, recipes, rsample and tsfeatures, so moving those saves nothing.
  - Engine guards: rlang::check_installed() in the prophet and xgboost fit and predict impls, through a small check_engine_pkg() helper so tests can mock a missing package. requireNamespace before predicting matters after readRDS and on workers.
  - DESCRIPTION floors:
    - recipes moves to Imports. Add yardstick (>= 1.2.0) and cli (>= 3.4.0). R (>= 4.1.0) replaces 3.6.0.
    - Only floors the local 2024 library meets, because the 2024 library stays as the lower-versions check. pkgload::load_all stops on parsnip (>= 1.4.1) (checked), so P4-2's parsnip floor is dropped from DESCRIPTION: C2 checks it at run time on the xgboost >= 2 path with rlang::check_installed("parsnip", version = "1.4.1"). Revisit the floor only if the owner retires the 2024 library.
    - Drop the forecast (>= 9) floor unless a code path needs it.
    - Each floor gets a one-line reason in the PR.
  - Suggests audit (scripted): remove slider, webshot, qpdf and rstan, and replace tidymodels with the specific packages. Guard trelliscopejs.
    - The swap covers examples, tests and vignettes. Seven vignettes call library(tidymodels) (getting-started, modeling-panel-data, modeltime-conformal-prediction, nested-forecasting, parallel-processing, recursive-forecasting and modeltime-spark). Use the same package-list approach as C0's tidyverse fix. Without it, the full check reports "'library' or 'require' call not declared from: 'tidymodels'" and the vignette build fails on CI, which installs only declared packages. README.Rmd does not call it.
    - Before handover, the main session dispatches set = full on the C2 branch, because the PR check skips vignettes.
  - Examples: 12 core help pages fit prophet_reg. Rewrite them with arima_reg or exp_smoothing so help pages run on a light install. Prophet and xgboost pages use @examplesIf.
  - Dataset (P4-11, moved here from N2): add data-raw/m750_models.R and regenerate data/m750_models.rda from it with fcflow classes. Owner decision (memo 2): rebuild it without the prophet model (recommended, so the dataset needs no Suggests package), or keep ARIMA, PROPHET and GLMNET. Its examples (add, drop, update, pluck and update_model_description) only manipulate the table, so they run either way. The packaging lens checks the dataset.
  - Tests: step 0 already made the attaches conditional, inserted the skips and added the quick-test helper. C2 adds the check_engine_pkg() mock tests in a new file.
  - CI: the weekly and dispatch-only "hard dependencies only" job (draft in the CI report). It is what checks step 0's skips.
  - Authors@R: owner decision, made once here before G and H bring in more code from the same holders. Recommended: Matt Dancho as aut and Business Science as cph, next to elkronos.
  - P3-8, moved here from M because it is the same prophet files: allow growth = "flat" in prophet_reg, prophet_boost and the dials values. Require prophet >= 1.0 through check_installed(version =).
  - NEWS: a "Requirements and installation" block.
- Depends on: B, run 3's step 0, CI on PRs (C0).
- Scripted: the Suggests audit, @examplesIf wrapping, the dependency count. Judgment: which floors go in DESCRIPTION, the example model choice, Authors@R.
- Review: one round, two lenses. (1) Packaging: rerun the depends-only check and the suite under a symlink library without Suggests; read every moved package's call sites (direct impl calls, predict after readRDS, workers); load and use data/m750_models.rda without prophet. (2) Docs and tests. Then a fixer. The harness must be identical, except the listed m750_models change.
- Estimate: 6-9 agent-hours.
- Ships as: branch c2-packaging.

### M1. Bug batch (P3-12, P3-13, P3-1, P3-3, P3-5, P3-7 with P4-23, P4-19 print and predict.recursive, P4-20 outside naive/window)
- Added after run 1 (B0 matrices, recorded in tools/harness/main-snap, not fixed): column names that collide with internal columns (.conf_lo, .value, .key, .model_id, .index, .pred_res, .nested.col) and one-row or all-NA ids change or break results on main. M1 fixes them and lists the intended differences in a compare.R allow file.
- Added after P2's CI run: P3-14. With smooth 4.5 and later, an ADAM fit keeps a C++ object (adamCpp) that does not survive saveRDS(), so a saved and reloaded ADAM model cannot forecast (main too). smooth's own reapply() rebuilds the object from the fit; forecast.adam() does not. Options: rebuild it before forecasting in Adam_predict_impl(), or report it upstream and document it. The P2 round-trip test checks only the xreg recipe for such fits until this is fixed.
- Goal: fix wrong results and dead arguments on main before F, G and I edit the same entry points.
- Edits:
  - P3-12 and P3-13 as one data-mask sweep. A script lists local symbols used unqualified inside dplyr verbs. Fix each with .env$ or base indexing.
    The sites: nested_fit_id (x$idx_train and x$idx_test), the nested extractors (split_list$idx_*), the nested forecast (%in% id_subset), and the plain data.frame verb path in forecast, calibrate and accuracy.
    One fixture has columns named after every local: x, d, idx, calibration_list, results, acc_results, ids, .set, id_subset, split_list.
    Change: PLAN.md named only nested_fit_id.
  - P3-1: fc_forecast passes ... to the future_frame calls in the h path. Names not in future_frame's formals give an error. Dots given without h give a warning. fc_calibrate fixes its doc and uses check_dots_empty(). Validate explicitly, because check_dots_used gives false positives across S3 dispatch.
  - P3-3: list names become .model_desc. Strip punctuation only for unnamed models.
  - P3-5, moved here from F2: abort with a clear message in fc_fit_workflowset when tune_args() is non-empty. It is a standalone abort, so it does not wait for F (and the fallback schedule would have left it with no home). The optional select_best finalization is not in scope.
  - P3-7 with P4-23: an arima_args engine argument for arima_boost. The default method changes from CSS-ML to ML, which changes results (needs an owner OK and a NEWS entry). stlm_arima predict passes newxreg=.
    - P4-23's third part (rename .pred_res right after predict in both forecast paths) is dropped as latent: the verifier rated it uncertain and found no engine that produces .pred_res today.
  - P4-19: print methods return invisible(x). predict.recursive gets a cli_abort else branch (today an object that is neither a model_fit nor a workflow reaches return(ret) with ret undefined).
  - P4-20: partial $ matching outside naive and window, found by running the tests with warnPartialMatchDollar.
- Depends on: B and run 3's step 0. It edits post-P2 plumbing. Its tests go in new files named by topic, not into existing test files.
- Review: failing tests first. Then one round with a bug lens plus the harness on tibble and data.frame inputs, allowing only listed intended diffs (P3-3 descriptions, P3-7 method). Then a fixer. A second round only if round 1 confirms more than 2 issues.
- Estimate: 6.5-10 agent-hours.
- Ships as: branch m1-fixes.

### N1. Tests and scripted cleanup, early (P4-12, P4-14 recursive part, P4-15 tests, P4-17 rest, P4-18)
- Goal: stricter tests before I rewrites the interval code and before lane R refactors the recursive loop, and superseded APIs removed before G and H add code.
- First step: list which sub-items of P4-12, P4-13 and P4-15 are already on main, and work only from the remainder. Already done in P1 and P2: the 312-row nested expectation (P4-13), nested fit, refit and forecast compared sequentially and in parallel, refit and workflowset sequential against parallel, backend restore and teardown tests in the parallel test file, and per-model and by-id interval formulas (test-forecast-intervals.R). Likely remaining: P4-12's conformal_split, conf_by_id fallbacks with two different models, NA residuals, a failing model 1, calibrate(model_fit, id), 95 percent wider than 80 percent, and the table helpers and plot_fc_residuals on a calibrated table; P4-15's assertion that no refit model is NULL in test-refit-parallel.R and test-fit_workflowsets.R, getDoParName() and future::plan() snapshots plus withr::defer(parallel_stop()) in the older parallel test files, and a seed-reproducibility test.
- Edits (after step 0; N1 is the only lane in run 3 that edits existing test files):
  - P4-12: the remaining interval math, calibration path and table helper tests.
  - P4-14, recursive part (moved here from N2): recursive tests stop keeping the true values in new_data, and compare chunk_size 3 with chunk_size 1. These guard lane R's refactor in run 4. The other engine assertions stay in N2, and window refit stays in J1.
  - P4-17, the rest of step 0's work: copied or misleading test names, the missing skip_on_cran(), conditional model lists instead of a numeric id, and assertions on "UPDATE:" rather than exact orders.
  - P4-18, scripted: one_of to all_of, map_dfr to list_rbind(map()), juice to bake(new_data = NULL), log10_trans to transform_log10 (with C2's scales >= 1.3.0 floor), step_mutate_at to step_mutate(dplyr::across(...)) in R/dev-xregs.R. gather to pivot_longer by hand. The step_mutate_at change alters how the dummy recipe is built, so add an xreg recipe scenario to the harness.
  - P4-15: the remaining parallel state and seed tests. The CI leg without doFuture is C2's hard-dependencies job.
- Review: one round with a "can this test fail" lens (mutate the code under test and confirm the new assertion fails), plus the harness for P4-18. Then a fixer.
- Estimate: 3.5-5.5 agent-hours.
- Ships as: branch n1-tests.
- Change: PLAN.md kept all P4 for the end.

### S. Shared time helpers (first step of run 4)
- Added after run 1: forecasts with h give wrong future dates on semi-monthly, dekadal, business-day, 6-day-week and intraday calendars (B0 calendar matrix, main). S fixes them with the shared time-step helper and lists the intended differences in an allow file.
- Goal: one implementation of the calendar logic that D, E, J, F, G, I, K and L all need.
- Edits:
  - Move baseline_time_step(), snaive_gap_calendar() and baseline_seconds() from R/parsnip-naive_reg.R to R/utils-time-step.R with no behaviour change.
  - Expose the step-offset logic (snaive_offset, baseline_step_offset, with row order for business-day data) as one internal horizon index helper.
  - Add an internal intermittency statistics helper (zero share, ADI, CV squared).
  - Add the internal time-ordered holdout split (moved here from F2): the last share of rows by date, one cutoff for all ids, with tests on panels and ragged calendars. F2, G and I2 reuse it, and it no longer depends on when F runs.
- Review: the harness must be identical, with s02 (grouped snaive) at minimum. No agent review beyond the gate, plus a unit test review of the holdout split by the D lane's round 1 integration lens.
- Estimate: 1.5-2 agent-hours.
- Ships as: the first commits of the run's PR (or of D's PR). D, E, J1 and R branch after it.
- Change: new step. The analysts found the same helper planned three times (E gaps, J drift, I horizon).

### R. Pluggable recursive loop (lane of run 4)
- Goal: one recursive prediction loop that takes a prediction function, so F, H1 and K plug in without editing the loop again.
- Edits:
  - predict_recursive_model_fit, predict_recursive_workflow and the panel variants in R/modeltime-recursive.R call one internal loop with a prediction function argument. The default reproduces today's behaviour exactly.
  - F later passes a tailor-applying prediction function; H1 passes an ensemble prediction function; K reuses the loop for its lag frames.
- Depends on: N1's recursive assertions (P4-14 recursive part, chunk_size 3 against 1), merged in run 3.
- Review: the gate is harness identity on every recursive scenario (single, panel, chunked, workflow, model_fit, refit) and the strengthened recursive tests. One round with an equivalence lens, then a fixer.
- Estimate: 2-4 agent-hours.
- Ships as: in the run's PR (or branch r-recursive-loop).
- Change: new step, moved out of H1. The critic found that F (run 5) would edit predict_recursive_* for its per-step tailor and H1 (run 7) would then rewrite the same functions.

### D. Brown double exponential smoothing (keeps: after the rename, tunable alpha)
- Goal: exp_smoothing() %>% set_engine("brown") with smooth_level as alpha.
- Edits:
  - Registry block after smooth_es:
    - set_dependency on "fcflow" only.
    - smooth_level maps to alpha with func pkg "fcflow".
    - set_fit with pkg = "fcflow" and brown_fit_impl.
    - set_pred on predict.
  - Contradicting arguments: parsnip 1.2.1 silently drops arguments that are not registered (checked). Add check_args.exp_smoothing(), which aborts for brown on seasonal, multiplicative, damped or separate-trend-weight values. NULL and "auto" are allowed. This keeps tunable() to smooth_level alone, matching the owner's "tunable alpha".
    Change: the spec says to reject such arguments but gives no mechanism.
  - brown_fit_impl(x, y, period, alpha = NULL, init = c("regression", "first"), init_k = 10L, lead = 1L, ...) and predict. The bridge stores alpha, the final states, the init settings, SSE, n and one-step fitted values; extras is NULL (P2-8 convention). Add "brown_fit_impl" to positional_bridge_classes.
  - Do not port the source's print, plot, interval code or test helpers.
  - External regressors (spec): not supported, handled like the ets engine, which ignores extra predictors without a message. Document it in the engine section.
  - Missing values (spec): abort with a clear message on an NA outcome, which reaches the engine through fit_xy() and through a workflow with a recipe (checked on main with the ets engine: both reached forecast::ets with NA values). Also abort on missing periods in the date index, using S's helper, which catches the rows the formula interface drops before the engine sees them.
  - Roxygen: an engine section, the docs table column, and a README row. Fix only the P4-10 lines D touches. P4-22 stays in N2: D does not touch the dials files.
  - Tests:
    - stats::HoltWinters with alpha a(2-a), beta a/(2-a) and init "first" as the exact base-R reference (matches within 1e-14, checked).
    - forecast::ets as a loose sanity check only, for a >= 0.2, with a stated relative tolerance (about 1e-3 on the forecasts). ETS estimates its initial states, so the spec's 1e-8 cannot hold and small a fails.
    - NA outcome through fit_xy(), a recipe workflow and the formula interface (the last one hits the missing-period abort).
    - A formula with a date and a numeric regressor gives the same fit as the date alone.
    - tune_grid run sequentially; the full table cycle; refit keeping a fixed alpha; nested; recipe; edge cases.
- Spec corrections for the owner (memo 2):
  1. The regression init is off by one step. It uses the line at x = 0 as the state at t = 1, so "auto" picks alpha 0.5 on a perfect line, and y = (10, 12) forecasts 14 and 16.5. Fix it (changes short-series forecasts against the owner's script), or keep the script's behaviour.
  2. Keep the spec's NA abort (fit_xy and recipe paths) and add a missing-period abort for the formula path, where parsnip drops NA rows first?
  3. A fixed alpha outside (0, 1): abort, rather than the source's silent clamp.
  4. The ets comparison: HoltWinters is the exact reference; the spec's forecast::ets test becomes a loose check (a >= 0.2, tolerance about 1e-3) instead of 1e-8.
- Note: on M750, Brown's holdout MAE was 447.7 against 135.4 for ETS(A,A,N). The docs should not present Brown as a default.
- Scripted: the registry block, README row and test scaffolding. Judgment: the numerical port (one-step against lead-step alignment) and the three decisions.
- Review: round 1 with two lenses: numerical (references, n = 1 to 3, alpha near the bounds, lead > 1) and integration (calibrate in-sample and after refit, refit, nested, tune, contradictions through fit, fit_xy and a workflow, unattached fit). Then a fixer, and round 2 on the fix diff only if needed. The harness must be identical.
- Estimate: 5-8 agent-hours.
- Ships as: branch d-brown (S lands first on the run branch).

### E. fc_check_data() (suggestion 6)
- Goal: one report of data problems per series, before modelling.
- Edits:
  - A one-page spec for owner approval (memo 2):
    - fc_check_data(.data, .date_var, .id_var, .value, new_data, .xregs, min_n). It also accepts nest_timeseries() output.
    - Output: a tibble of class fc_data_check, one row per series: n_obs, start, end, step, duplicated dates, missing periods, irregular, calendar, NA values, constant, short, future rows, overlap, gap, missing regressors, and an issues summary.
    - A cli print method.
  - Use S's helpers so business-day, month-end and intraday data are not reported as gaps.
  - Vectorized: under about 2 s for 10k ids by 100 rows.
  - Report only. No automatic calls from forecast or calibrate; at most hints in existing messages.
  - Tests across calendars, id types and edge cases. A _pkgdown.yml entry (or pkgdown fails), a vignette section and NEWS.
- Change: PLAN.md lists the checks but no API, thresholds or output. The analyst found it too vague to start without a spec.
- Review: owner API review of the spec first. Then one round with two lenses: calendars and edge cases; API consistency and speed. Then a fixer.
- Estimate: 6-9 agent-hours.
- Ships as: branch e-check-data.

### J1. Baseline and intermittent engines (suggestion 5, engines part)
- Goal: drift, SBA, TSB and ADIDA baselines, all with id support.
- Edits:
  - Drift: naive_reg(engine = "drift") with id. The slope uses S's step helper. Fitted and forecast values follow forecast::rwf, and are tested against it within 1e-10 on complete M750.
  - Mean: no new engine. window_reg(window_size = "all", window_function = mean) already is the mean baseline with id support; document it in the README table and docs.
    Change: PLAN.md asks for a mean engine that already exists.
  - Intermittent engines, owner decision (memo 2):
    - (a) Recommended: a new intermittent_reg(smooth_level, smooth_probability, aggregation_period, id) with engines croston (native, so it gets id and SBA), sba, tsb and adida, plus new dials params.
    - (b) Cheaper: exp_smoothing engines tsb and adida with untuned engine arguments.
    Implement from the papers (Teunter et al. 2011; Nikolopoulos et al. 2011), not from GPL tsintermittent.
  - Every bridge stores one-step fitted values and its final state. Refit keeps the user's arguments. Positional class entries.
  - Use D as the template: pkg in set_fit, check_args, base-R reference tests.
  - Moved here from N: P4-20 and P4-21 (naive and window), P4-10 (naive and window docs), P4-14 (window refit assertions).
- Depends on: D merged into the run branch (template, same registry files) and S.
- Review: round 1 with numerical and edge-case lenses, then a fixer, then round 2 merged. The harness must be identical.
- Estimate: 7-10 agent-hours.
- Ships as: branch j1-baselines.
- Change: J is split into J1 (engines) and J2 (skill scores, after I2) so skill scores match I's accuracy tables.

### F. tailor post-processors (keeps: tailor support)
- Goal: workflows with add_tailor() work in forecast, calibrate, refit, nested and workflowset.
- Change: post-processing needs workflows >= 1.3.0, not 1.2 as PLAN.md says. Fix the comment in R/modeltime-forecast.R that says 1.2.0 as well.
- Change: PLAN.md's "build workflows and tailor from GitHub sources" is replaced by the current R library from Posit Package Manager (JOBS.md). Git clones work, but the dependency chain (hardhat, parsnip, sparsevctrs, Matrix needing R >= 4.4) is not practical on R 4.3.3.
- Gap found: fit.workflow() aborts when a tailor needs training and no data_calibration is given. On workflows 1.3, every internal fit with such a tailor fails today: refit, nested fit and refit, and fit_workflowset.
- F1 (apply trained tailors; small):
  - New R/utils-tailor.R with has_fc_tailor(), fc_tailor_requires_fit() and apply_fc_tailor().
  - Apply the tailor in workflow_prediction_rows() before prediction_rows(), so cached rows are adjusted.
  - Apply it in the stored-fitted calibration branch. Do not switch that branch to predicting, because of P1-17.
  - Remove the P1-40 abort and its test.
  - Add tailor and probably to get_foreach_packages() when used.
  - Add both to Suggests, and gate on the workflows version at run time.
- F2 (train tailors; design-heavy):
  - When a tailor needs training, refit splits by time: the last share by date, one cutoff for all ids.
  - Then fit(wf, early, data_calibration = late).
  - Then refit pre and model on all data with workflows::.fit_pre() and .fit_model(), attach the trained post stage, and call .fit_finalize(). Add a test that fails if workflows changes that structure.
  - A calibration-share argument in control_refit, control_nested_fit, control_nested_refit and fit_workflowset.
  - The split uses S's time-ordered holdout helper (built in run 4).
  - Check how rsample splits timetk's ts_cv_split for tune's internal calibration: by time, an error, or at random, which would leak.
  - P3-5 is no longer here; M1 adds the abort in run 3.
- Recursive models: F passes a tailor-applying prediction function to lane R's pluggable loop. It does not edit predict_recursive_* itself.
- Owner decisions (memo 3):
  - Recursive models: apply the tailor at each step (recommended, so lags see adjusted values; done through R's hook) or once at the end.
  - Intervals: tailor on .value only, with intervals from the adjusted residuals. Do monotone adjustments such as clipping also apply to the bounds?
  - The two-stage refit and the default calibration share.
- Depends on: M1 (same entry points), C0, S (holdout split), R (recursive hook), and the current R library.
  - Without the library, every test iteration is a CI run (20-40 min). In that case use the fallback schedule (run 7f, after H). G and H route through fc_model_refit and fc_model_forecast, so they inherit F later with a small check.
  - Never run F in parallel with I or K.
- Review:
  - A design spike on the current library first.
  - Up to three rounds. Lenses: (1) equivalence, with the harness identical on both libraries for non-tailored scenarios; (2) time order and statistics, including leakage and a check against a manual probably::cal_estimate_linear; (3) integration across calibrate, forecast, refit, nested, workflowset, recursive, panels and parallel.
  - A fixer each round, and a CI run before the last round.
- Estimate: 14-22 agent-hours (the holdout helper moved to S, P3-5 to M1, the recursive hook to R).
- Ships as: branch f-tailor. One PR, or F1 and F2 separately if F2's design waits.

### G. Resampling (keeps: resample before ensemble; P3-10 part)
- Goal: fc_fit_resamples(), fc_resample_accuracy(), unnest_fc_resamples() and plot_fc_resamples(). This is the single backtest engine that H2, I2, J2, K and L reuse.
- Change: write a native engine instead of porting upstream's tune::fit_resamples() wrapper. Reasons:
  - Tune silently drops the recursive() wrapper and scores one-step predictions built from actual lags. RMSE was 84.9 against 208.7 for the real recursive forecast, with no note (checked: plan-review/check-recursive-tune.R).
  - Tune cannot resample ensembles.
  - Its output layout differs between tune 1.x (local) and 2.x (CI).
  The native engine runs, for each model and split, fc_model_refit() on analysis() and the calibrate internals on assessment(). This handles recursive models, bridges, ensembles and K's models.
- Change: "rolling-origin backtests" moves here from I. It is fc_fit_resamples() on time_series_cv(cumulative = TRUE). PLAN.md would build two engines.
- Edits:
  - API note for owner approval (memo 3). It defines:
    - The .resample_results schema: one tibble per model with .resample_id, .row, id, .index, .h, .actual, .pred and .residuals. H and I need this.
    - control_fc_resamples(). Not control_resamples, which would mask tune's.
    - Failures are logged per model and split, never a NULL for a whole model.
    - Parallel and seeds through the core helpers.
    - Whether refit keeps or drops resample results.
  - Do not port: the timetk re-exports, mdl_time_fit_resamples, get_target_text_from_resamples, the fitted-resamples dataset (serialized tune 1.x objects), the tidyquant theme copy (it defines palette_light twice), tictoc or progressr.
  - rsample moves to Imports; it is already a timetk dependency.
  - Tests:
    - One split equals a manual refit plus calibrate.
    - .h per id.
    - The recursive regression test from the check above.
    - A failed model.
    - vfold_cv.
    - Sequential equals parallel.
    - data.frame inputs with hostile names.
  - A new article written in plain wording (not the upstream vignettes). NEWS says the code is adapted from modeltime.resample (MIT, Business Science). Also document that tune::fit_resamples() on a recursive workflow scores one-step predictions.
- Depends on: B, C2, M1, S (time helpers and holdout split), and the API note.
- Review:
  - Round 1 with a fidelity lens (the port against upstream modeltime.resample on main in a scratch library, deterministic models, to a tolerance; differences only for recursive and seeded models) and a leakage and ordering lens.
  - Round 2 on failures, parallel and seeds.
  - A fixer each round. The core harness must be identical.
- Estimate: 12-16 agent-hours (the reference harness is built in run 5's prep lane, or beside G in run 5f).
- Ships as: branch g-resamples.

### I1. Interval levels and single-step plot (P3-2, P3-4)
- Goal: several interval levels in one forecast, and visible intervals for one-step forecasts.
- Edits:
  - fc_forecast(conf_interval = c(0.95, 0.8)). The first level fills .conf_lo and .conf_hi; others get suffixed columns such as .conf_lo_80.
  - Update the conformal set code, the count warnings, the column selectors, the conf_by_id path, nested attributes and extractors.
  - The plot draws one ribbon per level.
  - P3-4: an errorbar or linerange when the forecast has one timestamp.
- Change: PLAN.md's I mixed these small items with the large statistical feature. Split into I1 (here) and I2.
- Depends on: B, C0, N1 (P4-12 interval tests land first), and M2 (merged in run 6; I1 builds its nested changes on M2's attribute helpers). Independent of G and H, so it runs in run 7 beside H.
- Review, at D and J1 depth because this code had conformal bugs in P0 (P0-6, P0-7, P0-12) and column-name collisions in P2 (".conf_lo or .conf_hi as the interval bound", "..rowid"):
  - The harness must be byte-identical for single-level calls.
  - Extend the column-name matrix with the new suffixed names, and with user data that already has columns named .conf_lo_80 or .conf_hi_95.
  - Round 1: a bug lens plus the matrices. Then a fixer.
  - Round 2 on the fix diff, with the cached gate. Stop unless it finds medium or worse.
- Estimate: 8-12 agent-hours.
- Ships as: branch i1-intervals.

### M2. Nested helpers (P3-6, P3-9, P4-13, nested P4-19)

Added after run 3 (owner said "whatever you suggest"):
- fc_refit(), fc_fit_workflowset() and recursive() still ignore misspelled arguments in ... without a warning (pre-existing). Give them the same unused-argument warning as fc_forecast(), fc_calibrate(), fc_accuracy(), fc_residuals() and fc_residuals_test(), under their own names.
- fc_refit() help: say that descriptions taken from workflow-set ids (fc_fit_workflowset()) count as chosen by the user and survive a refit.
- Kept as is: an id passed by position through ... of fc_accuracy() and friends warns as unused instead of reaching fc_calibrate().
Added after run 4 (owner said "whatever you suggest"; deferred from run 4's reviews):
- One shared calendar rule for S's helpers, the Brown, drift and intermittent engines and fc_check_data(); today there are four (run4-r1-5, e-r1-16). Fold in: the intraday time-of-day rule in time_future_index(), make-up working weekends (e-r1-8), Mon/Wed/Fri and Tue/Thu patterns (e-r1-9), a future row inside the last observed period (e-r2-4), and a series spaced at a multiple of the panel step in intermittent_reg() (j1-r1-8). Candidate for its own lane in run 6 (S2), before I1.
- Formula workflows (workflows::add_formula(value ~ date)) fail for date-indexed engines (brown, ets): support them or document that a recipe is needed.
- Recursive glmnet model_fits predict NA after step 1 (r-r1-3, pre-existing); needs the penalty to reach predict._elnet through the loop's default pred_fun.
- A clear abort for a single-series recursive model fitted with fit_xy() and no outcome name (pre-existing).
- Brown init "first": the fitted value at t = 2 equals y[2]; consider NA there to match stats::HoltWinters.
- baseline_time_step() takes about 3 s for 10k ids; vectorize (the drift engine calls it per series).
- Tools: harness scenarios and matrix entries for drift and intermittent_reg(); gate.sh should leave the allow file out of the check's base key.
- N2: remove the dead window_lm block in R/parsnip-window_reg.R; fc_check_data() hints in the recursive new_data messages and the NAIVE missing-value warning.
- Goal: safe combine and subset of nested objects, and nested recalibration, before H's nested ensembles.
- Edits:
  - bind_nested_fc() and a subset-by-ids helper that keep the attribute tables consistent and check matching settings. Use explicit helpers, not a dplyr_reconstruct method.
  - fc_nested_calibrate().
  - extract_nested_fc_table(.as_fc_table = TRUE).
  - Nested tests (P4-13). Nested return classes (P4-19).
- First step: list which P4-13 sub-items are already on main and work from the remainder. Done: the 312-row expectation, and nested fit, refit and forecast compared sequentially and in parallel (P1-20). Remaining: the failing id first, each id's refit .model_id matching the best-model report, a non-verbose run, and error-report content.
- Depends on: B. Must merge before H1's nested step and before I1 (both in run 7).
- Review: two rounds with bug lenses on attribute consistency and parallel against sequential, each with a fixer.
- Estimate: 5-7 agent-hours.
- Ships as: branch m2-nested.

### H. Ensembles (keeps: after resampling)
- Goal: average, weighted, stacked, recursive and nested ensembles.
- Change: rewrite on core machinery instead of copying. Most of the roughly 2,900 upstream lines duplicate core logic that P0 to P2 fixed. Upstream R/utils-parallel_processing.R redefines setup_parallel_processing, finish_parallel_processing and get_operator. In one package, collation order would silently revert the P1 parallel fixes. dupdefs.R must stay clean.
- H1 (average, weighted, recursive, nested):
  - Classes fc_ensemble (a base class that K also uses), fc_ensemble_avg, fc_ensemble_wt and a recursive variant.
  - Update the core hooks that name the class: is_trained, validate_model_classes, update_fc_model, and the print texts.
  - The forecast calls fc_forecast() on the sub-table and aligns predictions by a row key, not by position.
  - Combining is vectorised.
  - A failed sub-model aborts, or warns and renormalises (owner). Upstream averages fewer models and biases the weighted ensemble toward 0.
  - h is converted to new_data once.
  - type_sum returns a string.
  - Recursive ensembles: pass an ensemble prediction function to lane R's pluggable loop (run 4), rather than porting upstream's pre-P1 copies. K reuses the same loop.
  - Nested ensembles rebuilt on the core nested helpers and M2.
- H2 (stacking, after G): ensemble_model_spec() trains on .resample_results. The meta-learner's input columns are keyed by sub-model position. Refit reruns fc_fit_resamples(). Decide whether the meta-learner's CV is time-ordered.
- DESCRIPTION: glmnet, earth, xgboost and tune in Suggests, with check_installed.
- Owner decisions (memo 3):
  - Exported names: keep ensemble_* (no "modeltime" in them) or rename to fc_ensemble_*.
  - The failure policy.
  - Stacking refit semantics.
  - Whether nested weighted ensembles are in scope.
- Review:
  - Round 1 lenses: fidelity (upstream on main against the port for average, weighted and stacking with an lm meta-learner); alignment, failures, h and keep_data.
  - Round 2: recursive ensembles through R's loop, and nested and parallel paths.
  - Round 3 is likely (core contracts).
  - The harness must be identical for non-ensemble recursive scenarios. Add a timing check at 1000 ids.
- Estimate: 18-27 agent-hours (the recursive refactor moved to lane R).
- Ships as: branch h-ensembles. One PR, or H1 and H2 separately.

### I2. Horizon-aware intervals and scores (suggestion 1, P3-10)
- Goal: per-horizon conformal intervals, honest coverage, interval scores, and accuracy by horizon.
- Edits:
  - .h is the rank of distinct dates per series in a window. It is derived on the fly for single-origin calibration, so existing outputs and the harness stay unchanged. G stores it.
  - conf_by_h = FALSE in fc_forecast and the nested forecast.
  - Residual source (owner decision, memo 4): multi-origin residuals from G, or pooling across ids for global models. Specify fallbacks for sparse horizons and for h beyond the calibration window.
  - Sequential coverage from G's output, with no extra fits.
  - R/metrics-interval.R: coverage, width, Winkler, pinball, WIS and CRPS, exposed through fc_interval_accuracy() and an option of fc_resample_accuracy().
  - acc_by_h, handling metrics that fail on tiny groups (mase).
  - A coverage plot.
  - Rewrite the forecast's interval docs. Turn the conformal vignette into a "Prediction intervals and backtesting" article merged with G's.
  - Do the interval parts of P4-7, P4-9 and P4-12 here.
- Change: P3-10's first step ("check that modeltime.resample works in CI") is obsolete once G lands.
- Depends on: G, I1, N1, and the owner-approved spec.
- Review: a spec review first. Then three rounds:
  - Lenses: statistics (definitions, ranks per h, a seeded Monte Carlo coverage test), numerical checks (CRPS against integration, hand cases; scoringRules on CI only), and bugs (ids, NA, failures, nested, h beyond calibration).
  - The harness must be identical for default calls.
- Estimate: 21-30 agent-hours.
- Ships as: branch i2-horizon.

### J2. Skill scores (suggestion 5, rest)
- Goal: fc_skill_score(accuracy_tbl, baseline, metrics = NULL), working on fc_accuracy, nested accuracy, fc_resample_accuracy and accuracy by horizon.
- Edits: use the yardstick direction attribute; match rows within the key columns present; NA plus a warning on a zero baseline. Point the "intermittent series" alert to it.
- Depends on: I2's metric module and key columns.
- Review: one round and a fixer.
- Estimate: 2-4 agent-hours.
- Ships as: run 9 (after I2 merged), in the run's PR or branch j2-skill.

### K. Direct multi-step (suggestion 4)
- Goal: fc_direct(object, horizon, lags, id) beside recursive(): one model per horizon, pooled across ids.
- Edits:
  - Build the lag frames.
  - fc_direct_lags() template helper.
  - The fc_direct_fit class inherits H's base class.
  - Methods for forecast, refit, description and print.
  - Row k uses model k via S's horizon helper. Rows past the horizon error (or NA, owner).
  - Out of scope for v1: nested support, a stacked variant, tailors per horizon.
  - Tests use lm or glmnet, not xgboost (xgboost 3 needs parsnip >= 1.4 on CI).
- Change: name it fc_direct() (new API takes fc_), and schedule it after H1 and I2.
- Depends on: H1 (class contract), R (recursive loop) and I2 (.h, per-h intervals). API sign-off (memo 4).
- Review: two rounds with a bug lens and a leakage and statistics lens (a check against hand-fitted lm), each with a fixer. A third round only if round 2 confirms more than 2 issues.
- Estimate: 10-14 agent-hours. First candidate to defer: recursive() already covers global ML forecasting.
- Ships as: branch k-direct.

### L. Hierarchical reconciliation (suggestion 3)
- Goal: fc_aggregate(), fc_hierarchy() and fc_reconcile() with bottom_up, ols, wls_struct, wls_var and mint_shrink (mint_sample only when there are more dates than nodes).
- Change: split into L1 (point methods, run 8 beside I2) and L2 (intervals, run 9 after I2). Reason: point reconciliation needs only S and residuals, so it fills run 8's second slot, and cut item 3 becomes a clean phase boundary.
- L1 (point methods):
  - Reconcile prediction rows per model, or across models for nested best-model output.
  - Clear errors for missing nodes or dates.
  - Residuals from fc_residuals() or G, documented as test-window errors.
  - Implement from Wickramasuriya et al. (2019). hts (GPL) is used only to compute reference numbers frozen into tests, never as a dependency.
  - Keep it apart from temporal_hierarchy() in the docs.
  - Depends on: S, G, API sign-off (memo 4).
  - Estimate: 7-9 agent-hours.
- L2 (intervals): recompute intervals from reconciled calibration predictions with I2's code, never by reconciling the bounds.
  - Depends on: L1 and I2.
  - Estimate: 3-5 agent-hours.
- Review: L1 two rounds, a math lens and a bug and API lens, each with a fixer. L2 one round with a statistics lens (coverage on a seeded simulation) and a fixer.
- Ships as: branch l-reconcile (L1 in run 8's PR, L2 in run 9's).

### P3-11. Shrink stored models (measure first)
- Measure fitted-table sizes after G, H and K. P2-8 already removed most training-data copies. If copies remain:
  - Add fc_shrink(), which never drops .actual_data in nested objects.
  - Switch the two remaining names(mld$outcomes) reads to the blueprint.
- Otherwise drop the item. butcher is CI-only.
- Estimate: 0-4 agent-hours.

### N2. Docs and remaining cleanup (last)
- Added after run 2 (review b-r1-1): loading upstream modeltime after fcflow, or the reverse, fails as intended but still replaces the first package's S3 methods for classes both define (the parsnip spec classes such as arima_reg and the *_fit_impl bridge classes). NEWS and README tell users to restart R. A code fix needs class names no other package uses (for example fc_ prefixes on the *_fit_impl classes) or a re-registration of the other package's methods before the abort; decide here.
- P4-7: calibration lifecycle docs, after I2 and M2.
- P4-9: forecast, calibrate, refit and table docs; the "Returing" typo; check_dots_empty in split_nested_timeseries.
- P4-10: the rest of the engine docs.
- P4-11: vignette fixes (idx_col := idx), the broken [parallel_stop())] link, the model list pointing to the README. The data-raw script moved to C2.
- P4-14: remaining engine assertions (lambda test regressors, tune beyond min_n, ADAM bounds, smooth_es, prophet panel, thief). The recursive part is in N1 and window refit in J1.
- P4-21: dead code after G and H, since the ports may call internals.
- P4-22, all of it: loss() labelled ets_model (R/dials-adam_params.R), both temporal_hierarchy params labelled method, trend_smooth labelled trend and damping_smooth dropping trans (R/dials-ets_params.R), and use_model() without values.
- If C0 did not do it: replace the 41 cross-package @inheritParams with local @param text.
- Regenerate Rd.
- Review: one docs-against-code round, one harness-plus-bug round for the code parts, and a fixer.
- Estimate: 8-12 agent-hours.
- Ships as: branch n2-docs.

## Every P3 and P4 item

| Item | Where | Item | Where |
|---|---|---|---|
| P3-1 | M1 | P4-1 | C0 (devel and macOS on dispatch only: Change, cost) |
| P3-2 | I1 | P4-2 | C2 (parsnip floor dropped for a run-time check) |
| P3-3 | M1 | P4-3 | C2 |
| P3-4 | I1 | P4-4 | B (moved from N) |
| P3-5 | M1 (both schedules) | P4-5 | B |
| P3-6 | M2 | P4-6 | C0 |
| P3-7 | M1 with P4-23 | P4-7 | I2 (interval parts), N2 |
| P3-8 | C2 (moved from M) | P4-8 | B (README rewrite) |
| P3-9 | M2 | P4-9 | I2 (interval parts), N2 |
| P3-10 | G (backtest engine), I2 | P4-10 | D (exp_smoothing), J1 (naive, window), N2 |
| P3-11 | last, measure first | P4-11 | B (dataset classes), C2 (data-raw script, regeneration), N2 (vignettes, links) |
| P3-12 | M1 | P4-12 | N1 (remaining sub-items), I2 (interval parts) |
| P3-13 | M1 | P4-13 | M2 (remaining sub-items) |
| | | P4-14 | N1 (recursive, chunk_size), J1 (window), N2 (rest) |
| | | P4-15 | N1 (remaining tests), C2 (CI leg) |
| | | P4-16 | run 3 step 0 |
| | | P4-17 | run 3 step 0 (context, bare expectations, lubridate), N1 (rest) |
| | | P4-18 | N1 (including step_mutate_at) |
| | | P4-19 | M1 (print, predict.recursive else), M2 (nested) |
| | | P4-20 | J1 (naive, window), M1 (others) |
| | | P4-21 | J1 (naive, window), N2 |
| | | P4-22 | N2 (all) |
| | | P4-23 | M1 (method, newxreg); .pred_res rename dropped as latent |

New items found in review, not in the backlog:
- set_fit without pkg (fixed in B).
- library(tidyverse) in vignettes (C0) and library(tidymodels) in vignettes (C2).
- The modeltime and fcflow .onLoad clash (B).
- tune dropping the recursive wrapper (documented in G).
- The Brown spec init offset (D).
- Rd text that depends on other packages' installed versions through @inheritParams (C0, optional fix).

## Built once, reused

| Helper | Built in | Used by |
|---|---|---|
| Time step, horizon index, intermittency stats | S | D, E, J1, G, I2, K, L |
| Time-ordered holdout split | S | F2, G, I2 |
| Pluggable recursive loop | R | F, H1, K |
| Engine template (pkg in set_fit, check_args, base-R reference test) | D | J1 |
| Resample engine and .resample_results schema | G | H2, I2, J2, K, L |
| Base class for non-parsnip models | H1 | K |
| Interval and score metrics | I2 | J2, L2 |
| Rename script and map | B0 | B, G and H sources, any pre-rename branch |

## If time is short, cut in this order
1. K.
2. P3-11.
3. L2 (reconciled intervals).
4. Nested weighted ensembles.
5. Nested per-horizon intervals in I2.

## Owner decisions, by when they are needed
Agents should not choose public names or change behaviour on their own. Each memo is answered before the run that needs it, so no agent stops midway.

Memo 1, before runs 1 and 2 (environment and rename):
1. Approve the environment changes (JOBS.md section 11): a new personal environment for this project with only packagemanager.posit.co and cdn.posit.co allowed, its setup script, the git hooks, a narrow allow rule for pushing wip/* and run/* branches from the main session, and CI dispatch from the session. Disable the "Commands" workflow now.
1a. Which identity must commits use? The Default environment's setup script, on every fresh container, sets user.name and user.email in every checkout to a different personal identity (not the elkronos noreply address), turns commit signing off, and overwrites .git/hooks/commit-msg with a simpler hook. It has not run on this container yet, so the repo shows elkronos today. Choose one identity, and say whether commits should be signed (the global config signs through /tmp/code-sign, which the Default script turns off per checkout). The new setup script and the hooks will enforce it, and every run aborts at bootstrap on a mismatch.
2. Where should the tools and rename map live durably? Options: a private repo of yours, a non-default branch, or rebuild each time from a copy kept in the session.
3. Freeze the rename map (draft: plan-review/rename-map-draft.tsv). Choose names for nested_mdl_time, mdl_forecast_tbl, mdl_nested_forecast_tbl and the nested column .modeltime_tables. Confirm fc_ensemble and the reserved G/H names.
4. Choose the prose term that replaces "Modeltime Table" (273 mentions) and the print headers.
5. Confirm dropping pull_modeltime_model and update_modeltime_description outright.
6. Should the unreleased P0 to P2 NEWS entries use the new names?
7. Rename the GitHub repo to fcflow? Publish a pkgdown site, or keep it as an artifact only? Both decide the URL fields.
8. Check in a browser that the name fcflow is free on CRAN, Bioconductor and GitHub (CRAN is not reachable from here, and allowing cloud.r-project.org for this alone is not worth it).
9. .onLoad: abort with a clear message when upstream modeltime already registered the models (recommended)?

Memo 2, before run 3 (all of it is needed by run 3's lanes or run 4):
10. Authors@R: add Matt Dancho (aut) and Business Science (cph)?
11. R floor 4.1.0. Version floors only where the local library meets them, with run-time checks for the rest (parsnip >= 1.4.1 becomes a run-time check on the xgboost path, not a DESCRIPTION floor), while the 2024 library stays as the lower-versions check?
12. Light install moves prophet, xgboost and StanHeaders only? Rebuild data/m750_models.rda without the prophet model (recommended), or keep it?
13. CI: the PR matrix (ubuntu release only), the minutes budget and stop rule (JOBS.md section 10), and whether you have GitHub Pro for required checks.
14. M1: should unknown dots in fc_forecast error or warn? May arima_boost's default method change from CSS-ML to ML (results change)?
15. Brown:
    - Fix the regression init offset, or keep the script's behaviour?
    - Keep the spec's NA abort (it is reachable through fit_xy() and recipe workflows) and add an abort on missing periods for the formula path?
    - Abort on a fixed alpha outside (0, 1) instead of clamping?
    - HoltWinters as the exact reference, and the forecast::ets test as a loose check (a >= 0.2, tolerance about 1e-3) instead of 1e-8?
    - Regressors ignored without a message, as the ets engine does?
16. Approve the fc_check_data() spec (API and output shape).
17. J1:
    - New intermittent_reg() spec (recommended) or exp_smoothing engines?
    - Fixed default weights, or a bounded search?
    - Clamp negative interval bounds for demand?
    - Confirm no new mean engine (document window_reg instead).
18. One PR per run from the run branch (recommended: fewer CI minutes, no cross-PR commits), or one PR per phase, stacked with a fixed merge order per run?

Memo 3, before runs 5 to 7 (tailor, resampling, ensembles, nested):
19. tailor:
    - Recursive models: apply the tailor at each step (recommended, through lane R's loop) or once at the end?
    - Bounds: should monotone adjustments such as clipping also apply to the interval bounds?
    - Approve the two-stage refit and the default calibration share.
20. If the current R library does not exist by run 5, use the fallback schedule (G and M2 in run 5f, H and I1 in run 6f, F in run 7f, with every F test iteration on CI)?
21. G:
    - Native resample engine instead of the tune wrapper (recommended)?
    - The .resample_results schema and the control_fc_resamples() name.
    - Does refit keep or drop resample results?
22. H:
    - Rewrite ensembles on core machinery instead of copying upstream modeltime.ensemble (recommended; reason: upstream redefines the parallel helpers and would undo the P1 fixes, and most of its code duplicates core logic P0 to P2 fixed)? This is the largest estimate in the plan.
    - Keep ensemble_average() and the other ensemble_* names, or rename to fc_ensemble_*?
    - A failed sub-model: abort, or warn and renormalise?
    - Should stacking's meta-learner CV be time-ordered?
    - Are nested weighted ensembles in scope?
23. I1: column names for extra levels (.conf_lo_80 and .conf_hi_80)?

Memo 4, before runs 8 and 9 (intervals, direct, reconciliation):
24. I2: approve the spec. Where do per-horizon residuals come from (resample origins, pooling across ids, or both), and the fallbacks for sparse horizons?
25. K: keep it or defer it? Rows past the horizon: error or NA?
26. L: approve L1 (point methods, run 8) and L2 (recomputed intervals, run 9)? Which methods go in L1?
27. P3-11: drop it if the size measurement after G, H and K shows little left to remove?

## Critic review (version 2.1)

Applied, after checking each issue's evidence (JOBS.md changes are listed there as well):
- Run 3 lanes no longer rewrite the same test files: B renames the seven P1 and P2 test files, and run 3's step 0 makes every bulk test edit once before the lanes branch.
- Test attaches stay, made conditional in setup.R; the month() quirk is fixed by lubridate:: qualification (P4-17), not by C2.
- C2's tidymodels swap covers the seven vignettes, with a full dispatch before handover.
- Brown keeps the spec's NA abort (reachable through fit_xy and recipes, checked) and adds a missing-period abort; regressors and the ets tolerance are now stated.
- B0's rename rule rewrites modeltime:: in R/ and tests; counts come from the post-P2 tree.
- The holdout helper moved to S, P3-5 to M1, and a fallback run table exists.
- The recursive loop becomes pluggable once (lane R, run 4) before F, H1 and K.
- P4-14's recursive assertions moved to N1, ahead of lane R.
- Wall times use measured slot use per lane count; totals no longer double count the lane benefit; owner handovers and CI waits are named.
- L split into L1 (run 8) and L2 (run 9); I1 moved to run 7 after M2; J2 moved to run 9.
- Runs start from main with the previous run's PRs merged; one PR per run is the memo 18 default.
- Run 3 needs memo 2; memo 2 is now "before run 3".
- step_mutate_at added to N1; predict.recursive's else branch to M1; P4-23's .pred_res part dropped as latent; parsnip floor dropped for a run-time check; P4-1's devel and macOS marked as a Change.
- P4-22 moved entirely to N2.
- m750_models: data-raw script and regeneration in C2, with a memo 2 question on rebuilding without prophet.
- H's rewrite instead of port is now a memo 3 question.
- N1 and M2 start from a list of P4-12, P4-13 and P4-15 sub-items already done in P1 and P2.
- I1 reviewed at D and J1 depth with suffixed column names in the collision matrix.
- C0: the dispatch concurrency group includes the set input, NOT_CRAN is set, the docs job is strict only for NAMESPACE and Rd file names and is not required, man/ is not rebuilt from the 2024 library, coverage runs weekly, and the push-to-main full check is skipped on an already green tree. The draft YAML in plan-review/ci/proposed/ carries the first three.
- Memo 1 asks which commit identity to use, because the Default environment's setup script sets a different one on every fresh container.
- JOBS.md: each run is two workflow invocations (lanes, then merged review) with pushes, CI and owner answers in the main session between them; merger, bootstrap and CI work are counted as agents; an Rscript wrapper with ulimit -v and a process-counted token pool replaces the 2-slot semaphore; the Design ledger gets a budgeted follow-up step instead of a claimed saving; STATUS.md and the ledger stay outside worktrees; the guard scans only added lines and exempts NAMESPACE and man/; a pre-push hook and a narrow allow rule limit pushes to wip/* and run/*; bootstrap checks identity and hook hashes; a self-wake every 1-2 hours pushes backups and resumes a dead run; the CI gate matches the pushed SHA and reruns a cancelled run once; a new personal environment replaces edits to Default; CI minutes are projected from the run schedule with a stop rule.

Applied in part:
- Datasets: the critic proposed moving the data-raw script into B or C2. It goes to C2 only. Regenerating in B would break B's gate that results are identical under the name map. The critic also overstated the impact: no example calibrates or forecasts m750_models (they add, drop, update and pluck), so a light install still runs them.
- C2 test attaches: dials and yardstick are already in Imports, unlike the critic's list. The fix still holds, because the tests call them without a namespace and need them attached.
- C2 tidymodels: README.Rmd does not call library(tidymodels), so only the vignettes and the 8 roxygen examples are added.
- Brown regressors: the critic proposed "message and ignore, as ets does". The ets engine ignores regressors without a message, so Brown does the same, and documents it.
- Wall times: the critic proposed 60 percent for runs under 3 lanes. The plan uses 60-75 percent, because P2 measured 75 percent once the owner's pause is excluded, and keeps the critical-path floor from the other timing issue.
- roxygen2 7.3.3 comes from Posit Package Manager once the host is allowed; the /tmp copy stays as the interim source, since the host is not allowed yet.

Not applied:
- The last issue in the list ("PLAN-v2 C0 review") arrived cut off, with no problem, evidence or fix text, so there was nothing to check or apply. The other C0 issues (concurrency, roxygen sync, docs job, minutes) are applied above.
