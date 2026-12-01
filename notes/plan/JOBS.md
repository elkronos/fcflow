# How the runs work (companion to PLAN-v2.md)

Lines starting with "Change:" mark a difference from how P0 to P2 ran.
Version 2.1 applies the critic review (list in PLAN-v2.md, "Critic review"): two workflow invocations per run, pushes and CI only from the main session, a memory guard instead of a slot semaphore, identity and hook checks after a fresh container, added-lines-only commit guards, a commit-matched CI gate, and a separate personal environment.
Evidence comes from 169 agent transcripts and 12 journals (plan-review/timing.json, findings.json) and from the CI analyst's notes.

## 1. What the past runs show

- Step times, measured: implement 45-60 min (P2 median about 57), review 25-40, fix 15-25, verify 5-19, integrate 31-63.
- A full gate costs about 12 min: suite 5.4-6.0, check --no-tests 1.5, harness about 3, worker library about 0.2.
- Slot use was 60% in P2, but 2.76 h of the idle time was a pause the owner asked for (02:08 to 04:53 UTC), which more lanes cannot recover. Without the pause, P2 used 16.5 agent-hours over 10.93 h (75%), and 1.8 of those agent-hours were redone steps. P1 design-integrate used 62%; P1 review-remaining reached 98% with 4 lanes in a pipeline.
- A single lane's chain sets a floor no lane count can lower: P2 forecast-core took about 6.5 h on its own (161 min implement plus 231 min of review, verify and fix), plus 2.5 h for integrate and the merged loop.
- The OOM kills in P2 came from a reviewer's ad hoc scenario scripts, run as main and branch at the same time, each with 2 PSOCK workers, while another agent ran benchmarks (logs: "10611 Killed" at 01:34, "11370 Killed" and "11371 Killed" at 02:00). The machine has 15 GB and no swap. The reviewer then added ulimit -v 6000000 itself.
- The owner was silent from 05:30 to 12:58 UTC during P2, while round 1 and later produced Design items. A running workflow cannot take input; its args are fixed at launch.
- About 58% of P2 agent time went to R runs and polling them. P2 ran at least 21 full suites, 46 snapshots, 58 worker-library builds and 18 checks. Much of that repeated work on the same commit.
- Findings by round, P1 and P2 together: round 1 found 66, round 2 found 12, round 3 found 12, rounds 4 and later found 4. 61% of findings from round 2 onward fell into four input classes that can be listed in advance:
  - id variants
  - calendars
  - column names that collide with internal names
  - recipes that reorder rows
- Verifiers confirmed 131 of 131 findings in fix loops. They changed severity on 8 of 94 findings.
- "Design:" items were 57% of P2 findings and needed a separate follow-up run.
- Failures seen:
  - A null stage dropped work.
  - 529 errors returned null after commits had landed.
  - A kill lost a 67-min step.
  - A fixer wrote commit trailers because the system reminder outranked the task text. The grep checked the diff, not the message.
  - Local packages could not show the ggplot2 4.0 failure.

## 2. Run layout

- One workflow runs at a time on the machine. Each workflow uses at most 2 agents.
- Change: memory, not slots, is what to guard. Every Rscript an agent starts goes through one wrapper (rsafe.sh) that:
  - sets ulimit -v to about 5 GB per R process;
  - takes tokens from a machine-wide pool of 4, counted in R processes with workers included (a run with 2 PSOCK workers takes 3 tokens), and waits when the pool is empty;
  - logs the command, its token count and its peak memory.
  Prompts forbid running main and branch probes at the same time; they run one after the other. A 2-slot semaphore on suite, harness and check runs would not have prevented P2's kills, and with at most 2 agents it never blocks.
- Change: use as many independent lanes as a run has, in a pipeline(). When one lane sits in a serial review or fix chain, the other slot takes work from another lane. Balance lanes by expected agent-hours, not by item count. Only runs 3, 4 and 9 of PLAN-v2's table have 3 or more independent lanes; the others run near one slot for long stretches, and their wall time is estimated from the longest lane's chain (PLAN-v2, "How the wall time is computed").
- The savings this plan claims are critical-path cuts: fewer review rounds, verify folded into the fixer, a cached gate, and a shorter integrate. They are not higher slot use.
- Change: start infrastructure work (harness extensions, matrices, specs for the next run) beside the first implement step. Do not run it alone first; the P2 harness ran alone for 44 min.
- Change: merge each lane into the run branch as soon as its loop ends. A workflow script cannot run a shell, so a low-effort merger agent runs merge-lane.sh (merge --no-ff plus the cached gate) and returns the gate summary, about 12-15 min per lane. A conflict or a red gate goes to a fixer. Integrate stops being a 63-min agent.
- A phase's merged review loop uses one slot. Fill the other slot with the first step of the next run's additive lane, or with drafting the next memo's specs.
- Change: each run is two workflow invocations, because a script has no shell or filesystem access, cannot push, and receives args only at launch:
  - Workflow A: bootstrap agent, lanes, merger agents, final gate. It returns the result JSON (the main session writes it to disk).
  - Between A and B, the main session pushes the run branch, dispatches CI, polls it, reads failed logs, and collects the owner's answers to Design items.
  - Workflow B: merged review and fix rounds, launched with the CI failures and the owner's answers in args, then the final gate on both libraries. A's work is already on the run branch and in the result JSON, so a dead B is resumed from its own cache without touching A.
- How runs and PRs connect (PLAN-v2, "How runs and PRs connect"): each run starts from main with the previous run's PRs merged; the default is one PR per run from the run branch (memo 18). With per-phase PRs, they are stacked with a fixed merge order per run, and a lane branch is rebased by script onto main after earlier PRs merge. NAMESPACE, man/ and NEWS.md are regenerated, never merged by hand. The result JSON records each PR's base SHA.

## 3. Step sizing

- One step is one item group in one area, sized to 45-60 min, with its own commits. A kill then costs at most one step.
- Splits in this plan:
  - B: script, gates, prose.
  - Run 3 step 0: one scripted step on the run branch before the lanes branch.
  - C2: dependencies and guards; examples and dataset; tests.
  - M1: data-mask sweep; small API items.
  - D: implement; tests and docs.
  - J1: drift; intermittent engines.
  - F: F1; F2 refit; F2 nested and workflowset.
  - G: engine and accuracy; plot, docs and tests.
  - R: one step (the loop refactor), then its review.
  - H: average and weighted; recursive ensembles on R's loop; nested; stacking.
  - I2: .h and per-h sets; multi-origin and coverage; metrics; by-h accuracy and docs.
- Every step prompt says: check what is already committed first (git log base..HEAD and STATUS.md), and update STATUS.md after each commit. A rerun then continues instead of redoing work.
  - STATUS.md and the Design ledger live in the run's scratch folder (scratchpad/<run>/status/<lane>.md), outside every worktree, never as repo content. Each worktree also lists them in .git/info/exclude, and guard.sh rejects any diff that adds STATUS.md, a ledger or any file outside the package layout. Reason: in a worktree, git add -A would put them in a PR, and R CMD check reports them as non-standard files.
- Default rule for implementers: keep main's behaviour unless it errors. Any other behaviour choice goes into the report as a question, not into the code.

## 4. Templates by kind of phase

### Mechanical (B; run 3 step 0; the Rd, NEWS and scripted parts of N1 and N2)
1. Run the idempotent script on a fresh worktree. The commit order is fixed (B: moves, rename, registry, zzz.R, aliases, data, roxygen, prose).
2. Scripted gates (PLAN-v2, B). A red gate stops the run with the gate log.
3. One agent writes the judgment text (prose, NEWS, README) from the owner's decisions.
4. One review round with two lenses in parallel (completeness; user-facing text). Then a fixer. No second round unless round 1 finds code misses.
5. CI gate, then handover.

### Bug batch (M1, M2, N1)
1. A failing test per item first, then the fix, one commit per item.
2. The harness with an allowlist of intended diffs per item. Anything outside the allowlist is a finding.
3. Round 1: a bug lens, plus the edge-case matrices. Then a fixer.
4. Round 2 only if round 1 confirmed more than 2 issues or any of medium severity.

### New feature (D, E, F, I1, I2, J1, J2, K, L)
1. Spec or API note approved by the owner in the previous memo. No implementation starts from plan text alone.
2. Implement steps of 45-60 min. The implementer writes reference tests (base R, a reference package, or hand cases).
3. Round 1 with two lenses: (a) correctness against the spec or the reference, where the reviewer reimplements the math independently; (b) integration and edge cases, starting from the matrices. Then a fixer.
4. Round 2 on the fix diff only, with the cached gate. Stop unless it finds medium or worse.
5. Round 3 only for core-path changes over about 300 lines in forecast, calibrate, refit or parallel code (F, I2, K), and only when the round 2 fixes touched non-test R code.
6. The harness shows existing outputs unchanged.

### Port (G, H)
1. API note approved (memo 3), including what is not ported.
2. The rename script runs over the ext sources into a scratch folder. Nothing is copied into R/ without passing dupdefs.R. Upstream redefines setup_parallel_processing, finish_parallel_processing and get_operator; a copy would silently revert P1 fixes.
3. Implement steps rewrite on core machinery.
4. Fidelity harness: upstream modeltime plus modeltime.resample and modeltime.ensemble from main, installed in a scratch library, against the port. Use deterministic models and a tolerance. Every difference must be a documented fix.
   This needs tune >= 2.0, tictoc and progressr, which means the current library. Fallback: patch the upstream DESCRIPTION floors down to tune 1.2.0 and stub tictoc.
5. Rounds as for a new feature. H will likely need 3 rounds.

### CI and infrastructure (C0)
1. YAML from the drafts in plan-review/ci/proposed/. The draft's concurrency group now includes the dispatch input, so set = full and set = pr on the same branch do not cancel each other, and env sets NOT_CRAN: true.
2. The main session (not an agent) pushes the branch and dispatches set = full and set = pr on it. It reads the failed-job logs (failed_only, tail_lines 300) and passes them to a fix agent, launched as a new workflow with the logs in args.
3. One lens: triggers, permissions, token use, action versions, cost.
4. The gate is a green PR check and one green dispatched full run, each matched to the pushed commit (section 10). The full run counts only when its jobs list shows "full (ubuntu, release)" with conclusion success; a green set = pr dispatch on the same commit never stands in for it.

## 5. Review lenses and rounds

| Phase | Round 1 lenses | Further rounds | Separate verifier |
|---|---|---|---|
| C0 | CI and security | none | no |
| B | completeness (gates); user-facing text | only for code misses | no |
| C2 | packaging (depends-only check); docs and tests | only if hard-deps job finds gaps | no |
| M1, N1 | bug plus matrices; "can this test fail" for N1 | if more than 2 confirmed | no |
| M2 | attribute consistency; parallel against sequential | 2 rounds | no |
| D, J1 | numerical reference; integration and edge cases | round 2 on fixes | no |
| E | calendars and edge cases; API and speed | round 2 on fixes | no |
| F | equivalence on both libraries; time order and leakage; integration | up to 3 | high severity only |
| G | fidelity to upstream; leakage and ordering | round 2: failures, parallel, seeds | high severity only |
| H | fidelity; alignment and failures | rounds 2-3: recursive refactor, nested, parallel | high severity only |
| I1 | bug plus byte-identical harness and the column-name matrix with suffixed names (.conf_lo_80) | round 2 on fixes, stop unless medium or worse | no |
| R (recursive loop) | equivalence on every recursive scenario | none unless needed | no |
| I2 | statistics with Monte Carlo coverage; numerical; bugs | up to 3 | high severity only |
| K | bugs; leakage and statistics | round 2, round 3 if needed | high severity only |
| L | math against frozen hts values; bugs and API | 2 | no |
| Run merge | interactions and flows | second only if round 1 fixed medium or worse | one quick verifier |

- Change: there is no separate "check" lens. R CMD check --as-cran on both libraries, with a NOTE diff against main, is a script in the gate. A 29-min check agent found one DESCRIPTION issue.
- Change: for areas under about 300 changed lines, fix and regression checks run as one lens. In P1, 23% of round 1 findings were duplicates across those two lenses.
- Rounds 2 and later get the full list of earlier finding and Design titles, so nothing is reported twice.

## 6. Verification and Design items

- Change: fold verification into the fixer. The fixer:
  - reproduces each finding first;
  - writes the failing test;
  - sets caused_by_branch and re-rates severity;
  - returns "not reproduced" items to the next reviewer.
  Keep a separate verifier only for high-severity findings, Design items going to the owner, and the merged round. This saves 6-19 min of wall time per round and about 51 agent-min in a P2-sized phase. In fix loops, 131 of 131 findings were confirmed.
- Design items. The main levers are the default rule "keep main's behaviour unless it errors" (section 3) and the memos answered before each run.
  - Workflow A returns its Design items in the result JSON. The main session writes them to the run's Design ledger (in the scratch folder) and asks the owner.
  - Budget one short follow-up step per phase (about 0.5-1 agent-hour), run in workflow B with the answered ledger in args. If the owner has not answered when B starts, B leaves those items as they are and lists them in the handover.
  - Change from the earlier draft: no saving is claimed here. A running workflow cannot take the owner's answers, and in P2 the owner was away while the Design items came in.

## 7. Guards

Authorship and wording. This is the owner's rule; the trailer incident shows prompts alone are not enough.
- Owner action: put the no-trailer rule in the user-level instructions file, or set commit and PR attribution to empty in settings. Either has user authority; text inside a workflow prompt does not.
- Commit identity: the owner chooses it in memo 1 (item 1a). Today the repo-local config says elkronos <130187349+elkronos@users.noreply.github.com>, but the Default environment's setup script sets a different personal identity in every checkout on each fresh container, turns commit signing off, and overwrites .git/hooks/commit-msg. Below, "the chosen identity" means the owner's answer.
- With approval, install commit-msg, pre-commit and pre-push hooks in /home/user/forecast/.git/hooks. All worktrees share this folder, and it is not repo content. The hooks run guard.sh, which:
  - scans only added lines (git diff --cached -U0, lines starting with "+" but not "+++"), so context lines such as the NAMESPACE header line written by roxygen2 and earlier text never block a commit;
  - exempts NAMESPACE and man/ (both generated);
  - applies the banned-word list and the em dash check to the commit message and to prose: NEWS.md, README, vignettes and roxygen comment lines (#'), not to code. Banned words in existing roxygen text are only checked when a line is added;
  - keeps a short allowlist of known pre-existing phrases, in case a phase must touch such a line before C0 rewords it;
  - rejects trailer lines in the message and subjects of 72 characters or more;
  - rejects an author or committer other than the chosen identity;
  - prints the owner's rule in every rejection message (no tool mentions, no commit trailers, no em dashes, plain wording).
  The pre-push hook rejects refs/heads/main and any ref outside wip/* and run/*. Prompts forbid --no-verify.
- guard.sh also audits base..HEAD at every gate and before handover. A hook can be skipped; the audit cannot.

Null results, 529s and kills:
- Every mutating step goes through a wrapper. If agent() returns null, a low-effort recovery agent reads git log base..HEAD, git status and STATUS.md, and returns the same schema (or "nothing landed"). The step then reruns once in continue mode. Never pass {failed: true} on without the commit list.
- Wrap each pipeline stage in try/catch that returns a keyed sentinel, so an item is never dropped silently.
- A review lens that returns null is rerun once before the fixer starts.
- Every result records the base SHA and the branch head.

Durability:
- Worktrees, caches and the harness live in /tmp, which a container restart can reclaim. /home/user/forecast is a manual clone on the same filesystem (one device), so a fresh container loses unpushed branches, hooks, the harness and the scratch worktrees together. The global commit signing program is /tmp/code-sign.
  - With the owner's approval, the main session pushes wip/<run>-<lane> branches to the private origin before a run, after each lane merges into the run branch (workflow A's merger reports it; the main session pushes at the next wake), and after the run returns.
  - While a run is active, the main session keeps a self-wake every 1-2 hours (send_later, re-armed on each wake; it survives restarts). On each wake it pushes wip/* and run/* branches, checks that the workflow is alive, and, if it died, resumes it from cache.
  - The tools and the rename map are kept in a durable place the owner chooses (open question). bootstrap.sh rebuilds everything else at run start: tools library, main baseline snapshot and worker library, about 5 min.
- Identity and hooks after a fresh container: the repo-local identity and hooks do not survive. The environment's setup script (section 11) sets the chosen identity and writes the full guard hooks inline (a setup script cannot fetch a private repo). It is merged with the Default script's lines the owner keeps, never a replacement that drops them.
- bootstrap.sh, before any agent starts, after any re-clone:
  - sets the repo-local user.name and user.email to the chosen identity;
  - checks the effective user.email (git config --get user.email in the repo and in one worktree), the sha256 of the commit-msg, pre-commit and pre-push hooks against the expected hashes, and that core.hooksPath is unset;
  - aborts the run on any mismatch. Without this, a fresh container either stops every step (P2's rule tells agents to stop when the identity is not the expected one), makes the guard refuse every commit, or lets commits carry the wrong identity.

CI result:
- The CI gate treats a missing or null run result as a failure, never as a pass. A cancelled run is rerun once before it counts as a failure, and is never sent to a fixer.

Pushes and dispatches:
- Only the main session pushes and dispatches CI. Workflow subagents are non-interactive (requestNonInteractive is true in every agent's meta file), so an approval given in chat does not reach them.
- The settings allow rule is limited to git push origin wip/* and run/*, backed by the pre-push hook. Agent prompts forbid pushing and dispatching. The main session dispatches set = all-os only when the owner asks.

Owner handover rule: every terminal command given to the owner assumes a fresh zsh session. No reliance on an earlier cd, variable, alias or clone; name the repository explicitly (gh --repo elkronos/forecast or gh api repos/elkronos/forecast/...), check gh login first, and use no inline comments.

## 8. Shared caches and harness

- Change: gate.sh <tree> <base> is keyed by the tree hash (git rev-parse HEAD^{tree} plus a hash of any dirty diff). It runs:
  - the worker library;
  - the suite in 2 balanced shards when the other slot is idle (about 3.5 min instead of 6);
  - R CMD check --as-cran with a NOTE diff against main;
  - the harness compare plus the matrices;
  - guard.sh;
  - the dupdefs and pkgdown-index checks.
  It writes gates/<hash>/summary.txt. A second call on the same tree prints the cached result. A flock per hash stops two agents gating the same tree. Expected saving: 1.5-2 agent-hours per P2-sized phase. Every R process in it goes through rsafe.sh (section 2).
- The 12-min gate figure was measured before the matrices and the second library were added. Re-measure the gate after B0 and plan with that number.
- Main baselines (snapshot, check NOTEs, suite counts) are cached once per base SHA. Rebuild them after every merge to main and after B.
- During development, agents run filtered tests chosen by a changed-file to test-file map, with FCFLOW_QUICK_TESTS=true, and bundle probes into one Rscript per check. The full gate runs once per commit set through the cache.
- Harness after B: the ported snapshot.R and compare.R --map from B0. Each phase adds its new entry points to the scenarios and to the four matrices:
  - Column-name collisions: data containing each internal column name found in R/ (idx, .conf_lo, .value, ..rowid, s, q_val, conf_interval, .set, x and others). From I1 on, also the suffixed interval names (.conf_lo_80, .conf_hi_95).
  - Calendars: daily, business day, 6-day week, weekly, semi-monthly, dekadal, monthly, intraday sessions, ragged panels.
  - Id types: character, factor, integer, double, renamed, one-row series, all-NA series, unknown id.
  - Failures: partial, all models failed, zero rows, NA actuals.
- Phases that change results on purpose (M1 P3-3 and P3-7, I1 multi-level) list the expected diffs in an allowlist file read by compare.R.

## 9. Local runs that match CI

Today: R 4.3.3 with 2024 packages (parsnip 1.2.1, workflows 1.1.4, tune 1.2.0, forecast 8.21.1, xgboost 1.7.6). CI: R 4.6.2 with current CRAN (workflows 1.3.0, tailor 0.1.0, tune 2.x, ggplot2 4.x). The proxy returns 403 for CRAN, Posit Package Manager, cdn.posit.co and r-universe. archive.ubuntu.com and git over https to public GitHub work.

Plan, once the hosts are approved (section 11):
- Install R 4.6.2 from cdn.posit.co to /opt/R/4.6.2, beside 4.3.3, as on CI.
- Install about 230 packages as Linux binaries for Ubuntu noble from packagemanager.posit.co into a separate library: the package's closure plus tune, tailor, probably, tictoc, progressr, rcmdcheck, roxygen2 7.3.3 (also into the tools library) and covr. Expect 1-1.5 GB of disk (23 GB free) and 5-10 min. Do not build rstan, StanHeaders, prophet, xgboost or RcppEigen from source; that takes 1-2 h and can run out of memory. Posit Package Manager also serves source packages, so no CRAN host is needed.
- Use it in the final gate and the fixer's gate: one more suite and check as a second process. Keep the 2024 library as the lower-versions check and for the harness baseline. F, G and H also take a harness baseline on the current library.
- What it would have caught: the ggplot2 4.0 failure (PR 3), the P1 future export_vars high finding a round early, the codetools warning under --as-cran, and the Rd drift.
- Without the hosts: run CI on the branch from inside the run (section 10). F moves after H. G and H use the patched-floor fallback.

## 10. CI workflow changes

The changes land in C0 (PLAN-v2), using the drafts in plan-review/ci/proposed/:
- R-CMD-check.yaml:
  - PR: "check (ubuntu, release)" with --as-cran --ignore-vignettes and error-on warning; "roxygen up to date" (roxygen2 7.3.3 pinned, read-only).
  - "roxygen up to date" fails only when NAMESPACE differs or the list of Rd file names differs. It installs all Suggests, because roxygen needs them to resolve links (smooth::adam, gt, reactable, workflowsets) and @inheritParams prophet::prophet once prophet is in Suggests. It uploads the man/ text diff as an artifact without failing. It is not a required check. Reason: 19 uses of @inheritParams parsnip::predict.model_fit render text from the installed parsnip (1.2.1 locally, 1.6.x on CI), so man/ text differs between libraries, and a fixer could never reproduce CI's text locally.
  - Push to main: full check with vignettes, skipped when a set = full dispatch already passed on the same tree (compare HEAD^{tree} with the head commit tree of the last green full dispatch, through gh api).
  - Weekly: release and oldrel-1.
  - Dispatch on any branch: pr, full, matrix (adds devel) or all-os (adds macOS and Windows, billed higher). Change from P4-1: devel and macOS run only on dispatch, for cost.
  - contents: read, timeouts of 30 and 60 min. Concurrency groups cancel superseded PR and dispatch runs; the dispatch group includes inputs.set, so a pr dispatch does not cancel a full dispatch on the same branch.
  - No Python, Java or Spark. NOT_CRAN is set by setup-r already (seen in the CI log); the draft now also sets NOT_CRAN: true in env.
- test-coverage.yaml: weekly and dispatch only. Change: today it runs on every PR push and again on the merge, about 9 min each.
- pkgdown.yaml: dispatch only. It builds the site as a run artifact and deploys nothing; on a private repo, Pages would be public unless the account is on Enterprise Cloud.
- pr-commands.yaml: deleted. Any comment starting with /document or /style under the owner's account makes it commit to the PR branch with a write token. Agents post as the owner.
- C2 adds a "hard dependencies only" job on the weekly and dispatch events, which is also P4-15's leg without doFuture.
- Optional: .github/dependabot.yml for monthly action updates.
- Change: a CI gate inside every run, between workflow A and workflow B (section 2):
  1. The main session pushes the run branch (narrow allow rule, section 7) and records the pushed SHA.
  2. It calls actions_run_trigger(R-CMD-check.yaml, ref = branch, set = full) and notes the time.
  3. It polls actions_list (list_workflow_runs), about 15-20 min. A candidate run has head_sha equal to the pushed SHA, event workflow_dispatch, and was created after the dispatch; an earlier run of the same branch never counts. Dispatch runs are titled "R-CMD-check, set <set>" (run-name), so display_title "R-CMD-check, set full" picks out the full run. The gate accepts a candidate only if actions_list list_workflow_jobs on its id lists "full (ubuntu, release)" with conclusion success, the same test tree-gate applies. The run conclusion alone never counts: a set = pr run skips every full job and still ends in success.
  4. A cancelled run is rerun once. On failure, it reads get_job_logs(failed_only, tail_lines 300) and passes the failures to workflow B's merged fix round in args.
  The owner gets the PR only when that run is green.
- Cost, projected from the run schedule rather than per month:
  - Per run with one PR (memo 18 default): PR check 2-3 pushes at about 15 min, the docs job about 5-10, the in-run full dispatch about 25 (plus reruns), the push-to-main full check 0-25 (skipped on an already green tree). About 70-100 minutes.
  - 10 runs plus C0 and B: about 850-1,200 minutes, plus about 150 a month for the weekly run and about 40 for weekly coverage, plus C0's 2-4 inventory dispatches.
  - With one PR per phase (about 19 PRs) it is about 1,800 minutes, close to the Free plan's 2,000 a month if the runs fall in one month. That is the main reason memo 18 recommends one PR per run.
  - Stop rule: the main session keeps a running total of the month's minutes before each dispatch (the billing page if the owner shares it, otherwise the sum of job durations from actions_list, with macOS counted at 10x and Windows at 2x). Above about 1,500 minutes, it stops in-run dispatches, relies on the PR check only, and tells the owner. With a $0 spending limit, CI stops when the minutes run out and every CI gate fails.
  - One all-os run adds about 200-250 Linux-equivalent minutes.

## 11. Changes the owner must approve

The session runs on the owner's Default environment today. Default applies to all of the owner's future sessions for any repository, already has a setup script, and allows only api.crossref.org beyond package registries. Its setup script sets a different personal identity in every checkout, turns commit signing off and overwrites the commit-msg hook (section 7). update_environment replaces a whole setup script, so editing Default would either drop those lines or keep the wrong identity.

| Change | Why | When |
|---|---|---|
| Memo 1, item 1a: which identity commits must use | the Default setup script sets another one on every fresh container | before run 1 |
| A new personal environment named for this project, allowing only packagemanager.posit.co and cdn.posit.co; move this session to it (network only) | keeps the hosts and the R install off Default, which every other repository uses. The session has more than one repository attached, so the environment covers all of them | before run 1 (the library is needed by run 5) |
| If the proxy log shows downloads redirected to another host, allow that exact host too | binaries may be served from a second host | when seen |
| Its setup script: guarded with if [ -d forecast ]; sets the chosen identity; writes the commit-msg, pre-commit and pre-push hooks inline (a setup script cannot fetch a private repo); installs R 4.6.2 and the current library and roxygen2 7.3.3 from Posit Package Manager. Carry over the Default script lines the owner keeps; drop the rest | survives container restarts; a failing script stops sessions from starting, so every step is guarded | with the environment |
| Git hooks in /home/user/forecast/.git/hooks now (the setup script restores them later) | block trailers, banned words, wrong identity and pushes outside wip/* and run/*, whatever an agent decides | before run 1 |
| No-trailer rule in the user-level instructions file or attribution settings | gives the rule user authority over the system reminder | before run 1 |
| A settings allow rule for git push origin wip/* and run/* only, used by the main session; CI dispatch from the main session | backups outside /tmp, and CI inside runs; subagents are non-interactive, so they never push | before run 1 |
| GitHub: disable the "Commands" workflow now | removes the write-token workflow before C0 deletes it | now |
| GitHub Actions settings: read-only workflow token, fork PR workflows off, spending limit $0 | least privilege and a cost cap (see the stop rule in section 10) | before C0 merges |
| GitHub Actions settings, allowed actions: actions created by GitHub, plus the owner patterns r-lib/* and quarto-dev/* | r-lib/actions/setup-r-dependencies@v2 calls quarto-dev/quarto-actions/setup, and the runner resolves nested actions at "Set up job" even behind an if, so a list without quarto-dev fails every R job there. Owner patterns, because it is not confirmed that a path pattern such as r-lib/actions/* covers subpath actions | after C0's first green dispatched run; then rerun that run once, and turn the setting off again if the rerun fails at "Set up job" |
| Required check "check (ubuntu, release)" only (needs GitHub Pro on a private repo). "roxygen up to date" stays optional | a red PR cannot be merged; the docs job's man/ text depends on library versions | after C0's first green run |
| Do not dispatch the current R-CMD-check.yaml | Spark and macOS, about 650 minutes | until C0 lands |

Not needed: cloud.r-project.org (Posit Package Manager serves source packages too, and the owner can check the fcflow name on CRAN in a browser), r-universe, api.github.com, codeload.github.com. The current packages, including tailor and workflows 1.3, are on Posit Package Manager.

## 12. Scripts to build in B0

All live outside the repo. bootstrap.sh restores them.
- bootstrap.sh: re-clone /home/user/forecast if missing; set the repo-local identity and check identity, hook hashes and core.hooksPath (section 7), aborting on a mismatch; tools library (roxygen2 7.3.3 from Posit Package Manager, or until then copied from scratchpad/p1/review-p1-r2-both/roxlib); main baseline snapshot; worker library; gate cache folder.
- rsafe.sh: the Rscript wrapper with ulimit -v and the machine-wide token pool counted in R processes (section 2).
- merge-lane.sh: merge --no-ff of a lane into the run branch, then the cached gate; run by a low-effort merger agent.
- rename.R plus rename-map.tsv: idempotent. It also converts any branch started before B and the ext sources.
- gate.sh, guard.sh, plus hook wrappers for commit-msg, pre-commit and pre-push. Their sha256 hashes are recorded for bootstrap.sh to check.
- run-tests.R: package name from DESCRIPTION, per-file timing, shards, FCFLOW_QUICK_TESTS.
- make-worker-lib.sh: package name from DESCRIPTION. Fresh libraries only, so an old modeltime install cannot give a false green.
- Harness: snapshot.R, compare.R --map and --allow, the four matrices, and later the fidelity harness for G and H.
- news.R: assembles NEWS.md from per-lane fragments kept outside the repo, in a fixed order, checks wording and drops duplicates.
- dupdefs.R: functions defined more than once across R/.
- pkgdown-index.R: every export is in _pkgdown.yml or has @keywords internal; pkgdown fails otherwise.
- ci-gate (steps the main session follows, not a script an agent runs): push, dispatch, poll with the head_sha match, require "full (ubuntu, release)" with conclusion success in the run's jobs list, rerun a cancelled run once, fetch failed logs. A null result counts as a failure.
- STATUS.md and the Design ledger template, kept in the run's scratch folder.

A workflow script can only call agent(), parallel(), pipeline(), phase() and log(); it has no shell or filesystem access, and its args are fixed at launch. So every shell step is an agent, and pushes, CI and owner answers happen in the main session between two invocations.

Workflow A (lanes), per run:
1. A bootstrap agent (low effort): runs bootstrap.sh and returns its check results. A failed identity or hook check ends the run.
2. pipeline(lanes) with per-stage try/catch.
3. In each lane: safeStep(implement), with a recovery agent on null.
4. Review loop: lenses, fixer with repro. Design items go into the lane's result.
5. A merger agent per lane (low effort): merge-lane.sh plus the cached gate.
6. Final gate on the run branch.
7. Return the result JSON: base and head SHAs, lanes, gate summaries, Design items.

Main session, between A and B:
- Write the result JSON and the Design ledger to the scratch folder, push the run branch and wip branches, run the CI gate (section 10), ask the owner the Design questions.

Workflow B (merged review), launched with the CI failures and the owner's answers in args:
1. Bootstrap agent.
2. Merged round with the CI failures, plus the Design follow-up step (section 6).
3. Fixer, then a second merged round only if the first fixed medium or worse.
4. Final gate on both libraries.
5. Return the result JSON; the main session writes it, pushes, and hands the PR over.

Count the overhead agents in each run's estimate: bootstrap (about 5-10 min, twice), one merger per lane (12-15 min each), the main session's CI polling (15-40 min of wall time, no slot), and the Design follow-up step (0.5-1 agent-hour per phase).
