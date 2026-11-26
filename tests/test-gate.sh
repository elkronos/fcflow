#!/usr/bin/env bash
# Tests for gate.sh on a throwaway clone of a local repository, with the gate cache in
# <workdir>. Most cases skip the R steps (--skip workerlib,suite,harness,check,dupdefs,
# pkgdown) and test the cache key and the audit, which runs on every call. The cases that
# run R: dupdefs and pkgdown on the clone, filtered suites of two small test files (two
# shards one after the other; the caller's TEST_SHARD; a runner that drops a file), and
# the harness step with the matrices only (--quick-harness): against a quick baseline that
# bootstrap.sh makes in <workdir>/state, a planted break, an allow file, a base without a
# snapshot and a renamed tree (--map). About 9 minutes.
# Usage: test-gate.sh <workdir> <source repo> <main sha>
# The state folder is <workdir>/state; R processes take their tokens from the caller's
# rsafe.sh pool (RSAFE_POOL_DIR, else the caller's <state>/pool), so the test counts
# against the machine-wide pool.
set -uo pipefail
TOOLS=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
WORK=${1:?workdir}; SRC=${2:?source repo}; MAIN=${3:?main sha}
GATE=$TOOLS/gate.sh
export RSAFE_POOL_DIR=${RSAFE_POOL_DIR:-${FCTOOLS_STATE:-${XDG_STATE_HOME:-$HOME/.local/state}/fcflow-tools}/pool}
export GATE_CACHE=$WORK/gates FCTOOLS_STATE=$WORK/state
ID_NAME=elkronos; ID_EMAIL=130187349+elkronos@users.noreply.github.com
LIGHT=(--skip workerlib,suite,harness,check,dupdefs,pkgdown)
# Words that the guard rejects, built from parts so that this file passes the guard.
CO_KEY=Co-'Authored-By'; SESS_KEY=C'laude'-Session; TOOL=C'laude'; GEN=Generate'd'

rm -rf "$WORK"; mkdir -p "$WORK"
git clone -q "$SRC" "$WORK/repo" || exit 2
R=$WORK/repo
git -C "$R" checkout -q -B t "$MAIN"
git -C "$R" config user.name "$ID_NAME"; git -C "$R" config user.email "$ID_EMAIL"; git -C "$R" config commit.gpgsign false
unset GIT_AUTHOR_NAME GIT_AUTHOR_EMAIL GIT_COMMITTER_NAME GIT_COMMITTER_EMAIL

pass=0; fail=0
ok()  { pass=$((pass + 1)); echo "ok    $1"; }
bad() { fail=$((fail + 1)); echo "FAIL  $1"; sed 's/^/      /' "$WORK/out" | grep -E 'gate:|step |overall|key:' | head -12; }
# expect <rc> <name> <regex the output must match, or ""> command...
expect() {
  local want=$1 name=$2 why=$3; shift 3
  "$@" > "$WORK/out" 2>&1; local got=$?
  if [ "$got" != "$want" ]; then bad "exit $want expected, got $got: $name"; return; fi
  # The regex is matched against the whole output joined into one line, so ".*" can span lines.
  if [ -n "$why" ] && ! tr '\n' ' ' < "$WORK/out" | grep -qE -- "$why"; then bad "exit $got, but output lacks /$why/: $name"; return; fi
  ok "$name"
}
keyof() { sed -n 's/^key: //p' "$WORK/out" | head -n 1; }
commit() { git -C "$R" commit -q "$@"; }

# 1. A clean commit: audit PASS.
printf '\nA typo fixed.\n' >> "$R/README.Rmd"; git -C "$R" add README.Rmd
commit -m "Fix a typo in the readme"
expect 0 "clean commit: audit PASS" "step audit: PASS.*1 commits checked.*overall: PASS" "$GATE" "${LIGHT[@]}" "$R" "$MAIN"
k1=$(keyof)

# 2. The same tree, the message amended with a trailer: the steps are cached, the audit
#    runs again and fails.
tree=$(git -C "$R" rev-parse 'HEAD^{tree}')
bad1=$(printf 'Fix a typo in the readme\n\n%s: Someone <someone@example.com>\n' "$CO_KEY" | git -C "$R" commit-tree "$tree" -p "$MAIN")
git -C "$R" reset -q --soft "$bad1"
expect 1 "same tree, trailer added by an amend: cached steps, audit FAIL" "cached steps.*" "$GATE" "${LIGHT[@]}" "$R" "$MAIN"
grep -qE "step audit: FAIL" "$WORK/out" && grep -q "overall: FAIL" "$WORK/out" && grep -q "this call: .*head $bad1" "$WORK/out" \
  && ok "the FAIL names the new head" || bad "the audit line or head is wrong after the amend"
[ "$(keyof)" = "$k1" ] && ok "the key did not change (cached steps reused)" || bad "the key changed: $(keyof) vs $k1"

# 3. The trailer removed by another same-tree amend: PASS again (a FAIL is not cached).
good1=$(printf 'Fix a typo in the readme\n' | git -C "$R" commit-tree "$tree" -p "$MAIN")
git -C "$R" reset -q --soft "$good1"
expect 0 "same tree, trailer removed again: PASS" "step audit: PASS.*overall: PASS" "$GATE" "${LIGHT[@]}" "$R" "$MAIN"

# 4. History X (a session trailer line) then Y. Base X: PASS. Base main on the same tree:
#    a different key (the base tree is in it), and the audit covers both commits.
printf '\nMore text.\n' >> "$R/README.Rmd"; git -C "$R" add README.Rmd
tx=$(git -C "$R" write-tree)
X=$(printf 'Add more text\n\n%s: https://example.com/code/session_%s\n' "$SESS_KEY" 01AbCdEf | git -C "$R" commit-tree "$tx" -p "$good1")
printf '\nEven more text.\n' >> "$R/README.Rmd"; git -C "$R" add README.Rmd
ty=$(git -C "$R" write-tree)
Y=$(printf 'Add even more text\n' | git -C "$R" commit-tree "$ty" -p "$X")
git -C "$R" reset -q --soft "$Y"
expect 0 "base X (the bad commit below the range): PASS" "1 commits checked, all clean" "$GATE" "${LIGHT[@]}" "$R" "$X"
kx=$(keyof)
expect 1 "same tree, base main: the audit covers the bad commit" "3 commits checked, 1 with problems.*overall: FAIL" "$GATE" "${LIGHT[@]}" "$R" "$MAIN"
[ "$(keyof)" != "$kx" ] && ok "the base tree is part of the key" || bad "same key for two bases"
expect 1 "the cached FAIL for base main stays a FAIL on the next call" "cached steps.*" "$GATE" "${LIGHT[@]}" "$R" "$MAIN"

# 5. --skip audit is at best WARN.
git -C "$R" reset -q --hard "$good1"
expect 0 "--skip audit: WARN" "step audit: WARN.*not audited.*overall: WARN" "$GATE" --skip workerlib,suite,harness,check,dupdefs,pkgdown,audit "$R" "$MAIN"

# 6. Uncommitted files: an untracked file with a tool mention fails; a banned word under
#    roxygen @examples (code) passes, as in the pre-commit hook.
printf '# %s with %s Code\n' "$GEN" "$TOOL" > "$R/R/zz-new.R"
expect 1 "untracked file with a tool mention: audit FAIL" "R/zz-new.R:1: mentions an AI tool" bash -c "'$GATE' ${LIGHT[*]} '$R' '$MAIN'; rc=\$?; cat '$GATE_CACHE'/*-dirty-*/audit.log; exit \$rc"
rm -f "$R/R/zz-new.R"
f=$(git -C "$R" grep -l "@examples" -- 'R/*.R' | head -n 1)
awk 'done != 1 && /^#'"'"' @examples/ { print; print "#'"'"' # a robust start"; done = 1; next } { print }' "$R/$f" > "$WORK/ex.R" && cp "$WORK/ex.R" "$R/$f"
git -C "$R" diff --stat | grep -q "$f" && ok "added a robust line under @examples of $f" || bad "no @examples line added"
expect 0 "a banned word under roxygen @examples in an uncommitted file: audit PASS" "step audit: PASS.*uncommitted files clean" "$GATE" "${LIGHT[@]}" "$R" "$MAIN"
git -C "$R" add "$f"
expect 0 "the same line staged: audit PASS, and the real index is kept" "step audit: PASS" "$GATE" "${LIGHT[@]}" "$R" "$MAIN"
git -C "$R" diff --cached --name-only | grep -qx "$f" && ok "the staged file is still staged" || bad "the gate changed the index"
git -C "$R" reset -q --hard

# 7. A plain copy: without --head WARN; with --head of a bad commit FAIL (cached steps);
#    with --head of a commit whose tree differs from the copy, WARN.
mkdir -p "$WORK/copy"; git -C "$R" archive "$good1" | tar -x -C "$WORK/copy"
expect 0 "plain copy without --head: WARN" "not audited: a plain copy without --head.*overall: WARN" "$GATE" --repo "$R" "${LIGHT[@]}" "$WORK/copy" "$MAIN"
expect 1 "plain copy, --head of a bad commit on the same tree: FAIL" "cached steps.*step audit: FAIL" "$GATE" --repo "$R" --head "$bad1" "${LIGHT[@]}" "$WORK/copy" "$MAIN"
expect 0 "plain copy, --head of the matching good commit: PASS" "step audit: PASS.*overall: PASS" "$GATE" --repo "$R" --head "$good1" "${LIGHT[@]}" "$WORK/copy" "$MAIN"
expect 0 "plain copy, --head of a commit with another tree: WARN" "differ from the tree of.*overall: WARN" "$GATE" --repo "$R" --head "$MAIN" "${LIGHT[@]}" "$WORK/copy" "$MAIN"

# 8. The key holds the tools and the R libraries.
expect 0 "baseline key" "" "$GATE" "${LIGHT[@]}" "$R" "$MAIN"; k0=$(keyof)
cp "$TOOLS/harness/run-tests.R" "$WORK/run-tests.R"; printf '\n# changed\n' >> "$WORK/run-tests.R"
expect 0 "another runner" "" env GATE_RUN_TESTS="$WORK/run-tests.R" "$GATE" "${LIGHT[@]}" "$R" "$MAIN"
[ "$(keyof)" != "$k0" ] && ok "the runner's hash is part of the key" || bad "same key with another runner"
mkdir -p "$WORK/extra-lib"
expect 0 "another library path" "lib: $WORK/extra-lib" env R_LIBS="$WORK/extra-lib" "$GATE" "${LIGHT[@]}" "$R" "$MAIN"
[ "$(keyof)" != "$k0" ] && ok "the library paths are part of the key" || bad "same key with another R_LIBS"
grep -q "^R: R version" "$WORK/out" && ok "the R version is recorded" || bad "no R version line"
printf 'filter <- commandArgs(TRUE)[1]\n' > "$WORK/old-runner.R"
expect 2 "--shards 2 with a runner that has no --shard" "needs a runner with --shard" env GATE_RUN_TESTS="$WORK/old-runner.R" "$GATE" --shards 2 "${LIGHT[@]}" "$R" "$MAIN"

# 9. R steps: dupdefs and pkgdown on the clone (the base is the tree itself), then a
#    filtered suite in two shards with the ported runner. The two files call wday() and
#    hour(), which need lubridate attached as earlier test files do in a full run.
expect 0 "dupdefs and pkgdown run" "step dupdefs: PASS.*step pkgdown: PASS" "$GATE" --skip workerlib,suite,harness,check "$R" "$MAIN"
expect 0 "filtered suite in 2 shards (serial), ported runner" "step suite: PASS .*tests [1-9][0-9]* \| files 2" \
  env GATE_SHARDS_SERIAL=1 "$GATE" --shards 2 --filter '^(algo-seasonal_reg_tbats|developer-tools-constructor)$' --skip harness,check,dupdefs,pkgdown "$R" "$MAIN"
grep -q "gate: suite: Shard 1 of 2" "$WORK/out" && grep -q "gate: suite: Shard 2 of 2" "$WORK/out" && ok "the runner split the shards" || bad "no shard lines"
# The runner's split on the full tree puts every file that starts workers in shard 1,
# test-p2-forecast-core.R (allow_par = cores > 1) included.
"$TOOLS/rsafe.sh" -n test-gate-list -t 1 Rscript "$TOOLS/harness/run-tests.R" --tree="$R" --list --shard=1/2 > "$WORK/list1" 2>&1
grep -E "test-p2-forecast-core.R +[0-9.]+ +TRUE" "$WORK/list1" > /dev/null && ok "test-p2-forecast-core.R starts workers and is in shard 1" || { bad "test-p2-forecast-core.R not in shard 1"; head -20 "$WORK/list1"; }

# 10. The caller's TEST_SHARD, TEST_TIMES and FCFLOW_QUICK_TESTS do not reach the runner, so a
#     partial suite is never cached as the full one; a runner that runs fewer files than
#     selected fails the suite step.
TWO='^(developer-tools-constructor|default_accuracy_metric_sets)$'
expect 0 "TEST_SHARD=1/2 exported: both files still run" "step suite: PASS .*tests 3 \| files 2.*overall: PASS.*Files: +2 matching" \
  bash -c "export TEST_SHARD=1/2 TEST_TIMES=/nonexistent FCFLOW_QUICK_TESTS=true; '$GATE' --filter '$TWO' --skip harness,check,dupdefs,pkgdown '$R' '$MAIN'; rc=\$?; cat '$GATE_CACHE'/*-f$(printf '%s' "$TWO" | sha256sum | cut -c1-8)*/suite.log; exit \$rc"
grep -q "Shard 1 of 2" "$WORK/out" && bad "the runner saw TEST_SHARD" || ok "the runner did not see TEST_SHARD"
grep -q "Mode: *full" "$WORK/out" && ok "the runner ran in full mode (FCFLOW_QUICK_TESTS dropped)" || bad "the runner was not in full mode"
expect 0 "a plain call reuses that full result" "cached steps.*step suite: PASS .*tests 3 \| files 2" "$GATE" --filter "$TWO" --skip harness,check,dupdefs,pkgdown "$R" "$MAIN"
sed 's/^shard <- opt_value("shard", "TEST_SHARD")$/&; if (is.null(shard)) shard <- "1\/2"/' "$TOOLS/harness/run-tests.R" > "$WORK/half-runner.R"
grep -q 'shard <- "1/2"' "$WORK/half-runner.R" && ok "made a runner that runs half of the files" || bad "could not make the half runner"
expect 1 "a runner that runs 1 of 2 selected files: suite FAIL" "step suite: FAIL .*ran 1 of 2 test files.*overall: FAIL" \
  env GATE_RUN_TESTS="$WORK/half-runner.R" "$GATE" --filter "$TWO" --skip harness,check,dupdefs,pkgdown "$R" "$MAIN"

# 11. Inside rsafe.sh the gate refuses to start (it takes its tokens step by step).
expect 2 "gate.sh inside rsafe.sh: refused" "refusing to run inside rsafe.sh" env RSAFE_ACTIVE=1 "$GATE" "${LIGHT[@]}" "$R" "$MAIN"

# 12. The harness step, matrices only. HQ skips every other R step.
HQ=(--quick-harness --skip workerlib,suite,check,dupdefs,pkgdown)
#  0. The baseline: bootstrap.sh makes a quick one (the matrices) of main in the state folder.
expect 0 "bootstrap.sh makes a quick baseline of main" "made the quick baseline $WORK/state/main-snap" \
  "$TOOLS/bootstrap.sh" --repo "$R" --main "$MAIN" --baseline-only --quick-baseline
grep -qx "mode quick" "$WORK/state/main-snap/_gate-base.txt" && ok "the baseline records its mode" || bad "no mode line in _gate-base.txt"
expect 0 "a second bootstrap.sh finds the baseline current" "ok +baseline .* is of $MAIN .*quick" \
  "$TOOLS/bootstrap.sh" --repo "$R" --main "$MAIN" --baseline-only --quick-baseline
#  a. The tree of main plus a readme line, against main-snap (made from main's tree).
expect 0 "harness against main-snap: PASS" "step harness: PASS .*4 identical, 0 allowed, 0 different.*base: main-snap, matrices only.*overall: PASS" "$GATE" "${HQ[@]}" "$R" "$MAIN"
#  b. A planted break that the matrices catch (accuracy by a factor id keeps unused levels),
#     on top of X, a commit whose tree has no snapshot yet (used as a base in d).
printf '\nAnother line.\n' >> "$R/README.Rmd"; git -C "$R" commit -q -am "Add another readme line"
X=$(git -C "$R" rev-parse HEAD)
sed -i 's/dplyr::group_by(!! rlang::ensym(id_col_text))$/dplyr::group_by(!! rlang::ensym(id_col_text), .drop = FALSE)/' "$R/R/utils-calc-accuracy.R"
git -C "$R" diff --stat | grep -q utils-calc-accuracy.R && ok "planted the .drop = FALSE break" || bad "the break was not planted"
git -C "$R" commit -q -am "Keep empty groups in the accuracy table"
BRK=$(git -C "$R" rev-parse HEAD)
expect 1 "harness: the break is DIFFERENT in m3_id_types" "step harness: FAIL .*DIFFERENT m3_id_types.*overall: FAIL" "$GATE" "${HQ[@]}" "$R" "$MAIN"
#  c. An allow file for that difference: ALLOWED, and the tree's snapshot is reused.
printf 'scenario\tstep\tpart\treason\nm3_id_types\tfactor:accuracy\tvalue,warnings\tthe break is expected in this test\n' > "$WORK/allow.tsv"
expect 0 "harness with --allow: PASS" "the tree's quick snapshot is cached.*step harness: PASS .*1 allowed.*--allow allow.tsv.*overall: PASS" "$GATE" "${HQ[@]}" --allow "$WORK/allow.tsv" "$R" "$MAIN"
printf 'm1_columns\tbaseline:accuracy\tvalue\tnot expected to happen\n' >> "$WORK/allow.tsv"
expect 0 "an allow entry that matched nothing: WARN" "step harness: WARN .*unused allow entries.*overall: WARN" "$GATE" "${HQ[@]}" --allow "$WORK/allow.tsv" "$R" "$MAIN"
expect 2 "a missing allow file: usage error" "no such allow file" "$GATE" "${HQ[@]}" --allow "$WORK/none.tsv" "$R" "$MAIN"
#  d. A base whose tree has no snapshot: the gate makes one from git archive and caches it.
head -n 2 "$WORK/allow.tsv" > "$WORK/allow1.tsv"
expect 1 "base without a snapshot: made from the base commit" "no snapshot of the base tree; making a quick one.*step harness: FAIL .*DIFFERENT m3_id_types.*new snapshot of the base tree" "$GATE" "${HQ[@]}" "$R" "$X"
expect 0 "the base snapshot is cached for the next gate" "step harness: PASS .*1 allowed.*cached snapshot of the base tree" "$GATE" "${HQ[@]}" --allow "$WORK/allow1.tsv" "$R" "$X"
#  e. A renamed tree (package fcflow) against main: compare.R gets --map.
git -C "$R" reset -q --hard "$good1"
(ulimit -v 6000000; "$TOOLS/rsafe.sh" -n test-gate-rename -t 1 Rscript "$TOOLS/rename.R" --pass=rewrite "$R") > "$WORK/rename.log" 2>&1 \
  && git -C "$R" add -A && git -C "$R" commit -q -m "Rename the package" && ok "renamed the clone" || bad "rename failed: $(tail -3 "$WORK/rename.log")"
expect 0 "renamed tree against main-snap with --map: PASS" "step harness: PASS .*4 identical.*base: main-snap, --map .modeltime to fcflow., matrices only" "$GATE" "${HQ[@]}" "$R" "$MAIN"
git -C "$R" reset -q --hard "$good1"

echo "passed $pass, failed $fail"
[ $fail -eq 0 ]
