#!/usr/bin/env bash
# Tests for rename.R --final, convert-branch.sh and the ported test runner on a renamed
# tree, in a throwaway clone of a local repository.
# Usage: test-rename.sh <workdir> <source repo> <main sha> <branch started from main>
#   Makes a renamed main (rename.R plus a stand-in for B's manual steps) and converts the
#   branch onto it. With the real c0-ci branch, a merge of the branch after a plain
#   rename.R run conflicts, and the conversion is clean. About 4 minutes; every R process
#   runs through rsafe.sh with one token.
set -uo pipefail
TOOLS=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
WORK=${1:?workdir}; SRC=${2:?source repo}; MAIN=${3:?main sha}; BR=${4:?branch}
RSAFE=$TOOLS/rsafe.sh; RENAME=$TOOLS/rename.R
ID_NAME=elkronos; ID_EMAIL=130187349+elkronos@users.noreply.github.com

rm -rf "$WORK"; mkdir -p "$WORK"
git clone -q --no-checkout "$SRC" "$WORK/repo" || exit 2
R=$WORK/repo; G=(git -C "$R")
"${G[@]}" config user.name "$ID_NAME"; "${G[@]}" config user.email "$ID_EMAIL"; "${G[@]}" config commit.gpgsign false
unset GIT_AUTHOR_NAME GIT_AUTHOR_EMAIL GIT_COMMITTER_NAME GIT_COMMITTER_EMAIL
MAIN=$("${G[@]}" rev-parse "$MAIN^{commit}") || exit 2
BRC=$("${G[@]}" rev-parse --verify -q "origin/$BR^{commit}" || "${G[@]}" rev-parse --verify -q "$BR^{commit}") || { echo "unknown branch $BR"; exit 2; }
"${G[@]}" branch -f br "$BRC"

pass=0; fail=0
ok()  { pass=$((pass + 1)); echo "ok    $1"; }
bad() { fail=$((fail + 1)); echo "FAIL  $1"; [ -s "$WORK/out" ] && sed 's/^/      /' "$WORK/out" | tail -12; }
rename_commit() {  # <commit> <message> -> commit of rename.R --pass=rewrite on it
  local wt=$WORK/wt-$RANDOM
  "${G[@]}" worktree add -q --detach "$wt" "$1" || return 1
  "$RSAFE" -n test-rename -t 1 Rscript "$RENAME" --pass=rewrite "$wt" > "$wt.log" 2>&1 || { cat "$wt.log"; return 1; }
  git -C "$wt" add -A && printf '%s\n' "$2" | git -C "$wt" commit-tree "$(git -C "$wt" write-tree)" -p "$1"
  "${G[@]}" worktree remove --force "$wt"
}

# 1. The renamed main: rename.R, then a stand-in for B's manual steps (DESCRIPTION Title
#    and a vignette title), as B does in its later commits.
R1=$(rename_commit "$MAIN" "Rename the package to fcflow") || { echo "rename of main failed"; exit 2; }
wt=$WORK/wt-manual; "${G[@]}" worktree add -q --detach "$wt" "$R1"
sed -i 's/^Title: .*/Title: Forecasting Workflows for Tidymodels/' "$wt/DESCRIPTION"
v=$(ls "$wt"/vignettes/*.Rmd | head -n 1); sed -i '0,/^title: /s/^title: .*/title: "A New Title"/' "$v"
git -C "$wt" add -A; R2=$(printf 'Write the new title and description\n' | git -C "$wt" commit-tree "$(git -C "$wt" write-tree)" -p "$R1")
"${G[@]}" worktree remove --force "$wt"
"${G[@]}" branch -f renamed "$R2"
[ "$("${G[@]}" diff --name-only "$R1" "$R2" | wc -l)" -eq 2 ] && ok "renamed main with a manual-step commit" || bad "manual-step commit"
# Messages drop the package name (decision 4): "All models failed Modeltime Calibration"
# becomes "All models failed calibration", not "All models failed fcflow Calibration".
f=R/utils-checks-validations.R
if "${G[@]}" show "$MAIN:$f" 2>/dev/null | grep -q 'failed Modeltime Calibration'; then
  if "${G[@]}" show "$R1:$f" | grep -q 'All models failed calibration' && ! "${G[@]}" show "$R1:$f" | grep -q 'fcflow Calibration'; then
    ok "the calibration message drops the package name"
  else bad "the calibration message still names the package"; fi
else echo "      (main has no \"failed Modeltime Calibration\" message to check)"; fi

# 2. The problem: rename.R run on the branch, then a merge into the renamed main, conflicts.
BRR=$(rename_commit "$BRC" "Rename the branch") || { echo "rename of the branch failed"; exit 2; }
wt=$WORK/wt-merge; "${G[@]}" worktree add -q --detach "$wt" "$R2"
if git -C "$wt" merge -q --no-ff --no-edit "$BRR" > "$WORK/out" 2>&1; then
  echo "      (the merge was clean for this branch)"; ok "plain rename and merge (no conflict here)"
else
  grep -q CONFLICT "$WORK/out" && ok "plain rename and merge conflicts ($(grep -c CONFLICT "$WORK/out") files), as the finding says" || bad "merge failed without a conflict"
  git -C "$wt" merge --abort
fi
"${G[@]}" worktree remove --force "$wt"

# 3. convert-branch.sh, one commit per commit.
"$TOOLS/convert-branch.sh" --repo "$R" --work "$WORK/cv1" --out br-fc br "$MAIN" renamed > "$WORK/out" 2>&1; rc=$?
if [ $rc -le 1 ]; then ok "convert-branch.sh one by one (exit $rc)"; else bad "convert-branch.sh exit $rc"; fi
n_old=$("${G[@]}" rev-list --count "$MAIN..$BRC"); n_new=$("${G[@]}" rev-list --count "$R2..br-fc")
[ "$n_old" = "$n_new" ] && ok "$n_new commits, as on the branch" || bad "$n_new commits, the branch has $n_old"
[ "$("${G[@]}" log --format='%an <%ae> %aI%n%B' "$MAIN..$BRC")" = "$("${G[@]}" log --format='%an <%ae> %aI%n%B' "$R2..br-fc")" ] \
  && ok "messages, authors and author dates kept" || bad "messages or authors changed"
"${G[@]}" merge-base --is-ancestor "$R2" br-fc && ok "the result is on the renamed main" || bad "the result is not on the renamed main"
# The result is the renamed branch plus B's manual steps, and nothing else.
"${G[@]}" diff "$R1" "$R2" | grep -E '^[-+][^-+]' > "$WORK/d-manual"
"${G[@]}" diff "$BRR" br-fc | grep -E '^[-+][^-+]' > "$WORK/d-result"
if cmp -s "$WORK/d-manual" "$WORK/d-result"; then ok "result = rename.R on the branch tip + the manual steps"
else bad "the result differs from the renamed branch by more than the manual steps"; diff "$WORK/d-manual" "$WORK/d-result" | head -20; fi
"$TOOLS/guard.sh" -C "$R" audit "$R2" br-fc > "$WORK/out" 2>&1 && ok "guard audit of the converted commits" || bad "guard audit of the converted commits"

# 4. --squash: one commit with the same tree.
"$TOOLS/convert-branch.sh" --repo "$R" --work "$WORK/cv2" --squash --out br-fc1 br "$MAIN" renamed > "$WORK/out" 2>&1; rc=$?
[ $rc -le 1 ] && [ "$("${G[@]}" rev-list --count "$R2..br-fc1")" = 1 ] && ok "--squash makes one commit" || bad "--squash (exit $rc)"
[ "$("${G[@]}" rev-parse br-fc1^{tree})" = "$("${G[@]}" rev-parse br-fc^{tree})" ] && ok "--squash gives the same tree" || bad "--squash tree differs"
"$TOOLS/guard.sh" -C "$R" audit "$R2" br-fc1 > "$WORK/out" 2>&1 && ok "guard audit of the squashed commit" || bad "guard audit of the squashed commit"
"$TOOLS/convert-branch.sh" --repo "$R" --work "$WORK/cv3" --out br-fc br "$MAIN" renamed > "$WORK/out" 2>&1; rc=$?
[ $rc -eq 2 ] && grep -q "exists" "$WORK/out" && ok "an existing branch is refused" || bad "existing branch not refused (exit $rc)"

# 4b. A branch that changes a line B's manual steps change too: the rebase stops, the
#     converted commits are kept in <out>-unrebased, exit 3. The branch also merges a
#     side branch, so it is converted as one commit.
wt=$WORK/wt-conflict; "${G[@]}" worktree add -q -b tconf "$wt" "$MAIN"
git -C "$wt" checkout -q -b side; printf 'side\n' > "$wt/side.txt"; git -C "$wt" add side.txt; git -C "$wt" commit -q -m "Add a side file"
git -C "$wt" checkout -q tconf; sed -i 's/^Title: .*/Title: Another Title/' "$wt/DESCRIPTION"; git -C "$wt" commit -q -am "Change the title"
git -C "$wt" merge -q --no-ff --no-edit side
"${G[@]}" worktree remove --force "$wt"
"$TOOLS/convert-branch.sh" --repo "$R" --work "$WORK/cv4" --out tconf-fc tconf "$MAIN" renamed > "$WORK/out" 2>&1; rc=$?
[ $rc -eq 3 ] && "${G[@]}" rev-parse -q --verify tconf-fc-unrebased >/dev/null && ! "${G[@]}" rev-parse -q --verify tconf-fc >/dev/null \
  && ok "a conflict with the manual steps: exit 3, tconf-fc-unrebased kept" || bad "conflict case (exit $rc)"
grep -q "holds a merge commit; converting it as one commit" "$WORK/out" && ok "a branch with a merge is converted as one commit" || bad "no squash note for a merge"
[ -z "$("${G[@]}" worktree list --porcelain | grep -F "$WORK/cv4")" ] && ok "the temporary worktree is removed" || bad "worktree left behind"

# 5. rename.R --final: the scan fails while the aliases of B step 5 are left.
mkdir -p "$WORK/copy"; "${G[@]}" archive "$R2" | tar -x -C "$WORK/copy"
"$RSAFE" -n test-scan -t 1 Rscript "$RENAME" --pass=scan "$WORK/copy" > "$WORK/out" 2>&1; rc=$?
[ $rc -eq 0 ] && grep -q "intended: alias that B step 5 deletes" "$WORK/out" && ok "scan without --final: aliases are intended (exit 0)" || bad "scan without --final (exit $rc)"
"$RSAFE" -n test-scan -t 1 Rscript "$RENAME" --pass=scan --final "$WORK/copy" > "$WORK/out" 2>&1; rc=$?
[ $rc -eq 1 ] && grep -q "missed: alias that B step 5 should have deleted" "$WORK/out" && ok "scan --final with the aliases left: missed (exit 1)" || bad "scan --final with aliases (exit $rc)"
grep -rlE 'pull_modeltime_model|update_modeltime_description' "$WORK/copy" | xargs -r sed -i -E '/pull_modeltime_model|update_modeltime_description/d'
"$RSAFE" -n test-scan -t 1 Rscript "$RENAME" --pass=scan --final "$WORK/copy" > "$WORK/out" 2>&1; rc=$?
[ $rc -eq 0 ] && ok "scan --final after the aliases are deleted (exit 0)" || bad "scan --final after deletion (exit $rc)"

# 5b. The default scan covers every file the content pass rewrites: README, .github/ and
#     inst/ included. B's old-to-new name table in the NEWS.md development section is
#     intended only between rename:off and rename:on lines. --scan-all adds the other text
#     files (pkgdown/extra.css).
scan() { "$RSAFE" -n test-scan -t 1 Rscript "$RENAME" --pass=scan "$@" "$WORK/copy" > "$WORK/out" 2>&1; }
cp "$WORK/copy/README.Rmd" "$WORK/readme.bak"; cp "$WORK/copy/NEWS.md" "$WORK/news.bak"
wf=$(ls "$WORK/copy"/.github/workflows/*.y*ml | head -n 1); cp "$wf" "$WORK/wf.bak"
printf '\n```r\nlibrary(modeltime)\n```\n' >> "$WORK/copy/README.Rmd"
printf '      # library(modeltime); needed for the check\n' >> "$wf"
mkdir -p "$WORK/copy/inst"; printf 'See modeltime_table().\n' > "$WORK/copy/inst/notes.md"
scan; rc=$?
if [ $rc -eq 1 ] && grep -qE "README.Rmd:[0-9]+  modeltime" "$WORK/out" && grep -qE "\.github/workflows/[^:]+:[0-9]+  modeltime" "$WORK/out" \
   && grep -qE "inst/notes.md:1  modeltime_table" "$WORK/out"; then ok "default scan reports leftovers in README, .github/ and inst/ (exit 1)"
else bad "default scan missed README, .github/ or inst/ leftovers (exit $rc)"; fi
cp "$WORK/readme.bak" "$WORK/copy/README.Rmd"; cp "$WORK/wf.bak" "$wf"; rm -rf "$WORK/copy/inst"
table='| Old name | New name |
|---|---|
| `modeltime_table()` | `fc_table()` |
| `modeltime_calibrate()` | `fc_calibrate()` |'
{ sed -n '1p' "$WORK/news.bak"; printf '\n%s\n' "$table"; sed '1d' "$WORK/news.bak"; } > "$WORK/copy/NEWS.md"
scan; rc=$?
[ $rc -eq 1 ] && grep -qE "NEWS.md:[0-9]+  modeltime_table" "$WORK/out" && ok "a NEWS name table without markers is missed (exit 1)" || bad "NEWS table without markers (exit $rc)"
{ sed -n '1p' "$WORK/news.bak"; printf '\n<!-- rename:off -->\n%s\n<!-- rename:on -->\n' "$table"; sed '1d' "$WORK/news.bak"; } > "$WORK/copy/NEWS.md"
scan; rc=$?
[ $rc -eq 0 ] && grep -q "intended: kept line" "$WORK/out" && ok "the NEWS name table between rename:off and rename:on is intended (exit 0)" || bad "NEWS table with markers (exit $rc)"
mkdir -p "$WORK/copy/pkgdown"; printf '/* modeltime colours */\n' >> "$WORK/copy/pkgdown/extra.css"
scan; rc=$?
[ $rc -eq 0 ] && ok "default scan leaves pkgdown/extra.css alone (not rewritten by the content pass)" || bad "default scan on extra.css (exit $rc)"
scan --scan-all; rc=$?
[ $rc -eq 1 ] && grep -qE "pkgdown/extra.css:[0-9]+  modeltime" "$WORK/out" && ok "--scan-all reports pkgdown/extra.css (exit 1)" || bad "--scan-all on extra.css (exit $rc)"

# 5c. Messages and print headers drop the package name: an R string under R/ with the new
#     name before a capitalised word is missed. Comments, strings outside R/ and lines
#     with a rename:keep marker are not. (The default scan of 5b's tree exits 0.)
msg=$WORK/copy/R/zz-scan-test.R
printf 'f <- function() rlang::abort("All models failed fcflow Calibration.")\n' > "$msg"
scan; rc=$?
[ $rc -eq 1 ] && grep -qE "R/zz-scan-test.R:1  fcflow Calibration" "$WORK/out" && grep -q "messages drop the package name" "$WORK/out" \
  && ok "an R string with \"fcflow Calibration\" under R/ is missed (exit 1)" || bad "R string with the package name before a capitalised word (exit $rc)"
printf '# All models failed fcflow Calibration\ng <- function() "Fit with fcflow Workflow helpers." # rename:keep\n' > "$msg"
printf 'test_that("fcflow Calibration", expect_true(TRUE))\n' > "$WORK/copy/tests/testthat/test-zz-scan.R"
scan; rc=$?
[ $rc -eq 0 ] && ok "a comment, a kept line and a test string are not missed (exit 0)" || bad "comment, kept line or test string flagged (exit $rc)"
rm -f "$msg" "$WORK/copy/tests/testthat/test-zz-scan.R"

# 6. The ported runner reads the package name from DESCRIPTION, so it runs on the renamed
#    tree; the old runner (package = "modeltime" written in) cannot load it.
mkdir -p "$WORK/rtree"; "${G[@]}" archive br-fc | tar -x -C "$WORK/rtree"
LC_ALL=C.UTF-8 TEST_WORKDIR=$WORK/testrun "$RSAFE" -n test-runner -t 1 Rscript "$TOOLS/harness/run-tests.R" --tree="$WORK/rtree" '^developer-tools-constructor$' > "$WORK/out" 2>&1
grep -q '(package fcflow)' "$WORK/out" && grep -qE '^\[ FAIL 0 \| ERROR\(tests\) 0 \| WARN 0 \| SKIP 0 \| PASS [1-9]' "$WORK/out" \
  && ok "ported runner on the renamed tree: $(grep -E '^\[ FAIL' "$WORK/out")" || bad "ported runner on the renamed tree"
# OLD_RUNNER: the runner gate.sh used before the port (package name written in), if at hand.
OLD=${OLD_RUNNER:-}
if [ -n "$OLD" ] && [ -f "$OLD" ]; then
  sed "s#^repo <- \"/home/user/forecast\"#repo <- \"$WORK/rtree\"#" "$OLD" > "$WORK/old-runner.R"
  LC_ALL=C.UTF-8 TEST_WORKDIR=$WORK/testrun-old "$RSAFE" -n test-runner-old -t 1 Rscript "$WORK/old-runner.R" '^developer-tools-constructor$' > "$WORK/out" 2>&1
  grep -q "there is no package called .*modeltime" "$WORK/out" && ok "the old runner fails on the renamed tree (why gate.sh no longer uses it)" || echo "note  the old runner did not fail as expected"
fi

echo "passed $pass, failed $fail"
[ $fail -eq 0 ]
