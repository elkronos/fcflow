#!/usr/bin/env bash
# Tests for merge-lane.sh in a throwaway clone of a local repository, with the guard hooks
# (pointed at the guard.sh next to these tests) and the gate cache in <workdir>. The gate
# skips its R steps; the audit runs on every call.
# Usage: test-merge-lane.sh <workdir> <source repo> <main sha>
set -uo pipefail
TOOLS=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
WORK=${1:?workdir}; SRC=${2:?source repo}; MAIN=${3:?main sha}
ML=$TOOLS/merge-lane.sh
export GATE_CACHE=$WORK/gates
ID_NAME=elkronos; ID_EMAIL=130187349+elkronos@users.noreply.github.com
LIGHT=(--skip workerlib,suite,harness,check,dupdefs,pkgdown)
# Words that the guard rejects, built from parts so that this file passes the guard.
CO_KEY=Co-'Authored-By'; TOOL_LC=c'laude'

rm -rf "$WORK"; mkdir -p "$WORK"
git clone -q "$SRC" "$WORK/repo" || exit 2
R=$WORK/repo
git -C "$R" config user.name "$ID_NAME"; git -C "$R" config user.email "$ID_EMAIL"; git -C "$R" config commit.gpgsign false
unset GIT_AUTHOR_NAME GIT_AUTHOR_EMAIL GIT_COMMITTER_NAME GIT_COMMITTER_EMAIL RSAFE_ACTIVE
# The hook templates with this tools folder filled in, as bootstrap.sh --install-hooks does.
for h in commit-msg pre-commit; do sed "s|@TOOLS@|$TOOLS|g" "$TOOLS/hooks/$h" > "$R/.git/hooks/$h"; done
chmod +x "$R/.git/hooks/commit-msg" "$R/.git/hooks/pre-commit"
MAIN=$(git -C "$R" rev-parse "$MAIN^{commit}") || exit 2
RUN=$WORK/run
git -C "$R" worktree add -q -b run/t1 "$RUN" "$MAIN" || exit 2

pass=0; fail=0
ok()  { pass=$((pass + 1)); echo "ok    $1"; }
bad() { fail=$((fail + 1)); echo "FAIL  $1"; sed 's/^/      /' "$WORK/out" | grep -E 'merge-lane|git:|step |overall|CONFLICT|rejected' | head -14; }
# expect <rc> <name> <regex the output must match, joined into one line, or ""> command...
expect() {
  local want=$1 name=$2 why=$3; shift 3
  "$@" > "$WORK/out" 2>&1; local got=$?
  if [ "$got" != "$want" ]; then bad "exit $want expected, got $got: $name"; return; fi
  if [ -n "$why" ] && ! tr '\n' ' ' < "$WORK/out" | grep -qE -- "$why"; then bad "exit $got, but output lacks /$why/: $name"; return; fi
  ok "$name"
}
lane() {  # name file text: a lane branch from main with one commit (through the hooks)
  local wt=$WORK/lane-$RANDOM
  git -C "$R" worktree add -q -b "$1" "$wt" "$MAIN" || return 1
  printf '%s\n' "$3" >> "$wt/$2"; git -C "$wt" add "$2"
  git -C "$wt" commit -q -m "Add a line to $2" || return 1
  git -C "$R" worktree remove --force "$wt"
}
lane lane-a README.Rmd "Text from lane a."
lane lane-b DESCRIPTION "Note: lane b"
lane lane-c README.Rmd "Text from lane c."

# 1. A clean lane: merged with --no-ff, the gate passes, exit 0.
expect 0 "clean lane: merged and gated" "merged as .*Merge branch 'lane-a' into run/t1.*step audit: PASS.*overall: PASS.*gate exit 0" "$ML" "${LIGHT[@]}" "$RUN" lane-a "$MAIN"
[ "$(git -C "$RUN" log -1 --format=%P | wc -w)" -eq 2 ] && ok "the merge commit has two parents" || bad "no merge commit"
[ "$(git -C "$RUN" log -1 --format='%an <%ae>|%cn <%ce>')" = "$ID_NAME <$ID_EMAIL>|$ID_NAME <$ID_EMAIL>" ] && ok "the merge carries the identity" || bad "merge identity"

# 2. A worktree with an untracked file is refused before merging.
printf 'x\n' > "$RUN/scratch.txt"; h=$(git -C "$RUN" rev-parse HEAD)
expect 2 "untracked file in the worktree: refused" "uncommitted or untracked files" "$ML" "${LIGHT[@]}" "$RUN" lane-b "$MAIN"
[ "$(git -C "$RUN" rev-parse HEAD)" = "$h" ] && ok "nothing merged" || bad "merged despite the untracked file"
rm -f "$RUN/scratch.txt"
expect 0 "second clean lane" "overall: PASS" "$ML" "${LIGHT[@]}" "$RUN" lane-b "$MAIN"

# 3. A lane that conflicts with an earlier lane: merge aborted, files listed, exit 3.
h=$(git -C "$RUN" rev-parse HEAD)
expect 3 "conflicting lane: exit 3 with the files" "CONFLICT merging lane-c.*aborted.*README.Rmd" "$ML" "${LIGHT[@]}" "$RUN" lane-c "$MAIN"
[ "$(git -C "$RUN" rev-parse HEAD)" = "$h" ] && ! git -C "$RUN" rev-parse -q --verify MERGE_HEAD > /dev/null && [ -z "$(git -C "$RUN" status --porcelain)" ] \
  && ok "after the conflict: HEAD unchanged, no merge in progress, clean worktree" || bad "the conflict left state behind"
grep -q "step audit" "$WORK/out" && bad "the gate ran after a conflict" || ok "no gate after a conflict"

# 4. A lane whose commit carries a trailer (made without hooks): the merge itself is
#    clean, the gate's audit fails, and merge-lane exits 1.
tree=$(git -C "$R" rev-parse "lane-b^{tree}")
ct=$(printf 'Add a line to DESCRIPTION\n\n%s: Someone <someone@example.com>\n' "$CO_KEY" | git -C "$R" commit-tree "$tree" -p "$MAIN")
git -C "$R" branch lane-t "$ct"
h=$(git -C "$RUN" rev-parse HEAD)
git -C "$RUN" reset -q --hard HEAD^   # drop the lane-b merge, so lane-t brings the change
expect 1 "lane with a trailer: the gate's audit FAIL reaches the exit status" "merged as .*step audit: FAIL.*overall: FAIL.*gate exit 1" "$ML" "${LIGHT[@]}" "$RUN" lane-t "$MAIN"
grep -q "trailer line" "$GATE_CACHE"/*/audit.log && ok "audit.log names the trailer" || bad "audit.log lacks the trailer"
git -C "$RUN" reset -q --hard "$h"

# 5. The commit-msg hook rejects the merge message (a lane name that mentions an AI tool):
#    merge aborted, exit 4.
git -C "$R" branch "wip/$TOOL_LC-notes" lane-b
h=$(git -C "$RUN" rev-parse HEAD); git -C "$RUN" reset -q --hard HEAD^
expect 4 "merge message rejected by the hook: exit 4" "rejected.*refused.*aborted" "$ML" "${LIGHT[@]}" "$RUN" "wip/$TOOL_LC-notes" "$MAIN"
! git -C "$RUN" rev-parse -q --verify MERGE_HEAD > /dev/null && [ -z "$(git -C "$RUN" status --porcelain)" ] && ok "after the refusal: no merge in progress, clean worktree" || bad "the refusal left state behind"
git -C "$RUN" reset -q --hard "$h"

# 6. A lane that is already merged: nothing to commit, the gate still runs.
expect 0 "lane already merged" "already merged.*overall: PASS" "$ML" "${LIGHT[@]}" "$RUN" lane-a "$MAIN"

# 7. Gate options pass through: a skipped audit makes the gate WARN.
expect 0 "gate options pass through" "step audit: WARN.*overall: WARN" "$ML" --skip workerlib,suite,harness,check,dupdefs,pkgdown,audit "$RUN" lane-a "$MAIN"

# 8. Inside rsafe.sh: refused.
expect 2 "inside rsafe.sh: refused" "refusing to run inside rsafe.sh" env RSAFE_ACTIVE=1 "$ML" "${LIGHT[@]}" "$RUN" lane-a "$MAIN"

# 9. A detached HEAD, an unknown lane and a long lane name are refused.
git -C "$RUN" checkout -q --detach
expect 2 "detached HEAD: refused" "detached HEAD" "$ML" "${LIGHT[@]}" "$RUN" lane-a "$MAIN"
git -C "$RUN" checkout -q run/t1
expect 2 "unknown lane: refused" "unknown lane branch" "$ML" "${LIGHT[@]}" "$RUN" no-such-lane "$MAIN"
long=wip/$(printf 'x%.0s' $(seq 1 60))
git -C "$R" branch "$long" lane-b
expect 2 "a lane name too long for a 71-character subject: refused" "has [0-9]+ characters; the guard allows 71" "$ML" "${LIGHT[@]}" "$RUN" "$long" "$MAIN"

echo "passed $pass, failed $fail"
[ $fail -eq 0 ]
