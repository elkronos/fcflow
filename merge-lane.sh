#!/usr/bin/env bash
# merge-lane.sh: merge a lane branch into the run branch, then run the cached gate.
#
# Usage: merge-lane.sh [gate options] <run-branch worktree> <lane branch> <base>
#   <run-branch worktree>  a clean worktree with the run branch checked out
#   <lane branch>          the lane to merge (a branch or commit in the same repository)
#   <base>                 the gate's base, usually the run's main SHA
#   [gate options]         passed to gate.sh as they are (--shards 2, --quick-harness,
#                          --allow <file>, --skip ..., --as-cran)
#
# Steps:
#   1. Checks: the worktree is a git worktree on a branch (not detached) with no
#      uncommitted or untracked files, and no merge is in progress.
#   2. git merge --no-ff --no-edit -m "Merge branch '<lane>' into <run branch>" <lane>.
#      The commit-msg hook runs, as for any commit. When that subject is 72 characters or
#      more, the message is "Merge branch '<lane>'".
#      * A conflict: git merge --abort, the conflicted files are listed, exit 3.
#      * The merge refused for another reason (a hook rejected it): git merge --abort,
#        git's output is shown, exit 4.
#      * The lane is already merged: nothing to commit; the gate still runs.
#   3. gate.sh [gate options] <worktree> <base>. Its output ends with the summary of this
#      call (last-call.txt), which is the result to report.
# gate.sh takes its own R tokens step by step, so do not run this script inside rsafe.sh.
# Exit status: the gate's (0 PASS or WARN, 1 FAIL), 2 usage errors or a worktree that is
# not ready, 3 merge conflict, 4 merge refused.

set -uo pipefail
TOOLS=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
SELF=$TOOLS/$(basename "${BASH_SOURCE[0]}")
GATE=${MERGE_LANE_GATE:-$TOOLS/gate.sh}
usage() { sed -n '2,/^# not ready/p' "$SELF" | sed 's/^# \{0,1\}//' >&2; exit 2; }

[ $# -ge 3 ] || usage
case "${1:-}" in -h|--help) usage ;; esac
n=$#
wt=${@:n-2:1}; lane=${@:n-1:1}; base=${@:n:1}
gate_opts=("${@:1:n-3}")
if [ -n "${RSAFE_ACTIVE:-}" ]; then
  echo "merge-lane: refusing to run inside rsafe.sh (RSAFE_ACTIVE is set): the gate takes its own R tokens" >&2; exit 2
fi

# 1. checks
wt=$(cd "$wt" 2>/dev/null && pwd) || { echo "merge-lane: no such folder: ${@:n-2:1}" >&2; exit 2; }
[ "$(git -C "$wt" rev-parse --show-toplevel 2>/dev/null)" = "$wt" ] || { echo "merge-lane: $wt is not the top of a git worktree" >&2; exit 2; }
run_branch=$(git -C "$wt" symbolic-ref -q --short HEAD) || { echo "merge-lane: $wt has a detached HEAD; check out the run branch" >&2; exit 2; }
if git -C "$wt" rev-parse -q --verify MERGE_HEAD > /dev/null; then
  echo "merge-lane: a merge is in progress in $wt; finish or abort it first" >&2; exit 2
fi
if [ -n "$(git -C "$wt" status --porcelain --untracked-files=all)" ]; then
  echo "merge-lane: $wt has uncommitted or untracked files; commit or remove them first:" >&2
  git -C "$wt" status --short --untracked-files=all | head -20 >&2; exit 2
fi
lane_commit=$(git -C "$wt" rev-parse -q --verify "$lane^{commit}") || { echo "merge-lane: unknown lane branch: $lane" >&2; exit 2; }
git -C "$wt" rev-parse -q --verify "$base^{commit}" > /dev/null || { echo "merge-lane: unknown base: $base" >&2; exit 2; }

# 2. merge
msg="Merge branch '$lane' into $run_branch"
[ "${#msg}" -gt 71 ] && msg="Merge branch '$lane'"
if [ "${#msg}" -gt 71 ]; then
  echo "merge-lane: the merge subject \"$msg\" has ${#msg} characters; the guard allows 71. Use a shorter lane name." >&2; exit 2
fi
head_before=$(git -C "$wt" rev-parse HEAD)
echo "merge-lane: merging $lane (${lane_commit:0:12}) into $run_branch (${head_before:0:12}) in $wt"
out=$(git -C "$wt" merge --no-ff --no-edit -m "$msg" "$lane" 2>&1); rc=$?
printf '%s\n' "$out" | sed 's/^/  git: /'
if [ $rc -ne 0 ]; then
  conflicted=$(git -C "$wt" diff --name-only --diff-filter=U 2>/dev/null)
  git -C "$wt" rev-parse -q --verify MERGE_HEAD > /dev/null && git -C "$wt" merge --abort
  if [ -n "$conflicted" ]; then
    echo "merge-lane: CONFLICT merging $lane into $run_branch; the merge was aborted. Conflicted files:"
    printf '%s\n' "$conflicted" | sed 's/^/  /'
    exit 3
  fi
  echo "merge-lane: the merge of $lane was refused (exit $rc, see git's output above); the merge was aborted"
  exit 4
fi
if [ "$(git -C "$wt" rev-parse HEAD)" = "$head_before" ]; then
  echo "merge-lane: $lane is already merged into $run_branch; nothing to commit"
else
  echo "merge-lane: merged as $(git -C "$wt" log -1 --format='%h %s')"
fi

# 3. gate
echo "merge-lane: gate.sh ${gate_opts[*]} $wt $base"
"$GATE" "${gate_opts[@]}" "$wt" "$base"; rc=$?
echo "merge-lane: gate exit $rc"
exit $rc
