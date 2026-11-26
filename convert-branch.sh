#!/usr/bin/env bash
# convert-branch.sh: carry a branch started before the rename (phase B) onto the renamed main.
#
# Usage: convert-branch.sh [options] <branch> <pre-rename main> <renamed main>
#   <branch>            the branch (or commit) to convert, started from main before B
#   <pre-rename main>   main as it was before B (the commit B started from, or any later
#                       pre-rename main the branch merged)
#   <renamed main>      main after B (rename.R plus B's manual steps)
#
# Options:
#   --repo <dir>    the repository (default $FCTOOLS_REPO, else /home/user/forecast)
#   --out <name>    the branch to create (default <branch>-fc); an existing one is refused
#                   unless --force
#   --squash        one commit for the whole branch (the default when the branch holds a
#                   merge commit); otherwise one converted commit per commit of the branch
#   --with-data     also run rename.R --pass=data (B step 6) on every converted tree
#   --map <tsv>     the rename map (default rename-map.tsv next to rename.R)
#   --work <dir>    folder for the temporary worktree and logs (default: a new temp folder)
#   --keep          keep the temporary worktree
#   --force         replace an existing <out>
#
# Why: running rename.R on the branch and merging it into the renamed main conflicts on
# every renamed line that the branch also changed, because both sides change the same
# pre-rename lines. Converting the branch's base as well turns the branch into a change
# on renamed text, which a rebase applies cleanly:
#   1. base = merge-base(<branch>, <pre-rename main>).
#   2. B' = rename.R --pass=rewrite on a worktree of base, committed on base (commit-tree).
#   3. Each commit of base..<branch> (first parent, oldest first) is checked out, rewritten
#      the same way and committed on the previous converted commit with its own message,
#      author and author date. With --squash (or a merge commit in the range) the branch
#      tip alone is rewritten and committed on B' as one commit.
#   4. git rebase --onto <renamed main> B' <converted tip> in the temporary worktree.
#      The result has the branch's changes on the renamed main, B's manual steps
#      included. <out> points at it.
#   5. rename.R --pass=scan on the result, so names the map does not know (new code on
#      the branch) are listed.
# Commits are made with plumbing and a rebase, so no hook runs: run guard.sh audit
# <renamed main> <out> (or the gate) on the result. Every R process runs through rsafe.sh.
#
# Exit status: 0 converted and the scan is clean; 1 converted, but the scan lists missed
# names (<out> is made; read scan.log); 2 usage or conversion error (no branch made);
# 3 the rebase stopped on a conflict (<out>-unrebased holds the converted commits on B').

set -uo pipefail
TOOLS=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
SELF=$TOOLS/$(basename "${BASH_SOURCE[0]}")
RSAFE=$TOOLS/rsafe.sh
RENAME=$TOOLS/rename.R

usage() { sed -n '2,/^# Exit status/p' "$SELF" | sed 's/^# \{0,1\}//' >&2; exit 2; }
repo=${FCTOOLS_REPO:-/home/user/forecast}; out=""; squash=0; with_data=0; map=""; work=""; keep=0; force=0
while [ $# -gt 0 ]; do
  case "$1" in
    --repo) repo=$2; shift 2 ;;
    --out) out=$2; shift 2 ;;
    --squash) squash=1; shift ;;
    --with-data) with_data=1; shift ;;
    --map) map=$2; shift 2 ;;
    --work) work=$2; shift 2 ;;
    --keep) keep=1; shift ;;
    --force) force=1; shift ;;
    -h|--help) usage ;;
    -*) usage ;;
    *) break ;;
  esac
done
[ $# -eq 3 ] || usage
branch=$1; pre=$2; renamed=$3
die() { echo "convert-branch: $*" >&2; exit 2; }
G=(git -C "$repo")
tip=$("${G[@]}" rev-parse --verify -q "$branch^{commit}") || die "unknown branch $branch"
pre_c=$("${G[@]}" rev-parse --verify -q "$pre^{commit}") || die "unknown pre-rename main $pre"
ren_c=$("${G[@]}" rev-parse --verify -q "$renamed^{commit}") || die "unknown renamed main $renamed"
[ -n "$out" ] || out="${branch##*/}-fc"
"${G[@]}" check-ref-format --branch "$out" >/dev/null 2>&1 || die "bad branch name $out"
if "${G[@]}" rev-parse --verify -q "refs/heads/$out" >/dev/null && [ $force -eq 0 ]; then
  die "branch $out exists (use --force to replace it)"
fi
base=$("${G[@]}" merge-base "$tip" "$pre_c") || die "no merge base of $branch and $pre"
if "${G[@]}" merge-base --is-ancestor "$tip" "$pre_c"; then die "$branch is already part of $pre"; fi
mapfile -t commits < <("${G[@]}" rev-list --first-parent --reverse "$base..$tip")
[ "${#commits[@]}" -gt 0 ] || die "no commits in $base..$branch"
if [ $squash -eq 0 ] && [ -n "$("${G[@]}" rev-list --min-parents=2 "$base..$tip")" ]; then
  echo "convert-branch: $branch holds a merge commit; converting it as one commit (--squash)"
  squash=1
fi

[ -n "$work" ] || work=$(mktemp -d "${TMPDIR:-/tmp}/convert-branch.XXXXXX")
mkdir -p "$work"; work=$(cd "$work" && pwd)
wt=$work/wt
log=$work/convert.log; : > "$log"
"${G[@]}" worktree add -q --detach "$wt" "$base" >> "$log" 2>&1 || die "cannot add a worktree at $wt (see $log)"
W=(git -C "$wt")
cleanup() { if [ $keep -eq 0 ]; then "${G[@]}" worktree remove --force "$wt" >/dev/null 2>&1; fi; }
trap cleanup EXIT
mapargs=(); [ -n "$map" ] && mapargs=("--map=$map")

# convert <commit>: check it out in the worktree, rewrite it, print the new tree.
convert() {
  local c=$1 p
  "${W[@]}" checkout -q --detach -f "$c" >> "$log" 2>&1 || return 1
  "${W[@]}" clean -qfdx >> "$log" 2>&1
  for p in rewrite $([ $with_data -eq 1 ] && echo data); do
    echo "== rename.R --pass=$p on ${c:0:12}" >> "$log"
    "$RSAFE" -n convert-rename -t 1 Rscript "$RENAME" "${mapargs[@]}" --pass=$p "$wt" >> "$log" 2>&1 || return 1
  done
  "${W[@]}" add -A >> "$log" 2>&1 && "${W[@]}" write-tree
}
# commit_like <tree> <parent> <commit whose message, author and date to keep>
commit_like() {
  local tree=$1 parent=$2 c=$3
  "${G[@]}" cat-file commit "$c" | sed '1,/^$/d' | \
    GIT_AUTHOR_NAME=$("${G[@]}" log -1 --format=%an "$c") GIT_AUTHOR_EMAIL=$("${G[@]}" log -1 --format=%ae "$c") \
    GIT_AUTHOR_DATE=$("${G[@]}" log -1 --format=%aI "$c") "${G[@]}" commit-tree "$tree" -p "$parent"
}

echo "convert-branch: $branch (${tip:0:12}), base ${base:0:12}, ${#commits[@]} commits, $([ $squash -eq 1 ] && echo "as one commit" || echo "one by one"), onto $renamed (${ren_c:0:12})"
t_base=$(convert "$base") || die "rename.R failed on the base (see $log)"
Bp=$(printf 'Rename the base %s for the conversion of %s\n' "${base:0:12}" "${branch##*/}" | cut -c1-71 | "${G[@]}" commit-tree "$t_base" -p "$base") || die "commit-tree failed for the base"
prev=$Bp
if [ $squash -eq 1 ]; then
  t=$(convert "$tip") || die "rename.R failed on ${tip:0:12} (see $log)"
  subj=$(printf 'Apply %s on the renamed main' "${branch##*/}" | cut -c1-71)
  prev=$( { printf '%s\n\nThe %s commits of %s (%s..%s), rewritten with rename.R:\n\n' "$subj" "${#commits[@]}" "${branch##*/}" "${base:0:12}" "${tip:0:12}"
            for c in "${commits[@]}"; do "${G[@]}" log -1 --format='- %s' "$c"; done; } | "${G[@]}" commit-tree "$t" -p "$Bp") \
    || die "commit-tree failed for the squashed commit"
else
  n=0
  for c in "${commits[@]}"; do
    n=$((n + 1))
    t=$(convert "$c") || die "rename.R failed on ${c:0:12} (see $log)"
    prev=$(commit_like "$t" "$prev" "$c") || die "commit-tree failed for ${c:0:12}"
    echo "  $n/${#commits[@]} ${c:0:12} -> ${prev:0:12}  $("${G[@]}" log -1 --format=%s "$c")"
  done
fi
Tp=$prev

"${W[@]}" checkout -q --detach -f "$Tp" >> "$log" 2>&1
if ! "${W[@]}" rebase -q --onto "$ren_c" "$Bp" >> "$log" 2>&1; then
  echo "convert-branch: the rebase onto $renamed stopped on a conflict:" >&2
  "${W[@]}" status --short | sed 's/^/  /' >&2
  "${W[@]}" rebase --abort >> "$log" 2>&1
  "${G[@]}" branch -f "$out-unrebased" "$Tp" >> "$log" 2>&1
  echo "convert-branch: $out-unrebased holds the converted commits on the renamed base B' (${Bp:0:12}); see $log" >&2
  exit 3
fi
result=$("${W[@]}" rev-parse HEAD)
"${G[@]}" branch -f "$out" "$result" >> "$log" 2>&1 || die "cannot set branch $out"
echo "convert-branch: $out = ${result:0:12}, $("${G[@]}" rev-list --count "$ren_c..$result") commits on $renamed"

echo "== rename.R --pass=scan on the result" >> "$log"
"$RSAFE" -n convert-scan -t 1 Rscript "$RENAME" "${mapargs[@]}" --pass=scan "$wt" > "$work/scan.log" 2>&1; rc=$?
sed 's/^/  /' "$work/scan.log"
if [ $rc -eq 0 ]; then echo "convert-branch: done, the leftover scan is clean"; exit 0; fi
echo "convert-branch: done, but the leftover scan lists names the map does not cover (exit $rc, $work/scan.log)"
exit 1
