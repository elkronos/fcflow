#!/usr/bin/env bash
# gate.sh: the cached gate for a package tree.
#
# Usage: gate.sh [options] <tree> <base>
#   <tree>  a git worktree or a plain copy (git archive) of the package
#   <base>  the commit to compare with (usually the run's main SHA), resolved in --repo
#
# Options:
#   --shards 1|2     run the suite in one process (default) or two. With 2, the runner
#                    splits the files (run-tests.R --shard=K/2): the files that start
#                    workers in shard 1 (3 tokens), the rest balanced by the last recorded
#                    per-file times (1 token). GATE_SHARDS_SERIAL=1 runs the two shards one
#                    after the other (a busy machine, tests)
#   --repo <dir>     repository that holds <base> (default: <tree> when it is a git
#                    checkout, else $FCTOOLS_REPO, else /home/user/forecast)
#   --head <rev>     commit to audit when <tree> is a plain copy. Without it a plain copy
#                    is not audited and the gate is at best WARN
#   --as-cran        add --as-cran to R CMD check. It needs the CRAN index: where CRAN
#                    is blocked, the check halts at "checking package dependencies"
#                    and the step fails ("R CMD check did not finish")
#   --filter <re>    run only the test files whose name matches
#   --quick-harness  snapshot only the four edge-case matrices (m1 to m4, 2 tokens, about
#                    1 min) instead of every scenario (4 tokens, about 4 min)
#   --allow <file>   expected harness differences (compare.R --allow; JOBS.md section 8)
#   --skip <steps>   comma list of steps to skip:
#                    workerlib,suite,harness,check,audit,dupdefs,pkgdown
#                    (a skipped audit makes the gate at best WARN)
#   --force          ignore a cached result and run the cached steps again (the tree's
#                    harness snapshot included)
#
# Cache: <cache>/<key>/, where <cache> is $GATE_CACHE, else <fctools cache>/gates with
# <fctools cache> = $FCTOOLS_CACHE, default ${XDG_CACHE_HOME:-$HOME/.cache}/fcflow-tools.
# The key holds everything the cached steps depend on:
#   * the tree: HEAD^{tree} of a worktree (plus "-dirty-<hash>" for uncommitted and
#     untracked files), or the tree hash of a plain copy's files;
#   * the base tree (the check, suite and dupdefs steps compare with the base);
#   * the R installation and libraries: R.version.string, R.home(), .libPaths() and the
#     packages in them with the times of their DESCRIPTION files, as the caller's
#     environment (R_LIBS and others) gives them;
#   * the tools: gate.sh, rsafe.sh, the test runner, make-worker-lib.sh, dupdefs.R,
#     pkgdown-index.R, and the harness (snapshot.R, compare.R, scenarios.R, matrices.R,
#     rename.R and rename-map.tsv);
#   * --as-cran, --filter, --quick-harness, the contents of the --allow file and --skip.
# A flock per key stops two agents gating the same tree; the second waits and then reads
# the result. A second call reuses the cached steps (summary.txt). Steps that died from a
# signal (for example the memory cap) are not cached, so the next call runs them again.
#
# The audit is never cached: every call, cache hit or not, runs guard.sh audit on
# <base>..<head> and, for a worktree with uncommitted changes, guard.sh staged on a
# temporary index that holds every uncommitted and untracked file. Its result is part of
# the printed overall status and of the exit status. last-call.txt in the cache folder
# holds the output of the latest call.
#
# Steps, each R process through rsafe.sh:
#   workerlib  make-worker-lib.sh <tree> <cache>/<key>/worker-lib
#   suite      the full suite with the worker library (harness/run-tests.R). Every
#              selected test file must run: the runner's "Files:" counts must add up to
#              the number of selected files
#   harness    snapshot.R on the tree (every scenario and the four matrices, or the
#              matrices only with --quick-harness), then compare.R against the base's
#              snapshot, with --map=rename-map.tsv when the base's package name differs
#              (the rename) and --allow when given. FAIL on DIFFERENT or MISSING. The base
#              snapshot is the baseline <state>/main-snap (made by bootstrap.sh; <state> is
#              $FCTOOLS_STATE, default ${XDG_STATE_HOME:-$HOME/.local/state}/fcflow-tools)
#              when it was made from the base tree (main-snap/_gate-base.txt) with the same
#              R, packages, scenario files and snapshot.R, and holds every scenario (a
#              baseline of the matrices only serves --quick-harness); else a cached snapshot
#              of the base tree; else the gate makes one from git archive of <base>.
#              Snapshots are cached by tree in <cache>/snaps/
#   check      R CMD build and R CMD check (no manual, no vignettes, no tests); the
#              NOTE, WARNING and ERROR blocks are compared with the base's cached blocks.
#              A check that writes no Status line (it halted), or exits non-zero with
#              no ERROR or WARNING block, FAILs and is never kept as a base
#   dupdefs    dupdefs.R, new duplicates against the base
#   pkgdown    pkgdown-index.R
#   audit      guard.sh audit <base>..<head>, plus the uncommitted files of a worktree
# The suite and harness steps run without the caller's TEST_SHARD, TEST_TIMES,
# TEST_TIMES_OUT, TEST_TREE, FCFLOW_QUICK_TESTS, HARNESS_RENAME and HARNESS_MAP, so a
# variable left from development cannot shrink a cached result.
# gate.sh takes its R tokens step by step, so it refuses to run inside rsafe.sh.
# Environment: GATE_CACHE (cache folder), FCTOOLS_CACHE and FCTOOLS_STATE (the folders
#   above), FCTOOLS_REPO (the default repository), GATE_RUN_TESTS and GATE_MAKE_WORKER_LIB
#   (other runner and worker-library scripts; default the ported ones in <tools>/harness).
# Exit status: 0 for PASS or WARN, 1 for FAIL, 2 for usage errors.

set -uo pipefail
TOOLS=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
SELF=$TOOLS/$(basename "${BASH_SOURCE[0]}")
STATE=${FCTOOLS_STATE:-${XDG_STATE_HOME:-${HOME:?}/.local/state}/fcflow-tools}
GATES=${GATE_CACHE:-${FCTOOLS_CACHE:-${XDG_CACHE_HOME:-${HOME:?}/.cache}/fcflow-tools}/gates}
RSAFE=$TOOLS/rsafe.sh
RUN_TESTS_SRC=${GATE_RUN_TESTS:-$TOOLS/harness/run-tests.R}
MAKE_WORKER_LIB=${GATE_MAKE_WORKER_LIB:-$TOOLS/harness/make-worker-lib.sh}
DEFAULT_REPO=${FCTOOLS_REPO:-/home/user/forecast}

usage() { sed -n '2,/^# Exit status/p' "$SELF" | sed 's/^# \{0,1\}//' >&2; exit 2; }
shards=1; repo=""; head_rev=""; as_cran=0; filter=""; skip=","; force=0; quick_harness=0; allow=""
while [ $# -gt 0 ]; do
  case "$1" in
    --shards) shards=$2; shift 2 ;;
    --repo) repo=$2; shift 2 ;;
    --head) head_rev=$2; shift 2 ;;
    --as-cran) as_cran=1; shift ;;
    --filter) filter=$2; shift 2 ;;
    --quick-harness) quick_harness=1; shift ;;
    --allow) allow=$2; shift 2 ;;
    --skip) skip=",$2,"; shift 2 ;;
    --force) force=1; shift ;;
    -h|--help) usage ;;
    -*) usage ;;
    *) break ;;
  esac
done
[ $# -eq 2 ] || usage
case "$shards" in 1|2) ;; *) usage ;; esac
if [ -n "${RSAFE_ACTIVE:-}" ]; then
  echo "gate: refusing to run inside rsafe.sh (RSAFE_ACTIVE is set): gate.sh takes its own R tokens step by step; run it directly" >&2
  exit 2
fi
if [ -n "$allow" ]; then
  allow_arg=$allow
  allow=$(cd "$(dirname "$allow")" 2>/dev/null && echo "$(pwd)/$(basename "$allow")")
  [ -n "$allow" ] && [ -f "$allow" ] || { echo "gate: no such allow file: $allow_arg" >&2; exit 2; }
fi
tree=$(cd "$1" 2>/dev/null && pwd) || { echo "gate: no such tree: $1" >&2; exit 2; }
base=$2
[ -f "$tree/DESCRIPTION" ] || { echo "gate: $tree has no DESCRIPTION" >&2; exit 2; }
H=$TOOLS/harness
HARNESS_FILES=("$H/snapshot.R" "$H/compare.R" "$H/scenarios.R" "$H/matrices.R" "$TOOLS/rename.R" "$TOOLS/rename-map.tsv")
for f in "$RUN_TESTS_SRC" "$MAKE_WORKER_LIB" "${HARNESS_FILES[@]}"; do
  [ -f "$f" ] || { echo "gate: missing $f" >&2; exit 2; }
done
# Variables that the runner and snapshot.R read; the gate always runs the full suite and
# the harness as written, whatever the caller exported.
CLEAN_ENV=(env -u TEST_SHARD -u TEST_TIMES -u TEST_TIMES_OUT -u TEST_TREE -u FCFLOW_QUICK_TESTS -u HARNESS_RENAME -u HARNESS_MAP)
# The ported runner takes --tree, --shard and --times. An older runner takes only a filter.
ported=0; grep -q 'opt_value("shard"' "$RUN_TESTS_SRC" && ported=1
if [ "$shards" -eq 2 ] && [ $ported -eq 0 ]; then
  echo "gate: --shards 2 needs a runner with --shard=K/N ($RUN_TESTS_SRC has none)" >&2; exit 2
fi

skipped() { case "$skip" in *",$1,"*) return 0 ;; esac; return 1; }
sha12() { sha256sum "$1" 2>/dev/null | cut -c1-12; }
now() { date -u +%Y-%m-%dT%H:%M:%SZ; }

# ---- keys ------------------------------------------------------------------------------
is_git=0
if [ "$(git -C "$tree" rev-parse --show-toplevel 2>/dev/null)" = "$tree" ]; then is_git=1; fi
dirty=""
if [ $is_git -eq 1 ]; then
  tkey=$(git -C "$tree" rev-parse 'HEAD^{tree}') || exit 2
  [ -n "$head_rev" ] || head_rev=$(git -C "$tree" rev-parse HEAD)
  [ -n "$repo" ] || repo=$tree
  if [ -n "$(git -C "$tree" status --porcelain --untracked-files=all)" ]; then
    dirty=$( { git -C "$tree" diff HEAD --binary
               git -C "$tree" ls-files -o --exclude-standard -z | (cd "$tree" && xargs -0 -r sha256sum); } | sha256sum | cut -c1-12)
    tkey="$tkey-dirty-$dirty"
  fi
  copy_tree=""
else
  tmpgit=$(mktemp -d "${TMPDIR:-/tmp}/gate-key.XXXXXX")
  git init -q --bare "$tmpgit"
  (cd "$tree" && GIT_DIR=$tmpgit GIT_WORK_TREE=$tree GIT_INDEX_FILE=$tmpgit/index git add -A . >/dev/null 2>&1)
  tkey=$(GIT_DIR=$tmpgit GIT_INDEX_FILE=$tmpgit/index git write-tree) || { rm -rf "$tmpgit"; exit 2; }
  rm -rf "$tmpgit"
  copy_tree=$tkey
  [ -n "$repo" ] || repo=$DEFAULT_REPO
fi
base_commit=$(git -C "$repo" rev-parse --verify -q "$base^{commit}") || { echo "gate: unknown base $base in $repo" >&2; exit 2; }
base_tree=$(git -C "$repo" rev-parse "$base_commit^{tree}")
if [ -n "$head_rev" ]; then
  head_commit=$(git -C "$repo" rev-parse --verify -q "$head_rev^{commit}") || { echo "gate: unknown head $head_rev in $repo" >&2; exit 2; }
else
  head_commit=""
fi

# The R installation and libraries the steps use (the caller's environment).
env_info=$(ulimit -v 6000000; "$RSAFE" -n gate-env -t 1 Rscript -e '
  cat("R:", R.version.string, "at", R.home(), "\n")
  for (l in .libPaths()) {
    d <- list.files(l, full.names = TRUE)
    f <- file.path(d, "DESCRIPTION"); f <- f[file.exists(f)]
    cat("lib:", l, "with", length(f), "packages\n")
    cat(paste(basename(dirname(f)), format(as.numeric(file.mtime(f)), nsmall = 0)), sep = "\n")
  }' 2>/dev/null) || { echo "gate: cannot run Rscript to read the R version and libraries" >&2; exit 2; }
ekey=$(printf '%s\n' "$env_info" | sha256sum | cut -c1-12)
# What a harness snapshot depends on (besides the tree and the R libraries).
snap_line=""; for f in "${HARNESS_FILES[@]}" "$MAKE_WORKER_LIB"; do [ "$f" = "$H/compare.R" ] || snap_line="$snap_line $(basename "$f") $(sha12 "$f")"; done
skey=$(printf '%s\n' "$snap_line" | sha256sum | cut -c1-12)
tools_line="gate.sh $(sha12 "$SELF") rsafe.sh $(sha12 "$RSAFE") $(basename "$RUN_TESTS_SRC") $(sha12 "$RUN_TESTS_SRC") $(basename "$MAKE_WORKER_LIB") $(sha12 "$MAKE_WORKER_LIB") dupdefs.R $(sha12 "$TOOLS/dupdefs.R") pkgdown-index.R $(sha12 "$TOOLS/pkgdown-index.R") compare.R $(sha12 "$H/compare.R")$snap_line"
xkey=$(printf '%s\n' "$tools_line" | sha256sum | cut -c1-12)

suffix="-b${base_tree:0:12}-e$ekey-t$xkey"
[ $as_cran -eq 1 ] && suffix="$suffix-ascran"
[ -n "$filter" ] && suffix="$suffix-f$(printf '%s' "$filter" | sha256sum | cut -c1-8)"
[ $quick_harness -eq 1 ] && suffix="$suffix-hq"
[ -n "$allow" ] && suffix="$suffix-a$(sha256sum < "$allow" | cut -c1-8)"
skip_key=$(printf '%s' "$skip" | tr ',' '\n' | grep -vx -e '' -e audit | sort -u | paste -sd,)
[ -n "$skip_key" ] && suffix="$suffix-s$(printf ',%s,' "$skip_key" | sha256sum | cut -c1-8)"
key="$tkey$suffix"
base_key="$base_tree$suffix"
G=$GATES/$key; BG=$GATES/$base_key
mkdir -p "$GATES"

exec {LFD}>>"$GATES/$key.lock"
if ! flock -n "$LFD"; then
  echo "gate: another gate is running on this tree ($key); waiting for it"
  flock "$LFD"
fi

declare -a lines=()
worst=PASS; infra=0
record() {  # step status seconds detail
  lines+=("step $1: $2 ($3 s)${4:+ $4}")
  echo "gate: $1: $2 ($3 s)${4:+ $4}"
  case "$2" in
    FAIL) worst=FAIL ;;
    WARN) [ "$worst" = PASS ] && worst=WARN ;;
  esac
}
signal_rc() { [ "$1" -gt 128 ] && [ "$1" -ne 255 ]; }

cached=0
if [ $force -eq 0 ] && [ -f "$G/summary.txt" ] && grep -q '^steps: ' "$G/summary.txt"; then
  cached=1
  echo "gate: cached steps for $key (run with --force to run them again); the audit runs now"
  worst=$(sed -n 's/^steps: //p' "$G/summary.txt" | tail -n 1)
else
rm -rf "$G"; mkdir -p "$G"
t_all=$(date +%s)
{
  echo "key: $key"
  echo "tree: $tree"
  echo "head: ${head_commit:--}${dirty:+ (plus uncommitted changes)}"
  echo "base: $base_commit (tree $base_tree, key $base_key, cached: $([ -f "$BG/summary.txt" ] && echo yes || echo no))"
  echo "options: shards=$shards as_cran=$as_cran filter=${filter:-none} harness=$([ $quick_harness -eq 1 ] && echo quick || echo full) allow=${allow:-none} skip=${skip//,/ }"
  printf '%s\n' "$env_info" | grep -E '^(R|lib): '
  echo "tools: $tools_line guard.sh $(sha12 "$TOOLS/guard.sh") (guard.sh is not in the key: the audit is never cached)"
  echo "started: $(now)"
} > "$G/meta.txt"
cat "$G/meta.txt"

# ---- 1. worker library -------------------------------------------------------------------
if skipped workerlib; then record workerlib SKIP 0
else
  echo "gate: workerlib: building the worker library ($(now))"
  t=$(date +%s)
  "$RSAFE" -n gate-workerlib -t 1 bash "$MAKE_WORKER_LIB" "$tree" "$G/worker-lib" > "$G/worker-lib.log" 2>&1; rc=$?
  if [ $rc -eq 0 ] && [ -d "$G/worker-lib/$(sed -n 's/^Package:[[:space:]]*//p' "$tree/DESCRIPTION")" ]; then
    record workerlib PASS $(( $(date +%s) - t ))
  else
    signal_rc $rc && infra=1
    record workerlib FAIL $(( $(date +%s) - t )) "exit $rc, see worker-lib.log"
  fi
fi

# ---- 2. suite ----------------------------------------------------------------------------
counts_of() {  # log -> "fail error warn skip pass tests" or nothing
  sed -n 's/^\[ FAIL \([0-9]*\) | ERROR(tests) \([0-9]*\) | WARN \([0-9]*\) | SKIP \([0-9]*\) | PASS \([0-9]*\) \]  tests=\([0-9]*\).*/\1 \2 \3 \4 \5 \6/p' "$1" | tail -n 1
}
regex_of() { printf '%s\n' "$@" | sed 's/[][\.^$*+?(){}|]/\\&/g' | paste -sd'|' | sed 's/.*/^(&)$/'; }

if skipped suite; then record suite SKIP 0
elif [ ! -d "$G/worker-lib" ]; then record suite FAIL 0 "no worker library"
else
  t=$(date +%s)
  sed "s#^repo <- \"/home/user/forecast\"#repo <- \"$tree\"#" "$RUN_TESTS_SRC" > "$G/run-tests.R"
  cat >> "$G/run-tests.R" <<'EOF'
# added by gate.sh: per-file times for shard balancing
tm <- aggregate(df$real, by = list(file = df$file), FUN = sum)
write.table(tm, file.path(Sys.getenv("GATE_DIR"), paste0("suite-times", Sys.getenv("GATE_SHARD"), ".tsv")),
            sep = "\t", row.names = FALSE, col.names = FALSE, quote = FALSE)
EOF
  grep -q "^repo <- \"$tree\"" "$G/run-tests.R" || echo "gate: warning: run-tests.R repo line not replaced" >&2
  mapfile -t names < <(cd "$tree/tests/testthat" && ls test*.R test*.r 2>/dev/null | sed -E 's/^test[-_]?//; s/\.[rR]$//' | sort -u)
  if [ -n "$filter" ]; then mapfile -t names < <(printf '%s\n' "${names[@]}" | grep -E -- "$filter"); fi
  # The number of test files the runner must run (two files can share a name).
  nfiles=0
  if [ "${#names[@]}" -gt 0 ]; then
    nfiles=$(cd "$tree/tests/testthat" && ls test*.R test*.r 2>/dev/null | sed -E 's/^test[-_]?//; s/\.[rR]$//' | grep -cxF -f <(printf '%s\n' "${names[@]}"))
  fi
  re=""; [ -n "$filter" ] && [ "${#names[@]}" -gt 0 ] && re=$(regex_of "${names[@]}")
  # Per-file times for the shard split: the newest full (unfiltered) suite in the cache,
  # else test-times-main.tsv next to the runner.
  times=""
  for d in $(ls -td "$GATES"/*/ 2>/dev/null); do
    if [ -s "$d/suite-file-times.tsv" ] && grep -q ' filter=none ' "$d/meta.txt" 2>/dev/null; then times=$d/suite-file-times.tsv; break; fi
  done
  [ -n "$times" ] || { [ -f "$(dirname "$RUN_TESTS_SRC")/test-times-main.tsv" ] && times=$(dirname "$RUN_TESTS_SRC")/test-times-main.tsv; }
  run_shard() {  # shard-label tokens-option shard-option
    local lab=$1 tok=$2 sh=$3 a=()
    if [ $ported -eq 1 ]; then
      a+=("--tree=$tree")
      [ -n "$sh" ] && a+=("--shard=$sh") && [ -n "$times" ] && a+=("--times=$times")
    fi
    [ -n "$re" ] && a+=("$re")
    ( cd "$G" && "${CLEAN_ENV[@]}" GATE_DIR="$G" GATE_SHARD="$lab" LC_ALL=C.UTF-8 R_LIBS="$G/worker-lib${R_LIBS:+:$R_LIBS}" TEST_WORKDIR="$G/testrun$lab" \
        "$RSAFE" -n "gate-suite$lab" $tok Rscript "$G/run-tests.R" "${a[@]}" ) > "$G/suite$lab.log" 2>&1
  }
  if [ "${#names[@]}" -eq 0 ]; then
    record suite FAIL 0 "no test files match"
  else
    if [ "$shards" -eq 1 ]; then
      echo "gate: suite: ${#names[@]} test files in one process ($(now))"
      run_shard "" "-w 2" ""; rcs=$?
      logs=("$G/suite.log")
    else
      echo "gate: suite: ${#names[@]} test files in 2 shards split by the runner (times: ${times:-file sizes}) ($(now))"
      logs=("$G/suite1.log" "$G/suite2.log")
      if [ "${GATE_SHARDS_SERIAL:-0}" = 1 ]; then
        run_shard 1 "-w 2" 1/2; r1=$?; run_shard 2 "-t 1" 2/2; r2=$?
      else
        run_shard 1 "-w 2" 1/2 & p1=$!
        run_shard 2 "-t 1" 2/2 & p2=$!
        wait "$p1"; r1=$?; wait "$p2"; r2=$?
      fi
      rcs=$(( r1 > r2 ? r1 : r2 ))
      for l in "${logs[@]}"; do sed -n 's/^\(Shard [0-9]* of [0-9]*: .*\)/gate: suite: \1/p' "$l"; done
    fi
    tot="0 0 0 0 0 0"; missing=0; ran=0
    for l in "${logs[@]}"; do
      n=$(sed -n 's/^Files: *\([0-9][0-9]*\).*/\1/p' "$l" | head -n 1); ran=$(( ran + ${n:-0} ))
      c=$(counts_of "$l")
      if [ -z "$c" ]; then
        # A shard that the runner left empty (a filter with few files) holds no tests.
        grep -q '^No test file selected' "$l" 2>/dev/null || missing=1
        continue
      fi
      tot=$(echo "$tot $c" | awk '{ printf "%d %d %d %d %d %d", $1+$7, $2+$8, $3+$9, $4+$10, $5+$11, $6+$12 }')
    done
    read -r f e wn s p nt <<< "$tot"
    echo "$tot" > "$G/suite-counts.txt"
    cat "$G"/suite-times*.tsv 2>/dev/null | sort > "$G/suite-file-times.tsv"
    rm -rf "$G"/testrun*
    detail="FAIL $f | ERROR $e | WARN $wn | SKIP $s | PASS $p | tests $nt"
    [ $ported -eq 1 ] && detail="$detail | files $ran"
    bc=""; [ -f "$BG/suite-counts.txt" ] && [ "$BG" != "$G" ] && bc=$(cat "$BG/suite-counts.txt")
    if [ -n "$bc" ]; then
      read -r bf be bw bs bp bn <<< "$bc"; detail="$detail [base: WARN $bw, SKIP $bs, tests $bn]"
    fi
    if [ $missing -eq 1 ] || [ "$nt" -eq 0 ]; then
      signal_rc $rcs && infra=1
      record suite FAIL $(( $(date +%s) - t )) "no result line or no tests (exit $rcs), see suite*.log"
    elif [ $ported -eq 1 ] && [ "$ran" -ne "$nfiles" ]; then
      record suite FAIL $(( $(date +%s) - t )) "ran $ran of $nfiles test files ($detail), see suite*.log"
    elif [ "$f" -gt 0 ] || [ "$e" -gt 0 ]; then
      record suite FAIL $(( $(date +%s) - t )) "$detail"
    elif [ -n "$bc" ] && { [ "$wn" -gt "$bw" ] || [ "$s" -gt "$bs" ]; }; then
      record suite FAIL $(( $(date +%s) - t )) "$detail (more warnings or skips than the base)"
    elif [ -z "$bc" ] && { [ "$wn" -gt 0 ] || [ "$s" -gt 0 ]; }; then
      record suite WARN $(( $(date +%s) - t )) "$detail"
    else
      record suite PASS $(( $(date +%s) - t )) "$detail"
    fi
  fi
fi

# ---- 3. harness --------------------------------------------------------------------------
# Snapshots are cached by tree in $GATES/snaps/<tree>-e<env>-s<harness files>-<full|quick>/,
# shared by every gate key (another base, allow file or skip list) and by later gates that
# use this tree as their base. A finished snapshot (snapshot.R exit 0) has a "done" file.
SNAPS=$GATES/snaps
hmode=full; htok=4; hre=""
[ $quick_harness -eq 1 ] && { hmode=quick; htok=2; hre='^m'; }
snap_dir() { echo "$SNAPS/$1-e$ekey-s$skey-$2"; }
find_snap() {  # tree-key mode -> a finished snapshot (a full one also serves quick)
  local m d
  for m in full $([ "$2" = quick ] && echo quick); do
    d=$(snap_dir "$1" "$m"); [ -f "$d/done" ] && { echo "$d"; return 0; }
  done
  return 1
}
# make_snap tree-key mode src lib [commit]: snapshot <src> (with worker library <lib>) into
# <dir>/snap. With a commit and no src, the source is git archive of the commit and the
# worker library is built here. Prints the snapshot folder; status: snapshot.R's, or 125
# when the source or worker library could not be made.
make_snap() {
  local k=$1 m=$2 src=$3 lib=$4 commit=${5:-} d lfd rc
  d=$(snap_dir "$k" "$m"); mkdir -p "$SNAPS"
  exec {lfd}>>"$d.lock"; flock "$lfd"
  if [ -f "$d/done" ]; then exec {lfd}>&-; echo "$d"; return 0; fi
  rm -rf "$d"; mkdir -p "$d"
  if [ -z "$src" ]; then
    src=$d/src; mkdir -p "$src"
    if ! git -C "$repo" archive "$commit" | tar -x -C "$src"; then exec {lfd}>&-; echo "$d"; return 125; fi
    if [ "$m" = full ]; then
      lib=$d/worker-lib
      "$RSAFE" -n gate-harness-base-lib -t 1 bash "$MAKE_WORKER_LIB" "$src" "$lib" > "$d/worker-lib.log" 2>&1 || { exec {lfd}>&-; echo "$d"; return 125; }
    fi
  fi
  local e=(); [ -n "$lib" ] && [ -d "$lib" ] && e=(R_LIBS="$lib${R_LIBS:+:$R_LIBS}")
  ( cd "$d" && "${CLEAN_ENV[@]}" LC_ALL=C.UTF-8 "${e[@]}" "$RSAFE" -n "gate-harness" -t $htok \
      Rscript "$H/snapshot.R" "$src" "$d/snap" ${hre:+"$hre"} ) > "$d/snapshot.log" 2>&1; rc=$?
  [ "$src" = "$d/src" ] && rm -rf "$d/src" "$d/worker-lib"
  [ $rc -eq 0 ] && echo "made $(now) from ${commit:-$src}" > "$d/done"
  exec {lfd}>&-
  echo "$d"; return $rc
}
# same_setup snapA snapB: 0 when both were made with the same R, the same package versions
# (other than the trees' own packages) and the same scenario files.
same_setup() {
  "$RSAFE" -n gate-harness-setup -t 1 Rscript -e '
    d <- commandArgs(TRUE); a <- readRDS(file.path(d[1], "_run-info.rds")); b <- readRDS(file.path(d[2], "_run-info.rds"))
    own <- c(a$package, b$package)
    pa <- a$packages[setdiff(names(a$packages), own)]; pb <- b$packages[setdiff(names(b$packages), own)]
    pa <- pa[order(names(pa))]; pb <- pb[order(names(pb))]
    why <- c(if (!identical(a$r_version, b$r_version)) paste("R:", a$r_version, "vs", b$r_version),
             if (!identical(pa, pb)) "package versions differ",
             if (!identical(a$scenario_files, b$scenario_files)) "scenario files differ")
    if (length(why)) cat(paste(why, collapse = "; "), "\n")
    quit(status = if (length(why)) 1 else 0)' "$1" "$2"
}
if skipped harness; then record harness SKIP 0
else
  t=$(date +%s); hdetail=""; hstatus=""
  pkg_tree=$(sed -n 's/^Package:[[:space:]]*//p' "$tree/DESCRIPTION")
  pkg_base=$(git -C "$repo" show "$base_commit:DESCRIPTION" 2>/dev/null | sed -n 's/^Package:[[:space:]]*//p')
  # 3a. the tree's snapshot
  tsnap=""
  if [ $force -eq 0 ] && tsnap=$(find_snap "$tkey" $hmode); then
    echo "gate: harness: the tree's $hmode snapshot is cached ($tsnap)"
  elif [ $hmode = full ] && [ ! -d "$G/worker-lib" ]; then
    hstatus=FAIL; hdetail="no worker library (the parallel scenarios need it)"
  else
    [ $force -eq 1 ] && rm -f "$(snap_dir "$tkey" $hmode)/done"
    echo "gate: harness: $hmode snapshot of the tree ($htok tokens, $(now))"
    tsnap=$(make_snap "$tkey" $hmode "$tree" "$G/worker-lib"); rc=$?
    if [ $rc -ne 0 ]; then
      signal_rc $rc && infra=1
      if [ $rc -ne 1 ] || [ ! -f "$tsnap/snap/_run-info.rds" ]; then
        hstatus=FAIL; hdetail="snapshot.R failed on the tree (exit $rc), see $tsnap/snapshot.log"
      fi
      # exit 1: a scenario crashed; its result is in the snapshot and the compare shows it
    fi
  fi
  # 3b. the base's snapshot
  bsnap=""; bsrc=""
  if [ -z "$hstatus" ]; then
    mb=$STATE/main-snap
    mb_mode=$(sed -n 's/^mode //p' "$mb/_gate-base.txt" 2>/dev/null); [ -n "$mb_mode" ] || mb_mode=full
    if [ "$(sed -n 's/^tree //p' "$mb/_gate-base.txt" 2>/dev/null)" = "$base_tree" ] \
       && [ "$(sed -n 's/^snapshot.R //p' "$mb/_gate-base.txt" 2>/dev/null)" = "$(sha12 "$H/snapshot.R")" ]; then
      if [ "$mb_mode" = quick ] && [ $hmode = full ]; then
        echo "gate: harness: main-snap is of the base tree but holds the matrices only"
      elif why=$(same_setup "$mb" "$tsnap/snap" 2>&1); then bsnap=$mb; bsrc="main-snap"
      else echo "gate: harness: main-snap is of the base tree but not usable here: $why"; fi
    fi
    if [ -z "$bsnap" ] && d=$(find_snap "$base_tree" $hmode); then bsnap=$d/snap; bsrc="cached snapshot of the base tree"; fi
    if [ -z "$bsnap" ]; then
      echo "gate: harness: no snapshot of the base tree; making a $hmode one from ${base_commit:0:12} ($(now))"
      d=$(make_snap "$base_tree" $hmode "" "" "$base_commit"); rc=$?
      if [ $rc -eq 0 ] || { [ $rc -eq 1 ] && [ -f "$d/snap/_run-info.rds" ]; }; then bsnap=$d/snap; bsrc="new snapshot of the base tree"
      else
        signal_rc $rc && infra=1
        hstatus=FAIL; hdetail="no snapshot of the base (exit $rc), see $d/snapshot.log or $d/worker-lib.log"
      fi
    fi
  fi
  # 3c. compare
  if [ -z "$hstatus" ]; then
    ca=(); cl=""
    [ -n "$pkg_base" ] && [ "$pkg_base" != "$pkg_tree" ] && { ca+=("--map=$TOOLS/rename-map.tsv"); cl="$cl, --map ($pkg_base to $pkg_tree)"; }
    [ -n "$allow" ] && { cp "$allow" "$G/harness-allow.tsv"; ca+=("--allow=$allow"); cl="$cl, --allow $(basename "$allow")"; }
    [ $hmode = quick ] && { ca+=(--common); cl="$cl, matrices only"; }
    ln -sfn "$tsnap/snap" "$G/harness-snap"
    "$RSAFE" -n gate-harness-compare -t 1 Rscript "$H/compare.R" "$bsnap" "$tsnap/snap" "${ca[@]}" > "$G/harness-compare.txt" 2>&1; rc=$?
    sumline=$(grep -E '^[0-9]+ identical, ' "$G/harness-compare.txt" | tail -n 1)
    bad_list=$(sed -n '/^Summary:/,$p' "$G/harness-compare.txt" | awk '$1 == "DIFFERENT" || $1 == "MISSING" { printf "%s%s %s", (n++ ? ", " : ""), $1, $2 }')
    hdetail="$sumline (base: $bsrc$cl)"
    if [ $rc -eq 0 ] && grep -q 'unused allow entries' <<< "$sumline"; then hstatus=WARN; hdetail="$hdetail; the expected change did not happen for some allow entries, see harness-compare.txt"
    elif [ $rc -eq 0 ]; then hstatus=PASS
    elif [ $rc -eq 1 ]; then hstatus=FAIL; hdetail="$bad_list; $hdetail; see harness-compare.txt"
    else signal_rc $rc && infra=1; hstatus=FAIL; hdetail="compare.R exit $rc, see harness-compare.txt"; fi
  fi
  record harness "$hstatus" $(( $(date +%s) - t )) "$hdetail"
fi

# ---- 4. R CMD check ----------------------------------------------------------------------
problems_of() {  # 00check.log pkg -> one normalized problem block per line
  awk -v pkg="$2" -v gdir="$G" '
    function out() { if (blk != "") { gsub(/ \[[0-9.]+s(\/[0-9.]+s)?\]/, "", blk); print blk }; blk = "" }
    /^\* / { out(); if ($0 ~ /(NOTE|WARNING|ERROR)$/) blk = $0; next }
    /^Status: / { out(); next }
    blk != "" { line = $0; sub(/[ \t]+$/, "", line); if (line != "") blk = blk " | " line }
    END { out() }' "$1" | sed -e "s#$G#<gate>#g" -e "s#$tree#<tree>#g" -e "s#\b$2\b#<pkg>#g"
}
if skipped check; then record check SKIP 0
else
  echo "gate: check: R CMD build and check ($(now))"
  t=$(date +%s)
  C=$G/check; mkdir -p "$C/src"
  if [ $is_git -eq 1 ]; then
    (cd "$tree" && git ls-files -co --exclude-standard -z | tar --null -cf - -T -) | tar -xf - -C "$C/src"
  else
    (cd "$tree" && tar --exclude=./.git -cf - .) | tar -xf - -C "$C/src"
  fi
  pkg=$(sed -n 's/^Package:[[:space:]]*//p' "$C/src/DESCRIPTION")
  ( cd "$C" && "$RSAFE" -n gate-build -t 1 R CMD build --no-build-vignettes --no-manual src ) > "$G/build.log" 2>&1; rc=$?
  tarball=$(ls "$C"/"${pkg}"_*.tar.gz 2>/dev/null | head -n 1)
  if [ $rc -ne 0 ] || [ -z "$tarball" ]; then
    signal_rc $rc && infra=1
    record check FAIL $(( $(date +%s) - t )) "R CMD build failed (exit $rc), see build.log"
  else
    flags=(--no-manual --ignore-vignettes --no-tests); [ $as_cran -eq 1 ] && flags+=(--as-cran)
    ( cd "$C" && LC_ALL=C.UTF-8 _R_CHECK_FORCE_SUGGESTS_=false "$RSAFE" -n gate-check -t 2 R CMD check "${flags[@]}" "$(basename "$tarball")" ) > "$G/check.log" 2>&1; rc=$?
    RC="$C/$pkg.Rcheck"
    cp "$RC/00check.log" "$G/00check.log" 2>/dev/null; cp "$RC/00install.out" "$G/00install.out" 2>/dev/null
    rm -rf "$C/src" "$RC/$pkg"
    if [ ! -f "$G/00check.log" ]; then
      signal_rc $rc && infra=1
      record check FAIL $(( $(date +%s) - t )) "no 00check.log (exit $rc), see check.log"
    elif ! grep -q '^Status:' "$G/00check.log"; then
      # R CMD check stopped before its last step (for example --as-cran without the CRAN
      # index: "checking package dependencies ... Execution halted"). The later checks did
      # not run, so there is nothing to compare, and no check-problems.txt is written: a
      # halted run never becomes the base of another gate.
      signal_rc $rc && infra=1
      record check FAIL $(( $(date +%s) - t )) "R CMD check did not finish (exit $rc, no Status line), see check.log and 00check.log"
    else
      problems_of "$G/00check.log" "$pkg" > "$G/check-problems.txt"
      status=$(grep '^Status:' "$G/00check.log" | tail -n 1)
      nerr=$(awk -F' [|] ' '$1 ~ /(WARNING|ERROR)$/' "$G/check-problems.txt" | grep -c .)
      if [ $rc -ne 0 ] && [ "$nerr" -eq 0 ]; then
        # A non-zero exit without an ERROR or WARNING block: the log is not complete
        # enough to compare, and it must not become a base either.
        signal_rc $rc && infra=1
        rm -f "$G/check-problems.txt"
        record check FAIL $(( $(date +%s) - t )) "R CMD check exited $rc with no ERROR in 00check.log ($status), see check.log"
      elif [ "$BG" = "$G" ]; then
        if [ "$nerr" -gt 0 ]; then record check FAIL $(( $(date +%s) - t )) "$status (this is the base)"
        else record check PASS $(( $(date +%s) - t )) "$status (this is the base)"; fi
      elif [ -f "$BG/check-problems.txt" ]; then
        grep -vxFf "$BG/check-problems.txt" "$G/check-problems.txt" > "$G/check-new.txt"
        grep -vxFf "$G/check-problems.txt" "$BG/check-problems.txt" > "$G/check-gone.txt"
        nnew=$(grep -c . "$G/check-new.txt"); ngone=$(grep -c . "$G/check-gone.txt")
        if [ "$nnew" -gt 0 ] || [ "$nerr" -gt 0 ]; then
          record check FAIL $(( $(date +%s) - t )) "$status; $nnew new against the base (check-new.txt), $ngone gone"
        else
          record check PASS $(( $(date +%s) - t )) "$status; nothing new against the base, $ngone gone"
        fi
      else
        if [ "$nerr" -gt 0 ]; then record check FAIL $(( $(date +%s) - t )) "$status; base not cached"
        elif [ -s "$G/check-problems.txt" ]; then record check WARN $(( $(date +%s) - t )) "$status; base not cached, NOTEs not compared"
        else record check PASS $(( $(date +%s) - t )) "$status; base not cached"; fi
      fi
    fi
  fi
fi

# ---- 5. dupdefs --------------------------------------------------------------------------
if skipped dupdefs; then record dupdefs SKIP 0
else
  t=$(date +%s)
  "$RSAFE" -n gate-dupdefs -t 1 Rscript "$TOOLS/dupdefs.R" "$tree" > "$G/dupdefs.log" 2>&1; rc=$?
  sed -n 's/^  \([^:]*\): .*/\1/p' "$G/dupdefs.log" | sort > "$G/dupdefs-names.txt"
  if [ $rc -gt 1 ]; then record dupdefs FAIL $(( $(date +%s) - t )) "dupdefs.R failed (exit $rc)"
  elif [ "$BG" != "$G" ] && [ -f "$BG/dupdefs-names.txt" ]; then
    new=$(comm -23 "$G/dupdefs-names.txt" "$BG/dupdefs-names.txt" | paste -sd' ')
    if [ -n "$new" ]; then record dupdefs FAIL $(( $(date +%s) - t )) "new duplicates: $new"
    else record dupdefs PASS $(( $(date +%s) - t )) "$(grep -c . "$G/dupdefs-names.txt") duplicated names, none new"; fi
  elif [ $rc -eq 1 ]; then record dupdefs FAIL $(( $(date +%s) - t )) "$(paste -sd' ' "$G/dupdefs-names.txt")"
  else record dupdefs PASS $(( $(date +%s) - t )) "no duplicated names"; fi
fi

# ---- 6. pkgdown index --------------------------------------------------------------------
if skipped pkgdown; then record pkgdown SKIP 0
else
  t=$(date +%s)
  "$RSAFE" -n gate-pkgdown -t 1 Rscript "$TOOLS/pkgdown-index.R" "$tree" > "$G/pkgdown.log" 2>&1; rc=$?
  if [ $rc -eq 0 ]; then record pkgdown PASS $(( $(date +%s) - t ))
  elif [ $rc -eq 1 ] && [ "$BG" != "$G" ] && grep -q '^pkgdown-index: FAIL' "$BG/pkgdown.log" 2>/dev/null; then
    record pkgdown WARN $(( $(date +%s) - t )) "fails on the base too, see pkgdown.log"
  else record pkgdown FAIL $(( $(date +%s) - t )) "exit $rc, see pkgdown.log"; fi
fi

# ---- cached part of the summary ------------------------------------------------------------
{
  echo "gate summary"
  cat "$G/meta.txt"
  echo "finished: $(now)"
  printf '%s\n' "${lines[@]}"
  echo "total: $(( $(date +%s) - t_all )) s"
  echo "steps: $worst"
} > "$G/summary.tmp"
if [ $infra -eq 1 ]; then
  mv "$G/summary.tmp" "$G/summary.partial.txt"
  echo "gate: a step died from a signal; the steps are not cached (summary.partial.txt)"
  summary_file=$G/summary.partial.txt
else
  mv "$G/summary.tmp" "$G/summary.txt"
  summary_file=$G/summary.txt
fi
fi  # end of the cached steps
[ $cached -eq 1 ] && summary_file=$G/summary.txt
lines=()

# ---- 7. guard audit (every call) -----------------------------------------------------------
t=$(date +%s)
if skipped audit; then
  record audit WARN 0 "skipped on request; the commits are not audited"
elif [ -z "$head_commit" ]; then
  record audit WARN 0 "not audited: a plain copy without --head"
else
  "$TOOLS/guard.sh" -C "$repo" audit "$base_commit" "$head_commit" > "$G/audit.log" 2>&1; rc=$?
  note=""
  if [ -n "$copy_tree" ] && [ "$(git -C "$repo" rev-parse "$head_commit^{tree}")" != "$copy_tree" ]; then
    note="the copy's files differ from the tree of ${head_commit:0:12}"
  fi
  if [ -n "$dirty" ]; then
    # Uncommitted and untracked files, through a temporary index: the same staged diff and
    # chunk lookup (roxygen @examples, Rmd chunks) as the pre-commit hook.
    echo "uncommitted changes (git add -A on a temporary index):" >> "$G/audit.log"
    idx=$(mktemp -d "${TMPDIR:-/tmp}/gate-index.XXXXXX")
    src_idx=$(git -C "$tree" rev-parse --path-format=absolute --git-path index)
    [ -f "$src_idx" ] && cp "$src_idx" "$idx/index"
    if GIT_INDEX_FILE=$idx/index git -C "$tree" add -A >> "$G/audit.log" 2>&1; then
      GIT_INDEX_FILE=$idx/index "$TOOLS/guard.sh" -C "$tree" staged >> "$G/audit.log" 2>&1 || rc=1
    else
      echo "gate: git add -A on the temporary index failed" >> "$G/audit.log"; rc=1
    fi
    rm -rf "$idx"
  fi
  sum=$(grep '^guard audit' "$G/audit.log" | sed 's/^guard audit //')
  if [ $rc -ne 0 ]; then record audit FAIL $(( $(date +%s) - t )) "${sum:+$sum; }see audit.log"
  elif [ -n "$note" ]; then record audit WARN $(( $(date +%s) - t )) "$sum; $note"
  else record audit PASS $(( $(date +%s) - t )) "$sum${dirty:+; uncommitted files clean}"; fi
fi

# ---- summary -----------------------------------------------------------------------------
{
  [ $cached -eq 1 ] && echo "(cached steps, from the run recorded below)"
  cat "$summary_file"
  echo "this call: $(now), head ${head_commit:--}${dirty:+ (plus uncommitted changes)}, base $base_commit"
  printf '%s\n' "${lines[@]}"
  echo "overall: $worst"
} > "$G/last-call.tmp"
mv "$G/last-call.tmp" "$G/last-call.txt"
echo "gate: summary in $summary_file, this call in $G/last-call.txt"
cat "$G/last-call.txt"
[ "$worst" = FAIL ] && exit 1
exit 0
