#!/usr/bin/env bash
# bootstrap.sh: prepare and check the machine before a run's agents start.
#
# Usage: bootstrap.sh [options]
#   --check-only      change nothing; only report
#   --install-hooks   write the guard hooks from <tools>/hooks into the repository when a
#                     hook is missing or differs
#   --repo <dir>      the repository (default: $FCTOOLS_REPO, else /home/user/forecast)
#   --main <rev>      the commit the harness baseline is made from (default: main)
#   --no-baseline     leave the harness baseline alone (step 7)
#   --quick-baseline  make a baseline of the four matrices only (about 1 min instead of
#                     about 4); gate.sh uses such a baseline for --quick-harness only
#   --baseline-only   run step 7 alone (no clone, identity, hook or library steps)
#
# Folders (README.md has the details):
#   <state>  $FCTOOLS_STATE, default ${XDG_STATE_HOME:-$HOME/.local/state}/fcflow-tools:
#            pool/ and log/ of rsafe.sh, lib/ (roxygen2), main-snap/ (harness baseline)
#   <cache>  $FCTOOLS_CACHE, default ${XDG_CACHE_HOME:-$HOME/.cache}/fcflow-tools:
#            gates/ (the gate.sh cache; GATE_CACHE names another folder)
#
# Steps:
#   1. Clone the repository if it is missing.
#   2. Set the repo-local user.name and user.email to the chosen identity when they differ.
#   3. Check the effective identity (git config and git var) in the repository and in one
#      linked worktree, and that core.hooksPath is unset. Check guard.sh and the hook
#      templates against hooks/SHA256SUMS, and each installed commit-msg, pre-commit and
#      pre-push hook against its template with this tools folder filled in.
#   4. roxygen2 7.3.3 (and brew, which it needs) in <state>/lib when missing: copied from
#      the library $FCTOOLS_ROXYGEN_LIB when that is set; else installed from the source
#      tarballs on Posit Package Manager ($FCTOOLS_PPM, default
#      https://packagemanager.posit.co/cran/latest) when it is reachable; else built from
#      the r-lib/roxygen2 v7.3.3 and cran/brew 1.0-10 sources, fetched with git. Then check
#      that it loads.
#   5. Make the state and cache folders.
#   6. List the files that agent tools write into a checkout (a notes file in the top
#      folder and a settings folder) in the repository's info/exclude, which every
#      worktree shares, so "git add -A" leaves them out. guard.sh rejects commits that
#      add them anyway.
#   7. The harness baseline <state>/main-snap: when it was not made from the tree of
#      <main> with the current snapshot.R, R version and package versions, snapshot.R runs
#      on git archive of <main> (with a worker library from make-worker-lib.sh) and the
#      result replaces main-snap. main-snap/_gate-base.txt records the tree, the hash of
#      snapshot.R and the mode (full or quick) for gate.sh.
# Every R process runs through rsafe.sh. Any failed check makes the exit status 1
# ("ABORT"): the run must not start. With --check-only a missing or stale baseline is only
# a note, because gate.sh then snapshots the base itself.

set -uo pipefail
TOOLS=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
SELF=$TOOLS/$(basename "${BASH_SOURCE[0]}")
STATE=${FCTOOLS_STATE:-${XDG_STATE_HOME:-${HOME:?}/.local/state}/fcflow-tools}
CACHE=${FCTOOLS_CACHE:-${XDG_CACHE_HOME:-${HOME:?}/.cache}/fcflow-tools}
GATES=${GATE_CACHE:-$CACHE/gates}
LIB=$STATE/lib
SNAPDIR=$STATE/main-snap
RSAFE=$TOOLS/rsafe.sh
REPO=${FCTOOLS_REPO:-/home/user/forecast}
REMOTE=https://github.com/elkronos/forecast
ID_NAME='elkronos'
ID_EMAIL='130187349+elkronos@users.noreply.github.com'
ROX_VERSION=7.3.3; ROX_GIT=https://github.com/r-lib/roxygen2; ROX_TAG=v7.3.3
BREW_VERSION=1.0-10; BREW_GIT=https://github.com/cran/brew; BREW_TAG=1.0-10
PPM=${FCTOOLS_PPM:-https://packagemanager.posit.co/cran/latest}
# The agent files kept out of every checkout, built from parts (see guard.sh).
AGENT=c'laude'
EXCLUDES=(".$AGENT/" "${AGENT^^}.md" "${AGENT^^}.local.md")

check_only=0; install_hooks=0; main_rev=main; baseline=1; quick_baseline=0; baseline_only=0
usage() { sed -n '2,/^# a note, because/p' "$SELF" | sed 's/^# \{0,1\}//' >&2; exit 2; }
while [ $# -gt 0 ]; do
  case "$1" in
    --check-only) check_only=1; shift ;;
    --install-hooks) install_hooks=1; shift ;;
    --repo) [ $# -ge 2 ] || usage; REPO=$2; shift 2 ;;
    --main) [ $# -ge 2 ] || usage; main_rev=$2; shift 2 ;;
    --no-baseline) baseline=0; shift ;;
    --quick-baseline) quick_baseline=1; shift ;;
    --baseline-only) baseline_only=1; shift ;;
    *) usage ;;
  esac
done
if [ $baseline_only -eq 1 ] && [ $baseline -eq 0 ]; then echo "bootstrap: --baseline-only and --no-baseline exclude each other" >&2; exit 2; fi

problems=0
ok()   { echo "ok    $*"; }
fail() { echo "FAIL  $*"; problems=$((problems + 1)); }
note() { echo "note  $*"; }
sha() { sha256sum "$1" 2>/dev/null | cut -d' ' -f1; }
sha12() { sha256sum "$1" 2>/dev/null | cut -c1-12; }
ident() { sed -E 's/ [0-9]+ [-+][0-9]{4}$//'; }
finish() {
  if [ $problems -gt 0 ]; then echo "bootstrap: ABORT ($problems problem(s))"; exit 1; fi
  echo "bootstrap: all checks passed"; exit 0
}
echo "bootstrap: tools $TOOLS, state $STATE, cache $CACHE, repository $REPO"

# 1. repository
if [ -d "$REPO/.git" ]; then ok "repository $REPO"
elif [ $check_only -eq 1 ] || [ $baseline_only -eq 1 ]; then fail "repository $REPO is missing"
else
  echo "bootstrap: cloning $REMOTE into $REPO"
  if git clone -q "$REMOTE" "$REPO"; then ok "cloned $REPO"; else fail "clone of $REMOTE failed"; fi
fi
if [ ! -d "$REPO/.git" ]; then echo "bootstrap: ABORT ($problems problem(s))"; exit 1; fi
GIT_COMMON=$(git -C "$REPO" rev-parse --git-common-dir)
case "$GIT_COMMON" in /*) ;; *) GIT_COMMON=$REPO/$GIT_COMMON ;; esac
HOOKS=$GIT_COMMON/hooks

# 7. harness baseline (a function, so that --baseline-only can run it alone)
baseline_step() {
  local mode=full tok=4 re="" main_c main_tree snap_sha have_tree have_sha have_mode why src wlib new rc
  [ $quick_baseline -eq 1 ] && { mode=quick; tok=2; re='^m'; }
  main_c=$(git -C "$REPO" rev-parse --verify -q "$main_rev^{commit}") || { fail "baseline: unknown commit $main_rev in $REPO"; return; }
  main_tree=$(git -C "$REPO" rev-parse "$main_c^{tree}")
  snap_sha=$(sha12 "$TOOLS/harness/snapshot.R")
  have_tree=$(sed -n 's/^tree //p' "$SNAPDIR/_gate-base.txt" 2>/dev/null)
  have_sha=$(sed -n 's/^snapshot.R //p' "$SNAPDIR/_gate-base.txt" 2>/dev/null)
  have_mode=$(sed -n 's/^mode //p' "$SNAPDIR/_gate-base.txt" 2>/dev/null); [ -n "$have_mode" ] || have_mode=full
  why=""
  if [ ! -f "$SNAPDIR/_gate-base.txt" ]; then why="there is none"
  elif [ "$have_tree" != "$main_tree" ]; then why="it is of tree ${have_tree:0:12}, $main_rev is tree ${main_tree:0:12}"
  elif [ "$have_sha" != "$snap_sha" ]; then why="it was made with another snapshot.R"
  elif [ "$have_mode" = quick ] && [ "$mode" = full ]; then why="it holds the matrices only"
  else
    # The R version and the package versions it was made with (other than the tree's own
    # package), against the R that runs now; gate.sh makes the same comparison.
    why=$("$RSAFE" -n bootstrap-baseline-setup -t 1 Rscript -e '
      a <- readRDS(file.path(commandArgs(TRUE)[1], "_run-info.rds"))
      p <- a$packages[setdiff(names(a$packages), a$package)]
      now <- vapply(names(p), function(x) tryCatch(as.character(utils::packageVersion(x)), error = function(e) NA_character_), character(1))
      bad <- names(p)[!mapply(identical, unname(p), unname(now))]
      out <- c(if (!identical(a$r_version, R.version.string)) paste("R was", a$r_version),
               if (length(bad)) paste("these package versions changed:", paste(bad, collapse = ", ")))
      cat(if (length(out)) paste(out, collapse = "; ") else "same", "\n")' "$SNAPDIR" 2> /dev/null | tail -n 1)
    why=${why% }
    case "$why" in
      same) why="" ;;
      "") why="its _run-info.rds could not be read" ;;
    esac
  fi
  if [ -z "$why" ]; then ok "baseline $SNAPDIR is of $main_rev (tree ${main_tree:0:12}, $have_mode)"; return; fi
  if [ $check_only -eq 1 ]; then note "baseline $SNAPDIR is not usable ($why); gate.sh snapshots the base itself"; return; fi
  echo "bootstrap: making the $mode baseline from $main_rev (${main_c:0:12}) because $why"
  mkdir -p "$STATE"
  src=$(mktemp -d "$STATE/baseline-src.XXXXXX"); wlib=$src-lib; new=$STATE/main-snap.new
  rm -rf "$new"
  if ! git -C "$REPO" archive "$main_c" | tar -x -C "$src"; then fail "baseline: git archive of $main_rev failed"; rm -rf "$src"; return; fi
  local e=()
  if [ $mode = full ]; then
    if ! "$RSAFE" -n bootstrap-baseline-lib -t 1 bash "$TOOLS/harness/make-worker-lib.sh" "$src" "$wlib" > "$STATE/baseline-worker-lib.log" 2>&1; then
      fail "baseline: the worker library failed, see $STATE/baseline-worker-lib.log"; rm -rf "$src" "$wlib" "$wlib-src"; return
    fi
    e=(R_LIBS="$wlib${R_LIBS:+:$R_LIBS}")
  fi
  ( cd "$STATE" && env -u HARNESS_RENAME -u HARNESS_MAP LC_ALL=C.UTF-8 "${e[@]}" "$RSAFE" -n bootstrap-baseline -t $tok \
      Rscript "$TOOLS/harness/snapshot.R" "$src" "$new" ${re:+"$re"} ) > "$STATE/baseline.log" 2>&1; rc=$?
  rm -rf "$src" "$wlib" "$wlib-src"
  if [ $rc -ne 0 ]; then
    fail "baseline: snapshot.R exit $rc, see $STATE/baseline.log (main-snap left as it was)"; rm -rf "$new"; return
  fi
  printf 'tree %s\nsnapshot.R %s\nmode %s\ncommit %s\n' "$main_tree" "$snap_sha" "$mode" "$main_c" > "$new/_gate-base.txt"
  rm -rf "$SNAPDIR" && mv "$new" "$SNAPDIR" && cp "$STATE/baseline.log" "$SNAPDIR/_logs/_bootstrap.log"
  ok "made the $mode baseline $SNAPDIR from $main_rev (tree ${main_tree:0:12}): $(grep -E '^Total:' "$SNAPDIR/_logs/_bootstrap.log" | tail -n 1)"
}
if [ $baseline_only -eq 1 ]; then baseline_step; finish; fi

# 2. repo-local identity
for k in name email; do
  want=$ID_NAME; [ $k = email ] && want=$ID_EMAIL
  cur=$(git -C "$REPO" config --local --get "user.$k")
  if [ "$cur" = "$want" ]; then ok "repo-local user.$k is $want"
  elif [ $check_only -eq 1 ]; then fail "repo-local user.$k is \"$cur\", expected \"$want\""
  else git -C "$REPO" config --local "user.$k" "$want" && ok "set repo-local user.$k to $want (was \"$cur\")"; fi
done

# 3a. effective identity in the repository and in one linked worktree
check_ident() {  # dir label
  local d=$1 lab=$2 n e a c
  n=$(git -C "$d" config --get user.name); e=$(git -C "$d" config --get user.email)
  [ "$n" = "$ID_NAME" ] && [ "$e" = "$ID_EMAIL" ] && ok "$lab: git config gives $n <$e>" \
    || fail "$lab: git config gives \"$n <$e>\", expected \"$ID_NAME <$ID_EMAIL>\""
  a=$(git -C "$d" var GIT_AUTHOR_IDENT 2>/dev/null | ident); c=$(git -C "$d" var GIT_COMMITTER_IDENT 2>/dev/null | ident)
  [ "$a" = "$ID_NAME <$ID_EMAIL>" ] && ok "$lab: author identity $a" || fail "$lab: author identity is \"$a\" (check GIT_AUTHOR_* variables)"
  [ "$c" = "$ID_NAME <$ID_EMAIL>" ] && ok "$lab: committer identity $c" || fail "$lab: committer identity is \"$c\" (check GIT_COMMITTER_* variables)"
  local hp; hp=$(git -C "$d" config --get core.hooksPath)
  [ -z "$hp" ] && ok "$lab: core.hooksPath is unset" || fail "$lab: core.hooksPath is set to \"$hp\""
}
check_ident "$REPO" "repository"
wt=$(git -C "$REPO" worktree list --porcelain | awk '/^worktree /{ n++; if (n == 2) { sub(/^worktree /, ""); print; exit } }')
if [ -n "$wt" ] && [ -d "$wt" ]; then check_ident "$wt" "worktree $wt"
else note "no linked worktree to check"; fi

# 3b. guard.sh and the hook templates against their recorded hashes, then the installed
#     hooks against the templates with this tools folder filled in.
if (cd "$TOOLS" && sha256sum --quiet -c hooks/SHA256SUMS) > /dev/null 2>&1; then
  ok "guard.sh and the hook templates match hooks/SHA256SUMS ($(sha12 "$TOOLS/guard.sh") for guard.sh)"
  templates_ok=1
else
  fail "guard.sh or a hook template differs from hooks/SHA256SUMS: $(cd "$TOOLS" && sha256sum -c hooks/SHA256SUMS 2>&1 | grep -v ': OK$' | paste -sd' ')"
  templates_ok=0
fi
render_hook() {  # name -> the hook as installed for this tools folder
  sed "s|@TOOLS@|$TOOLS|g" "$TOOLS/hooks/$1"
}
case "$TOOLS" in *"'"*|*"|"*|*"&"*|*"\\"*) fail "the tools folder $TOOLS holds a quote, a bar, an ampersand or a backslash; the hooks cannot name it"; templates_ok=0 ;; esac
for h in commit-msg pre-commit pre-push; do
  want=$(render_hook "$h" | sha256sum | cut -d' ' -f1)
  got=$(sha "$HOOKS/$h")
  if [ "$got" != "$want" ] && [ $install_hooks -eq 1 ] && [ $check_only -eq 0 ]; then
    if [ $templates_ok -eq 1 ]; then
      mkdir -p "$HOOKS"
      render_hook "$h" > "$HOOKS/.$h.new" && chmod 755 "$HOOKS/.$h.new" && mv -f "$HOOKS/.$h.new" "$HOOKS/$h"
      note "installed $h from $TOOLS/hooks"; got=$(sha "$HOOKS/$h")
    else
      fail "$h not installed: the templates do not match hooks/SHA256SUMS"
    fi
  fi
  if [ "$got" = "$want" ] && [ -x "$HOOKS/$h" ]; then ok "hook $h sha256 ${got:0:12}"
  elif [ -z "$got" ]; then fail "hook $h is missing in $HOOKS"
  elif [ ! -x "$HOOKS/$h" ]; then fail "hook $h is not executable"
  else fail "hook $h sha256 ${got:0:12} differs from the template for $TOOLS (${want:0:12})"; fi
done
# Commits are signed by a program in /tmp; a missing program makes every commit fail.
if [ "$(git -C "$REPO" config --get commit.gpgsign)" = true ]; then
  prog=$(git -C "$REPO" config --get gpg.ssh.program)
  if [ -n "$prog" ] && [ ! -x "$prog" ]; then note "commit signing is on but $prog is missing; commits will fail"; fi
fi

# 4. tools library with roxygen2
pkg_version() { sed -n 's/^Version: *//p' "$1/$2/DESCRIPTION" 2>/dev/null; }
# install_into <lib> <source>...: R CMD INSTALL each source (a tarball or a folder) in order
install_into() {
  local lib=$1 s; shift
  for s in "$@"; do
    R_LIBS="$lib${R_LIBS:+:$R_LIBS}" "$RSAFE" -n bootstrap-install -t 1 R CMD INSTALL -l "$lib" "$s" >> "$STATE/roxygen-install.log" 2>&1 || return 1
  done
}
from_ppm() {  # <lib> <download folder>
  local lib=$1 dl=$2 p v u got
  curl -fsS --max-time 20 -o /dev/null "$PPM/src/contrib/PACKAGES" 2>> "$STATE/roxygen-install.log" || return 1
  for p in "brew $BREW_VERSION" "roxygen2 $ROX_VERSION"; do
    set -- $p; got=0
    for u in "$PPM/src/contrib/$1_$2.tar.gz" "$PPM/src/contrib/Archive/$1/$1_$2.tar.gz"; do
      if curl -fsSL --max-time 300 -o "$dl/$1_$2.tar.gz" "$u" 2>> "$STATE/roxygen-install.log" && tar -tzf "$dl/$1_$2.tar.gz" > /dev/null 2>&1; then got=1; break; fi
    done
    [ $got -eq 1 ] || return 1
  done
  install_into "$lib" "$dl/brew_$BREW_VERSION.tar.gz" "$dl/roxygen2_$ROX_VERSION.tar.gz"
}
from_git() {  # <lib> <download folder>
  local lib=$1 dl=$2
  git -c advice.detachedHead=false clone -q --depth 1 --branch "$BREW_TAG" "$BREW_GIT" "$dl/brew" >> "$STATE/roxygen-install.log" 2>&1 || return 1
  git -c advice.detachedHead=false clone -q --depth 1 --branch "$ROX_TAG" "$ROX_GIT" "$dl/roxygen2" >> "$STATE/roxygen-install.log" 2>&1 || return 1
  install_into "$lib" "$dl/brew" "$dl/roxygen2"
}
if [ "$(pkg_version "$LIB" roxygen2)" != "$ROX_VERSION" ] && [ $check_only -eq 0 ]; then
  mkdir -p "$STATE"; : > "$STATE/roxygen-install.log"
  tmp=$(mktemp -d "$STATE/lib.new.XXXXXX"); dl=$(mktemp -d "$STATE/lib.dl.XXXXXX")
  how=""
  if [ -n "${FCTOOLS_ROXYGEN_LIB:-}" ]; then
    if [ "$(pkg_version "$FCTOOLS_ROXYGEN_LIB" roxygen2)" = "$ROX_VERSION" ] && [ -d "$FCTOOLS_ROXYGEN_LIB/brew" ]; then
      cp -a "$FCTOOLS_ROXYGEN_LIB/brew" "$FCTOOLS_ROXYGEN_LIB/roxygen2" "$tmp/" && how="copied from $FCTOOLS_ROXYGEN_LIB"
    else
      note "FCTOOLS_ROXYGEN_LIB=$FCTOOLS_ROXYGEN_LIB holds no roxygen2 $ROX_VERSION with brew; installing instead"
    fi
  fi
  if [ -z "$how" ]; then
    if from_ppm "$tmp" "$dl"; then how="installed from $PPM"
    else
      note "Posit Package Manager ($PPM) is not reachable or lacks the tarballs; building from the git sources"
      rm -rf "$tmp" "$dl"; tmp=$(mktemp -d "$STATE/lib.new.XXXXXX"); dl=$(mktemp -d "$STATE/lib.dl.XXXXXX")
      if from_git "$tmp" "$dl"; then how="built from $ROX_GIT $ROX_TAG and $BREW_GIT $BREW_TAG"; fi
    fi
  fi
  if [ -n "$how" ] && [ "$(pkg_version "$tmp" roxygen2)" = "$ROX_VERSION" ] && [ "$(pkg_version "$tmp" brew)" = "$BREW_VERSION" ]; then
    rm -rf "$LIB" && mv "$tmp" "$LIB" && note "roxygen2 $ROX_VERSION and brew $BREW_VERSION $how into $LIB"
  else
    fail "could not install roxygen2 $ROX_VERSION into $LIB, see $STATE/roxygen-install.log"
    rm -rf "$tmp"
  fi
  rm -rf "$dl"
fi
if [ "$(pkg_version "$LIB" roxygen2)" = "$ROX_VERSION" ]; then
  v=$("$RSAFE" -n bootstrap-roxygen -t 1 Rscript -e "suppressPackageStartupMessages(library(roxygen2, lib.loc = c('$LIB', .libPaths()))); cat(as.character(packageVersion('roxygen2')))" 2>&1 | tail -n 1)
  [ "$v" = "$ROX_VERSION" ] && ok "roxygen2 $v loads from $LIB" || fail "roxygen2 in $LIB does not load: $v"
else
  fail "roxygen2 in $LIB is \"$(pkg_version "$LIB" roxygen2)\", expected $ROX_VERSION"
fi

# 5. state and cache folders
if [ $check_only -eq 0 ]; then mkdir -p "$STATE/pool" "$STATE/log" "$GATES"; fi
[ -d "$GATES" ] && ok "gate cache $GATES" || fail "gate cache $GATES is missing"
[ -d "$STATE/pool" ] && ok "rsafe.sh pool $STATE/pool" || fail "rsafe.sh pool $STATE/pool is missing"

# 6. local excludes for files that agent tools write into a checkout
EXCL=$GIT_COMMON/info/exclude
for pat in "${EXCLUDES[@]}"; do
  if grep -qxF -- "$pat" "$EXCL" 2>/dev/null; then ok "info/exclude lists $pat"
  elif [ $check_only -eq 1 ]; then note "info/exclude does not list $pat (guard.sh still rejects a commit that adds it)"
  else
    mkdir -p "$(dirname "$EXCL")"
    [ -s "$EXCL" ] && [ -n "$(tail -c 1 "$EXCL")" ] && echo >> "$EXCL"
    printf '%s\n' "$pat" >> "$EXCL" && ok "added $pat to $EXCL"
  fi
done

# 7. harness baseline
if [ $baseline -eq 1 ]; then baseline_step
else note "baseline step skipped (--no-baseline)"; fi
finish
