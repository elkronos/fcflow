#!/usr/bin/env bash
# Usage: make-worker-lib.sh <tree> <libdir>
#
# Installs the R package in <tree> (its name read from DESCRIPTION) into a
# fresh <libdir>, so that parallel workers, which load the installed package
# and not the load_all() copy, run the same code as the tree. Works for a git
# worktree (tracked and untracked files that are not ignored) and for a plain
# directory such as a `git archive` copy.
#
# Fresh libraries only: <libdir> is emptied first and must then hold exactly
# the tree's package, so an old install (for example modeltime next to fcflow
# after the rename) can never make the workers pass. To protect other
# libraries, the script only empties a directory that does not exist, is
# empty, or was made by this script (it holds .worker-lib).
#
# Run it under rsafe.sh (one token) or with ulimit -v set; R CMD INSTALL
# starts one R process.
set -euo pipefail
[ $# -eq 2 ] || { sed -n '2,18p' "$0" | sed 's/^# \{0,1\}//' >&2; exit 2; }
tree=$(cd "$1" && pwd)
lib=$2
[ -f "$tree/DESCRIPTION" ] || { echo "make-worker-lib: $tree has no DESCRIPTION" >&2; exit 2; }
pkg=$(sed -n 's/^Package:[[:space:]]*//p' "$tree/DESCRIPTION" | head -n 1 | tr -d '[:space:]')
version=$(sed -n 's/^Version:[[:space:]]*//p' "$tree/DESCRIPTION" | head -n 1 | tr -d '[:space:]')
[ -n "$pkg" ] || { echo "make-worker-lib: no Package field in $tree/DESCRIPTION" >&2; exit 2; }

if [ -e "$lib" ]; then
  [ -d "$lib" ] || { echo "make-worker-lib: $lib exists and is not a directory" >&2; exit 2; }
  if [ -n "$(ls -A "$lib")" ] && [ ! -f "$lib/.worker-lib" ]; then
    echo "make-worker-lib: refusing to empty $lib: it is not empty and was not made by this script" >&2
    exit 2
  fi
fi

src="${lib%/}-src"
rm -rf "$src"; mkdir -p "$src"
if git -C "$tree" rev-parse --is-inside-work-tree >/dev/null 2>&1 && \
   [ "$(git -C "$tree" rev-parse --show-toplevel)" = "$tree" ]; then
  (cd "$tree" && git ls-files -co --exclude-standard | grep -v '^tests/\|^vignettes/\|^pkgdown/\|^man/' | tar -cf - -T -) | tar -xf - -C "$src"
  head=$(git -C "$tree" rev-parse -q --verify HEAD || echo "(no commits)")
  dirty=$(git --no-optional-locks -C "$tree" status --porcelain -- R DESCRIPTION NAMESPACE)
  origin="git $head${dirty:+ (with uncommitted changes)}"
else
  (cd "$tree" && tar -cf - --exclude=./.git --exclude=./tests --exclude=./vignettes --exclude=./pkgdown --exclude=./man .) | tar -xf - -C "$src"
  origin="plain copy"
fi

rm -rf "$lib"; mkdir -p "$lib"
R CMD INSTALL --no-docs --no-multiarch -l "$lib" "$src"
rm -rf "$src"

# The library must hold the tree's package and nothing else.
mapfile -t found < <(cd "$lib" && for d in */; do [ -f "$d/DESCRIPTION" ] && echo "${d%/}"; done)
if [ "${#found[@]}" -ne 1 ] || [ "${found[0]}" != "$pkg" ]; then
  echo "make-worker-lib: $lib holds [${found[*]}], expected only $pkg" >&2
  exit 1
fi
inst_version=$(sed -n 's/^Version:[[:space:]]*//p' "$lib/$pkg/DESCRIPTION" | head -n 1 | tr -d '[:space:]')
if [ "$inst_version" != "$version" ]; then
  echo "make-worker-lib: installed $pkg $inst_version, the tree has $version" >&2
  exit 1
fi
rsum=$(cd "$tree" && find R -type f -name '*.[Rr]' -print0 | sort -z | xargs -0 sha256sum | sha256sum | cut -c1-16)
printf 'package: %s\nversion: %s\ntree: %s\norigin: %s\nR sources sha256: %s\nbuilt: %s\n' \
  "$pkg" "$version" "$tree" "$origin" "$rsum" "$(date -u +%Y-%m-%dT%H:%M:%SZ)" > "$lib/.worker-lib"

# Other libraries that workers could reach when R_LIBS is not set: warn about
# any copy of this package or of its old or new name there.
others=$(R_LIBS= R_LIBS_USER= Rscript --vanilla -e '
  pk <- commandArgs(TRUE)
  ip <- installed.packages(lib.loc = .libPaths())
  hit <- ip[ip[, "Package"] %in% pk, c("Package", "LibPath", "Version"), drop = FALSE]
  if (nrow(hit)) cat(sprintf("%s %s in %s", hit[, 1], hit[, 3], hit[, 2]), sep = "\n")' "$pkg" modeltime fcflow 2>/dev/null || true)
if [ -n "$others" ]; then
  echo "make-worker-lib: warning: other installs outside $lib (workers load them when R_LIBS is not set):" >&2
  printf '  %s\n' "$others" >&2
fi
echo "Installed $pkg $version from $tree into $lib"
