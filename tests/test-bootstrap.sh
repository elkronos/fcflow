#!/usr/bin/env bash
# Tests for bootstrap.sh on a throwaway clone of a local repository, with the state and
# cache folders in <workdir>. The baseline step is skipped here (test-gate.sh runs it).
# Usage: test-bootstrap.sh <workdir> <source repo> [<roxygen lib>]
#   <roxygen lib>  a library that holds roxygen2 7.3.3 and brew, copied into the state
#                  folder (FCTOOLS_ROXYGEN_LIB). Without it bootstrap.sh installs them from
#                  Posit Package Manager or from the git sources, which takes a few minutes.
# R processes take their tokens from the caller's rsafe.sh pool (RSAFE_POOL_DIR, else the
# caller's <state>/pool), so the test counts against the machine-wide pool.
set -uo pipefail
TOOLS=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
WORK=${1:?workdir}; SRC=${2:?source repo}; ROXLIB=${3:-}
B=$TOOLS/bootstrap.sh
export RSAFE_POOL_DIR=${RSAFE_POOL_DIR:-${FCTOOLS_STATE:-${XDG_STATE_HOME:-$HOME/.local/state}/fcflow-tools}/pool}
export FCTOOLS_STATE=$WORK/state FCTOOLS_CACHE=$WORK/cache
unset GATE_CACHE FCTOOLS_REPO
if [ -n "$ROXLIB" ]; then export FCTOOLS_ROXYGEN_LIB=$ROXLIB; else unset FCTOOLS_ROXYGEN_LIB; fi
# The agent files that bootstrap.sh lists in info/exclude, built from parts (see guard.sh).
AGENT=c'laude'; NOTES=${AGENT^^}.md; LOCAL_NOTES=${AGENT^^}.local.md; SETTINGS=.$AGENT
rm -rf "$WORK"; mkdir -p "$WORK"
git clone -q "$SRC" "$WORK/repo" || exit 2
R=$WORK/repo
pass=0; fail=0
ok()  { pass=$((pass + 1)); echo "ok    $1"; }
bad() { fail=$((fail + 1)); echo "FAIL  $1"; sed 's/^/      /' "$WORK/out" | grep -E 'FAIL|ABORT' | head -6; }
expect() {  # want(pass|abort) name regex command...
  local want=$1 name=$2 why=$3; shift 3
  if "$@" > "$WORK/out" 2>&1; then got=pass; else got=abort; fi
  if [ "$got" != "$want" ]; then bad "$want expected, got $got: $name"; return; fi
  if [ -n "$why" ] && ! grep -qE -- "$why" "$WORK/out"; then bad "$want, but output lacks /$why/: $name"; return; fi
  ok "$want: $name"
}
git -C "$R" config --local --unset user.name 2>/dev/null; git -C "$R" config --local --unset user.email 2>/dev/null

expect abort "check-only on a fresh clone: no local identity, no hooks" "repo-local user.email is \"\".*|hook commit-msg" "$B" --repo "$R" --check-only --no-baseline
if [ -z "$(git -C "$R" config --local --get user.email)" ]; then ok "check-only changed nothing"; else bad "check-only set the identity"; fi
[ ! -e "$WORK/state/lib" ] && [ ! -e "$WORK/cache" ] && ok "check-only made no state or cache folder" || bad "check-only made folders"
expect abort "without --install-hooks the missing hooks stop the run" "hook pre-push sha256|hook pre-push is missing|differs" "$B" --repo "$R" --no-baseline
if [ "$(git -C "$R" config --local --get user.email)" = "130187349+elkronos@users.noreply.github.com" ]; then ok "repo-local identity set"; else bad "identity not set"; fi
grep -qE "roxygen2 7.3.3 loads from $WORK/state/lib" "$WORK/out" && ok "roxygen2 7.3.3 in the state library ($(grep -E 'note +roxygen2 7.3.3 and brew' "$WORK/out" | sed 's/^note *//'))" \
  || { bad "roxygen2 not in the state library"; tail -n 20 "$WORK/state/roxygen-install.log" 2>/dev/null | sed 's/^/      /'; }
[ -d "$WORK/cache/gates" ] && [ -d "$WORK/state/pool" ] && ok "the gate cache and the pool folder are in the cache and state folders" || bad "cache or state folders missing"
expect pass "--install-hooks installs them and all checks pass" "all checks passed" "$B" --repo "$R" --install-hooks --no-baseline
grep -qxF "G='$TOOLS/guard.sh'" "$R/.git/hooks/commit-msg" && grep -qxF "G='$TOOLS/guard.sh'" "$R/.git/hooks/pre-commit" \
  && ok "the installed hooks name the guard.sh of this tools folder" || bad "the installed hooks name another guard.sh: $(grep '^G=' "$R/.git/hooks/commit-msg")"
grep -q '@TOOLS@' "$R/.git/hooks/commit-msg" && bad "the placeholder is left in the installed hook" || ok "no placeholder left in the installed hooks"
n_ex=$(grep -cxF -e "$SETTINGS/" -e "$NOTES" -e "$LOCAL_NOTES" "$R/.git/info/exclude")
[ "$n_ex" -eq 3 ] && ok "info/exclude lists the 3 agent file patterns" || bad "info/exclude has $n_ex of the 3 patterns"
expect pass "second run passes and changes nothing" "repo-local user.email is 130187349" "$B" --repo "$R" --no-baseline
grep -q "info/exclude lists $NOTES" "$WORK/out" && [ "$(grep -cxF "$NOTES" "$R/.git/info/exclude")" -eq 1 ] && ok "a second run adds no duplicate exclude line" || bad "exclude lines duplicated or not reported"
grep -q "roxygen-install\|installed from\|built from\|copied from" "$WORK/out" && bad "the second run installed roxygen2 again" || ok "the second run reuses the state library"
mkdir -p "$R/$SETTINGS"; printf '{}\n' > "$R/$SETTINGS/settings.local.json"; printf 'notes\n' > "$R/$NOTES"
[ -z "$(git -C "$R" status --porcelain)" ] && ok "git status leaves out the agent files" || bad "git status shows: $(git -C "$R" status --porcelain | tr '\n' ' ')"
rm -rf "$R/$SETTINGS" "$R/$NOTES"
printf '\n# edited\n' >> "$R/.git/hooks/pre-push"
expect abort "an edited hook stops the run" "hook pre-push sha256 .* differs" "$B" --repo "$R" --no-baseline
expect pass "--install-hooks restores it" "installed pre-push" "$B" --repo "$R" --install-hooks --no-baseline
git -C "$R" config core.hooksPath /tmp/elsewhere
expect abort "core.hooksPath set stops the run" "core.hooksPath is set" "$B" --repo "$R" --no-baseline
git -C "$R" config --unset core.hooksPath
expect abort "a wrong author in the environment stops the run" "author identity is" env GIT_AUTHOR_EMAIL=someone@example.com "$B" --repo "$R" --no-baseline
git -C "$R" worktree add -q "$WORK/wt" -b bs-wt 2>/dev/null
git -C "$R" config extensions.worktreeConfig true
git -C "$WORK/wt" config --worktree user.email someone@example.com
expect abort "a worktree with another identity stops the run" "worktree .*git config gives" "$B" --repo "$R" --no-baseline
git -C "$WORK/wt" config --worktree --unset user.email
expect pass "worktree fixed" "worktree .*committer identity" "$B" --repo "$R" --no-baseline
chmod -x "$R/.git/hooks/commit-msg"
expect abort "a hook that is not executable stops the run" "not executable" "$B" --repo "$R" --no-baseline
chmod +x "$R/.git/hooks/commit-msg"

# A second copy of the tools: its hooks name its own guard.sh, and a template or guard.sh
# that differs from hooks/SHA256SUMS is never installed.
T2=$WORK/tools2; mkdir -p "$T2"; (cd "$TOOLS" && tar --exclude=.git -cf - .) | tar -xf - -C "$T2"
expect abort "the hooks of another tools folder differ" "hook commit-msg sha256 .* differs from the template for $T2" "$T2/bootstrap.sh" --repo "$R" --no-baseline
expect pass "--install-hooks from the other tools folder" "installed commit-msg" "$T2/bootstrap.sh" --repo "$R" --install-hooks --no-baseline
grep -qxF "G='$T2/guard.sh'" "$R/.git/hooks/commit-msg" && ok "the hooks now name $T2/guard.sh" || bad "the hooks do not name the second copy"
printf '# edited\n' >> "$T2/hooks/pre-commit"
expect abort "an edited template stops the run" "differs from hooks/SHA256SUMS" "$T2/bootstrap.sh" --repo "$R" --no-baseline
expect abort "an edited template is not installed" "pre-commit not installed: the templates do not match" "$T2/bootstrap.sh" --repo "$R" --no-baseline --install-hooks
sed -i '$d' "$T2/hooks/pre-commit"; printf '# edited\n' >> "$T2/guard.sh"
expect abort "an edited guard.sh stops the run" "guard.sh or a hook template differs from hooks/SHA256SUMS: guard.sh: FAILED" "$T2/bootstrap.sh" --repo "$R" --no-baseline
expect pass "the first tools folder installs its hooks again" "installed commit-msg" "$B" --repo "$R" --install-hooks --no-baseline

echo "passed $pass, failed $fail"
[ $fail -eq 0 ]
