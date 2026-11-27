# Development tools for elkronos/forecast

This orphan branch (`tools`) holds the scripts that the development runs of the
forecast repository use: the rename to fcflow, the cached gate, the commit
guard and its hooks, the R process pool, the results-equivalence harness and
their tests. It shares no history with `main` and is never merged into it.

Each script finds the tools folder from its own location, so the branch can be
checked out anywhere, for example as a worktree of the repository:

```sh
git -C /home/user/forecast worktree add ~/fcflow-tools tools
~/fcflow-tools/bootstrap.sh --install-hooks
```

## Files

| File | Purpose |
|---|---|
| `bootstrap.sh` | Prepares and checks a machine before a run: clone, identity, hooks, roxygen2 7.3.3, state and cache folders, local excludes, harness baseline |
| `guard.sh` | Authorship and wording guard: commit messages, staged lines, audits of commit ranges, prose files |
| `hooks/` | Templates of the `commit-msg`, `pre-commit` and `pre-push` hooks, and `SHA256SUMS` of the templates and `guard.sh` |
| `rsafe.sh` | Runs an R command under a memory cap with tokens from a machine-wide pool |
| `gate.sh` | The cached gate of a package tree: worker library, suite, harness, R CMD check, dupdefs, pkgdown index, guard audit |
| `merge-lane.sh` | Merges a lane branch into the run branch, then runs the gate |
| `rename.R`, `rename-map.tsv` | Rewrites modeltime names to fcflow names (the map is frozen) |
| `convert-branch.sh` | Carries a branch started before the rename onto the renamed main |
| `news.R` | Merges NEWS fragments into the development section of NEWS.md |
| `dupdefs.R` | Lists functions defined more than once across R/ |
| `pkgdown-index.R` | Checks that every export is in `_pkgdown.yml` or is internal |
| `harness/` | `snapshot.R`, `compare.R`, the scenarios and matrices, `show.R`, `run-tests.R` and `make-worker-lib.sh`; see `harness/README.md` |
| `tests/` | One test script per tool |

The usage of each script is in its header.

## Folders and environment variables

Nothing that a run writes goes into the tools folder. State and cache live in
two folders under the home folder by default:

| Variable | Default | Holds |
|---|---|---|
| `FCTOOLS_STATE` | `${XDG_STATE_HOME:-$HOME/.local/state}/fcflow-tools` | `pool/` and `log/rsafe.log` of rsafe.sh, `lib/` (roxygen2 7.3.3 and brew), `main-snap/` (the harness baseline) |
| `FCTOOLS_CACHE` | `${XDG_CACHE_HOME:-$HOME/.cache}/fcflow-tools` | `gates/`, the gate cache with its harness snapshots |
| `FCTOOLS_REPO` | `/home/user/forecast` | The repository that bootstrap.sh, gate.sh (for a plain copy) and convert-branch.sh use when no `--repo` is given |

Narrower variables override a part of these: `GATE_CACHE` (the gate cache
folder), `RSAFE_POOL_DIR` and `RSAFE_LOG` (the pool and the log of rsafe.sh).
bootstrap.sh also reads `FCTOOLS_ROXYGEN_LIB` (a library that already holds
roxygen2 7.3.3 and brew, copied instead of installing) and `FCTOOLS_PPM` (the
Posit Package Manager repository, default
`https://packagemanager.posit.co/cran/latest`).

The rsafe.sh pool counts R processes for the whole machine only when every
caller uses the same pool folder, so keep `FCTOOLS_STATE` (or
`RSAFE_POOL_DIR`) the same for every agent of a run.

## What bootstrap.sh rebuilds

The branch carries sources only. bootstrap.sh makes the rest on each machine:

- the hooks in the repository's hooks folder, from the templates with the
  absolute path of this tools folder filled in (`--install-hooks`);
- roxygen2 7.3.3 in `<state>/lib`: from Posit Package Manager when it is
  reachable, else built from the r-lib/roxygen2 v7.3.3 and cran/brew 1.0-10
  sources fetched with git;
- the harness baseline `<state>/main-snap`: snapshot.R on `git archive main`,
  about 4 minutes with 4 R tokens (`--quick-baseline`: the four matrices
  only, about 1 minute; `--no-baseline` skips the step);
- the state and cache folders, and the agent files in `info/exclude`.

Worker libraries are made by gate.sh (and by bootstrap.sh for the baseline)
with `harness/make-worker-lib.sh` when they are needed.

## Changing the tools

- Every R process goes through `rsafe.sh`.
- No file may contain the words that guard.sh rejects (tool and company
  names, attribution trailer keys, the session link host). Write patterns with
  a bracket class, such as `c[l]aude`, and build test strings from parts,
  such as `TOOL=C'laude'`, as `guard.sh` and `tests/test-guard.sh` do. The
  hooks check the tools branch like any other branch.
- After a change to `guard.sh` or a hook template, record the new hashes and
  install the hooks again:

  ```sh
  sha256sum guard.sh hooks/commit-msg hooks/pre-commit hooks/pre-push > hooks/SHA256SUMS
  ./bootstrap.sh --install-hooks
  ```

  bootstrap.sh refuses to install hooks from templates that differ from
  `hooks/SHA256SUMS`, and fails while `guard.sh` differs from it.
- A change to the harness scripts changes the gate's cache key and makes the
  baseline stale; bootstrap.sh then rebuilds it.

## Tests

Each test works in the folder given as its first argument, which it empties
first, and uses throwaway clones of the repository. Point the state at a
temporary folder and keep the machine pool, for example:

```sh
T=<tools>; S=$(mktemp -d)
export RSAFE_POOL_DIR=${FCTOOLS_STATE:-$HOME/.local/state/fcflow-tools}/pool FCTOOLS_STATE=$S/state FCTOOLS_CACHE=$S/cache
main=$(git -C /home/user/forecast rev-parse main)
$T/tests/test-rsafe.sh $S/rsafe                                   # private pool, about 30 s
$T/tests/test-guard.sh $S/guard /home/user/forecast $main         # about 1 min
$T/tests/test-bootstrap.sh $S/bootstrap /home/user/forecast [<roxygen lib>]
$T/tests/test-merge-lane.sh $S/merge-lane /home/user/forecast $main
$T/tests/test-gate.sh $S/gate /home/user/forecast $main           # about 9 min
$T/tests/test-rename.sh $S/rename /home/user/forecast <pre-rename main> <branch from it>
```

`test-rename.sh` needs a branch that started from the given main and is not
merged into it (run 1 used main at 7ae1be1 with the c0-ci branch). The test
clones the repository, so the branch must be a local branch there or a
commit: since c0-ci was merged, only `origin/c0-ci` is left, and run 2 passed
its commit (`7ae1be1 a14ef72`). Run one test that starts R processes at a
time.
