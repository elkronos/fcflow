#!/usr/bin/env bash
# Tests for guard.sh and the hook wrappers in a throwaway git repository.
# Usage: test-guard.sh <workdir> [<repo with main history> <main sha> [<extra range>...]]
#   Replays every commit message of <main sha> (and of each extra range, such as
#   <main sha>..c0-ci) through the real commit-msg and pre-commit hooks, then runs the
#   accept and reject cases below. Prints one line per case and a total; exit 1 on any failure.
set -uo pipefail
TOOLS=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
WORK=${1:?workdir}; SRC=${2:-}; MAIN=${3:-}; shift $(( $# < 3 ? $# : 3 ))
EXTRA=("$@")
ID_NAME=elkronos; ID_EMAIL=130187349+elkronos@users.noreply.github.com
EM=$(printf '\342\200\224')
# The words that the guard rejects, built from parts so that this file passes the guard
# itself (see guard.sh). The regular expressions below use bracket classes (c[l]aude).
TOOL=C'laude'; TOOL_LC=c'laude'; TOOL_UC=C'LAUDE'; AN=a'nthropic'
NOTES=${TOOL_UC}.md                  # the agent notes file
CO_KEY=Co-'Authored-By'              # the attribution trailer key
SESS_KEY=${TOOL}-'Session'
SESS_ID=session_'01AbCdEf'
LINK=https://${TOOL_LC}.ai/code/session_'01AbCdEfGhIjKlMnOpQrStUv'
GEN=Generate'd'                      # "$GEN with", "$GEN by"
ASST=as'sistant'
N_CHAT=Cha'tG'PT; N_COPI=Co'pilot'; N_G5=G'PT-5'; N_OAI=Open'AI'; N_OAI_LC=open'ai'
N_GEM=Gem'ini'; N_GW=g'pt'; N_GTOOLS=g'ptools'
MDASH='&m''dash;'; H8212='&#''8212;'; U2014='\u''2014'; U8='\U''00002014'
export CO_KEY

rm -rf "$WORK"; mkdir -p "$WORK"; cd "$WORK" || exit 2
git init -q -b main repo; cd repo || exit 2
git config user.name "$ID_NAME"; git config user.email "$ID_EMAIL"; git config commit.gpgsign false
# The hooks are templates: fill in this tools folder as bootstrap.sh --install-hooks does,
# so a working copy of the tools tests its own guard.sh.
for h in commit-msg pre-commit pre-push; do sed "s|@TOOLS@|$TOOLS|g" "$TOOLS/hooks/$h" > ".git/hooks/$h"; done
chmod +x .git/hooks/commit-msg .git/hooks/pre-commit .git/hooks/pre-push
grep -q "^G='$TOOLS/guard.sh'$" .git/hooks/commit-msg || { echo "the commit-msg template has no G='@TOOLS@/guard.sh' line"; exit 2; }
unset GIT_AUTHOR_NAME GIT_AUTHOR_EMAIL GIT_COMMITTER_NAME GIT_COMMITTER_EMAIL

pass=0; fail=0
ok()  { pass=$((pass + 1)); echo "ok    $1"; }
bad() { fail=$((fail + 1)); echo "FAIL  $1"; [ -s "$WORK/last.err" ] && sed 's/^/      /' "$WORK/last.err" | head -12; }
# expect accept "name" command...
# expect reject "name" "<regex the output must match>" command...
# A rejection only counts when the output names the expected reason, so a commit that
# fails for another reason (nothing staged, a typo in the test) is reported as a failure.
expect() {
  local want=$1 name=$2 why=""; shift 2
  if [ "$want" = reject ]; then why=$1; shift; fi
  if "$@" > "$WORK/last.err" 2>&1; then got=accept; else got=reject; fi
  if [ "$got" != "$want" ]; then bad "$want expected, got $got: $name"; return; fi
  if [ "$want" = reject ] && ! grep -qE -- "$why" "$WORK/last.err"; then bad "rejected, but not for /$why/: $name"; return; fi
  ok "$want: $name"
  if [ "$want" = reject ] && [ -n "${SHOW:-}" ]; then sed 's/^/      /' "$WORK/last.err" | head -8; fi
}
reset_index() { git reset -q --hard HEAD 2>/dev/null; git clean -qfd; }
msgfile() { printf '%s\n' "$1" > "$WORK/msg.txt"; echo "$WORK/msg.txt"; }

# A small package-like tree as the first commit.
mkdir -p R man vignettes tests/testthat
printf '# %s by roxygen2: do not edit by hand\n\nexport(f)\n' "$GEN" > NAMESPACE
printf '%% %s by roxygen2: do not edit by hand\n\\name{f}\n' "$GEN" > man/f.Rd
printf "#' A function\n#' @export\nf <- function(x) x\n" > R/f.R
printf '# pkg (development version)\n\n- First entry.\n' > NEWS.md
printf -- '---\ntitle: "Intro"\n---\n\nSome text.\n\n```{r}\nx <- 1\n```\n' > vignettes/intro.Rmd
printf "#' @param clean_names Uses \`janitor::clean_names()\` to process the names and improve robustness\ng <- function() 1\n" > R/old.R
git add -A
expect accept "initial commit of a small tree" git commit -q -m "Add a small package tree"

# 1. Every commit message already on main (and in the extra ranges) passes both hooks.
if [ -n "$SRC" ]; then
  for range in "$MAIN" "${EXTRA[@]}"; do
    n=0; nf=0
    for c in $(git -C "$SRC" rev-list "$range"); do
      n=$((n + 1))
      git -C "$SRC" log -1 --format=%B "$c" > "$WORK/replay.txt"
      if ! git commit -q --allow-empty -F "$WORK/replay.txt" > "$WORK/last.out" 2> "$WORK/last.err"; then
        nf=$((nf + 1)); echo "      rejected $c:"; sed 's/^/        /' "$WORK/last.err" | head -8
      fi
    done
    if [ $nf -eq 0 ]; then ok "accept: all $n commit messages of $range"; else bad "$nf of $n commit messages of $range rejected"; fi
  done
fi

# 2. Messages.
expect reject "trailer $CO_KEY" "trailer line|attribution" git commit -q --allow-empty -F "$(msgfile "Add a test

Body text.

$CO_KEY: Someone <someone@example.com>")"
expect reject "trailer Signed-off-by in the middle of the body" "trailer line" git commit -q --allow-empty -F "$(msgfile "Add a test

Signed-off-by: elkronos <$ID_EMAIL>

More body text after it.")"
expect reject "trailer $SESS_KEY" "trailer line" git commit -q --allow-empty -F "$(msgfile "Add a test

$SESS_KEY: https://example.com/code/$SESS_ID")"
expect reject "generic trailer block parsed by git (Reviewed: yes)" "git reads the last paragraph" git commit -q --allow-empty -F "$(msgfile "Add a test

Body text.

Reviewed: yes")"
expect accept "a colon line inside the body is not a trailer" git commit -q --allow-empty -F "$(msgfile "Time the workflows

workflows: fast models 20.6 to 16.0 s
levels: calibration by id 5.8 s to 1.1 s

The rest of the body.")"
expect reject "banned word in message (leverage)" "banned word .leverage" git commit -q --allow-empty -m "Leverage the cached gate for merges"
expect reject "banned word in message body (robust)" "banned word .robust" git commit -q --allow-empty -F "$(msgfile "Keep the forecast stable

This makes the loop more robust.")"
expect reject "tool mention in message ($GEN with)" "attribution .*generate[d] with" git commit -q --allow-empty -F "$(msgfile "Add a test

$GEN with a tool.")"
expect reject "robot emoji in message" "robot emoji" git commit -q --allow-empty -m "Add a test $(printf '\360\237\244\226')"
expect reject "em dash in message" "em dash" git commit -q --allow-empty -m "Add a test ${EM} with a note"
expect reject "\"---\" between words in a message" "markdown renders as an em dash" git commit -q --allow-empty -m "Clean up --- keep it short"
expect reject "$MDASH in a message" "HTML entity" git commit -q --allow-empty -m "Clean up $MDASH keep it short"
expect accept "a --- line alone in a message body is not a dash" git commit -q --allow-empty -F "$(msgfile "Split the notes

---

Second part.")"
expect reject "AI in a message" "attribution .*\"ai\"" git commit -q --allow-empty -m "Refactor the loop with AI help"
expect reject "AI-assisted in a message" "attribution .*\"ai\"" git commit -q --allow-empty -m "Tidy code (AI-assisted)"
expect reject "$N_CHAT in a message" "attribution .*c[h]at[g]pt" git commit -q --allow-empty -m "Draft the docs with $N_CHAT"
expect reject "$N_COPI in a message" "attribution .*c[o]pilot" git commit -q --allow-empty -m "Use GitHub $N_COPI suggestions for the tests"
expect reject "$N_G5 in a message" "attribution .*g[p]t-5" git commit -q --allow-empty -m "Write tests with $N_G5"
expect reject "$N_OAI in a message body" "attribution .*o[p]enai" git commit -q --allow-empty -F "$(msgfile "Add a test

Checked against an $N_OAI model.")"
expect reject "$N_GEM in a message" "attribution .*g[e]mini" git commit -q --allow-empty -m "Review the docs with $N_GEM"
expect accept "words that hold ai or $N_GW are fine (maintain, said, $N_GTOOLS)" git commit -q --allow-empty -m "Maintain the said $N_GTOOLS wrapper"
s71=$(printf 'Add %067d' 0); s72=$(printf 'Add %068d' 0)
expect accept "subject of ${#s71} characters" git commit -q --allow-empty -m "$s71"
expect reject "subject of ${#s72} characters" "subject has 72 characters" git commit -q --allow-empty -m "$s72"
# git keeps "#" lines written with -m or -F (cleanup=whitespace, or verbatim here), so the
# hook checks them as the subject and body that git stores.
expect accept "a # line written with -F is stored as the subject and checked (clean)" git commit -q --allow-empty --cleanup=verbatim -F "$(msgfile "# only a comment")"
expect reject "empty subject: the editor left only git's template" "subject line is empty" env GIT_EDITOR=true git commit -q --allow-empty
expect accept "a #12 line in the body is checked, not dropped (clean)" git commit -q --allow-empty -F "$(msgfile "Fix the count

#12 counted twice.")"
expect reject "a #12 line with a banned word is caught" "banned word .seamless" git commit -q --allow-empty --cleanup=verbatim -F "$(msgfile "Fix the count

#12 was a seamless change.")"

# Without an editor git keeps a scissors line and "#" lines (cleanup=whitespace).
SC='# ------------------------ >8 ------------------------'
expect reject "-m: trailers after a typed scissors line are stored, so they are caught" "trailer line" git commit -q --allow-empty -m "Update the readme" -m "$SC
$CO_KEY: $TOOL <noreply@$AN.com>
$SESS_KEY: $LINK"
expect reject "-m: a # line naming a tool is stored, so it is caught" "attribution .*generate[d] with" git commit -q --allow-empty -m "Update the readme again" -m "# $GEN with $TOOL Code (https://$TOOL_LC.com/$TOOL_LC-code)"
expect reject "-F: a # line holding a trailer is stored, so it is caught" "c[o]-authored-by" git commit -q --allow-empty -F "$(msgfile "Update the readme

# $CO_KEY: Someone <someone@example.com>")"
expect reject "-m: git's scissors and explanation typed by hand do not hide a trailer above them" "trailer line" git commit -q --allow-empty -m "Update the readme" -m "$CO_KEY: X <x@example.com>" -m "$SC
# Do not modify or remove the line above."

# Editor path: template comments and the verbose diff after the scissors line.
cat > "$WORK/editor.sh" <<'ED'
#!/bin/sh
f=$1; { printf 'Edit the intro text\n\nPlain body.\n'; cat "$f"; } > "$f.new" && mv "$f.new" "$f"
ED
chmod +x "$WORK/editor.sh"
cat > "$WORK/editor-trailer.sh" <<'ED'
#!/bin/sh
f=$1; { printf 'Edit the intro text\n\nPlain body.\n\n%s: X <x@example.com>\n' "$CO_KEY"; cat "$f"; } > "$f.new" && mv "$f.new" "$f"
ED
chmod +x "$WORK/editor-trailer.sh"
printf 'Plain text.\n' > vignettes/notes.md; git add vignettes/notes.md
expect reject "editor: a trailer typed above git's template is stored, so it is caught" "trailer line" env GIT_EDITOR="$WORK/editor-trailer.sh" git commit -q -v
expect accept "editor message with template comments and -v diff" env GIT_EDITOR="$WORK/editor.sh" git commit -q -v
printf 'More text.\n' >> vignettes/notes.md; git add vignettes/notes.md
expect accept "editor with cleanup=scissors: git's cut line and the status below it" env GIT_EDITOR="$WORK/editor.sh" git commit -q --cleanup=scissors

# -F of a file that holds git's editor text (for example a reused .git/COMMIT_EDITMSG):
# without an editor git keeps the "#" lines, so they are checked (git runs the hook with
# GIT_EDITOR=":").
TPL="# Please enter the commit message for your changes. Lines starting
# with '#' will be ignored, and an empty message aborts the commit."
expect reject "-F with git's editor text: a # trailer line below it is stored, so it is caught" "c[o]-authored-by" git commit -q --allow-empty -F "$(msgfile "Update the readme

$TPL
# $CO_KEY: $TOOL <noreply@$AN.com>")"
expect accept "-F with git's editor text alone is stored as written (clean)" git commit -q --allow-empty -F "$(msgfile "Update the readme

$TPL")"
git log -1 --format=%B | grep -q "^# with '#' will be ignored" && ok "the -F template lines were stored, as the hook assumed" || bad "git dropped the -F template lines"
cp "$(msgfile "Update the readme

$TPL
# $GEN with $TOOL Code")" .git/COMMIT_EDITMSG
expect reject "-F .git/COMMIT_EDITMSG reused after an editor commit" "attribution .*generate[d] with" git commit -q --allow-empty -F .git/COMMIT_EDITMSG
cat > "$WORK/editor-hash.sh" <<'ED'
#!/bin/sh
f=$1; { printf 'Edit the notes\n\n# %s: X <x@example.com>\n' "$CO_KEY"; cat "$f"; } > "$f.new" && mv "$f.new" "$f"
ED
chmod +x "$WORK/editor-hash.sh"
expect accept "editor: a # line that git strips is not checked" env GIT_EDITOR="$WORK/editor-hash.sh" git commit -q --allow-empty
git log -1 --format=%B | grep -qi "c[o]-authored" && bad "git stored the stripped line" || ok "git stripped the # line of the editor commit"

# The subject is the first paragraph, as git shows it (%s, log --oneline).
expect reject "a two-line first paragraph that git joins into a 91-character subject" "first paragraph has 2 lines, which git joins into one subject of 91 characters" \
  sh -c "printf 'Add a check for the id order\nand the dates of every row in the forecast table of each model\n\nBody text.\n' | git commit -q --allow-empty -F -"
expect accept "a two-line first paragraph whose joined subject is short" \
  sh -c "printf 'Fix the count\nfor short ids\n\nBody text.\n' | git commit -q --allow-empty -F -"
[ "$(git log -1 --format=%s)" = "Fix the count for short ids" ] && ok "git's subject is the joined paragraph" || bad "git's subject: $(git log -1 --format=%s)"

# 3. Content.
printf '\n- Faster forecasts %s for all ids.\n' "$EM" >> NEWS.md; git add NEWS.md
expect reject "em dash in a NEWS line" "NEWS.md:[0-9]+: em dash" git commit -q -m "Add a NEWS entry"; reset_index
printf '\n- A comprehensive rewrite.\n' >> NEWS.md; git add NEWS.md
expect reject "banned word in a NEWS line" "NEWS.md:[0-9]+: banned word .comprehensive" git commit -q -m "Add a NEWS entry"; reset_index
printf '\n- Faster forecasts for all ids.\n' >> NEWS.md; git add NEWS.md
expect accept "plain NEWS line" git commit -q -m "Add a NEWS entry"
printf "#' This seamless helper\nh <- function() 2\n" >> R/f.R; git add R/f.R
expect reject "banned word in a roxygen line" "R/f.R:[0-9]+: banned word .seamless" git commit -q -m "Add a helper"; reset_index
printf "# a robust fallback\nh <- function(robust = TRUE) 2\n" >> R/f.R; git add R/f.R
expect accept "banned word in code and a code comment" git commit -q -m "Add a helper"
printf '# written with %s\nk <- 3\n' "$TOOL" >> R/f.R; git add R/f.R
expect reject "tool mention in a code comment" "R/f.R:[0-9]+: mentions an AI tool .*c[l]aude" git commit -q -m "Add a constant"; reset_index
mkdir -p tests/testthat; printf 'test_that("x", expect_equal(1, 1)) # ok %s fine\n' "$EM" > tests/testthat/test-x.R; git add tests
expect reject "em dash in a test file" "test-x.R:1: em dash" git commit -q -m "Add a test"; reset_index
printf '# %s by roxygen2: do not edit by hand\n\nexport(f)\nexport(h)\n' "$GEN" > NAMESPACE
printf '%% %s by roxygen2: do not edit by hand\n%% %s by roxygen2 again\n\\name{f}\n\\alias{robust}\n' "$GEN" "$GEN" > man/f.Rd
git add NAMESPACE man
expect accept "NAMESPACE and man/ are exempt" git commit -q -m "Regenerate the docs"
printf '\n```{r}\nfit <- stl(x, robust = TRUE)\n```\n\nPlain text again.\n' >> vignettes/intro.Rmd; git add vignettes
expect accept "banned word inside a vignette code chunk" git commit -q -m "Show stl in the vignette"
printf '\nThis is a robust method.\n' >> vignettes/intro.Rmd; git add vignettes
expect reject "banned word in vignette prose" "intro.Rmd:[0-9]+: banned word .robust" git commit -q -m "Describe the method"; reset_index
printf "#' Smooth a series\n#'\n#' \`\`\`r\n#' stl(x, robust = TRUE)\n#' \`\`\`\n#' @param x A series\n#' @examples\n#' fit <- stl(x, robust = TRUE)\n#' @export\nsm <- function(x) x\n" > R/sm.R; git add R/sm.R
expect accept "banned word in roxygen @examples and fenced code" git commit -q -m "Add a smoother"
printf "#' A seamless smoother\n#' @examples\n#' sm2(1)\nsm2 <- function(x) x\n" > R/sm2.R; git add R/sm2.R
expect reject "banned word in roxygen prose before @examples" "R/sm2.R:1: banned word .seamless" git commit -q -m "Add a smoother"; reset_index
printf "#' @examples\n#' sm3(1)\nsm3 <- function(x) x\n#' A robust helper\nh3 <- function() 1\n" > R/sm3.R; git add R/sm3.R
expect reject "@examples ends at the end of the roxygen block" "R/sm3.R:4: banned word .robust" git commit -q -m "Add helpers"; reset_index
sed -i 's/clean_names()`/clean_names()` /' R/old.R; git add R/old.R
expect accept "touched allowlisted roxygen line" git commit -q -m "Touch an old line"
printf "#' A robust helper\n" >> R/old.R; git add R/old.R
expect reject "new roxygen line with a banned word next to an allowlisted one" "R/old.R:3: banned word .robust" git commit -q -m "Add a line"; reset_index
printf 'ok\n' > plain.txt; git add plain.txt
expect accept "commit -a style temporary index" git commit -q -a -m "Add a plain file"
printf 'Written by an AI %s\n' "$ASST" > plain.txt
expect reject "tool mention via commit -a (temporary index)" "plain.txt:1: mentions an AI tool .*a[s]sistant" git commit -q -a -m "Edit the plain file"; reset_index

# Tool names and em dash variants in content.
printf '# drafted with %s tools\nk2 <- 3\n' "$N_OAI_LC" >> R/f.R; git add R/f.R
expect reject "tool name in a code comment" "R/f.R:[0-9]+: mentions an AI tool .*o[p]enai" git commit -q -m "Add a constant"; reset_index
printf "ai <- 1\nai_weights <- function(ai) ai\n" >> R/f.R; git add R/f.R
expect accept "an identifier named ai in code" git commit -q -m "Add the weights"
printf "#' Weights chosen with AI help\nw2 <- 1\n" >> R/f.R; git add R/f.R
expect reject "AI in a roxygen line" "R/f.R:[0-9]+: mentions an AI tool .*\"ai\"" git commit -q -m "Add a weight"; reset_index
printf '%s\n' "msg <- function() cli::cli_inform(\"Fitting $U2014 done\")" >> R/f.R; git add R/f.R
expect reject "a backslash-u 2014 escape in an R string" "R/f.R:[0-9]+: em dash written as an HTML entity or a" git commit -q -m "Add a message"; reset_index
printf '%s\n' "msg <- function() cat(\"a $U8 b\")" >> R/f.R; git add R/f.R
expect reject "a backslash-U 00002014 escape in an R string" "R/f.R:[0-9]+: em dash written as" git commit -q -m "Add a message"; reset_index
printf '\n- Faster forecasts %s for all ids.\n' "$H8212" >> NEWS.md; git add NEWS.md
expect reject "$H8212 in a NEWS line" "NEWS.md:[0-9]+: em dash written as an HTML entity" git commit -q -m "Add a NEWS entry"; reset_index
printf '\nFaster forecasts --- for all ids.\n' >> vignettes/intro.Rmd; git add vignettes
expect reject "word --- word in vignette prose" "intro.Rmd:[0-9]+: .---. between words" git commit -q -m "Describe the method"; reset_index
printf '\nFaster---for all ids.\n' >> NEWS.md; git add NEWS.md
expect reject "word---word in NEWS.md" "NEWS.md:[0-9]+: .---. between words" git commit -q -m "Add a NEWS entry"; reset_index
printf '\n| a | b |\n|---|---|\n| 1 | 2 |\n\n---\n\nText after a rule.\n\n```{r}\nx <- 1 # a --- b\n```\n' >> vignettes/intro.Rmd; git add vignettes
expect accept "table rules, a horizontal rule and --- inside a code chunk" git commit -q -m "Add a table"
printf "x2 <- 4 # a --- b\n" >> R/f.R; git add R/f.R
expect accept "--- in an R code comment" git commit -q -m "Add a constant"

# File names: added, copied or renamed paths that mention an AI tool.
printf '# Notes for agents\n' > "$NOTES"; git add "$NOTES"
expect reject "a file named $NOTES" "C[L]AUDE.md: file name mentions an AI tool .*c[l]aude" git commit -q -m "Add notes"; reset_index
mkdir -p ".$TOOL_LC"; printf '{"permissions": {"allow": ["Bash(git status:*)"]}}\n' > ".$TOOL_LC/settings.local.json"; git add -A
expect reject "git add -A of .$TOOL_LC/settings.local.json" ".c[l]aude/settings.local.json: file name mentions an AI tool" git commit -q -m "Add local settings and notes"; reset_index
: > "$NOTES"; git add "$NOTES"
expect reject "an empty $NOTES (no added lines)" "C[L]AUDE.md: file name mentions an AI tool" git commit -q -m "Add an empty file"; reset_index
git mv vignettes/notes.md "vignettes/$ASST-notes.md"
expect reject "a rename to a name that mentions an AI tool" "vignettes/a[s]sistant-notes.md: file name mentions an AI tool .*a[s]sistant" git commit -q -m "Rename the notes"; reset_index
mkdir -p R; printf 'm <- 1\n' > R/maintain-said.R; git add R/maintain-said.R
expect accept "a file name with ai inside a word" git commit -q -m "Add a helper file"

# 4. Identity.
printf 'one\n' > id.txt; git add id.txt
expect reject "wrong author with --author" "author is .Someone Else" git commit -q --author="Someone Else <someone@example.com>" -m "Add a file"
expect reject "wrong author email by -c" "author is .elkronos <someone@example.com>" git -c user.email=someone@example.com commit -q -m "Add a file"
expect reject "wrong committer by environment" "committer is .elkronos <someone@example.com>" env GIT_COMMITTER_EMAIL=someone@example.com git commit -q -m "Add a file"
expect reject "wrong committer name by environment" "committer is .Somebody" env GIT_COMMITTER_NAME=Somebody git commit -q -m "Add a file"
expect accept "right identity" git commit -q -m "Add a file"

# 5. Merges and worktrees.
git checkout -q -b lane; printf 'lane\n' > lane.txt; git add lane.txt
git commit -q -m "Add the lane file"; git checkout -q main
expect accept "merge --no-ff with the default message" git merge -q --no-ff --no-edit lane
git checkout -q -b lane2; printf 'lane2\n' > lane2.txt; git add lane2.txt
git commit -q -m "Add the second lane file"; git checkout -q main
expect reject "merge with a wrong committer" "committer is .elkronos <someone@example.com>" env GIT_COMMITTER_EMAIL=someone@example.com git merge -q --no-ff --no-edit lane2
git merge --abort 2>/dev/null; reset_index
git worktree add -q "$WORK/wt" -b wt-branch >/dev/null 2>&1
printf 'wt\n' > "$WORK/wt/wt.txt"; git -C "$WORK/wt" add wt.txt
expect accept "commit in a linked worktree" git -C "$WORK/wt" commit -q -m "Add the worktree file"
printf -- '- Robust worktree entry.\n' >> "$WORK/wt/NEWS.md"; git -C "$WORK/wt" add NEWS.md
expect reject "banned word in a linked worktree" "NEWS.md:[0-9]+: banned word .robust" git -C "$WORK/wt" commit -q -m "Add an entry"
git -C "$WORK/wt" reset -q --hard

# 6. Pre-push.
z=0000000000000000000000000000000000000000; h=$(git rev-parse HEAD)
expect reject "pre-push to refs/heads/main" "pre-push: refused" sh -c "printf 'refs/heads/main $h refs/heads/main $z\n' | .git/hooks/pre-push origin url"
expect reject "pre-push HEAD:main" "pre-push: refused" sh -c "printf 'HEAD $h refs/heads/main $h\n' | .git/hooks/pre-push origin url"
expect reject "pre-push deleting main" "pre-push: refused" sh -c "printf '(delete) $z refs/heads/main $h\n' | .git/hooks/pre-push origin url"
expect accept "pre-push to a branch" sh -c "printf 'refs/heads/c0-ci $h refs/heads/c0-ci $z\nrefs/heads/run/r1 $h refs/heads/run/r1 $z\n' | .git/hooks/pre-push origin url"
expect accept "pre-push to refs/heads/mainline" sh -c "printf 'refs/heads/x $h refs/heads/mainline $z\n' | .git/hooks/pre-push origin url"
git init -q --bare "$WORK/remote.git"; git remote add origin "$WORK/remote.git"
expect reject "real push of main to a bare remote" "pre-push: refused" git push -q origin main
expect accept "real push of a branch to a bare remote" git push -q origin lane
expect reject "real push lane:main" "pre-push: refused" git push -q origin lane:main

# 7. Audit mode: a commit made without hooks (plumbing) is caught.
base=$(git rev-parse HEAD)
expect accept "audit of an empty range" "$TOOLS/guard.sh" audit "$base" "$base"
tree=$(git write-tree)
c1=$(printf 'Add a file\n\n%s: X <x@example.com>\n' "$CO_KEY" | git commit-tree "$tree" -p "$base")
expect reject "audit finds a trailer made without hooks" "trailer line" "$TOOLS/guard.sh" audit "$base" "$c1"
printf -- '- An entry %s with a dash.\n' "$EM" >> NEWS.md; git add NEWS.md; tree2=$(git write-tree); git reset -q --hard
c2=$(printf 'Add an entry\n' | git commit-tree "$tree2" -p "$base")
expect reject "audit finds an em dash in NEWS made without hooks" "NEWS.md:[0-9]+: em dash" "$TOOLS/guard.sh" audit "$base" "$c2"
c3=$(printf 'Add an entry\n' | GIT_AUTHOR_EMAIL=x@example.com git commit-tree "$tree" -p "$base")
expect reject "audit finds a wrong author" "author is .elkronos <x@example.com>" "$TOOLS/guard.sh" audit "$base" "$c3"
c4=$(printf 'Add an entry\n' | git commit-tree "$tree" -p "$base")
expect accept "audit of a clean plumbing commit" "$TOOLS/guard.sh" audit "$base" "$c4"
expect accept "audit with -C from another directory" sh -c "cd / && '$TOOLS/guard.sh' -C '$WORK/repo' audit $base $c4"
c5=$(printf 'Add a check for the id order\nand the dates of every row in the forecast table of each model\n\nBody text.\n' | git commit-tree "$tree" -p "$base")
expect reject "audit finds a two-line subject of 91 characters" "joins into one subject of 91 characters" "$TOOLS/guard.sh" audit "$base" "$c5"
printf '# Notes\n' > "$NOTES"; git add "$NOTES"; tree6=$(git write-tree); git reset -q --hard; rm -f "$NOTES"
c6=$(printf 'Add notes\n' | git commit-tree "$tree6" -p "$base")
expect reject "audit finds a $NOTES made without hooks" "C[L]AUDE.md: file name mentions an AI tool" "$TOOLS/guard.sh" audit "$base" "$c6"
m6=$(printf 'Merge the notes\n' | git commit-tree "$tree6" -p "$base" -p "$c6")
expect reject "audit of a merge that brings in $NOTES names the merge too" "2 commits checked, 2 with problems" "$TOOLS/guard.sh" audit "$base" "$m6"
grep -A1 "^commit ${m6:0:10} Merge the notes" "$WORK/last.err" | grep -q "C[L]AUDE.md: file name" && ok "the merge's report names $NOTES" || bad "the merge's report lacks $NOTES"

# 8. staged mode, used by gate.sh on a temporary index: no identity check, the chunk lookup
#    of pre-commit, untracked files once they are added to the temporary index.
printf "#' @examples\n#' # a robust start\nex1 <- function() 1\n" > R/ex1.R
printf '# %s with %s Code\n' "$GEN" "$TOOL" > R/zz-new.R
tmpi=$(mktemp -d "$WORK/idx.XXXXXX"); cp "$(git rev-parse --path-format=absolute --git-path index)" "$tmpi/index"
GIT_INDEX_FILE=$tmpi/index git add -A R/ex1.R
expect accept "staged mode: a banned word under @examples is code" env GIT_INDEX_FILE="$tmpi/index" "$TOOLS/guard.sh" staged
expect accept "staged mode ignores the identity" env GIT_INDEX_FILE="$tmpi/index" GIT_AUTHOR_EMAIL=x@example.com "$TOOLS/guard.sh" -C "$WORK/repo" staged
GIT_INDEX_FILE=$tmpi/index git add -A
expect reject "staged mode: an untracked file added to a temporary index is checked" "R/zz-new.R:1: mentions an AI tool" env GIT_INDEX_FILE="$tmpi/index" "$TOOLS/guard.sh" staged
expect accept "staged mode left the real index alone" sh -c "test -z \"\$(git diff --cached --name-only)\""
rm -rf "$tmpi" R/ex1.R R/zz-new.R
mkdir -p ".$TOOL_LC"; printf '{}\n' > ".$TOOL_LC/settings.local.json"
tmpi=$(mktemp -d "$WORK/idx.XXXXXX"); cp "$(git rev-parse --path-format=absolute --git-path index)" "$tmpi/index"
GIT_INDEX_FILE=$tmpi/index git add -A
expect reject "staged mode: an untracked .$TOOL_LC/ file is caught by name" ".c[l]aude/settings.local.json: file name mentions an AI tool" env GIT_INDEX_FILE="$tmpi/index" "$TOOLS/guard.sh" staged
rm -rf "$tmpi" ".$TOOL_LC"

# 9. prose mode, used by news.R.
printf -- '- Plain entry.\n' > "$WORK/frag-ok.md"; printf -- '- A seamless entry %s here.\n' "$EM" > "$WORK/frag-bad.md"
expect accept "prose mode on a plain file" "$TOOLS/guard.sh" prose "$WORK/frag-ok.md"
expect reject "prose mode on a file with a banned word and an em dash" "banned word .seamless" "$TOOLS/guard.sh" prose "$WORK/frag-bad.md"
printf -- '- Faster forecasts --- for all ids.\n' > "$WORK/frag-dash.txt"
expect reject "prose mode: word --- word in any fragment" "between words" "$TOOLS/guard.sh" prose "$WORK/frag-dash.txt"

echo "passed $pass, failed $fail"
[ $fail -eq 0 ]
