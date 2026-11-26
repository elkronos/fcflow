#!/usr/bin/env bash
# guard.sh: authorship and wording guard for the forecast repository.
#
# Usage:
#   guard.sh [-C <dir>] commit-msg <msgfile>   hook: check a message being written and the identity
#   guard.sh [-C <dir>] pre-commit             hook: check staged added lines and the identity
#   guard.sh [-C <dir>] staged                 check staged added lines only (no identity);
#                                              gate.sh runs it on a temporary index (GIT_INDEX_FILE)
#   guard.sh [-C <dir>] audit <base> [<head>]  check every commit in base..head (default head: HEAD)
#   guard.sh [-C <dir>] message <file|->       check a finished commit message (no identity check)
#   guard.sh prose <file>...                   check every line of the files as prose
#   guard.sh [-C <dir>] diff [<file|->]        check the added lines of a unified diff
#   guard.sh rules                             print the rules and word lists
#
# What it checks:
#   * Content: only added lines ("+" lines of a -U0 diff). NAMESPACE and man/ are exempt.
#     Every other added line: no mention of AI tools or attribution, no robot emoji, no em
#     dash (the character, its HTML entities, or a backslash-u escape of code point 2014).
#     Prose lines (NEWS, README, *.md, DESCRIPTION, Rmd/qmd text outside code chunks, roxygen
#     lines starting with #' outside @examples and fenced code): also the banned style words
#     and the word "AI"; in .md, .Rmd and .qmd prose also "word --- word", which pandoc
#     renders as an em dash.
#   * File names: a path that a commit adds, copies or renames to must not mention an AI
#     tool (an agent's notes file or settings folder). Checked by pre-commit, staged and audit.
#   * Messages: the same word, emoji and em dash checks (including "---") on every line,
#     no trailer lines, a subject under 72 characters. The subject is what git shows as
#     the subject: the first paragraph, its lines joined with spaces.
#   * Identity: author and committer must be the identity below.
# Exit status: 0 clean, 1 violations, 2 usage or internal error (hooks treat any non-zero
# status as a rejection).

set -uo pipefail

GUARD_NAME='elkronos'
GUARD_EMAIL='130187349+elkronos@users.noreply.github.com'
GUARD_IDENT="$GUARD_NAME <$GUARD_EMAIL>"
SUBJECT_MAX=71   # a subject of 72 characters or more is rejected

# Every word that the patterns below reject is written with a bracket class (c[l]aude) or
# built from parts, so this file passes its own check and the guard's tests can be
# committed. The same rule applies to every other file of the tools.
ASST=as'sistant'
RULE="Owner's rule: no mention of AI tools or ${ASST}s, no commit trailers, no em dashes, plain wording."

# Attribution and tool mentions, checked on every added line and every message line.
# Matched against the lower-cased line. Word edges are written as (^|[^a-z0-9_]) and ([^a-z0-9_]|$)
# because mawk has no \b.
B='(^|[^a-z0-9_])'
E='([^a-z0-9_]|$)'
G_ATTRIB="c[l]aude|a[n]thropic|c[o]-authored-by|generate[d] (with|by)|${B}a[i][- ]generated|${B}as an a[i]${E}|l[a]nguage model|${B}l[l]ms?${E}|a[s]sistant|s[e]ssion_0[0-9a-z][0-9a-z][0-9a-z][0-9a-z]|${B}(c[h]at[g]pt|o[p]enai|c[o]pilot|g[e]mini|g[p]t(-?[0-9][a-z0-9.]*)?)${E}"
# The word "AI" (also "AI-assisted", "AI help"): message and prose lines only, so code may
# keep identifiers named ai.
G_ATTRIB_PROSE="${B}ai${E}"

# Style words, checked on message lines and prose lines.
G_WORDS='delve|delves|delved|delving|foster|fosters|fostered|fostering|leverage|leverages|leveraged|leveraging|utilize|utilizes|utilized|utilizing|utilization|utilise|utilises|utilised|utilising|utilisation|facilitate|facilitates|facilitated|facilitating|empower|empowers|empowered|empowering|empowerment|streamline|streamlines|streamlined|streamlining|robust|robustly|robustness|cutting-edge|cutting edge|seamless|seamlessly|comprehensive|comprehensively|holistic|holistically|synergy|synergies|synergistic|unlock|unlocks|unlocked|unlocking|elevate|elevates|elevated|elevating|embark|embarks|embarked|embarking|harnessed|harnessing|to harness|paramount|meticulous|meticulously|intricate|intricately|intricacies|multifaceted|multi-faceted|transformative|realm|realms|tapestry|tapestries|beacon|beacons|navigate|navigates|navigated|navigating|landscape|landscapes'
G_STYLE="${B}(${G_WORDS})${E}"

# Known pre-existing phrases on main that contain a banned word. A line that is touched
# (for example by the rename) passes if the banned word is only inside one of these
# phrases. Exact, case-sensitive substrings; content lines only, never messages.
GEN=generate
G_ALLOW="${GEN}d with the workflowsets::workflow_set function
${GEN}d by the {.fn workflowsets::workflow_set} function
to process the names and improve robustness
This method is more robust at the expense of speed"

# Trailer keys rejected on any line of a message (git's own trailer parser covers the
# last paragraph).
TRAILER_ANYWHERE='^[[:space:]]*([a-z0-9]+-)+by[[:space:]]*:|^[[:space:]]*(c[o]-authored|c[l]aude-session|session|change-id|git-svn-id|reviewed-on|cherry-picked-from)[[:space:]]*:'

export G_ATTRIB G_ATTRIB_PROSE G_STYLE G_ALLOW

die() { echo "guard: $*" >&2; exit 2; }

GIT=(git)
if [ "${1:-}" = "-C" ]; then
  [ $# -ge 2 ] || die "-C needs a directory"
  GIT=(git -C "$2"); shift 2
fi

TMP=$(mktemp -d "${TMPDIR:-/tmp}/guard.XXXXXX") || die "cannot make a temporary folder"
trap 'rm -rf "$TMP"' EXIT

# ---------------------------------------------------------------------------------------
# The scanner. Input is either a unified or combined diff (G_INPUT=diff) or plain text
# lines (G_INPUT=text, labelled G_LABEL, class G_CLASS). Prints one block per violation.
read -r -d '' SCAN_AWK <<'AWK'
function cls(p, n, s) {
  if (p == "NAMESPACE" || p ~ /^man\//) return "x"
  if (p ~ /^tests\/testthat\/_snaps\//) return "c"
  if (p ~ /\.(Rmd|rmd|qmd|Rmarkdown|md|markdown)$/) return (((p SUBSEP n) in chunk) ? "c" : "p")
  if (p ~ /(^|\/)README[^\/]*$/ || p ~ /(^|\/)NEWS[^\/]*$/ || p == "DESCRIPTION") return "p"
  if (p ~ /\.[Rr]$/) return ((s ~ /^[ \t]*#'/ && !((p SUBSEP n) in chunk)) ? "p" : "c")
  return "c"
}
function word(lt, re,   w) {
  if (!match(lt, re)) return ""
  w = substr(lt, RSTART, RLENGTH)
  gsub(/^[^a-z0-9]+|[^a-z0-9]+$/, "", w)
  return w
}
function report(p, n, why, s) {
  nbad++
  if (length(s) > 160) s = substr(s, 1, 157) "..."
  printf "  %s:%s: %s\n      | %s\n", p, n, why, s
}
function check(p, n, s,   c, t, i, k, lt, w) {
  c = (forced != "") ? forced : cls(p, n, s)
  if (c == "x") return
  t = s
  if (c != "m") {
    for (i = 1; i <= nallow; i++) {
      if (allow[i] == "") continue
      while ((k = index(t, allow[i])) > 0) t = substr(t, 1, k - 1) substr(t, k + length(allow[i]))
    }
  }
  lt = tolower(t)
  w = word(lt, attrib)
  if (w == "" && (c == "p" || c == "m")) w = word(lt, attrib_prose)
  if (w != "") report(p, n, "mentions an AI tool or attribution (\"" w "\")", s)
  if (index(t, robot)) report(p, n, "robot emoji", s)
  if (index(t, emdash)) report(p, n, "em dash (use a comma, a colon, parentheses or two sentences)", s)
  else if (lt ~ /&m[d]ash;|&#0*8212;|&#x0*2014;|\\u[{]?0*2014/)
    report(p, n, "em dash written as an HTML entity or a \\u" "2014 escape (use a comma, a colon, parentheses or two sentences)", s)
  else if ((c == "m" || (c == "p" && (forced != "" || p ~ /\.(Rmd|rmd|qmd|Rmarkdown|md|markdown)$/))) && t ~ /[[:alnum:]] ?--- ?[[:alnum:]]/)
    report(p, n, "\"---\" between words, which markdown renders as an em dash (use a comma, a colon, parentheses or two sentences)", s)
  if (c == "p" || c == "m") { w = word(lt, style); if (w != "") report(p, n, "banned word \"" w "\"", s) }
}
BEGIN {
  attrib = ENVIRON["G_ATTRIB"]; attrib_prose = ENVIRON["G_ATTRIB_PROSE"]; style = ENVIRON["G_STYLE"]
  emdash = "\342\200\224"; robot = "\360\237\244\226"
  nallow = split(ENVIRON["G_ALLOW"], allow, "\n")
  input = ENVIRON["G_INPUT"]; label = ENVIRON["G_LABEL"]; forced = ENVIRON["G_CLASS"]
  cf = ENVIRON["G_CHUNKS"]
  if (cf != "") { while ((getline l < cf) > 0) { k = index(l, "\t"); chunk[substr(l, 1, k - 1) SUBSEP substr(l, k + 1)] = 1 }; close(cf) }
  nbad = 0; inhdr = 0; path = ""; np = 1
}
input == "text" { check((label != "" ? label : FILENAME), FNR, $0); next }
/^diff --git / || /^diff --cc / || /^diff --combined / { inhdr = 1; path = ""; next }
inhdr && /^\+\+\+ / {
  p = substr($0, 5)
  if (p == "/dev/null") { path = ""; next }
  if (p ~ /^"/) p = substr(p, 2, length(p) - 2)
  sub(/^b\//, "", p); path = p; next
}
/^@@/ {
  inhdr = 0
  match($0, /^@+/); np = RLENGTH - 1
  ln = 0
  for (i = 2; i <= NF; i++) if ($i ~ /^\+[0-9]/) { split(substr($i, 2), nn, ","); ln = nn[1] + 0; break }
  next
}
inhdr { next }
path == "" { next }
/^\\/ { next }
{
  pre = substr($0, 1, np)
  if (pre ~ /-/) next
  if (pre ~ /^\++$/) check(path, ln, substr($0, np + 1))
  ln++
}
END { exit (nbad > 0) ? 1 : 0 }
AWK

# Write "path<TAB>line" for every code line inside prose: fenced code blocks of the
# Rmd/qmd/md files, and the roxygen lines of R files that hold code (@examples and
# @examplesIf sections, fenced blocks). $1: diff file, $2: blob prefix (":" for the
# index, "<commit>:" for a commit).
chunk_lines() {
  local diff=$1 spec=$2 p
  : > "$TMP/chunks"
  grep -E '^\+\+\+ ' "$diff" | sed -e 's/^+++ //' -e 's/^"\(.*\)"$/\1/' -e 's#^b/##' | \
    grep -E '\.(Rmd|rmd|qmd|Rmarkdown|md|markdown|R|r)$' | sort -u | while IFS= read -r p; do
      case "$p" in
        *.R|*.r)
          "${GIT[@]}" show "$spec$p" 2>/dev/null | LC_ALL=C awk -v p="$p" '
            /^[ \t]*#'"'"'/ {
              b = $0; sub(/^[ \t]*#'"'"'/, "", b)
              if (b ~ /^[ \t]*```/) { fence = !fence; print p "\t" NR; next }
              if (fence) { print p "\t" NR; next }
              if (b ~ /^[ \t]*@examples(If)?([ \t]|$)/) { ex = 1; print p "\t" NR; next }
              if (b ~ /^[ \t]*@[A-Za-z]/) { ex = 0; next }
              if (ex) print p "\t" NR
              next }
            { fence = 0; ex = 0 }' >> "$TMP/chunks" ;;
        *)
          "${GIT[@]}" show "$spec$p" 2>/dev/null | LC_ALL=C awk -v p="$p" '
            /^[ \t]*```/ { if (!inside) { inside = 1; print p "\t" NR; next }
                           if ($0 ~ /^[ \t]*```+[ \t]*$/) { inside = 0; print p "\t" NR; next } }
            inside { print p "\t" NR }' >> "$TMP/chunks" ;;
      esac
    done
}

scan_diff() {  # $1: diff file, $2: blob prefix for chunk lookup ("" to skip)
  if [ -n "${2:-}" ]; then chunk_lines "$1" "$2"; else : > "$TMP/chunks"; fi
  G_INPUT=diff G_CHUNKS="$TMP/chunks" G_CLASS= G_LABEL= LC_ALL=C awk "$SCAN_AWK" "$1"
}

scan_text() {  # $1: file, $2: label, $3: class (p prose, m message)
  G_INPUT=text G_CHUNKS= G_CLASS="$3" G_LABEL="$2" LC_ALL=C awk "$SCAN_AWK" "$1"
}

# Clean a message the way git will store it. git drops "#" lines only with cleanup=strip,
# its default when it opens an editor, and cuts at the scissors line only for -v or
# cleanup=scissors. With -m, -F or --no-edit the default cleanup is whitespace, and git
# stores "#" lines and a scissors line as written. So:
#   * without an editor, keep every line. git tells the hook: when it opens no editor
#     (-m, -F, -C, --no-edit, merge --no-edit) it runs the hook with GIT_EDITOR=":".
#     A file given with -F that holds git's editor text (a reused .git/COMMIT_EDITMSG)
#     is stored with its "#" lines, so they are checked;
#   * with an editor, cut at the first scissors line only when git wrote one: its fixed
#     line followed by git's "Do not modify or remove the line above." (the verbose diff
#     follows it);
#   * with an editor, drop comment lines only when git's editor text says they will be
#     ignored (commit: "# with '#' will be ignored, ...", merge: "# Lines starting with
#     '#' will be ignored"). Only "#" followed by a space, a tab or nothing is dropped, so
#     a line such as "#12 ..." is still checked.
# Trailing space and leading blank lines are trimmed in every case. When git's text is
# missing for another reason (a translated template, cleanup=strip set in the config with
# -m, GIT_EDITOR=: set by the user with an editor commit), more lines are checked than
# git stores, which can only add rejections, never let a line through.
SCISSORS='# ------------------------ >8 ------------------------'
clean_message() {
  local strip=0 cut=0
  if [ "${GIT_EDITOR-}" != ":" ]; then
    grep -qE "^# (with |Lines starting with )'#' will be ignored" "$1" && strip=1
    grep -A1 -xF -- "$SCISSORS" "$1" | grep -qE '^# Do not modify or remove the line above' && cut=1
  fi
  LC_ALL=C awk -v strip=$strip -v cut=$cut -v sc="$SCISSORS" '
    cut && $0 == sc { exit }
    strip && /^#([ \t]|$)/ { next }
    { sub(/[ \t\r]+$/, ""); if (!started && $0 == "") next; started = 1; print }' "$1"
}

# Check a message file. $1: file, $2: "hook" (strip comments) or "final".
check_message() {
  local file=$1 kind=$2 msg="$TMP/msg" out="$TMP/msg.out" subject nsub len trailers bad=0
  if [ "$kind" = hook ]; then clean_message "$file" > "$msg"
  else LC_ALL=C awk '{ sub(/[ \t\r]+$/, ""); if (!s && $0 == "") next; s = 1; print }' "$file" > "$msg"; fi
  : > "$out"
  # git's subject (%s, log --oneline, shortlog, rebase lists) is the first paragraph with
  # its lines joined by spaces, not the first line.
  subject=$(LC_ALL=C awk 'NF == 0 { exit } { printf "%s%s", (n++ ? " " : ""), $0 }' "$msg")
  nsub=$(LC_ALL=C awk 'NF == 0 { exit } { n++ } END { print n + 0 }' "$msg")
  if [ -z "$subject" ]; then echo "  message: the subject line is empty" >> "$out"; bad=1; fi
  len=$(LC_ALL=C.UTF-8 bash -c 's=$1; echo ${#s}' _ "$subject")
  if [ "$len" -gt "$SUBJECT_MAX" ]; then
    if [ "$nsub" -gt 1 ]; then
      printf '  message:1-%s: the first paragraph has %s lines, which git joins into one subject of %s characters; put a blank line after a subject under 72 characters\n      | %s\n' \
        "$nsub" "$nsub" "$len" "$subject" >> "$out"
    else
      printf '  message:1: subject has %s characters; keep it under 72\n      | %s\n' "$len" "$subject" >> "$out"
    fi
    bad=1
  fi
  if ! scan_text "$msg" message m >> "$out"; then bad=1; fi
  if grep -inE "$TRAILER_ANYWHERE" "$msg" > "$TMP/tr1"; then
    sed 's/^\([0-9]*\):\(.*\)$/  message:\1: trailer line\n      | \2/' "$TMP/tr1" >> "$out"; bad=1
  fi
  # git's own trailer parser (last paragraph). A GitHub pull request merge keeps the PR
  # title as its body, which git can read as a trailer ("P2: speed and memory").
  if ! printf '%s\n' "$subject" | grep -qE '^Merge pull request #[0-9]+ from [^ ]+$'; then
    trailers=$(git interpret-trailers --parse < "$msg" 2>/dev/null || true)
    if [ -n "$trailers" ]; then
      printf '%s\n' "$trailers" | sed 's/^/  message: trailer line (git reads the last paragraph as trailers)\n      | /' >> "$out"; bad=1
    fi
  fi
  cat "$out"
  return $bad
}

# File names. stdin: NUL-separated paths that a commit adds, copies or renames to. A path
# that mentions an AI tool is rejected (an agent's notes file, its settings folder and other
# files that tools write into a checkout).
check_paths() {
  LC_ALL=C tr '\0' '\n' | LC_ALL=C awk '
    BEGIN { attrib = ENVIRON["G_ATTRIB"]; bad = 0 }
    $0 != "" {
      lp = tolower($0)
      if (match(lp, attrib)) {
        w = substr(lp, RSTART, RLENGTH); gsub(/^[^a-z0-9]+|[^a-z0-9]+$/, "", w)
        printf "  %s: file name mentions an AI tool (\"%s\")\n", $0, w; bad = 1
      }
    }
    END { exit bad }'
}
staged_paths() {
  "${GIT[@]}" -c core.quotepath=off diff --cached --name-only -z -M --diff-filter=ACR --ignore-submodules
}

ident_of() { sed -E 's/ [0-9]+ [-+][0-9]{4}$//'; }

check_identity_hook() {
  local a c bad=0
  a=$("${GIT[@]}" var GIT_AUTHOR_IDENT 2>/dev/null | ident_of) || a=""
  c=$("${GIT[@]}" var GIT_COMMITTER_IDENT 2>/dev/null | ident_of) || c=""
  if [ "$a" != "$GUARD_IDENT" ]; then echo "  identity: author is \"$a\"; it must be \"$GUARD_IDENT\""; bad=1; fi
  if [ "$c" != "$GUARD_IDENT" ]; then echo "  identity: committer is \"$c\"; it must be \"$GUARD_IDENT\""; bad=1; fi
  return $bad
}

reject() {  # $1: what was rejected, $2: report file
  {
    echo "guard: $1 rejected."
    echo "$RULE"
    cat "$2"
    echo "Fix the text above and commit again. Do not use --no-verify."
  } >&2
}

staged_diff() {
  "${GIT[@]}" -c core.quotepath=off diff --cached -U0 --no-color --no-ext-diff --no-textconv \
    -M --src-prefix=a/ --dst-prefix=b/ --diff-filter=ACMRT --ignore-submodules
}

mode=${1:-}; [ $# -gt 0 ] && shift
case "$mode" in
  commit-msg)
    [ $# -ge 1 ] && [ -f "$1" ] || die "commit-msg needs the message file"
    rep="$TMP/report"; : > "$rep"; bad=0
    check_message "$1" hook >> "$rep" || bad=1
    check_identity_hook >> "$rep" || bad=1
    if [ $bad -ne 0 ]; then reject "commit message" "$rep"; exit 1; fi
    exit 0 ;;

  pre-commit)
    rep="$TMP/report"; : > "$rep"; bad=0
    staged_diff > "$TMP/diff" || die "git diff --cached failed"
    scan_diff "$TMP/diff" ":" >> "$rep" || bad=1
    staged_paths > "$TMP/paths" || die "git diff --cached --name-only failed"
    check_paths < "$TMP/paths" >> "$rep" || bad=1
    check_identity_hook >> "$rep" || bad=1
    if [ $bad -ne 0 ]; then reject "commit" "$rep"; exit 1; fi
    exit 0 ;;

  staged)
    rep="$TMP/report"; : > "$rep"; bad=0
    staged_diff > "$TMP/diff" || die "git diff --cached failed"
    scan_diff "$TMP/diff" ":" >> "$rep" || bad=1
    staged_paths > "$TMP/paths" || die "git diff --cached --name-only failed"
    check_paths < "$TMP/paths" >> "$rep" || bad=1
    if [ $bad -eq 0 ]; then
      echo "guard staged: $(grep -c '^+++ ' "$TMP/diff") files with added lines, $(tr -cd '\0' < "$TMP/paths" | wc -c) new or renamed paths, all clean"; exit 0
    fi
    echo "$RULE"; cat "$rep"; exit 1 ;;

  message)
    f=${1:--}; if [ "$f" = - ]; then cat > "$TMP/in"; f="$TMP/in"; fi
    [ -f "$f" ] || die "no such file: $f"
    if check_message "$f" final > "$TMP/report"; then exit 0; fi
    cat "$TMP/report"; exit 1 ;;

  prose)
    [ $# -ge 1 ] || die "prose needs at least one file"
    bad=0
    for f in "$@"; do [ -f "$f" ] || die "no such file: $f"; scan_text "$f" "$f" p || bad=1; done
    exit $bad ;;

  diff)
    f=${1:--}; if [ "$f" = - ]; then cat > "$TMP/in"; f="$TMP/in"; fi
    scan_diff "$f" ""; exit $? ;;

  audit)
    [ $# -ge 1 ] || die "audit needs <base> [<head>]"
    base=$1; head=${2:-HEAD}
    "${GIT[@]}" rev-parse --verify -q "$base^{commit}" >/dev/null || die "unknown base: $base"
    "${GIT[@]}" rev-parse --verify -q "$head^{commit}" >/dev/null || die "unknown head: $head"
    n=0; nbad=0; notes=""
    for c in $("${GIT[@]}" rev-list --reverse "$base..$head"); do
      n=$((n + 1)); rep="$TMP/report"; : > "$rep"; cbad=0
      "${GIT[@]}" log -1 --format=%B "$c" > "$TMP/m"
      check_message "$TMP/m" final >> "$rep" || cbad=1
      info=$("${GIT[@]}" log -1 --format='%an <%ae>%x09%cn <%ce>%x09%P' "$c")
      au=${info%%$'\t'*}; rest=${info#*$'\t'}; co=${rest%%$'\t'*}; parents=${rest#*$'\t'}
      if [ "$au" != "$GUARD_IDENT" ]; then echo "  identity: author is \"$au\"" >> "$rep"; cbad=1; fi
      if [ "$co" != "$GUARD_IDENT" ]; then
        if [ "$co" = "GitHub <noreply@github.com>" ] && [ "$au" = "$GUARD_IDENT" ]; then
          notes="$notes  note: ${c:0:10} was committed by GitHub (a pull request merge made on GitHub)\n"
        else
          echo "  identity: committer is \"$co\"" >> "$rep"; cbad=1
        fi
      fi
      set -- $parents
      if [ $# -gt 1 ]; then
        "${GIT[@]}" -c core.quotepath=off diff-tree --cc -U0 --no-color --no-ext-diff --no-textconv \
          --no-commit-id --src-prefix=a/ --dst-prefix=b/ "$c" > "$TMP/diff"
      else
        "${GIT[@]}" -c core.quotepath=off diff-tree -p -U0 -M --root --no-color --no-ext-diff --no-textconv \
          --no-commit-id --src-prefix=a/ --dst-prefix=b/ --diff-filter=ACMRT "$c" > "$TMP/diff"
      fi
      scan_diff "$TMP/diff" "$c:" >> "$rep" || cbad=1
      # Paths the commit adds, copies or renames to; for a merge, those new against its
      # first parent (the merged branch's files).
      if [ $# -gt 1 ]; then
        "${GIT[@]}" -c core.quotepath=off diff-tree -r -z --name-only --no-commit-id -M --diff-filter=ACR "$c^1" "$c"
      else
        "${GIT[@]}" -c core.quotepath=off diff-tree -r -z --name-only --no-commit-id -M --root --diff-filter=ACR "$c"
      fi > "$TMP/paths"
      check_paths < "$TMP/paths" >> "$rep" || cbad=1
      if [ $cbad -ne 0 ]; then
        nbad=$((nbad + 1))
        echo "commit ${c:0:10} $("${GIT[@]}" log -1 --format=%s "$c")"
        cat "$rep"
      fi
    done
    [ -n "$notes" ] && printf "$notes"
    if [ $nbad -eq 0 ]; then
      echo "guard audit $base..$head: $n commits checked, all clean: PASS"; exit 0
    fi
    echo "$RULE"
    echo "guard audit $base..$head: $n commits checked, $nbad with problems: FAIL"; exit 1 ;;

  rules)
    echo "$RULE"
    echo "identity: $GUARD_IDENT"
    echo "subject: at most $SUBJECT_MAX characters"
    echo "attribution pattern (all added lines and messages): $G_ATTRIB"
    echo "attribution pattern (prose and messages only): $G_ATTRIB_PROSE"
    echo "style words (prose and messages): $G_WORDS"
    echo "allowlist:"; printf '%s\n' "$G_ALLOW" | sed 's/^/  /'
    exit 0 ;;

  *)
    sed -n '2,/^# What it checks/p' "$0" | sed '$d' | sed 's/^# \{0,1\}//' >&2; exit 2 ;;
esac
