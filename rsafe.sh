#!/usr/bin/env bash
# rsafe.sh: run an R command under a memory cap with a share of the machine-wide R token pool.
#
# Usage:
#   rsafe.sh [-w <workers> | -t <tokens>] [-m <vmem_kb>] [-n <label>] [--] <command> [args...]
#   rsafe.sh status                 show the pool and who holds it
#   rsafe.sh tail [<n>]             show the last n log lines (default 20)
#
#   <command> is Rscript, R (R CMD ...), or a script that runs them.
#   Tokens count R processes: 1 for the main process plus 1 per worker it starts, so a run
#   with 2 PSOCK workers takes -w 2 (3 tokens). The pool has 4 tokens for the whole
#   machine; a call waits until it can take all of its tokens at once. Waiting calls are
#   served in turn (a queue lock), so a 3-token call is not starved by 1-token calls.
#   Every process the command starts gets ulimit -v (default 5242880 kB, 5 GiB) and holds
#   the tokens until it exits, so a stray worker keeps counting.
#
#   Nested calls: a call inside another rsafe call (a script run with rsafe.sh that calls
#   rsafe.sh again) takes its tokens from the outer call's share, not from the machine
#   pool. The outer call exports RSAFE_ACTIVE, RSAFE_TOKENS (its token count) and
#   RSAFE_SUBPOOL (a pool of RSAFE_TOKENS tokens for the calls inside it). A nested call
#   that asks for more tokens than the outer call holds is refused (exit 2): give the
#   outer call -t with the most R processes its script runs at once. Nested calls that run
#   side by side share the outer call's tokens and wait for each other. A script that takes
#   its own tokens step by step (gate.sh, merge-lane.sh) refuses to run inside rsafe.sh.
#
# Environment: RSAFE_WORKERS, RSAFE_VMEM_KB, RSAFE_POOL_DIR (default <state>/pool),
#   RSAFE_POOL_SIZE (tests only), RSAFE_LOG (default <state>/log/rsafe.log), RSAFE_POLL
#   (seconds between memory samples), and the nested-call variables above. <state> is
#   $FCTOOLS_STATE, default ${XDG_STATE_HOME:-$HOME/.local/state}/fcflow-tools. The pool is
#   machine-wide only when every caller uses the same pool folder.
#
# Log: one "start" and one "end" line per call with the command, tokens, wait time, wall
# time, exit status, peak resident memory of the process tree (sampled every RSAFE_POLL
# seconds), the peak of a single process (VmHWM), the peak virtual size and the most R
# processes seen at once.

set -uo pipefail
STATE=${FCTOOLS_STATE:-${XDG_STATE_HOME:-${HOME:?}/.local/state}/fcflow-tools}
POOL_DIR=${RSAFE_POOL_DIR:-$STATE/pool}
POOL_SIZE=${RSAFE_POOL_SIZE:-4}
VMEM=${RSAFE_VMEM_KB:-5242880}
LOG=${RSAFE_LOG:-$STATE/log/rsafe.log}
POLL=${RSAFE_POLL:-1}
workers=${RSAFE_WORKERS:-0}; tokens=""; label=""

usage() { sed -n '2,/^# processes seen at once/p' "$0" | sed 's/^# \{0,1\}//' >&2; exit 2; }
mkdir -p "$POOL_DIR" "$(dirname "$LOG")"

case "${1:-}" in
  status)
    for i in $(seq 1 "$POOL_SIZE"); do
      f="$POOL_DIR/slot.$i.lock"; : >> "$f"
      if flock -n "$f" true; then echo "slot $i: free"
      else echo "slot $i: held  $(cat "$POOL_DIR/slot.$i.info" 2>/dev/null)"; fi
    done
    exit 0 ;;
  tail) tail -n "${2:-20}" "$LOG" 2>/dev/null; exit 0 ;;
  ""|-h|--help) usage ;;
esac

while [ $# -gt 0 ]; do
  case "$1" in
    -w) workers=$2; shift 2 ;;
    -t) tokens=$2; shift 2 ;;
    -m) VMEM=$2; shift 2 ;;
    -n) label=$2; shift 2 ;;
    --) shift; break ;;
    -*) usage ;;
    *) break ;;
  esac
done
[ $# -ge 1 ] || usage
[ -n "$tokens" ] || tokens=$((1 + workers))
case "$tokens" in ''|*[!0-9]*) echo "rsafe: tokens must be a whole number" >&2; exit 2 ;; esac
if [ "$tokens" -lt 1 ] || [ "$tokens" -gt "$POOL_SIZE" ]; then
  echo "rsafe: $tokens tokens asked, the pool has $POOL_SIZE" >&2; exit 2
fi

now() { date -u +%Y-%m-%dT%H:%M:%SZ; }
logline() { printf '%s\n' "$*" >> "$LOG"; }
cmdtext=$(printf '%q ' "$@"); cmdtext=${cmdtext% }
[ -n "$label" ] || label=$(basename "$1")

held=()
nested=0; nest_note=""
pool=$POOL_DIR; size=$POOL_SIZE; where="R tokens"
t_ask=$(date +%s.%N)
if [ -n "${RSAFE_ACTIVE:-}" ]; then
  if [ -z "${RSAFE_TOKENS:-}" ] || [ -z "${RSAFE_SUBPOOL:-}" ]; then
    # An outer call from an older rsafe.sh (or RSAFE_ACTIVE set by hand): its share is
    # unknown, so this call takes no tokens, as before.
    nested=1; nest_note=" note=outer_tokens_unknown"
  elif [ -d "$RSAFE_SUBPOOL" ]; then
    nested=2
    if [ "$tokens" -gt "$RSAFE_TOKENS" ]; then
      echo "rsafe: $tokens tokens asked inside an outer rsafe call that holds $RSAFE_TOKENS ($label);" \
           "give the outer call -t $tokens or more (the most R processes its command runs at once)" >&2
      logline "$(now) refused pid=$$ tokens=$tokens outer_tokens=$RSAFE_TOKENS label=$label"
      exit 2
    fi
    pool=$RSAFE_SUBPOOL; size=$RSAFE_TOKENS; where="tokens of the outer rsafe call"
  fi
  # else: the outer call has ended (its share is gone), so take tokens from the machine pool
fi
if [ $nested -ne 1 ]; then
  exec {QFD}>>"$pool/queue.lock"
  flock "$QFD"
  waited=0
  while :; do
    held=()
    for i in $(seq 1 "$size"); do
      exec {fd}>>"$pool/slot.$i.lock"
      if flock -n "$fd"; then
        held+=("$fd:$i")
        [ "${#held[@]}" -ge "$tokens" ] && break
      else
        exec {fd}>&-
      fi
    done
    [ "${#held[@]}" -ge "$tokens" ] && break
    for h in "${held[@]}"; do fd=${h%%:*}; exec {fd}>&-; done
    if [ $waited -eq 0 ]; then
      echo "rsafe: waiting for $tokens of $size $where ($label)" >&2
      logline "$(now) wait  pid=$$ tokens=$tokens label=$label$([ $nested -eq 2 ] && echo ' nested')"
      waited=1
    fi
    sleep 1
  done
  exec {QFD}>&-
fi
t_go=$(date +%s.%N)
slots=""
for h in "${held[@]}"; do
  i=${h#*:}; slots="$slots$i,"
  printf 'pid=%s tokens=%s since=%s label=%s cwd=%s cmd=%s\n' "$$" "$tokens" "$(now)" "$label" "$PWD" "$cmdtext" > "$pool/slot.$i.info"
done
slots=${slots%,}
case $nested in 1) slots=nested ;; 2) slots="nested:$slots" ;; esac
wait_s=$(awk -v a="$t_ask" -v b="$t_go" 'BEGIN { printf "%.0f", b - a }')
logline "$(now) start pid=$$ tokens=$tokens slots=$slots vmem_kb=$VMEM wait_s=$wait_s label=$label$nest_note cwd=$PWD cmd=$cmdtext"

export RSAFE_ACTIVE=1
# The share of this call, for rsafe calls inside the command (see "Nested calls").
subpool=""
if [ $nested -ne 1 ]; then
  subpool=$(mktemp -d "$POOL_DIR/sub.XXXXXX") || { echo "rsafe: cannot make $POOL_DIR/sub.*" >&2; exit 2; }
  export RSAFE_TOKENS=$tokens RSAFE_SUBPOOL=$subpool
fi
# A new session, so PSOCK workers that the shell detaches (reparented to init) are still
# found by their session id and can be stopped with the command.
( exec setsid -w bash -c 'ulimit -v "$0" || exit 125; exec "$@"' "$VMEM" "$@" ) &
cpid=$!
trap 'kill -TERM -- "-$cpid" 2>/dev/null || kill -TERM "$cpid" 2>/dev/null' TERM INT HUP

# Sample the memory of the processes under the command: its descendants plus every
# process in its session (detached workers).
stats="$POOL_DIR/.stats.$$"
echo "0 0 0 0" > "$stats"
mysid=$(ps -o sid= -p $$ | tr -d ' ')
(
  # close every inherited descriptor (slot locks, a caller's gate lock) so the sampler and
  # its short-lived children never hold a lock after the command ends
  for fdp in /proc/$BASHPID/fd/*; do n=${fdp##*/}; [ "$n" -gt 2 ] 2>/dev/null && eval "exec $n>&-" 2>/dev/null; done
  max_tree=0; max_proc=0; max_vsz=0; max_r=0
  while kill -0 "$cpid" 2>/dev/null; do
    ps -e -o pid=,ppid=,sid=,rss=,vsz=,args= 2>/dev/null | awk -v root="$cpid" -v mysid="$mysid" '
      { pp[$1] = $2; sd[$1] = $3; rss[$1] = $4; vsz[$1] = $5; cm[$1] = $6; ids[++n] = $1 }
      END {
        in_[root] = 1; changed = 1
        while (changed) { changed = 0
          for (i = 1; i <= n; i++) { p = ids[i]; if (!(p in in_) && (pp[p] in in_)) { in_[p] = 1; changed = 1 } } }
        for (p in in_) if ((p in sd) && sd[p] != mysid) ses[sd[p]] = 1
        for (i = 1; i <= n; i++) { p = ids[i]; if (sd[p] in ses) in_[p] = 1 }
        t = 0; m = 0; v = 0; r = 0
        for (p in in_) { if (!(p in rss)) continue; t += rss[p]; if (vsz[p] > v) v = vsz[p]
          h = rss[p]; f = "/proc/" p "/status"
          while ((getline line < f) > 0) if (line ~ /^VmHWM:/) { split(line, a, " "); if (a[2] + 0 > h) h = a[2] + 0 }
          close(f)
          if (h > m) m = h
          if (cm[p] ~ /\/bin\/exec\/R$/) r++ }   # the R interpreter itself, not Rscript or the R shell script
        print t, m, v, r }' > "$stats.now"
    read -r t m v r < "$stats.now" 2>/dev/null || { t=0; m=0; v=0; r=0; }
    [ "${t:-0}" -gt "$max_tree" ] && max_tree=$t
    [ "${m:-0}" -gt "$max_proc" ] && max_proc=$m
    [ "${v:-0}" -gt "$max_vsz" ] && max_vsz=$v
    [ "${r:-0}" -gt "$max_r" ] && max_r=$r
    echo "$max_tree $max_proc $max_vsz $max_r" > "$stats"
    sleep "$POLL"
  done
  rm -f "$stats.now"
) &
spid=$!

wait "$cpid"; rc=$?
# wait returns early when a trapped signal arrives; wait again for the real status
while kill -0 "$cpid" 2>/dev/null; do wait "$cpid"; rc=$?; done
kill "$spid" 2>/dev/null; wait "$spid" 2>/dev/null
{ read -r max_tree max_proc max_vsz max_r < "$stats"; } 2>/dev/null || { max_tree=0; max_proc=0; max_vsz=0; max_r=0; }
rm -f "$stats"
t_end=$(date +%s.%N)
wall_s=$(awk -v a="$t_go" -v b="$t_end" 'BEGIN { printf "%.1f", b - a }')
note=""
[ "$rc" -gt 128 ] && note=" signal=$((rc - 128))"
[ "$rc" -eq 125 ] && note=" note=ulimit_failed"
[ "$nested" -ne 1 ] && [ "${max_r:-0}" -gt "$tokens" ] && note="$note note=used_${max_r}_R_processes_with_${tokens}_tokens"
mb() { awk -v k="$1" 'BEGIN { printf "%.0f", k / 1024 }'; }
logline "$(now) end   pid=$$ tokens=$tokens exit=$rc wall_s=$wall_s peak_tree_mb=$(mb "$max_tree") peak_proc_mb=$(mb "$max_proc") peak_vsz_mb=$(mb "$max_vsz") peak_r_procs=$max_r label=$label$note"
for h in "${held[@]}"; do i=${h#*:}; rm -f "$pool/slot.$i.info"; done
[ -n "$subpool" ] && rm -rf "$subpool"
exit "$rc"
