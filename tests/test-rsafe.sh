#!/usr/bin/env bash
# Tests for rsafe.sh with a private pool folder (the machine pool is not touched).
# Usage: test-rsafe.sh <workdir> [--with-workers]
#   --with-workers also starts one R process with 2 PSOCK workers to check the counting.
set -uo pipefail
TOOLS=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
WORK=${1:?workdir}; WITH_WORKERS=${2:-}
rm -rf "$WORK"; mkdir -p "$WORK"
export RSAFE_POOL_DIR=$WORK/pool RSAFE_LOG=$WORK/rsafe.log RSAFE_POLL=0.2
R=$TOOLS/rsafe.sh
pass=0; fail=0
ok()  { pass=$((pass + 1)); echo "ok    $1"; }
bad() { fail=$((fail + 1)); echo "FAIL  $1"; }
stamp() { date +%s.%N; }
since() { awk -v a="$1" -v b="$(stamp)" 'BEGIN { printf "%.1f", b - a }'; }

# 1. Queueing: A takes 3, B takes 1 (pool of 4 is full), C asks 2 and must wait for A or B.
t0=$(stamp)
"$R" -n A -t 3 sleep 3 & a=$!
sleep 0.3
"$R" -n B -t 1 sleep 3 & b=$!
sleep 0.3
"$R" -n C -t 2 bash -c 'echo started > '"$WORK"'/c.started' 2> "$WORK/c.err" & c=$!
sleep 1
if [ ! -e "$WORK/c.started" ] && grep -q "waiting for 2 of 4" "$WORK/c.err"; then ok "C waits while A and B hold 4 tokens"; else bad "C did not wait"; fi
"$R" status > "$WORK/status.txt"
if [ "$(grep -c held "$WORK/status.txt")" -eq 4 ]; then ok "status shows 4 held slots"; else bad "status: $(cat "$WORK/status.txt")"; fi
wait $c; tc=$(since "$t0")
if awk -v t="$tc" 'BEGIN { exit !(t >= 2.9) }'; then ok "C ran after A and B ended (${tc}s)"; else bad "C finished too early (${tc}s)"; fi
wait $a $b
if [ "$("$R" status | grep -c free)" -eq 4 ]; then ok "all slots free afterwards"; else bad "slots still held"; fi

# 2. A request larger than the pool is refused at once.
if "$R" -t 5 true 2> /dev/null; then bad "5 tokens accepted"; else ok "5 tokens refused"; fi

# 3. Nested calls take their tokens from the outer call's share, not from the machine pool.
if timeout 20 "$R" -t 4 "$R" -t 2 true; then ok "nested call inside a 4-token run does not wait"; else bad "nested call blocked"; fi
grep -q 'start pid=.* slots=nested:1,2 .*label=true' "$RSAFE_LOG" && ok "the nested call holds 2 of the outer call's tokens" || bad "no nested:1,2 start line"
# 3b. The review case: an outer call with 1 token around a call that asks for 3 (-w 2).
#     The inner call is refused, so it never runs on a share it does not have.
rm -f "$WORK/inner.ran"
"$R" -n outer bash -c "'$R' -n inner-w2 -w 2 bash -c 'touch $WORK/inner.ran'" 2> "$WORK/nest.err"; rc=$?
if [ $rc -eq 2 ] && [ ! -e "$WORK/inner.ran" ] && grep -q "3 tokens asked inside an outer rsafe call that holds 1" "$WORK/nest.err"; then
  ok "a nested call that asks for more than the outer call holds is refused (exit 2)"
else bad "nested call over the outer share: exit $rc, ran: $([ -e "$WORK/inner.ran" ] && echo yes || echo no), $(cat "$WORK/nest.err")"; fi
grep -q 'refused pid=.* tokens=3 outer_tokens=1 label=inner-w2' "$RSAFE_LOG" && ok "the refusal is logged" || bad "no refused line in the log"
# 3c. While an outer 1-token call runs a nested 1-token call, the machine pool has 3 free
#     tokens: a separate 3-token call starts at once, a 4-token call waits.
"$R" -n outer1 -t 1 bash -c "'$R' -n inner1 -t 1 sleep 3" & o=$!
sleep 0.8
if [ "$("$R" status | grep -c held)" -eq 1 ]; then ok "outer and nested call hold 1 machine token together"; else bad "status: $("$R" status | tr '\n' ' ')"; fi
if timeout 10 "$R" -n other-t3 -t 3 true 2> "$WORK/o3.err" && ! grep -q waiting "$WORK/o3.err"; then ok "a 3-token call starts beside them"; else bad "the 3-token call waited"; fi
"$R" -n other-t4 -t 4 true 2> "$WORK/o4.err"
grep -q "waiting for 4 of 4" "$WORK/o4.err" && ok "a 4-token call waited for the outer call" || bad "the 4-token call did not wait"
wait $o
# 3d. Two nested calls side by side share the outer call's tokens: with -t 3 outside and
#     2 tokens each inside, the second waits for the first.
t0=$(stamp)
"$R" -n outer3 -t 3 bash -c "'$R' -n in-a -t 2 sleep 2 & '$R' -n in-b -t 2 sleep 2; wait" 2> "$WORK/inb.err"
tn=$(since "$t0")
if awk -v t="$tn" 'BEGIN { exit !(t >= 3.8) }' && grep -q "waiting for 2 of 3 tokens of the outer rsafe call" "$WORK/inb.err"; then
  ok "side-by-side nested calls wait for each other within the outer share (${tn}s)"
else bad "side-by-side nested calls: ${tn}s, $(cat "$WORK/inb.err")"; fi
# 3e. RSAFE_ACTIVE without the outer share (an older rsafe.sh outside, or set by hand):
#     no tokens taken, as before, and noted in the log.
if timeout 10 env RSAFE_ACTIVE=1 RSAFE_TOKENS= RSAFE_SUBPOOL= "$R" -n legacy -t 2 true; then ok "RSAFE_ACTIVE alone: runs without tokens"; else bad "RSAFE_ACTIVE alone failed"; fi
grep -q 'start pid=.* slots=nested .*label=legacy note=outer_tokens_unknown' "$RSAFE_LOG" && ok "noted as outer_tokens_unknown" || bad "no outer_tokens_unknown note"
# 3f. A call whose outer call has ended (its share is gone) takes machine tokens.
env RSAFE_ACTIVE=1 RSAFE_TOKENS=2 RSAFE_SUBPOOL="$WORK/gone" "$R" -n orphan -t 1 true
grep -q 'start pid=.* tokens=1 slots=1 .*label=orphan' "$RSAFE_LOG" && ok "an orphaned nested call takes a machine token" || bad "orphaned nested call: $(grep 'label=orphan' "$RSAFE_LOG")"
ls -d "$RSAFE_POOL_DIR"/sub.* > /dev/null 2>&1 && bad "sub-pool folders left behind: $(ls -d "$RSAFE_POOL_DIR"/sub.*)" || ok "no sub-pool folder left behind"

# 4. ulimit -v reaches the command and its children.
v=$("$R" -m 700000 bash -c 'ulimit -v')
if [ "$v" = 700000 ]; then ok "ulimit -v set to 700000"; else bad "ulimit -v is $v"; fi
v=$("$R" bash -c 'ulimit -v')
if [ "$v" = 5242880 ]; then ok "default ulimit -v 5242880 kB"; else bad "default ulimit -v is $v"; fi

# 5. Exit status is passed through.
"$R" bash -c 'exit 7'; rc=$?
if [ $rc -eq 7 ]; then ok "exit status 7 passed through"; else bad "exit status $rc"; fi

# 6. A killed wrapper: the command keeps its tokens until it ends, then they are free.
"$R" -n K -t 2 sleep 3 & k=$!
sleep 0.5; kill -9 $k; wait $k 2>/dev/null
if [ "$("$R" status | grep -c held)" -eq 2 ]; then ok "tokens stay held by the running command after the wrapper is killed"; else bad "tokens not held after kill: $("$R" status | tr '\n' ' ')"; fi
sleep 3.2
if [ "$("$R" status | grep -c free)" -eq 4 ]; then ok "tokens free once the command ends"; else bad "tokens leaked after kill"; fi

# 7. SIGTERM to the wrapper stops the command.
"$R" -n T sleep 30 & tpid=$!
sleep 0.5; kill -TERM $tpid; wait $tpid; rc=$?
if [ $rc -ne 0 ] && ! pgrep -f "sleep 30" > /dev/null; then ok "SIGTERM stops the command (exit $rc)"; else bad "SIGTERM: exit $rc"; fi

# 8. Log lines.
if grep -q 'end   pid=.* label=A' "$RSAFE_LOG" && grep -q 'start pid=.* tokens=3 ' "$RSAFE_LOG"; then ok "log has start and end lines"; else bad "log incomplete"; fi

# 9. Optional: an R process with 2 PSOCK workers is seen as 3 R processes.
if [ "$WITH_WORKERS" = --with-workers ]; then
  "$R" -n workers -w 2 Rscript -e 'cl <- parallel::makePSOCKcluster(2); x <- parallel::parSapply(cl, 1:2, function(i) { Sys.sleep(2); sum(numeric(5e6)) }); parallel::stopCluster(cl)'
  line=$(grep 'end .*label=workers' "$RSAFE_LOG")
  echo "      $line"
  if echo "$line" | grep -q 'peak_r_procs=3' && echo "$line" | grep -q 'tokens=3 exit=0'; then ok "2 workers counted: 3 R processes, 3 tokens"; else bad "worker count"; fi
  "$R" -n under -t 1 Rscript -e 'cl <- parallel::makePSOCKcluster(2); Sys.sleep(2); parallel::stopCluster(cl)'
  if grep 'end .*label=under' "$RSAFE_LOG" | grep -q 'note=used_3_R_processes_with_1_tokens'; then ok "an undercounted run is flagged in the log"; else bad "undercount not flagged"; fi
fi

echo "passed $pass, failed $fail"
[ $fail -eq 0 ]
