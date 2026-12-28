#!/bin/bash
# sleep-test.sh IMAGE LOADER OUT-DIR: the Palm asleep and awake again, in QEMU: by the power button, by an
# application button, by the RTC's alarm (ten times running), by itself when left alone or its battery is low, then the pen, the card, the backlight
# and the clock looked at.
# PALM_QEMU: a qemu-system-arm with qemu-palmte2.patch.  PALM_ROM=FILE: a dump of a Palm's own ROM (its first
# 30 KB do), whose code then brings it back instead of the machine's stand-in.  MB: its RAM (16).
# PALM_SLEEP_CLEAR=1 (with PALM_ROM): what the ROM clears as it starts is lost: passes if the Palm notices and starts anew.
IMAGE=$(realpath "${1:?usage: sleep-test.sh IMAGE LOADER OUT-DIR}"); LOADER=$(realpath "$2"); mkdir -p "$3"; R=$(realpath "$3")
P=$(cd "$(dirname "$0")" && pwd); : "${PALM_QEMU:?}"
if [ -n "$PALM_SLEEP_CLEAR" ]; then
  : "${PALM_ROM:?PALM_SLEEP_CLEAR needs it: the stand-in clears nothing}"
  python3 "$P/desk-run.py" "$IMAGE" "$R" --loader "$LOADER" --mb "${MB:-16}" --wait 60 "wait:4" "key:power" "wait:5" "key:power" "until:never" > "$R/desk.out" 2>&1
  grep "sleep:" "$R/qemu.err"; grep -q "sleep: woken" "$R/qemu.err" && grep -q "(exit 0)" "$R/desk.out" && { echo PASS; exit 0; }   # -no-reboot: a reset ends QEMU
  echo FAIL; tail -n 3 "$R/desk.out"; exit 1
fi
say() { echo "send:(print (list :$1 *pm-sleeps* *pm-woken-by* *pm-slept* *pm-touch-ok* (length *sd-file*) *pd-asleep*))"; }
python3 "$P/desk-run.py" "$IMAGE" "$R" --loader "$LOADER" --mb "${MB:-16}" --wait 120 \
  "wait:4" "send:(in-package :modus.mvm)" "wait:1" "send:(progn (setq *ut0* (get-universal-time) *it0* (get-internal-real-time)) (print (list :before (length *sd-file*))))" "until:(:BEFORE " \
  "shot:before" "key:power" "wait:6" "shot:asleep" "key:power" "wait:4" "$(say one)" "until:(:ONE " "shot:awake" \
  "key:power" "wait:4" "key:calendar" "wait:4" "$(say two)" "until:(:TWO " \
  "send:(progn (dotimes (i 10) (pd-sleep 2)) (print (list :many *pm-sleeps* *pm-woken-by* *pm-slept* *pm-touch-ok* (length *sd-file*) *pd-asleep*)))" "until:(:MANY " \
  "send:(progn (print (list :alone)) (setq *pd-idle-s* (- (* 60 *pd-auto-off*) 2)))" "wait:6" "key:power" "wait:4" "$(say auto)" "until:(:AUTO " \
  "send:(progn (print (list :flat)) (setq *pd-auto-off* nil *pd-low-mv* 9999 *pd-idle-s* 57))" "wait:6" "key:power" "wait:4" "send:(setq *pd-low-mv* 3500)" "$(say low)" "until:(:LOW " \
  "send:(print (list :light (%ip-in32 #x0C400000) (%ip-in32 #x0C400004) (%ip-in32 #x0C400008) (ldb (byte 1 24) (%ip-in32 #x0E200004))))" "until:(:LIGHT " \
  "send:(progn (gc) (print (list :clock (- (get-universal-time) *ut0*) (floor (- (get-internal-real-time) *it0*) internal-time-units-per-second))))" "until:(:CLOCK " \
  "send:(pd-go \"Info\")" "wait:3" "shot:info" "send:(pd-go \"Modus\")" "wait:2" "tap:60,120" "wait:3" "shot:tapped" \
  "send:(print (list :end *pd-ticks*))" "until:(:END " > "$R/desk.out" 2>&1; rc=$?
tr -d '\r' < "$R/console.txt" | grep -a "^(:"; grep "sleep:" "$R/qemu.err" | sort | uniq -c
ok() { tr -d '\r' < "$R/console.txt" | grep -aq "$1" || { echo "missing: $1"; rc=1; }; }
ok "^(:ONE 1 4 [0-9]* T [1-9][0-9]* NIL)"; ok "^(:TWO 2 2048 [0-9]* T [1-9][0-9]* NIL)"; ok "^(:MANY 12 2147483648 [12] T [1-9][0-9]* NIL)"; ok "^(:AUTO 13 4 [0-9]* T [1-9][0-9]* NIL)"; ok "^(:LOW 14 4 [0-9]* T [1-9][0-9]* NIL)"; ok "^(:LIGHT 0 128 255 1)"; ok "^(:END "
[ $rc = 0 ] && echo PASS || { echo FAIL; tail -n 3 "$R/desk.out"; exit 1; }
