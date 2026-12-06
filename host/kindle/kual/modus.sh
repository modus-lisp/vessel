#!/bin/sh
# modus.sh -- KUAL's "Modus": the Lisp desk on the e-ink screen, then the Kindle back.
# The framework's UI (cvm, and the awesome window manager) is paused while the desk runs, so the
# two do not draw over each other, and resumed after; the desk grabs the touch panel itself.
# Log: modus.log beside this script.  Tap "exit" or enter (quit) to leave.
cd "$(dirname "$0")" || exit 1
exec > modus.log 2>&1
lipc-set-prop com.lab126.powerd preventScreenSaver 1 2>/dev/null
killall -STOP cvm awesome 2>/dev/null
sleep 1
MODUS_KINDLE_ZONE=$(date +%z) ./modus --dynamic-space-size 96 --eval '(modus-int::kindle-desk)' --quit
echo "modus exited: $?"
killall -CONT awesome cvm 2>/dev/null
lipc-set-prop com.lab126.powerd preventScreenSaver 0 2>/dev/null
lipc-set-prop com.lab126.appmgrd start app://com.lab126.booklet.home 2>/dev/null
exit 0
