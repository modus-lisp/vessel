#!/bin/bash
# mame-run.sh DIR MACHINE RAM TAG FORMS [SECONDS] -- a REPL session on DIR/c.hd.chd by the
# screen console (mame-screen.lua beside it); transcript in $RSS/qd/TAG.txt.  macclasc and
# friends run Debian bookworm's MAME 0.251; macqd950/macqd700 a MAME 0.289 built from source
# (make SUBTARGET=qd SOURCES=src/mame/apple/macquadra700.cpp), which also needs FAKESCREEN=0x600000.
# FLOP1=DISK-1 (and FLOP2=DISK-2, inserted when disk 1 is ejected): boot floppies instead of the
# CHD -- the 8 MB core floppies (scripts/mac68k-floppy.lisp --core) on the Quadra 950:
#   FLOP1=fl-1 FLOP2=fl-2 FAKESCREEN=0x7E8000 SCREENROW=80 REGION=0x540000 \
#     mame-run.sh . macqd950 8M TAG '(+ 1 2)|(defun sq (x) (* x x))'
D=$(readlink -f $1); M=$2; RAM=$3; T=$4; F=$5; S=${6:-300}; RSS=${RSS:-/tmp/rss}
HERE=$(dirname "$(readlink -f "$0")")
if [ -n "${FLOP1:-}" ]; then MEDIA="-flop $(readlink -f $FLOP1)"; [ -n "${FLOP2:-}" ] && export FLOP2=$(readlink -f $FLOP2)
else MEDIA="-hard $D/c.hd.chd"; fi
mkdir -p $RSS/qd; cd $RSS/qd
case $M in
  macqd700|macqd950) export LD_LIBRARY_PATH=$RSS/mdev/root/usr/lib/x86_64-linux-gnu; BIN=$RSS/msrc/mame/qd
                     export FAKESCREEN=${FAKESCREEN:-0x600000} ;;
  *) export LD_LIBRARY_PATH=$(cat $RSS/mame/ldpath); BIN=$RSS/mame/root/usr/games/mame ;;
esac
export HOME=$RSS/mame
REGION=${REGION:-0x2B0000} MAC_OUT=$RSS/qd/$T.txt MAC_SNAP=$RSS/qd/$T.png MAC_FORMS="$F" MAC_SECONDS=$S \
  timeout 3000 $BIN $M -rompath $RSS/mame/roms -ramsize $RAM $MEDIA -video none -sound none \
  -nothrottle -skip_gameinfo -autoboot_script $HERE/mame-screen.lua > $RSS/qd/$T.log 2>&1
cat $RSS/qd/$T.txt
