#!/bin/sh
# build-bare.sh OUTDIR -- the bare-metal Kindle image with the e-ink desk: OUTDIR/modus-kindle-bare.bin,
# and its fonts.  MODUS_KINDLE_BOARD picks the board (modus boot/boot-arm32-cl.lisp):
#   kindle-sabrelite  (default) QEMU's sabrelite, the PW4's Cortex-A9 MPCore: what bare-harness.py runs
#   kindle            the PW4 itself (i.MX6SLL, RAM at #x80000000, the SNVS RTC read)
#   kindle-kt3        a Kindle 8th gen (KT3: i.MX6SL, 600 x 800), the same map
# MODUS_KINDLE_PANEL (kt3 or pw4, default kt3) is the simulator's panel and fonts.
# MODUS_ARM32_JIT (default 1): the image carries arm32's native tier, so a DEFUN typed at the desk
# runs as machine code from its first call (modus docs/arm32.md); 0 leaves it interpreted.
#   then:  tools/kindle/bare-harness.py OUTDIR/modus-kindle-bare.bin RUNDIR --form '(+ 1 2)'
# Run from a vessel checkout; modus is MODUS_DIR (default ../modus beside vessel), glass
# MODUS_GLASS_DIR (default ../glass), scribe MODUS_SCRIBE_DIR (host/kindle/make-font.lisp).
# The desk's source is vessel kernel/kindle/ (read by modus mvm/build-cl-repl-common.lisp %KINDLE-TEXT).
set -eu
OUT=$1
VESSEL=$(cd "$(dirname "$0")/../.." && pwd)
MODUS=${MODUS_DIR:-$VESSEL/../modus}
GLASS=${MODUS_GLASS_DIR:-$VESSEL/../glass}
[ -f "$MODUS/mvm/build-arm32-cl-repl.lisp" ] || { echo "build-bare: no modus at $MODUS (set MODUS_DIR)" >&2; exit 2; }
[ -f "$GLASS/src/station-clock.lisp" ] || { echo "build-bare: no glass at $GLASS (set MODUS_GLASS_DIR)" >&2; exit 2; }
mkdir -p "$OUT"; OUT=$(cd "$OUT" && pwd)
BOARD=${MODUS_KINDLE_BOARD:-kindle-sabrelite}
# RAM up to #x9F000000: the EPDC's buffers above it (kernel/kindle/kindle-epdc.lisp MEMORY)
case $BOARD in
  kindle|kindle-kt3) RAMENV="MODUS_ARM32_RAM_MB=496" ;;   # #x80000000 + 496 MB: the top 16 MB the EPDC's
  kindle-sabrelite) RAMENV="" ;;                           # RAM from the device tree, as Linux reads it
  *) echo "build-bare: MODUS_KINDLE_BOARD=$BOARD: kindle, kindle-kt3 or kindle-sabrelite" >&2; exit 2 ;;
esac
case $BOARD in kindle) PANEL=pw4 ;; kindle-kt3) PANEL=kt3 ;; *) PANEL=${MODUS_KINDLE_PANEL:-kt3} ;; esac
# the fonts for the panel: the PW4's 300 dpi takes 40 and 64 px, the KT3's 167 dpi 24 and 40
case $PANEL in pw4) SMALL=40 BIG=64 ;; *) SMALL=24 BIG=40 ;; esac
TTF=$GLASS/fonts/IosevkaTerm-Regular.ttf
sbcl --script "$VESSEL/host/kindle/make-font.lisp" "$TTF" $SMALL "$OUT/kindle-font.kfnt"
sbcl --script "$VESSEL/host/kindle/make-font.lisp" "$TTF" $BIG "$OUT/kindle-font-big.kfnt"
( cd "$MODUS" && env MODUS_VESSEL="$VESSEL" MODUS_GLASS_DIR="$GLASS" MODUS_ARM32_BOARD=$BOARD MODUS_KINDLE_PANEL=$PANEL MODUS_ARM32_JIT=${MODUS_ARM32_JIT:-1} $RAMENV \
    MODUS_KINDLE_FONT="$OUT/kindle-font.kfnt" MODUS_KINDLE_BIG_FONT="$OUT/kindle-font-big.kfnt" \
    MODUS_CL_REPL_OUT="$OUT/modus-kindle-bare.bin" \
    sbcl --dynamic-space-size 12288 --script mvm/build-arm32-cl-repl.lisp > "$OUT/build.log" 2>&1 ) \
  || { tail -30 "$OUT/build.log"; exit 1; }
echo "image ($BOARD, panel $PANEL): $OUT/modus-kindle-bare.bin"
