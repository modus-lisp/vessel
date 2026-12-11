#!/bin/sh
# build-desk.sh OUT-DIR: the Palm Tungsten|E2's desk image (modus board palmte2, vessel
# kernel/palm/palm-desk.lisp) -- its two fonts (IosevkaTerm at 16 and 28 pixels a em, rasterised by
# host/kindle/make-font.lisp), then the small image (no native tier: the device's 16 MB) as
# OUT-DIR/palm-desk.bin, its symbol map OUT-DIR/palm-desk.symmap, and its second stage
# OUT-DIR/palm-desk.bin.loader.  A saved core is what the device boots: modus scripts/arm32-core.py
# palm-desk.bin palm-desk-core.bin --board palmte2 --mb 22; then, paged (the code LZ4-compressed in
# RAM, decoded into a page cache on demand: 7.3 MB, not 14.7), tools/palm/palm-pack.lisp
# palm-desk.bin palm-desk-core.bin palm-desk.symmap MODUS.BIN; then tools/palm/palm-card.sh MODUS.BIN
# CARD.img 64 (or MODUS.BIN on the card).  The core as is boots too, unpaged, if it fits.
# MODUS_DIR (default ../modus), MODUS_GLASS_DIR (default ../glass), scribe MODUS_SCRIBE_DIR.
set -e
OUT=${1:?usage: build-desk.sh OUT-DIR}
VESSEL=$(cd "$(dirname "$0")/../.." && pwd)
MODUS=${MODUS_DIR:-$VESSEL/../modus}
GLASS=${MODUS_GLASS_DIR:-$VESSEL/../glass}
mkdir -p "$OUT"
OUT=$(cd "$OUT" && pwd)
TTF=$GLASS/fonts/IosevkaTerm-Regular.ttf
sbcl --script "$VESSEL/host/kindle/make-font.lisp" "$TTF" 16 "$OUT/palm-font.kfnt"
sbcl --script "$VESSEL/host/kindle/make-font.lisp" "$TTF" 28 "$OUT/palm-font-big.kfnt"
cd "$MODUS"
MODUS_VESSEL=$VESSEL MODUS_GLASS_DIR=$GLASS MODUS_ARM32_BOARD=palmte2 \
  MODUS_SHAKE=1 MODUS_SMALL_IMAGE=1 MODUS_NARROW_STRINGS=1 \
  MODUS_PALM_FONT="$OUT/palm-font.kfnt" MODUS_PALM_BIG_FONT="$OUT/palm-font-big.kfnt" \
  MODUS_CL_REPL_OUT="$OUT/palm-desk.bin" MODUS_SYMMAP="$OUT/palm-desk.symmap" \
  sbcl --dynamic-space-size 12288 --script mvm/build-arm32-cl-repl.lisp > "$OUT/palm-desk.log" 2>&1
echo "build-desk: $OUT/palm-desk.bin"
