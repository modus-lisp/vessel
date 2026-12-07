#!/bin/sh
# build-kindle.sh OUTDIR -- Modus for a jailbroken Kindle (PW2 and later: 8-bit grey e-ink).
#
# Writes into OUTDIR:
#   kindle-extra.lisp      the desk's source as the image bakes it: kernel/kindle/kindle-fb.lisp,
#                          glass's station clock (its IN-PACKAGE dropped, GLASS: made KDFB-),
#                          kernel/kindle/kindle-draw.lisp and kindle-keys.lisp,
#                          host/kindle/kindle-desk.lisp
#   modus-kindle           the hosted arm32 image with that source compiled in
#   kindle-font.kfnt       IosevkaTerm at 40 px, kindle-font-big.kfnt at 128 px (make-font.lisp)
#   extensions/modus/      a KUAL extension: copy the folder to the Kindle's extensions/ and
#                          pick "Modus" in KUAL (host/kindle/kual/)
#   modus-kindle-kual.zip  the same folder, zipped
#
# Run from a vessel checkout; modus is MODUS_DIR (default ../modus beside vessel), glass
# MODUS_GLASS_DIR (default ../glass), scribe MODUS_SCRIBE_DIR (make-font.lisp).
# MODUS_KINDLE_SKIP_IMAGE=1 reuses OUTDIR/modus-kindle (fonts and packaging only).
# MODUS_ARM32_JIT (default 1): the image carries arm32's native tier, so a DEFUN typed at the desk
# runs as machine code from its first call (modus docs/arm32.md); 0 leaves it interpreted.
set -eu
OUT=$1
VESSEL=$(cd "$(dirname "$0")/../.." && pwd)
HERE=$VESSEL/host/kindle
KERNEL=$VESSEL/kernel/kindle
MODUS=${MODUS_DIR:-$VESSEL/../modus}
GLASS=${MODUS_GLASS_DIR:-$VESSEL/../glass}
[ -f "$MODUS/mvm/build-arm32-cli.lisp" ] || { echo "build-kindle: no modus at $MODUS (set MODUS_DIR)" >&2; exit 2; }
[ -f "$GLASS/src/station-clock.lisp" ] || { echo "build-kindle: no glass at $GLASS (set MODUS_GLASS_DIR)" >&2; exit 2; }
mkdir -p "$OUT"
OUT=$(cd "$OUT" && pwd)

{
  cat "$KERNEL/kindle-fb.lisp"
  echo
  grep -v '(in-package' "$GLASS/src/station-clock.lisp" | sed 's/glass:/kdfb-/g'
  echo
  cat "$KERNEL/kindle-draw.lisp"
  echo
  cat "$KERNEL/kindle-keys.lisp"
  echo
  cat "$HERE/kindle-desk.lisp"
} > "$OUT/kindle-extra.lisp"

if [ "${MODUS_KINDLE_SKIP_IMAGE:-}" != 1 ]; then
  ( cd "$MODUS" && MODUS_ARM32_JIT=${MODUS_ARM32_JIT:-1} MODUS_VESSEL="$VESSEL" MODUS_EXTRA_SOURCE="$OUT/kindle-extra.lisp" MODUS_CLI_OUT="$OUT/modus-kindle" \
      sbcl --dynamic-space-size 12288 --script mvm/build-arm32-cli.lisp > "$OUT/build.log" 2>&1 ) \
    || { tail -30 "$OUT/build.log"; exit 1; }
  echo "image: $OUT/modus-kindle"
fi

TTF=$GLASS/fonts/IosevkaTerm-Regular.ttf
sbcl --script "$HERE/make-font.lisp" "$TTF" 40 "$OUT/kindle-font.kfnt"
sbcl --script "$HERE/make-font.lisp" "$TTF" 128 "$OUT/kindle-font-big.kfnt"

EXT=$OUT/extensions/modus
rm -rf "$OUT/extensions"; mkdir -p "$EXT"
cp "$HERE/kual/config.xml" "$HERE/kual/menu.json" "$HERE/kual/modus.sh" "$HERE/kual/probe.sh" "$EXT/"
cp "$OUT/modus-kindle" "$EXT/modus"
cp "$OUT/kindle-font.kfnt" "$OUT/kindle-font-big.kfnt" "$EXT/"
cp "$GLASS/fonts/OFL-Iosevka.md" "$EXT/"
chmod +x "$EXT/modus" "$EXT/modus.sh"
( cd "$OUT" && rm -f modus-kindle-kual.zip && python3 -c "
import os, zipfile
with zipfile.ZipFile('modus-kindle-kual.zip', 'w', zipfile.ZIP_DEFLATED) as z:
    for root, _, files in os.walk('extensions'):
        for f in files:
            p = os.path.join(root, f)
            i = zipfile.ZipInfo.from_file(p, p)
            z.write(p, p)
" )
echo "KUAL extension: $EXT  ($OUT/modus-kindle-kual.zip)"
