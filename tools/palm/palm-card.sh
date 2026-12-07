#!/bin/sh
# palm-card.sh IMAGE CARD [MB] -- an SD card image for the Palm Tungsten|E2's second stage (modus
# boot/boot-arm32-palm-loader.lisp): MB megabytes (default 128), a partition table, one FAT32
# partition from sector 2048, IMAGE (a palmte2 build, with its saved core) in its root as MODUS.BIN.
# For QEMU's tosa (tools/iphone/glass-drive.py --sd CARD); on the device the card is Palm OS's own,
# and MODUS.BIN goes onto it beside its files.  Needs mtools.
set -e
IMAGE=${1:?usage: palm-card.sh IMAGE CARD [MB]}; CARD=${2:?usage: palm-card.sh IMAGE CARD [MB]}; MB=${3:-128}
rm -f "$CARD"; truncate -s ${MB}M "$CARD"
python3 - "$CARD" "$MB" <<'PY'
import struct, sys
card, mb = sys.argv[1], int(sys.argv[2])
mbr = bytearray(512)
mbr[0x1BE:0x1CE] = bytes([0, 0, 0, 0, 0x0C, 0, 0, 0]) + struct.pack('<II', 2048, mb * 2048 - 2048)
mbr[0x1FE:0x200] = b'\x55\xAA'
with open(card, 'r+b') as f: f.write(mbr)
PY
mformat -i "$CARD"@@1M -F -v MODUS ::
mcopy -i "$CARD"@@1M "$IMAGE" ::MODUS.BIN
mdir -i "$CARD"@@1M ::
