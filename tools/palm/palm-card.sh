#!/bin/sh
# palm-card.sh IMAGE CARD [MB] -- an SD card image for the Palm Tungsten|E2's second stage (modus
# boot/boot-arm32-palm-loader.lisp): MB megabytes (default 128), a partition table, one FAT
# partition from sector 2048 (FAT32; FAT=16 in the environment: FAT16, as the device's card), IMAGE
# (a palmte2 build, with its saved core) in its root as MODUS.BIN, with MODUS.NEW for an update to be
# written to (palm-slots.py: 29 MB for the two), and MODUS.DAT, 64 KB of zeros:
# the desk's own file (kernel/palm/palm-sd.lisp writes it in place, never allocating).
# For QEMU's tosa (tools/iphone/glass-drive.py --sd CARD); on the device the card is Palm OS's own,
# and MODUS.BIN goes onto it beside its files.  Needs mtools.
set -e
IMAGE=${1:?usage: palm-card.sh IMAGE CARD [MB]}; CARD=${2:?usage: palm-card.sh IMAGE CARD [MB]}; MB=${3:-128}
rm -f "$CARD"; truncate -s ${MB}M "$CARD"
python3 - "$CARD" "$MB" <<'PY'
import struct, sys
card, mb = sys.argv[1], int(sys.argv[2])
mbr = bytearray(512)
import os
kind = 0x06 if os.environ.get('FAT') == '16' else 0x0C
mbr[0x1BE:0x1CE] = bytes([0, 0, 0, 0, kind, 0, 0, 0]) + struct.pack('<II', 2048, mb * 2048 - 2048)
mbr[0x1FE:0x200] = b'\x55\xAA'
with open(card, 'r+b') as f: f.write(mbr)
PY
if [ "$FAT" = 16 ]; then mformat -i "$CARD"@@1M -v MODUS ::; else mformat -i "$CARD"@@1M -F -v MODUS ::; fi
python3 "$(dirname "$0")/palm-slots.py" "$CARD" "$IMAGE"
head -c 65536 /dev/zero > "$CARD.dat"
mcopy -i "$CARD"@@1M "$CARD.dat" ::MODUS.DAT
rm -f "$CARD.dat"
mdir -i "$CARD"@@1M ::
