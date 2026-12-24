#!/usr/bin/env python3
"""palm-slots.py CARD IMAGE -- IMAGE onto CARD (an image file, or an SD card's device, not mounted) as MODUS.BIN,
and MODUS.NEW beside it: the two files an update on the Palm writes in turn (signer/update.lisp), each with
clusters for 14.5 MB, the most the update takes.  MODUS.BIN's entry says the image's own size, for the
loader, though its clusters go on.  Files of those names, and MODUS.OLD, are replaced.  Needs mtools."""
import os, struct, subprocess, sys, tempfile
card, image = sys.argv[1:3]
SLOT = 0xE80000                                   # signer/update.lisp's +UP-MOST+
data = open(image, 'rb').read()
if len(data) > SLOT: sys.exit(f'palm-slots: {image} is {len(data)} bytes, more than {SLOT}')
f = open(card, 'r+b')
def sec(n, k=1): f.seek(n * 512); return bytearray(f.read(512 * k))
b, first = sec(0), 0
if b[0] not in (0xEB, 0xE9): first = struct.unpack_from('<I', b, 0x1C6)[0]; b = sec(first)
at = f'{card}@@{first * 512}'
def m(*a, ok=False): return subprocess.run(a, check=not ok, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL if ok else None)
for n in ('MODUS.BIN', 'MODUS.OLD', 'MODUS.NEW'): m('mdel', '-i', at, '::' + n, ok=True)
with tempfile.NamedTemporaryFile() as t:
    t.write(data); t.truncate(SLOT); t.flush()
    m('mcopy', '-i', at, t.name, '::MODUS.BIN')
    t.seek(0); t.write(bytes(len(data))); t.flush()
    m('mcopy', '-i', at, t.name, '::MODUS.NEW')
# MODUS.BIN's size in its directory entry
spc, res, nfat, nroot, f16 = b[13], *struct.unpack_from('<H', b, 14), b[16], *struct.unpack_from('<H', b, 17), *struct.unpack_from('<H', b, 22)
fat, size = first + res, f16 or struct.unpack_from('<I', b, 36)[0]
root = fat + nfat * size
if f16: sectors = range(root, root + (nroot * 32 + 511) // 512)
else:
    c, sectors = struct.unpack_from('<I', b, 44)[0], []
    while c < 0x0FFFFFF8:
        sectors += range(root + (c - 2) * spc, root + (c - 1) * spc)
        c = struct.unpack_from('<I', sec(fat + c // 128), c % 128 * 4)[0] & 0x0FFFFFFF
for s in sectors:
    d = sec(s)
    for e in range(0, 512, 32):
        if d[e:e + 11] == b'MODUS   BIN' and not d[e + 11] & 0x18:
            struct.pack_into('<I', d, e + 28, len(data)); f.seek(s * 512); f.write(d); f.flush(); os.fsync(f.fileno()); sys.exit(0)
sys.exit('palm-slots: no MODUS.BIN entry')
