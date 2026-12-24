#!/usr/bin/env python3
"""palm-slots.py CARD IMAGE -- IMAGE onto CARD (an image file, or an SD card's device, not mounted) as MODUS.BIN,
in the two files an update on the Palm writes in turn (signer/update.lisp), each with clusters for 14.5 MB, the
most the update takes.  A file's entry says its image's own size, for the loader, though its clusters go on.
A card that has a MODUS.BIN keeps it, as MODUS.OLD; else the second file is MODUS.NEW, zeros.
Each file is read back before the one it replaces goes, so the card always holds a whole image under a name the
loader takes.  30 MB written: some 8 minutes to a Palm by USB.  Needs mtools."""
import os, struct, subprocess, sys, tempfile
card, image = sys.argv[1:3]
SLOT = 0xE80000                                   # signer/update.lisp's +UP-MOST+
data = open(image, 'rb').read()
if len(data) > SLOT: sys.exit(f'palm-slots: {image} is {len(data)} bytes, more than {SLOT}')
f = open(card, 'r+b', buffering=0)
def flush():
    os.fsync(f.fileno())
    if os.path.realpath(card).startswith('/dev/'): subprocess.run(['blockdev', '--flushbufs', card], check=True)
def sec(n, k=1): f.seek(n * 512); return bytearray(f.read(512 * k))
b, first = sec(0), 0
if b[0] not in (0xEB, 0xE9): first = struct.unpack_from('<I', b, 0x1C6)[0]; b = sec(first)
at = f'{card}@@{first * 512}'
def m(*a, ok=False):
    r = subprocess.run([a[0], '-i', at, *a[1:]], capture_output=True, text=True); flush()
    if r.returncode and not ok: sys.exit(f'palm-slots: {" ".join(a)}: {r.stderr.strip()}')
    return r.returncode == 0
def get(name):
    with tempfile.TemporaryDirectory() as d: return open(d + '/f', 'rb').read() if m('mcopy', '-n', '::' + name, d + '/f', ok=True) else None
def size(name, n):
    """NAME's size in its directory entry."""
    spc, res, nfat, nroot, f16 = b[13], *struct.unpack_from('<H', b, 14), b[16], *struct.unpack_from('<H', b, 17), *struct.unpack_from('<H', b, 22)
    fat = first + res; root = fat + nfat * (f16 or struct.unpack_from('<I', b, 36)[0])
    if f16: sectors = range(root, root + (nroot * 32 + 511) // 512)
    else:
        c, sectors = struct.unpack_from('<I', b, 44)[0], []
        while c < 0x0FFFFFF8:
            sectors += range(root + (c - 2) * spc, root + (c - 1) * spc)
            c = struct.unpack_from('<I', sec(fat + c // 128), c % 128 * 4)[0] & 0x0FFFFFFF
    for s in sectors:
        d = sec(s)
        for e in range(0, 512, 32):
            if d[e:e + 11] == b'%-8s%-3s' % tuple(name.encode().split(b'.')) and not d[e + 11] & 0x18:
                struct.pack_into('<I', d, e + 28, n); f.seek(s * 512); f.write(d); flush(); return
    sys.exit(f'palm-slots: no {name} entry')
def put(name, v, n):
    """V in a whole slot as NAME, its size N, read back; on a difference it is deleted."""
    with tempfile.NamedTemporaryFile() as t:
        t.write(v); t.truncate(SLOT); t.flush(); m('mcopy', t.name, '::' + name)
    size(name, n)
    if get(name) != v[:n]: m('mdel', '::' + name); sys.exit(f'palm-slots: {name} did not read back as written')
    print(f'palm-slots: {name}, {n} bytes', flush=True)
had = get('MODUS.BIN')
if had is None and get('MODUS.OLD') is not None: sys.exit('palm-slots: MODUS.OLD but no MODUS.BIN: rename it first')
if had is not None and len(had) > SLOT: sys.exit('palm-slots: the MODUS.BIN there is too big')
m('mdel', '::MODUS.NEW', ok=True)
if had is None: put('MODUS.BIN', data, len(data)); put('MODUS.NEW', bytes(SLOT), SLOT)
else:
    m('mdel', '::MODUS.OLD', ok=True)             # now MODUS.BIN alone; then the new one beside it
    put('MODUS.NEW', data, len(data))
    m('mren', '::MODUS.BIN', '::MODUS.OLD'); m('mren', '::MODUS.NEW', '::MODUS.BIN')
    m('mdel', '::MODUS.OLD'); put('MODUS.NEW', had, len(had)); m('mren', '::MODUS.NEW', '::MODUS.OLD')
