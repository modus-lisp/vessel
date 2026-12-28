#!/usr/bin/env python3
"""nv-serial.py LOG [OUTDIR] -- the files NV-BRINGUP sent over the serial console, back as files.

LOG is a capture of the console (QEMU -serial file, `qm terminal`, socat on the Proxmox serial
socket).  Each NVHEX block becomes OUTDIR/NAME.bin (a later block of the same name replaces an
earlier one) when its length and CRC-32 check; the "nv:" report lines go to OUTDIR/report.txt."""
import os, sys, zlib

def main():
    log = open(sys.argv[1], 'rb').read().decode('latin-1')
    out = sys.argv[2] if len(sys.argv) > 2 else '.'
    os.makedirs(out, exist_ok=True)
    blocks, cur, report = {}, None, []
    for raw in log.replace('\r', '').split('\n'):
        line = raw.strip()
        if line.startswith('nv: '):
            report.append(line[4:])
        if not line.startswith('NVHEX '):
            continue
        f = line.split()
        if len(f) == 4 and f[3] == 'BEGIN':
            cur = (f[1], int(f[2]), bytearray())
        elif len(f) == 4 and f[2] == 'END' and cur and cur[0] == f[1]:
            name, n, data = cur
            crc = zlib.crc32(bytes(data)) & 0xFFFFFFFF
            ok = len(data) == n and crc == int(f[3], 16)
            print('%-8s %8d bytes  crc %08X %s' % (name, len(data), crc, 'ok' if ok else 'BAD (want %d bytes, crc %s)' % (n, f[3])))
            if ok:
                blocks[name] = bytes(data)
            cur = None
        elif len(f) == 4 and cur and cur[0] == f[1]:
            off = int(f[2], 16)
            if off != len(cur[2]):
                print('%s: a gap at %X (have %X): block dropped' % (cur[0], off, len(cur[2])))
                cur = None
                continue
            try:
                cur[2].extend(bytes.fromhex(f[3]))
            except ValueError:
                print('%s: a damaged line at %X (bytes lost on the console): block dropped' % (cur[0], off))
                cur = None
    for name, data in blocks.items():
        open(os.path.join(out, name + '.bin'), 'wb').write(data)
    open(os.path.join(out, 'report.txt'), 'w').write('\n'.join(report) + '\n')
    print('%d files, %d report lines in %s' % (len(blocks), len(report), out))

if __name__ == '__main__':
    main()
