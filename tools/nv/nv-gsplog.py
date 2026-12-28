#!/usr/bin/env python3
"""nv-gsplog.py LOG.bin [OTHER.bin] -- GSP-RM's log buffer as records; with OTHER, only where the two differ.

A buffer is a count of 64-bit words (all ever written: it is a ring) and the words.  A record is its
arguments, the address of its message's description, a timestamp in ns.  The descriptions (format
strings, file names, lines) are in the firmware's .logging section, which the public
gsp-570.144.bin does not carry, so a message shows as its address: the same in every run of one
firmware.  An argument that is an RM status by value is named; that is a guess.
"""
import struct
import sys

STATUS = {0x03: 'BUSY_RETRY', 0x0F: 'GPU_IS_LOST', 0x1A: 'INSUFFICIENT_RESOURCES', 0x1B: 'INSUFFICIENT_PERMISSIONS',
          0x1F: 'INVALID_ARGUMENT', 0x22: 'INVALID_CLASS', 0x31: 'INVALID_OBJECT', 0x33: 'INVALID_OBJECT_HANDLE',
          0x36: 'INVALID_OBJECT_PARENT', 0x3A: 'INVALID_PARAM_STRUCT', 0x40: 'INVALID_STATE', 0x55: 'NOT_READY',
          0x56: 'NOT_SUPPORTED', 0x57: 'OBJECT_NOT_FOUND', 0x59: 'OPERATING_SYSTEM', 0x62: 'STATE_IN_USE',
          0x65: 'TIMEOUT', 0xFFFF: 'GENERIC'}


def meta(w):
    return 0x20000000 <= w < 0x30000000 and w % 8 == 0


def records(path):
    d = open(path, 'rb').read()
    d += bytes(-len(d) % 8)                     # the serial dump leaves off trailing zeros
    w = struct.unpack('<%dQ' % (len(d) // 8), d)
    put, ring = w[0], list(w[1:])
    if put > len(ring):                         # wrapped (or cut short): the oldest first
        ring = ring[put % len(ring):] + ring[:put % len(ring)] if len(ring) >= 0x1FFF else ring
    else:
        ring = ring[:put]
    out, args, last, i = [], [], 0, 0
    while i < len(ring):
        # a description's address followed by a time not before the last one's
        if meta(ring[i]) and i + 1 < len(ring) and last <= ring[i + 1] < last + 10**13 and ring[i + 1] > 10**6:
            out.append((ring[i + 1], ring[i], args))
            last, args = ring[i + 1], []
            i += 2
        else:
            args.append(ring[i])
            i += 1
    return put, out, args


def show(r, t0):
    t, m, a = r
    named = [('%x' % x) + ('(%s?)' % STATUS[x] if x in STATUS and x > 0x0F else '') for x in a]
    return '%12.3f ms  %08x  %s' % ((t - t0) / 1e6, m, ' '.join(named))


def main():
    put, a, rest = records(sys.argv[1])
    if len(sys.argv) < 3:
        print('%d words written, %d records%s' % (put, len(a), ', %d words left over' % len(rest) if rest else ''))
        for r in a:
            print(show(r, a[0][0]))
        return
    import difflib
    _, b, _ = records(sys.argv[2])
    sm = difflib.SequenceMatcher(None, [(m, tuple(x)) for _, m, x in a], [(m, tuple(x)) for _, m, x in b], autojunk=False)
    for op, i, j, k, l in sm.get_opcodes():
        if op == 'equal':
            print('          ... %d the same' % (j - i))
        for r in a[i:j] if op != 'equal' else []:
            print('-', show(r, a[0][0]))
        for r in b[k:l] if op != 'equal' else []:
            print('+', show(r, b[0][0]))


main()
