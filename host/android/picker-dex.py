#!/usr/bin/env python3
# picker-dex.py FILE -- write the app's classes.dex: one activity,
#
#   public class org.modus_lisp.Picker extends android.app.Activity {
#       public Picker() { super(); }
#       protected native void onCreate(android.os.Bundle saved);
#       protected native void onActivityResult(int request, int result, android.content.Intent data);
#   }
#
# An activity's result reaches only the activity that asked for it, and the app's own activity is
# android.app.NativeActivity, whose onActivityResult is Java's.  So the image starts this one (an intent whose
# extra "modus.intent" is the intent to ask with, and "modus.id" the listener the answer goes to), and the
# launcher's C (modus-launcher.c, which registers both natives) asks, then hands the answer back as that listener's
# onActivityResult(request, result, data, picker); the image finishes the picker when it is done with the answer.  The constructor is the only code: Activity's, called.
# Written here, not compiled from Java, so building the app needs no JDK (as handler-dex.py).
import hashlib, struct, sys, zlib

def uleb(n):
    out = bytearray()
    while True:
        b = n & 0x7F; n >>= 7
        out.append(b | (0x80 if n else 0))
        if not n: return bytes(out)

ACT, INTENT, BUNDLE, PICKER = ("Landroid/app/Activity;", "Landroid/content/Intent;", "Landroid/os/Bundle;",
                               "Lorg/modus_lisp/Picker;")
S = sorted(["<init>", "I", ACT, INTENT, BUNDLE, PICKER, "V", "VIIL", "VL", "onActivityResult", "onCreate"])
si = {s: i for i, s in enumerate(S)}
T = sorted(["I", ACT, INTENT, BUNDLE, PICKER, "V"], key=lambda t: si[t])
ti = {t: i for i, t in enumerate(T)}
# protos: by return type, then parameters (type indices, shorter first)
P = sorted([("V", ()), ("VIIL", ("I", "I", INTENT)), ("VL", (BUNDLE,))],
           key=lambda p: (ti["V"], [ti[t] for t in p[1]]))
pi = {p[0]: i for i, p in enumerate(P)}
# methods: by class, then name, then proto
M = sorted([(ACT, "<init>", "V"), (PICKER, "<init>", "V"), (PICKER, "onActivityResult", "VIIL"),
            (PICKER, "onCreate", "VL")], key=lambda m: (ti[m[0]], si[m[1]], pi[m[2]]))
mi = {m: i for i, m in enumerate(M)}

HDR = 0x70
off_s = HDR
off_t = off_s + 4 * len(S)
off_p = off_t + 4 * len(T)
off_m = off_p + 12 * len(P)
off_c = off_m + 8 * len(M)
off_data = off_c + 32

data = bytearray()
def here(): return off_data + len(data)
def align4():
    while here() % 4: data.append(0)

type_lists = {}
for shorty, params in P:
    if params:
        align4()
        type_lists[shorty] = here()
        data += struct.pack("<I", len(params)) + b"".join(struct.pack("<H", ti[t]) for t in params)
first_tl = min(type_lists.values())

align4()
code = here()               # Picker.<init>: invoke-direct {v0}, Activity.<init>()V; return-void
insns = struct.pack("<HHHH", 0x1070, mi[(ACT, "<init>", "V")], 0x0000, 0x000e)
data += struct.pack("<HHHHII", 1, 1, 1, 0, 0, len(insns) // 2) + insns

class_data = here()
direct = [(mi[(PICKER, "<init>", "V")], 0x0001 | 0x10000, code)]           # public constructor
virtual = sorted([(mi[(PICKER, "onActivityResult", "VIIL")], 0x0004 | 0x0100, 0),   # protected native
                  (mi[(PICKER, "onCreate", "VL")], 0x0004 | 0x0100, 0)])
data += uleb(0) + uleb(0) + uleb(len(direct)) + uleb(len(virtual))
for group in (direct, virtual):
    prev = 0
    for idx, flags, off in group:
        data += uleb(idx - prev) + uleb(flags) + uleb(off)
        prev = idx

str_data = []
for s in S:
    str_data.append(here())
    data += uleb(len(s)) + s.encode() + b"\0"

align4()
map_off = here()
items = [(0x0000, 1, 0), (0x0001, len(S), off_s), (0x0002, len(T), off_t), (0x0003, len(P), off_p),
         (0x0005, len(M), off_m), (0x0006, 1, off_c), (0x1001, len(type_lists), first_tl), (0x2001, 1, code),
         (0x2000, 1, class_data), (0x2002, len(S), str_data[0]), (0x1000, 1, map_off)]
data += struct.pack("<I", len(items))
for ty, size, off in items:
    data += struct.pack("<HHII", ty, 0, size, off)
file_size = here()

body = bytearray()
body += b"".join(struct.pack("<I", o) for o in str_data)
body += b"".join(struct.pack("<I", si[t]) for t in T)
for shorty, params in P:
    body += struct.pack("<III", si[shorty], ti["V"], type_lists.get(shorty, 0))
for cls, name, shorty in M:
    body += struct.pack("<HHI", ti[cls], pi[shorty], si[name])
body += struct.pack("<IIIIIIII", ti[PICKER], 0x0001, ti[ACT], 0, 0xFFFFFFFF, 0, class_data, 0)
assert HDR + len(body) == off_data

hdr = bytearray(HDR)
hdr[0:8] = b"dex\n035\0"
struct.pack_into("<II", hdr, 32, file_size, HDR)
struct.pack_into("<I", hdr, 40, 0x12345678)                      # endian tag
struct.pack_into("<I", hdr, 52, map_off)
struct.pack_into("<II", hdr, 56, len(S), off_s)
struct.pack_into("<II", hdr, 64, len(T), off_t)
struct.pack_into("<II", hdr, 72, len(P), off_p)
struct.pack_into("<II", hdr, 88, len(M), off_m)
struct.pack_into("<II", hdr, 96, 1, off_c)
struct.pack_into("<II", hdr, 104, file_size - off_data, off_data)
dex = hdr + body + data
dex[12:32] = hashlib.sha1(dex[32:]).digest()
struct.pack_into("<I", dex, 8, zlib.adler32(bytes(dex[12:])))
open(sys.argv[1], "wb").write(dex)
