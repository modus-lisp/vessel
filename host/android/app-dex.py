#!/usr/bin/env python3
# app-dex.py FILE -- write the app's classes.dex: the classes Android must find in the app itself, each a framework
# class's subclass whose methods are the launcher's C (modus-launcher.c registers them).  Their only code is the
# constructor, the superclass's called.  Written here, not compiled from Java, so building the app needs no JDK (as
# handler-dex.py).
#
#   org.modus_lisp.Picker extends android.app.Activity
#       native onCreate(Bundle); native onActivityResult(int, int, Intent)
#     An activity's result reaches only the activity that asked for it, and the app's own activity is
#     android.app.NativeActivity, whose onActivityResult is Java's.  So the image starts this one (an intent whose
#     extra "modus.intent" is the intent to ask with, and "modus.id" the listener the answer goes to); the launcher
#     asks, then hands the answer back as that listener's onActivityResult(request, result, data, picker), and the
#     image finishes the picker when it is done with the answer.
#
#   org.modus_lisp.MediaCallback extends android.media.session.MediaSession$Callback
#       int id; native onPlay(), onPause(), onStop(), onSkipToNext(), onSkipToPrevious(), onSeekTo(long)
#     A media session's buttons: each call becomes listener ID's call of the same name.  (An abstract class, which
#     the JNI bridge's proxies -- interfaces only -- cannot stand in for.)
import hashlib, struct, sys, zlib

PROTECTED, PUBLIC, NATIVE, CONSTRUCTOR = 0x0004, 0x0001, 0x0100, 0x10000

CLASSES = [
    {"name": "Lorg/modus_lisp/Picker;", "super": "Landroid/app/Activity;", "fields": [],
     "natives": [("onCreate", "V", ["Landroid/os/Bundle;"], PROTECTED),
                 ("onActivityResult", "V", ["I", "I", "Landroid/content/Intent;"], PROTECTED)]},
    {"name": "Lorg/modus_lisp/MediaCallback;", "super": "Landroid/media/session/MediaSession$Callback;",
     "fields": [("id", "I")],
     "natives": [(m, "V", [], PUBLIC) for m in ("onPlay", "onPause", "onStop", "onSkipToNext", "onSkipToPrevious")]
                + [("onSeekTo", "V", ["J"], PUBLIC)]},
]

def uleb(n):
    out = bytearray()
    while True:
        b = n & 0x7F; n >>= 7
        out.append(b | (0x80 if n else 0))
        if not n: return bytes(out)

def shorty_of(ret, params):
    return "".join("L" if t[0] in "L[" else t for t in [ret] + params)

# what is named: strings, types, protos, fields, methods
protos, fields, methods, types, strings = set(), set(), set(), set(), set()
for c in CLASSES:
    types |= {c["name"], c["super"]}
    protos.add(("V", ()))
    methods |= {(c["super"], "<init>", ("V", ())), (c["name"], "<init>", ("V", ()))}
    for fname, ftype in c["fields"]:
        fields.add((c["name"], fname, ftype)); types.add(ftype); strings.add(fname)
    for mname, ret, params, _ in c["natives"]:
        protos.add((ret, tuple(params))); methods.add((c["name"], mname, (ret, tuple(params)))); strings.add(mname)
for ret, params in protos:
    types |= {ret, *params}; strings.add(shorty_of(ret, list(params)))
strings |= types | {"<init>"}

S = sorted(strings)
si = {s: i for i, s in enumerate(S)}
T = sorted(types, key=lambda t: si[t])
ti = {t: i for i, t in enumerate(T)}
P = sorted(protos, key=lambda p: (ti[p[0]], [ti[t] for t in p[1]]))
pi = {p: i for i, p in enumerate(P)}
F = sorted(fields, key=lambda f: (ti[f[0]], si[f[1]], ti[f[2]]))
fi = {f: i for i, f in enumerate(F)}
M = sorted(methods, key=lambda m: (ti[m[0]], si[m[1]], pi[m[2]]))
mi = {m: i for i, m in enumerate(M)}

HDR = 0x70
off_s = HDR
off_t = off_s + 4 * len(S)
off_p = off_t + 4 * len(T)
off_f = off_p + 12 * len(P)
off_m = off_f + 8 * len(F)
off_c = off_m + 8 * len(M)
off_data = off_c + 32 * len(CLASSES)

data = bytearray()
def here(): return off_data + len(data)
def align4():
    while here() % 4: data.append(0)

type_lists = {}
for ret, params in P:
    if params:
        align4()
        type_lists[(ret, params)] = here()
        data += struct.pack("<I", len(params)) + b"".join(struct.pack("<H", ti[t]) for t in params)

codes = {}
for c in CLASSES:          # the constructor: invoke-direct {v0}, Super.<init>()V; return-void
    align4()
    codes[c["name"]] = here()
    insns = struct.pack("<HHHH", 0x1070, mi[(c["super"], "<init>", ("V", ()))], 0x0000, 0x000e)
    data += struct.pack("<HHHHII", 1, 1, 1, 0, 0, len(insns) // 2) + insns

class_datas = {}
for c in CLASSES:
    class_datas[c["name"]] = here()
    inst = sorted(fi[(c["name"], f, t)] for f, t in c["fields"])
    direct = [(mi[(c["name"], "<init>", ("V", ()))], PUBLIC | CONSTRUCTOR, codes[c["name"]])]
    virtual = sorted((mi[(c["name"], m, (r, tuple(p)))], acc | NATIVE, 0) for m, r, p, acc in c["natives"])
    data += uleb(0) + uleb(len(inst)) + uleb(len(direct)) + uleb(len(virtual))
    prev = 0
    for idx in inst:
        data += uleb(idx - prev) + uleb(PUBLIC); prev = idx
    for group in (direct, virtual):
        prev = 0
        for idx, flags, off in group:
            data += uleb(idx - prev) + uleb(flags) + uleb(off); prev = idx

str_data = []
for s in S:
    str_data.append(here())
    data += uleb(len(s)) + s.encode() + b"\0"

align4()
map_off = here()
items = [(0x0000, 1, 0), (0x0001, len(S), off_s), (0x0002, len(T), off_t), (0x0003, len(P), off_p)]
if F: items.append((0x0004, len(F), off_f))
items += [(0x0005, len(M), off_m), (0x0006, len(CLASSES), off_c)]
if type_lists: items.append((0x1001, len(type_lists), min(type_lists.values())))
items += [(0x2001, len(codes), min(codes.values())), (0x2000, len(class_datas), min(class_datas.values())),
          (0x2002, len(S), str_data[0]), (0x1000, 1, map_off)]
data += struct.pack("<I", len(items))
for ty, size, off in items:
    data += struct.pack("<HHII", ty, 0, size, off)
file_size = here()

body = bytearray()
body += b"".join(struct.pack("<I", o) for o in str_data)
body += b"".join(struct.pack("<I", si[t]) for t in T)
for ret, params in P:
    body += struct.pack("<III", si[shorty_of(ret, list(params))], ti[ret], type_lists.get((ret, params), 0))
for cls, name, ftype in F:
    body += struct.pack("<HHI", ti[cls], ti[ftype], si[name])
for cls, name, proto in M:
    body += struct.pack("<HHI", ti[cls], pi[proto], si[name])
for c in CLASSES:
    body += struct.pack("<IIIIIIII", ti[c["name"]], PUBLIC, ti[c["super"]], 0, 0xFFFFFFFF, 0, class_datas[c["name"]], 0)
assert HDR + len(body) == off_data

hdr = bytearray(HDR)
hdr[0:8] = b"dex\n035\0"
struct.pack_into("<II", hdr, 32, file_size, HDR)
struct.pack_into("<I", hdr, 40, 0x12345678)                      # endian tag
struct.pack_into("<I", hdr, 52, map_off)
struct.pack_into("<II", hdr, 56, len(S), off_s)
struct.pack_into("<II", hdr, 64, len(T), off_t)
struct.pack_into("<II", hdr, 72, len(P), off_p)
struct.pack_into("<II", hdr, 80, len(F), off_f if F else 0)
struct.pack_into("<II", hdr, 88, len(M), off_m)
struct.pack_into("<II", hdr, 96, len(CLASSES), off_c)
struct.pack_into("<II", hdr, 104, file_size - off_data, off_data)
dex = hdr + body + data
dex[12:32] = hashlib.sha1(dex[32:]).digest()
struct.pack_into("<I", dex, 8, zlib.adler32(bytes(dex[12:])))
open(sys.argv[1], "wb").write(dex)
