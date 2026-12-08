# dexfile.py -- a dex file written by hand: classes that extend a framework class, each with a constructor that
# calls its superclass's, fields, and methods that are either native (the launcher's C registers them) or a few
# hand-assembled instructions.  So that building an app needs no JDK (app-dex.py, test-tts-apk.sh).
#
#   dex(CLASSES) -> bytes, where each class is
#     {"name": "Lpkg/Cls;", "super": "Lpkg/Super;", "fields": [(name, type)],
#      "natives": [(name, ret, [param types], access)],
#      "methods": [(name, ret, [param types], access, code)]}     (STATIC ones, <clinit> among them, are direct)
#   and code is {"registers": n, "ins": n, "outs": n, "refs": [...], "insns": fn}: refs are what the
#   instructions name -- ("s", string), ("t", type) or ("m", (class, name, (ret, (params...)))) -- and fn(r) gives
#   the instructions as 16-bit units, r.s(string), r.t(type) and r.m(method) being their indices.
import hashlib, struct, zlib

PROTECTED, PUBLIC, STATIC, NATIVE, CONSTRUCTOR = 0x0004, 0x0001, 0x0008, 0x0100, 0x10000

def uleb(n):
    out = bytearray()
    while True:
        b = n & 0x7F; n >>= 7
        out.append(b | (0x80 if n else 0))
        if not n: return bytes(out)

def shorty_of(ret, params):
    return "".join("L" if t[0] in "L[" else t for t in [ret] + list(params))

class Refs:
    def __init__(self, si, ti, mi): self.si, self.ti, self.mi = si, ti, mi
    def s(self, x): return self.si[x]
    def t(self, x): return self.ti[x]
    def m(self, x): return self.mi[x]

def dex(CLASSES):
    for c in CLASSES:
        c.setdefault("fields", []); c.setdefault("natives", []); c.setdefault("methods", [])

    # what is named: strings, types, protos, fields, methods
    protos, fields, methods, types, strings = set(), set(), set(), set(), set()
    def name_method(cls, mname, proto):
        types.add(cls); strings.add(mname); protos.add(proto); methods.add((cls, mname, proto))
    for c in CLASSES:
        types |= {c["name"], c["super"]}
        name_method(c["super"], "<init>", ("V", ())); name_method(c["name"], "<init>", ("V", ()))
        for fname, ftype in c["fields"]:
            fields.add((c["name"], fname, ftype)); types.add(ftype); strings.add(fname)
        for mname, ret, params, _ in c["natives"]:
            name_method(c["name"], mname, (ret, tuple(params)))
        for mname, ret, params, _, code in c["methods"]:
            name_method(c["name"], mname, (ret, tuple(params)))
            for kind, x in code.get("refs", []):
                if kind == "s": strings.add(x)
                elif kind == "t": types.add(x)
                else: name_method(*x)
    for ret, params in protos:
        types |= {ret, *params}; strings.add(shorty_of(ret, params))
    strings |= types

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
    r = Refs(si, ti, mi)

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

    codes = []
    def code_item(registers, ins, outs, insns):
        align4()
        codes.append(here())
        data.extend(struct.pack("<HHHHII", registers, ins, outs, 0, 0, len(insns)) + struct.pack("<%dH" % len(insns), *insns))
        return codes[-1]

    class_datas = {}
    for c in CLASSES:
        # the constructor: invoke-direct {v0}, Super.<init>()V; return-void
        init = code_item(1, 1, 1, [0x1070, mi[(c["super"], "<init>", ("V", ()))], 0x0000, 0x000e])
        direct = [(mi[(c["name"], "<init>", ("V", ()))], PUBLIC | CONSTRUCTOR, init)]
        virtual = [(mi[(c["name"], m, (ret, tuple(p)))], acc | NATIVE, 0) for m, ret, p, acc in c["natives"]]
        for m, ret, p, acc, code in c["methods"]:
            off = code_item(code["registers"], code["ins"], code["outs"], code["insns"](r))
            (direct if acc & STATIC else virtual).append((mi[(c["name"], m, (ret, tuple(p)))], acc, off))
        c["_direct"], c["_virtual"] = sorted(direct), sorted(virtual)

    for c in CLASSES:
        class_datas[c["name"]] = here()
        inst = sorted(fi[(c["name"], f, t)] for f, t in c["fields"])
        data += uleb(0) + uleb(len(inst)) + uleb(len(c["_direct"])) + uleb(len(c["_virtual"]))
        prev = 0
        for idx in inst:
            data += uleb(idx - prev) + uleb(PUBLIC); prev = idx
        for group in (c["_direct"], c["_virtual"]):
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
    items += [(0x2001, len(codes), min(codes)), (0x2000, len(class_datas), min(class_datas.values())),
              (0x2002, len(S), str_data[0]), (0x1000, 1, map_off)]
    data += struct.pack("<I", len(items))
    for ty, size, off in items:
        data += struct.pack("<HHII", ty, 0, size, off)
    file_size = here()

    body = bytearray()
    body += b"".join(struct.pack("<I", o) for o in str_data)
    body += b"".join(struct.pack("<I", si[t]) for t in T)
    for ret, params in P:
        body += struct.pack("<III", si[shorty_of(ret, params)], ti[ret], type_lists.get((ret, params), 0))
    for cls, name, ftype in F:
        body += struct.pack("<HHI", ti[cls], ti[ftype], si[name])
    for cls, name, proto in M:
        body += struct.pack("<HHI", ti[cls], pi[proto], si[name])
    for c in CLASSES:
        body += struct.pack("<IIIIIIII", ti[c["name"]], PUBLIC, ti[c["super"]], 0, 0xFFFFFFFF, 0,
                            class_datas[c["name"]], 0)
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
    out = hdr + body + data
    out[12:32] = hashlib.sha1(out[32:]).digest()
    struct.pack_into("<I", out, 8, zlib.adler32(bytes(out[12:])))
    return bytes(out)
