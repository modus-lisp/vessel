#!/usr/bin/env python3
"""iphone-payload.py [--lean] OUT [EXTRA ...] -- the iPhone 3G's boot payload: glass/wm-core, its
dependencies and glass's desk applications, in the order ASDF loads them (modus
scripts/ppcmac-glass-payload.lisp's list), the fonts, then EXTRA files (the device glue).
Repositories are found beside this vessel checkout, or as $GLASS $SCRIBE $CRAM $BROTLI_PURE
$CL_TRANSPORT.  --lean, for a small heap (the Palm Tungsten|E2's 64 MB, of which the image takes
16): no RFB, no compressors, no brotli (woff.lisp stays: OPEN-FONT calls it), no terminal, REPL
window or Media radio, no TrueType hinting (scribe's *HINTING* is off by default; hint.lisp alone
held 4 MB), no terminal font -- and glass's station clock.  The format is boot-ppcmac's "MDPL"
little-endian: "MDPL", a count, then per entry a u32 name length, the name (padded to 4), a u32 data length, the data (padded to 4).
QEMU's loader puts it at PA #x0EE00000; kernel/iphone/iphone-payload.lisp evaluates it."""
import os, struct, sys
FILES = """glass/src/packages.lisp glass/src/wordlist.lisp glass/src/record.lisp glass/src/framebuffer.lisp
glass/src/clipboard.lisp cl-transport/src/listeners.lisp cram/src/packages.lisp cram/src/deflate.lisp
cram/src/inflate.lisp cram/src/inflate-stream.lisp cram/src/prefix.lisp cram/src/lzw.lisp cram/src/tar.lisp
cram/src/lzma.lisp cram/src/crc16.lisp cram/src/adc.lisp glass/src/perf.lisp glass/src/transports.lisp
glass/src/rfb.lisp glass/src/zrle.lisp brotli-pure/src/packages.lisp brotli-pure/src/bitio.lisp
brotli-pure/src/tables.lisp brotli-pure/src/huffman.lisp brotli-pure/src/dict.lisp brotli-pure/src/decompress.lisp
brotli-pure/src/brotli.lisp brotli-pure/src/encode.lisp scribe/src/packages.lisp scribe/src/blend.lisp
scribe/src/font.lisp scribe/src/woff.lisp scribe/src/tables/hmtx.lisp scribe/src/tables/os_2.lisp
scribe/src/tables/post.lisp scribe/src/tables/name.lisp scribe/src/cmap.lisp scribe/src/tables/cmap-0.lisp
scribe/src/tables/cmap-4.lisp scribe/src/tables/cmap-12.lisp scribe/src/cff.lisp scribe/src/var.lisp
scribe/src/glyf.lisp scribe/src/raster.lisp scribe/src/shape.lisp scribe/src/otl.lisp scribe/src/hint.lisp
scribe/src/match.lisp scribe/src/color.lisp scribe/src/threads.lisp glass/src/text.lisp glass/src/openlook.lisp
glass/src/look.lisp glass/src/desk.lisp glass/src/station-clock.lisp glass/src/desk-apps.lisp glass/src/media-radio.lisp
glass/src/wm/package.lisp glass/src/wm/chrome.lisp glass/src/wm/workspace.lisp glass/src/wm/wm.lisp glass/src/wm/rack.lisp glass/src/term.lisp glass/src/repl.lisp""".split()
FONTS = ["scribe/fonts/LiberationSans-Regular.ttf", "scribe/fonts/LiberationSans-Bold.ttf",
         "glass/fonts/IosevkaTerm-Regular.ttf"]
LEAN_DROP = ("cram/", "brotli-pure/")
LEAN_OUT = """glass/src/rfb.lisp glass/src/zrle.lisp glass/src/media-radio.lisp
glass/src/term.lisp glass/src/repl.lisp scribe/src/hint.lisp""".split()
LEAN = len(sys.argv) > 1 and sys.argv[1] == "--lean"
if LEAN:
    del sys.argv[1]
    FILES = [f for f in FILES if f not in LEAN_OUT
             and not (f.startswith(LEAN_DROP) and not f.endswith("/packages.lisp"))]
    FONTS = FONTS[:2]
HERE = os.path.dirname(os.path.abspath(__file__))
def repo_path(rel):
    repo, rest = rel.split("/", 1)
    env = os.environ.get(repo.upper().replace("-", "_"))
    for base in ([env] if env else []) + [os.path.join(HERE, "..", "..", "..", repo),
                                          os.path.join(os.path.expanduser("~"), repo)]:
        p = os.path.join(base, rest)
        if os.path.exists(p): return p
    sys.exit(f"iphone-payload: no {rel}")
def pad4(b): return b + b"\0" * (-len(b) % 4)
entries = [(os.path.basename(f) if f in FONTS else f, open(repo_path(f), "rb").read()) for f in FILES + FONTS]
entries += [(os.path.basename(x), open(x, "rb").read()) for x in sys.argv[2:]]
out = bytearray(b"MDPL" + struct.pack("<I", len(entries)))
for name, data in entries:
    n = name.encode()
    out += struct.pack("<I", len(n)) + pad4(n) + struct.pack("<I", len(data)) + pad4(data)
open(sys.argv[1], "wb").write(out)
print(f"{sys.argv[1]}: {len(entries)} entries, {len(out)} bytes")
