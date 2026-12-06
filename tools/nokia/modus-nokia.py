"""modus-nokia.py ROM FORMS OUT [--psram-mb N] [--save-core CORE IMAGE] [--emu DIR] [emu.py options]

Boot a Modus ROM (pre-stub + image: tools/psion/psion-rom.lisp IMAGE ROM #x04010000 -) on
rohit746/nokia105-emu, the Nokia 105 (2022, TA-1423) emulator: UNISOC SC6531E, ARM926EJ-S under
Unicorn.  The ROM is the phone's flash, run from address 0 (--start flash); no dump of a real phone
is needed.  Two liberties, both outside the phone's hardware:
  * PSRAM is N MB (default 32) instead of the phone's 4, so a cold-booting image fits;
  * a PL011-style console at 0x81004000 (DR +0x00, FR +0x18: RXFE bit 4), which the phone does
    not have: boot/boot-arm32-cl.lisp's board :nokia105 writes the REPL there.  Its output goes to
    OUT/console.txt and stdout; FORMS are fed one line each time the REPL prints its "> " prompt,
    and after the last form's answer the run stops.
The RAM size reaches the image as ATAGs (ATAG_MEM: N MB at 0x04000000) at 0x04000100, the r2 the
ROM's pre-stub passes (psion-rom.lisp IMAGE ROM '#x04010000' - '#x04000100'), so one image runs in
any size -- build it WITHOUT MODUS_ARM32_RAM_MB.
--save-core CORE IMAGE: boot IMAGE's ROM with the core-save request (modus scripts/arm32-core.py's
protocol: #x5A7EC0 at RAM + #x1040), and when it stops at CORE-SAVE write CORE, IMAGE + its saved
core (arm32-core.py's MAKE-CORE; MODUS names the modus tree, default ~/modus).
Run with the emulator's venv python, e.g.
  ~/nokia105-emu/.venv/bin/python -I modus-nokia.py rom.bin forms.txt out --emu ~/nokia105-emu
"""
import argparse, os, pathlib, struct, sys

CONSOLE = 0x81004000
PSRAM = 0x04000000
ATAGS = PSRAM + 0x100
REQUEST = 0x5A7EC0

def main():
    p = argparse.ArgumentParser()
    p.add_argument("rom"); p.add_argument("forms"); p.add_argument("out")
    p.add_argument("--psram-mb", type=int, default=32)
    p.add_argument("--save-core", nargs=2, metavar=("CORE", "IMAGE"))
    p.add_argument("--frames", type=float, default=0,
                   help="save the panel as OUT/frames/NNNNN.png every so many emulated seconds")
    p.add_argument("--pause", type=float, default=0,
                   help="emulated seconds the REPL idles at each prompt before the next form")
    p.add_argument("--type", metavar="FILE",
                   help="after the forms, lines of keypad key names (0-9 * # up down left right "
                        "lsoft rsoft select call) typed on the phone's keypad, one line a prompt; "
                        "each key held until the desk has read it")
    p.add_argument("--pc-sample", metavar="FILE",
                   help="write the PC every 5 emulated ms to FILE (map it with the build's MODUS_SYMMAP)")
    p.add_argument("--touch-pages", metavar="FILE",
                   help="record each 4 KB page of the image (VA 0x10000..) executed or read, with the "
                        "emulated ms of its first touch, into FILE (slow: a Python hook per block)")
    p.add_argument("--page-trace", metavar="FILE",
                   help="write the sequence of code pages executed (each change of 4 KB page, as u32 "
                        "page numbers) to FILE, from the image's first character -- for paging simulations")
    p.add_argument("--block-stats", action="store_true",
                   help="count every executed block and its bytes (instructions = bytes / 4): slow")
    p.add_argument("--hot-order", nargs=2, metavar=("FILE", "SYMMAP"),
                   help="write the functions executed, in the order first entered (from the image's "
                        "first character), one name a line, for the build's MODUS_HOT_ORDER")
    p.add_argument("--data-pages", action="store_true",
                   help="at the end, the 4 KB pages of the low block (#x10000000..#x10028000) and the stack "
                        "(#x0EF00000..#x0F000000) that hold anything non-zero (Unicorn's memory hooks see "
                        "physical addresses, so this reads through the page tables instead)")
    p.add_argument("--gc-trace", nargs=2, metavar=("FILE", "ADDR"),
                   help="each collection's live bytes into FILE: ADDR is the collector's count "
                        "store (STR r0,[r12,#32]) -- read r6/r8/r9 just after it")
    p.add_argument("--linger", type=float, default=0,
                   help="emulated seconds to keep running after the last form")
    p.add_argument("--emu", default=str(pathlib.Path.home() / "nokia105-emu"))
    a, rest = p.parse_known_args()

    def image_len():
        """The image's bytes from VA #x10000: a paged flash's descriptor says where its code ends
        (word 1 of its head is the RAM copy's length, head and core); a plain ROM's word 1."""
        if rom[0x200:0x204] == b"MPAG":
            return struct.unpack_from("<I", rom, 0x208)[0] - 0x10000
        return struct.unpack_from("<I", rom, 0x1000 + 4)[0]
    a.rest = [r for r in rest if r != "--"]
    out = pathlib.Path(a.out); out.mkdir(parents=True, exist_ok=True)
    dump = out / "dump"; dump.mkdir(exist_ok=True)
    rom = pathlib.Path(a.rom).read_bytes()
    if a.psram_mb <= 4 and len(rom) > 4 << 20:
        raise SystemExit(f"modus-nokia: a {len(rom)}-byte flash is more than the phone's 4 MB "
                         "(--psram-mb 4 means the real phone: pack it with nokia-pack.lisp)")
    (dump / "flash.bin").write_bytes(rom + bytes(-len(rom) % 0x1000))
    (dump / "bootrom.bin").write_bytes(bytes(4))          # unused: --start flash
    sys.path.insert(0, a.emu)
    import emu, options
    BLOCKS_PER_S = emu.BLOCKS_PER_MS * 1000
    emu.PSRAM_SIZE = a.psram_mb << 20
    forms = [l.rstrip("\n") for l in open(a.forms) if l.strip()]
    log = open(out / "console.txt", "w")
    state = {"q": bytearray(), "i": 0, "tail": b"", "m": None}

    def feed():
        m = state["m"]
        if state["i"] > len(forms):
            return
        if state["i"] == len(forms) and state["typed"] < len(typed):
            type_line(typed[state["typed"]]); state["typed"] += 1
            return
        if state["i"] == len(forms):
            log.write("\n[modus-nokia: forms done]\n"); log.flush()
            if a.linger > 0:
                m.schedule(int(a.linger * BLOCKS_PER_S), lambda: m.stop("forms done"))
            else:
                m.stop("forms done")
            state["i"] += 1
            return
        state["q"] += forms[state["i"]].encode() + b"\n"; state["i"] += 1

    typed = [l.split() for l in open(a.type)] if a.type else []
    typed = [l for l in typed if l]
    state["typed"] = 0

    def type_line(keys):
        m = state["m"]
        hold, gap = int(0.15 * BLOCKS_PER_S), int(0.10 * BLOCKS_PER_S)
        def press(k):
            if k >= len(keys):
                return
            name = keys[k]; t0 = m.nblocks
            m.keypad.press(name)
            def poll():
                # held until the desk has read it -- cleared the controller's latched event -- and
                # at least HOLD: a key need not echo anything (# changes the mode), and a second
                # press before the read could take the first one's slot
                if m.keypad.raw == 0 and m.nblocks >= t0 + hold:
                    m.keypad.release(name)
                    m.schedule(gap, lambda: press(k + 1))
                else:
                    m.schedule(int(0.02 * BLOCKS_PER_S), poll)
            m.schedule(int(0.02 * BLOCKS_PER_S), poll)
        press(0)

    def tx(word):
        state["tx"] = state.get("tx", 0) + 1
        if state.get("arm"):
            state.pop("arm")()
        if state.get("arm_trace"):
            state.pop("arm_trace")()
        if state.get("arm_hot"):
            state.pop("arm_hot")()

        c = word & 0xff
        sys.stdout.write(chr(c)); sys.stdout.flush()
        log.write(chr(c)); log.flush()
        state["line"] = state.get("line", "") + chr(c)
        if c == 10:
            if a.save_core and "CORE-SAVE" in state["line"]:
                state["m"].schedule(40_000, lambda: state["m"].stop("CORE-SAVE"))  # 10 ms: into HALT
            state["line"] = ""
        state["tail"] = (state["tail"] + bytes([c]))[-2:]
        if state["tail"] == b"> " and not state["q"]:
            if a.pause > 0:
                state["m"].schedule(int(a.pause * BLOCKS_PER_S), feed)
            else:
                feed()

    def rx():
        return state["q"].pop(0) if state["q"] else 0

    def fr():
        return 0 if state["q"] else 0x10

    connect = emu.Machine._connect
    def _connect(self, *devices):
        connect(self, *devices)
        state["m"] = self
        self.read_handlers.update({CONSOLE: rx, CONSOLE + 0x18: fr})
        self.write_handlers[CONSOLE] = tx
    emu.Machine._connect = _connect

    args = options.parse_args(["--dump", str(dump), "--start", "flash", "--out", str(out / "emu"),
                               "--poll-limit", str(10 ** 12), "--max-blocks", str(10 ** 12)] + a.rest)
    machine = emu.Machine(args)
    uc = machine.uc
    # ATAG_CORE, ATAG_MEM (size, start), ATAG_NONE
    uc.mem_write(ATAGS, struct.pack("<9I", 5, 0x54410001, 0, 0, 0, 4, 0x54410002, a.psram_mb << 20, PSRAM)
                 + struct.pack("<2I", 0, 0))
    if a.save_core:
        uc.mem_write(PSRAM + 0x1040, struct.pack("<I", REQUEST))
    if a.pc_sample:
        from unicorn import arm_const
        pcf = open(a.pc_sample, "w")
        def sample():
            pcf.write(f"{uc.reg_read(arm_const.UC_ARM_REG_PC):08x}\n")
            machine.schedule(int(0.005 * BLOCKS_PER_S), sample)
        machine.schedule(int(0.005 * BLOCKS_PER_S), sample)
    if a.touch_pages:
        import unicorn
        img_len = image_len()
        lo, hi = 0x10000, 0x10000 + img_len
        touched = {}
        def on_block(uc_, addr, size, _):
            pg = addr >> 12
            if pg not in touched:
                touched[pg] = machine.nblocks // emu.BLOCKS_PER_MS
        def on_read(uc_, access, addr, size, value, _):
            pg = addr >> 12
            if pg not in touched:
                touched[pg] = machine.nblocks // emu.BLOCKS_PER_MS
        def arm():
            # from the image's first character: by then its MMU is on -- before, the pre-stub's
            # copy reads the flash at the same addresses, MMU off
            uc.hook_add(unicorn.UC_HOOK_BLOCK, on_block, begin=lo, end=hi)
            uc.hook_add(unicorn.UC_HOOK_MEM_READ, on_read, begin=lo, end=hi)
        state["arm"] = arm
        state["touched"] = touched
    if a.page_trace:
        import unicorn
        from array import array
        img_len = image_len()
        trace = array("I"); last = [0]
        def on_tblock(uc_, addr, size, _):
            pg = addr >> 12
            if pg != last[0]:
                last[0] = pg; trace.append(pg)
        def arm_trace():
            uc.hook_add(unicorn.UC_HOOK_BLOCK, on_tblock, begin=0x10000, end=0x10000 + img_len)
        state["arm_trace"] = arm_trace
        state["trace"] = trace
    if a.block_stats:
        import unicorn
        bs = {"n": 0, "bytes": 0}
        def on_any(uc_, addr, size, _):
            bs["n"] += 1; bs["bytes"] += size
        uc.hook_add(unicorn.UC_HOOK_BLOCK, on_any)
        state["bs"] = bs
    if a.hot_order:
        import unicorn, bisect
        syms = []
        for line in open(a.hot_order[1]):
            if line.startswith("#"):
                continue
            va, size, _off, name = line.rstrip("\n").split("\t")
            syms.append((int(va, 16), int(size), name))
        syms.sort()
        starts = [x[0] for x in syms]
        first = {}
        def on_hblock(uc_, addr, size, _):
            i = bisect.bisect_right(starts, addr) - 1
            if i >= 0 and addr < syms[i][0] + syms[i][1] and i not in first:
                first[i] = len(first)
        def arm_hot():
            uc.hook_add(unicorn.UC_HOOK_BLOCK, on_hblock, begin=0x10000, end=0x10000 + (64 << 20))
        state["arm_hot"] = arm_hot
        state["hot"] = (first, syms)
    if a.frames > 0:
        (out / "frames").mkdir(exist_ok=True)
        every = int(a.frames * BLOCKS_PER_S)
        def shot():
            state["shots"] = state.get("shots", 0) + 1
            machine.panel.save_png(out / "frames" / f"{state['shots']:05d}.png")
            machine.schedule(every, shot)
        machine.schedule(every, shot)
    if a.gc_trace:
        import arm_exc, unicorn
        from unicorn import arm_const as arm
        gct = open(a.gc_trace[0], "w")
        at = int(a.gc_trace[1], 0) + 4
        def on_gc(uc_, addr, size, ud):
            r6, r8, r9 = (uc_.reg_read(r) for r in (arm.UC_ARM_REG_R6, arm.UC_ARM_REG_R8, arm.UC_ARM_REG_R9))
            pa, _ = arm_exc.walk(uc_, 0x10000050)
            space = struct.unpack("<I", uc_.mem_read(pa, 4))[0] if pa is not None else 0
            gct.write(f"{machine.nblocks} {r8 - r6} {r6 + space - r9} {space}\n")
            dump = os.environ.get("MODUS_GC_DUMP_OVER")
            if dump and not state.get("dumped") and (r8 - r6) + (r6 + space - r9) > int(dump):
                # the heap as this collection left it: objects [r6, r8), conses [r9, r6+space),
                # and the kind bytes of both, for a census (MODUS_GC_DUMP_OVER bytes of live data)
                state["dumped"] = True
                def vr(va, n):
                    out = bytearray(); x = va
                    while x < va + n:
                        pa, _ = arm_exc.walk(uc_, x)
                        k = min(0x1000 - (x & 0xFFF), va + n - x)
                        out += uc_.mem_read(pa, k) if pa is not None else bytes(k)
                        x += k
                    return bytes(out)
                hi = r6 + space
                with open(a.gc_trace[0] + ".dump", "wb") as f:
                    f.write(struct.pack("<4I", r6, r8, r9, hi))
                    f.write(vr(r6, r8 - r6)); f.write(vr(r9, hi - r9))
                    f.write(vr(0x1FC00000 + (r6 - 0x10000000) // 16, (hi - r6) // 16))
        uc.hook_add(unicorn.UC_HOOK_CODE, on_gc, begin=at, end=at)
    machine.run()
    if a.gc_trace:
        gct.close()
    if a.data_pages:
        import arm_exc
        def nonzero(lo, hi):
            out = []
            for va in range(lo, hi, 0x1000):
                pa, fault = arm_exc.walk(uc, va)
                if pa is not None and any(uc.mem_read(pa, 0x1000)):
                    out.append(va)
            return out
        low = nonzero(0x10000000, 0x10028000)
        st = nonzero(0x0EF00000, 0x0F000000)
        print(f"modus-nokia: low block pages non-zero {len(low)}: {[hex(v) for v in low]}")
        print(f"modus-nokia: stack pages non-zero {len(st)} ({len(st) * 4} KB), deepest {hex(st[0]) if st else '-'}")
    if a.hot_order:
        first, syms = state["hot"]
        order = sorted(first, key=first.get)
        with open(a.hot_order[0], "w") as f:
            for i in order:
                f.write(syms[i][2] + "\n")
        print(f"modus-nokia: {len(order)} functions entered, {sum(syms[i][1] for i in order)} bytes "
              f"-> {a.hot_order[0]}")
    if a.block_stats:
        bs = state["bs"]; ms = machine.nblocks / emu.BLOCKS_PER_MS
        print(f"modus-nokia: {bs['n']} blocks, {bs['bytes'] // 4} instructions "
              f"({bs['bytes'] / 4 / max(bs['n'], 1):.2f} a block), {ms:.0f} emulated ms: "
              f"{bs['bytes'] / 4 / (ms * 1000):.1f} MIPS to keep the emulated pace")
    if a.page_trace:
        with open(a.page_trace, "wb") as f:
            state["trace"].tofile(f)
        print(f"modus-nokia: {len(state['trace'])} page changes -> {a.page_trace}")
    if a.touch_pages:
        with open(a.touch_pages, "w") as f:
            for pg, ms in sorted(state["touched"].items(), key=lambda t: t[1]):
                f.write(f"{pg << 12:08x} {ms}\n")
        print(f"modus-nokia: {len(state['touched'])} image pages touched "
              f"({len(state['touched']) * 4} KB) -> {a.touch_pages}")
    if a.save_core and machine.stop_reason == "CORE-SAVE":
        import arm_exc
        from unicorn import arm_const as arm
        sys.path.insert(0, os.path.join(os.environ.get("MODUS", str(pathlib.Path.home() / "modus")), "scripts"))
        core = __import__("arm32-core")
        def vread(addr, n):
            out = bytearray()
            while n:
                pa, fault = arm_exc.walk(uc, addr)
                if pa is None:
                    raise SystemExit(f"modus-nokia: {addr:#x} is not mapped")
                k = min(n, 0x1000 - (addr & 0xfff))
                out += uc.mem_read(pa, k); addr += k; n -= k
            return bytes(out)
        img_path = a.save_core[1]
        img = open(img_path, "rb").read()
        data, summary = core.make_core(img_path, img, uc.reg_read(arm.UC_ARM_REG_R9),
                                       uc.reg_read(arm.UC_ARM_REG_R10), vread)
        open(a.save_core[0], "wb").write(data)
        print(f"modus-nokia: {a.save_core[0]}: {summary}")
        # the freeze's cold function records (kernel/nokia/nokia-cold.lisp), sent as hex
        txt = (out / "console.txt").read_text(errors="replace")
        at = txt.find("COLD-FNS ")
        if at >= 0:
            hexs = txt[at + 9: txt.index("\n", at)]
            recs = bytes.fromhex(hexs)
            open(a.save_core[0] + ".fns", "wb").write(recs)
            print(f"modus-nokia: {len(recs)} bytes of cold function records -> {a.save_core[0]}.fns")
        at = txt.find("COLD-SYMS ")
        if at >= 0:
            recs = bytes.fromhex(txt[at + 10: txt.index("\n", at)])
            open(a.save_core[0] + ".syms", "wb").write(recs)
            print(f"modus-nokia: {len(recs)} bytes of cold symbol records -> {a.save_core[0]}.syms")
    print(f"\n[modus-nokia: stopped: {machine.stop_reason}]")
    return 1 if machine.failed else 0

if __name__ == "__main__":
    sys.exit(main())
