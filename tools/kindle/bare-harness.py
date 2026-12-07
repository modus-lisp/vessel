#!/usr/bin/env python3
"""bare-harness.py -- the bare-metal Kindle desk (board kindle-sabrelite) on QEMU's sabrelite: an
i.MX6Q, the PW4's Cortex-A9 MPCore with the same UART1 and GPT1 (and no SNVS RTC).

  tools/kindle/bare-harness.py IMAGE OUTDIR [--form FORM]... [--watch SECONDS] [--qemu PATH]

Boots IMAGE (tools/kindle/build-bare.sh: MODUS_ARM32_BOARD=kindle-sabrelite), UART1 on a pipe, the
QEMU monitor on a socket.  Once the REPL prompts, sets the clock from this machine's (the
sabrelite has no SNVS RTC), types each FORM, then watches the clock for SECONDS, photographing the
panel's frame (PA #x9F000000, 1088-byte rows; kernel/kindle/kindle-epdc.lisp MEMORY) from guest memory:
OUTDIR/frame-NN.png.  The console goes to OUTDIR/console.log.  The desk's last e-ink update
(kindle-bare.lisp +KB-UPD+, PA #x9F1FF010) is printed with each photograph.
"""
import argparse, os, socket, struct, subprocess, sys, threading, time
from PIL import Image

FRAME_PA = 0x9F000000
PANELS = {'pw4': (1072, 1448, 1088), 'kt3': (600, 800, 608)}
W, H, STRIDE = PANELS['kt3']          # main() sets them from --panel
UPD_PA = 0x9F1FF010
KEYTAB_PA = 0x9F1F4000          # kindle-bare.lisp +KB-KEYTAB+ (VA #x0E2F4000)
KEYWORDS = {1001: 'shift', 1002: 'del', 1003: 'sym', 1004: 'abc', 1005: 'enter', 1006: 'space'}
QCODE = {' ': 'spc', '\n': 'ret', '(': 'shift-9', ')': 'shift-0', '+': 'shift-equal', '-': 'minus',
         '*': 'shift-8', '/': 'slash', '=': 'equal', "'": 'apostrophe', '"': 'shift-apostrophe',
         ':': 'shift-semicolon', '.': 'dot', ',': 'comma', '#': 'shift-3', '\\': 'backslash',
         ';': 'semicolon', '<': 'shift-comma', '>': 'shift-dot', '?': 'shift-slash', '!': 'shift-1'}
WV_PA, WB_PA = 0x9F600000, 0x9F200000
TRACE_PA = 0x9F191000          # kindle-epdc.lisp +KB-TRACE+ (VA #x0E291000)
REG = {0x000: 'CTRL', 0x010: 'WB_ADDR_TCE', 0x020: 'WVADDR', 0x030: 'WB_ADDR', 0x040: 'RES',
       0x050: 'FORMAT', 0x090: 'WB_FIELD3', 0x0A0: 'FIFOCTRL', 0x100: 'UPD_ADDR', 0x110: 'UPD_STRIDE',
       0x120: 'UPD_CORD', 0x140: 'UPD_SIZE', 0x160: 'UPD_CTRL', 0x180: 'UPD_FIXED', 0x1A0: 'TEMP',
       0x200: 'TCE_CTRL', 0x220: 'TCE_SDCFG', 0x240: 'TCE_GDCFG', 0x260: 'TCE_HSCAN1', 0x280: 'TCE_HSCAN2',
       0x2A0: 'TCE_VSCAN', 0x2C0: 'TCE_OE', 0x2E0: 'TCE_POLARITY', 0x300: 'TCE_TIMING1',
       0x310: 'TCE_TIMING2', 0x320: 'TCE_TIMING3', 0x3E0: 'IRQ1', 0x400: 'IRQ_MASK', 0x700: 'GPIO'}


def synthetic_wbf(path):
    """A waveform file with a valid header and TRT and meaningless data: enough for the driver's
    parser and the register trace, nothing a panel could use."""
    hdr = bytearray(48)
    trt = bytes([0, 15, 25, 40])
    hdr[38] = len(trt) - 1                      # trc
    data = bytes((i * 7) & 255 for i in range(4096))
    wbf = bytes(hdr) + trt + b'\0' + data
    open(path, 'wb').write(b'KWBF' + struct.pack('<I', len(wbf)) + bytes(8) + wbf)
    return len(data)


def epdc_model(trace, frame, outdir):
    """Replay the driver's register writes through an EPDC model: check what it programmed and
    draw what the panel would show (each update's rectangle from the final frame; DU, waveform 1,
    makes it black and white)."""
    regs, upds, errs, order = {}, [], [], []
    inflight = {}                    # LUT -> (x, y, w, h): submitted, not yet cleared after completion
    most = 0
    panel = Image.new('L', (W, H), 128)
    for off, val in trace:
        base, alias = off & 0xFF0, off & 0xC
        old = regs.get(base, 0)
        new = {0: val, 4: old | val, 8: old & ~val & 0xFFFFFFFF, 0xC: old ^ val}[alias]
        regs[base] = new
        if base == 0 and alias in (4, 8):
            order.append(('SET' if alias == 4 else 'CLR') + ':' + ('SFTRST' if val & 0x80000000 else
                         'CLKGATE' if val & 0x40000000 else hex(val)))
        if base == 0x3E0 and alias == 8:          # IRQ1_CLR: LUT n reaped (or cleared before use)
            for n in list(inflight):
                if val & (1 << n):
                    del inflight[n]
        if base == 0x160 and alias == 0:
            x, y = regs.get(0x120, 0) & 0x1FFF, regs.get(0x120, 0) >> 16
            w, h = regs.get(0x140, 0) & 0x1FFF, regs.get(0x140, 0) >> 16
            lut, wf, full = (val >> 16) & 0x3F, (val >> 8) & 0xFF, val & 1
            for n, (ix, iy, iw, ih) in inflight.items():
                if n == lut:
                    errs.append('update %d on LUT %d, still in flight' % (len(upds) + 1, lut))
                elif x < ix + iw and ix < x + w and y < iy + ih and iy < y + h:
                    errs.append('update %d overlaps LUT %d in flight (a collision)' % (len(upds) + 1, n))
            inflight[lut] = (x, y, w, h)
            most = max(most, len(inflight))
            fixed = regs.get(0x180, 0)
            u = dict(x=x, y=y, w=w, h=h, lut=lut, wf=wf, full=full, fixed=bool(val & 0x80000000))
            upds.append(u)
            if x + w > W or y + h > H or w == 0 or h == 0:
                errs.append('update %d off the panel: %r' % (len(upds), u))
            if not u['fixed']:
                want = FRAME_PA + y * STRIDE + x
                if regs.get(0x100) != want:
                    errs.append('update %d: UPD_ADDR %#x, the frame at (%d,%d) is %#x' % (len(upds), regs.get(0x100, 0), x, y, want))
                if regs.get(0x110) != STRIDE:
                    errs.append('update %d: UPD_STRIDE %r' % (len(upds), regs.get(0x110)))
                if lut == 0:
                    errs.append('update %d uses LUT 0 (reserved for the init flash)' % len(upds))
                rect = frame.crop((x, y, x + w, y + h))
                if wf == 1:
                    rect = rect.point(lambda p: 255 if p >= 128 else 0)
                panel.paste(rect, (x, y))
            else:
                panel.paste((fixed >> 8) & 0xFF, (x, y, x + w, y + h))
    want = {0x040: (H << 16) | W, 0x020: WV_PA, 0x030: WB_PA, 0x010: WB_PA}
    for off, v in want.items():
        if regs.get(off) != v:
            errs.append('%s is %#x, want %#x' % (REG[off], regs.get(off, 0), v))
    if order[:3] != ['SET:SFTRST', 'CLR:SFTRST', 'CLR:CLKGATE']:
        errs.append('reset order %r' % order[:3])
    panel.save(os.path.join(outdir, 'panel.png'))
    same = sum(1 for a, b in zip(panel.getdata(), frame.getdata()) if a == b) / (W * H)
    return regs, upds, errs, same, most


class Bare:
    def __init__(self, a):
        self.a = a
        os.makedirs(a.outdir, exist_ok=True)
        wbf = os.path.abspath(os.path.join(a.outdir, 'synthetic.kwbf'))
        synthetic_wbf(wbf)
        self.mon_path = os.path.join(a.outdir, 'monitor.sock')
        self.qmp_path = os.path.join(a.outdir, 'qmp.sock')
        if os.path.exists(self.qmp_path):
            os.unlink(self.qmp_path)
        self.qmp = None
        if os.path.exists(self.mon_path):
            os.unlink(self.mon_path)
        # booted as Linux is on this machine: -kernel (the image at RAM's base + #x10000, r2 the
        # device tree) and -dtb, the sabrelite's tree (--dtb: Debian's linux-image-*-armmp has
        # imx6q-sabrelite.dtb; without one QEMU passes ATAGs, which the stub reads as well)
        img = os.path.abspath(a.image)
        self.p = subprocess.Popen([a.qemu, '-M', 'sabrelite', '-m', '2560', '-kernel', img]
                                  + (['-dtb', os.path.abspath(a.dtb)] if a.dtb else []) + [
                                   '-display', 'none', '-serial', 'stdio', '-no-reboot',
                                   '-monitor', 'unix:%s,server,nowait' % self.mon_path,
                                   # the simulator's touch and keyboard (kernel/kindle/kindle-usb.lisp)
                                   '-device', 'usb-tablet,bus=usb-bus.0', '-device', 'usb-kbd,bus=usb-bus.1',
                                   '-qmp', 'unix:%s,server,nowait' % self.qmp_path,
                                   '-device', 'loader,file=%s,addr=0x%x,force-raw=on' % (wbf, WV_PA)],
                                  stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        self.out = b''
        self.log = open(os.path.join(a.outdir, 'console.log'), 'wb')
        threading.Thread(target=self._reader, daemon=True).start()
        self.mon = None

    def _reader(self):
        while True:
            b = self.p.stdout.read1(4096)
            if not b:
                return
            self.out += b
            self.log.write(b); self.log.flush()

    def wait_for(self, text, start, timeout):
        t0 = time.time()
        while time.time() - t0 < timeout:
            i = self.out.find(text.encode(), start)
            if i >= 0:
                return i + len(text)
            if self.p.poll() is not None:
                break
            time.sleep(0.1)
        sys.stdout.write(self.out[-2000:].decode('utf-8', 'replace'))
        raise SystemExit('bare-harness: no %r in %ds' % (text, timeout))

    def send(self, form, timeout=600):
        mark = len(self.out)
        for ch in form + '\r':
            self.p.stdin.write(ch.encode()); self.p.stdin.flush()
            time.sleep(0.01)
        return self.wait_for('\n> ', mark + len(form), timeout)

    def monitor(self, cmd):
        if self.mon is None:
            self.mon = socket.socket(socket.AF_UNIX); self.mon.connect(self.mon_path)
            self.mon.settimeout(30); self._mon_read()
        self.mon.sendall((cmd + '\n').encode())
        return self._mon_read()

    def _mon_read(self):
        buf = b''
        while not buf.endswith(b'(qemu) '):
            buf += self.mon.recv(65536)
        return buf

    # ---- touch (the USB tablet, by QMP) and the on-screen keyboard ----
    def qmp_cmd(self, obj):
        import json
        if self.qmp is None:
            self.qmp = socket.socket(socket.AF_UNIX); self.qmp.connect(self.qmp_path)
            self.qmp.settimeout(30); self.qmp_f = self.qmp.makefile('rw')
            self.qmp_f.readline()
            self.qmp_f.write(json.dumps({'execute': 'qmp_capabilities'}) + '\n'); self.qmp_f.flush()
            self.qmp_f.readline()
        self.qmp_f.write(json.dumps(obj) + '\n'); self.qmp_f.flush()
        while True:
            r = json.loads(self.qmp_f.readline())
            if 'return' in r or 'error' in r:
                return r

    def touch(self, x, y, down):
        ev = [{'type': 'abs', 'data': {'axis': 'x', 'value': x * 0x7FFF // (W - 1)}},
              {'type': 'abs', 'data': {'axis': 'y', 'value': y * 0x7FFF // (H - 1)}}]
        ev.append({'type': 'btn', 'data': {'down': down, 'button': 'left'}})
        self.qmp_cmd({'execute': 'input-send-event', 'arguments': {'events': ev}})

    def keys(self):
        """The desk's key table: {label: (x, y, w, h)} and its serial."""
        f = os.path.abspath(os.path.join(self.a.outdir, 'keytab.raw'))
        self.monitor('pmemsave 0x%x %d "%s"' % (KEYTAB_PA, 8 + 20 * 64, f))
        raw = open(f, 'rb').read(); os.unlink(f)
        n, serial = struct.unpack_from('<II', raw, 0)
        out = {}
        for i in range(min(n, 64)):
            x, y, w, h, code = struct.unpack_from('<5I', raw, 8 + 20 * i)
            label = KEYWORDS.get(code) or (chr(code & 255) + (chr(code >> 8) if code >> 8 else ''))
            out[label] = (x, y, w, h)
        return out, serial

    def tap(self, label, table):
        x, y, w, h = table[label]
        self.touch(x + w // 2, y + h // 2, True); time.sleep(0.25)
        self.touch(x + w // 2, y + h // 2, False); time.sleep(0.35)

    # the layers' characters (kernel/kindle/kindle-keys.lisp +KD-ROWS-ABC+ / -SHIFT+ / -SYM+)
    LAYERS = {'abc': set("1234567890qwertyuiopasdfghjkl-zxcvbnm'() \n"),
              'shift': set('!@#$%^&*_=QWERTYUIOPASDFGHJKL+ZXCVBNM"() \n'),
              'sym': set('+-*/=<>%&|#:;,.?!`\\~[]{}@$^_"\'0123() \n')}

    def layer_of(self, table):
        return 'sym' if '[' in table else ('shift' if 'Q' in table else 'abc')

    def wait_layout(self, serial):
        t0 = time.time()
        while time.time() - t0 < 20:
            table, s2 = self.keys()
            if s2 != serial:
                return table, s2
            time.sleep(0.2)
        raise SystemExit('bare-harness: the keyboard was not laid out again')

    def type_screen(self, text):
        """Type TEXT on the desk's keyboard by tapping (switching layers as a person would)."""
        table, serial = self.keys()
        for ch in text:
            want = next(l for l in ('abc', 'shift', 'sym') if ch in self.LAYERS[l])
            route = {('abc', 'shift'): ['shift'], ('abc', 'sym'): ['sym'], ('shift', 'abc'): ['shift'],
                     ('shift', 'sym'): ['sym'], ('sym', 'abc'): ['abc'], ('sym', 'shift'): ['abc', 'shift']}
            for k in route.get((self.layer_of(table), want), []):
                self.tap(k, table)
                table, serial = self.wait_layout(serial)
            label = {' ': 'space', '\n': 'enter'}.get(ch, ch)
            was_shift = self.layer_of(table) == 'shift' and label not in ('space', 'enter')
            self.tap(label, table)
            if was_shift:                        # a shifted character drops the shift: a new layout
                table, serial = self.wait_layout(serial)

    def type_usb(self, text):
        """Type TEXT on the USB keyboard (QEMU's sendkey)."""
        for ch in text:
            q = QCODE.get(ch) or (('shift-' + ch.lower()) if ch.isupper() else ch)
            self.monitor('sendkey %s' % q)
            time.sleep(0.15)

    def photograph(self, name):
        raw = os.path.abspath(os.path.join(self.a.outdir, name + '.raw'))
        self.monitor('pmemsave 0x%x %d "%s"' % (FRAME_PA, STRIDE * H, raw))
        updr = raw + '.upd'
        self.monitor('pmemsave 0x%x 28 "%s"' % (UPD_PA, updr))
        upd = struct.unpack('<7I', open(updr, 'rb').read())
        img = Image.frombytes('L', (STRIDE, H), open(raw, 'rb').read()).crop((0, 0, W, H))
        img.save(os.path.join(self.a.outdir, name + '.png'))
        os.unlink(raw); os.unlink(updr)
        return upd


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('image'); ap.add_argument('outdir')
    ap.add_argument('--form', action='append', default=[])
    ap.add_argument('--watch', type=int, default=5)
    ap.add_argument('--screen', action='append', default=[],
                    help='a form typed on the on-screen keyboard, by taps on the USB tablet')
    ap.add_argument('--usbkeys', action='append', default=[], help='a form typed on the USB keyboard')
    ap.add_argument('--second', type=int, default=57,
                    help='start the clock at this second of the minute (57: the minute turns early in the watch)')
    ap.add_argument('--qemu', default='qemu-system-arm')
    ap.add_argument('--dtb', default=None, help="the sabrelite's device tree (imx6q-sabrelite.dtb)")
    ap.add_argument('--panel', default='kt3', choices=sorted(PANELS), help='the image\'s panel (build-bare.sh)')
    a = ap.parse_args()
    global W, H, STRIDE
    W, H, STRIDE = PANELS[a.panel]
    t0 = time.time()
    b = Bare(a)
    b.wait_for('\n> ', 0, 900)
    print('boot to the prompt: %.1fs' % (time.time() - t0))
    # three seconds before a minute turns, so the watch sees the clock's once-a-minute update
    ut = (int(time.time()) // 60) * 60 + a.second + 2208988800
    b.send('(modus-int::set-universal-time %d)' % ut)
    for f in a.form:
        t1 = time.time()
        b.send(f)
        print('form %-30s %.1fs' % (f, time.time() - t1))
    for f in a.screen:
        t1 = time.time(); mark = len(b.out)
        b.type_screen(f + '\n')
        b.wait_for('\n> ', mark, 120)
        print('screen %-28s %.1fs' % (f, time.time() - t1))
    for f in a.usbkeys:
        t1 = time.time(); mark = len(b.out)
        b.type_usb(f + '\n')
        b.wait_for('\n> ', mark, 120)
        print('usbkeys %-27s %.1fs' % (f, time.time() - t1))
    n = 0
    n_frames = max(1, a.watch)
    def cpu():
        f = open('/proc/%d/stat' % b.p.pid).read().rsplit(')', 1)[1].split()
        return (int(f[11]) + int(f[12])) / os.sysconf('SC_CLK_TCK')
    c0, w0 = cpu(), time.time()
    for i in range(n_frames):
        time.sleep(1)
        upd = b.photograph('frame-%02d' % n); n += 1
        print('frame-%02d: update #%d at (%d %d %d %d) waveform %d%s' %
              (n - 1, upd[0], upd[1], upd[2], upd[3], upd[4], upd[5], ' FULL' if upd[6] else ''))
    c1, w1 = cpu(), time.time()
    print('idle: QEMU used %.1f%% of a CPU over %.1f s watching (a spinning desk holds ~100%%)' %
          (100 * (c1 - c0) / (w1 - w0), w1 - w0))
    # the EPDC's register trace: a count, then (offset, value) pairs
    tr = os.path.abspath(os.path.join(a.outdir, 'trace.raw'))
    b.monitor('pmemsave 0x%x 4 "%s"' % (TRACE_PA, tr))
    n = struct.unpack('<I', open(tr, 'rb').read())[0]
    b.monitor('pmemsave 0x%x %d "%s"' % (TRACE_PA + 4, 8 * n, tr))
    raw = open(tr, 'rb').read(); os.unlink(tr)
    trace = [struct.unpack_from('<II', raw, 8 * i) for i in range(n)]
    frame = Image.open(os.path.join(a.outdir, 'frame-%02d.png' % (n_frames - 1)))
    regs, upds, errs, same, most = epdc_model(trace, frame, a.outdir)
    print('EPDC: %d register writes, %d updates (%d full, %d DU, %d GC16, %d fixed)' %
          (n, len(upds), sum(u['full'] for u in upds), sum(u['wf'] == 1 for u in upds),
           sum(u['wf'] == 2 for u in upds), sum(u['fixed'] for u in upds)))
    print('EPDC registers: ' + ' '.join('%s=%08X' % (REG.get(k, hex(k)), v) for k, v in sorted(regs.items())))
    print('EPDC queue: up to %d updates in flight at once, no collisions or busy LUTs reused unless listed below' % most)
    print('EPDC panel model matches the frame on %.2f%% of pixels (panel.png)' % (100 * same))
    for e in errs:
        print('EPDC ERROR: ' + e)
    print('EPDC CHECKS: ' + ('PASS' if not errs else 'FAIL (%d)' % len(errs)))
    b.mon.sendall(b'quit\n')         # QEMU exits without a prompt to wait for
    b.p.wait(timeout=30)
    print('total %.1fs' % (time.time() - t0))


if __name__ == '__main__':
    main()
