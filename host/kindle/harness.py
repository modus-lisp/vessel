#!/usr/bin/env python3
"""harness.py -- drive the Kindle desk under qemu-arm with a fake screen and a fake touch panel.

  host/kindle/harness.py IMAGE FONT OUTDIR [--geom 1072x1448x1088] [--type TEXT]... [--qemu PATH]

IMAGE is a hosted arm32 modus built with MODUS_EXTRA_SOURCE=host/kindle/kindle-desk.lisp.
The desk draws into OUTDIR/fb.raw (MODUS_KINDLE_FB), reads input_event records from the FIFO
OUTDIR/touch (MODUS_KINDLE_INPUT), prints each e-ink update it would send as a KINDLE-UPDATE line
and each key's rectangle as a KINDLE-KEY line.  The harness types every --type TEXT by tapping
the keys that spell it (switching layers as a person would), taps enter after each, writes a PNG
of the screen after each line (OUTDIR/step-NN.png, with the update rectangles outlined in
OUTDIR/step-NN-updates.png), then taps exit and checks the desk returned.
"""
import argparse, os, queue, struct, subprocess, sys, threading, time
from PIL import Image, ImageDraw

EV_SYN, EV_KEY, EV_ABS = 0, 1, 3
BTN_TOUCH, MT_X, MT_Y, MT_ID = 0x14A, 0x35, 0x36, 0x39


def ev(t, c, v):
    return struct.pack('<IIHHi', 0, 0, t, c, v)


class Desk:
    def __init__(self, a):
        self.a = a
        os.makedirs(a.outdir, exist_ok=True)
        self.fb = os.path.join(a.outdir, 'fb.raw')
        self.fifo = os.path.join(a.outdir, 'touch')
        for p in (self.fb, self.fifo):
            if os.path.exists(p):
                os.unlink(p)
        os.mkfifo(self.fifo)
        w, h, *st = [int(x) for x in a.geom.split('x')]
        self.w, self.h, self.stride = w, h, (st[0] if st else (w + 31) // 32 * 32)
        env = dict(os.environ, MODUS_KINDLE_FB=self.fb, MODUS_KINDLE_FB_GEOM=a.geom,
                   MODUS_KINDLE_INPUT=self.fifo, MODUS_KINDLE_FONT=os.path.abspath(a.font),
                   MODUS_KINDLE_BIG_FONT=os.path.join(os.path.dirname(os.path.abspath(a.font)), 'kindle-font-big.kfnt'))
        self.log = open(os.path.join(a.outdir, 'desk.log'), 'w')
        self.p = subprocess.Popen([a.qemu, a.image, '--dynamic-space-size', '96',
                                   '--eval', '(modus-int::kindle-desk)', '--quit'],
                                  stdout=subprocess.PIPE, stderr=subprocess.STDOUT, env=env)
        self.lines = queue.Queue()
        self.keys = {}
        self.updates = []
        self.last_line = time.time()
        threading.Thread(target=self._reader, daemon=True).start()
        # The desk opens the FIFO non-blocking for reading; this open waits for it.
        self.touch = open(self.fifo, 'wb', buffering=0)

    def _reader(self):
        for raw in self.p.stdout:
            line = raw.decode('utf-8', 'replace').rstrip('\n')
            self.log.write(line + '\n'); self.log.flush()
            if not line.endswith(' clock'):
                self.last_line = time.time()
            if line == 'KINDLE-KEYS-BEGIN':
                self.keys = {}
                self.layouts = getattr(self, 'layouts', 0) + 1
            elif line.startswith('KINDLE-KEY '):
                _, label, x, y, w, h = line.split(' ')
                self.keys[label] = (int(x), int(y), int(w), int(h))
            elif line.startswith('KINDLE-UPDATE '):
                self.updates.append([int(v) for v in line.split(' ')[1:7]])
            self.lines.put(line)
        self.lines.put(None)

    def settle(self, quiet=0.6, timeout=120):
        """Wait until the desk has printed nothing for QUIET seconds."""
        t0 = time.time()
        while time.time() - t0 < timeout:
            if self.p.poll() is not None:
                return
            if time.time() - self.last_line > quiet:
                return
            time.sleep(0.05)
        raise SystemExit('harness: the desk did not settle in %ds' % timeout)

    def tap(self, label):
        x, y, w, h = self.keys[label]
        cx, cy = x + w // 2, y + h // 2
        self.touch.write(ev(EV_ABS, MT_ID, 7) + ev(EV_ABS, MT_X, cx) + ev(EV_ABS, MT_Y, cy)
                         + ev(EV_KEY, BTN_TOUCH, 1) + ev(EV_SYN, 0, 0))
        time.sleep(0.05)
        try:
            self.touch.write(ev(EV_ABS, MT_ID, -1) + ev(EV_KEY, BTN_TOUCH, 0) + ev(EV_SYN, 0, 0))
        except BrokenPipeError:      # exit acts on the touch itself; the desk has gone
            return
        self.settle()

    # the layers' characters (kernel/kindle/kindle-keys.lisp +KD-ROWS-ABC+ / -SHIFT+ / -SYM+)
    LAYERS = {'abc': set("1234567890qwertyuiopasdfghjkl-zxcvbnm'() \n"),
              'shift': set('!@#$%^&*_=QWERTYUIOPASDFGHJKL+ZXCVBNM"() \n'),
              'sym': set('+-*/=<>%&|#:;,.?!`\\~[]{}@$^_"\'0123() \n')}

    def layer(self):
        return 'sym' if '[' in self.keys else ('shift' if 'Q' in self.keys else 'abc')

    def tap_relayout(self, label):
        n = getattr(self, 'layouts', 0)
        self.tap(label)
        t0 = time.time()
        while getattr(self, 'layouts', 0) == n and time.time() - t0 < 60:
            time.sleep(0.05)
        self.settle()

    def type_char(self, ch):
        """CH by taps, switching layers as a person would (a shifted character drops the shift)."""
        want = next(l for l in ('abc', 'shift', 'sym') if ch in self.LAYERS[l])
        route = {('abc', 'shift'): ['shift'], ('abc', 'sym'): ['sym'], ('shift', 'abc'): ['shift'],
                 ('shift', 'sym'): ['sym'], ('sym', 'abc'): ['abc'], ('sym', 'shift'): ['abc', 'shift']}
        for k in route.get((self.layer(), want), []):
            self.tap_relayout(k)
        label = {' ': 'space', '\n': 'enter'}.get(ch, ch)
        if self.layer() == 'shift' and label not in ('space', 'enter'):
            self.tap_relayout(label)
        else:
            self.tap(label)

    def snapshot(self, name):
        data = open(self.fb, 'rb').read()
        img = Image.frombytes('L', (self.stride, self.h), data[:self.stride * self.h]).crop((0, 0, self.w, self.h))
        img.save(os.path.join(self.a.outdir, name + '.png'))
        rgb = img.convert('RGB'); d = ImageDraw.Draw(rgb)
        for x, y, w, h, wf, full in self.updates:
            d.rectangle([x, y, x + w - 1, y + h - 1],
                        outline=(255, 0, 0) if full else ((0, 160, 0) if wf == 1 else (0, 0, 255)), width=3)
        rgb.save(os.path.join(self.a.outdir, name + '-updates.png'))
        n = len(self.updates); self.updates = []
        return n


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('image'); ap.add_argument('font'); ap.add_argument('outdir')
    ap.add_argument('--geom', default='1072x1448x1088')
    ap.add_argument('--type', action='append', default=[])
    ap.add_argument('--qemu', default='qemu-arm-static')
    a = ap.parse_args()
    t0 = time.time()
    d = Desk(a)
    d.settle(quiet=1.5, timeout=300)
    if 'enter' not in d.keys:
        os.system('tail -20 ' + os.path.join(a.outdir, 'desk.log'))
        raise SystemExit('harness: the desk drew no keyboard')
    print('boot %.1fs, %d updates' % (time.time() - t0, d.snapshot('step-00')))
    for i, text in enumerate(a.type, 1):
        t1 = time.time()
        for ch in text + '\n':
            d.type_char(ch)
        print('step %02d %-40r %.1fs, %d updates' % (i, text, time.time() - t1, d.snapshot('step-%02d' % i)))
    def cpu():
        f = open('/proc/%d/stat' % d.p.pid).read().rsplit(')', 1)[1].split()
        return (int(f[11]) + int(f[12])) / os.sysconf('SC_CLK_TCK')
    c0, w0 = cpu(), time.time()
    time.sleep(10)
    print('idle: the desk used %.1f%% of a CPU over 10 s with nothing to do' % (100 * (cpu() - c0) / (time.time() - w0)))
    d.tap('exit') if 'exit' in d.keys else None
    try:
        rc = d.p.wait(timeout=60)
    except subprocess.TimeoutExpired:
        d.p.kill(); raise SystemExit('harness: the desk did not exit')
    print('exit rc=%d, total %.1fs' % (rc, time.time() - t0))
    sys.exit(rc)


if __name__ == '__main__':
    main()
