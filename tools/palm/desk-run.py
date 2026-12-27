#!/usr/bin/env python3
"""desk-run.py IMAGE OUT [--mb N] [--qemu QEMU] [--wait S] STEP...: the Palm desk under vessel's QEMU
machine palmte2 (tools/palm/qemu-palmte2.patch), booted as on the device -- the second stage
(IMAGE.loader, or --loader) from RAM + 14 MB, IMAGE as MODUS.BIN on an SD card (palm-card.sh), the
ATAGs saying --mb MB (16), the RTC where Palm OS keeps it -- then driven:
    tap:X,Y[,MS]       the pen down and up at screen pixel X Y (held MS ms, default 400: more on a busy host)
    tapuntil:X,Y,F,W   tap X Y until the text W appears once more in file F (each try waits 30 s)
    drag:X,Y,X2,Y2     down at X Y, moved in steps to X2 Y2, up
    path:X,Y;X,Y;...   down at the first point, through the rest (a handwritten stroke), up
    key:NAME[:MS]      a button, held MS ms (300): left right up down center contacts calendar tasks notes hotsync power
    wait:S             S seconds
    shot:NAME          a screendump, OUT/NAME.png
    send:TEXT          TEXT and a return on the serial console (the REPL)
    until:TEXT         wait (up to --wait seconds) for TEXT on the console
    say:TEXT           the caption from here on, for --record (empty: none)
    file:PATH          wait (up to --wait seconds) for PATH to exist, then delete it (another
                       program saying when to go on)
--udc SOCK plugs a USB cable in: the UDC on a socket for tools/palm/udc-host.py SOCK.
--bt SOCK puts a radio on the HWUART: run tools/palm/bt-radio.py SOCK beside this.
--record DIR keeps the screen from the start (a frame each time it changes, about ten a second) with
the caption and the pen in DIR/frames.json: tools/palm/desk-video.py makes it a video.
The desk is up when the console shows "Modus CL REPL"; the run waits for that first."""
import os, sys, time, json, socket, struct, subprocess, argparse, threading, hashlib

ap = argparse.ArgumentParser()
ap.add_argument('image'); ap.add_argument('out'); ap.add_argument('steps', nargs='*')
ap.add_argument('--mb', type=int, default=16)
ap.add_argument('--qemu', default=os.environ.get('PALM_QEMU', 'qemu-system-arm'))
ap.add_argument('--loader'); ap.add_argument('--card')
ap.add_argument('--boot-key', help='a button (as key:) held while the loader reads the card')
ap.add_argument('--wait', type=int, default=1800)
ap.add_argument('--record')
ap.add_argument('--probe', action='store_true', help='OUT/probe.sock: a QMP socket left for another program (a sampler)')
ap.add_argument('--udc')
ap.add_argument('--bt')
a = ap.parse_intermixed_args()
here = os.path.dirname(os.path.abspath(__file__))
out = os.path.abspath(a.out); os.makedirs(out, exist_ok=True)
for f in ('serial.sock', 'qmp.sock', 'rec.sock', 'probe.sock', 'mon.sock', 'console.txt'):
    try: os.remove(f'{out}/{f}')
    except FileNotFoundError: pass
loader = a.loader or a.image + '.loader'
card = a.card or f'{out}/card.img'
if not a.card:
    subprocess.run([f'{here}/palm-card.sh', a.image, card, '64'], check=True, stdout=subprocess.DEVNULL)
atags = f'{out}/atags.bin'
open(atags, 'wb').write(struct.pack('<5I', 5, 0x54410001, 1, 4096, 0)
                        + struct.pack('<4I', 4, 0x54410002, a.mb << 20, 0xA0000000) + struct.pack('<2I', 0, 0))
palm = int(time.time() + time.localtime().tm_gmtoff) + 2082844800      # Palm OS: local, from 1904
cmd = [a.qemu, '-M', 'palmte2', '-m', str(max(64, a.mb)), '-drive', f'if=sd,format=raw,file={card}',
       '-device', f'loader,file={atags},addr=0xA0000100,force-raw=on',
       '-device', f'loader,file={loader},addr=0xA0E00000,force-raw=on,cpu-num=0',
       '-rtc', 'base=' + time.strftime('%Y-%m-%dT%H:%M:%S', time.gmtime(palm)),
       '-display', 'none', '-serial', f'unix:{out}/serial.sock,server,nowait',
       '-qmp', f'unix:{out}/qmp.sock,server,nowait', '-no-reboot']
if a.udc: cmd += ['-chardev', f'socket,id=udc,path={a.udc},server=on,wait=off',
                 '-global', 'pxa25x-udc.chardev=udc']
if a.bt: cmd += ['-serial', 'null', '-serial', 'null', '-chardev', f'socket,id=bt,path={a.bt},server=on,wait=off',
                '-serial', 'chardev:bt']
if a.record: cmd += ['-qmp', f'unix:{out}/rec.sock,server,nowait']     # QMP takes one client a socket
if a.probe: cmd += ['-qmp', f'unix:{out}/probe.sock,server,nowait']
p = subprocess.Popen(cmd, stderr=open(f'{out}/qemu.err', 'w'))
# QEMU goes with this program however it ends: an exception, or SIGTERM from a `timeout'
import atexit, signal
atexit.register(lambda: p.poll() is None and p.kill())
signal.signal(signal.SIGTERM, lambda *_: sys.exit(143))
for _ in range(3000):                                                  # up to five minutes: a busy host
    if (os.path.exists(f'{out}/qmp.sock') and os.path.exists(f'{out}/serial.sock')
            and (not a.record or os.path.exists(f'{out}/rec.sock'))): break
    time.sleep(0.1)
ser = socket.socket(socket.AF_UNIX); ser.connect(f'{out}/serial.sock'); ser.setblocking(False)
q = socket.socket(socket.AF_UNIX); q.connect(f'{out}/qmp.sock'); qf = q.makefile('rw')
qf.readline()
def qmp(cmd, args=None):
    qf.write(json.dumps({'execute': cmd, **({'arguments': args} if args else {})}) + '\n'); qf.flush()
    while True:
        r = json.loads(qf.readline())
        if 'return' in r or 'error' in r: return r
qmp('qmp_capabilities')
state = {'say': '', 'pen': None, 'down': False, 'stop': False}
def recorder(rdir):
    os.makedirs(rdir, exist_ok=True)
    r = socket.socket(socket.AF_UNIX); r.connect(f'{out}/rec.sock'); rf = r.makefile('rw'); rf.readline()
    def rq(cmd, args=None):
        rf.write(json.dumps({'execute': cmd, **({'arguments': args} if args else {})}) + '\n'); rf.flush()
        while True:
            m = json.loads(rf.readline())
            if 'return' in m or 'error' in m: return m
    rq('qmp_capabilities')
    from PIL import Image
    frames, last, n, t0 = [], None, 0, time.time()
    while not state['stop']:
        t = time.time(); f = f'{rdir}/grab.ppm'
        if 'return' in rq('screendump', {'filename': f}):
            data = open(f, 'rb').read(); h = hashlib.md5(data).hexdigest()
            if h != last:
                last = h; name = f'f{n:05d}.png'; n += 1
                Image.open(f).save(f'{rdir}/{name}')
            frames.append({'t': round(t - t0, 3), 'img': f'f{n - 1:05d}.png', 'say': state['say'],
                           'pen': state['pen'], 'down': state['down']})
        time.sleep(max(0, 0.1 - (time.time() - t)))
    json.dump(frames, open(f'{rdir}/frames.json', 'w'))
rec = None
if a.record:
    rec = threading.Thread(target=recorder, args=(os.path.abspath(a.record),)); rec.start()
log = open(f'{out}/console.txt', 'wb')
console = b''
def pump():
    global console
    try:
        while True:
            d = ser.recv(65536)
            if not d: break
            console += d; log.write(d); log.flush()
    except BlockingIOError: pass
def until(text, limit):
    t0 = time.time()
    while text.encode() not in console:
        pump()
        if time.time() - t0 > limit or p.poll() is not None:
            state['stop'] = True
            sys.exit(f'desk-run: no "{text}" in {limit} s (exit {p.poll()})')
        time.sleep(0.2)
def ab(v, n): return min(0x7fff, (v * 0x8000 + 0x4000) // n)
def pen(x, y, down=None):
    state['pen'] = (x, y)
    if down is not None: state['down'] = down
    ev = [{'type': 'abs', 'data': {'axis': 'x', 'value': ab(x, 320)}},
          {"type": "abs", "data": {"axis": "y", "value": ab(y, 448)}}]
    if down is not None: ev.append({'type': 'btn', 'data': {'button': 'left', 'down': down}})
    qmp('input-send-event', {'events': ev})
keys = {'left': 'left', 'right': 'right', 'up': 'up', 'down': 'down', 'center': 'ret',
        'contacts': 'f1', 'calendar': 'f2', 'tasks': 'f3', 'notes': 'f4', 'hotsync': 'h', 'power': 'p'}
t0 = time.time()
if a.boot_key:
    hold = lambda d: qmp('input-send-event', {'events': [{'type': 'key', 'data': {'down': d, 'key': {'type': 'qcode', 'data': keys[a.boot_key]}}}]})
    hold(True); until('SDL: go', a.wait); hold(False)
until('Modus CL REPL', a.wait)
print(f'desk-run: desk up in {time.time() - t0:.0f} s')
for step in a.steps:
    kind, _, arg = step.partition(':')
    if kind == 'tap':
        v = list(map(int, arg.split(','))); x, y = v[0], v[1]
        pen(x, y, True); time.sleep(v[2] / 1000 if len(v) > 2 else 0.4); pen(x, y, False); time.sleep(0.6)
    elif kind == 'tapuntil':
        # X,Y,FILE,WORD: tap until WORD shows once more in FILE (a log the tap's effect writes) --
        # on a loaded host the guest can miss a tap; one more tap after a hit would land on the next screen
        x, y, f, word = arg.split(',', 3); x, y = int(x), int(y)
        def hits():
            try: return open(f, errors='replace').read().count(word)
            except OSError: return 0
        n0 = hits()
        for k in range(20):
            pen(x, y, True); time.sleep(0.6); pen(x, y, False)
            t2 = time.time()
            while hits() <= n0 and time.time() - t2 < 30: pump(); time.sleep(0.2)
            if hits() > n0: break
            print(f'desk-run: tap {x},{y} missed ({word!r} not in {f}); again', flush=True)
        time.sleep(0.6)
    elif kind == 'drag':
        x, y, x2, y2 = map(int, arg.split(',')); pen(x, y, True); time.sleep(0.3)
        for i in range(1, 13):
            pen(x + (x2 - x) * i // 12, y + (y2 - y) * i // 12); time.sleep(0.15)
        pen(x2, y2, False); time.sleep(0.5)
    elif kind == 'path':
        pts = [tuple(map(int, q.split(','))) for q in arg.split(';')]
        pen(*pts[0], True); time.sleep(0.15)
        for x, y in pts[1:]: pen(x, y); time.sleep(0.06)
        pen(*pts[-1], False); time.sleep(0.5)
    elif kind == 'key':
        name, _, ms = arg.partition(':'); ms = int(ms or 300)
        qmp('send-key', {'keys': [{'type': 'qcode', 'data': keys[name]}], 'hold-time': ms}); time.sleep(ms / 1000 + 0.5)
    elif kind == 'wait':
        t2 = time.time()
        while time.time() - t2 < float(arg): pump(); time.sleep(0.05)
    elif kind == 'say': state['say'] = arg
    elif kind == 'file':
        t2 = time.time()
        while not os.path.exists(arg) and time.time() - t2 < a.wait: pump(); time.sleep(0.2)
        if os.path.exists(arg): os.remove(arg)
        else: print('file: no', arg, file=sys.stderr)
    elif kind == 'send':
        # paced by the echo, 16 bytes at a time: the UART model drops what overruns its FIFO, and a
        # long line sent while the desk ticks (a loaded host) lost whole lines
        data = arg.encode(); mark = len(console); i = 0
        while i < len(data):
            chunk = data[i:i + 16]
            ser.setblocking(True); ser.sendall(chunk); ser.setblocking(False)
            i += len(chunk); t2 = time.time()
            while len(console) - mark < i and time.time() - t2 < 30 and p.poll() is None:
                pump(); time.sleep(0.002)
        ser.setblocking(True); ser.sendall(b'\r'); ser.setblocking(False)
    elif kind == 'until': until(arg, a.wait)
    elif kind == 'shot':
        f = f'{out}/{arg}.ppm'
        try: os.remove(f)
        except FileNotFoundError: pass
        qmp('screendump', {'filename': f})
        subprocess.run(['python3', '-c', f'from PIL import Image; Image.open("{f}").save("{out}/{arg}.png")'],
                       check=True)
        print(f'desk-run: {out}/{arg}.png')
    pump()
pump()
state['stop'] = True
if rec: rec.join()
p.kill()
