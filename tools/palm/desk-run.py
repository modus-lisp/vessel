#!/usr/bin/env python3
"""desk-run.py IMAGE OUT [--mb N] [--qemu QEMU] [--wait S] STEP...: the Palm desk under vessel's QEMU
machine palmte2 (tools/palm/qemu-palmte2.patch), booted as on the device -- the second stage
(IMAGE.loader, or --loader) from RAM + 14 MB, IMAGE as MODUS.BIN on an SD card (palm-card.sh), the
ATAGs saying --mb MB (16), the RTC where Palm OS keeps it -- then driven:
    tap:X,Y            the pen down and up at screen pixel X Y
    drag:X,Y,X2,Y2     down at X Y, moved in steps to X2 Y2, up
    path:X,Y;X,Y;...   down at the first point, through the rest (a handwritten stroke), up
    key:NAME           a button: left right up down center contacts calendar tasks notes hotsync
    wait:S             S seconds
    shot:NAME          a screendump, OUT/NAME.png
    send:TEXT          TEXT and a return on the serial console (the REPL)
    until:TEXT         wait (up to --wait seconds) for TEXT on the console
The desk is up when the console shows "Modus CL REPL"; the run waits for that first."""
import os, sys, time, json, socket, struct, subprocess, argparse

ap = argparse.ArgumentParser()
ap.add_argument('image'); ap.add_argument('out'); ap.add_argument('steps', nargs='*')
ap.add_argument('--mb', type=int, default=16)
ap.add_argument('--qemu', default=os.environ.get('PALM_QEMU', 'qemu-system-arm'))
ap.add_argument('--loader'); ap.add_argument('--card')
ap.add_argument('--wait', type=int, default=1800)
a = ap.parse_intermixed_args()
here = os.path.dirname(os.path.abspath(__file__))
out = os.path.abspath(a.out); os.makedirs(out, exist_ok=True)
for f in ('qmp.sock', 'mon.sock', 'console.txt'):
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
p = subprocess.Popen(cmd, stderr=open(f'{out}/qemu.err', 'w'))
for _ in range(100):
    if os.path.exists(f'{out}/qmp.sock') and os.path.exists(f'{out}/serial.sock'): break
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
            sys.exit(f'desk-run: no "{text}" in {limit} s (exit {p.poll()})')
        time.sleep(0.2)
def ab(v, n): return min(0x7fff, (v * 0x8000 + 0x4000) // n)
def pen(x, y, down=None):
    ev = [{'type': 'abs', 'data': {'axis': 'x', 'value': ab(x, 320)}},
          {'type': 'abs', 'data': {'axis': 'y', 'value': ab(y, 320)}}]
    if down is not None: ev.append({'type': 'btn', 'data': {'button': 'left', 'down': down}})
    qmp('input-send-event', {'events': ev})
keys = {'left': 'left', 'right': 'right', 'up': 'up', 'down': 'down', 'center': 'ret',
        'contacts': 'f1', 'calendar': 'f2', 'tasks': 'f3', 'notes': 'f4', 'hotsync': 'h'}
t0 = time.time()
until('Modus CL REPL', a.wait)
print(f'desk-run: desk up in {time.time() - t0:.0f} s')
for step in a.steps:
    kind, _, arg = step.partition(':')
    if kind == 'tap':
        x, y = map(int, arg.split(',')); pen(x, y, True); time.sleep(0.4); pen(x, y, False); time.sleep(0.6)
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
        qmp('send-key', {'keys': [{'type': 'qcode', 'data': keys[arg]}], 'hold-time': 300}); time.sleep(0.8)
    elif kind == 'wait': time.sleep(float(arg))
    elif kind == 'send': ser.setblocking(True); ser.sendall(arg.encode() + b'\r'); ser.setblocking(False)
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
p.kill()
