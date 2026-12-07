#!/usr/bin/env python3
"""glass-drive.py ROM OUTDIR SCRIPT [--video FPS] [--shift N] [--nic NIC] [--machine iphone3g|iphone4|palmte2]
[--payload FILE] [--qemu PATH] [--ram-mb N] -- drive glass.wm on qemu-ios, or on QEMU's tosa as the Palm
Tungsten|E2 (palmte2: ROM is the image, -kernel; --payload, tools/iphone/iphone-payload.py's, goes to the
flash at PA 0; --ram-mb 32 tells the guest, by its ATAGs, the device's 32 MB of tosa's 64).
SCRIPT lines:  waitfor TEXT | line TEXT (typed + Return) | type TEXT | key NAME (ret bs tab esc)
  | move X Y [SECS] (pointer glides there, buttons as they are) | down | up | tap X Y
  | wait SECS | shot NAME | leave (Ctrl-]: back to the REPL)
Input goes to UART0 in kernel/iphone/iphone-glass.lisp's protocol.  With --video, the screen is
dumped FPS times a wall second and made into OUTDIR/glass.mp4; --shift sets -icount (2: ~250
MIPS, an ARM1176 at 412 MHz, align=on keeps virtual time with wall time)."""
import subprocess, sys, time, os, select, socket, calendar, random, shutil, struct, argparse
D = '/mnt/data-fast/claude/iphone3g'
ap = argparse.ArgumentParser(); ap.add_argument('rom'); ap.add_argument('out'); ap.add_argument('script')
ap.add_argument('--video', type=float, default=0); ap.add_argument('--shift', default=None)
ap.add_argument('--nic', default=None)
ap.add_argument('--machine', default='iphone3g', help='iphone3g (ROM via psion-rom), iphone4 or palmte2 (the image, -kernel)')
ap.add_argument('--payload', default=None, help='palmte2: the boot payload (tools/iphone/iphone-payload.py)')
ap.add_argument('--qemu', default=None, help='the QEMU binary (palmte2: qemu-system-arm)')
ap.add_argument('--ram-mb', type=int, default=64, help="palmte2: the RAM the ATAGs say (tosa has 64 MB)")
ap.add_argument('--sd', default=None, help="palmte2: boot as the device does -- ROM is the second stage "
                "(the build's OUT.loader), started as Cocoboot starts a kernel, and this the SD card "
                "(an image with MODUS.BIN in its FAT volume's root: tools/palm/palm-card.sh)")
a = ap.parse_args()
shutil.rmtree(a.out, ignore_errors=True); os.makedirs(a.out)
mon = f'{a.out}/mon.sock'
ut = calendar.timegm(time.gmtime()) + 2208988800
SW, SH = {'iphone4': (640, 960), 'palmte2': (320, 320)}.get(a.machine, (320, 480))   # the screen
cmd = [a.qemu or ('qemu-system-arm' if a.machine == 'palmte2' else f'{D}/qemu-ios/build/qemu-system-arm')]
if a.shift: cmd += ['-icount', f'shift={a.shift},align=on']
if a.nic: cmd += ['-nic', a.nic]
if a.machine == 'palmte2':   # QEMU's tosa (a PXA255): the image, the payload, the host time past the frame
    # the frame buffer is RAM's top MB (board palmte2's :RAM-TOP-RESERVE), the host time past it;
    # QEMU's ATAG_MEM size word is at RAM + #x11C
    top = 0xA0000000 + (a.ram_mb - 1) * 0x100000
    if a.sd:   # Cocoboot: its ATAGs at RAM + #x100, the kernel wherever Palm OS put it
        atags = f'{a.out}/atags.bin'
        open(atags, 'wb').write(struct.pack('<5I', 5, 0x54410001, 1, 4096, 0)
                                + struct.pack('<4I', 4, 0x54410002, a.ram_mb << 20, 0xA0000000)
                                + struct.pack('<2I', 0, 0))
        boot = ['-drive', f'if=sd,format=raw,file={a.sd}',
                '-device', f'loader,file={atags},addr=0xA0000100,force-raw=on',
                '-device', f'loader,file={a.rom},addr=0xA1800000,force-raw=on,cpu-num=0']
    else:
        boot = ['-kernel', a.rom, '-device', f'loader,addr=0xA000011C,data={a.ram_mb * 0x100000:#x},data-len=4']
    cmd += ['-M', 'tosa'] + boot + ['-device', f'loader,addr={top + 0x40010:#x},data={ut + 1:#x},data-len=4',
        '-display', 'none', '-serial', 'stdio', '-monitor', f'unix:{mon},server,nowait',
        '-qmp', f'unix:{a.out}/qmp.sock,server,nowait', '-no-reboot']
    # the RTC where Palm OS keeps it: local seconds since 1904 (QEMU's PXA RTC starts at -rtc base's
    # seconds since 1970, so that date 66 years on), which the desk takes over the word above
    # (kernel/palm/palm-screen.lisp BOARD-UNIVERSAL-TIME)
    palm = int(time.time() + time.localtime().tm_gmtoff) + 2082844800
    cmd += ['-rtc', 'base=' + time.strftime('%Y-%m-%dT%H:%M:%S', time.gmtime(palm))]
    if a.payload: cmd += ['-device', f'loader,file={a.payload},addr=0x0,force-raw=on']
    if a.ram_mb < 64:   # the RAM past what the guest was told, filled, to check at the end
        guard = f'{a.out}/guard.bin'
        open(guard, 'wb').write(b'\xA5\x5A\xC3\x3C' * ((64 - a.ram_mb) << 18))
        cmd += ['-device', f'loader,file={guard},addr={0xA0000000 + (a.ram_mb << 20):#x},force-raw=on']
elif a.machine == 'iphone4':   # ROM is the image itself: -kernel; the host time past the pixels
    cmd += ['-M', 'iPhone4', '-kernel', a.rom, '-device', f'loader,addr=0x5F960010,data={ut + 1:#x},data-len=4',
        '-display', 'none', '-serial', 'stdio', '-monitor', f'unix:{mon},server,nowait',
        '-qmp', f'unix:{a.out}/qmp.sock,server,nowait']
else:
    cmd += ['-M', f'iPod-Touch,bare=on,iboot={a.rom}', '-drive', f'if=pflash,format=raw,file={D}/nor.bin,readonly=on',
        '-device', f'loader,addr=0x0FEA0010,data={ut + 1:#x},data-len=4',
        '-display', 'none', '-serial', 'stdio', '-monitor', f'unix:{mon},server,nowait',
        '-qmp', f'unix:{a.out}/qmp.sock,server,nowait']
p = subprocess.Popen(cmd, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=open(f'{a.out}/qemu.err', 'w'))
os.set_blocking(p.stdout.fileno(), False)
log = open(f'{a.out}/console.txt', 'wb'); seen = b''
while not os.path.exists(mon): time.sleep(0.05)
time.sleep(0.1); s = socket.socket(socket.AF_UNIX); s.connect(mon); s.setblocking(False)
import json
while not os.path.exists(f'{a.out}/qmp.sock'): time.sleep(0.05)
q = socket.socket(socket.AF_UNIX); q.connect(f'{a.out}/qmp.sock'); q.recv(65536)
q.sendall(b'{"execute":"qmp_capabilities"}\n'); q.recv(65536); q.setblocking(False)
def qmp_events(evs):
    q.sendall((json.dumps({"execute": "input-send-event", "arguments": {"events": evs}}) + "\n").encode())
    try: q.recv(65536)
    except BlockingIOError: pass
def tpos(x, y):
    qmp_events([{"type": "abs", "data": {"axis": "x", "value": int(x * 32767 / SW)}},
                {"type": "abs", "data": {"axis": "y", "value": int(y * 32767 / SH)}}])
def tbtn(down): qmp_events([{"type": "btn", "data": {"down": down, "button": "left"}}])
t0 = time.time(); n = 0; px, py, mask = 160, 240, 0
def hmp(c):
    s.sendall((c + '\n').encode())
    try: s.recv(65536)
    except BlockingIOError: pass
def frame():
    global n
    if a.video and time.time() >= t0 + n / a.video:
        hmp(f'screendump {a.out}/f{n:05d}.ppm'); n += 1
def pump(dt):
    global seen
    end = time.time() + dt
    while True:
        frame()
        left = end - time.time()
        if left <= 0: return
        r, _, _ = select.select([p.stdout], [], [], min(left, 0.01))
        if r:
            d = p.stdout.read() or b''; seen += d; log.write(d); log.flush()
def send(b): p.stdin.write(b); p.stdin.flush()
def ptr(x, y, m):
    global px, py, mask
    px, py, mask = int(x), int(y), m
    send(bytes([0x10]) + struct.pack('<HHB', px, py, m))
def waitfor(text, limit=3600):
    global seen
    end = time.time() + limit
    while text.encode() not in seen:
        if time.time() > end: sys.exit(f'timeout waiting for {text!r}')
        pump(0.05)
    seen = seen[seen.index(text.encode()) + len(text):]
KEYS = {'ret': b'\r', 'bs': b'\x7f', 'tab': b'\t', 'esc': b'\x1b'}
for line in open(a.script).read().splitlines():
    if not line.strip() or line.startswith('#'): continue
    op, _, arg = line.partition(' ')
    if op == 'waitfor': waitfor(arg)
    elif op in ('line', 'type'):
        for ch in arg: send(ch.encode()); pump(random.uniform(0.06, 0.13))
        if op == 'line': pump(0.2); send(b'\r')
    elif op == 'key': send(KEYS[arg])
    elif op == 'move':
        xs = arg.split(); x, y = float(xs[0]), float(xs[1]); secs = float(xs[2]) if len(xs) > 2 else 0.5
        x0, y0 = px, py; steps = max(1, int(secs * 30))
        for i in range(1, steps + 1):
            f = i / steps; f = f * f * (3 - 2 * f)
            ptr(x0 + (x - x0) * f, y0 + (y - y0) * f, mask); pump(secs / steps)
    elif op == 'down': ptr(px, py, 1)
    elif op == 'up': ptr(px, py, 0)
    elif op == 'tap':
        x, y = map(float, arg.split()); ptr(x, y, mask); pump(0.05); ptr(x, y, 1); pump(0.12); ptr(x, y, 0)
    elif op == 'wait': pump(float(arg))
    elif op == 'shot': hmp(f'screendump {a.out}/{arg}.ppm'); pump(0.3)
    elif op == 'leave': send(b'\x1d')
    # the TOUCH SCREEN: QEMU's absolute mouse through the monitor (qemu-ios turns it into
    # multitouch frames): 0..32767 across, its y from the top here
    elif op == 'hmp': hmp(arg)
    elif op in ('touch', 'tdown', 'tup', 'tmove'):
        xs = arg.split()
        if op == 'touch':
            x, y = float(xs[0]), float(xs[1]); tpos(x, y); pump(0.05); tbtn(True); pump(0.15); tbtn(False)
            px, py = x, y
        elif op == 'tdown': tpos(px, py); tbtn(True)
        elif op == 'tup': tbtn(False)
        else:
            x, y = float(xs[0]), float(xs[1]); secs = float(xs[2]) if len(xs) > 2 else 0.5
            x0, y0 = px, py; steps = max(1, int(secs * 20))
            for i in range(1, steps + 1):
                f = i / steps; f = f * f * (3 - 2 * f)
                tpos(x0 + (x - x0) * f, y0 + (y - y0) * f); pump(secs / steps)
            px, py = x, y
    elif op == 'prof':
        secs, fn = arg.split(); end = time.time() + float(secs); pcs = []
        while time.time() < end:
            s.setblocking(True); s.settimeout(2); s.sendall(b'info registers\n'); d = b''
            try:
                while b'R15=' not in d or b'(qemu)' not in d.split(b'R15=')[-1]: d += s.recv(65536)
            except socket.timeout: pass
            s.setblocking(False)
            import re as _re
            m = _re.search(rb'R15=([0-9a-f]{8})', d); r = _re.search(rb'R14=([0-9a-f]{8})', d)
            if m: pcs.append((m.group(1).decode(), r.group(1).decode() if r else '0'))
            pump(0.01)
        open(f'{a.out}/{fn}', 'w').write(''.join(f'{x} {y}\n' for x, y in pcs))
    elif op == 'sh':   # a host command (ssh into the phone), run while the console is pumped
        sp = subprocess.Popen(arg, shell=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        while sp.poll() is None: pump(0.05)
        out = sp.stdout.read().decode(errors='replace')
        open(f'{a.out}/sh.txt', 'a').write(f'$ {arg}\n{out}\n'); print('sh:', out.strip()[-300:])
    else: sys.exit(f'bad line: {line}')
    pump(0.02)
if a.machine == 'palmte2' and a.ram_mb < 64:   # did the guest stay in the RAM it was told of?
    s.setblocking(True); s.settimeout(30)
    hmp(f'pmemsave {0xA0000000 + (a.ram_mb << 20):#x} {(64 - a.ram_mb) << 20} "{a.out}/guard.out"')
    for _ in range(300):
        if os.path.exists(f'{a.out}/guard.out') and os.path.getsize(f'{a.out}/guard.out') == (64 - a.ram_mb) << 20: break
        time.sleep(0.1)
    same = open(f'{a.out}/guard.out', 'rb').read() == open(f'{a.out}/guard.bin', 'rb').read()
    print(f'RAM past {a.ram_mb} MB untouched: {"yes" if same else "NO"}')
p.kill(); time.sleep(0.5)
if a.video:
    subprocess.run(['ffmpeg', '-loglevel', 'error', '-y', '-framerate', str(a.video), '-i', f'{a.out}/f%05d.ppm',
                    '-vf', f'scale={2 * SW}:{2 * SH}:flags=neighbor,format=yuv420p', f'{a.out}/glass.mp4'], check=True)
    print(f'{n} frames, {time.time() - t0:.0f} s -> {a.out}/glass.mp4')
print('done')
