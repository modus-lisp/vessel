#!/usr/bin/env python3
"""desk-video.py ROM OUTDIR SCRIPT [FPS] [SHIFT] -- a realtime-approximate video of the iPhone desk.
qemu-ios runs at about an ARM1176's pace (-icount shift=SHIFT,align=on: 2 = 4 ns an instruction,
250 MIPS ~ a 412 MHz ARM11), the host's time handed to the desk through QEMU's loader; SCRIPT's lines
are typed a key at a time at a human pace (a line is sent once the prompt is back, after a pause);
the screen is dumped FPS times a wall-clock second and made into OUTDIR/desk.mp4."""
import subprocess, sys, time, os, select, socket, calendar, random, shutil
D = '/mnt/data-fast/claude/iphone3g'
rom, out, script = sys.argv[1:4]
fps = float(sys.argv[4]) if len(sys.argv) > 4 else 10
shift = sys.argv[5] if len(sys.argv) > 5 else '2'
shutil.rmtree(out, ignore_errors=True); os.makedirs(out)
mon = f'{out}/mon.sock'
ut = calendar.timegm(time.gmtime()) + 2208988800
p = subprocess.Popen([f'{D}/qemu-ios/build/qemu-system-arm', '-icount', f'shift={shift},align=on',
    '-M', f'iPod-Touch,bare=on,iboot={rom}', '-drive', f'if=pflash,format=raw,file={D}/nor.bin,readonly=on',
    '-device', f'loader,addr=0x0FEA0010,data={ut + 1:#x},data-len=4',
    '-display', 'none', '-serial', 'stdio', '-monitor', f'unix:{mon},server,nowait'],
    stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=open(f'{out}/qemu.err', 'w'))
os.set_blocking(p.stdout.fileno(), False)
log = open(f'{out}/console.txt', 'wb'); buf = b''
while not os.path.exists(mon): time.sleep(0.05)
time.sleep(0.1); s = socket.socket(socket.AF_UNIX); s.connect(mon); s.setblocking(False)
t0 = time.time(); n = 0
def frame():
    global n
    if time.time() >= t0 + n / fps:
        s.sendall(f'screendump {out}/f{n:05d}.ppm\n'.encode()); n += 1
        try: s.recv(65536)
        except BlockingIOError: pass
def pump(dt):
    global buf
    end = time.time() + dt
    while True:
        frame()
        left = end - time.time()
        if left <= 0: return
        r, _, _ = select.select([p.stdout], [], [], min(left, 0.01))
        if r:
            d = p.stdout.read() or b''; buf += d; log.write(d); log.flush()
def prompt(limit=60):
    global buf
    end = time.time() + limit
    while time.time() < end and not (buf.endswith(b'\n> ') or buf.rstrip(b' ').endswith(b'\n>')): pump(0.02)
    buf = b''
prompt(); pump(2.0)
for line in open(script).read().splitlines():
    if line.startswith('#pause'):
        pump(float(line.split()[1])); continue
    for ch in line:
        p.stdin.write(ch.encode()); p.stdin.flush(); pump(random.uniform(0.05, 0.12))
    pump(0.25); p.stdin.write(b'\r'); p.stdin.flush()
    prompt(); pump(1.5)
pump(2.0)
p.kill()
time.sleep(0.5)
subprocess.run(['ffmpeg', '-loglevel', 'error', '-y', '-framerate', str(fps), '-i', f'{out}/f%05d.ppm',
                '-vf', 'scale=640:960:flags=neighbor,format=yuv420p', f'{out}/desk.mp4'], check=True)
print(f'{n} frames over {time.time() - t0:.1f} s -> {out}/desk.mp4')
