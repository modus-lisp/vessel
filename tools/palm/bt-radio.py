#!/usr/bin/env python3
"""bt-radio.py SOCKET [--type TEXT [--delay S]] [--peer-name NAME] [--log]: a Bluetooth radio on QEMU palmte2's HWUART.

The Tungsten|E2's radio (a Broadcom BCM2035, Bluetooth 1.2) sits on the PXA255's HWUART, speaking
HCI in H4 framing: #x01 command (opcode, length, parameters), #x02 ACL data (handle, length, data),
#x04 event (code, length, parameters).  This is that radio, with one simulated peer in range -- a
Bluetooth HID keyboard -- ported from the PowerBook's QEMU usb-bt-hci model (qemu-ppc
hw/usb/dev-bt-hci.c), which answers the same commands over USB.

QEMU serves the HWUART as its fourth serial port, a socket this connects to:
    -serial null -serial null -chardev socket,id=bt,path=SOCKET,server=on,wait=off -serial chardev:bt
(after desk-run.py's own -serial, the console).  With --type TEXT, the keyboard types TEXT (a key
pressed and let go for each character) once the host has opened its HID interrupt channel, --delay
seconds after.

Commands answered: Reset; Read Local Version (HCI 1.2, Broadcom, as a BCM2035), Features, Buffer
Size, BD_ADDR, Local Name; OGF 3's Write/Set commands (success); Inquiry (one result: the peer);
Remote Name Request; Create Connection (no pairing); Disconnect.  Others: "unknown HCI command".
"""
import argparse, os, socket, struct, sys, time

LOCAL = bytes([0x01, 0x00, 0x00, 0x2d, 0x0e, 0x00])     # 00:0E:2D:00:00:01, little-endian
PEER = bytes([0x64, 0x6f, 0x4d, 0x20, 0x1f, 0x00])      # 00:1F:20:4D:6F:64
HANDLE, CID_CTRL, CID_INTR = 0x0001, 0x0040, 0x0041

ap = argparse.ArgumentParser()
ap.add_argument('sock'); ap.add_argument('--type', default=''); ap.add_argument('--peer-name', default='Modus Keyboard')
ap.add_argument('--log', action='store_true')
ap.add_argument('--delay', type=float, default=0.0, help='seconds from the HID channel open to the typing')
a = ap.parse_args()

def log(*x):
    if a.log: print('bt-radio:', *x, file=sys.stderr, flush=True)

s = socket.socket(socket.AF_UNIX)
for _ in range(3000):
    try: s.connect(a.sock); break
    except OSError: time.sleep(0.1)
else: sys.exit('bt-radio: no socket ' + a.sock)
log('connected')

st = {'name': b'Tungsten E2', 'conn': False, 'ident': 0, 'ctrl': None, 'intr': None, 'typed': False}

def out(b): s.sendall(b)
def event(code, params): log('event %02x %s' % (code, params.hex())); out(bytes([4, code, len(params)]) + params)
def complete(op, status, rest=b''): event(0x0e, bytes([1]) + struct.pack('<HB', op, status) + rest)
def status(op, st_): event(0x0f, bytes([st_, 1]) + struct.pack('<H', op))
def l2cap(cid, data):
    log('acl cid %04x %s' % (cid, data.hex()))
    out(bytes([2]) + struct.pack('<HHHH', HANDLE | (2 << 12), len(data) + 4, len(data), cid) + data)
def sig(code, ident, data): l2cap(1, bytes([code, ident]) + struct.pack('<H', len(data)) + data)

def chan_by_local(cid):
    for k in ('ctrl', 'intr'):
        c = st[k]
        if c and c['local'] == cid: return c
    return None

def peer_signal(p):
    while len(p) >= 4:
        code, ident, clen = p[0], p[1], p[2] | p[3] << 8
        d = p[4:4 + clen]
        if code == 0x02:                                  # Connection Request
            psm, scid = struct.unpack('<HH', d[:4])
            k = {0x11: 'ctrl', 0x13: 'intr'}.get(psm)
            if k: st[k] = {'psm': psm, 'local': CID_CTRL if k == 'ctrl' else CID_INTR, 'remote': scid, 'open': False}
            sig(0x03, ident, struct.pack('<HHHH', st[k]['local'] if k else 0, scid, 0 if k else 2, 0))
            if k:
                st['ident'] = st['ident'] % 255 + 1
                sig(0x04, st['ident'], struct.pack('<HH', scid, 0))
        elif code == 0x04:                                # Configure Request
            c = chan_by_local(struct.unpack('<H', d[:2])[0])
            sig(0x05, ident, struct.pack('<HHH', c['remote'] if c else 0, 0, 0))
            if c: c['open'] = True
        elif code == 0x05: pass                           # Configure Response
        elif code == 0x06:                                # Disconnection Request
            c = chan_by_local(struct.unpack('<H', d[:2])[0])
            sig(0x07, ident, d[:4])
            for k in ('ctrl', 'intr'):
                if st[k] is c: st[k] = None
        elif code == 0x08: sig(0x09, ident, d[:32])       # Echo
        elif code == 0x0a: sig(0x0b, ident, d[:2] + b'\x01\x00')   # Information: not supported
        else: sig(0x01, ident, b'\x00\x00')               # Command Reject
        p = p[4 + clen:]

def hid_control(p):
    if not p: return
    t = p[0] & 0xf0
    if t == 0x10: return
    l2cap(st['ctrl']['remote'], bytes([0x00 if t in (0x70, 0x90, 0x50) else 0x03]))

KEYS = {**{chr(ord('a') + i): (0, 4 + i) for i in range(26)}, **{chr(ord('A') + i): (2, 4 + i) for i in range(26)},
        **{str(i): (0, 0x1d + i) for i in range(1, 10)}, '0': (0, 0x27), '\n': (0, 0x28), ' ': (0, 0x2c),
        '-': (0, 0x2d), '=': (0, 0x2e), '(': (2, 0x26), ')': (2, 0x27), '*': (2, 0x25), '+': (2, 0x2e),
        "'": (0, 0x34), '"': (2, 0x34), ':': (2, 0x33), ';': (0, 0x33), ',': (0, 0x36), '.': (0, 0x37),
        '/': (0, 0x38), '?': (2, 0x38)}

def type_text():
    for ch in a.type:
        mod, key = KEYS.get(ch, (0, 0))
        if not key: continue
        for rep in (bytes([mod, 0, key, 0, 0, 0, 0, 0]), bytes(8)):
            l2cap(st['intr']['remote'], b'\xa1\x01' + rep); time.sleep(0.05)
    st['typed'] = True

def acl(p):
    handle = (p[0] | p[1] << 8) & 0xfff
    dlen = p[2] | p[3] << 8
    if handle == HANDLE and st['conn'] and dlen >= 4:
        l2len, cid = struct.unpack('<HH', p[4:8])
        d = p[8:8 + min(l2len, dlen - 4)]
        if cid == 1: peer_signal(d)
        elif st['ctrl'] and st['ctrl']['open'] and cid == st['ctrl']['local']: hid_control(d)
    event(0x13, bytes([1]) + struct.pack('<HH', handle, 1))   # Number of Completed Packets

def command(op, d):
    log('command %04x %s' % (op, d.hex()))
    name = a.peer_name.encode()[:248]
    if op == 0x0401:                                      # Inquiry
        status(op, 0)
        event(0x02, bytes([1]) + PEER + bytes([1, 0, 0, 0x40, 0x25, 0x00, 0, 0]))
        event(0x01, b'\x00')
    elif op == 0x0419:                                    # Remote Name Request
        status(op, 0)
        if d[:6] == PEER: event(0x07, b'\x00' + PEER + name.ljust(248, b'\0'))
        else: event(0x07, b'\x04' + (d[:6] or PEER) + bytes(248))
    elif op == 0x0405:                                    # Create Connection
        status(op, 0)
        if d[:6] == PEER:
            st.update(conn=True, ctrl=None, intr=None); st.pop('open_at', None)
            event(0x03, b'\x00' + struct.pack('<H', HANDLE) + PEER + b'\x01\x00')
        else: event(0x03, b'\x04\x00\x00' + (d[:6] or PEER) + b'\x01\x00')
    elif op == 0x0406:                                    # Disconnect
        status(op, 0)
        event(0x05, bytes([0 if st['conn'] else 2]) + d[:2].ljust(2, b'\0') + b'\x16')
        st.update(conn=False, ctrl=None, intr=None)
    elif op == 0x1001: complete(op, 0, struct.pack('<BHBHH', 2, 0, 2, 0x000f, 0))   # 1.2, Broadcom
    elif op == 0x1003: complete(op, 0, bytes([0xff, 0xff, 0x8d, 0xfe, 0x9b, 0xf9, 0x00, 0x80]))
    elif op == 0x1005: complete(op, 0, struct.pack('<HBHH', 339, 64, 8, 0))
    elif op == 0x1009: complete(op, 0, LOCAL)
    elif op == 0x0c14: complete(op, 0, st['name'][:248].ljust(248, b'\0'))
    elif op == 0x0c13: st['name'] = d.split(b'\0')[0]; complete(op, 0)
    elif op == 0x0c03: st.update(conn=False, ctrl=None, intr=None); complete(op, 0)
    elif op >> 10 == 3: complete(op, 0)
    else: log('unknown command %04x' % op); complete(op, 0x01)

buf = b''
s.settimeout(0.1)
while True:
    try:
        x = s.recv(4096)
        if not x: break
        buf += x
    except socket.timeout: pass
    while buf:
        t = buf[0]
        if t == 1 and len(buf) >= 4 and len(buf) >= 4 + buf[3]:
            command(buf[1] | buf[2] << 8, buf[4:4 + buf[3]]); buf = buf[4 + buf[3]:]
        elif t == 2 and len(buf) >= 5 and len(buf) >= 5 + (buf[3] | buf[4] << 8):
            n = 5 + (buf[3] | buf[4] << 8); acl(buf[1:n]); buf = buf[n:]
        elif t not in (1, 2): log('dropped %02x' % t); buf = buf[1:]
        else: break
    if a.type and not st['typed'] and st['intr'] and st['intr']['open']:
        st.setdefault('open_at', time.time())
        if time.time() - st['open_at'] >= a.delay: type_text()
log('closed')
