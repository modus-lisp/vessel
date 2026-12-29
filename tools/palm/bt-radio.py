#!/usr/bin/env python3
"""bt-radio.py SOCKET [--type TEXT [--delay S]] [--peer-name NAME] [--log]: a Bluetooth radio on QEMU palmte2's HWUART.

The Tungsten|E2's radio (a Broadcom BCM2035, Bluetooth 1.2) sits on the PXA255's HWUART, speaking
HCI in H4 framing: #x01 command (opcode, length, parameters), #x02 ACL data (handle, length, data),
#x04 event (code, length, parameters).  This is that radio, with two devices in range:

  - a Bluetooth HID keyboard (00:1F:20:4D:6F:64, --peer-name), ported from the PowerBook's QEMU
    usb-bt-hci model (qemu-ppc hw/usb/dev-bt-hci.c): no pairing needed (any PIN taken if the host
    asks), HID control and interrupt channels; with --type TEXT it types TEXT (a key pressed and let
    go a character) --delay seconds after the host opened its interrupt channel;
  - a PAN network access point, "modulator" (00:1A:7D:DA:71:13, as the Pi's BlueZ would be):
    legacy pairing with PIN 0000 and encryption before BNEP (PSM #x0F, else "security block"); its
    connection answered "pending" first and an Information Request sent, as Linux does; BNEP setup
    as NAP; behind it a small IP host, 10.77.0.1: ARP, DHCP (the Palm gets 10.77.0.10), ICMP echo,
    UDP echo (port 7), and HTTP on port 80 (one canned page, connection closed); with --forward,
    TCP to any other port of it goes to the same port of this computer's 127.0.0.1.

ACL goes both ways in pieces of the buffer size Read Buffer Size gives (339 bytes), so L2CAP
reassembly and fragmentation are exercised; Number of Completed Packets follows each host packet.

QEMU serves the HWUART as its fourth serial port, a socket this connects to:
    -serial null -serial null -chardev socket,id=bt,path=SOCKET,server=on,wait=off -serial chardev:bt
(after desk-run.py's own -serial, the console).

As on the real E2 the radio has no address of its own: it is zeros until Broadcom's Write BD_ADDR,
and again after each HCI Reset.
"""
import signal, argparse, os, select, socket, struct, sys, time

ARP_LATE = 4                                            # seconds before the NAP answers who-has
KBD = bytes([0x64, 0x6f, 0x4d, 0x20, 0x1f, 0x00])       # 00:1F:20:4D:6F:64
NAP = bytes([0x13, 0x71, 0xda, 0x7d, 0x1a, 0x00])       # 00:1A:7D:DA:71:13
ACL_MTU, ACL_BUFS = 339, 8
NAP_IP, LEASE_IP = bytes([10, 77, 0, 1]), bytes([10, 77, 0, 10])
PAGE = b'<html><body>hello from the Bluetooth access point</body></html>\n'

ap = argparse.ArgumentParser()
ap.add_argument('sock'); ap.add_argument('--type', default=''); ap.add_argument('--peer-name', default='Modus Keyboard')
ap.add_argument('--log', action='store_true')
ap.add_argument('--forward', action='store_true')
ap.add_argument('--internet', action='store_true',
                help='also DNS at the access point (this computer\'s resolver) and TCP to any address, carried there')
ap.add_argument('--delay', type=float, default=0.0, help='seconds from the HID channel open to the typing')
ap.add_argument('--no-address', type=int, default=0, metavar='N', help='the Nth link to the access point: DHCP unanswered, hung up after 3 s (an iPhone)')
ap.add_argument('--stuck', type=int, default=0, metavar='N', help='at the Nth link the radio stops answering, until it is started again (HCI Reset)')
ap.add_argument('--called', action='store_true', help='once the scans are on, the access point calls and hangs up, as a phone that forgot us does')
ap.add_argument('--phone', choices=('android', 'ios'),
                help='the access point a phone sharing its connection, not the Pi: see PHONES')
a = ap.parse_args()

# --phone: Bluetooth tethering as a phone does it.  Its own subnet (Android's 192.168.44.0/24, iOS
# Personal Hotspot's 172.20.10.0/28), DNS at the phone, ARP answered at once; after BNEP setup the
# filters a phone's stack sets (protocol types, multicast); IPv6 router adverts and other multicast;
# now and then an extension header; and the link's own events -- role switch, sniff mode in and out,
# slots and packet types changed -- that a phone's link manager brings about.
PHONES = {'android': dict(ip=(192, 168, 44, 1), lease=(192, 168, 44, 173), mask=(255, 255, 255, 0),
                          name=b'Pixel 7', cls=(0x0c, 0x02, 0x5a)),
          'ios': dict(ip=(172, 20, 10, 1), lease=(172, 20, 10, 2), mask=(255, 255, 255, 240),
                      name=b'iPhone', cls=(0x0c, 0x02, 0x7a))}
PHONE = PHONES.get(a.phone)
MASK = bytes(PHONE['mask']) if PHONE else bytes([255, 255, 255, 0])
if PHONE: NAP_IP, LEASE_IP, ARP_LATE = bytes(PHONE['ip']), bytes(PHONE['lease']), 0
def dotted(ip): return '.'.join(map(str, ip))

def log(*x):
    if a.log: print('bt-radio:', *x, file=sys.stderr, flush=True)

s = socket.socket(socket.AF_UNIX)
for _ in range(3000):
    try: s.connect(a.sock); break
    except OSError: time.sleep(0.1)
else: sys.exit('bt-radio: no socket ' + a.sock)
log('connected')

PEERS = {KBD: dict(name=a.peer_name.encode(), cls=(0x40, 0x25, 0x00), kind='kbd', pin=None, handle=1),
         NAP: dict(name=PHONE['name'] if PHONE else b'modulator', cls=PHONE['cls'] if PHONE else (0x00, 0x03, 0x02),
                   kind='nap', pin=b'0000', handle=2)}
st = {'name': b'Tungsten E2', 'peer': None, 'ident': 0, 'chans': {}, 'typed': False, 'auth': False, 'enc': False,
      'keys': {}, 'pairing': None, 'frag': b'', 'tcp': {},
      'local': bytes(6), 'late': [], 'loud_at': 0, 'phone_at': 0, 'phone_n': 0, 'sniff': False, 'links': 0, 'hang_at': None}

def out(b): s.sendall(b)
def event(code, params): log('event %02x %s' % (code, params.hex()[:80])); out(bytes([4, code, len(params)]) + params)
def complete(op, status, rest=b''): event(0x0e, bytes([1]) + struct.pack('<HB', op, status) + rest)
def status(op, st_): event(0x0f, bytes([st_, 1]) + struct.pack('<H', op))
def handle(): return PEERS[st['peer']]['handle'] if st['peer'] else 0

def l2cap(cid, data):
    """An L2CAP frame to the host, in ACL pieces of ACL_MTU."""
    log('acl cid %04x %s' % (cid, data.hex()[:80]))
    frame, pb = struct.pack('<HH', len(data), cid) + data, 2
    while frame:
        piece, frame = frame[:ACL_MTU], frame[ACL_MTU:]
        out(bytes([2]) + struct.pack('<HH', handle() | (pb << 12), len(piece)) + piece); pb = 1

def sig(code, ident, data): l2cap(1, bytes([code, ident]) + struct.pack('<H', len(data)) + data)
def new_ident():
    st['ident'] = st['ident'] % 255 + 1; return st['ident']

# ---- L2CAP signalling, as the peer ----------------------------------------------------------------

LOCAL_CID = {0x11: 0x0040, 0x13: 0x0041, 0x0f: 0x0042}

def open_chan(c, ident):
    sig(0x03, ident, struct.pack('<HHHH', c['local'], c['remote'], 0, 0))
    opts = struct.pack('<BBH', 1, 2, 1691) if c['psm'] == 0x0f else b''
    sig(0x04, new_ident(), struct.pack('<HH', c['remote'], 0) + opts)

def peer_signal(p):
    kind = PEERS[st['peer']]['kind']
    while len(p) >= 4:
        code, ident, clen = p[0], p[1], p[2] | p[3] << 8
        d = p[4:4 + clen]
        if code == 0x02:                                  # Connection Request
            psm, scid = struct.unpack('<HH', d[:4])
            ok = (kind == 'kbd' and psm in (0x11, 0x13)) or (kind == 'nap' and psm == 0x0f)
            if not ok:
                sig(0x03, ident, struct.pack('<HHHH', 0, scid, 2, 0))
            elif kind == 'nap' and not st['enc']:
                sig(0x03, ident, struct.pack('<HHHH', 0, scid, 3, 0))     # security block
            else:
                c = dict(psm=psm, local=LOCAL_CID[psm], remote=scid, open=False)
                st['chans'][c['local']] = c
                if kind == 'nap':                         # as Linux: pending, and what can you do?
                    sig(0x03, ident, struct.pack('<HHHH', c['local'], scid, 1, 0))
                    st['info'] = (new_ident(), c, ident)
                    sig(0x0a, st['info'][0], struct.pack('<H', 2))
                else:
                    open_chan(c, ident)
        elif code == 0x0b:                                # Information Response
            if st.get('info') and st['info'][0] == ident:
                _, c, cident = st.pop('info')
                log('information response %s' % d.hex())
                open_chan(c, cident)
        elif code == 0x04:                                # Configure Request
            c = st['chans'].get(struct.unpack('<H', d[:2])[0])
            sig(0x05, ident, struct.pack('<HHH', c['remote'] if c else 0, 0, 0))
            if c: c['open'] = True
        elif code == 0x05: pass                           # Configure Response
        elif code == 0x06:                                # Disconnection Request
            sig(0x07, ident, d[:4])
            st['chans'].pop(struct.unpack('<H', d[:2])[0], None)
        elif code == 0x08: sig(0x09, ident, d[:32])       # Echo
        elif code == 0x0a: sig(0x0b, ident, d[:2] + b'\x01\x00')   # Information: not supported
        elif code in (0x01, 0x03, 0x07, 0x09): pass
        else: sig(0x01, ident, b'\x00\x00')               # Command Reject
        p = p[4 + clen:]

def chan(psm):
    for c in st['chans'].values():
        if c['psm'] == psm and c['open']: return c

# ---- the keyboard ---------------------------------------------------------------------------------

def hid_control(p):
    if not p: return
    t = p[0] & 0xf0
    if t == 0x10: return
    l2cap(chan(0x11)['remote'], bytes([0x00 if t in (0x70, 0x90, 0x50) else 0x03]))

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
            l2cap(chan(0x13)['remote'], b'\xa1\x01' + rep); time.sleep(0.05)
    st['typed'] = True

# ---- the access point: BNEP and a small IP host ----------------------------------------------------

NAP_MAC = NAP[::-1]

def csum(b):
    if len(b) % 2: b += b'\0'
    t = sum(struct.unpack('!%dH' % (len(b) // 2), b))
    while t >> 16: t = (t & 0xffff) + (t >> 16)
    return (~t) & 0xffff

def ipv4(dst, proto, payload, src=NAP_IP):
    h = struct.pack('!BBHHHBBH4s4s', 0x45, 0, 20 + len(payload), 0, 0, 64, proto, 0, src, dst)
    return h[:10] + struct.pack('!H', csum(h)) + h[12:] + payload

def udp(src_ip, dst_ip, sport, dport, data):
    u = struct.pack('!HHHH', sport, dport, 8 + len(data), 0) + data
    c = csum(src_ip + dst_ip + struct.pack('!BBH', 0, 17, len(u)) + u) or 0xffff
    return u[:6] + struct.pack('!H', c) + u[8:]

def tcp_seg(dst_ip, sport, dport, seq, ack, flags, data=b'', src=NAP_IP):
    t = struct.pack('!HHIIBBHHH', sport, dport, seq, ack, 5 << 4, flags, 4096, 0, 0) + data
    c = csum(src + dst_ip + struct.pack('!BBH', 0, 6, len(t)) + t)
    return t[:16] + struct.pack('!H', c) + t[18:]

def eth_out(dst_mac, etype, payload):
    """To the host over BNEP: compressed when both ends are the link's own."""
    ext = b''
    if PHONE:
        st['phone_n'] += 1
        if st['phone_n'] % 7 == 0: ext = bytes([0x00, 3, 5, 0, 0])       # an extension: a control message (an empty multicast filter)
    head = bytes([2 | (0x80 if ext else 0)]) if dst_mac == st['host_mac'] else \
        bytes([0x80 if ext else 0]) + dst_mac + NAP_MAC
    frame = head + struct.pack('!H', etype) + ext + payload
    c = chan(0x0f)
    if c: l2cap(c['remote'], frame)                       # a late one: the link may have gone

def dhcp_reply(req, kind):
    xid, chaddr = req[4:8], req[28:44]
    b = struct.pack('!BBBB', 2, 1, 6, 0) + xid + bytes(8) + LEASE_IP + NAP_IP + bytes(4) + chaddr
    b += bytes(192) + bytes([99, 130, 83, 99])
    b += bytes([53, 1, kind, 54, 4]) + NAP_IP + bytes([51, 4, 0, 1, 81, 128, 1, 4]) + MASK + bytes([3, 4]) + NAP_IP
    b += bytes([6, 4]) + NAP_IP + bytes([255])
    return b

# --forward: the host's TCP ended here, its bytes carried on to a socket.  What the host takes in order
# only; what is lost sent again as Linux does: after a time out measured from the round trip (RFC 6298;
# a fixed second filled a busy host's queue with copies), or three acknowledgements alike, and then the
# next hole at each acknowledgement until all that had been sent by then is through (RFC 6582).
# BT_RADIO_DROP=100,400: those data segments, counted from 1, lost on the way.
fwd = {}
DROP = {int(x) for x in os.environ.get('BT_RADIO_DROP', '').split(',') if x}
segs = 0
TRACE = bool(os.environ.get('BT_RADIO_TRACE'))                       # every forwarded segment, logged

def fwd_send(k, c, flags, data=b'', at=None):
    global segs
    seq = c['seq'] if at is None else at
    if TRACE: log('> %d %s seq %d ack %d len %d' % (k[0], hex(flags), seq - 5000, c['rcv'], len(data)))
    if data: segs += 1
    if data and segs in DROP: log('segment %d lost on purpose' % segs)
    else: eth_out(c['mac'], 0x0800, ipv4(c['ip'], 6, tcp_seg(c['ip'], k[1], k[0], seq, c['rcv'], flags, data, k[2]), k[2]))
    if at is None:
        c['seq'] = (c['seq'] + len(data) + (1 if flags & 3 else 0)) & 0xffffffff
        if data:
            if not c['out']: c['sent_at'] = time.time()
            c['out'].extend(data)
            if not c.get('timed'): c['timed'] = (c['seq'], time.time())

def ahead(a, b): return 0 < ((a - b) & 0xffffffff) <= 0x7fffffff

def fwd_again(k, c):
    """The oldest unacknowledged segment, again; a round trip measured across it would mean nothing."""
    c['timed'] = None
    fwd_send(k, c, 0x18, bytes(c['out'][:1360]), at=c['una'])
    c['sent_at'] = time.time()

def fwd_acked(k, c, ack):
    """Our data up to ACK arrived: the round trip measured, the next hole filled."""
    now = time.time()
    if c.get('timed') and not ahead(c['timed'][0], ack):
        r = now - c['timed'][1]; c['timed'] = None
        if 'srtt' in c: c['var'] += (abs(c['srtt'] - r) - c['var']) / 4; c['srtt'] += (r - c['srtt']) / 8
        else: c['srtt'], c['var'] = r, r / 2
        c['rto'] = min(120.0, c['srtt'] + max(0.2, 4 * c['var']))      # (a longer wait stands until a new measure)
    c['sent_at'], c['dups'] = now, 0
    if c.get('recover') is not None:
        if c['out'] and ahead(c['recover'], ack): fwd_again(k, c)
        else: c['recover'], c['high'], c['slow'] = None, c['recover'], False

def fwd_lost(k, c, why):
    log('forward %d: %d again: %s' % (k[1], c['una'] - 5001, why))
    c['recover'] = c['seq']; fwd_again(k, c)

def forward_in(mac, src, sport, dport, seq, ack, flags, data, dst=NAP_IP):
    k = (sport, dport, dst); c = fwd.get(k)
    if TRACE: log('< %d %s seq %d ack %d len %d%s' % (sport, hex(flags), seq, (ack - 5000) & 0xffffffff, len(data),
                                                      ' pending' if c and c.get('pending') else ''))
    if flags & 0x02:
        if c:                                                         # SYN again: our SYN-ACK was lost
            if not c.get('pending') and c['una'] == 5001 and not c['out']:
                fwd_send(k, c, 0x12, at=5000)                         # (as Linux, answered again)
            return
        there = '127.0.0.1' if dst == NAP_IP else '.'.join(map(str, dst))
        # connected in the background (FORWARD_OUT answers the SYN then): a slow far end must not
        # hold up the link's other traffic
        so = socket.socket(); so.setblocking(False); so.connect_ex((there, dport))
        fwd[k] = dict(sock=so, mac=mac, ip=src, seq=5000, una=5001, rcv=(seq + 1) & 0xffffffff, win=0, fin=False,
                      pending=time.time() + 10, there=there, out=bytearray(), sent_at=0)
        return
    if not c or c.get('pending'): return
    if flags & 0x04: log('forward %d: reset' % dport); c['sock'].close(); del fwd[k]; return
    if flags & 0x10:
        done = (ack - c['una']) & 0xffffffff
        if done <= 0x7fffffff: c['una'] = ack
        c['win'] = struct.unpack('!H', last_win)[0]
        if 0 < done <= len(c['out']) + 1:                             # +1: our FIN
            del c['out'][:done]; fwd_acked(k, c, ack)
        elif done == 0 and c['out'] and not data:
            c['dups'] = c.get('dups', 0) + 1
            if c['dups'] == 3 and c.get('recover') is None and not ahead(c.get('high', 5001), c['una']):
                fwd_lost(k, c, 'three acknowledgements alike')
    if data:
        if seq == c['rcv']:
            c['rcv'] = (seq + len(data)) & 0xffffffff
            try: c['sock'].setblocking(True); c['sock'].sendall(data); c['sock'].setblocking(False)
            except OSError: pass
        fwd_send(k, c, 0x10)

def forward_out():
    """What the sockets have for the host, as much as its window takes."""
    for k, c in list(fwd.items()):
        if c.get('pending'):
            if select.select([], [c['sock']], [], 0)[1]:
                err = c['sock'].getsockopt(socket.SOL_SOCKET, socket.SO_ERROR)
            elif time.time() > c['pending']: err = 'timed out'
            else: continue
            if err:
                log('forward %s:%d: %s' % (c['there'], k[1], err))
                c['seq'] = 0; fwd_send(k, c, 0x14); c['sock'].close(); del fwd[k]
            else:
                log('forward %s:%d: open' % (c['there'], k[1]))
                c['pending'] = None; fwd_send(k, c, 0x12)
            continue
        if c.get('out') and time.time() - c['sent_at'] > c.get('rto', 1.0):  # not acknowledged: again,
            c['slow'] = True; fwd_lost(k, c, 'nothing for %.1f s' % c.get('rto', 1.0))         # backing off as Linux does
            c['rto'] = min(120.0, 2 * c.get('rto', 1.0))
        room = min(1360, c['win'] - ((c['seq'] - c['una']) & 0xffffffff))
        if c['fin'] or room <= 0 or c.get('slow'): continue              # after a time out, first what was lost
        try: d = c['sock'].recv(room)
        except BlockingIOError: continue
        except OSError: d = b''
        if d: fwd_send(k, c, 0x18, d)
        else: log('forward %d: closed there' % k[1]); c['fin'] = True; fwd_send(k, c, 0x11)

def dns_answer(q):
    """One A record from this computer's resolver, or name error."""
    i, labels = 12, []
    while i < len(q) and q[i]: labels.append(q[i + 1:i + 1 + q[i]].decode('latin-1')); i += 1 + q[i]
    name, question = '.'.join(labels), q[12:i + 5]
    try: ip = socket.inet_aton(socket.gethostbyname(name))
    except OSError: ip = None
    log('DNS %s -> %s' % (name, ip and socket.inet_ntoa(ip)))
    head = q[:2] + struct.pack('!HHHHH', 0x8180 if ip else 0x8183, 1, 1 if ip else 0, 0, 0)
    return head + question + (b'\xc0\x0c' + struct.pack('!HHIH', 1, 1, 60, 4) + ip if ip else b'')

def ip_in(src_mac, p):
    global last_win
    if len(p) < 20: return
    ihl, proto, src, dst = (p[0] & 15) * 4, p[9], p[12:16], p[16:20]
    body = p[ihl:struct.unpack('!H', p[2:4])[0]]
    if proto == 17 and len(body) >= 8:
        sport, dport = struct.unpack('!HH', body[:4]); data = body[8:]
        if dport == 67 and len(data) > 240:
            opts, kind = data[240:], None
            i = 0
            while i < len(opts) and opts[i] != 255:
                if opts[i] == 0: i += 1; continue
                if opts[i] == 53: kind = opts[i + 2]
                i += 2 + opts[i + 1]
            reply = {1: 2, 3: 5}.get(kind)
            if st['links'] == a.no_address:
                st['hang_at'] = st['hang_at'] or time.time() + 3; reply = None
            log('DHCP %s -> %s' % (kind, reply))
            if reply:
                d = dhcp_reply(data, reply)
                eth_out(b'\xff' * 6, 0x0800, ipv4(b'\xff' * 4, 17, udp(NAP_IP, b'\xff' * 4, 67, 68, d)))
        elif dport == 53 and dst == NAP_IP and a.internet and len(data) > 12:
            eth_out(src_mac, 0x0800, ipv4(src, 17, udp(NAP_IP, src, 53, sport, dns_answer(data))))
        elif dport == 7 and dst == NAP_IP:
            eth_out(src_mac, 0x0800, ipv4(src, 17, udp(NAP_IP, src, 7, sport, data)))
    elif proto == 1 and dst == NAP_IP and body[:1] == b'\x08':       # echo request
        r = b'\x00\x00\x00\x00' + body[4:]
        r = r[:2] + struct.pack('!H', csum(r)) + r[4:]
        log('ping from %s' % '.'.join(map(str, src)))
        eth_out(src_mac, 0x0800, ipv4(src, 1, r))
    elif proto == 6 and dst != NAP_IP and a.internet and len(body) >= 20:
        sport, dport, seq, ack, off, flags = struct.unpack('!HHIIBB', body[:14])
        last_win = body[14:16]
        forward_in(src_mac, src, sport, dport, seq, ack, flags, body[(off >> 4) * 4:], dst)
    elif proto == 6 and dst == NAP_IP and len(body) >= 20:
        sport, dport, seq, ack, off, flags = struct.unpack('!HHIIBB', body[:14])
        data = body[(off >> 4) * 4:]
        last_win = body[14:16]
        if dport != 80:
            if a.forward: forward_in(src_mac, src, sport, dport, seq, ack, flags, data)
            return
        if flags & 0x02:                                              # SYN
            st['tcp'][sport] = dict(seq=1000, rcv=seq + 1, sent=False)
            eth_out(src_mac, 0x0800, ipv4(src, 6, tcp_seg(src, 80, sport, 1000, seq + 1, 0x12)))
            st['tcp'][sport]['seq'] = 1001
            return
        c = st['tcp'].get(sport)
        if not c: return
        if data:
            c['rcv'] = seq + len(data)
            if b'\r\n\r\n' in data and not c['sent']:
                log('HTTP %r' % data.split(b'\r\n')[0])
                resp = b'HTTP/1.0 200 OK\r\nContent-Type: text/html\r\nContent-Length: %d\r\n\r\n' % len(PAGE) + PAGE
                eth_out(src_mac, 0x0800, ipv4(src, 6, tcp_seg(src, 80, sport, c['seq'], c['rcv'], 0x19, resp)))
                c['seq'] += len(resp) + 1; c['sent'] = True
            else:
                eth_out(src_mac, 0x0800, ipv4(src, 6, tcp_seg(src, 80, sport, c['seq'], c['rcv'], 0x10)))
        if flags & 0x01:                                              # FIN
            c['rcv'] = seq + len(data) + 1
            eth_out(src_mac, 0x0800, ipv4(src, 6, tcp_seg(src, 80, sport, c['seq'], c['rcv'], 0x10)))
            st['tcp'].pop(sport, None)

def eth_in(dst, src, etype, payload):
    st['host_mac'] = src
    if etype == 0x0806 and len(payload) >= 28 and payload[24:28] == NAP_IP and payload[6:8] == b'\x00\x01':
        log('ARP who-has ' + dotted(NAP_IP))
        r = struct.pack('!HHBBH', 1, 0x0800, 6, 4, 2) + NAP_MAC + NAP_IP + payload[8:14] + payload[14:18]
        st['late'].append((time.time() + ARP_LATE, src, 0x0806, r))
    elif etype == 0x0800:
        ip_in(src, payload)

def bnep_in(d):
    if not d: return
    t, ext = d[0] & 0x7f, d[0] & 0x80
    host = st.get('host_mac') or st['local'][::-1]
    if t == 1:
        ctl = d[1]
        if ctl == 1:                                                  # setup request
            uuid = d[2]; dst, src = d[3:3 + uuid], d[3 + uuid:3 + 2 * uuid]
            log('BNEP setup %s from %s' % (dst.hex(), src.hex()))
            ok = dst[-2:] == b'\x11\x16' and src[-2:] == b'\x11\x15'
            l2cap(chan(0x0f)['remote'], bytes([1, 2]) + (b'\x00\x00' if ok else b'\x00\x02'))
            st['host_mac'] = st['local'][::-1]
            if ok and PHONE:                                          # a phone's filters, set at once
                l2cap(chan(0x0f)['remote'], bytes([1, 3, 0, 8, 0x08, 0x00, 0x08, 0x06, 0x86, 0xdd, 0x86, 0xdd]))
                l2cap(chan(0x0f)['remote'], bytes([1, 5, 0, 12]) + bytes.fromhex('01005e000000') + bytes.fromhex('01005e7fffff'))
        elif ctl in (3, 5): l2cap(chan(0x0f)['remote'], bytes([1, ctl + 1, 0, 0]))
        elif ctl in (4, 6): log('BNEP filter answer %d: %s' % (ctl, d[2:4].hex()))
        else: log('BNEP control %d' % ctl)
        return
    if t == 0: dst, src, at = d[1:7], d[7:13], 13
    elif t == 2: dst, src, at = NAP_MAC, host, 1
    elif t == 3: dst, src, at = NAP_MAC, d[1:7], 7
    elif t == 4: dst, src, at = d[1:7], host, 7
    else: return
    etype = struct.unpack('!H', d[at:at + 2])[0]; at += 2
    while ext:
        ext = d[at] & 0x80; at += 2 + d[at + 1]
    eth_in(dst, src, etype, d[at:])

# ---- ACL and commands -------------------------------------------------------------------------------

def acl(p):
    h, pb, dlen = (p[0] | p[1] << 8) & 0xfff, (p[1] >> 4) & 3, p[2] | p[3] << 8
    event(0x13, bytes([1]) + struct.pack('<HH', h, 1))                # Number of Completed Packets
    if not st['peer'] or h != handle(): return
    st['frag'] = p[4:4 + dlen] if pb != 1 else st['frag'] + p[4:4 + dlen]
    f = st['frag']
    if len(f) < 4 or len(f) < 4 + (f[0] | f[1] << 8): return
    st['frag'] = b''
    l2len, cid = struct.unpack('<HH', f[:4]); d = f[4:4 + l2len]
    if cid == 1: peer_signal(d); return
    c = st['chans'].get(cid)
    if not c or not c['open']: return
    if c['psm'] == 0x11: hid_control(d)
    elif c['psm'] == 0x0f: bnep_in(d)

def auth_done(ok):
    st['auth'] = ok; st['pairing'] = None
    event(0x06, bytes([0 if ok else 0x05]) + struct.pack('<H', handle()))

def command(op, d):
    log('command %04x %s' % (op, d.hex()[:80]))
    if op == 0x0401:                                      # Inquiry
        status(op, 0)
        for addr, p in PEERS.items():
            event(0x02, bytes([1]) + addr + bytes([1, 0, 0]) + bytes(p['cls']) + bytes(2))
        event(0x01, b'\x00')
    elif op == 0x0419:                                    # Remote Name Request
        status(op, 0)
        p = PEERS.get(d[:6])
        event(0x07, (b'\x00' + d[:6] + p['name'].ljust(248, b'\0')) if p else (b'\x04' + d[:6] + bytes(248)))
    elif op == 0x0405:                                    # Create Connection
        status(op, 0)
        p = PEERS.get(d[:6])
        if p:
            st.update(peer=d[:6], chans={}, auth=False, enc=False, frag=b'', tcp={}, hang_at=None); st.pop('open_at', None)
            if d[:6] == NAP: st['links'] += 1
            event(0x03, b'\x00' + struct.pack('<H', p['handle']) + d[:6] + b'\x01\x00')
            if d[:6] == NAP and st['links'] == a.stuck: st['stuck'] = True; log('stuck')
        else: event(0x03, b'\x04\x00\x00' + d[:6] + b'\x01\x00')
    elif op == 0x0406:                                    # Disconnect
        status(op, 0)
        event(0x05, bytes([0 if st['peer'] else 2]) + d[:2] + b'\x16')
        st.update(peer=None, chans={}, auth=False, enc=False)
    elif op == 0x0411:                                    # Authentication Requested
        status(op, 0 if st['peer'] else 0x02)
        if st['peer']:
            st['pairing'] = 'key'; event(0x17, st['peer'])                       # Link Key Request
    elif op == 0x040b:                                    # Link Key Request Reply
        complete(op, 0, d[:6])
        if st['pairing'] == 'key':
            if st['keys'].get(d[:6]) == d[6:22]: auth_done(True)
            else: auth_done(False)
    elif op == 0x040c:                                    # Link Key Request Negative Reply
        complete(op, 0, d[:6])
        if st['pairing'] == 'key': st['pairing'] = 'pin'; event(0x16, st['peer'])   # PIN Code Request
    elif op == 0x040d:                                    # PIN Code Request Reply
        complete(op, 0, d[:6])
        pin = d[7:7 + d[6]]; want = PEERS[st['peer']]['pin']
        log('PIN %r (wanted %r)' % (pin, want))
        if want is None or pin == want:
            key = os.urandom(16); st['keys'][st['peer']] = key
            event(0x18, st['peer'] + key + b'\x00')                               # Link Key Notification
            auth_done(True)
        else: auth_done(False)
    elif op == 0x040e:                                    # PIN Code Request Negative Reply
        complete(op, 0, d[:6]); auth_done(False)
    elif op == 0x0413:                                    # Set Connection Encryption
        status(op, 0)
        st['enc'] = st['auth'] and d[2] == 1
        event(0x08, bytes([0 if st['auth'] else 0x05]) + d[:2] + bytes([1 if st['enc'] else 0]))
    elif op == 0x0409: complete(op, 0, d[:6])             # Accept Connection Request
    elif op == 0x1001: complete(op, 0, struct.pack('<BHBHH', 2, 0, 2, 0x000f, 0))   # 1.2, Broadcom
    elif op == 0x1003: complete(op, 0, bytes([0xff, 0xff, 0x8d, 0xfe, 0x9b, 0xf9, 0x00, 0x80]))
    elif op == 0x1005: complete(op, 0, struct.pack('<HBHH', ACL_MTU, 64, ACL_BUFS, 0))
    elif op == 0x1009: complete(op, 0, st['local'])
    elif op == 0x0c14: complete(op, 0, st['name'][:248].ljust(248, b'\0'))
    elif op == 0x0c13: st['name'] = d.split(b'\0')[0]; complete(op, 0)
    elif op == 0xfc01: st['local'] = d[:6]; complete(op, 0)   # Broadcom's Write BD_ADDR
    elif op == 0x0c03: st.update(local=bytes(6), peer=None, chans={}, auth=False, enc=False); complete(op, 0)
    elif op == 0x0c1a and a.called:
        complete(op, 0); h = struct.pack('<H', PEERS[NAP]['handle'])
        event(0x03, b'\x00' + h + NAP + b'\x01\x00'); event(0x05, b'\x00' + h + b'\x13')
    elif op >> 10 == 3: complete(op, 0)
    else: log('unknown command %04x' % op); complete(op, 0x01)

def late_and_loud():
    """What a real access point does and a simulated one need not: the Palm's E2 heard its gateway's
    ARP answer after DHCP-CLIENT had gone, and its multicast names until the heap was full."""
    now = time.time()
    if st['hang_at'] and st['peer'] and now >= st['hang_at']:
        event(0x05, b'\x00' + struct.pack('<H', handle()) + b'\x13')
        st.update(peer=None, chans={}, auth=False, enc=False, hang_at=None)
    for x in [x for x in st['late'] if x[0] <= now]:
        st['late'].remove(x); eth_out(*x[1:])
    if PHONE and st['peer'] and now >= st['phone_at']:
        st['phone_at'] = now + 3; h = struct.pack('<H', handle())
        if not st.get('switched'):                                    # once: role switch, slots, packet types
            st['switched'] = True
            event(0x12, b'\x00' + st['peer'] + b'\x01')                  # Role Change: we are slave
            event(0x1b, h + b'\x05')                                     # Max Slots Change
            event(0x1d, b'\x00' + h + struct.pack('<H', 0xcc18))         # Connection Packet Type Changed
        st['sniff'] = not st['sniff']                                 # Mode Change: sniff, active, ...
        event(0x14, b'\x00' + h + bytes([2 if st['sniff'] else 0]) + struct.pack('<H', 800 if st['sniff'] else 0))
        if st.get('host_mac') and chan(0x0f):                         # a router advert to all nodes
            eth_out(bytes.fromhex('333300000001'), 0x86dd, bytes(6) + b'\x3a\xff' + bytes(32) + b'\x86' + bytes(63))
    if st.get('host_mac') and chan(0x0f) and now >= st['loud_at']:
        st['loud_at'] = now + 1
        eth_out(bytes.fromhex('01005e0000fb'), 0x0800, ipv4(bytes([224, 0, 0, 251]), 17, bytes(1200)))

def hang_up(*_):
    """SIGUSR1: every far end closes at once, as when a network goes away."""
    log('every connection closed there')
    for c in fwd.values():
        try: c['sock'].shutdown(socket.SHUT_RD)
        except OSError: pass
signal.signal(signal.SIGUSR1, hang_up)

buf = b''
while True:
    if select.select([s] + [c['sock'] for c in fwd.values() if not c['fin'] and not c.get('pending')], [], [], 0.1)[0]:
        if select.select([s], [], [], 0)[0]:
            x = s.recv(4096)
            if not x: break
            buf += x
            if st.get('stuck'):                                   # out of step: nothing means anything but a Reset
                i = buf.find(b'\x01\x03\x0c\x00')
                if i < 0: buf = buf[-3:]; continue
                buf = buf[i:]; st['stuck'] = False; log('started again')
    forward_out()
    late_and_loud()
    while buf:
        t = buf[0]
        if t == 1 and len(buf) >= 4 and len(buf) >= 4 + buf[3]:
            command(buf[1] | buf[2] << 8, buf[4:4 + buf[3]]); buf = buf[4 + buf[3]:]
        elif t == 2 and len(buf) >= 5 and len(buf) >= 5 + (buf[3] | buf[4] << 8):
            n = 5 + (buf[3] | buf[4] << 8); acl(buf[1:n]); buf = buf[n:]
        elif t not in (1, 2): log('dropped %02x' % t); buf = buf[1:]
        else: break
    c = chan(0x13)
    if a.type and not st['typed'] and c:
        st.setdefault('open_at', time.time())
        if time.time() - st['open_at'] >= a.delay: type_text()
log('closed')
