#!/usr/bin/env python3
"""The Palm Signer's bridge: relays on one side, the Palm's USB serial port on the other.

The Palm (tools/palm/signer/signer.lisp, the desk's Signer app) holds the key and does all of
NIP-46: it decrypts, decides, asks its user and signs.  This program only carries events: it
subscribes on each relay to kind-24133 events p-tagged to the signer's public key, hands each new
one to the Palm, and publishes what the Palm gives back.  It sees nothing but ciphertext.

    nip46-bridge.py --port /dev/ttyACM0 wss://relay.example.com [wss://another ...]

The relays are the user's choice, named here; the bunker URI the Palm prints (and this repeats)
names the same ones.  Only the Python standard library is used (no websockets, no pyserial), so
it runs as it is on a Raspberry Pi.

The link (one line each way, see signer.lisp): to the Palm HELLO, RELAYS <urls>, EVENT <json>;
from it SIGNER <pubkey>, URI <bunker-uri>, PUBLISH <json>, LOG <text>.
"""

import argparse
import base64
import json
import os
import queue
import select
import socket
import ssl
import struct
import sys
import termios
import threading
import time
import tty
import urllib.parse


def log(*a):
    print(time.strftime('%H:%M:%S'), *a, flush=True)


# ---- a WebSocket client (RFC 6455), text frames only ------------------------------------------

class WebSocket:
    def __init__(self, url, timeout=15):
        u = urllib.parse.urlsplit(url)
        if u.scheme not in ('ws', 'wss'):
            raise ValueError('not a ws:// or wss:// URL: %s' % url)
        port = u.port or (443 if u.scheme == 'wss' else 80)
        raw = socket.create_connection((u.hostname, port), timeout=timeout)
        if u.scheme == 'wss':
            raw = ssl.create_default_context().wrap_socket(raw, server_hostname=u.hostname)
        self.sock = raw
        self.buf = b''
        key = base64.b64encode(os.urandom(16)).decode()
        path = (u.path or '/') + ('?' + u.query if u.query else '')
        host = u.hostname + ('' if u.port is None else ':%d' % u.port)
        self.sock.sendall(('GET %s HTTP/1.1\r\nHost: %s\r\nUpgrade: websocket\r\n'
                           'Connection: Upgrade\r\nSec-WebSocket-Key: %s\r\n'
                           'Sec-WebSocket-Version: 13\r\n\r\n' % (path, host, key)).encode())
        while b'\r\n\r\n' not in self.buf:
            d = self.sock.recv(4096)
            if not d:
                raise ConnectionError('closed during the handshake')
            self.buf += d
        head, self.buf = self.buf.split(b'\r\n\r\n', 1)
        status = head.split(b'\r\n', 1)[0]
        if b' 101 ' not in status + b' ':
            raise ConnectionError('handshake refused: %s' % status.decode('latin-1'))
        self.lock = threading.Lock()

    def _frame(self, op, payload):
        n = len(payload)
        head = bytes([0x80 | op])
        if n < 126:
            head += bytes([0x80 | n])
        elif n < 65536:
            head += bytes([0x80 | 126]) + struct.pack('>H', n)
        else:
            head += bytes([0x80 | 127]) + struct.pack('>Q', n)
        mask = os.urandom(4)
        body = bytes(b ^ mask[i & 3] for i, b in enumerate(payload))
        with self.lock:
            self.sock.sendall(head + mask + body)

    def send(self, text):
        self._frame(1, text.encode())

    def close(self):
        try:
            self._frame(8, b'')
        except OSError:
            pass
        self.sock.close()

    def _need(self, n):
        while len(self.buf) < n:
            d = self.sock.recv(65536)
            if not d:
                raise ConnectionError('closed')
            self.buf += d
        out, self.buf = self.buf[:n], self.buf[n:]
        return out

    def recv(self):
        """The next text message (str); pings answered on the way.  ConnectionError at the end."""
        parts = []
        while True:
            b0, b1 = self._need(2)
            op, n = b0 & 15, b1 & 127
            if n == 126:
                n = struct.unpack('>H', self._need(2))[0]
            elif n == 127:
                n = struct.unpack('>Q', self._need(8))[0]
            mask = self._need(4) if b1 & 0x80 else None
            data = self._need(n)
            if mask:
                data = bytes(b ^ mask[i & 3] for i, b in enumerate(data))
            if op == 9:
                self._frame(10, data)
            elif op == 8:
                raise ConnectionError('closed by the relay')
            elif op in (0, 1, 2):
                parts.append(data)
                if b0 & 0x80:
                    return b''.join(parts).decode('utf-8', 'replace')


# ---- the Palm's serial port --------------------------------------------------------------------

class Port:
    def __init__(self, path):
        self.fd = os.open(path, os.O_RDWR | os.O_NOCTTY)
        try:
            tty.setraw(self.fd)
            a = termios.tcgetattr(self.fd)
            a[4] = a[5] = termios.B115200
            a[2] |= termios.CLOCAL | termios.CREAD
            termios.tcsetattr(self.fd, termios.TCSANOW, a)
        except termios.error:
            pass                                  # a pipe or a socket: no line settings
        self.lock = threading.Lock()
        self.buf = b''

    def send(self, line):
        data = (line + '\n').encode('utf-8')
        with self.lock:
            while data:
                n = os.write(self.fd, data)
                data = data[n:]

    def lines(self, timeout):
        """Whole lines that came in within TIMEOUT seconds (CR dropped)."""
        r, _, _ = select.select([self.fd], [], [], timeout)
        if r:
            try:
                d = os.read(self.fd, 65536)
            except OSError:
                d = b''
            if not d:
                raise ConnectionError('the serial port closed')
            self.buf += d
        out = []
        while b'\n' in self.buf:
            line, self.buf = self.buf.split(b'\n', 1)
            out.append(line.rstrip(b'\r').decode('utf-8', 'replace'))
        return out


# ---- the bridge --------------------------------------------------------------------------------

class Bridge:
    def __init__(self, relays, since):
        self.port = None
        self.relays = relays
        self.since = since
        self.pubkey = None
        self.uri = None
        self.seen = set()
        self.seen_lock = threading.Lock()
        self.socks = {}
        self.outbox = queue.Queue()

    def relay_loop(self, url):
        wait = 1
        while True:
            pk = self.pubkey
            if not pk:
                time.sleep(0.5)
                continue
            try:
                ws = WebSocket(url)
                ws.sock.settimeout(None)
                self.socks[url] = ws
                ws.send(json.dumps(['REQ', 'palm', {'kinds': [24133], '#p': [pk],
                                                    'since': int(time.time()) - self.since}]))
                log(url, 'subscribed')
                wait = 1
                while self.pubkey == pk:
                    m = json.loads(ws.recv())
                    if not isinstance(m, list) or not m:
                        continue
                    if m[0] == 'EVENT' and len(m) >= 3 and isinstance(m[2], dict):
                        ev = m[2]
                        with self.seen_lock:
                            if ev.get('id') in self.seen:
                                continue
                            self.seen.add(ev.get('id'))
                        if ev.get('pubkey') == pk:
                            continue                  # the Palm's own answers, echoed
                        log(url, 'request', ev.get('id', '')[:12], 'from', ev.get('pubkey', '')[:12])
                        try:
                            self.port.send('EVENT ' + json.dumps(ev, separators=(',', ':')))
                        except (OSError, AttributeError) as e:
                            log('not handed to the Palm:', e)
                            with self.seen_lock:
                                self.seen.discard(ev.get('id'))
                    elif m[0] == 'OK' and len(m) >= 3:
                        log(url, 'published' if m[2] else 'refused', str(m[1])[:12],
                            '' if m[2] else (m[3] if len(m) > 3 else ''))
                    elif m[0] == 'NOTICE':
                        log(url, 'notice:', m[1:])
                    elif m[0] == 'CLOSED':
                        log(url, 'subscription closed:', m[1:])
                        break
            except (OSError, ConnectionError, ValueError) as e:
                log(url, 'down:', e)
            self.socks.pop(url, None)
            time.sleep(wait)
            wait = min(wait * 2, 60)

    def publish(self, text):
        try:
            ev = json.loads(text)
        except ValueError:
            log('the Palm sent an unreadable event')
            return
        msg = json.dumps(['EVENT', ev], separators=(',', ':'))
        with self.seen_lock:
            self.seen.add(ev.get('id'))
        sent = 0
        for url, ws in list(self.socks.items()):
            try:
                ws.send(msg)
                sent += 1
            except OSError as e:
                log(url, 'send failed:', e)
        log('answer', ev.get('id', '')[:12], 'to %d relay%s' % (sent, '' if sent == 1 else 's'))

    def start(self):
        for url in self.relays:
            threading.Thread(target=self.relay_loop, args=(url,), daemon=True).start()

    def run(self, port):
        """Until PORT goes: HELLO until the Palm answers, then lines both ways."""
        self.port = port
        answered, last_hello, repl = False, 0, False
        while True:
            # the Lisp console holds the port until the Signer opens (the desk turns it on at boot):
            # a HELLO is then a form the REPL evaluates, the desk deaf to the pen meanwhile (10 s
            # in QEMU, a minute on the Palm) -- so no more of them.  None is needed: the Signer
            # says SIGNER itself on opening when the port is open at this end.
            if not answered and not repl and time.time() - last_hello > 2:
                self.port.send('HELLO')
                last_hello = time.time()
            for line in self.port.lines(0.2):
                # the console's last prompt can prefix the Signer's first line ("> SIGNER ...")
                while line.startswith('> ') and line[2:].split(' ', 1)[0] in ('SIGNER', 'URI', 'PUBLISH', 'LOG'):
                    line = line[2:]
                tag, _, rest = line.partition(' ')
                if tag == 'SIGNER':
                    repl = False
                    if rest != self.pubkey:
                        log('signer', rest)
                        self.pubkey = rest
                    # once a link: the Signer answers RELAYS by announcing itself again, so a
                    # RELAYS for every SIGNER was an endless exchange -- on the Palm, the whole desk
                    if not answered:
                        self.port.send('TIME %d' % int(time.time()))
                        self.port.send('RELAYS ' + ' '.join(self.relays))
                    answered = True
                elif tag == 'URI':
                    if rest != self.uri:
                        self.uri = rest
                        log('bunker URI:', rest)
                elif tag == 'PUBLISH':
                    self.publish(rest)
                elif tag == 'LOG':
                    log('palm:', rest)
                elif line.strip():
                    if not repl and (line.startswith('ERROR') or line.startswith('> ') or 'WARN' in line):
                        repl = True
                        log('the Lisp console has the port: waiting for the Signer to open')
                    if not repl:
                        log('palm said:', line[:120])


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    ap.add_argument('relays', nargs='+', help='ws:// or wss:// relay URLs')
    ap.add_argument('--port', default='/dev/ttyACM0', help='the Palm\'s serial port (or a pty)')
    ap.add_argument('--since', type=int, default=30,
                    help='seconds back to ask relays for (older requests are not answered)')
    a = ap.parse_args()
    bridge = Bridge(a.relays, a.since)
    bridge.start()
    while True:
        try:
            port = Port(a.port)
        except OSError as e:
            log('waiting for %s (%s)' % (a.port, e.strerror))
            time.sleep(2)
            continue
        log('on', a.port)
        try:
            bridge.run(port)
        except (ConnectionError, OSError) as e:
            log('the port went:', e)
            os.close(port.fd)
            time.sleep(1)


if __name__ == '__main__':
    try:
        main()
    except KeyboardInterrupt:
        pass
