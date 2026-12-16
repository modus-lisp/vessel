#!/usr/bin/env python3
"""ws-forward.py: plaintext ws:// on this box's Bluetooth network, carried on to public wss:// relays.

    ws-forward.py --listen 10.77.0.1:80 [--user NAME] damus=wss://relay.example.com [NAME=wss://... ...]

For the Palm's Signer (signer/relays.lisp), which has no TLS, beside pan-nap.py.  On the Palm the
first relay is ws://10.77.0.1/damus.  Only the relays named here can be reached: it is not a proxy
to anywhere.  This end makes the TLS connection and checks the relay's certificate; after the
handshake it moves bytes both ways and parses none.  What passes is NIP-46's: sealed and signed, so
this box learns who talks to whom and when, and cannot read or forge a request.

The handshake's answer gets one header more, "X-Relay-URL: wss://relay.example.com", the address by
which everyone else knows the relay: the Signer names it in its bunker URI.

Python's standard library only.  --user: the user to become once the port is bound (a low port)."""
import argparse, asyncio, os, pwd, socket, ssl, sys, time, urllib.parse

IDLE = 200          # seconds without a byte either way; the Palm pings after 60
MAX_CLIENTS = 16


def log(*a):
    print(time.strftime('%H:%M:%S'), *a, flush=True)


def relay_arg(s):
    name, eq, url = s.partition('=')
    u = urllib.parse.urlsplit(url)
    if not (eq and name.isalnum() and u.scheme == 'wss' and u.hostname):
        raise argparse.ArgumentTypeError('not NAME=wss://HOST[/PATH]: %s' % s)
    return name, url


async def refuse(w, status):
    w.write(('HTTP/1.1 %s\r\nContent-Length: 0\r\nConnection: close\r\n\r\n' % status).encode())
    await w.drain()


async def splice(r, w, beat):
    while True:
        d = await r.read(16384)
        if not d:
            return
        beat[0] = time.monotonic()
        w.write(d)
        await w.drain()


async def watch(beat):
    while time.monotonic() - beat[0] < IDLE:
        await asyncio.sleep(5)


class Forwarder:
    def __init__(self, relays):
        self.relays, self.clients, self.tls = relays, 0, ssl.create_default_context()

    async def client(self, r, w):
        who = w.get_extra_info('peername')[0]
        self.clients += 1
        try:
            if self.clients > MAX_CLIENTS:
                return await refuse(w, '503 Service Unavailable')
            await self.serve(who, r, w)
        except (OSError, ssl.SSLError, asyncio.IncompleteReadError, asyncio.LimitOverrunError,
                asyncio.TimeoutError) as e:
            log(who, 'ended:', type(e).__name__, e)
        finally:
            self.clients -= 1
            w.close()

    async def serve(self, who, r, w):
        head = (await asyncio.wait_for(r.readuntil(b'\r\n\r\n'), 30)).decode('latin-1').split('\r\n')
        line = head[0].split(' ')
        h = {k.strip().lower(): v.strip() for k, _, v in (l.partition(':') for l in head[1:] if l)}
        name = line[1].strip('/') if len(line) == 3 else ''
        key = h.get('sec-websocket-key', '')
        url = self.relays.get(name)
        if url is None:
            log(who, 'asked for an unknown relay')
            return await refuse(w, '404 Not Found')
        if line[0] != 'GET' or h.get('upgrade', '').lower() != 'websocket' or not key:
            return await refuse(w, '400 Bad Request')
        u = urllib.parse.urlsplit(url)
        host = u.hostname + (':%d' % u.port if u.port else '')
        path = (u.path or '/') + ('?' + u.query if u.query else '')
        try:
            ur, uw = await asyncio.wait_for(
                asyncio.open_connection(u.hostname, u.port or 443, ssl=self.tls, server_hostname=u.hostname), 15)
        except (OSError, asyncio.TimeoutError) as e:
            log(who, name, 'not reached:', type(e).__name__, e)
            return await refuse(w, '502 Bad Gateway')
        try:
            # a request of our own: of the client's, only its key goes on
            uw.write(('GET %s HTTP/1.1\r\nHost: %s\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n'
                      'Sec-WebSocket-Key: %s\r\nSec-WebSocket-Version: 13\r\n\r\n' % (path, host, key)).encode('latin-1'))
            ans = (await asyncio.wait_for(ur.readuntil(b'\r\n\r\n'), 15)).decode('latin-1').split('\r\n')
            if ans[0].split(' ')[1:2] != ['101']:
                log(who, name, 'refused:', ans[0])
                return await refuse(w, '502 Bad Gateway')
            # and of the relay's answer, what a WebSocket client needs and the time
            keep = [l for l in ans[1:] if l.partition(':')[0].lower() in
                    ('upgrade', 'connection', 'sec-websocket-accept', 'date')]
            w.write('\r\n'.join([ans[0], 'X-Relay-URL: ' + url] + keep + ['', '']).encode('latin-1'))
            await w.drain()
            log(who, name, 'up')
            beat = [time.monotonic()]
            tasks = [asyncio.create_task(t) for t in (splice(r, uw, beat), splice(ur, w, beat), watch(beat))]
            done, rest = await asyncio.wait(tasks, return_when=asyncio.FIRST_COMPLETED)
            for t in rest:
                t.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)
            log(who, name, 'down:', ('the client left', 'the relay left', 'idle')[tasks.index(done.pop())])
        finally:
            uw.close()


async def serve(sock, relays):
    async with await asyncio.start_server(Forwarder(relays).client, sock=sock, limit=16384) as s:
        await s.serve_forever()


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--listen', required=True, metavar='ADDR:PORT')
    ap.add_argument('--user')
    ap.add_argument('relays', nargs='+', type=relay_arg, metavar='NAME=wss://HOST')
    a = ap.parse_args()
    addr, _, port = a.listen.rpartition(':')
    sock = socket.socket()
    sock.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    sock.setsockopt(socket.IPPROTO_IP, 15, 1)     # IP_FREEBIND: the address may come later (pan-nap.py)
    sock.bind((addr, int(port)))
    if a.user:
        p = pwd.getpwnam(a.user)
        os.setgroups([]); os.setgid(p.pw_gid); os.setuid(p.pw_uid)
    if os.geteuid() == 0:
        sys.exit('name a --user: this does not serve as root')
    log('on ws://%s/ for %s' % (a.listen, ', '.join('/%s = %s' % r for r in a.relays)))
    try:
        asyncio.run(serve(sock, dict(a.relays)))
    except KeyboardInterrupt:
        pass


if __name__ == '__main__':
    main()
