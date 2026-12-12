#!/usr/bin/env python3
"""A scriptable USB host for the palmte2 machine's PXA25x UDC model (qemu-palm hw/arm/pxa25x_udc.c).

QEMU side:
    -chardev socket,id=udc,path=/tmp/udc.sock,server=on,wait=off -global pxa25x-udc.chardev=udc
(add -global pxa25x-udc.debug=1 .. 3 for a trace of host operations / register accesses).
Connecting the socket plugs the cable in: VBUS appears on GPIO 35 (active low); the UDC answers
once the guest has set UDCCR.UDE and raised the D+ pull-up on GPIO 53.

Command line: enumerate, then if the device is a USB mass-storage (Bulk-Only Transport) device,
INQUIRY, TEST UNIT READY, READ CAPACITY(10), READ(10), WRITE(10) + read back; if it is a CDC ACM
serial port, line coding and DTR, then --eval TEXT sent and --expect TEXT awaited:
    udc-host.py /tmp/udc.sock [--lba 100] [--no-write] [--eval '(* 6 7)' --expect 42] [-v]
or, with --pty LINK, the serial port carried to a pseudo-terminal whose name LINK points at (what a
program on the host opens as it would /dev/ttyACM0), re-enumerating when the device goes and comes:
    udc-host.py /tmp/udc.sock --pty /tmp/palm-tty

As a library (the file name has a hyphen, so load it by path):
    import importlib.util
    spec = importlib.util.spec_from_file_location('udc_host', '.../tools/palm/udc-host.py')
    u = importlib.util.module_from_spec(spec); spec.loader.exec_module(u)
    h = u.UDCHost('/tmp/udc.sock', timeout=20, poll=0.001, verbose=False)
    h.wait_present(); h.reset()
    dev = h.enumerate()                      # address 1, configuration 1; returns descriptors
    data = h.control_in(0x80, 6, 0x0100, 0, 18)        # GET_DESCRIPTOR(device)
    h.control_out(0x21, 0xff, 0, 0, b'')     # a class request with no data
    h.bulk_out(2, b'...'); h.bulk_in(1, 512)
    ms = u.MassStorage(h, dev)               # BOT on the first mass-storage interface
    ms.inquiry(); ms.read_capacity(); ms.read10(lba, n); ms.write10(lba, data)
    ms.scsi(cdb, data_in=n | data_out=b'...') -> (data, csw_status, residue)

The wire protocol (little-endian), one request -> one reply, synchronous:
    request  u8 op, u8 addr, u8 ep, u8 flags, u16 len, payload[len]   (IN: no payload, len = max)
    reply    u8 status, u8 0, u16 len, payload[len]
    status   0 OK (ACK, or data for IN), 1 NAK, 2 STALL, 3 NODEV (no device answered), 4 BAD
    ops      1 RESET (replies after the ~10 ms reset), 2 SETUP (8 bytes), 3 IN, 4 OUT,
             5 VBUS (flags bit 0), 6 STATUS (16 bytes: present vbus pullup UDE UDA address config 0,
             u32 UDCCR, u32 UDCCFR), 7 SUSPEND, 8 RESUME
The model NAKs while the guest has not loaded (IN) or emptied (OUT) a FIFO; this host retries every
`poll` seconds up to `timeout`.
"""

import argparse
import os
import select
import socket
import struct
import sys
import time

OK, NAK, STALL, NODEV, BAD = range(5)
STATUS_NAMES = {OK: 'OK', NAK: 'NAK', STALL: 'STALL', NODEV: 'NODEV', BAD: 'BAD'}
OP_RESET, OP_SETUP, OP_IN, OP_OUT, OP_VBUS, OP_STATUS, OP_SUSPEND, OP_RESUME = range(1, 9)


class USBError(Exception):
    pass


class Stall(USBError):
    pass


class Timeout(USBError):
    pass


class NoDevice(USBError):
    pass


class UDCHost:
    def __init__(self, path, timeout=20.0, poll=0.001, verbose=False):
        self.sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        self.sock.connect(path)
        self.timeout = timeout
        self.poll = poll
        self.verbose = verbose
        self.address = 0
        self.ep0_max = 8          # until the device descriptor says otherwise
        self.maxpacket = {}       # endpoint number -> wMaxPacketSize, from the configuration

    def log(self, *a):
        if self.verbose:
            print('[host]', *a, file=sys.stderr)

    # ---- the transport ------------------------------------------------------------------------

    def _recv(self, n):
        b = b''
        while len(b) < n:
            c = self.sock.recv(n - len(b))
            if not c:
                raise USBError('QEMU closed the connection')
            b += c
        return b

    def transact(self, op, addr=0, ep=0, flags=0, payload=b'', maxlen=0):
        """One request, one reply: (status, data)."""
        ln = maxlen if op == OP_IN else len(payload)
        self.sock.sendall(struct.pack('<BBBBH', op, addr, ep, flags, ln) +
                          (b'' if op == OP_IN else bytes(payload)))
        st, _, n = struct.unpack('<BBH', self._recv(4))
        data = self._recv(n) if n else b''
        return st, data

    def status(self):
        st, d = self.transact(OP_STATUS)
        present, vbus, pullup, ude, uda, addr, config, _, udccr, udccfr = struct.unpack('<8BII', d)
        return dict(present=present, vbus=vbus, pullup=pullup, ude=ude, uda=uda, address=addr,
                    config=config, udccr=udccr, udccfr=udccfr)

    def vbus(self, on):
        self.transact(OP_VBUS, flags=1 if on else 0)

    def suspend(self):
        self.transact(OP_SUSPEND)

    def resume(self):
        self.transact(OP_RESUME)

    def wait_present(self, timeout=None):
        """Wait for the guest to enable the UDC and pull D+ up."""
        end = time.time() + (timeout or self.timeout)
        while time.time() < end:
            s = self.status()
            if s['present']:
                return s
            time.sleep(0.05)
        raise Timeout('no device on the bus: %r' % (self.status(),))

    def reset(self):
        st, _ = self.transact(OP_RESET)
        if st == NODEV:
            raise NoDevice('reset: no device')
        self.address = 0
        self.ep0_max = 8
        self.log('bus reset')

    def _retry(self, what, fn):
        end = time.time() + self.timeout
        while True:
            st, data = fn()
            if st == OK:
                return data
            if st == STALL:
                raise Stall(what)
            if st == NODEV:
                raise NoDevice(what)
            if st == BAD:
                raise USBError('%s: malformed request' % what)
            if time.time() > end:
                raise Timeout(what + ': NAK until timeout')
            time.sleep(self.poll)

    def setup(self, packet):
        st, _ = self.transact(OP_SETUP, self.address, 0, payload=packet)
        if st != OK:
            raise NoDevice('SETUP: %s' % STATUS_NAMES.get(st, st))

    def in_packet(self, ep, maxlen):
        return self._retry('IN ep%d' % ep,
                           lambda: self.transact(OP_IN, self.address, ep, maxlen=maxlen))

    def out_packet(self, ep, data):
        return self._retry('OUT ep%d' % ep,
                           lambda: self.transact(OP_OUT, self.address, ep, payload=data))

    # ---- control transfers --------------------------------------------------------------------

    def control_in(self, bmRequestType, bRequest, wValue, wIndex, wLength):
        """A control read: SETUP, IN packets until short or wLength, status OUT (zero-length)."""
        self.setup(struct.pack('<BBHHH', bmRequestType | 0x80, bRequest, wValue, wIndex, wLength))
        data = b''
        while len(data) < wLength:
            p = self.in_packet(0, self.ep0_max)
            data += p
            if len(p) < self.ep0_max:
                break
        self.out_packet(0, b'')
        self.log('control in %02x %02x %04x %04x %d -> %d bytes' %
                 (bmRequestType | 0x80, bRequest, wValue, wIndex, wLength, len(data)))
        return data

    def control_out(self, bmRequestType, bRequest, wValue, wIndex, data=b''):
        """A control write (or no-data request): SETUP, OUT packets, status IN (zero-length)."""
        data = bytes(data)
        self.setup(struct.pack('<BBHHH', bmRequestType & 0x7f, bRequest, wValue, wIndex, len(data)))
        for i in range(0, len(data), self.ep0_max):
            self.out_packet(0, data[i:i + self.ep0_max])
        z = self.in_packet(0, 0)
        if z:
            raise USBError('status stage returned data')
        self.log('control out %02x %02x %04x %04x %d' %
                 (bmRequestType & 0x7f, bRequest, wValue, wIndex, len(data)))

    def get_descriptor(self, dtype, index, length, lang=0):
        return self.control_in(0x80, 6, dtype << 8 | index, lang, length)

    def set_address(self, addr):
        self.control_out(0x00, 5, addr, 0)
        self.address = addr

    def set_configuration(self, value):
        self.control_out(0x00, 9, value, 0)

    def clear_halt(self, ep_address):
        self.control_out(0x02, 1, 0, ep_address)       # CLEAR_FEATURE(ENDPOINT_HALT)

    def get_status(self, recipient=0, index=0):
        return struct.unpack('<H', self.control_in(0x80 | recipient, 0, 0, index, 2))[0]

    def get_string(self, index, lang=0x0409):
        if not index:
            return None
        d = self.get_descriptor(3, index, 255, lang)
        return d[2:d[0]].decode('utf-16-le', 'replace')

    def enumerate(self, address=1, configuration=1, settle=0.05):
        """GET_DESCRIPTOR(device) for bMaxPacketSize0, SET_ADDRESS, the device and configuration
        descriptors, SET_CONFIGURATION, then `settle` seconds' quiet, as a real host's driver
        binding gives: with UDCCFR.ACM = 0 the PXA25x ACKs SET_CONFIGURATION before the gadget
        has enabled its endpoints, and a CBW sent at once is lost (pxa25x_ep_enable flushes the
        OUT FIFO).  Returns a dict of the parsed descriptors."""
        d8 = self.get_descriptor(1, 0, 8)
        self.ep0_max = d8[7]
        self.set_address(address)
        dd = self.get_descriptor(1, 0, 18)
        dev = dict(zip(('bLength', 'bDescriptorType', 'bcdUSB', 'bDeviceClass', 'bDeviceSubClass',
                        'bDeviceProtocol', 'bMaxPacketSize0', 'idVendor', 'idProduct', 'bcdDevice',
                        'iManufacturer', 'iProduct', 'iSerialNumber', 'bNumConfigurations'),
                       struct.unpack('<BBHBBBBHHHBBBB', dd)))
        c9 = self.get_descriptor(2, 0, 9)
        total = struct.unpack('<H', c9[2:4])[0]
        cfg = self.get_descriptor(2, 0, total)
        dev['config_raw'] = cfg
        dev['interfaces'] = parse_config(cfg)
        for itf in dev['interfaces']:
            for ep in itf['endpoints']:
                self.maxpacket[ep['bEndpointAddress'] & 15] = ep['wMaxPacketSize']
        try:
            dev['manufacturer'] = self.get_string(dev['iManufacturer'])
            dev['product'] = self.get_string(dev['iProduct'])
            dev['serial'] = self.get_string(dev['iSerialNumber'])
        except Stall:
            pass
        self.set_configuration(configuration)
        time.sleep(settle)
        dev['configuration'] = configuration
        return dev

    # ---- bulk ---------------------------------------------------------------------------------

    def bulk_out(self, ep, data, zlp=False):
        """Send data in max-packet pieces (a zero-length packet at the end if zlp and aligned)."""
        mp = self.maxpacket.get(ep, 64)
        data = bytes(data)
        for i in range(0, len(data), mp):
            self.out_packet(ep, data[i:i + mp])
        if zlp and (len(data) % mp == 0):
            self.out_packet(ep, b'')

    def bulk_in(self, ep, length):
        """Read packets until a short one or length bytes."""
        mp = self.maxpacket.get(ep, 64)
        data = b''
        while len(data) < length:
            p = self.in_packet(ep, mp)
            data += p
            if len(p) < mp:
                break
        return data


class Console:
    """A CDC ACM serial port (communication + data interfaces): line coding, DTR, bytes both ways."""

    def __init__(self, host, dev):
        self.h = host
        itf = next(i for i in dev['interfaces'] if i['bInterfaceClass'] == 0x0A)
        self.comm = next(i for i in dev['interfaces'] if i['bInterfaceClass'] == 0x02)['bInterfaceNumber']
        self.ep_in = next(e['bEndpointAddress'] & 15 for e in itf['endpoints'] if e['bEndpointAddress'] & 0x80)
        self.ep_out = next(e['bEndpointAddress'] for e in itf['endpoints'] if not e['bEndpointAddress'] & 0x80)

    def open(self, baud=115200):
        """SET_LINE_CODING (8N1), GET_LINE_CODING, then DTR|RTS as a terminal opening the port does."""
        self.h.control_out(0x21, 0x20, 0, self.comm, struct.pack('<IBBB', baud, 0, 0, 8))
        lc = self.h.control_in(0xA1, 0x21, 0, self.comm, 7)
        self.h.control_out(0x21, 0x22, 3, self.comm, b'')
        return struct.unpack('<IBBB', bytes(lc))

    def close(self):
        self.h.control_out(0x21, 0x22, 0, self.comm, b'')

    def write(self, data):
        for i in range(0, len(data), 64):
            self.h.bulk_out(self.ep_out, data[i:i + 64])

    def read_until(self, token, timeout=30.0):
        """Bytes from the device until TOKEN is among them (or TIMEOUT): all of them."""
        got, end, t0 = b'', time.time() + timeout, self.h.timeout
        self.h.timeout = 0.2
        try:
            while token not in got and time.time() < end:
                try:
                    got += self.h.in_packet(self.ep_in, 64)
                except Timeout:
                    pass
        finally:
            self.h.timeout = t0
        return got


def pty_pump(h, link, verbose=False):
    """The device's serial port to a pseudo-terminal (LINK a symlink to it), both ways at once, for
    as long as this runs: when the device goes (the app closing the port) it is waited for and enumerated
    again.  The pty is raw: bytes pass as they are."""
    import tty
    master, slave = os.openpty()
    tty.setraw(slave)
    name = os.ttyname(slave)
    if os.path.lexists(link):
        os.unlink(link)
    os.symlink(name, link)
    print('pty: %s -> %s' % (link, name), flush=True)
    os.set_blocking(master, False)
    full = h.timeout
    while True:
        try:
            h.wait_present(timeout=None)
            h.reset()
            dev = h.enumerate()
            if not any(i['bInterfaceClass'] == 0x0A for i in dev['interfaces']):
                print('not a serial port: waiting for another', flush=True)
                while h.status()['present']:
                    time.sleep(0.5)
                continue
            con = Console(h, dev)
            con.open()
            print('serial port up', flush=True)
            # both ways at once, as a host's driver is: a packet out only when the device takes it
            # (never waiting on it -- the device may be busy sending, and waiting for us to take that)
            pending = b''
            while True:
                if len(pending) < 4096:
                    r, _, _ = select.select([master], [], [], 0)
                    if r:
                        try:
                            pending += os.read(master, 4096)
                        except BlockingIOError:
                            pass
                moved = False
                h.timeout = 0.005
                if pending:
                    try:
                        h.out_packet(con.ep_out, pending[:64])
                        pending = pending[64:]
                        moved = True
                    except Timeout:
                        pass
                try:
                    p = h.in_packet(con.ep_in, 64)
                except Timeout:
                    p = b''
                if p:
                    moved = True
                    if verbose:
                        print('<- %r' % p, flush=True)
                    os.write(master, p)
                if not moved:
                    time.sleep(0.002)
        except (ConnectionError, BrokenPipeError):
            print('the machine went: done', flush=True)
            return
        except (NoDevice, Stall, USBError) as e:
            h.timeout = full
            print('device gone (%s): waiting' % e.__class__.__name__, flush=True)
            time.sleep(0.2)


def parse_config(cfg):
    itfs, i = [], 0
    while i + 2 <= len(cfg) and cfg[i]:
        ln, ty = cfg[i], cfg[i + 1]
        d = cfg[i:i + ln]
        if ty == 4:
            itfs.append(dict(bInterfaceNumber=d[2], bAlternateSetting=d[3], bNumEndpoints=d[4],
                             bInterfaceClass=d[5], bInterfaceSubClass=d[6],
                             bInterfaceProtocol=d[7], endpoints=[]))
        elif ty == 5 and itfs:
            itfs[-1]['endpoints'].append(dict(bEndpointAddress=d[2], bmAttributes=d[3],
                                              wMaxPacketSize=struct.unpack('<H', d[4:6])[0]))
        i += ln
    return itfs


class MassStorage:
    """USB mass storage, Bulk-Only Transport, SCSI transparent command set."""

    def __init__(self, host, dev, lun=0):
        self.h = host
        self.lun = lun
        self.tag = 1
        itf = next(i for i in dev['interfaces']
                   if i['bInterfaceClass'] == 8 and i['bInterfaceProtocol'] == 0x50)
        self.itf = itf['bInterfaceNumber']
        self.ep_in = next(e['bEndpointAddress'] for e in itf['endpoints']
                          if e['bEndpointAddress'] & 0x80 and e['bmAttributes'] == 2) & 15
        self.ep_out = next(e['bEndpointAddress'] for e in itf['endpoints']
                           if not e['bEndpointAddress'] & 0x80 and e['bmAttributes'] == 2)
        self.block = 512

    def get_max_lun(self):
        try:
            return self.h.control_in(0xa1, 0xfe, 0, self.itf, 1)[0]
        except Stall:
            return 0

    def reset_recovery(self):
        self.h.control_out(0x21, 0xff, 0, self.itf)          # Bulk-Only Mass Storage Reset
        self.h.clear_halt(0x80 | self.ep_in)
        self.h.clear_halt(self.ep_out)

    def scsi(self, cdb, data_in=0, data_out=None):
        """One command: CBW, data stage, CSW.  Returns (data, csw_status, residue)."""
        cdb = bytes(cdb)
        n = len(data_out) if data_out is not None else data_in
        flags = 0x80 if data_out is None and data_in else 0
        tag = self.tag
        self.tag += 1
        cbw = struct.pack('<4sIIBBB', b'USBC', tag, n, flags, self.lun, len(cdb)) + \
            cdb.ljust(16, b'\0')
        self.h.bulk_out(self.ep_out, cbw)
        data = b''
        try:
            if data_out is not None and n:
                self.h.bulk_out(self.ep_out, data_out)
            elif n:
                data = self.h.bulk_in(self.ep_in, n)
        except Stall:
            self.h.clear_halt((0x80 | self.ep_in) if flags else self.ep_out)
        try:
            csw = self.h.bulk_in(self.ep_in, 13)
        except Stall:
            self.h.clear_halt(0x80 | self.ep_in)
            csw = self.h.bulk_in(self.ep_in, 13)
        sig, ctag, residue, status = struct.unpack('<4sIIB', csw)
        if sig != b'USBS' or ctag != tag:
            raise USBError('bad CSW %r' % csw)
        return data, status, residue

    def request_sense(self):
        d, st, _ = self.scsi(bytes([0x03, 0, 0, 0, 18, 0]), data_in=18)
        return dict(key=d[2] & 15, asc=d[12], ascq=d[13]) if len(d) >= 14 else {}

    def inquiry(self):
        d, st, _ = self.scsi(bytes([0x12, 0, 0, 0, 36, 0]), data_in=36)
        return dict(type=d[0] & 31, removable=bool(d[1] & 0x80), vendor=d[8:16].decode().strip(),
                    product=d[16:32].decode().strip(), revision=d[32:36].decode().strip(),
                    status=st)

    def test_unit_ready(self):
        _, st, _ = self.scsi(bytes(6))
        return st

    def read_capacity(self):
        d, st, _ = self.scsi(bytes([0x25] + [0] * 9), data_in=8)
        if st:
            raise USBError('READ CAPACITY failed: %r' % self.request_sense())
        last, block = struct.unpack('>II', d)
        self.block = block
        return last + 1, block

    def read10(self, lba, count):
        d, st, _ = self.scsi(struct.pack('>BBIBHB', 0x28, 0, lba, 0, count, 0),
                             data_in=count * self.block)
        if st:
            raise USBError('READ(10) failed: %r' % self.request_sense())
        return d

    def write10(self, lba, data):
        count = len(data) // self.block
        _, st, _ = self.scsi(struct.pack('>BBIBHB', 0x2a, 0, lba, 0, count, 0), data_out=data)
        if st:
            raise USBError('WRITE(10) failed: %r' % self.request_sense())


def hexdump(b, n=64):
    out = []
    for i in range(0, min(len(b), n), 16):
        c = b[i:i + 16]
        out.append('  %04x  %-48s %s' % (i, ' '.join('%02x' % x for x in c),
                                        ''.join(chr(x) if 32 <= x < 127 else '.' for x in c)))
    return '\n'.join(out)


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    ap.add_argument('socket')
    ap.add_argument('--lba', type=int, default=100, help='sector for the write test')
    ap.add_argument('--count', type=int, default=4, help='sectors to read from 0')
    ap.add_argument('--no-write', action='store_true')
    ap.add_argument('--eval', default='(* 6 7)', help='a serial port: this sent, with a return')
    ap.add_argument('--expect', default='42', help='... and this awaited in what comes back')
    ap.add_argument('--timeout', type=float, default=60.0)
    ap.add_argument('--pty', metavar='LINK', help='carry the serial port to a pty named by LINK')
    ap.add_argument('-v', '--verbose', action='store_true')
    a = ap.parse_args()

    h = UDCHost(a.socket, timeout=a.timeout, verbose=a.verbose)
    if a.pty:
        pty_pump(h, a.pty, a.verbose)
    print('waiting for the device...')
    print('bus:', h.wait_present())
    h.reset()
    dev = h.enumerate()
    print('device: %04x:%04x usb %x.%02x ep0 %d, "%s" "%s" serial %s' % (
        dev['idVendor'], dev['idProduct'], dev['bcdUSB'] >> 8, dev['bcdUSB'] & 0xff,
        dev['bMaxPacketSize0'], dev.get('manufacturer'), dev.get('product'), dev.get('serial')))
    for itf in dev['interfaces']:
        print('  interface %d: class %02x/%02x/%02x, endpoints %s' % (
            itf['bInterfaceNumber'], itf['bInterfaceClass'], itf['bInterfaceSubClass'],
            itf['bInterfaceProtocol'],
            ', '.join('%02x (%s, %d)' % (e['bEndpointAddress'],
                                          ['ctrl', 'iso', 'bulk', 'int'][e['bmAttributes'] & 3],
                                          e['wMaxPacketSize']) for e in itf['endpoints'])))
    print('configured: %d, bus %r' % (dev['configuration'], h.status()))
    print('GET_STATUS(device) = %04x, GET_CONFIGURATION = %d' % (
        h.get_status(), h.control_in(0x80, 8, 0, 0, 1)[0]))

    if any(i['bInterfaceClass'] == 0x0A for i in dev['interfaces']):
        con = Console(h, dev)
        print('line coding:', con.open())
        con.write(a.eval.encode() + b'\r')
        out = con.read_until(a.expect.encode(), timeout=a.timeout)
        print('console: %r' % out.decode('latin-1'))
        print('eval:', 'MATCH' if a.expect.encode() in out else 'NO ANSWER')
        sys.exit(0 if a.expect.encode() in out else 1)
    if not any(i['bInterfaceClass'] == 8 for i in dev['interfaces']):
        print('neither mass storage nor a serial port')
        return
    ms = MassStorage(h, dev)
    print('max LUN:', ms.get_max_lun())
    print('INQUIRY:', ms.inquiry())
    for i in range(5):
        st = ms.test_unit_ready()
        print('TEST UNIT READY: status %d' % st, '' if st == 0 else ms.request_sense())
        if st == 0:
            break
    blocks, size = ms.read_capacity()
    print('READ CAPACITY: %d blocks of %d bytes (%d KiB)' % (blocks, size, blocks * size // 1024))
    t = time.time()
    d = ms.read10(0, a.count)
    dt = time.time() - t
    print('READ(10) lba 0, %d blocks: %d bytes in %.2f s' % (a.count, len(d), dt))
    for i in range(a.count):
        print(hexdump(d[i * size:(i + 1) * size], 32))
    if not a.no_write:
        pat = bytearray(size)
        msg = b'written over USB by udc-host.py at %s\n' % time.strftime('%H:%M:%S').encode()
        pat[:len(msg)] = msg
        for i in range(len(msg), size):
            pat[i] = i & 0xff
        print('WRITE(10) lba %d' % a.lba)
        ms.write10(a.lba, bytes(pat))
        back = ms.read10(a.lba, 1)
        print('read back:', 'MATCH' if back == bytes(pat) else 'MISMATCH')
        print(hexdump(back, 48))
        if back != bytes(pat):
            sys.exit(1)
    print('done')


if __name__ == '__main__':
    main()
