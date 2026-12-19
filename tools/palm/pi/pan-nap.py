#!/usr/bin/env python3
"""pan-nap.py: this Linux box as a Bluetooth PAN access point (NAP) for the Palm.

  sudo python3 pan-nap.py [--pin 0000] [--net 10.77.0] [--nat IFACE]
                          [--allow BD_ADDR ...] [--port TCP ...]

A bridge pan0 at NET.1/24, dnsmasq handing out NET.10-NET.50 on it, BlueZ's NetworkServer1
registered as "nap" on pan0 (each BNEP link becomes a port of the bridge), and a pairing agent
that answers legacy PIN requests with PIN (the Palm's BCM2035 is Bluetooth 1.2: no SSP) and
authorises every service -- of the --allow devices only, if any is named: a PIN of 0000 keeps
nobody out.  A device on pan0 gets an address, ping and this box's --port TCP ports (Caddy's,
relays.Caddyfile), and nothing else: no other service here, none of this box's multicast, no IPv6.
With --nat IFACE it also gets DNS here and its own connections out through IFACE (wss:// relays
reached directly; IFACE's own network too), and still none of this box's other services.
Ctrl-C undoes it all.  Needs python3-dbus, python3-gi, dnsmasq(-base), iproute2."""
import argparse, os, signal, subprocess, sys
import dbus, dbus.service, dbus.mainloop.glib
from gi.repository import GLib

BUS = "org.bluez"
AGENT_PATH = "/modus/pan/agent"


def sh(*a, check=True):
    print("+", " ".join(a))
    return subprocess.run(a, check=check)


class Rejected(dbus.DBusException):
    _dbus_error_name = "org.bluez.Error.Rejected"


class Agent(dbus.service.Object):
    def __init__(self, bus, pin, allow):
        super().__init__(bus, AGENT_PATH)
        self.pin, self.allow = pin, [x.upper().replace(":", "_") for x in allow]

    def check(self, what, dev):
        ok = not self.allow or any(str(dev).upper().endswith("DEV_" + x) for x in self.allow)
        print(what, dev, "" if ok else "REFUSED", flush=True)
        if not ok:
            raise Rejected("not one of --allow")

    @dbus.service.method("org.bluez.Agent1", in_signature="", out_signature="")
    def Release(self): pass

    @dbus.service.method("org.bluez.Agent1", in_signature="os", out_signature="")
    def AuthorizeService(self, dev, uuid): self.check("authorise " + uuid, dev)

    @dbus.service.method("org.bluez.Agent1", in_signature="o", out_signature="s")
    def RequestPinCode(self, dev):
        self.check("PIN for", dev); return self.pin

    @dbus.service.method("org.bluez.Agent1", in_signature="o", out_signature="u")
    def RequestPasskey(self, dev):
        self.check("passkey for", dev); return dbus.UInt32(int(self.pin))

    @dbus.service.method("org.bluez.Agent1", in_signature="ouq", out_signature="")
    def DisplayPasskey(self, dev, passkey, entered): pass

    @dbus.service.method("org.bluez.Agent1", in_signature="os", out_signature="")
    def DisplayPinCode(self, dev, pin): pass

    @dbus.service.method("org.bluez.Agent1", in_signature="ou", out_signature="")
    def RequestConfirmation(self, dev, passkey): self.check("confirm", dev)

    @dbus.service.method("org.bluez.Agent1", in_signature="o", out_signature="")
    def RequestAuthorization(self, dev): self.check("authorise pairing", dev)

    @dbus.service.method("org.bluez.Agent1", in_signature="", out_signature="")
    def Cancel(self): pass


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--pin", default="0000")
    ap.add_argument("--net", default="10.77.0")
    ap.add_argument("--nat", default=None, help="share this interface's connection")
    ap.add_argument("--adapter", default="hci0")
    ap.add_argument("--allow", action="append", default=[], metavar="BD_ADDR", help="only this device (repeatable)")
    ap.add_argument("--port", action="append", default=[], type=int, help="a TCP port here the network may use")
    a = ap.parse_args()
    if os.geteuid() != 0:
        sys.exit("run as root (sudo)")

    sh("ip", "link", "add", "pan0", "type", "bridge", check=False)
    sh("ip", "link", "set", "pan0", "type", "bridge", "stp_state", "0", "forward_delay", "0", check=False)
    sh("ip", "addr", "replace", f"{a.net}.1/24", "dev", "pan0")
    sh("ip", "link", "set", "pan0", "up")
    dargs = ["dnsmasq", "--no-daemon", "--interface=pan0", "--bind-interfaces", "--except-interface=lo",
             f"--dhcp-range={a.net}.10,{a.net}.50,255.255.255.0,12h",
             f"--dhcp-option=option:router,{a.net}.1", "--dhcp-leasefile=/tmp/pan-nap.leases"]
    # DNS only when there is somewhere to forward it
    dargs += [f"--dhcp-option=option:dns-server,{a.net}.1"] if a.nat else ["--port=0"]
    dns = subprocess.Popen(dargs)
    undo = []
    if a.nat:
        sh("sysctl", "-q", "net.ipv4.ip_forward=1")
        nat = ["POSTROUTING", "-s", f"{a.net}.0/24", "-o", a.nat, "-j", "MASQUERADE"]
        sh("iptables", "-t", "nat", "-A", *nat)
        undo.append(["iptables", "-t", "nat", "-D", *nat])
    # the last rule first: each is put before the one above it
    rules = [["INPUT", "-j", "DROP"], ["INPUT", "-p", "icmp", "-j", "ACCEPT"],
             ["INPUT", "-p", "udp", "--dport", "67", "-j", "ACCEPT"],
             ["FORWARD", "-j", "DROP"]]
    if a.nat:                   # the Palm's own connections out through IFACE, and DNS here
        rules += [["FORWARD", "-o", a.nat, "-j", "ACCEPT"],
                  ["INPUT", "-p", "udp", "--dport", "53", "-j", "ACCEPT"],
                  ["INPUT", "-p", "tcp", "--dport", "53", "-j", "ACCEPT"]]
    # nor this box's multicast (its mDNS names): each wakes the Palm for nothing
    rules += [["OUTPUT", "-d", "224.0.0.0/4", "-j", "DROP"]]
    rules += [["INPUT", "-p", "tcp", "--dport", str(p), "-j", "ACCEPT"] for p in a.port]
    for chain, *rest in rules:
        way = "-o" if chain == "OUTPUT" else "-i"
        sh("iptables", "-I", chain, "1", way, "pan0", *rest)
        undo.append(["iptables", "-D", chain, way, "pan0", *rest])
    if a.nat:                   # and what answers them
        back = ["FORWARD", "-i", a.nat, "-o", "pan0", "-m", "conntrack", "--ctstate", "ESTABLISHED,RELATED",
                "-j", "ACCEPT"]
        sh("iptables", "-I", *back[:1], "1", *back[1:])
        undo.append(["iptables", "-D", *back])
    # and no IPv6 on it, which those rules do not cover
    sh("sysctl", "-q", "net.ipv6.conf.pan0.disable_ipv6=1", check=False)

    dbus.mainloop.glib.DBusGMainLoop(set_as_default=True)
    bus = dbus.SystemBus()
    path = f"/org/bluez/{a.adapter}"
    props = dbus.Interface(bus.get_object(BUS, path), "org.freedesktop.DBus.Properties")
    props.Set("org.bluez.Adapter1", "Powered", dbus.Boolean(True))
    props.Set("org.bluez.Adapter1", "Pairable", dbus.Boolean(True))
    props.Set("org.bluez.Adapter1", "PairableTimeout", dbus.UInt32(0))
    props.Set("org.bluez.Adapter1", "DiscoverableTimeout", dbus.UInt32(0))
    props.Set("org.bluez.Adapter1", "Discoverable", dbus.Boolean(True))
    agent = Agent(bus, a.pin, a.allow)
    am = dbus.Interface(bus.get_object(BUS, "/org/bluez"), "org.bluez.AgentManager1")
    am.RegisterAgent(AGENT_PATH, "KeyboardDisplay")
    am.RequestDefaultAgent(AGENT_PATH)
    ns = dbus.Interface(bus.get_object(BUS, path), "org.bluez.NetworkServer1")
    ns.Register("nap", "pan0")
    # BlueZ holds a known device's service authorisation until it has looked up the device's
    # services, and starts no lookup for one that connects to us with a stored key (after a
    # restart of bluetoothd, the Palm's every connection waited for ever).  A Connect starts the
    # lookup; that it then finds nothing to connect to is fine: a lookup that fails still ends.
    def changed(iface, ch, _inv, path=None):
        if iface != "org.bluez.Device1" or not ch.get("Connected"):
            return
        if agent.allow and not any(str(path).upper().endswith("DEV_" + x) for x in agent.allow):
            return
        dev = bus.get_object(BUS, path)
        if not dbus.Interface(dev, "org.freedesktop.DBus.Properties").Get("org.bluez.Device1", "ServicesResolved"):
            print("looking up the services of", path, flush=True)
            dbus.Interface(dev, "org.bluez.Device1").Connect(
                reply_handler=lambda: None, error_handler=lambda e: print("lookup:", e.get_dbus_name(), flush=True))
    bus.add_signal_receiver(changed, "PropertiesChanged", "org.freedesktop.DBus.Properties", BUS,
                            path_keyword="path")
    print(f"NAP up: {props.Get('org.bluez.Adapter1', 'Address')} "
          f"'{props.Get('org.bluez.Adapter1', 'Alias')}', pan0 {a.net}.1, PIN {a.pin}", flush=True)

    loop = GLib.MainLoop()

    def stop(*_):
        loop.quit()
    signal.signal(signal.SIGINT, stop)
    signal.signal(signal.SIGTERM, stop)
    try:
        loop.run()
    finally:
        for f in (lambda: ns.Unregister("nap"), lambda: am.UnregisterAgent(AGENT_PATH),
                  lambda: props.Set("org.bluez.Adapter1", "Discoverable", dbus.Boolean(False))):
            try: f()
            except Exception as e: print("cleanup:", e)
        dns.terminate()
        if a.nat:
            sh("iptables", "-t", "nat", "-D", "POSTROUTING", "-s", f"{a.net}.0/24", "-o", a.nat,
               "-j", "MASQUERADE", check=False)
        for u in undo:
            sh(*u, check=False)
        sh("ip", "link", "del", "pan0", check=False)


if __name__ == "__main__":
    main()
