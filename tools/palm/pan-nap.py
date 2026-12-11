#!/usr/bin/env python3
"""pan-nap.py: this Linux box as a Bluetooth PAN access point (NAP) for the Palm.

  sudo python3 pan-nap.py [--pin 0000] [--net 10.77.0] [--nat IFACE]

A bridge pan0 at NET.1/24, dnsmasq handing out NET.10-NET.50 on it, BlueZ's NetworkServer1
registered as "nap" on pan0 (each BNEP link becomes a port of the bridge), and a pairing agent
that answers legacy PIN requests with PIN (the Palm's BCM2035 is Bluetooth 1.2: no SSP) and
authorises every service.  With --nat IFACE the Palm reaches the world through IFACE.
Ctrl-C undoes it all.  Needs python3-dbus, python3-gi, dnsmasq(-base), iproute2."""
import argparse, os, signal, subprocess, sys
import dbus, dbus.service, dbus.mainloop.glib
from gi.repository import GLib

BUS = "org.bluez"
AGENT_PATH = "/modus/pan/agent"


def sh(*a, check=True):
    print("+", " ".join(a))
    return subprocess.run(a, check=check)


class Agent(dbus.service.Object):
    def __init__(self, bus, pin):
        super().__init__(bus, AGENT_PATH)
        self.pin = pin

    @dbus.service.method("org.bluez.Agent1", in_signature="", out_signature="")
    def Release(self): pass

    @dbus.service.method("org.bluez.Agent1", in_signature="os", out_signature="")
    def AuthorizeService(self, dev, uuid): print("authorise", dev, uuid)

    @dbus.service.method("org.bluez.Agent1", in_signature="o", out_signature="s")
    def RequestPinCode(self, dev):
        print("PIN for", dev); return self.pin

    @dbus.service.method("org.bluez.Agent1", in_signature="o", out_signature="u")
    def RequestPasskey(self, dev): return dbus.UInt32(int(self.pin))

    @dbus.service.method("org.bluez.Agent1", in_signature="ouq", out_signature="")
    def DisplayPasskey(self, dev, passkey, entered): pass

    @dbus.service.method("org.bluez.Agent1", in_signature="os", out_signature="")
    def DisplayPinCode(self, dev, pin): pass

    @dbus.service.method("org.bluez.Agent1", in_signature="ou", out_signature="")
    def RequestConfirmation(self, dev, passkey): print("confirm", dev, passkey)

    @dbus.service.method("org.bluez.Agent1", in_signature="o", out_signature="")
    def RequestAuthorization(self, dev): print("authorise pairing", dev)

    @dbus.service.method("org.bluez.Agent1", in_signature="", out_signature="")
    def Cancel(self): pass


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--pin", default="0000")
    ap.add_argument("--net", default="10.77.0")
    ap.add_argument("--nat", default=None, help="share this interface's connection")
    ap.add_argument("--adapter", default="hci0")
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
    if a.nat:
        sh("sysctl", "-q", "net.ipv4.ip_forward=1")
        sh("iptables", "-t", "nat", "-A", "POSTROUTING", "-s", f"{a.net}.0/24", "-o", a.nat, "-j", "MASQUERADE")

    dbus.mainloop.glib.DBusGMainLoop(set_as_default=True)
    bus = dbus.SystemBus()
    path = f"/org/bluez/{a.adapter}"
    props = dbus.Interface(bus.get_object(BUS, path), "org.freedesktop.DBus.Properties")
    props.Set("org.bluez.Adapter1", "Powered", dbus.Boolean(True))
    props.Set("org.bluez.Adapter1", "Pairable", dbus.Boolean(True))
    props.Set("org.bluez.Adapter1", "PairableTimeout", dbus.UInt32(0))
    props.Set("org.bluez.Adapter1", "DiscoverableTimeout", dbus.UInt32(0))
    props.Set("org.bluez.Adapter1", "Discoverable", dbus.Boolean(True))
    agent = Agent(bus, a.pin)
    am = dbus.Interface(bus.get_object(BUS, "/org/bluez"), "org.bluez.AgentManager1")
    am.RegisterAgent(AGENT_PATH, "KeyboardDisplay")
    am.RequestDefaultAgent(AGENT_PATH)
    ns = dbus.Interface(bus.get_object(BUS, path), "org.bluez.NetworkServer1")
    ns.Register("nap", "pan0")
    print(f"NAP up: {props.Get('org.bluez.Adapter1', 'Address')} "
          f"'{props.Get('org.bluez.Adapter1', 'Alias')}', pan0 {a.net}.1, PIN {a.pin}")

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
        sh("ip", "link", "del", "pan0", check=False)


if __name__ == "__main__":
    main()
