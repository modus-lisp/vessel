#!/usr/bin/env python3
# ble-peer.py TRANSPORT SERVICE CHARACTERISTIC [SECONDS] -- a stand-in Bluetooth LE peer for the storybook suite's
# ble checks (pick-test.sh starts it when the suite says "== ble up"): what another phone running the mesh is, both
# roles at once, on Bumble (pip install bumble) and an HCI transport the device's radio is on -- an emulator's
# virtual controller ("tcp-client:127.0.0.1:7300", Cuttlefish's netsim).  Not part of any app.
#
#   peripheral  offers SERVICE with CHARACTERISTIC (read, write, notify), advertised.  A central that subscribes is
#               notified "hello from a peripheral"; what it writes comes back to it as a notification, "echo:" first.
#   central     connects to whoever advertises SERVICE, subscribes, and writes "hello from a central"; what it is
#               notified of goes back as a write, "echo:" first.
#
# It prints what happens, and ends after SECONDS (120).
import asyncio, sys
from bumble.core import UUID, AdvertisingData
from bumble.device import Device, Peer
from bumble.gatt import Characteristic, CharacteristicValue, Service
from bumble.hci import Address
from bumble.transport import open_transport


def say(*a):
    print("ble-peer:", *a, flush=True)


async def main(transport, service, characteristic, seconds):
    su, cu = UUID(service), UUID(characteristic)
    async with await open_transport(transport) as (source, sink):
        device = Device.with_hci("modus-peer", Address("F0:F1:F2:F3:F4:F5"), source, sink)
        tasks = set()

        def soon(coro):
            t = asyncio.ensure_future(coro); tasks.add(t); t.add_done_callback(tasks.discard)
            t.add_done_callback(lambda t: t.cancelled() or not t.exception() or say("failed:", repr(t.exception())))

        # ---- the peripheral
        def on_write(connection, value):
            say("written", bytes(value))
            soon(device.notify_subscriber(connection, char, b"echo:" + bytes(value)))

        char = Characteristic(cu, Characteristic.Properties.READ | Characteristic.Properties.WRITE
                              | Characteristic.Properties.WRITE_WITHOUT_RESPONSE | Characteristic.Properties.NOTIFY,
                              Characteristic.READABLE | Characteristic.WRITEABLE,
                              CharacteristicValue(read=lambda connection: b"", write=on_write))

        def on_subscription(connection, notify, indicate):
            say("subscribed" if notify else "unsubscribed", connection.peer_address)
            if notify:
                soon(device.notify_subscriber(connection, char, b"hello from a peripheral"))

        char.on("subscription", on_subscription)
        device.add_service(Service(su, [char]))
        device.advertising_data = bytes(AdvertisingData([
            (AdvertisingData.FLAGS, bytes([0x06])),
            (AdvertisingData.COMPLETE_LIST_OF_128_BIT_SERVICE_CLASS_UUIDS, su.to_bytes(force_128=True))]))
        await device.power_on()
        await device.start_advertising(auto_restart=True)
        say("advertising", service)

        # ---- the central
        found = asyncio.get_running_loop().create_future()

        def on_advertisement(ad):
            uuids = ad.data.get(AdvertisingData.COMPLETE_LIST_OF_128_BIT_SERVICE_CLASS_UUIDS) or []
            if su in uuids and not found.done():
                found.set_result(ad.address)

        device.on("advertisement", on_advertisement)
        await device.start_scanning(filter_duplicates=True)

        async def central():
            address = await found
            await device.stop_scanning()
            say("found", address)
            connection = await device.connect(address)
            peer = Peer(connection)
            await peer.request_mtu(247)
            await peer.discover_services([su])
            s = peer.get_services_by_uuid(su)[0]
            await s.discover_characteristics([cu])
            c = s.get_characteristics_by_uuid(cu)[0]
            await c.discover_descriptors()

            def on_value(value):
                say("notified", bytes(value))
                if not bytes(value).startswith(b"echo:"):
                    soon(c.write_value(b"echo:" + bytes(value), with_response=True))

            await c.subscribe(on_value)
            say("subscribed to", address)
            await c.write_value(b"hello from a central", with_response=True)

        soon(central())
        await asyncio.sleep(seconds)
        say("done")


if __name__ == "__main__":
    asyncio.run(main(sys.argv[1], sys.argv[2], sys.argv[3], float(sys.argv[4]) if len(sys.argv) > 4 else 120))
