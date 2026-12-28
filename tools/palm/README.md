# Modus on a Palm

A Palm OS handheld that starts Modus from its SD card: a desk with memos, sketches, a calculator and a
Lisp prompt, USB and Bluetooth, and a Nostr signer (NIP-46). Palm OS stays in ROM and is a reset away.

| model | code | state |
|---|---|---|
| Tungsten\|E2 | `Zir4` | works |

The launcher asks Palm OS for the model's code and starts only on the models in `*PALM-PRC-TESTED*`
(modus `boot/boot-arm32-palm-prc.lisp`). On any other it shows the code and leaves everything alone.

## Build

In a `kiln sync` workspace, with sbcl, python3 and qemu-system-arm:

    vessel/tools/palm/build-signer.sh OUT       # OUT/MODUS.BIN, OUT/tap/MODUS.PRC, OUT/autostart/MODUS.PRC
    vessel/tools/palm/palm-dist.sh ...          # the zip for other people; dist/README.txt is their manual

`build-desk.sh` builds the desk alone, `palm-prc.lisp` the launchers alone (seconds).

## Test, without a Palm

- QEMU: `qemu-palmte2.patch` on QEMU 6.2.50 adds the machine `palmte2`, with the USB device port, the pen,
  and a card that can be slow or silent. Set `PALM_QEMU` to it. Build it with `--target-list=arm-softmmu`.
- `prc-test.py OUT/autostart/MODUS.PRC`: the launcher's 68k part, against a made-up Palm OS (needs the
  python module unicorn): resets, taps, other models.
- `loader-test.py OUT/autostart/harness`: the second stage against FAT16 and FAT32 cards, with files
  missing, DOWN held, slow cards.
- `desk-run.py`: the whole thing; presses, types, takes pictures. `bt-radio.py` is its Bluetooth
  neighbourhood (a phone, an access point), `udc-host.py` its USB host.
- `signer-test.sh`: the Signer end to end, with a relay and a client: pairing, and two signatures that verify.
  `NAP=1` puts the Palm to sleep first, `DARK=1` lets its screen turn itself off, `DIAL=1` opens the Signer offline.
- `apps-test.sh IMAGE LOADER OUT`: every application opened, a picture of each, no error signalled.
- `sleep-test.sh IMAGE LOADER OUT`: asleep and awake again by the power button, an application button and
  the clock's alarm, with the pen, the card and the clock right after.  `PALM_ROM=FILE` has a dump of a
  Palm's own ROM do the waking; `PALM_SLEEP_CLEAR=1` is the case where the ROM has cleared our memory.
- `signer/*-test.lisp`: the Signer's parts under SBCL.

## Install on a Palm that already runs Modus

`pi/cardput.sh IMAGE SHA256` on a Linux machine the Palm is plugged into, while its USB screen is open:
the old image stays as `MODUS.OLD`, which DOWN held at the start brings back. `pi/cardapp.sh` puts a
Palm OS program on the card. Both write only to a disk that says it is a Modus Palm.
`palm-release.lisp` signs a release that the Signer offers and takes from a Blossom server.

## Another model

1. Its code is what the launcher shows on it; add it to `*PALM-PRC-MODELS*` if it is not there.
2. `MODUS_PALM_TRY=CODE sbcl --script vessel/tools/palm/palm-prc.lisp OUT` makes "ModusTest", which runs on
   that model alone, only by a tap, and can be installed beside the real one. `palm-dist.sh` refuses it.
3. What is the E2's own today: the PXA255 check and the takeover (`boot-arm32-palm-prc.lisp`), the card and
   LCD in the second stage (`boot-arm32-palm-loader.lisp`), the board `palmte2` (`boot-arm32-cl.lisp`), and
   the pen, buttons and radio's wiring (`kernel/palm/`). A PXA25x model differs mostly in the last two; a
   PXA27x (T|X, LifeDrive, Zire 72) has another USB port, card power and LCD setup; the older 68k models
   need a launcher and board of their own.
4. When it has run on the device: add the code to `*PALM-PRC-TESTED*`, and the table here.
