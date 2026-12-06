#!/bin/bash
# iphone-run.sh QEMU ROM [SECONDS] -- boot a bare iPhone 3G ROM on devos50/qemu-ios's S5L8900 (branch
# ipod_touch_1g, the iPhone 3G's SoC) with qemu-ios-bare.patch applied (machine option bare=on).
#   ROM: sbcl --script tools/psion/psion-rom.lisp IMAGE ROM '#x08010000' - 0 '#x18000000'
#   IMAGE: MODUS_ARM32_BOARD=iphone3g MODUS_ARM32_RAM_MB=126 ... mvm/build-arm32-cl-repl.lisp
# SAVED CORE (boot 2.36e9 -> 25e6 instructions): modus scripts/arm32-core.py IMAGE IMAGEc --board iphone3g
#   --qemu QEMU --rom ROM --nor NOR, then the ROM of IMAGEc.
# qemu-ios needs slirp for USB Ethernet (configure --enable-slirp, libslirp-dev); the patch adds the
# OTG core's device-side DMA transfers and a built-in USB host bridging CDC-ECM to a QEMU NIC:
#   -nic user,model=usb-ecm,hostfwd=tcp::2222-:22   (a MODUS_NET_BUILD=1 MODUS_SSH_BUILD=1 image)
# The machine wants a 1 MB NOR image; a zeroed one is made beside the ROM.  UART0 on stdio.
Q=${1:?usage: iphone-run.sh QEMU ROM [SECONDS]}; ROM=${2:?}; NOR=${ROM%.*}.nor
[ -e "$NOR" ] || head -c 1048576 /dev/zero > "$NOR"
exec timeout ${3:-600} "$Q" -M iPod-Touch,bare=on,iboot="$ROM" \
  -drive if=pflash,format=raw,file="$NOR",readonly=on -display none -serial stdio -monitor none
