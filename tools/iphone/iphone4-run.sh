#!/bin/bash
# iphone4-run.sh QEMU IMAGE [SECONDS] -- boot a bare arm32 iPhone 4 image (MODUS_ARM32_BOARD=iphone4)
# on qemu-ios's iPhone4 machine (qemu-ios-bare.patch: hw/arm/iphone4.c, the Apple A4 after
# openiBoot's plat-a4).  -kernel loads IMAGE raw at RAM + #x10000 and enters it there, MMU off --
# where a limera1n DFU payload hands over once DRAM is up.  UART0 on stdio.
Q=${1:?usage: iphone4-run.sh QEMU IMAGE [SECONDS]}; IMG=${2:?}
exec timeout ${3:-600} "$Q" -M iPhone4 -kernel "$IMG" -display none -serial stdio -monitor none
