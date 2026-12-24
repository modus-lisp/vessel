#!/bin/sh
# cardapp.sh FILE SHA256: FILE into /PALM/Launcher on the Palm's card; only a disk whose USB vendor is
# "Modus" and a volume that holds MODUS.BIN.  Nothing else on the card is changed.
SRC=$1; WANT=$2; M=$HOME/palm/mnt-palm; end=$(( $(date +%s) + 25 )); d=
say() { echo "== $(date +%T) $*"; }
h() { sha256sum < "$1" | cut -d' ' -f1; }
[ "$(h "$SRC")" = "$WANT" ] || { say "wrong hash"; exit 1; }
while [ -z "$d" ] && [ $(date +%s) -lt $end ]; do
  for v in /sys/block/sd*/device/vendor; do [ -e "$v" ] || continue
    case "$(cat "$v")" in Modus*) x=${v#/sys/block/}; d=${x%%/*};; esac; done; sleep 0.2; done
[ -n "$d" ] || { say "no Palm disk"; exit 1; }
echo 8 | sudo -n tee /sys/block/$d/queue/max_sectors_kb >/dev/null; p=/dev/${d}1; say "disk $d"
n=0; until [ -e "$p" ] || [ $n -ge 20 ]; do sleep 0.5; n=$((n+1)); done; sleep 2
findmnt -n "$p" >/dev/null && udisksctl unmount -b "$p"
mkdir -p "$M"; sudo -n mount -o uid=$(id -u) "$p" "$M" || { say "mount failed"; exit 1; }
fin() { cd /; sync; sudo -n umount "$M" && say unmounted; sudo -n eject "/dev/$d" && say ejected; exit "$1"; }
[ -f "$M/MODUS.BIN" ] || { say "not the Palm's card"; fin 1; }
ls -la "$M"; find "$M" -maxdepth 3 -ipath "*palm*" | head -20
L=$(find "$M" -maxdepth 2 -iname launcher -type d | head -1); [ -n "$L" ] || { L=$M/PALM/Launcher; mkdir -p "$L"; }
f=$L/$(basename "$SRC"); [ -e "$f" ] && say "replacing my earlier copy"
cp "$SRC" "$f" && sync; sudo -n umount "$M"; sudo -n blockdev --flushbufs "/dev/$d"; sudo -n mount -o uid=$(id -u) "$p" "$M" || exit 1
[ "$(h "$f")" = "$WANT" ] && say "WRITTEN $f" || say "copy differs"
fin 0
