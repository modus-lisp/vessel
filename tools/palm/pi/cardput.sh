#!/bin/sh
# cardput.sh IMAGE SHA256 [WAIT-S]: put IMAGE on the PALM's card as MODUS.BIN, the old one kept as MODUS.OLD.
# Takes only a disk whose USB vendor is "Modus" (never a fixed /dev/sdX: the Pi has a card reader too), and
# only a volume that already holds MODUS.BIN. The old file is replaced only after the new one reads back right.
SRC=$1; WANT=$2; end=$(( $(date +%s) + ${3:-600} )); M=$HOME/palm/mnt-palm
say() { echo "== $(date +%T) $*"; }
h() { sha256sum < "$1" | cut -d' ' -f1; }
[ "$(h "$SRC")" = "$WANT" ] || { say "source image has the wrong hash"; exit 1; }
find_dev() { for v in /sys/block/sd*/device/vendor; do [ -e "$v" ] || continue
  case "$(cat "$v")" in Modus*) d=${v#/sys/block/}; echo "${d%%/*}"; return;; esac; done; }
d=
while [ "$(date +%s)" -lt $end ]; do d=$(find_dev); [ -n "$d" ] && break; sleep 0.1; done
[ -n "$d" ] || { say "no Palm disk"; exit 1; }
echo 8 | sudo -n tee /sys/block/$d/queue/max_sectors_kb >/dev/null
say "Palm disk is $d, max_sectors_kb $(cat /sys/block/$d/queue/max_sectors_kb)"
p=/dev/${d}1; n=0
until [ -e "$p" ] || [ $n -ge 40 ]; do sleep 0.5; n=$((n+1)); done
[ -e "$p" ] || { say "no partition"; exit 1; }
sleep 3
findmnt -n "$p" >/dev/null && udisksctl unmount -b "$p"
mkdir -p "$M"; sudo -n mount -o uid=$(id -u) "$p" "$M" || { say "mount failed"; exit 1; }
done_() { cd /; sync; sudo -n umount "$M" && say unmounted; sudo -n eject "/dev/$d" && say ejected; exit "$1"; }
ls -la "$M"; df -k "$M" | tail -1
[ -f "$M/MODUS.BIN" ] || { say "no MODUS.BIN here: not the Palm's card"; done_ 1; }
need=$(( $(stat -c %s "$SRC") / 1024 + 1024 )); free=$(df -k --output=avail "$M" | tail -1)
if [ "$free" -lt "$need" ]; then say "only $free KB free, need $need"; done_ 1; fi
say "copying"; cp "$SRC" "$M/MODUS.NEW" && sync || { say "copy failed"; rm -f "$M/MODUS.NEW"; done_ 1; }
sudo -n umount "$M"; sudo -n blockdev --flushbufs "/dev/$d"; sudo -n mount -o uid=$(id -u) "$p" "$M" || { say "remount failed"; exit 1; }
say "reading it back"
[ "$(h "$M/MODUS.NEW")" = "$WANT" ] || { say "copy differs; not installed"; rm -f "$M/MODUS.NEW"; done_ 1; }
rm -f "$M/MODUS.OLD"; mv "$M/MODUS.BIN" "$M/MODUS.OLD" && mv "$M/MODUS.NEW" "$M/MODUS.BIN" && sync && say "INSTALLED"
ls -la "$M"; done_ 0
