#!/bin/sh
# probe.sh -- KUAL's "Modus: probe the display": READ-ONLY facts the bare-metal e-ink driver needs,
# into probe-<time>.txt beside this script.  Writes nothing anywhere else; changes no setting.
#   system: kernel, I2C devices and drivers, regulators and voltages, the kernel log about the
#           display, power chip and waveform, candidate waveform files, partitions
#   registers: the EPDC, clocks and GPIOs as Lab126's kernel programmed them, via modus's
#           (kindle-probe) -- the framework is paused for it, as for the desk
cd "$(dirname "$0")" || exit 1
OUT=probe-$(date +%Y%m%d-%H%M%S).txt
{
  echo "== uname";       uname -a
  echo "== cpuinfo";     cat /proc/cpuinfo
  echo "== meminfo";     head -3 /proc/meminfo
  echo "== cmdline";     cat /proc/cmdline
  echo "== i2c devices"
  for d in /sys/bus/i2c/devices/*; do
    [ -e "$d/name" ] && echo "$(basename "$d") $(cat "$d/name") driver=$(basename "$(readlink "$d/driver" 2>/dev/null)" 2>/dev/null)"
  done
  echo "== regulators"
  for r in /sys/class/regulator/*; do
    echo "$(basename "$r") $(cat "$r/name" 2>/dev/null) uV=$(cat "$r/microvolts" 2>/dev/null) state=$(cat "$r/state" 2>/dev/null)"
  done
  echo "== platform devices (display, power, i2c)"
  ls /sys/bus/platform/devices/ | grep -i -E "epdc|eink|pmic|i2c|max7|fp99|tps6|sy76|lcd|fb"
  echo "== fb0";         for f in name modes virtual_size bits_per_pixel stride rotate; do echo "$f: $(cat /sys/class/graphics/fb0/$f 2>/dev/null)"; done
  echo "== /proc eink";  ls -la /proc/eink* /proc/*/eink* 2>/dev/null; for f in /proc/eink*/*; do [ -f "$f" ] && echo "$f: $(head -c 300 "$f" 2>/dev/null)"; done
  echo "== kernel log";  dmesg | grep -i -E "epdc|eink|waveform|wbf|pmic|max77|fp99|tps65|sy76|vcom|panel|papyrus|zforce|cyttsp|touch" | head -200
  echo "== waveform candidates"
  find / -xdev \( -iname "*wbf*" -o -iname "*waveform*" -o -iname "epdc*.fw" \) 2>/dev/null | head -50
  echo "== partitions";  cat /proc/partitions
  echo "== modules";     lsmod 2>/dev/null
} > "$OUT" 2>&1
lipc-set-prop com.lab126.powerd preventScreenSaver 1 2>/dev/null
killall -STOP cvm awesome 2>/dev/null
sleep 1
{ echo "== registers (modus kindle-probe)"; ./modus --dynamic-space-size 32 --eval '(modus-int::kindle-probe)' --quit; } >> "$OUT" 2>&1
killall -CONT awesome cvm 2>/dev/null
lipc-set-prop com.lab126.powerd preventScreenSaver 0 2>/dev/null
lipc-set-prop com.lab126.appmgrd start app://com.lab126.booklet.home 2>/dev/null
echo "probe written: $OUT"
