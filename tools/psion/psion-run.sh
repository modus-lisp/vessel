#!/bin/bash
# psion-run.sh ROM FORMS OUT [SECONDS] -- boot a modus quickload ROM (psion-rom.lisp) on MAME's
# psion5mxp (Psion Series 5mx PRO, 32 MB) and feed FORMS to its REPL, one line a prompt.
#   OUT.console   the serial console (UART1, read by Lua taps: MAME does not emulate the UART)
#   OUT.stamps    each console line with its emulated time
#   OUT-snap/     a screenshot each time the console prints a line starting "clock:"
# Env: PSION_LINGER  emulated seconds to stay up after the last form (screenshots every 5)
#      PSION_TYPE    a file of lines typed on the 5mx's keyboard after the forms (psion-console.lua)
#      PSION_FRAMES  a screenshot every so many emulated seconds after the forms (0.1: 10 fps)
#      PSION_MAME  a MAME (0.289+, Lua taps) with the psion drivers, e.g. built with
#                  make SUBTARGET=psion SOURCES=src/mame/psion/psion5mx.cpp USE_QTDEBUG=0
#      PSION_ROMS  a rompath holding psion5mxp/s5mx_blge_v109.bin (any 128 KB file: quickload
#                  replaces what boots, so a placeholder serves; MAME warns about its checksum)
#      PSION_WATCH psion-pcwatch.lua / psion-faultwatch.lua instead of the plain console
# The Lua script must load once: MAME runs -autoboot_script twice (psion-console.lua guards).
set -u
ROM=$1 FORMS=$2 OUT=$3 SECS=${4:-3000}
HERE=$(cd "$(dirname "$0")" && pwd)
: "${PSION_MAME:?set PSION_MAME to a MAME binary with the psion drivers}"
: "${PSION_ROMS:?set PSION_ROMS to a rompath with psion5mxp/}"
mkdir -p "$OUT-snap"
# nvram: none read or written (MAME would save the 5mx's RAM in the working directory and restore it
# into the next boot); cfg likewise kept out of the working directory
rm -rf "$OUT-nvram" "$OUT-cfg"
export PSION_TOOLS=$HERE PSION_OUT=$OUT.console PSION_STAMPS=$OUT.stamps PSION_FORMS=$FORMS
export PSION_PCLOG=$OUT.pc PSION_FAULTLOG=$OUT.fault
exec "$PSION_MAME" psion5mxp -rompath "$PSION_ROMS" -quik "$ROM" \
  -autoboot_script "$HERE/${PSION_WATCH:-psion-console.lua}" -snapshot_directory "$OUT-snap" \
  -nvram_directory "$OUT-nvram" -nonvram_save -cfg_directory "$OUT-cfg" \
  -video none -sound none -seconds_to_run "$SECS" -nothrottle -skip_gameinfo
