#!/bin/sh
# build.sh -- xrsim.dll, the test headset's OpenXR runtime, beside xrsim.json.
#
#   host/xrsim/build.sh            needs zig (`pip install ziglang' gives `python3 -m ziglang') and the OpenXR
#                                  headers: OPENXR_INCLUDE (default: an `include' beside this file, or ./openxr-include)
#
# Then on Windows: set XR_RUNTIME_JSON=...\xrsim.json, and every OpenXR app there finds this runtime.
set -e
here=$(cd "$(dirname "$0")" && pwd)
inc=${OPENXR_INCLUDE:-$here/include}
[ -f "$inc/openxr/openxr.h" ] || { echo "build.sh: no OpenXR headers at $inc (OPENXR_INCLUDE)" >&2; exit 1; }
if command -v zig >/dev/null 2>&1; then zig="zig"; else zig="${PYTHON:-python3} -m ziglang"; fi
$zig cc -target x86_64-windows-gnu -shared -O2 -Wall -Wno-unused-function -I"$inc" "$here/xrsim.c" -o "$here/xrsim.dll" -ld3d11 -ldxgi -luuid
rm -f "$here/xrsim.lib" "$here/xrsim.pdb"
echo "build.sh: $here/xrsim.dll"
