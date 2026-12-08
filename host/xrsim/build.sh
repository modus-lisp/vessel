#!/bin/sh
# build.sh -- the test headset's OpenXR runtime.
#
#   host/xrsim/build.sh            xrsim.dll, beside xrsim.json, for Direct3D 11 apps on Windows.  Needs zig
#                                  (`pip install ziglang' gives `python3 -m ziglang').
#   host/xrsim/build.sh android    libxrsim.so (arm64) for OpenGL ES apps on Android: vessel's launcher loads it in
#                                  place of the OpenXR loader when an APK carries it (build-apk.sh MODUS_ANDROID_XRSIM).
#                                  Needs NDK_SYSROOT and a CLANG that targets aarch64 (default: clang).
#
# The OpenXR headers: OPENXR_INCLUDE, default host/openxr/sdk/include (host/openxr/fetch.sh gets them).
# Then on Windows: set XR_RUNTIME_JSON=...\xrsim.json, and every OpenXR app there finds this runtime.
set -e
here=$(cd "$(dirname "$0")" && pwd)
inc=${OPENXR_INCLUDE:-$here/../openxr/sdk/include}
[ -f "$inc/openxr/openxr.h" ] || sh "$here/../openxr/fetch.sh" >&2
[ -f "$inc/openxr/openxr.h" ] || { echo "build.sh: no OpenXR headers at $inc (OPENXR_INCLUDE)" >&2; exit 1; }
if [ "$1" = android ]; then
  : "${NDK_SYSROOT:?build.sh: NDK_SYSROOT, the NDK's sysroot}"
  L=$NDK_SYSROOT/usr/lib/aarch64-linux-android/29
  ${CLANG:-clang} --target=aarch64-linux-android29 --sysroot="$NDK_SYSROOT" -fuse-ld=lld \
    -O2 -fPIC -shared -nostdlib -fvisibility=hidden -Wall -Wno-unused-function -DXRSIM_GLES -I"$inc" \
    -o "$here/libxrsim.so" "$L/crtbegin_so.o" "$here/xrsim.c" -L"$L" -lEGL -lGLESv3 -llog -lm -lc "$L/crtend_so.o" \
    -Wl,-soname,libxrsim.so -Wl,-z,max-page-size=16384
  echo "build.sh: $here/libxrsim.so"
  exit 0
fi
if command -v zig >/dev/null 2>&1; then zig="zig"; else zig="${PYTHON:-python3} -m ziglang"; fi
$zig cc -target x86_64-windows-gnu -shared -O2 -Wall -Wno-unused-function -I"$inc" "$here/xrsim.c" -o "$here/xrsim.dll" -ld3d11 -ldxgi -luuid
rm -f "$here/xrsim.lib" "$here/xrsim.pdb"
echo "build.sh: $here/xrsim.dll"
