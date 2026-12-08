#!/bin/sh
# fetch.sh -- the Khronos OpenXR SDK pieces kiln-xr builds and ships with, into host/openxr/sdk (not kept in git):
#   sdk/include/openxr/*.h          the headers (xrsim, the Android launcher)
#   sdk/android/ABI/libopenxr_loader.so   the loader an Android app carries (a Quest's runtime is found through it)
#   sdk/windows/openxr_loader.dll   the loader a Windows app carries, beside modus.exe
# Release 1.1.65, checked against the hashes below.  Already there: nothing fetched.  Needs curl and python3.
set -eu
HERE=$(cd "$(dirname "$0")" && pwd)
V=1.1.65
OUT=$HERE/sdk
AAR=openxr_loader_for_android-$V.aar
AAR_URL=https://repo1.maven.org/maven2/org/khronos/openxr/openxr_loader_for_android/$V/$AAR
AAR_SHA=a298c326085b09181c85235fb04d37510939bd30938ed4322c093c09780e8643
WIN=openxr_loader_windows-$V.zip
WIN_URL=https://github.com/KhronosGroup/OpenXR-SDK-Source/releases/download/release-$V/$WIN
WIN_SHA=859d7de35b7a968112db770b09ed8bddeed3cb16fd8ae070643a857676bea6fd
[ -f "$OUT/.done-$V" ] && exit 0
mkdir -p "$OUT/dl"
get() {   # get FILE URL SHA256
  if [ ! -f "$OUT/dl/$1" ] || ! echo "$3  $OUT/dl/$1" | sha256sum -c - >/dev/null 2>&1; then
    curl -fsSL -o "$OUT/dl/$1.part" "$2"
    echo "$3  $OUT/dl/$1.part" | sha256sum -c - >/dev/null || { echo "fetch.sh: $1 does not match its hash" >&2; exit 1; }
    mv "$OUT/dl/$1.part" "$OUT/dl/$1"
  fi
}
get "$AAR" "$AAR_URL" "$AAR_SHA"
get "$WIN" "$WIN_URL" "$WIN_SHA"
python3 - "$OUT" "$OUT/dl/$AAR" "$OUT/dl/$WIN" <<'PY'
import os, sys, zipfile
out, aar, win = sys.argv[1:]
def put(z, name, dest):
    os.makedirs(os.path.dirname(dest), exist_ok=True)
    with z.open(name) as src, open(dest, 'wb') as dst: dst.write(src.read())
z = zipfile.ZipFile(aar)
for n in z.namelist():
    if n.startswith('prefab/modules/headers/include/openxr/') and n.endswith('.h'):
        put(z, n, os.path.join(out, 'include/openxr', os.path.basename(n)))
    elif n.startswith('jni/') and n.endswith('/libopenxr_loader.so'):
        put(z, n, os.path.join(out, 'android', n.split('/')[1], 'libopenxr_loader.so'))
    elif n == 'META-INF/LICENSE':
        put(z, n, os.path.join(out, 'LICENSE'))
z = zipfile.ZipFile(win)
for n in z.namelist():
    if n.endswith('x64/bin/openxr_loader.dll'):
        put(z, n, os.path.join(out, 'windows', 'openxr_loader.dll'))
PY
touch "$OUT/.done-$V"
echo "fetch.sh: OpenXR $V in $OUT"
