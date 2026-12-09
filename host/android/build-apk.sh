#!/bin/sh
# build-apk.sh IMAGE.elf OUT.apk [SCRIPT.lisp]
#
# Wrap an aarch64 hosted-Linux modus image (mvm/build-aarch64-cli.lisp) in an
# Android app: a NativeActivity whose launcher (modus-launcher.c) runs the image
# as a child process and gives it a screen and touch (see that file for the
# protocol).  SCRIPT (default android/draw.lisp) is embedded and run with
# --script.  Debug-signed with a key kept in $MODUS_ANDROID_KEYSTORE.
#
# MODUS_ANDROID_ABI=x86_64 wraps an x86-64 hosted-Linux image instead (the
# emulator's ABI; mvm/build-generic-cli.lisp), arm64-v8a by default.
#
# MODUS_ANDROID_ASSETS=DIR packs DIR's files as assets, which the app extracts
# into its data dir on the first start of each build.  A modus.args there (one
# argument per line, "@NAME" for NAME in the data dir) replaces --script SCRIPT,
# e.g. "--core / @kiln.core / --eval / (kiln-android-main)" (kiln android).
#
# MODUS_ANDROID_VR=1 makes a VR app (a Quest's, or any Android headset's): the launcher's OpenXR (modus-xr.c, GPU
# subs 40-48 -- vessel's kiln-xr), the Khronos loader in the APK, and the manifest's VR entries (the immersive
# category, the runtime broker, landscape).  Its headers and loader come from host/openxr/fetch.sh (run here).
# MODUS_ANDROID_XRSIM=FILE also packs FILE (host/xrsim's libxrsim.so for this ABI) as the runtime: a headset with
# no hardware, for tests; its settings an asset xrsim.env (XRSIM_SCRIPT=@file: the data dir's file).
#
# Needs, all from Google's SDK repository, x86-64 Linux only:
#   ANDROID_BUILD_TOOLS  a build-tools dir (aapt2, zipalign, apksigner)
#   ANDROID_JAR          platforms/android-NN/android.jar (NN >= 30)
#   NDK_SYSROOT          the NDK's toolchains/llvm/prebuilt/linux-x86_64/sysroot
#   CLANG                any clang that targets the ABI (default: clang)
# Only the sysroot is needed from the NDK; a system clang and lld link against
# it.  Install with: adb install -r OUT.apk
set -eu
IMAGE=$1; OUT=$2
HERE=$(cd "$(dirname "$0")" && pwd)
SCRIPT=${3:-$HERE/draw.lisp}
: "${ANDROID_BUILD_TOOLS:?}" "${ANDROID_JAR:?}" "${NDK_SYSROOT:?}"
CLANG=${CLANG:-clang}
API=30
ABI=${MODUS_ANDROID_ABI:-arm64-v8a}
case $ABI in
  # -mno-outline-atomics: clang otherwise calls __aarch64_ldadd8_relax and the like, compiler-rt helpers this
  # -nostdlib link does not have -- dlopen then fails on the device (a Quest 2 did); inline LL/SC needs nothing
  arm64-v8a) TRIPLE=aarch64-linux-android; ARCHFLAGS=-mno-outline-atomics ;;
  x86_64)    TRIPLE=x86_64-linux-android; ARCHFLAGS= ;;
  *) echo "build-apk.sh: no ABI $ABI (arm64-v8a, x86_64)" >&2; exit 1 ;;
esac
KS=${MODUS_ANDROID_KEYSTORE:-$HOME/.android/modus-debug.keystore}
W=$(mktemp -d); trap 'rm -rf "$W"' EXIT

# The script, embedded in the launcher.
python3 - "$SCRIPT" "$W/modus-script.h" <<'PY'
import sys, os
data = open(sys.argv[1], 'rb').read()
name = os.path.basename(sys.argv[1])
with open(sys.argv[2], 'w') as h:
    h.write('#define MODUS_SCRIPT_NAME "%s"\nstatic const unsigned char modus_script[] = {\n' % name)
    for i in range(0, len(data), 16):
        h.write(''.join('%d,' % b for b in data[i:i+16]) + '\n')
    h.write('};\nstatic const unsigned long modus_script_len = %d;\n' % len(data))
PY
# The JNI bridge's one Java class, as a dex (handler-dex.py says what is in it).
python3 "$HERE/handler-dex.py" > "$W/modus-handler-dex.h"

# The launcher: link by hand against the NDK sysroot (crt objects, libc,
# libandroid, liblog), so no NDK clang or compiler-rt is needed.
L=$NDK_SYSROOT/usr/lib/$TRIPLE/$API
mkdir -p "$W/apk/lib/$ABI"
XRFLAGS=
MANIFEST=$HERE/AndroidManifest.xml
if [ "${MODUS_ANDROID_VR:-0}" = 1 ]; then
  sh "$HERE/../openxr/fetch.sh"
  XRFLAGS="-DMODUS_XR -I$HERE/../openxr/sdk/include"
  cp "$HERE/../openxr/sdk/android/$ABI/libopenxr_loader.so" "$W/apk/lib/$ABI/"
  [ -n "${MODUS_ANDROID_XRSIM:-}" ] && cp "$MODUS_ANDROID_XRSIM" "$W/apk/lib/$ABI/libxrsim.so"
  MANIFEST=$W/AndroidManifest.xml
  python3 - "$HERE/AndroidManifest.xml" "$MANIFEST" <<'PY'
import sys
s = open(sys.argv[1]).read()
def put(old, new):
    global s
    assert old in s, old
    s = s.replace(old, new, 1)
# a headset: OpenXR's permission and runtime broker (the loader asks it which runtime is active), its head tracking,
# a Quest's hand tracking (without these its runtime offers XR_EXT_hand_tracking but the hands never turn up)
put('  <queries>', '''  <uses-permission android:name="org.khronos.openxr.permission.OPENXR" />
  <uses-permission android:name="org.khronos.openxr.permission.OPENXR_SYSTEM" />
  <uses-feature android:name="android.hardware.vr.headtracking" android:required="false" android:version="1" />
  <uses-permission android:name="com.oculus.permission.HAND_TRACKING" />
  <uses-feature android:name="oculus.software.handtracking" android:required="false" />
  <queries>
    <provider android:authorities="org.khronos.openxr.runtime_broker;org.khronos.openxr.system_runtime_broker" />
    <intent><action android:name="org.khronos.openxr.OpenXRRuntimeService" /></intent>
    <intent><action android:name="org.khronos.openxr.OpenXRApiLayerService" /></intent>''')
put('android:screenOrientation="portrait"', 'android:screenOrientation="landscape" android:launchMode="singleTask" android:resizeableActivity="false"')
# launched into the headset's immersive mode, not as a panel
put('<category android:name="android.intent.category.LAUNCHER" />', '''<category android:name="android.intent.category.LAUNCHER" />
        <category android:name="com.oculus.intent.category.VR" />
        <category android:name="org.khronos.openxr.intent.category.IMMERSIVE_HMD" />''')
put('<application android:label="modus"', '<application android:label="modus"')
put('  </application>', '''    <meta-data android:name="com.oculus.supportedDevices" android:value="quest|quest2|questpro|quest3|quest3s" />
  </application>''')
open(sys.argv[2], 'w').write(s)
PY
fi
# MODUS_ANDROID_INPROC=1: the image runs INSIDE the app's process (modus-inproc.c), built with MODUS_HOST_SHIM=1
# (modus mvm/hosted-layout-env.lisp); otherwise it is the launcher's child process.
INPROC_SRC=
if [ "${MODUS_ANDROID_INPROC:-0}" = 1 ]; then
  XRFLAGS="$XRFLAGS -DMODUS_INPROC"
  INPROC_SRC="$HERE/modus-inproc.c $HERE/inproc-stub.S"
fi
"$CLANG" --target=$TRIPLE$API --sysroot="$NDK_SYSROOT" -fuse-ld=lld \
  -O2 -fPIC -shared -nostdlib -Wall $ARCHFLAGS -I"$W" -I"$HERE" $XRFLAGS \
  -o "$W/apk/lib/$ABI/libmodusapp.so" \
  "$L/crtbegin_so.o" "$HERE/modus-launcher.c" $INPROC_SRC -L"$L" -landroid -laaudio -lcamera2ndk -lmediandk -lEGL -lGLESv3 -llog -ldl -lc "$L/crtend_so.o" \
  -Wl,-soname,libmodusapp.so -Wl,-z,max-page-size=16384
cp "$IMAGE" "$W/apk/lib/$ABI/libmodus.so"
# The app's own Java classes, framework subclasses whose methods are the launcher's C (app-dex.py)
python3 -B "$HERE/app-dex.py" "$W/apk/classes.dex"

# Assets: the caller's files, the list of them, and a build id (the stamp the
# launcher compares before extracting them again).
mkdir -p "$W/assets"
if [ -n "${MODUS_ANDROID_ASSETS:-}" ]; then
  cp -R "$MODUS_ANDROID_ASSETS"/. "$W/assets/"
  (cd "$W/assets" && find . -type f ! -name modus.args ! -name files.list | sed 's|^\./||' | sort > files.list)
  date -u +%Y%m%dT%H%M%SZ-$$ > "$W/assets/build.id"
fi

# Manifest -> binary XML (and the assets), then the native libraries alongside.
"$ANDROID_BUILD_TOOLS/aapt2" link -o "$W/base.apk" --manifest "$MANIFEST" \
  -I "$ANDROID_JAR" --min-sdk-version $API --target-sdk-version 36 -A "$W/assets"
python3 - "$W/base.apk" "$W/apk" <<'PY'
import sys, os, zipfile
z = zipfile.ZipFile(sys.argv[1], 'a', zipfile.ZIP_DEFLATED)
root = sys.argv[2]
for d, _, fs in os.walk(root):
    for f in fs:
        p = os.path.join(d, f)
        z.write(p, os.path.relpath(p, root))
z.close()
PY
"$ANDROID_BUILD_TOOLS/zipalign" -f -P 16 4 "$W/base.apk" "$W/aligned.apk"

if [ ! -f "$KS" ]; then
  mkdir -p "$(dirname "$KS")"
  keytool -genkeypair -keystore "$KS" -storepass android -keypass android -alias modus \
    -keyalg RSA -keysize 2048 -validity 10000 -dname "CN=modus debug" >/dev/null 2>&1
fi
"$ANDROID_BUILD_TOOLS/apksigner" sign --ks "$KS" --ks-pass pass:android --ks-key-alias modus \
  --out "$OUT" "$W/aligned.apk"
echo "wrote $OUT ($(wc -c < "$OUT") bytes)"
