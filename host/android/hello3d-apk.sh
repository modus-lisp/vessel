#!/bin/sh
# hello3d-apk.sh IMAGE OUT.apk [test]
#
# hello3d (src/hello3d-android.lisp) as an app: build-apk.sh with the files it loads packed as assets, from the
# workspace this vessel is in (VESSEL_WORKSPACE, else the directory above vessel).  "test" adds the asset hello3d-test:
# android-hello3d-test.lisp checks the running game from the inside ("== " lines in logcat).
set -eu
HERE=$(cd "$(dirname "$0")" && pwd)
VESSEL=$(cd "$HERE/../.." && pwd)
WS=${VESSEL_WORKSPACE:-$(dirname "$VESSEL")}
A=$(mktemp -d); trap 'rm -rf "$A"' EXIT
mkdir -p "$A/vessel/src" "$A/modus/net"
for f in android-jni android-host android-ui-widgets qr android-ui-app android-services android-hello3d-test ios-swift \
         mac-window gpu gamepad sound notify location motion link hello3d; do
  cp "$VESSEL/src/$f.lisp" "$A/vessel/src/"
done
cp "$WS/modus/net/term.lisp" "$A/modus/net/"
case ${3:-} in
  "") ;;
  test) echo test > "$A/hello3d-test" ;;
  *) echo "hello3d-apk.sh: test, or nothing" >&2; exit 2 ;;
esac
MODUS_ANDROID_ASSETS=$A sh "$HERE/build-apk.sh" "$1" "$2" "$VESSEL/src/hello3d-android.lisp"
