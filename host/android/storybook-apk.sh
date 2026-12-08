#!/bin/sh
# storybook-apk.sh IMAGE OUT.apk [tour | test | test-pick | test-pick-ble | STORY]
#
# The storybook (src/storybook-android.lisp) as an app: build-apk.sh with the files it loads packed as assets, from
# the workspace this vessel is in (VESSEL_WORKSPACE, else the directory above vessel).  "tour" makes it show every
# story in turn (storybook-tour.sh pictures them), "test" runs storybook-android-test.lisp ("== " lines in logcat),
# "test-pick" the same with the document picker's check too (a finger from outside picks a file whose first line is
# "picked by the test": host/android/pick-test.sh), "test-pick-ble" those and Bluetooth LE's (pick-test.sh with
# BLE_PEER: a peer on the device's radio), and a story's name opens it at that story.
set -eu
HERE=$(cd "$(dirname "$0")" && pwd)
VESSEL=$(cd "$HERE/../.." && pwd)
WS=${VESSEL_WORKSPACE:-$(dirname "$VESSEL")}
A=$(mktemp -d); trap 'rm -rf "$A"' EXIT
mkdir -p "$A/vessel/src" "$A/modus/net"
for f in android-jni android-host android-ui-widgets qr android-ui-app android-services storybook-android-test ios-swift ios-native gpu camera microphone speech now-playing motion location notify gamepad ios-storybook; do
  cp "$VESSEL/src/$f.lisp" "$A/vessel/src/"
done
cp "$WS/modus/net/term.lisp" "$A/modus/net/"
case ${3:-} in
  "") ;;
  tour) echo tour > "$A/storybook-tour" ;;
  test) echo test > "$A/storybook-test" ;;
  test-pick) echo test > "$A/storybook-test"; echo "picked by the test" > "$A/storybook-test-pick" ;;
  test-pick-ble) echo test > "$A/storybook-test"; echo "picked by the test" > "$A/storybook-test-pick"
                 echo test > "$A/storybook-test-ble" ;;
  *) echo "$3" > "$A/storybook-story" ;;
esac
MODUS_ANDROID_ASSETS=$A sh "$HERE/build-apk.sh" "$1" "$2" "$VESSEL/src/storybook-android.lisp"
