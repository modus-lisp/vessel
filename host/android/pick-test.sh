#!/bin/sh
# pick-test.sh APK -- the storybook suite with the document picker's check (storybook-apk.sh IMAGE APK test-pick),
# run on a device and finished from outside: a file whose first line is "picked by the test" is put in Downloads,
# the app is started, and when the suite says "== picker up" the system's picker is worked the way a finger would
# (its roots, Downloads, the file), found by their text in uiautomator's dump.  Prints the suite's "== " lines.
#
#   ADB="adb -s SERIAL" host/android/pick-test.sh sb.apk
#
# TTS_APK=test-tts.apk (test-tts-apk.sh) installs that engine first and makes it the default, for a device without one.
set -eu
ADB=${ADB:-adb}
APK=$1
PKG=org.modus_lisp.modus
T=$(mktemp -d); trap 'rm -rf "$T"' EXIT

# tap the middle of the first node whose text or content-desc is $1; false when there is none
tap_text() {
  $ADB shell uiautomator dump /sdcard/ui.xml >/dev/null 2>&1 || return 1
  $ADB exec-out cat /sdcard/ui.xml > "$T/ui.xml"
  xy=$(python3 - "$1" "$T/ui.xml" <<'PY'
import re, sys
want, xml = sys.argv[1], open(sys.argv[2], encoding="utf-8").read()
for node in re.findall(r"<node [^>]*>", xml):
    attrs = dict(re.findall(r'([\w-]+)="([^"]*)"', node))
    if want in (attrs.get("text"), attrs.get("content-desc")):
        x1, y1, x2, y2 = map(int, re.findall(r"\d+", attrs["bounds"]))
        print((x1 + x2) // 2, (y1 + y2) // 2)
        break
PY
)
  [ -n "$xy" ] || return 1
  $ADB shell input tap $xy
}

printf 'picked by the test\nsecond line\n' > "$T/modus-pick.txt"
$ADB push "$T/modus-pick.txt" /sdcard/Download/modus-pick.txt >/dev/null
if [ -n "${TTS_APK:-}" ]; then
  $ADB install -r "$TTS_APK" >/dev/null
  $ADB shell settings put secure tts_default_synth org.modus_lisp.testtts
fi
$ADB shell am force-stop $PKG
$ADB install -r "$APK" >/dev/null
$ADB shell pm clear $PKG >/dev/null
$ADB logcat -c
$ADB shell am start -n $PKG/android.app.NativeActivity >/dev/null

i=0
until $ADB logcat -d -s modus:* | grep -q "== picker up\|== storybook-android:"; do
  i=$((i + 1)); [ $i -lt 120 ] || { echo "pick-test: the suite never reached the picker" >&2; exit 1; }
  sleep 1
done
sleep 3
tap_text "modus-pick.txt" || { tap_text "Show roots" && sleep 2 && tap_text "Downloads" && sleep 3 && tap_text "modus-pick.txt"; } ||
  echo "pick-test: no modus-pick.txt in the picker" >&2

i=0
until $ADB logcat -d -s modus:* | grep -q "== storybook-android:"; do
  i=$((i + 1)); [ $i -lt 120 ] || break
  sleep 1
done
$ADB logcat -d -s modus:* | grep "== " | sed 's/^.*modus *: //'
