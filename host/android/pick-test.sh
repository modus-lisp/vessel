#!/bin/sh
# pick-test.sh APK -- the storybook suite with the checks that need a finger (storybook-apk.sh IMAGE APK test-pick),
# run on a device and finished from outside: a file whose first line is "picked by the test" is put in Downloads,
# the app is started, and when the suite says "== permission up" the system's permission dialog is allowed, and at
# "== picker up" the system's picker is worked (its roots, Downloads, the file) -- the way a finger would, found by
# their text in uiautomator's dump.  Prints the suite's "== " lines.
#
#   ADB="adb -s SERIAL" host/android/pick-test.sh sb.apk
#
# SPEECH_APK=test-speech.apk (test-speech-apk.sh) installs that speech engine and recognizer first and makes them the
# defaults, for a device without either.
set -eu
ADB=${ADB:-adb}
APK=$1
PKG=org.modus_lisp.modus
T=$(mktemp -d); trap 'rm -rf "$T"' EXIT

# tap the middle of the first node whose text or content-desc is $1 (in any case); false when there is none
tap_text() {
  $ADB shell uiautomator dump /sdcard/ui.xml >/dev/null 2>&1 || return 1
  $ADB exec-out cat /sdcard/ui.xml > "$T/ui.xml"
  xy=$(python3 - "$1" "$T/ui.xml" <<'PY'
import re, sys
want, xml = sys.argv[1], open(sys.argv[2], encoding="utf-8").read()
for node in re.findall(r"<node [^>]*>", xml):
    attrs = dict(re.findall(r'([\w-]+)="([^"]*)"', node))
    if want.casefold() in (attrs.get("text", "").casefold(), attrs.get("content-desc", "").casefold()):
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
if [ -n "${SPEECH_APK:-}" ]; then
  $ADB install -r "$SPEECH_APK" >/dev/null
  $ADB shell settings put secure tts_default_synth org.modus_lisp.testspeech
  $ADB shell settings put secure voice_recognition_service org.modus_lisp.testspeech/org.modus_lisp.TestEar
  $ADB shell pm grant org.modus_lisp.testspeech android.permission.RECORD_AUDIO
fi
$ADB shell am force-stop $PKG
$ADB install -r "$APK" >/dev/null
$ADB shell pm clear $PKG >/dev/null
$ADB logcat -c
$ADB shell am start -n $PKG/android.app.NativeActivity >/dev/null

# the suite's calls for a finger, each answered once, until it is done
said() { $ADB logcat -d -s modus:* | grep -q "$1"; }
asked=""; allowed=0; i=0
until said "== storybook-android:"; do
  i=$((i + 1)); [ $i -lt 240 ] || { echo "pick-test: the suite did not finish" >&2; break; }
  if [ "$($ADB logcat -d -s modus:* | grep -c "== permission up")" -gt $allowed ]; then
    sleep 2
    tap_text "While using the app" || tap_text "Allow" || tap_text "Only this time" ||
      echo "pick-test: no button to allow in the permission dialog" >&2
    allowed=$((allowed + 1))
  fi
  case $asked in *picker*) ;; *) if said "== picker up"; then
    sleep 3
    tap_text "modus-pick.txt" || { tap_text "Show roots" && sleep 2 && tap_text "Downloads" && sleep 3 && tap_text "modus-pick.txt"; } ||
      echo "pick-test: no modus-pick.txt in the picker" >&2
    asked="$asked picker"
  fi ;; esac
  sleep 1
done
$ADB logcat -d -s modus:* | grep "== " | sed 's/^.*modus *: //'
