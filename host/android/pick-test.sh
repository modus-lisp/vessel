#!/bin/sh
# pick-test.sh APK -- the storybook suite with the checks that need a finger (storybook-apk.sh IMAGE APK test-pick),
# run on a device and finished from outside: a file whose first line is "picked by the test" is put in Downloads,
# the app is started, and when the suite says "== permission up" the system's permission dialog is allowed, and at
# "== picker up" the system's picker is worked (its roots, Downloads, the file) -- the way a finger would, found by
# their text in uiautomator's dump.  At "== pad up" a game controller is plugged in (uinput: an Xbox 360 pad), holds A
# and its left stick up and right, then lets go.  At "== ble up", BLE_PEER (when it is set) is run: a Bluetooth LE peer
# on the device's radio (ble-peer.py), its output in ble-peer.log here.  Prints the suite's "== " lines.
#
#   ADB="adb -s SERIAL" host/android/pick-test.sh sb.apk
#   BLE_PEER="python3 ble-peer.py tcp-client:127.0.0.1:7300 SERVICE CHARACTERISTIC" ... (the suite's UUIDs)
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

# the controller: registered, A and the stick after 2 s, let go 4 s later, unplugged 4 s after that
cat > "$T/modus-pad.json" <<'EOF'
{"id":1,"command":"register","name":"Modus Test Pad","vid":1118,"pid":654,"bus":"usb",
 "configuration":[{"type":"UI_SET_EVBIT","data":[1,3]},
                  {"type":"UI_SET_KEYBIT","data":[304,305,307,308,310,311,314,315,316,317,318]},
                  {"type":"UI_SET_ABSBIT","data":[0,1,2,3,4,5,16,17]}],
 "abs_info":[{"code":0,"info":{"value":0,"minimum":-32768,"maximum":32767,"fuzz":0,"flat":0,"resolution":0}},
             {"code":1,"info":{"value":0,"minimum":-32768,"maximum":32767,"fuzz":0,"flat":0,"resolution":0}},
             {"code":3,"info":{"value":0,"minimum":-32768,"maximum":32767,"fuzz":0,"flat":0,"resolution":0}},
             {"code":4,"info":{"value":0,"minimum":-32768,"maximum":32767,"fuzz":0,"flat":0,"resolution":0}},
             {"code":2,"info":{"value":0,"minimum":0,"maximum":255,"fuzz":0,"flat":0,"resolution":0}},
             {"code":5,"info":{"value":0,"minimum":0,"maximum":255,"fuzz":0,"flat":0,"resolution":0}},
             {"code":16,"info":{"value":0,"minimum":-1,"maximum":1,"fuzz":0,"flat":0,"resolution":0}},
             {"code":17,"info":{"value":0,"minimum":-1,"maximum":1,"fuzz":0,"flat":0,"resolution":0}}]}
{"id":1,"command":"delay","duration":2000}
{"id":1,"command":"inject","events":[1,304,1,3,0,32767,3,1,-32768,0,0,0]}
{"id":1,"command":"delay","duration":4000}
{"id":1,"command":"inject","events":[1,304,0,3,0,0,3,1,0,0,0,0]}
{"id":1,"command":"delay","duration":4000}
EOF
$ADB push "$T/modus-pad.json" /data/local/tmp/modus-pad.json >/dev/null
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
  case $asked in *pad*) ;; *) if said "== pad up"; then
    $ADB shell uinput /data/local/tmp/modus-pad.json >/dev/null 2>&1 &
    asked="$asked pad"
  fi ;; esac
  case $asked in *ble*) ;; *) if said "== ble up"; then
    [ -z "${BLE_PEER:-}" ] || { $BLE_PEER > ble-peer.log 2>&1 & }
    asked="$asked ble"
  fi ;; esac
  case $asked in *picker*) ;; *) if said "== picker up"; then
    sleep 3
    tap_text "modus-pick.txt" || { tap_text "Show roots" && sleep 2 && tap_text "Downloads" && sleep 3 && tap_text "modus-pick.txt"; } ||
      echo "pick-test: no modus-pick.txt in the picker" >&2
    asked="$asked picker"
  fi ;; esac
  sleep 1
done
$ADB logcat -d -s modus:* | grep "== " | sed 's/^.*modus *: //'
