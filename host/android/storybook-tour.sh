#!/bin/sh
# storybook-tour.sh DIR [ADB...] -- with the tour build of the storybook (storybook-apk.sh IMAGE OUT.apk tour)
# installed: start it and picture each story as it logs "storybook: shown PAGE K NAME", as DIR/PAGE-K-NAME.png.
# ADB defaults to "adb"; give the whole command for a device by serial ("adb -s 0.0.0.0:6520").
set -eu
DIR=$1; shift
ADB=${*:-adb}
mkdir -p "$DIR"
$ADB shell am force-stop org.modus_lisp.modus
$ADB logcat -c
$ADB shell am start -n org.modus_lisp.modus/android.app.NativeActivity >/dev/null
$ADB logcat -v raw -s modus:I | while read -r line; do
  case $line in
    "storybook: shown "*)
      set -- $line
      $ADB exec-out screencap -p > "$DIR/$3-$4-$5.png"
      echo "pictured $3 $4 $5" ;;
    "storybook: tour done"*) echo done; break ;;
    *failed*) echo "$line" ;;
  esac
done
