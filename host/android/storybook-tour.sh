#!/bin/sh
# storybook-tour.sh DIR [ADB...] -- with the tour build of the storybook (storybook-apk.sh IMAGE OUT.apk tour)
# installed: start it and picture each story as it logs "storybook: shown PAGE K NAME", as DIR/PAGE-K-NAME.png.
# ADB defaults to "adb"; give the whole command for a device by serial ("adb -s 0.0.0.0:6520").
# VIDEO=1: record the screen too, the whole tour, as DIR/storybook.mp4 (screenrecord's files last three minutes at
# most: one after another, joined with ffmpeg's concat when it is here, else left as DIR/part-N.mp4).
set -eu
DIR=$1; shift
ADB=${*:-adb}
mkdir -p "$DIR"
LOG=$DIR/.log
$ADB shell am force-stop org.modus_lisp.modus
$ADB logcat -c
if [ "${VIDEO:-}" = 1 ]; then
  $ADB shell 'rm -f /sdcard/tour-*.mp4'
  # one segment after another until the tour's end removes the flag
  $ADB shell 'touch /sdcard/tour-on; i=0; while [ -e /sdcard/tour-on ]; do i=$((i+1));
    screenrecord --time-limit 170 /sdcard/tour-$(printf %02d $i).mp4; done' &
  REC=$!
  sleep 2
fi
# the log into a file, read a line at a time (adb's logcat does not end when a pipe it writes to closes)
$ADB logcat -v raw -s modus:I > "$LOG" &
LC=$!
$ADB shell am start -n org.modus_lisp.modus/android.app.NativeActivity >/dev/null
n=0
while :; do
  if [ "$(wc -l < "$LOG")" -le $n ]; then sleep 0.2; continue; fi
  n=$((n + 1))
  line=$(sed -n "${n}p" "$LOG")
  case $line in
    "storybook: shown "*)
      set -- $line
      $ADB exec-out screencap -p > "$DIR/$3-$4-$5.png"
      echo "pictured $3 $4 $5" ;;
    "storybook: tour done"*) echo done; break ;;
    *failed*) echo "$line" ;;
  esac
done
kill $LC 2>/dev/null || true
rm -f "$LOG"
if [ "${VIDEO:-}" = 1 ]; then
  sleep 2
  $ADB shell 'rm -f /sdcard/tour-on; pkill -INT screenrecord' || true
  wait $REC || true
  for f in $($ADB shell 'ls /sdcard/tour-*.mp4'); do
    $ADB pull "$f" "$DIR/part-${f##*tour-}" >/dev/null
  done
  $ADB shell 'rm -f /sdcard/tour-*.mp4'
  if command -v ffmpeg >/dev/null; then
    (cd "$DIR" && ls part-*.mp4 | sed "s/.*/file '&'/" > parts.txt &&
     ffmpeg -loglevel error -y -f concat -safe 0 -i parts.txt -c copy storybook.mp4 && rm -f part-*.mp4 parts.txt)
    echo "video: $DIR/storybook.mp4"
  else
    echo "video: $DIR/part-*.mp4"
  fi
fi
