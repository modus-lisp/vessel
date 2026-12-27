#!/bin/bash
# apps-test.sh IMAGE LOADER OUT-DIR: every application of the Palm's desk opened, in QEMU, and left to run for a
# few seconds: a picture of each (OUT-DIR/NAME.png, all in OUT-DIR/apps.png), and none may signal an error.
# (Not USB, which waits for a host.)  PALM_QEMU: a qemu-system-arm with qemu-palmte2.patch.  MB: its RAM (16).
IMAGE=$(realpath "${1:?usage: apps-test.sh IMAGE LOADER OUT-DIR}"); LOADER=$(realpath "$2"); mkdir -p "$3"; R=$(realpath "$3")
P=$(cd "$(dirname "$0")" && pwd); : "${PALM_QEMU:?}"
APPS=${APPS:-Clock Date Memo Calc Sketch Lisp Prefs Info Digitizer Bluetooth}
steps=(); for a in $APPS; do steps+=("send:(progn (pd-go \"$a\") (dotimes (i 3) (pd-tick)) (print (list :opened \"$a\")))" "until:(:OPENED \"$a\"" "wait:2" "shot:$a"); done
python3 "$P/desk-run.py" "$IMAGE" "$R" --loader "$LOADER" --mb "${MB:-16}" --wait 60 "wait:4" "send:(in-package :modus.mvm)" "wait:1" \
  "${steps[@]}" > "$R/desk.out" 2>&1; rc=$?
python3 - "$R" $APPS <<'P'
import sys; from PIL import Image
r, n = sys.argv[1], sys.argv[2:]; o = Image.new('RGB', (330 * 5, 330 * ((len(n) + 4) // 5)), 'red')
for i, x in enumerate(n):
    try: o.paste(Image.open(f'{r}/{x}.png').convert('RGB'), (330 * (i % 5), 330 * (i // 5)))
    except FileNotFoundError: pass
o.save(f'{r}/apps.png')
P
if [ $rc = 0 ] && ! tr -d '\r' < "$R/console.txt" | grep -a "ERROR\|HEAP"; then echo PASS; else echo FAIL; tail -n 2 "$R/desk.out"; exit 1; fi
