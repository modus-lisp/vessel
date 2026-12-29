#!/bin/bash
# signer-test.sh IMAGE LOADER OUT-DIR: the Signer whole, in QEMU: a relay here, the Palm on it over an emulated
# Bluetooth network, a client (signer/client.lisp) that connects, pings, and has 20 and 9000 characters signed,
# the pen allowing each.  Passes only if both signatures verify.
# PALM_QEMU: a qemu-system-arm with qemu-palmte2.patch.  RELAY: a command that serves a relay on
# 127.0.0.1:$PORT (exported) until it is killed.  WS: the libraries (default: this vessel's siblings).
# NAP=1: the Palm is put to sleep once it is connected, and has to find its own way back before the client comes.
# DARK=1: the Palm is left alone until its screen turns itself off; the client's request has to bring it back; ten minutes of that, and it sleeps.
IMAGE=$(realpath "${1:?usage: signer-test.sh IMAGE LOADER OUT-DIR}"); LOADER=$(realpath "$2"); mkdir -p "$3"; R=$(realpath "$3")
P=$(cd "$(dirname "$0")" && pwd); WS=$(realpath "${WS:-$P/../../..}"); export PORT=$((21000 + RANDOM % 9000))
: "${PALM_QEMU:?}" "${RELAY:?a command that serves a relay on port \$PORT}"
UPS=1; if [ -n "$NAP" ]; then UPS=2; NAP=("until:LOG up: " "wait:3" "key:power" "wait:6" "key:power"); elif [ -n "$DARK" ]; then
  NAP=("until:LOG up: " "wait:3" "send:(setq *pd-idle-s* (- (* 60 *pd-auto-off*) 2))" "wait:5" "send:(print (list :dark *pd-dark* *pd-asleep* *pm-sleeps*))" "until:(:DARK T NIL 0)" "shot:dark")
  # and at the end: ten minutes of that are enough, a request in the last of them or not
  LAST=("send:(setq *pd-idle-s* (- (* 60 *pd-auto-off*) 2))" "wait:5" "send:(progn (print (list :dark2 *pd-dark*)) (setq *pd-idle-s* (- (* 60 (+ *pd-auto-off* *pd-stay-minutes*)) 4)) (pd-wanted) (print (list :lit *pd-dark*)))" "wait:8" "key:power" "wait:4" "send:(print (list :ended *pd-dark* *pd-asleep* *pm-sleeps* *pm-woken-by*))" "until:(:ENDED NIL NIL 1 4)")
else NAP=(); fi
# DIAL=1: the link is put down before the Signer opens, which has to go online by itself; and its first dial gets
# no address, and is hung up on.  Before that: the access point has called and gone, and no longer takes the
# key the Palm keeps for it; a tap on its name has to pair anew.  After it: the radio stops answering, and the
# Palm has to start it again.
NET="send:(progn (setq *sg-echo* t) (bt-init) (print (list :net (funcall (first *bt-net-fns*) (list #x13 #x71 #xda #x7d #x1a 0) \"modulator\"))))"
[ -n "$DIAL" ] && NET="send:(let ((a (list #x13 #x71 #xda #x7d #x1a 0))) (setq *sg-echo* t) (bt-init) (push (list a (loop repeat 16 collect 7) \"modulator\") *bt-paired*) (pd-bt-use (list a \"modulator\" :net t)) (print (list :net (pd-bt-net-ip) :refused (count-if (lambda (l) (search \"authentication: status 05\" l)) *bt-log*) :kept (length *bt-paired*) *pd-bt-status*)))"
[ -n "$DIAL" ] && DOWN=("send:(progn (pd-bt-disconnect) (print (list :down *bt-handle*)))" "until:(:DOWN ")
rm -f "$R"/{bt.sock,console.txt,uri}; : > "$R/client.out"
(cd "$R" && exec $RELAY) > "$R/relay.log" 2>&1 & B=$!
for i in $(seq 150); do curl -s -o /dev/null "http://127.0.0.1:$PORT/" && break; sleep 0.2; done
python3 "$P/desk-run.py" "$IMAGE" "$R" --loader "$LOADER" --mb 16 --wait 200 --probe --bt "$R/bt.sock" \
  "wait:10" "send:(in-package :modus.mvm)" "wait:2" \
  "$NET" "until:(:NET " "wait:2" "${DOWN[@]}" \
  "send:(pd-go \"Signer\")" "wait:4" "tapuntil:160,255,$R/console.txt,a new key" "wait:2" \
  "send:(progn (sg-relays-set (list \"ws://10.77.0.1:$PORT\")) (setq *sg-editing* nil *pd-kbd-sink* nil) (pd-go \"Signer\"))" \
  "${NAP[@]}" "until:connect: waiting for you" "wait:3" "shot:ask" "tapuntil:240,255,$R/client.out,<- connect" "until:sign_event: waiting for you" "wait:3" "shot:sign" \
  "tapuntil:240,255,$R/client.out,20 BYTES SIGNED" "wait:15" "shot:sign2" "tapuntil:240,255,$R/client.out,9000 BYTES SIGNED" "wait:2" "${LAST[@]}" > "$R/desk.out" 2>&1 & DESK=$!
up() { kill -0 $DESK 2>/dev/null; }
until [ -S "$R/bt.sock" ] || ! up; do sleep 0.5; done
python3 -u "$P/bt-radio.py" "$R/bt.sock" --forward --internet ${DIAL:+--called --no-address 3 --stuck 4} > "$R/radio.out" 2>&1 & RADIO=$!
until [ "$(grep -ac "LOG up: " "$R/console.txt" 2>/dev/null)" -ge $UPS ] || ! up; do sleep 1; done; sleep 3
[ -z "$DARK" ] || until tr -d '\r' < "$R/console.txt" | grep -aq "^(:DARK T " || ! up; do sleep 0.5; done   # dark before the client comes
tr -d '\r' < "$R/console.txt" | grep -ao "bunker://[^ ]*" | grep "$PORT" | tail -1 > "$R/uri"
timeout 300 sbcl --script "$P/signer/client.lisp" "$R/uri" "ws://127.0.0.1:$PORT" "$WS/" > "$R/client.out" 2>&1 & C=$!
while up && kill -0 $C 2>/dev/null; do sleep 0.5; done   # a client that fails ends the test
for i in $(seq ${DARK:+1}20); do up || break; sleep 0.5; done
kill $DESK $C $RADIO $B 2>/dev/null; wait 2>/dev/null
sed 's/secret=[^& ]*/secret=REDACTED/g' "$R/client.out" | cut -c1-110 | head -20; grep -a "HEAP\|heap ex" "$R/console.txt"
[ "$(grep -c "BYTES SIGNED VALID: T" "$R/client.out")" = 2 ] && { [ -z "$DIAL" ] || { grep -aq "no address in [3-6] s: it hung up" "$R/console.txt" && grep -aq "no network: the radio does not answer" "$R/console.txt" && tr -d '\r' < "$R/console.txt" | grep -aq '^(:NET "10.77.0.10" :REFUSED 1 :KEPT 1 "Online.")'; }; } && { [ -z "$DARK" ] || tr -d '\r' < "$R/console.txt" | grep -aq "^(:ENDED NIL NIL 1 4)"; } && echo PASS || { echo FAIL; tail -n 3 "$R/desk.out"; exit 1; }
