#!/bin/bash
# build-signer.sh OUT-DIR: what a Palm Tungsten|E2 runs, whole -- the desk (build-desk.sh) with the Signer
# in its saved core, as OUT-DIR/MODUS.BIN, and its two launchers: OUT-DIR/tap/MODUS.PRC (started by a tap)
# and OUT-DIR/autostart/MODUS.PRC (after every reset too).  From a workspace of `kiln sync`: this vessel's
# siblings are modus and the libraries (WS=DIR names another workspace, MODUS_DIR another modus).
#
# RELEASE_KEY=HEX (a public key) with RELEASE_BUILD=N: releases signed by that key and newer than build N
# are offered in the Signer (palm-release.lisp).  Without it the image asks for none.
#
# Needs sbcl, python3, and a qemu-system-arm to save the core in (modus scripts/arm32-core.py).  The TLS
# roots are the build machine's (signer/tls-roots.lisp).  MODUS_HOT_ORDER: hot-order.txt, the functions the
# desk and the Signer run most, laid together so that fewer pages are decoded.
set -eo pipefail
OUT=${1:?usage: build-signer.sh OUT-DIR}; P=$(cd "$(dirname "$0")" && pwd); WS=$(cd "${WS:-$P/../../..}" && pwd)
export MODUS_DIR=$(cd "${MODUS_DIR:-$WS/modus}" && pwd) MODUS_GLASS_DIR=${MODUS_GLASS_DIR:-$WS/glass} MODUS_SCRIBE_DIR=${MODUS_SCRIBE_DIR:-$WS/scribe}
mkdir -p "$OUT"; OUT=$(cd "$OUT" && pwd); N=$WS/natrium S=$WS/seal/src
step() { local n=$1; shift; "$@" > "$OUT/$n.log" 2>&1 || { echo "build-signer: $n failed ($OUT/$n.log)"; tail -5 "$OUT/$n.log"; exit 1; }; echo "$n: $(tail -1 "$OUT/$n.log")"; }

EXTRA=()
if [ -n "$RELEASE_KEY" ]; then
  step config sbcl --script "$P/palm-release.lisp" --config "$OUT/release-of.lisp" --pubkey "$RELEASE_KEY" --build "${RELEASE_BUILD:?}"
  EXTRA=(--extra "$OUT/release-of.lisp")
fi
(unset MODUS_PALM_TRY; step tap sbcl --script "$P/palm-prc.lisp" "$OUT/tap"
 MODUS_PALM_AUTOSTART=1 step autostart sbcl --script "$P/palm-prc.lisp" "$OUT/autostart")
step roots sbcl --script "$P/signer/tls-roots.lisp" "$OUT/tls-roots.bin" "$WS/seal" "$N" "$WS/cl-transport"
# the libraries' and the Signer's sources, loaded and translated in the machine that saves the core
step payload sbcl --script "$P/palm-payload.lisp" "$OUT/payload.bin" --dir "$N" --dir "$WS/cl-nostr" --dir "$WS/json-simple" \
  --feature modus-limb26 --feature natrium-single-thread --pre "$P/signer/entropy.lisp" \
  $(for f in signer ws relays notes; do echo --extra "$P/signer/$f.lisp"; done) \
  $(for f in x25519 fe25519-26 x25519-ct poly1305 aead; do echo --extra "$N/src/$f.lisp"; done) \
  --extra "$P/signer/seal-pkg.lisp" \
  $(for f in crypto/bigint crypto/ecdsa crypto/ecmont conditions crypto/natrium-bridge crypto/hkdf crypto/rsa x509 verify; do echo --extra "$S/$f.lisp"; done) \
  --extra "$OUT/tls-roots.bin" $(for f in tls blob update; do echo --extra "$P/signer/$f.lisp"; done) \
  "${EXTRA[@]}" --extra "$P/signer/release.lisp" cl-nostr/nip46
step desk env MODUS_NET_BUILD=1 MODUS_NET_NOAUTO=1 MODUS_NET_NOFETCH=1 MODUS_ARM32_JIT=1 \
  MODUS_HOT_ORDER="${MODUS_HOT_ORDER:-$P/hot-order.txt}" "$P/build-desk.sh" "$OUT"
cd "$MODUS_DIR"
step core python3 scripts/arm32-core.py "$OUT/palm-desk.bin" "$OUT/palm-signer-core.bin" --board palmte2 --mb 64 --timeout 5000 \
  --keep --qemu-arg=-device "--qemu-arg=loader,file=$OUT/payload.bin,addr=0x0,force-raw=on"
cd "$OUT"
step pack sbcl --script "$P/palm-pack.lisp" palm-desk.bin palm-signer-core.bin palm-desk.symmap MODUS.BIN 1536
[ "$(stat -c %s MODUS.BIN)" -le 15204352 ] || { echo "build-signer: MODUS.BIN is too big for a slot"; exit 1; }
ls -l "$OUT/MODUS.BIN" "$OUT"/*/MODUS.PRC
