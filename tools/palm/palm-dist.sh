#!/bin/sh
# palm-dist.sh IMAGE PRC PRC-AUTOSTART OUT.zip -- what someone else needs to run Modus on their Palm:
# the image, the launcher (tap only, run by Palm OS from the card; and the one to HotSync, that starts after a reset), a blank MODUS.DAT and MODUS.NEW,
# dist/README.txt, the licences.  Stops if the image has a key, a relay or an address in it.
# FONT-LICENSE, MODUS_DIR, LIBS (the libraries' checkouts, each with its LICENSE) from the environment.
set -e
IMAGE=${1:?usage: palm-dist.sh IMAGE PRC PRC-AUTOSTART OUT.zip}; PRC=$2; AUTO=$3; OUT=$(realpath -m "$4")
HERE=$(cd "$(dirname "$0")" && pwd)
[ "$(stat -c %s "$IMAGE")" -le 15204352 ] || { echo "palm-dist: the image is too big"; exit 1; }
for f in "$IMAGE" "$PRC" "$AUTO"; do
  if strings -n 8 "$f" | grep -E 'nsec1[a-z0-9]{20}|npub1[a-z0-9]{20}|bunker://[0-9a-f]{16}|wss?://[a-z0-9]+\.[a-z]'; then
    echo "palm-dist: $f: not for others, see above"; exit 1; fi
done
for f in "$PRC" "$AUTO"; do   # a launcher to try a model with (MODUS_PALM_TRY) is not for everyone
  [ "$(head -c 32 "$f" | tr -d '\0')" = Modus ] && grep -aq "has not been tested on this Palm" "$f" ||
    { echo "palm-dist: $f: not the launcher for tested models"; exit 1; }
done
cmp -s "$PRC" "$AUTO" && { echo "palm-dist: the two launchers are the same"; exit 1; }
T=$(mktemp -d); D=$T/modus-palm; mkdir -p "$D/card/PALM/Launcher" "$D/palm-autostart" "$D/licences"
cp "$IMAGE" "$D/card/MODUS.BIN"; truncate -s 65536 "$D/card/MODUS.DAT"; truncate -s 15204352 "$D/card/MODUS.NEW"
cp "$PRC" "$D/card/PALM/Launcher/MODUS.PRC"; cp "$AUTO" "$D/palm-autostart/MODUS.PRC"
sed 's/$/\r/' "$HERE/dist/README.txt" > "$D/README.txt"
cp "${MODUS_DIR:?}/LICENSE" "$D/licences/modus.txt"; cp "$HERE/../../LICENSE" "$D/licences/vessel.txt"
for l in $LIBS; do cp "$l/LICENSE" "$D/licences/$(basename "$l").txt"; done
cp "${FONT_LICENSE:?the font\'s licence}" "$D/licences/iosevka-font.txt"
(cd "$D" && find . -type f ! -name SHA256SUMS.txt | sort | xargs sha256sum > SHA256SUMS.txt)
rm -f "$OUT"; python3 - "$T" "$OUT" <<'PY'
import os, sys, zipfile
t, out = sys.argv[1:]
with zipfile.ZipFile(out, "w", zipfile.ZIP_DEFLATED, compresslevel=9) as z:
    for d, ds, fs in os.walk(t):
        ds.sort()
        for f in sorted(fs): p = os.path.join(d, f); z.write(p, os.path.relpath(p, t))
PY
rm -r "$T"; ls -l "$OUT"; python3 -m zipfile -l "$OUT"
