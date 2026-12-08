#!/bin/sh
# test-speech-apk.sh OUT.apk -- speech for testing only, never shipped: an app with a speech engine and a speech
# recognizer, which are
#
#   public class org.modus_lisp.TestTts extends android.speech.tts.TextToSpeechService {
#       protected int onIsLanguageAvailable(String l, String c, String v) { return 0; }   // LANG_AVAILABLE
#       protected int onLoadLanguage(String l, String c, String v) { return 0; }
#       protected String[] onGetLanguage() { return new String[] {"eng", "USA", ""}; }
#       protected void onStop() {}
#       protected void onSynthesizeText(SynthesisRequest r, SynthesisCallback cb) {
#           cb.start(16000, 2 /* PCM 16-bit */, 1); cb.audioAvailable(new byte[3200], 0, 3200); cb.done();
#       }
#   }
#   public class org.modus_lisp.TestEar extends android.speech.RecognitionService {
#       protected void onStartListening(Intent i, Callback cb) {
#           Bundle b = new Bundle(); ArrayList<String> l = new ArrayList<>(); l.add("heard by the test");
#           b.putStringArrayList("results_recognition", l); cb.results(b);
#       }
#       protected void onCancel(Callback cb) {}
#       protected void onStopListening(Callback cb) {}
#   }
#
# (a tenth of a second of silence for any text; "heard by the test" for anything listened to), so that a device
# with neither -- the emulator -- can test what a phone's do for the app: speech said, spoken to a file, the ear's
# words, from the microphone or a file.  Written by hand (dexfile.py), like the app's own classes.  Install it, make
# them the defaults, and let the recognizer use the microphone (a recognizer must have it too):
#
#   adb install -r OUT.apk
#   adb shell settings put secure tts_default_synth org.modus_lisp.testspeech
#   adb shell settings put secure voice_recognition_service org.modus_lisp.testspeech/org.modus_lisp.TestEar
#   adb shell pm grant org.modus_lisp.testspeech android.permission.RECORD_AUDIO
#
# Needs ANDROID_BUILD_TOOLS and ANDROID_JAR, as build-apk.sh.
set -eu
OUT=$1
HERE=$(cd "$(dirname "$0")" && pwd)
: "${ANDROID_BUILD_TOOLS:?}" "${ANDROID_JAR:?}"
KS=${MODUS_ANDROID_KEYSTORE:-$HOME/.android/modus-debug.keystore}
W=$(mktemp -d); trap 'rm -rf "$W"' EXIT

cat > "$W/AndroidManifest.xml" <<'XML'
<?xml version="1.0" encoding="utf-8"?>
<manifest xmlns:android="http://schemas.android.com/apk/res/android"
          package="org.modus_lisp.testspeech" android:versionCode="1" android:versionName="0.1">
  <uses-sdk android:minSdkVersion="30" android:targetSdkVersion="36" />
  <uses-permission android:name="android.permission.RECORD_AUDIO" />
  <!-- a recognizer checks its caller's microphone permission by the caller's package, which it must be able to see -->
  <uses-permission android:name="android.permission.QUERY_ALL_PACKAGES" />
  <application android:label="modus test speech" android:hasCode="true">
    <service android:name="org.modus_lisp.TestTts" android:label="modus test speech" android:exported="true">
      <intent-filter>
        <action android:name="android.intent.action.TTS_SERVICE" />
        <category android:name="android.intent.category.DEFAULT" />
      </intent-filter>
    </service>
    <service android:name="org.modus_lisp.TestEar" android:label="modus test speech" android:exported="true">
      <intent-filter><action android:name="android.speech.RecognitionService" /></intent-filter>
    </service>
  </application>
</manifest>
XML

mkdir -p "$W/apk"
PYTHONPATH=$HERE python3 -B - "$W/apk/classes.dex" <<'PY'
import sys
from dexfile import dex, PROTECTED

S3 = ["Ljava/lang/String;"] * 3
CB = "Landroid/speech/tts/SynthesisCallback;"
start = (CB, "start", ("I", ("I", "I", "I")))
audio = (CB, "audioAvailable", ("I", ("[B", "I", "I")))
done = (CB, "done", ("I", ()))

zero = {"registers": 5, "ins": 4, "outs": 0, "insns": lambda r: [0x0012, 0x000f]}   # const/4 v0, 0; return v0
language = {"registers": 4, "ins": 1, "outs": 0,
            "refs": [("s", "eng"), ("s", "USA"), ("s", ""), ("t", "[Ljava/lang/String;")],
            "insns": lambda r: [0x001a, r.s("eng"), 0x011a, r.s("USA"), 0x021a, r.s(""),    # const-string v0..v2
                                0x3024, r.t("[Ljava/lang/String;"), 0x0210,               # filled-new-array {v0,v1,v2}
                                0x000c, 0x0011]}                                         # move-result-object v0; return-object v0
stop = {"registers": 1, "ins": 1, "outs": 0, "insns": lambda r: [0x000e]}
synth = {"registers": 7, "ins": 3, "outs": 4,     # v4 this, v5 the request, v6 the callback
         "refs": [("m", start), ("m", audio), ("m", done), ("t", "[B")],
         "insns": lambda r: [0x0013, 16000, 0x2112, 0x1212,               # v0 16000, v1 2, v2 1
                             0x4072, r.m(start), 0x2106,                  # cb.start(v0, v1, v2)
                             0x0313, 3200, 0x3023, r.t("[B"), 0x0112,     # v3 3200, v0 new byte[v3], v1 0
                             0x4072, r.m(audio), 0x3106,                  # cb.audioAvailable(v0, v1, v3)
                             0x1072, r.m(done), 0x0006,                   # cb.done()
                             0x000e]}
BUNDLE, LIST, ECB = "Landroid/os/Bundle;", "Ljava/util/ArrayList;", "Landroid/speech/RecognitionService$Callback;"
HEARD, KEY = "heard by the test", "results_recognition"
m_bundle, m_list = (BUNDLE, "<init>", ("V", ())), (LIST, "<init>", ("V", ()))
m_add = (LIST, "add", ("Z", ("Ljava/lang/Object;",)))
m_put = (BUNDLE, "putStringArrayList", ("V", ("Ljava/lang/String;", LIST)))
m_results = (ECB, "results", ("V", (BUNDLE,)))
listen = {"registers": 6, "ins": 3, "outs": 3,    # v3 this, v4 the intent, v5 the callback
          "refs": [("t", BUNDLE), ("t", LIST), ("s", HEARD), ("s", KEY),
                   ("m", m_bundle), ("m", m_list), ("m", m_add), ("m", m_put), ("m", m_results)],
          "insns": lambda r: [0x0022, r.t(BUNDLE), 0x1070, r.m(m_bundle), 0x0000,   # v0 new Bundle()
                              0x0122, r.t(LIST), 0x1070, r.m(m_list), 0x0001,       # v1 new ArrayList()
                              0x021a, r.s(HEARD), 0x206e, r.m(m_add), 0x0021,       # v1.add("heard by the test")
                              0x021a, r.s(KEY), 0x306e, r.m(m_put), 0x0120,         # v0.putStringArrayList(KEY, v1)
                              0x206e, r.m(m_results), 0x0005,                       # cb.results(v0)
                              0x000e]}
nothing = {"registers": 2, "ins": 2, "outs": 0, "insns": lambda r: [0x000e]}
CLASSES = [{"name": "Lorg/modus_lisp/TestEar;", "super": "Landroid/speech/RecognitionService;",
            "methods": [("onStartListening", "V", ["Landroid/content/Intent;", ECB], PROTECTED, listen),
                        ("onCancel", "V", [ECB], PROTECTED, nothing),
                        ("onStopListening", "V", [ECB], PROTECTED, nothing)]},
           {"name": "Lorg/modus_lisp/TestTts;", "super": "Landroid/speech/tts/TextToSpeechService;",
            "methods": [("onIsLanguageAvailable", "I", S3, PROTECTED, zero),
                        ("onLoadLanguage", "I", S3, PROTECTED, zero),
                        ("onGetLanguage", "[Ljava/lang/String;", [], PROTECTED, language),
                        ("onStop", "V", [], PROTECTED, stop),
                        ("onSynthesizeText", "V", ["Landroid/speech/tts/SynthesisRequest;", CB], PROTECTED, synth)]}]
open(sys.argv[1], "wb").write(dex(CLASSES))
PY

"$ANDROID_BUILD_TOOLS/aapt2" link -o "$W/base.apk" --manifest "$W/AndroidManifest.xml" -I "$ANDROID_JAR"
(cd "$W/apk" && python3 -c "import zipfile; z = zipfile.ZipFile('$W/base.apk', 'a', zipfile.ZIP_DEFLATED); z.write('classes.dex'); z.close()")
"$ANDROID_BUILD_TOOLS/zipalign" -f 4 "$W/base.apk" "$W/aligned.apk"
"$ANDROID_BUILD_TOOLS/apksigner" sign --ks "$KS" --ks-pass pass:android --ks-key-alias modus \
  --out "$OUT" "$W/aligned.apk"
echo "wrote $OUT ($(wc -c < "$OUT") bytes)"
