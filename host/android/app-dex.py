#!/usr/bin/env python3
# app-dex.py FILE -- write the app's classes.dex: the classes Android must find in the app itself, each a framework
# class's subclass whose methods are the launcher's C (modus-launcher.c registers them).  Their only code is the
# constructor, the superclass's called.  Written here, not compiled from Java, so building the app needs no JDK (as
# handler-dex.py; dexfile.py writes it).
#
#   org.modus_lisp.Picker extends android.app.Activity
#       native onCreate(Bundle); native onActivityResult(int, int, Intent);
#       native onRequestPermissionsResult(int, String[], int[])
#     An activity's result reaches only the activity that asked for it, and the app's own activity is
#     android.app.NativeActivity, whose onActivityResult is Java's.  So the image starts this one (an intent whose
#     extra "modus.intent" is the intent to ask with, and "modus.id" the listener the answer goes to); the launcher
#     asks, then hands the answer back as that listener's onActivityResult(request, result, data, picker), and the
#     image finishes the picker when it is done with the answer.  Permissions asked for at run time ("modus.permissions")
#     answer the same way, as onRequestPermissionsResult; a notification tapped ("modus.notified") as onNotified.
#     It loads the launcher's library itself, whose JNI_OnLoad registers these natives: in a process the app's
#     activity did not start (a notification tapped after it went) there is nothing else to.
#
#   org.modus_lisp.MediaCallback extends android.media.session.MediaSession$Callback
#       int id; native onPlay(), onPause(), onStop(), onSkipToNext(), onSkipToPrevious(), onSeekTo(long)
#     A media session's buttons: each call becomes listener ID's call of the same name.  (An abstract class, which
#     the JNI bridge's proxies -- interfaces only -- cannot stand in for.)
#
#   org.modus_lisp.GattCallback extends android.bluetooth.BluetoothGattCallback
#   org.modus_lisp.GattServerCallback extends android.bluetooth.BluetoothGattServerCallback (BluetoothGattServer server)
#   org.modus_lisp.ScanCallback extends android.bluetooth.le.ScanCallback
#   org.modus_lisp.AdvertiseCallback extends android.bluetooth.le.AdvertiseCallback
#       int id; native the calls Bluetooth LE's links need (modus-launcher.c's ble_*)
#     Bluetooth LE's callbacks, abstract classes too.  Each call becomes listener ID's, its device an address, not
#     the object; the server's requests are answered in the launcher at once (field server), as the remote waits.
import sys
from dexfile import dex, PROTECTED, PUBLIC, STATIC, CONSTRUCTOR

G, C = "Landroid/bluetooth/BluetoothGatt;", "Landroid/bluetooth/BluetoothGattCharacteristic;"
D, DEV = "Landroid/bluetooth/BluetoothGattDescriptor;", "Landroid/bluetooth/BluetoothDevice;"

# static { System.loadLibrary("modusapp"); } -- the launcher's JNI_OnLoad registers the natives, so a Picker made in a
# process the app's activity has not started (a notification tapped after the process went) has them too
LOAD = ("Ljava/lang/System;", "loadLibrary", ("V", ("Ljava/lang/String;",)))
clinit = {"registers": 1, "ins": 0, "outs": 1, "refs": [("s", "modusapp"), ("m", LOAD)],
          "insns": lambda r: [0x001a, r.s("modusapp"), 0x1071, r.m(LOAD), 0x0000, 0x000e]}

CLASSES = [
    {"name": "Lorg/modus_lisp/Picker;", "super": "Landroid/app/Activity;", "fields": [],
     "methods": [("<clinit>", "V", [], STATIC | CONSTRUCTOR, clinit)],
     "natives": [("onCreate", "V", ["Landroid/os/Bundle;"], PROTECTED),
                 ("onActivityResult", "V", ["I", "I", "Landroid/content/Intent;"], PROTECTED),
                 ("onRequestPermissionsResult", "V", ["I", "[Ljava/lang/String;", "[I"], PUBLIC)]},
    {"name": "Lorg/modus_lisp/MediaCallback;", "super": "Landroid/media/session/MediaSession$Callback;",
     "fields": [("id", "I")],
     "natives": [(m, "V", [], PUBLIC) for m in ("onPlay", "onPause", "onStop", "onSkipToNext", "onSkipToPrevious")]
                + [("onSeekTo", "V", ["J"], PUBLIC)]},
    {"name": "Lorg/modus_lisp/GattCallback;", "super": "Landroid/bluetooth/BluetoothGattCallback;",
     "fields": [("id", "I")],
     "natives": [("onConnectionStateChange", "V", [G, "I", "I"], PUBLIC),
                 ("onServicesDiscovered", "V", [G, "I"], PUBLIC),
                 ("onMtuChanged", "V", [G, "I", "I"], PUBLIC),
                 ("onDescriptorWrite", "V", [G, D, "I"], PUBLIC),
                 ("onCharacteristicWrite", "V", [G, C, "I"], PUBLIC),
                 ("onCharacteristicChanged", "V", [G, C], PUBLIC),          # before Android 13
                 ("onCharacteristicChanged", "V", [G, C, "[B"], PUBLIC)]},
    {"name": "Lorg/modus_lisp/GattServerCallback;", "super": "Landroid/bluetooth/BluetoothGattServerCallback;",
     "fields": [("id", "I"), ("server", "Landroid/bluetooth/BluetoothGattServer;")],
     "natives": [("onConnectionStateChange", "V", [DEV, "I", "I"], PUBLIC),
                 ("onServiceAdded", "V", ["I", "Landroid/bluetooth/BluetoothGattService;"], PUBLIC),
                 ("onMtuChanged", "V", [DEV, "I"], PUBLIC),
                 ("onNotificationSent", "V", [DEV, "I"], PUBLIC),
                 ("onCharacteristicReadRequest", "V", [DEV, "I", "I", C], PUBLIC),
                 ("onDescriptorReadRequest", "V", [DEV, "I", "I", D], PUBLIC),
                 ("onCharacteristicWriteRequest", "V", [DEV, "I", C, "Z", "Z", "I", "[B"], PUBLIC),
                 ("onDescriptorWriteRequest", "V", [DEV, "I", D, "Z", "Z", "I", "[B"], PUBLIC)]},
    {"name": "Lorg/modus_lisp/ScanCallback;", "super": "Landroid/bluetooth/le/ScanCallback;",
     "fields": [("id", "I")],
     "natives": [("onScanResult", "V", ["I", "Landroid/bluetooth/le/ScanResult;"], PUBLIC),
                 ("onScanFailed", "V", ["I"], PUBLIC)]},
    {"name": "Lorg/modus_lisp/AdvertiseCallback;", "super": "Landroid/bluetooth/le/AdvertiseCallback;",
     "fields": [("id", "I")],
     "natives": [("onStartSuccess", "V", ["Landroid/bluetooth/le/AdvertiseSettings;"], PUBLIC),
                 ("onStartFailure", "V", ["I"], PUBLIC)]},
]

open(sys.argv[1], "wb").write(dex(CLASSES))
