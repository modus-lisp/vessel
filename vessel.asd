;;;; vessel.asd — vessel's tests.
;;;;
;;;; vessel is not loaded as a system.  kiln loads its files one at a time into the
;;;; image it is building -- src/app.lisp and a platform file for a phone,
;;;; src/wm-desktop.lisp for the desktop, the zero-*.lisp files for the board -- and
;;;; no image wants all of them.  So the "vessel" system has no components; it exists
;;;; so that (asdf:test-system "vessel"), which is bin/test, has somewhere to start.

(defsystem "vessel"
  :description "What runs in a modus-lisp image: the device app, kiln's desktop, and the per-device glue (phones, the Raspberry Pi Zero 2 W, a 68k Macintosh)."
  :author "ynniv"
  :license "MIT"
  :in-order-to ((test-op (test-op "vessel/test"))))

(defsystem "vessel/test"
  :description "vessel's offline tests: the event log (src/klog.lisp), with no relay."
  :depends-on ("cl-nostr")
  ;; test/klog-test.lisp is a script of checks that run as it loads; it signals an error
  ;; if any failed, because test-op ignores what PERFORM returns.  The other tests need
  ;; a relay (test/klog-live.lisp) or a 68k toolchain and qemu (test/mac68k-unlzma/run.sh)
  ;; and are run by hand.
  :perform (test-op (o c) (load (system-relative-pathname c "test/klog-test.lisp"))))
