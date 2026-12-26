;;;; pc-hda.lisp -- Intel High Definition Audio on the bare x64 desk: the speaker of app.lisp's
;;;; pseudo-syscalls 1010-1012 (open, write, queued), so Media's films and the mixer are heard.
;;;;
;;;; HD Audio is one controller (PCI class 04:03) and codecs on its link.  The T420's controller is
;;;; the 6-series PCH's (8086:1C20, a Conexant CX20590 codec), the 2010 MacBook Air's NVIDIA's MCP89
;;;; (a Cirrus CS4206); QEMU's intel-hda with hda-output is where this was written.  The controller
;;;; carries the commands ("verbs") to the codecs through two rings, CORB out and RIRB back, and the
;;;; samples through a stream: a list of buffers (the BDL) the controller walks round and round by
;;;; DMA, at the rate the format says.
;;;;
;;;; THE CODEC is found, not known: its audio function group's widgets are read, the output pins
;;;; that go somewhere (speaker, headphones, line out) taken, and from each a path back to a
;;;; converter (a DAC) through mixers and selectors -- each amplifier on it unmuted at 0 dB, each
;;;; selector set, the pin's output and its external amplifier (EAPD) on.  Every pin plays; there is
;;;; no headphone switching yet.  A codec that needs more than that (the Cirrus's GPIO amplifier) is
;;;; told so in *HDA-QUIRKS*.
;;;;
;;;; THE SAMPLES: the desk's mixer writes mono 16-bit at 48 kHz; the stream is stereo 16-bit at
;;;; 48 kHz, each sample written to both sides.  The ring is 128 KB (683 ms); what has been played
;;;; is cleared behind the controller's position each time the desk asks how much is queued (every
;;;; frame), so a desk that falls behind plays silence, not the last half second again.  Nothing
;;;; interrupts: the controller's position (LPIB) is read.
;;;;
;;;; MEMORY.  The controller reads by physical address, and x64 RAM is identity-mapped, so the rings,
;;;; the BDL and the samples are 256 KB at #x0F500000 (t420-x64.lisp *PC-FIXED-RANGES*: free on
;;;; every map seen, and untouched by the running desk -- checked on the T420 2026-12-20):
;;;;   +0x0000 CORB (256 x 4)   +0x0800 RIRB (256 x 8)   +0x1000 BDL (4 x 16)
;;;;   +0x10000 the samples, 128 KB, four BDL entries of 32 KB
;;;; x64 only.

(in-package :cl-user)

(defconstant +hda-area+ #x0F500000)
(defconstant +hda-ring+ (+ +hda-area+ #x10000))
(defconstant +hda-ring-bytes+ #x20000)

(defvar *hda* nil "The controller in use: a plist (:bdf :base :sd :codec :pins :dacs ...), or NIL.")
(defvar *hda-tried* nil)
(defvar *hda-log* nil "What the last open found, newest first: strings.")
(defvar *hda-written* 0 "Bytes of samples written into the ring, ever.")
(defvar *hda-played* 0 "Bytes the controller has played, ever (LPIB followed round the ring).")
(defvar *hda-lpib* 0)
(defvar *hda-channels* 1 "What the desk writes: 1 mono (both sides), 2 stereo interleaved.")
(defvar *hda-underruns* 0)

(defun %hda-note (fmt &rest args)
  (let ((s (apply #'format nil fmt args)))
    (push s *hda-log*)
    (when (fboundp 't4-log) (funcall 't4-log "audio: ~a" s))))

;;; ---- registers -----------------------------------------------------------------------------------
;;; Sized accesses: HD Audio's registers are 8, 16 and 32 bits, several to a dword, and some of the
;;; neighbours are write-1-to-clear -- a dword read-modify-write would clear them, or (QEMU) not
;;; reach a register that is not the dword's first.

(defun %hda-r8 (o) (mem-ref (+ (getf *hda* :base) o) :u8))
(defun %hda-r16 (o) (mem-ref (+ (getf *hda* :base) o) :u16))
(defun %hda-r32 (o) (mem-ref (+ (getf *hda* :base) o) :u32))
(defun %hda-w8 (o v) (setf (mem-ref (+ (getf *hda* :base) o) :u8) (logand v #xFF)))
(defun %hda-w16 (o v) (setf (mem-ref (+ (getf *hda* :base) o) :u16) (logand v #xFFFF)))
(defun %hda-w32 (o v) (setf (mem-ref (+ (getf *hda* :base) o) :u32) (logand v #xFFFFFFFF)))

(defun %hda-ms (n)
  "Wait about N milliseconds."
  (let ((end (+ (get-internal-real-time) (ceiling (* n internal-time-units-per-second) 1000))))
    (loop while (< (get-internal-real-time) end))))

(defun %hda-until (ms test)
  "Poll TEST until it is true or MS milliseconds pass: its last value."
  (let ((end (+ (get-internal-real-time) (ceiling (* ms internal-time-units-per-second) 1000))))
    (loop (let ((v (funcall test)))
            (when (or v (>= (get-internal-real-time) end)) (return v))))))

;;; ---- the controller ------------------------------------------------------------------------------

(defun %hda-find ()
  "Every HD Audio controller on the PCI bus: (bus dev fn vendor:device) each.  Class 04:03; and Intel's of
   class 04:01, which is the same controller where the firmware has turned its sound processor on (an
   AC'97 one of that class has I/O registers, not memory)."
  (let ((hda nil) (dsp nil) (rd #'modus-int::pci-config-read))
    (dotimes (bus 256)
      (dotimes (dev 32)
        (unless (= (logand (funcall rd bus dev 0 0) #xFFFF) #xFFFF)
          (dotimes (fn (if (logbitp 23 (funcall rd bus dev 0 #x0C)) 8 1))
            (let ((id (funcall rd bus dev fn 0)))
              (unless (or (= (logand id #xFFFF) #xFFFF) (zerop id))
                (let ((class (ash (funcall rd bus dev fn 8) -16)) (here (list bus dev fn id)))
                  (cond ((= class #x0403) (push here hda))
                        ((and (= class #x0401) (= (logand id #xFFFF) #x8086) (not (logbitp 0 (funcall rd bus dev fn #x10))))
                         (push here dsp))))))))))
    (append (nreverse hda) (nreverse dsp))))

(defun %hda-pci-setup (bus dev fn id)
  "Memory and bus mastering on; the controller's DMA made coherent with the CPU's caches where the
   chipset needs telling (NVIDIA's, as Linux's hda_intel does).  BAR0's address."
  (let ((cmd (modus-int::pci-config-read bus dev fn 4)))
    (modus-int::pci-config-write bus dev fn 4 (logior (logand cmd #xFFFF) 6)))
  (when (= (logand id #xFFFF) #x10DE)
    ;; NVIDIA: snoop the CPU's caches (TRANSREG #x4E: coherence bits; ISTRM/OSTRM #x4C/#x4D bit 0)
    (let ((w (modus-int::pci-config-read bus dev fn #x4C)))
      (modus-int::pci-config-write bus dev fn #x4C
                                   (logior (logand w (lognot #x00FF0000)) (ash #x0F 16) #x0101))))
  (when (= (logand id #xFFFF) #x8086)
    ;; Intel: traffic class 0 (TCSEL, #x44 bits 2:0; Linux's hda_intel, "or no sound / pops"); and
    ;; on the PCHs (not the older ICHs, whose #x78 is something else) DEVC's no-snoop bit (11)
    ;; cleared: with it set the controller read the ring from RAM while the samples sat in the
    ;; CPU's cache, and the T420 (Cougar Point, 1C20) played nothing
    (let ((w (modus-int::pci-config-read bus dev fn #x44)))
      (modus-int::pci-config-write bus dev fn #x44 (logand w (lognot 7))))
    (unless (member (ash id -16) '(#x2668 #x269A #x27D8 #x284B #x293E #x293F #x3A3E #x3A6E))
      (let ((w (modus-int::pci-config-read bus dev fn #x78)))
        (when (logbitp 11 w)
          (modus-int::pci-config-write bus dev fn #x78 (logand w (lognot #x800)))
          (%hda-note "snooping on (DEVC was ~8,'0x)" w)))))
  (let ((lo (modus-int::pci-config-read bus dev fn #x10)))
    (if (= (logand lo 6) 4)
        (logior (logand lo (lognot #xF)) (ash (modus-int::pci-config-read bus dev fn #x14) 32))
        (logand lo (lognot #xF)))))

(defun %hda-reset ()
  "Controller reset, then out of it; the codecs present (STATESTS), or 0."
  (%hda-w32 #x08 0)
  (%hda-until 100 (lambda () (zerop (logand (%hda-r32 #x08) 1))))
  (%hda-ms 1)
  (%hda-w32 #x08 1)
  (%hda-until 100 (lambda () (= 1 (logand (%hda-r32 #x08) 1))))
  (%hda-ms 2)                                   ; codecs ask for an address within 521 us
  (let ((s (%hda-until 50 (lambda () (let ((v (%hda-r16 #x0E))) (and (/= v 0) v))))))
    (or s 0)))

(defun %hda-rings ()
  "CORB and RIRB at +0 and +0x800 of the area, 256 entries each, running."
  (%hda-w8 #x4C 0) (%hda-w8 #x5C 0)                       ; both DMA engines off
  (%hda-until 10 (lambda () (and (zerop (logand (%hda-r8 #x4C) 2)) (zerop (logand (%hda-r8 #x5C) 2)))))
  (loop for a from +hda-area+ below (+ +hda-area+ #x1000) by 4 do (setf (mem-ref a :u32) 0))
  (%hda-w32 #x40 +hda-area+) (%hda-w32 #x44 0)
  (%hda-w8 #x4E (logior (logand (%hda-r8 #x4E) #xF0) 2))   ; 256 entries
  (%hda-w16 #x4A #x8000)                                  ; read pointer reset ...
  (%hda-until 10 (lambda () (logbitp 15 (%hda-r16 #x4A))))
  (%hda-w16 #x4A 0)                                       ; ... and out of it
  (%hda-until 10 (lambda () (not (logbitp 15 (%hda-r16 #x4A)))))
  (%hda-w16 #x48 0)
  (%hda-w32 #x50 (+ +hda-area+ #x800)) (%hda-w32 #x54 0)
  (%hda-w8 #x5E (logior (logand (%hda-r8 #x5E) #xF0) 2))
  (%hda-w16 #x58 #x8000)                                  ; write pointer reset
  (%hda-w16 #x5A 1)                                       ; RINTCNT
  ;; RIRB running (bit 1) with its response flag raised (bit 0): QEMU's controller stops after
  ;; RINTCNT responses until the flag is cleared, and raises it only with this bit; the controller's
  ;; interrupt (INTCTL) stays off, so nothing is delivered -- the flag is cleared after each answer
  (%hda-w8 #x4C 2) (%hda-w8 #x5C 3)
  (setf (getf *hda* :rirb-seen) 0)
  t)

(defun %hda-verb (cad nid verb payload)
  "One command to codec CAD's node NID, its response or NIL.  VERB #x2/#x3 (4-bit, a 16-bit
   payload) or #x700.. (12-bit, an 8-bit payload)."
  (let* ((cmd (logior (ash cad 28) (ash nid 20)
                      (if (< verb #x10) (logior (ash verb 16) (logand payload #xFFFF))
                          (logior (ash verb 8) (logand payload #xFF)))))
         (wp (logand (1+ (%hda-r16 #x48)) #xFF))
         (want (logand (1+ (getf *hda* :rirb-seen)) #xFF)))
    (setf (mem-ref (+ +hda-area+ (* 4 wp)) :u32) cmd)
    (%hda-w16 #x48 wp)
    (when (%hda-until 20 (lambda () (= (logand (%hda-r16 #x58) #xFF) want)))
      (setf (getf *hda* :rirb-seen) want)
      (%hda-w8 #x5D 5)                                    ; RIRBSTS: clear
      (mem-ref (+ +hda-area+ #x800 (* 8 want)) :u32))))

(defun %hda-param (cad nid p) (or (%hda-verb cad nid #xF00 p) 0))

;;; ---- the codec -----------------------------------------------------------------------------------

(defun %hda-conns (cad nid)
  "NID's connection list: the nodes it can take from."
  (let* ((len (%hda-param cad nid #x0E)) (long (logbitp 7 len)) (n (logand len #x7F)) (out nil))
    (loop for i from 0 below n by (if long 2 4)
          do (let ((r (or (%hda-verb cad nid #xF02 i) 0)))
               (dotimes (k (if long 2 4))
                 (when (< (+ i k) n)
                   (let ((e (if long (logand (ash r (* -16 k)) #xFFFF) (logand (ash r (* -8 k)) #xFF))))
                     ;; a range (bit 15 or 7): every node from the last to this one
                     (if (and out (logbitp (if long 15 7) e))
                         (loop for x from (1+ (first out)) to (logand e (if long #x7FFF #x7F)) do (push x out))
                         (push e out)))))))
    (nreverse out)))

(defun %hda-widgets (cad)
  "The audio function group's node and its widgets: (afg . ((nid type caps) ...))."
  (let* ((sub (%hda-param cad 0 #x04)) (start (ash sub -16)) (n (logand sub #xFF)))
    (loop for fg from start below (+ start n)
          when (= 1 (logand (%hda-param cad fg #x05) #xFF))
            do (let* ((ws (%hda-param cad fg #x04)) (w0 (ash ws -16)) (wn (logand ws #xFF)))
                 (return (cons fg (loop for nid from w0 below (+ w0 wn)
                                        collect (let ((caps (%hda-param cad nid #x09)))
                                                  (list nid (logand (ash caps -20) #xF) caps)))))))))

(defun %hda-path (cad widgets pin)
  "A path from PIN back to a DAC: (pin ... dac) with, for each step, which connection it takes --
   ((nid . index) ...) -- breadth first, so the shortest."
  (let ((type (lambda (nid) (second (assoc nid widgets)))) (queue (list (list (cons pin nil)))) (seen nil))
    (loop while queue
          do (let* ((path (pop queue)) (nid (car (first path))))
               (if (eql (funcall type nid) 0)
                   (return-from %hda-path (reverse path))
                   (loop for c in (%hda-conns cad nid) for i from 0
                         unless (or (member c seen) (not (member (funcall type c) '(0 2 3))))
                           do (push c seen)
                              (setf queue (append queue (list (cons (cons c nil)
                                                                    (cons (cons nid i) (rest path)))))))))))
  nil)

(defun %hda-amp-0db (cad nid out-p index)
  "NID's output (OUT-P) or input INDEX amplifier unmuted at 0 dB (its offset), both sides."
  (let* ((caps (%hda-param cad nid (if out-p #x12 #x0D)))
         (caps (if (zerop caps) (%hda-param cad (getf *hda* :afg) (if out-p #x12 #x0D)) caps))
         (gain (logand caps #x7F)))
    (%hda-verb cad nid 3 (logior (if out-p #x8000 #x4000) #x3000 (ash (logand index #xF) 8) gain))))

;; Cirrus CS4206/CS4207 (the 2009-2011 Macs): Linux's sound/hda/codecs/cirrus/cs420x.c.  Its pin
;; configurations from Apple's firmware are wrong on some, and the speaker amplifier and the
;; headphone amplifier are each on one of the codec's GPIOs, off until set.
(defparameter *hda-cs420x-mbp55-pins*
  '((#x09 . #x012b4030) (#x0a . #x90100121) (#x0b . #x90100120) (#x0c . #x400000f0)
    (#x0d . #x90a00110) (#x0e . #x400000f0) (#x0f . #x400000f0) (#x10 . #x014be040)
    (#x12 . #x400000f0) (#x15 . #x400000f0)))

(defparameter *hda-quirks*
  ;; (codec vendor:device  controller subsystems (device:vendor, as :SSID) or T for any
  ;;  pin configurations  GPIO bits to drive high)
  `((#x10134206 (#x0D9410DE #xCB7910DE #xCB8910DE) ,*hda-cs420x-mbp55-pins* #x0A) ; MBA 3,x, MBP 5,5/7,1
    (#x10134207 (#x0D9410DE #xCB7910DE #xCB8910DE) ,*hda-cs420x-mbp55-pins* #x0A)
    (#x10134206 t nil #x0C)                       ; other Apple: GPIO2 headphones, GPIO3 speakers
    (#x10134207 t nil #x0C)))

(defun %hda-quirk (vid)
  (find-if (lambda (q) (and (= (first q) vid)
                            (or (eq (second q) t) (member (getf *hda* :ssid) (second q)))))
           *hda-quirks*))

(defun %hda-quirk-early (cad afg vid)
  "Before the walk: the quirk's pin configurations, and for a Cirrus 420x its vendor widget's
   set-up (cs420x.c's cs_coef_init_verbs: DAC soft ramp, mute on FIFO error, high-pass)."
  (declare (ignorable afg))
  (let ((q (%hda-quirk vid)))
    (when q
      (%hda-note "codec ~8,'0x on ~8,'0x: its quirk" vid (getf *hda* :ssid))
      (dolist (pc (third q))
        (dotimes (b 4)                                    ; 71C..71F: the configuration's bytes
          (%hda-verb cad (car pc) (+ #x71C b) (logand (ash (cdr pc) (* -8 b)) #xFF))))
      (when (member vid '(#x10134206 #x10134207))
        (%hda-verb cad #x11 #x703 1)                      ; processing on
        (%hda-verb cad #x11 5 3) (%hda-verb cad #x11 4 #x146A)   ; DAC config
        (%hda-verb cad #x11 5 2) (%hda-verb cad #x11 4 #x000A))) ; ADC soft ramp
    q))

(defun %hda-quirk-gpio (cad afg q)
  "After the paths: the quirk's GPIO amplifiers on (mask, direction, data)."
  (let ((bits (fourth q)))
    (when (and bits (plusp bits))
      (%hda-verb cad afg #x716 bits) (%hda-verb cad afg #x717 bits) (%hda-verb cad afg #x715 bits))))

(defun %hda-codec-setup (cad tag)
  "Codec CAD's outputs through to stream TAG: the pins playing, their paths, the DACs.  The DACs."
  (let* ((afg+ (%hda-widgets cad)) (afg (car afg+)) (widgets (cdr afg+)) (dacs nil)
         (vid (%hda-param cad 0 0)) (quirk nil))
    (unless afg (%hda-note "codec ~d: no audio function group" cad) (return-from %hda-codec-setup nil))
    (setf (getf *hda* :afg) afg)
    (%hda-verb cad afg #x705 0)                           ; the group to D0
    (%hda-ms 10)
    (%hda-note "codec ~d: ~8,'0x, ~d widgets" cad vid (length widgets))
    (setf quirk (%hda-quirk-early cad afg vid))
    (dolist (w widgets)
      (when (logbitp 10 (third w)) (%hda-verb cad (first w) #x705 0)))   ; each to D0
    (dolist (w widgets)
      (when (= (second w) 4)
        (let* ((nid (first w)) (cfg (or (%hda-verb cad nid #xF1C 0) 0))
               (conn (ash cfg -30)) (device (logand (ash cfg -20) #xF))
               (pcaps (%hda-param cad nid #x0C)))
          (when (and (/= conn 1) (member device '(0 1 2)) (logbitp 4 pcaps))   ; an output pin, wired
            (let ((path (%hda-path cad widgets nid)))
              (cond
                ((null path) (%hda-note "pin ~x (~[line out~;speaker~;headphones~]): no way to a DAC" nid device))
                (t
                 (%hda-note "pin ~x (~[line out~;speaker~;headphones~]) <- ~{~x~^ <- ~}" nid device (mapcar #'car path))
                 ;; each step: its selection, its input amplifier at that index, its output amplifier
                 (loop for (n . idx) in path
                       for type = (second (assoc n widgets))
                       do (when (and idx (> (length (%hda-conns cad n)) 1) (/= type 2))
                            (%hda-verb cad n #x701 idx))
                          (when idx (%hda-amp-0db cad n nil idx))
                          (%hda-amp-0db cad n t 0))
                 (%hda-verb cad nid #x707 (logior #x40 (if (= device 2) #x80 0)))
                 (when (logbitp 16 pcaps) (%hda-verb cad nid #x70C 2))           ; EAPD
                 (pushnew (car (car (last path))) dacs))))))))
    ;; and every pin's external amplifier on, as Linux's Conexant code does: an older codec's one
    ;; EAPD can sit on a pin that is not the speaker's
    (dolist (w widgets)
      (when (and (= (second w) 4) (logbitp 16 (%hda-param cad (first w) #x0C)))
        (%hda-verb cad (first w) #x70C 2)))
    (dolist (d dacs)
      (%hda-verb cad d #x706 (ash tag 4))                 ; stream TAG, channel 0 (and 1)
      (%hda-verb cad d 2 #x0011))                          ; 48 kHz, 16 bits, 2 channels
    (when quirk (%hda-quirk-gpio cad afg quirk))
    dacs))

;;; ---- the stream ----------------------------------------------------------------------------------

(defun %hda-sd (o) (+ (getf *hda* :sd) o))

(defun %hda-stream-start (tag)
  "The first output stream: reset, its BDL over the ring (4 x 32 KB), the format, TAG, running."
  (let ((ctl (%hda-sd 0)))
    (%hda-w8 ctl 0)
    (%hda-until 10 (lambda () (zerop (logand (%hda-r8 ctl) 2))))
    (%hda-w8 ctl 1)
    (%hda-until 10 (lambda () (logbitp 0 (%hda-r8 ctl))))
    (%hda-w8 ctl 0)
    (%hda-until 10 (lambda () (zerop (logand (%hda-r8 ctl) 1))))
    (loop for a from +hda-ring+ below (+ +hda-ring+ +hda-ring-bytes+) by 4 do (setf (mem-ref a :u32) 0))
    (let ((bdl (+ +hda-area+ #x1000)) (piece (floor +hda-ring-bytes+ 4)))
      (dotimes (i 4)
        (let ((e (+ bdl (* 16 i))))
          (setf (mem-ref e :u32) (+ +hda-ring+ (* i piece)) (mem-ref (+ e 4) :u32) 0
                (mem-ref (+ e 8) :u32) piece (mem-ref (+ e 12) :u32) 0)))
      (%hda-w32 (%hda-sd #x18) bdl) (%hda-w32 (%hda-sd #x1C) 0))
    (%hda-w32 (%hda-sd #x08) +hda-ring-bytes+)            ; CBL
    (%hda-w16 (%hda-sd #x0C) 3)                           ; LVI: 4 entries
    (%hda-w16 (%hda-sd #x12) #x0011)                      ; FMT
    (%hda-w8 (%hda-sd #x02) (ash tag 4))                  ; CTL bits 23:20: the stream's tag
    (%hda-w8 (%hda-sd #x03) #x1C)                         ; STS: clear
    (setf *hda-written* 0 *hda-played* 0 *hda-lpib* 0)
    (%hda-w8 ctl 2)                                       ; RUN
    t))

;;; ThinkPads: the embedded controller's MUTE gate (its register #x30, bit 6), which the mute button
;;; toggles by itself, with its LED; Linux's thinkpad_acpi.  Read and said, never changed: it is
;;; the person's switch.
(defun %hda-ec-wait (bit want)
  (loop repeat 100000 when (eq (logbitp bit (modus-int::io-in-byte #x66)) want) do (return t)))
(defun %hda-ec-read (addr)
  "The EC's byte at ADDR (ACPI's EC protocol on ports #x62/#x66), or NIL when it does not answer."
  (and (%hda-ec-wait 1 nil) (progn (modus-int::io-out-byte #x66 #x80) (%hda-ec-wait 1 nil))
       (progn (modus-int::io-out-byte #x62 addr) (%hda-ec-wait 0 t))
       (modus-int::io-in-byte #x62)))
(defun %hda-thinkpad-note ()
  (when (= (logand (or (getf *hda* :ssid) 0) #xFFFF) #x17AA)
    (let ((a (ignore-errors (%hda-ec-read #x30))))
      (cond ((null a) (%hda-note "ThinkPad: the EC did not answer"))
            ((logbitp 6 a) (%hda-note "ThinkPad: MUTED by the mute button (EC #x30 = ~2,'0x) -- press it" a))
            (t (%hda-note "ThinkPad: not muted (EC #x30 = ~2,'0x)" a))))))

(defun %hda-open-at (bus dev fn id)
  "The controller at BUS:DEV.FN with its codecs set up and the stream running: true, or NIL when it has
   nothing to play through (a graphics card's, whose outputs are its monitors')."
  (let ((bar (%hda-pci-setup bus dev fn id)))
    (when (or (zerop bar)
              (and (> bar #xFFFFFFFF) (not (and (fboundp '%px-map-high) (funcall '%px-map-high bar #x4000)))))
      (%hda-note "~8,'0x at ~d:~d.~d: its registers cannot be reached" id bus dev fn)
      (return-from %hda-open-at nil))
    (setq *hda* (list :bdf (list bus dev fn) :id id
                      :ssid (modus-int::pci-config-read bus dev fn #x2C)
                      :base (modus-int::pc-mmio-map bar #x4000)))
    (let* ((codecs (%hda-reset)) (gcap (%hda-r16 0))
           (iss (logand (ash gcap -8) #xF)) (oss (logand (ash gcap -12) #xF)))
      (%hda-note "~8,'0x at ~d:~d.~d, codecs ~b, ~d out streams" id bus dev fn codecs oss)
      (setf (getf *hda* :sd) (+ #x80 (* #x20 iss)))
      (cond
        ((or (zerop codecs) (zerop oss)) (%hda-note "nothing to play through") nil)
        (t (%hda-rings)
           (let ((dacs nil))
             (dotimes (cad 15)
               (when (logbitp cad codecs)
                 (setf dacs (append dacs (%hda-codec-setup cad 1)))))
             (setf (getf *hda* :dacs) dacs)
             (cond ((null dacs)
                    (%hda-note "no output path")
                    (%hda-w8 #x4C 0) (%hda-w8 #x5C 0) (%hda-ms 1)       ; its rings are the next one's
                    (%hda-w32 #x08 0)
                    nil)
                   (t (%hda-stream-start 1)
                      (%hda-thinkpad-note)
                      (setf (getf *hda* :running) t)))))))))

(defun hda-open (&optional (rate 48000) (channels 1))
  "The speaker: the first HD Audio controller with an output for one, its codecs set up, the stream
   running.  True when it is; once tried, a second call answers what the first found."
  (if *hda-tried*
      (and *hda* (getf *hda* :running))
      (progn
        (setq *hda-tried* t *hda-log* nil *hda-channels* (if (eql channels 2) 2 1))
        (unless (= rate 48000) (%hda-note "asked for ~d Hz: plays at 48000" rate))
        (let ((all (%hda-find)))
          (or (some (lambda (f) (apply #'%hda-open-at f)) all)
              (progn (unless all (%hda-note "no HD Audio controller")) (setq *hda* nil) nil))))))

;;; ---- the samples ---------------------------------------------------------------------------------

(defun %hda-follow ()
  "The controller's position followed round the ring: what it played since the last look is
   cleared (so a dry ring plays silence) and counted.  Bytes queued and not yet played."
  (let* ((lpib (logand (%hda-r32 (%hda-sd 4)) (1- +hda-ring-bytes+)))
         (d (mod (- lpib *hda-lpib*) +hda-ring-bytes+)))
    (when (> d 0)
      ;; clear behind it, a word at a time, round the end of the ring
      (let ((from *hda-lpib*))
        (dotimes (k (ash d -2))
          (setf (mem-ref (+ +hda-ring+ (logand (+ from (* 4 k)) (1- +hda-ring-bytes+))) :u32) 0)))
      (setq *hda-lpib* lpib *hda-played* (+ *hda-played* d)))
    (when (> *hda-played* *hda-written*)                   ; ran dry: start again where it plays
      (incf *hda-underruns*)
      (setq *hda-written* (+ *hda-played* 256)))
    (- *hda-written* *hda-played*)))

(defun hda-queued ()
  "Samples queued (the desk's count: mono samples, or stereo ones each side counted)."
  (if (and *hda* (getf *hda* :running))
      (let ((b (%hda-follow))) (if (= *hda-channels* 2) (ash b -1) (ash b -2)))
      0))

(defun hda-write (addr n)
  "N samples from ADDR (a SIMPLE-VECTOR of fixnums, (SIGNED-BYTE 16) values, as app.lisp hands
   them: one 8-byte word each, value << 1) into the ring after what is queued.  How many were
   taken: fewer when the ring is nearly full."
  (if (not (and *hda* (getf *hda* :running)))
      0
      (let* ((queued (%hda-follow))
             (room (- +hda-ring-bytes+ queued 4096))
             (per (if (= *hda-channels* 2) 2 4))           ; ring bytes a desk sample takes
             (take (max 0 (min n (floor room per))))
             (w *hda-written*) (mask (1- +hda-ring-bytes+)))
        (if (= *hda-channels* 2)
            (dotimes (i take)
              (setf (mem-ref (+ +hda-ring+ (logand (+ w (* 2 i)) mask)) :u16)
                    (logand (ash (mem-ref (+ addr (* 8 i)) :u32) -1) #xFFFF)))
            (dotimes (i take)
              (let* ((word (mem-ref (+ addr (* 8 i)) :u32))
                     (s (logand (ash word -1) #xFFFF)))
                (setf (mem-ref (+ +hda-ring+ (logand (+ w (* 4 i)) mask)) :u32)
                      (logior s (ash s 16))))))
        (setq *hda-written* (+ w (* per take)))
        take)))

(defun hda-stop ()
  "The stream stopped (the codecs keep their settings)."
  (when (and *hda* (getf *hda* :running))
    (%hda-w8 (%hda-sd 0) 0)
    (setf (getf *hda* :running) nil))
  nil)

;;; app.lisp's 1010-1012 on this desk (t420.lisp's %KILN-SYS asks *T4-AUDIO*)
(setq *t4-audio* (list :open 'hda-open :write 'hda-write :queued 'hda-queued))
