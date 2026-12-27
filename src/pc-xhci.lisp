;;;; pc-xhci.lisp -- USB keyboards and mice on a PC's xHCI controller: any PC from about 2012 on.
;;;;
;;;; The T420's USB is EHCI (t420-usb.lisp).  A newer PC has xHCI only, often no 8042 either, so
;;;; without this the desk boots to a screen nothing can reach.  The basics, polled like the EHCI
;;;; driver: every xHCI controller on the PCI bus is taken from the firmware, each root port with
;;;; something on it is reset and its device addressed, and every keyboard, mouse and other pointer (a
;;;; virtual machine's tablet, a touchscreen: pc-hid.lisp) is bound, eight a controller -- their reports go to
;;;; t420-usb.lisp's decoders, so the desk sees the same events.  Hubs are walked, hubs inside hubs.  The stick the desk was booted from is
;;;; pc-usb-disk.lisp's, a USB Ethernet adapter pc-usb-net.lisp's.  What is plugged in or
;;;; pulled out later is seen by looking at the ports (%PX-LOOK).
;;;;
;;;; THE CONTROLLER (xHCI 1.2).  Capability registers at BAR0: CAPLENGTH, HCSPARAMS1 (slots,
;;;; ports), HCSPARAMS2 (scratchpad pages), HCCPARAMS1 (64-byte contexts, extended capabilities),
;;;; DBOFF, RTSOFF.  It is told where its tables are -- the device context base array, the command
;;;; ring, one event ring -- and works from rings of 16-byte TRBs whose cycle bit says whose turn it
;;;; is.  Commands (Enable Slot, Address Device, Configure Endpoint, Evaluate Context) and transfers
;;;; are rung in by doorbell and answered on the event ring, which this file polls.
;;;;
;;;; MEMORY.  A controller reads its tables by physical address: 1 MB each (*PX-AREAS*), the first at
;;;; #x0F400000, RAM every UEFI map seen leaves conventional (QEMU's, the T420's) and nothing else of
;;;; the desk's uses -- past the net block's EHCI quarters.  x64 only: RAM is identity-mapped, VA = PA.
;;;;   +0x00000 DCBAA              +0x01000 command ring (64 TRBs)   +0x02000 event ring (256)
;;;;   +0x03000 ERST               +0x04000 scratchpad array         +0x08000 input context
;;;;   +0x10000 + slot*0x1000: the slot's device context (+0), EP0 ring (+0x800)
;;;;   +0x30800, +0x30C00: a USB Ethernet adapter's (pc-usb-net.lisp), its buffers +0x46000..+0x49000
;;;;   +0x31000..+0x39000: USB disks' (pc-usb-disk.lisp), their command and status blocks at +0x41800
;;;;   +0x39000 + k*0x400: the bound keyboards' and pointers' interrupt rings (k 0..7)
;;;;   +0x40000 control data (4 KB)  +0x41000 + k*64: their reports
;;;; and in the first controller's megabyte only:
;;;;   +0x50000..+0x60000 not this file's: OHCI controllers' schedules (pc-ohci.lisp)
;;;;   +0x60000..+0x80000 not this file's: UHCI controllers' schedules (pc-uhci.lisp)
;;;;   +0x80000 scratchpad pages (127 at most: +0xFF000 is t420-x64.lisp's argument blocks)
;;;;   +0xFF000 not this file's: t420-x64.lisp's blit and compare argument blocks
;;;; A PC can have several (a Ryzen board: the chipset's and the processor's), the keyboard on one and
;;;; the stick on another, so all are kept: *PX-ALL*, each a plist whose :ST is what it is in the
;;;; middle of (%PX-RINGS and the rest).  *PX* is the one being worked.

(in-package :cl-user)

(defparameter *px-areas* '(#x0F400000 #x0F600000 #x0F700000 #x0F800000 #x0F900000)
  "A megabyte each for the controllers, in the order taken.  Any but the first is used only where the
   firmware's memory map calls it free.")
(defvar *px* nil "The controller being worked: a plist (:st :n :bdf :base :ops :rt :db :ports :slots :ctx), or NIL.")
(defvar *px-all* nil "Every controller taken, in the order of their :N.")
(defvar *px-started* nil)
(defvar *px-log* nil "What bring-up said, newest first.")
(defvar *px-reports* (%t4u-counts))

;;; What a controller is in the middle of, in its :ST vector.
(defmacro %px-st (k) `(svref (second *px*) ,k))              ; :ST is the plist's first key
(defmacro %px-rings () '(%px-st 0))        ; producer rings: (address index cycle count) each
(defmacro %px-evt () '(%px-st 1))          ; (index . cycle) of the event ring's dequeue point
(defmacro %px-cmd-done () '(%px-st 2))     ; the last Command Completion: (code slot trb)
(defmacro %px-xfer-done () '(%px-st 3))    ; the last transfer event on a control endpoint: (code slot residual)
(defmacro %px-devices () '(%px-st 4))      ; devices addressed: plists (:hc :slot :port :speed :mps0 :id :name)
(defmacro %px-hid () '(%px-st 5))          ; the bound keyboards and pointers, as *T4U-HID*: (slot dci mps fields kind keys
                                           ; errors) or NIL each, KIND 0 a keyboard, 1 a boot mouse, 2 read by FIELDS
(defmacro %px-ctx-entries () '(%px-st 6))  ; per slot, the highest DCI configured: an alist
(defmacro %px-ep-handlers () '(%px-st 7))  ; events for endpoints other drivers own: ((slot . dci) . function of code and residual)
(defmacro %px-area () '(%px-st 8))
(defmacro %px-busy () '(%px-st 9))         ; somebody is taking events
(defmacro %px-lost () '(%px-st 10))        ; ports to enumerate, as *T4U-LOST*: ((hub's slot or 0, port) next-ms tries)
(defmacro %px-halted () '(%px-st 11))      ; places in %PX-HID whose endpoint stopped on an error
(defun %px-of (dev) "The controller DEV is on." (or (nth (getf dev :hc 0) *px-all*) *px*))

(defun %px-say (fmt &rest args)
  (let ((s (apply #'format nil fmt args)))
    (push s *px-log*)
    (when (fboundp 't4-log) (funcall 't4-log "xhci: ~A" s))
    s))

;;; ---- words ----------------------------------------------------------------------------------
;;; Every word the controller reads is written with one 32-bit store (%MMIO-WRITE32).
(defun %px-w (a v) (modus-int::%mmio-write32 a (logand v #xFFFFFFFF)))
(defun %px-r (a) (modus-int::%mmio-read32 a))
(defun %px-w64 (a v) (%px-w a (logand v #xFFFFFFFF)) (%px-w (+ a 4) (ash v -32)))
(defun %px-clear (a bytes) (loop for o from 0 below bytes by 4 do (%px-w (+ a o) 0)))
(defun %px-byte (a i) (mem-ref (+ a i) :u8))
(defun %px-u16 (a i) (logior (%px-byte a i) (ash (%px-byte a (+ i 1)) 8)))

(defun %px-va (off) (+ (%px-area) off))
(defun %px-dcbaa () (%px-va #x0000))
(defun %px-cmd-ring () (%px-va #x1000))
(defun %px-evt-ring () (%px-va #x2000))
(defun %px-erst () (%px-va #x3000))
(defun %px-spa () (%px-va #x4000))
(defun %px-input () (%px-va #x8000))
(defun %px-devctx (slot) (%px-va (+ #x10000 (* slot #x1000))))
(defun %px-ep0-ring (slot) (+ (%px-devctx slot) #x800))
(defun %px-int-ring (k) (%px-va (+ #x39000 (* k #x400))))
(defun %px-data () (%px-va #x40000))
(defun %px-report-buf (k) (%px-va (+ #x41000 (* k 64))))
(defun %px-scratch-page (i) (%px-va (+ #x80000 (* i #x1000))))

(defun %px-op (off) (+ (getf *px* :ops) off))
(defun %px-opr (off) (%px-r (%px-op off)))
(defun %px-opw (off v) (%px-w (%px-op off) v))
(defun %px-portsc (p) (%px-op (+ #x400 (* #x10 (- p 1)))))
(defun %px-ir (off) (+ (getf *px* :rt) #x20 off))         ; interrupter 0's registers
(defun %px-ring-db (slot target) (%px-w (+ (getf *px* :db) (* 4 slot)) target))

(defun %px-wait (pred ms)
  "Poll PRED for up to MS milliseconds by the clock: T when it held."
  (let ((end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop (when (funcall pred) (return t))
          (when (> (get-internal-real-time) end) (return nil)))))
(defun %px-sleep (ms) (%px-wait (lambda () nil) ms))

;;; ---- rings --------------------------------------------------------------------------------------
;;; A producer ring: N TRBs, the last a Link back to the first with Toggle Cycle.  Its state is a
;;; list kept per ring in %PX-RINGS, keyed by the ring's address.
(defun %px-ring-init (ring n)
  (%px-clear ring (* 16 n))
  (let ((link (+ ring (* 16 (- n 1)))))
    (%px-w64 link ring)
    (%px-w (+ link 12) (logior (ash 6 10) 2)))               ; Link, Toggle Cycle, cycle 0 (not yet ours)
  (setf (%px-rings) (cons (list ring 0 1 n) (remove ring (%px-rings) :key #'first)))
  ring)

(defun %px-ring-put (ring w0 w1 w2 w3)
  "Write one TRB (cycle bit set from the ring's state, W3's bit 0 ignored) at the ring's enqueue
   point.  Its address."
  (let* ((st (find ring (%px-rings) :key #'first))
         (i (second st)) (c (third st)) (n (fourth st))
         (trb (+ ring (* 16 i))))
    (%px-w trb w0) (%px-w (+ trb 4) w1) (%px-w (+ trb 8) w2)
    (%px-w (+ trb 12) (logior (logand w3 (lognot 1)) c))     ; the cycle word last
    (setq i (+ i 1))
    (when (= i (- n 1))                                       ; the link: hand it over, wrap
      (let ((link (+ ring (* 16 i))))
        (%px-w (+ link 12) (logior (logand (%px-r (+ link 12)) (lognot 1)) c)))
      (setq i 0 c (logxor c 1)))
    (setf (second st) i (third st) c)
    trb))

;;; ---- the event ring ---------------------------------------------------------------------------

(defun %px-events ()
  "Take every event the controller has posted: completions are recorded, reports dispatched."
  (let ((n 0))
    ;; the main thread polls for keys while another drains a USB Ethernet adapter: one at a time, or
    ;; the same event is taken twice
    (when (%px-busy) (return-from %px-events 0))
    (setf (%px-busy) t)
    (unwind-protect
    (loop
      (let* ((i (car (%px-evt))) (trb (+ (%px-evt-ring) (* 16 i)))
             (ctl (%px-r (+ trb 12))))
        (unless (= (logand ctl 1) (cdr (%px-evt))) (return))
        (let ((type (logand (ash ctl -10) 63))
              (code (ash (%px-r (+ trb 8)) -24))
              (slot (ash ctl -24)))
          (case type
            (33 (setf (%px-cmd-done) (list code slot (%px-r trb))))
            (32 (let ((dci (logand (ash ctl -16) 31)) (res (logand (%px-r (+ trb 8)) #xFFFFFF)))
                  (if (= dci 1)
                      (setf (%px-xfer-done) (list code slot res))
                      (%px-report slot dci code res))))
            (t nil)))
        (setq n (+ n 1))
        (setf (car (%px-evt)) (+ i 1))
        (when (= (car (%px-evt)) 256) (setf (car (%px-evt)) 0 (cdr (%px-evt)) (logxor (cdr (%px-evt)) 1)))))
      (setf (%px-busy) nil))
    (when (plusp n)
      ;; ERDP: the dequeue point, Event Handler Busy cleared
      (%px-w64 (%px-ir #x18) (logior (+ (%px-evt-ring) (* 16 (car (%px-evt)))) 8)))
    n))

(defun %px-command (w0 w1 w2 w3 &optional (ms 500))
  "Put a command on the ring, ring the host's doorbell, wait for its completion: (code slot)."
  (setf (%px-cmd-done) nil)
  (%px-ring-put (%px-cmd-ring) w0 w1 w2 w3)
  (%px-ring-db 0 0)
  (if (%px-wait (lambda () (%px-events) (%px-cmd-done)) ms)
      (list (first (%px-cmd-done)) (second (%px-cmd-done)))
      (list -1 0)))

;;; ---- registers above 4 GB ----------------------------------------------------------------------
;;; The UEFI stub identity-maps the first 4 GB (PML4 at #x10000, 2 MB pages).  A 64-bit BAR may be
;;; anywhere: OVMF puts xHCI's at #x7000_0000_0000, and a PC's firmware may too.  So the BAR's 2 MB
;;; pages are added to the same tables, identity-mapped and uncached (PCD PWT), from eight pages at
;;; #x0F540000.  A PML4 or PDPT entry that was not present was never cached, so no flush.
(defvar *px-pt-next* 0 "Page-table pages used of the eight.")
(defun %px-pt-page ()
  (when (< *px-pt-next* 8)
    (let ((pg (+ #x0F540000 (* #x1000 *px-pt-next*))))
      (setq *px-pt-next* (+ *px-pt-next* 1))
      (%px-clear pg #x1000)
      pg)))

(defun %px-map-high (pa bytes)
  "Identity-map [PA, PA+BYTES) uncached.  T, or NIL when it could not."
  (let ((pml4 #x10000))
    (loop for a from (logand pa (lognot #x1FFFFF)) below (+ pa bytes) by #x200000
          do (flet ((next (table index)
                      ;; the table an entry points to, made when not present
                      (let* ((e (+ table (* 8 index))) (v (mem-ref e :u32)))
                        (if (logbitp 0 v)
                            (if (logbitp 7 v) (return-from %px-map-high nil) ; a large page: leave it
                                (logand (logior v (ash (mem-ref (+ e 4) :u32) 32)) #xFFFFFFFFFF000))
                            (let ((pg (%px-pt-page)))
                              (unless pg (return-from %px-map-high nil))
                              (%px-w e (logior pg 3)) (%px-w (+ e 4) 0)
                              pg)))))
               (let* ((pdpt (next pml4 (logand (ash a -39) 511)))
                      (pd (next pdpt (logand (ash a -30) 511)))
                      (e (+ pd (* 8 (logand (ash a -21) 511)))))
                 (%px-w (+ e 4) (ash a -32))
                 (%px-w e (logior (logand a #xFFE00000) #x9B)))))       ; P RW PWT PCD PS
    t))

;;; ---- taking the controller ----------------------------------------------------------------------
(defun %px-find ()
  "Every xHCI controller on the PCI bus: (bus dev fn) each."
  (let ((out nil))
    (dotimes (bus 256)
      (dotimes (dev 32)
        (let ((id0 (modus-int::pci-config-read bus dev 0 0)))
          (unless (= (logand id0 #xFFFF) #xFFFF)
            (let ((fns (if (logbitp 23 (modus-int::pci-config-read bus dev 0 #xC)) 8 1)))
              (dotimes (fn fns)
                (let ((id (modus-int::pci-config-read bus dev fn 0)))
                  (when (and (/= (logand id #xFFFF) #xFFFF)
                             (= (ash (modus-int::pci-config-read bus dev fn 8) -8) #x0C0330))
                    (push (list bus dev fn) out)))))))))
    (nreverse out)))

;;; INTEL'S SWITCHABLE PORTS.  On the 7/8/9-series PCH (Panther Point, Lynx Point, Wildcat Point) a
;;; port is wired to both controllers and the firmware leaves it on EHCI: the keyboard is not on
;;; xHCI's ports at all until the routing is switched -- as Linux's usb_enable_intel_xhci_ports does,
;;; for the same device IDs: USB3_PSSEN (#xD8) from USB3PRM (#xDC), the SuperSpeed terminations;
;;; XUSB2PR (#xD0) from XUSB2PRM (#xD4), the USB 2.0 ports' routing.
(defparameter *px-intel-switchable* '(#x1E31 #x8C31 #x9C31 #x9CB1 #x8CB1 #x8D31)
  "Intel xHCI device IDs whose ports the firmware may leave routed to EHCI.")
(defun %px-intel-switch (bus dev fn)
  (let ((id (modus-int::pci-config-read bus dev fn 0)))
    (when (and (= (logand id #xFFFF) #x8086) (member (ash id -16) *px-intel-switchable*))
      (let ((ss (modus-int::pci-config-read bus dev fn #xDC))
            (hs (modus-int::pci-config-read bus dev fn #xD4)))
        (modus-int::pci-config-write bus dev fn #xD8 ss)
        (modus-int::pci-config-write bus dev fn #xD0 hs)
        (%px-say "~X:~X.~X: Intel's ports to xHCI (SuperSpeed ~X, USB 2.0 ~X)" bus dev fn ss hs)))))

(defun %px-take (area bus dev fn)
  "Take the xHCI controller at BUS:DEV.FN from the firmware, reset it and start it, its tables in the
   megabyte at AREA.  The plist for *PX*, or NIL."
  (modus-int::pci-config-write bus dev fn 4 (logior (modus-int::pci-config-read bus dev fn 4) 6))
  (let* ((lo (modus-int::pci-config-read bus dev fn #x10))
         (hi (if (= (logand lo 6) 4) (modus-int::pci-config-read bus dev fn #x14) 0))
         (base (logand lo (lognot #xF))))
    (setq base (logior base (ash hi 32)))
    (unless (or (zerop hi) (%px-map-high base #x10000))
      (%px-say "~X:~X.~X: registers at ~X could not be mapped" bus dev fn base)
      (return-from %px-take nil))
    (let* ((caplen (logand (%px-r base) #xFF))
           (hcs1 (%px-r (+ base 4))) (hcs2 (%px-r (+ base 8))) (hcc1 (%px-r (+ base #x10)))
           (slots (min 32 (logand hcs1 #xFF)))
           (ports (ash hcs1 -24))
           (scratch (logior (ash (logand (ash hcs2 -21) #x1F) 5) (logand (ash hcs2 -27) #x1F)))
           (*px* (list :st (vector nil (cons 0 1) nil nil nil (%t4u-no-hid) nil nil area nil nil nil)
                       :n (length *px-all*) :bdf (list bus dev fn) :base base :ops (+ base caplen)
                       :rt (+ base (logand (%px-r (+ base #x18)) (lognot #x1F)))
                       :db (+ base (logand (%px-r (+ base #x14)) (lognot 3)))
                       :ports ports :slots slots :ctx (if (logbitp 2 hcc1) 64 32))))
      ;; THE FIRMWARE'S HANDOFF: the USB Legacy Support capability (ID 1) among the extended ones
      (let ((x (* 4 (ash hcc1 -16))))
        (loop while (> x 0)
              do (let ((v (%px-r (+ base x))))
                   (when (= (logand v #xFF) 1)
                     (%px-w (+ base x) (logior v (ash 1 24)))            ; OS owned
                     (unless (%px-wait (lambda () (not (logbitp 16 (%px-r (+ base x))))) 1000)
                       (%px-say "the firmware kept ~X:~X.~X; taking it anyway" bus dev fn))
                     ;; its SMIs off, their status cleared
                     (%px-w (+ base x 4) (logand (%px-r (+ base x 4)) #xE0000000))
                     (return))
                   (let ((next (logand (ash v -8) #xFF)))
                     (setq x (if (zerop next) 0 (+ x (* 4 next))))))))
      ;; stop, reset
      (%px-opw 0 (logand (%px-opr 0) (lognot 1)))
      (%px-wait (lambda () (logbitp 0 (%px-opr 4))) 100)
      (%px-opw 0 2)
      (unless (%px-wait (lambda () (and (not (logbitp 1 (%px-opr 0))) (not (logbitp 11 (%px-opr 4))))) 1000)
        (%px-say "~X:~X.~X: reset did not finish" bus dev fn)
        (return-from %px-take nil))
      (%px-intel-switch bus dev fn)
      ;; 127: the area's last page is t420-x64.lisp's argument blocks (#x0F4FF000)
      (when (> scratch 127)
        (%px-say "~X:~X.~X wants ~D scratchpad pages; 127 here" bus dev fn scratch)
        (return-from %px-take nil))
      ;; the tables
      (%px-clear area #x10000)
      (when (plusp scratch)
        (dotimes (i scratch)
          (%px-clear (%px-scratch-page i) #x1000)
          (%px-w64 (+ (%px-spa) (* 8 i)) (%px-scratch-page i)))
        (%px-w64 (%px-dcbaa) (%px-spa)))
      (%px-opw #x38 slots)                                             ; CONFIG: slots enabled
      (%px-opw #x34 0) (%px-opw #x30 (%px-dcbaa))                       ; DCBAAP
      (%px-ring-init (%px-cmd-ring) 64)
      (%px-w64 (%px-op #x18) (logior (%px-cmd-ring) 1))                 ; CRCR, cycle 1: low half first
      (%px-clear (%px-evt-ring) (* 16 256))
      (%px-w64 (%px-erst) (%px-evt-ring)) (%px-w (+ (%px-erst) 8) 256) (%px-w (+ (%px-erst) 12) 0)
      (%px-w (%px-ir 8) 1)                                             ; ERSTSZ
      (%px-w64 (%px-ir #x18) (%px-evt-ring))                           ; ERDP
      (%px-w64 (%px-ir #x10) (%px-erst))                               ; ERSTBA, last
      (%px-w (%px-ir 0) 0)                                             ; IMAN: no interrupts, polled
      (%px-opw 0 1)                                                    ; run
      (unless (%px-wait (lambda () (not (logbitp 0 (%px-opr 4)))) 100)
        (%px-say "~X:~X.~X did not start" bus dev fn)
        (return-from %px-take nil))
      (%px-say "took ~X:~X.~X (~8,'0X): ~D ports, ~D slots, ~D-byte contexts, ~D scratchpad pages"
               bus dev fn (modus-int::pci-config-read bus dev fn 0) ports slots (getf *px* :ctx) scratch)
      *px*)))

;;; ---- contexts -------------------------------------------------------------------------------------
;;; An input context is the control context then the slot's and its endpoints', CTX bytes each.
(defun %px-in-ctx (k) (+ (%px-input) (* (getf *px* :ctx) k)))   ; 0 control, 1 slot, 1+DCI endpoint

(defun %px-ep-ctx (k type mps ring &key (interval 0) (esit 0) (avg 8))
  "Endpoint context K (= DCI) of the input context."
  (let ((a (%px-in-ctx (+ 1 k))))
    (%px-clear a (getf *px* :ctx))
    (%px-w a (ash interval 16))
    (%px-w (+ a 4) (logior (ash 3 1) (ash type 3) (ash mps 16)))   ; CErr 3
    (%px-w64 (+ a 8) (logior ring 1))                               ; dequeue pointer, DCS 1
    (%px-w (+ a 16) (logior avg (ash esit 16)))))

(defun %px-speed-mps0 (speed) (case speed (4 512) (3 64) (t 8)))

;;; ---- control transfers -----------------------------------------------------------------------
(defun %px-control (slot rtype req value index len &optional out)
  "A control transfer on SLOT's endpoint 0 (IN when RTYPE's bit 7 is set: the data lands at
   %PX-DATA; OUT sends OUT's first LEN octets, a vector).  The byte count moved, or -1."
  (let* ((ring (%px-ep0-ring slot)) (in (logbitp 7 rtype)))
    (when (and out (not in)) (dotimes (i len) (setf (mem-ref (+ (%px-data) i) :u8) (aref out i))))
    (%px-ring-put ring (logior rtype (ash req 8) (ash value 16)) (logior index (ash len 16))
                  8 (logior (ash 2 10) (ash 1 6) (ash (cond ((zerop len) 0) (in 3) (t 2)) 16)))
    (when (plusp len)
      (%px-ring-put ring (%px-data) 0 len (logior (ash 3 10) (if in (ash 1 16) 0))))
    (%px-ring-put ring 0 0 0 (logior (ash 4 10) (ash 1 5) (if (and in (plusp len)) 0 (ash 1 16))))
    (setf (%px-xfer-done) nil)
    (%px-ring-db slot 1)
    (if (%px-wait (lambda () (%px-events) (and (%px-xfer-done) (= (second (%px-xfer-done)) slot))) 500)
        (let ((code (first (%px-xfer-done))))
          (cond ((= code 1) len)
                ((= code 13) len)              ; short packet on the data stage: the status's event
                (t (%px-ep0-again slot 14) -1)))
        (progn (%px-ep0-again slot 15) -1))))

(defun %px-ep0-again (slot command)
  "SLOT's endpoint 0 ready for the next request after one that failed.  A device says no to a request by
   a STALL, and the controller then holds the endpoint halted until it is told to reset it (COMMAND 14);
   one that never answered is stopped instead (15).  Its ring begins again.  (Without this the first
   request a device did not know was the last it heard: a hub's port that said no to one CLEAR_FEATURE.)"
  (let ((ring (%px-ep0-ring slot)) (target (logior (ash 1 16) (ash slot 24))))
    (%px-command 0 0 0 (logior (ash command 10) target))
    (%px-ring-init ring 64)
    (%px-command (logior ring 1) 0 0 (logior (ash 16 10) target))))         ; Set TR Dequeue Pointer

;; A short data stage ends with an event for the data TRB (code 13, its residual) and then the
;; status stage's.  The byte count wanted is the residual's: so IN transfers ask what they can
;; hold and read the descriptor's own length from the bytes.
(defun %px-get-descriptor (slot type index len)
  (%px-control slot #x80 6 (logior (ash type 8) index) 0 len))

;;; ---- a device on a root port ------------------------------------------------------------------
(defun %px-port-reset (p)
  "Reset root port P if it has a device: the device's speed (1 full, 2 low, 3 high, 4 super), or NIL."
  (let* ((a (%px-portsc p)) (sc (%px-r a)))
    (when (logbitp 0 sc)                                              ; CCS
      ;; RO and RWS bits only (Linux's xhci_port_state_to_neutral): not PED, which a 1 turns off,
      ;; nor the change bits, nor LWS
      (flet ((neutral (v) (logand v #x4E00FFE9)))
        ;; USB3 ports train themselves and come up enabled; USB2 ports need a reset
        (unless (logbitp 1 sc)
          (%px-w a (logior (neutral sc) (ash 1 4)))                    ; PR
          (%px-wait (lambda () (logbitp 21 (%px-r a))) 500))
        (%px-sleep 20)
        (setq sc (%px-r a))
        (%px-w a (logior (neutral sc) (logand sc #x00FE0000)))          ; clear the change bits
        (when (logbitp 1 sc) (logand (ash sc -10) 15))))))

;;; A device's place on the bus, as its slot context says it (xHCI 6.2.2): the route string (a hub
;;; port number a tier, 4 bits each, from the root port down), the root port, its speed, and -- for
;;; a full- or low-speed device below a high-speed hub -- that hub's slot and port, whose
;;; transaction translator carries its transfers, and whether that hub has one TT a port (MTT).
(defun %px-slot-ctx (dev &key (entries 1) hub-ports ttt)
  "Write DEV's slot context into the input context (entry 1)."
  (let ((a (%px-in-ctx 1)))
    (%px-clear a (getf *px* :ctx))
    (%px-w a (logior (or (getf dev :route) 0) (ash (getf dev :speed) 20)
                     (if (getf dev :mtt) (ash 1 25) 0) (if hub-ports (ash 1 26) 0)
                     (ash entries 27)))
    (%px-w (+ a 4) (logior (ash (getf dev :root) 16) (ash (or hub-ports 0) 24)))
    (%px-w (+ a 8) (logior (or (getf dev :tt-slot) 0) (ash (or (getf dev :tt-port) 0) 8) (ash (or ttt 0) 16)))))

(defun %px-where (dev)
  "DEV's place, for the log: root port, then a hub port a tier."
  (format nil "~D~{.~D~}" (getf dev :root)
          (loop for k below (getf dev :depth 0) collect (logand (ash (getf dev :route 0) (* -4 k)) 15))))

(defun %px-address (dev)
  "Enable a slot for DEV -- a plist of its place (:root :route :depth :speed :tt-slot :tt-port :mtt)
   -- and address it.  DEV with :slot :mps0 :id :class :protocol added, or NIL."
  (destructuring-bind (code slot) (%px-command 0 0 0 (ash 9 10))       ; Enable Slot
    (unless (and (= code 1) (< 0 slot (getf *px* :slots)))
      (%px-say "~A: no slot (code ~D)" (%px-where dev) code)
      (return-from %px-address nil))
    (let* ((speed (getf dev :speed)) (mps0 (%px-speed-mps0 speed)) (ctx (getf *px* :ctx)))
      (%px-clear (%px-devctx slot) #x800)
      (%px-w64 (+ (%px-dcbaa) (* 8 slot)) (%px-devctx slot))
      (%px-ring-init (%px-ep0-ring slot) 64)
      (%px-clear (%px-input) (* 33 ctx))
      (%px-w (+ (%px-in-ctx 0) 4) 3)                                    ; add slot + EP0
      (%px-slot-ctx dev)
      (%px-ep-ctx 1 4 mps0 (%px-ep0-ring slot))                         ; control endpoint
      (destructuring-bind (code s) (%px-command (%px-input) 0 0 (logior (ash 11 10) (ash slot 24)))
        (declare (ignore s))
        (unless (= code 1)
          (%px-say "~A: Address Device failed (code ~D)" (%px-where dev) code)
          (%px-command 0 0 0 (logior (ash 10 10) (ash slot 24)))                  ; Disable Slot
          (return-from %px-address nil)))
      ;; the device descriptor's first 8 bytes: its EP0 packet size (a full-speed device's may be
      ;; 8, 16, 32 or 64 -- told to the controller with Evaluate Context)
      (when (< (%px-get-descriptor slot 1 0 8) 0)
        (%px-say "~A: no device descriptor" (%px-where dev))
          (%px-command 0 0 0 (logior (ash 10 10) (ash slot 24)))                  ; Disable Slot
        (return-from %px-address nil))
      (let ((m (%px-byte (%px-data) 7)))
        (when (and (< speed 3) (/= m mps0) (member m '(8 16 32 64)))
          (setq mps0 m)
          (%px-clear (%px-input) (* 3 ctx))
          (%px-w (+ (%px-in-ctx 0) 4) 2)
          (%px-ep-ctx 1 4 mps0 (%px-ep0-ring slot))
          (%px-command (%px-input) 0 0 (logior (ash 13 10) (ash slot 24)))))
      (%px-get-descriptor slot 1 0 18)
      (let ((dev (append (list :hc (getf *px* :n) :slot slot :mps0 mps0
                               :id (logior (ash (%px-u16 (%px-data) 8) 16) (%px-u16 (%px-data) 10))
                               :class (%px-byte (%px-data) 4) :protocol (%px-byte (%px-data) 6))
                         dev)))
        (%px-say "~A: ~8,'0X class ~D (slot ~D, ~[?~;full~;low~;high~;super~] speed)"
                 (%px-where dev) (getf dev :id) (getf dev :class) slot speed)
        dev))))

;;; ---- hubs ---------------------------------------------------------------------------------------
;;; A hub is addressed like any device, then told to the controller as one (Configure Endpoint with
;;; the slot context's Hub flag, port count, TT think time and MTT), its ports powered, and each
;;; port with something on it reset and walked in turn, depth first: route strings reach 5 tiers.
;;; Its status endpoint is not used: %PX-LOOK asks for a port's state in turn.
(defun %px-hub-req (slot rtype req value index len) (%px-control slot rtype req value index len))
(defun %px-hub-port-status (slot p)
  "(status . change) of hub port P, or NIL."
  (when (= (%px-hub-req slot #xA3 0 0 p 4) 4)
    (cons (%px-u16 (%px-data) 0) (%px-u16 (%px-data) 2))))

(defun %px-hub (hub)
  "Configure HUB (an addressed device of class 9) and walk its ports."
  (let* ((slot (getf hub :slot)) (ss (= (getf hub :speed) 4)) (depth (getf hub :depth 0)))
    (when (>= depth 5) (%px-say "~A: a hub past tier 5" (%px-where hub)) (return-from %px-hub nil))
    (%px-get-descriptor slot 2 0 9)
    (%px-control slot #x00 9 (%px-byte (%px-data) 5) 0 0)            ; SET_CONFIGURATION
    (when ss (%px-hub-req slot #x20 12 depth 0 0))                    ; SET_HUB_DEPTH
    (unless (> (%px-hub-req slot #xA0 6 (if ss #x2A00 #x2900) 0 12) 0)
      (%px-say "~A: no hub descriptor" (%px-where hub)) (return-from %px-hub nil))
    (let* ((ports (%px-byte (%px-data) 2))
           (chars (%px-u16 (%px-data) 3))
           (good (* 2 (%px-byte (%px-data) 5)))
           (mtt (and (= (getf hub :speed) 3) (= (getf hub :protocol) 2)))
           (ctx (getf *px* :ctx)))
      ;; the controller is told it is a hub
      (%px-clear (%px-input) (* 3 ctx))
      (%px-w (+ (%px-in-ctx 0) 4) 1)
      (%px-slot-ctx (if mtt (list* :mtt t hub) hub) :hub-ports ports
                    :ttt (if (= (getf hub :speed) 3) (logand (ash chars -5) 3) 0))
      (let ((r (%px-command (%px-input) 0 0 (logior (ash 12 10) (ash slot 24)))))
        (unless (= (first r) 1) (%px-say "~A: the hub's context refused (code ~D)" (%px-where hub) (first r))))
      (%px-say "~A: a hub, ~D ports~:[~;, a TT a port~]" (%px-where hub) ports mtt)
      (nconc hub (list :hub-ports (min ports 15)))
      (loop for p from 1 to ports do (%px-hub-req slot #x23 3 8 p 0))   ; PORT_POWER
      (%px-sleep (+ good 100))
      (loop for p from 1 to (min ports 15)
            do (let ((st (%px-hub-port-status slot p)))
                 (when (and st (logbitp 0 (car st)))                    ; a connection
                   (setq st (%px-hub-port-reset hub p))
                   (when (and st (logbitp 1 (car st)))                  ; enabled
                     ;; below a high-speed hub a full/low-speed device's TT is that hub's; below a
                     ;; full-speed hub, its parent's (%PX-CHILD-PLACE)
                     (%px-device (%px-child-place hub p (car st))))))))))

(defun %px-device (place)
  "Address the device at PLACE; walk it if a hub, bind it if a keyboard or mouse."
  (let ((dev (or (ignore-errors (%px-address place))
                 (progn (%px-sleep 100) (ignore-errors (%px-address place))))))      ; some answer the second time
    (when dev
      (push dev (%px-devices))
      (if (= (getf dev :class) 9)
          (ignore-errors (%px-hub dev))
          (ignore-errors (%px-bind dev))))))

;;; ---- HID -----------------------------------------------------------------------------------------
(defun %px-hid-scan (slot)
  "SLOT's HID interfaces: ((proto iface ep mps interval cfg octets) ...) -- PROTO 1 a boot keyboard, 2 a boot
   mouse, 3 one that only its report descriptor, of OCTETS, tells about."
  (when (>= (%px-get-descriptor slot 2 0 9) 9)
    (let ((total (min 1024 (%px-u16 (%px-data) 2))))
      (when (>= (%px-get-descriptor slot 2 0 total) 9)
        (let ((b (%px-data)) (cfg (%px-byte (%px-data) 5)) (pos 0) (iface nil) (proto 0) (octets 0) (out nil))
          (loop while (< pos total)
                do (let ((len (%px-byte b pos)) (typ (%px-byte b (+ pos 1))))
                     (when (zerop len) (return))
                     (cond ((= typ 4)
                            (if (= (%px-byte b (+ pos 5)) 3)
                                (setq iface (%px-byte b (+ pos 2)) octets 0
                                      proto (if (and (= (%px-byte b (+ pos 6)) 1) (member (%px-byte b (+ pos 7)) '(1 2)))
                                                (%px-byte b (+ pos 7))
                                                3))
                                (setq iface nil)))
                           ((and (= typ #x21) iface (>= len 9)) (setq octets (%px-u16 b (+ pos 7))))   ; HID's own
                           ((and (= typ 5) iface (logbitp 7 (%px-byte b (+ pos 2)))
                                 (= (logand (%px-byte b (+ pos 3)) 3) 3))
                            (push (list proto iface (logand (%px-byte b (+ pos 2)) #xF)
                                        (logand (%px-u16 b (+ pos 4)) #x7FF) (%px-byte b (+ pos 6)) cfg octets)
                                  out)
                            (setq iface nil)))
                     (incf pos len)))
          (nreverse out))))))

(defun %px-interval (speed binterval)
  "An interrupt endpoint's bInterval as the endpoint context's: 2^n x 125 us."
  (if (>= speed 3)
      (max 0 (min 15 (- binterval 1)))
      (let ((n 3)) (loop while (and (< n 10) (< (ash 1 (+ n 1)) (* 8 (max 1 binterval)))) do (incf n)) n)))

(defun %px-arm (k)
  "One Normal TRB for a report on interrupt ring K, and the doorbell."
  (let ((h (aref (%px-hid) k)))
    (when h
      (%px-ring-put (%px-int-ring k) (%px-report-buf k) 0 (third h)
                    (logior (ash 1 10) (ash 1 5) (ash 1 2)))           ; Normal, IOC, ISP
      (%px-ring-db (first h) (second h)))))

(defun %px-hid-fields (slot iface octets)
  "Where the pointer that is interface IFACE of SLOT has its fields (pc-hid.lisp HID-POINTER), or NIL: no pointer."
  (when (and (fboundp 'hid-pointer) (< 0 octets 4097)
             (plusp (%px-control slot #x81 6 #x2200 iface octets)))
    (let ((d (make-array octets :element-type '(unsigned-byte 8))) (b (%px-data)))
      (dotimes (i octets) (setf (aref d i) (%px-byte b i)))
      (ignore-errors (funcall 'hid-pointer (funcall 'hid-input-fields d))))))

(defun %px-bind (dev)
  "Bind DEV's keyboard, mouse and other pointer interfaces (a receiver for both is one device with two)."
  (let ((slot (getf dev :slot)) (speed (getf dev :speed)) (ctx (getf *px* :ctx)) (configured nil))
    (dolist (i (ignore-errors (%px-hid-scan slot)))
      (destructuring-bind (proto iface ep mps interval cfg octets) i
        (let ((kind (- proto 1)) (dci (+ (* 2 ep) 1)) (k (position nil (%px-hid))) (fields nil))
          (unless configured
            (%px-control slot #x00 9 cfg 0 0)                           ; SET_CONFIGURATION
            (setq configured t))
          (when (> kind 0) (setq fields (%px-hid-fields slot iface octets)))
          ;; a mouse whose own report has its wheel is read by that: the boot one has none
          (when (= kind 1)
            (if (and (getf fields :wheel) (not (getf fields :max))) (setq kind 2) (setq fields nil)))
          (cond
            ((and (= kind 2) (not fields)))
            ((null k) (%px-say "slot ~D: no place for one more keyboard or mouse" slot))
            (t
             (let ((top (max dci (or (cdr (assoc slot (%px-ctx-entries))) 1))))
               (setf (%px-ctx-entries) (acons slot top (remove slot (%px-ctx-entries) :key #'car)))
               (%px-ring-init (%px-int-ring k) 64)
               (%px-clear (%px-input) (* 33 ctx))
               (%px-w (+ (%px-in-ctx 0) 4) (logior 1 (ash 1 dci)))       ; slot + this endpoint
               (%px-slot-ctx dev :entries top)
               (%px-ep-ctx dci 7 mps (%px-int-ring k)                    ; interrupt IN
                           :interval (%px-interval speed interval) :esit mps :avg mps))
             (let ((code (first (%px-command (%px-input) 0 0 (logior (ash 12 10) (ash slot 24))))))
               (if (/= code 1)
                   (%px-say "slot ~D: Configure Endpoint failed (code ~D)" slot code)
                   (progn
                     (when (< proto 3)                                    ; SET_PROTOCOL: boot, or its own
                       (%px-control slot #x21 #x0B (if (= kind 2) 1 0) iface 0))
                     (%px-control slot #x21 #x0A 0 iface 0)              ; SET_IDLE: report on change
                     (setf (aref (%px-hid) k)
                           (list slot dci (min 64 mps) fields kind (make-array 8 :initial-element 0) 0))
                     (%px-say "~[keyboard~;mouse~;tablet or the like~]: slot ~D, endpoint ~D~:[~;, its wheel~]"
                              (- proto 1) slot ep (and (= proto 2) (= kind 2)))
                     (%px-arm k)))))))))))

(defun %px-report (slot dci code residual)
  (let ((h (cdr (assoc (cons slot dci) (%px-ep-handlers) :test #'equal))))
    (when h (return-from %px-report (funcall h code residual))))
  (let ((k (position-if (lambda (h) (and h (= (first h) slot) (= (second h) dci))) (%px-hid))))
    (when k
      (let* ((h (aref (%px-hid) k)) (n (- (third h) residual)) (b (%px-report-buf k)))
        (cond ((or (= code 1) (= code 13))
               (incf (aref *px-reports* k))
               (setf (seventh h) 0)
               (when (plusp n)
                 (case (fifth h)
                   (0 (let ((*t4u-keys-down* (sixth h))) (%t4u-kbd-report b)))
                   (1 (when (>= n 3) (%t4u-mouse-report b n)))
                   (t (let ((v (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)))
                        (dotimes (i n) (setf (aref v i) (%px-byte b i)))
                        (funcall 'hid-pointer-report (fourth h) v 0)))))
               (%px-arm k))
              ;; an error halts the endpoint: %PX-LOOK resets it (a command can not be waited for from here)
              (t (pushnew k (%px-halted))))))))

;;; ---- endpoints for other drivers ---------------------------------------------------------------
;;; A class driver (pc-usb-net.lisp's USB Ethernet) asks for its pipes here: their transfer rings
;;; told to the controller with Configure Endpoint, their events sent to it by %PX-EP-HANDLERS.

(defun px-configure-endpoints (dev eps)
  "Add EPS to DEV's slot: a list of (DCI TYPE MPS RING), TYPE 2 bulk OUT, 6 bulk IN (xHCI 6.2.3).
   Each RING is initialised (64 TRBs).  Whether the controller took them."
  (let* ((slot (getf dev :slot)) (ctx (getf *px* :ctx))
         (top (reduce #'max eps :key #'first :initial-value (or (cdr (assoc slot (%px-ctx-entries))) 1))))
    (setf (%px-ctx-entries) (acons slot top (remove slot (%px-ctx-entries) :key #'car)))
    (%px-clear (%px-input) (* 33 ctx))
    (%px-w (+ (%px-in-ctx 0) 4) (reduce #'logior eps :key (lambda (e) (ash 1 (first e))) :initial-value 1))
    (%px-slot-ctx dev :entries top)
    (dolist (e eps)
      (destructuring-bind (dci type mps ring) e
        (%px-ring-init ring 64)
        (%px-ep-ctx dci type mps ring :avg 1024)))
    (let ((code (first (%px-command (%px-input) 0 0 (logior (ash 12 10) (ash slot 24))))))
      (unless (= code 1) (%px-say "slot ~D: Configure Endpoint failed (code ~D)" slot code))
      (= code 1))))

(defun px-endpoint-reset (dev dci ring)
  "A halted endpoint going again: Reset Endpoint, its ring emptied and the dequeue pointer set to
   its start (the device's own halt is the caller's: CLEAR_FEATURE)."
  (let ((slot (getf dev :slot)))
    (%px-command 0 0 0 (logior (ash 14 10) (ash dci 16) (ash slot 24)))           ; Reset Endpoint
    (%px-ring-init ring 64)
    (%px-command (logior ring 1) 0 0 (logior (ash 16 10) (ash dci 16) (ash slot 24))))) ; Set TR Dequeue

(defun px-transfer (dev dci ring buf len in)
  "One Normal TRB on RING for LEN octets at BUF (IN: a short packet ends it), and the doorbell."
  (%px-ring-put ring buf 0 len (logior (ash 1 10) (ash 1 5) (if in (ash 1 2) 0)))   ; Normal, IOC, ISP
  (%px-ring-db (getf dev :slot) dci))

;;; ---- devices that come and go -------------------------------------------------------------------
;;; Ports are walked at start (PX-START), and looked at from then on (%PX-LOOK, by t420-usb.lisp's rules).
;;; For a driver that must find its device again -- one that leaves the bus and comes back, as the T420's
;;; dock Ethernet does -- a device is enumerated again at its place, and ports with something new walked.

(defun %px-same-place (a b)
  (and (eql (getf a :root) (getf b :root)) (eql (getf a :route 0) (getf b :route 0))
       (eql (getf a :depth 0) (getf b :depth 0))))

(defun %px-hub-of (dev)
  "The hub DEV is on, or NIL for a root port's device."
  (let ((d (getf dev :depth 0)))
    (when (plusp d)
      (let ((route (logand (getf dev :route 0) (1- (ash 1 (* 4 (- d 1)))))))
        (find-if (lambda (h) (and (= (getf h :class) 9) (eql (getf h :root) (getf dev :root))
                                  (eql (getf h :depth 0) (- d 1)) (eql (getf h :route 0) route)))
                 (%px-devices))))))

(defun %px-hub-port-reset (hub p)
  "Reset port P of HUB: its (status . change) after, or NIL."
  (let ((slot (getf hub :slot)))
    (%px-hub-req slot #x23 3 4 p 0)                                    ; PORT_RESET
    (%px-wait (lambda () (let ((s (%px-hub-port-status slot p))) (and s (logbitp 4 (cdr s))))) 500)
    (%px-sleep 20)
    (prog1 (%px-hub-port-status slot p)
      (dolist (f '(20 16 17)) (%px-hub-req slot #x23 1 f p 0)))))

(defun %px-child-place (hub p st)
  "The place of what is on port P of HUB, its port status ST (enabled)."
  (let* ((ss (= (getf hub :speed) 4)) (depth (getf hub :depth 0)) (slot (getf hub :slot))
         (mtt (and (= (getf hub :speed) 3) (= (getf hub :protocol) 2)))
         (speed (cond (ss 4) ((logbitp 9 st) 2) ((logbitp 10 st) 3) (t 1)))
         (tt (cond ((>= speed 3) nil)
                   ((= (getf hub :speed) 3) (list slot p mtt))
                   ((getf hub :tt-slot) (list (getf hub :tt-slot) (getf hub :tt-port) (getf hub :mtt))))))
    (list :root (getf hub :root) :depth (+ depth 1)
          :route (logior (getf hub :route 0) (ash p (* 4 depth)))
          :speed speed :tt-slot (first tt) :tt-port (second tt) :mtt (third tt))))

(defun %px-forget (dev)
  "DEV off the list, its keyboards and mice let go, its slot disabled."
  (let ((slot (getf dev :slot)))
    (setf (%px-devices) (remove dev (%px-devices)))
    (setf (%px-ep-handlers) (remove slot (%px-ep-handlers) :key #'caar))
    (setf (%px-ctx-entries) (remove slot (%px-ctx-entries) :key #'car))
    (%px-command 0 0 0 (logior (ash 10 10) (ash slot 24)))                ; Disable Slot
    (dotimes (k *t4u-hids*)
      (when (eql slot (first (aref (%px-hid) k)))
        (setf (aref (%px-hid) k) nil (%px-halted) (remove k (%px-halted)))
        (setq *t4u-repeat* nil)))))                                      ; a key held as it went

(defun %px-behind (dev)
  "The devices behind the hub DEV."
  (when (= (getf dev :class) 9)
    (let ((mask (1- (ash 1 (* 4 (getf dev :depth 0))))))
      (remove-if-not (lambda (d) (and (eql (getf d :root) (getf dev :root)) (> (getf d :depth 0) (getf dev :depth 0))
                                      (= (logand (getf d :route 0) mask) (getf dev :route 0))))
                     (%px-devices)))))

(defun %px-owned-p (dev)
  "Whether DEV, or something behind it, has another driver's pipes: a disk, a USB Ethernet adapter.  Those
   drivers look after their devices themselves."
  (flet ((has (d) (find (getf d :slot) (%px-ep-handlers) :key #'caar)))
    (or (has dev) (some #'has (%px-behind dev)))))

(defun %px-place (hub p)
  "The place of port P of HUB, or of the root port P."
  (if hub
      (let ((depth (getf hub :depth 0)))
        (list :root (getf hub :root) :depth (+ depth 1) :route (logior (getf hub :route 0) (ash p (* 4 depth)))))
      (list :root p :route 0 :depth 0)))
(defun %px-at (hub p)
  (let ((place (%px-place hub p))) (find-if (lambda (d) (%px-same-place d place)) (%px-devices))))

(defun %px-walk-port (hub p)
  "Reset port P of HUB (NIL: the root port P) and address what is there: whether something is now."
  (if hub
      (let ((st (%px-hub-port-reset hub p)))
        (when (and st (logbitp 1 (car st))) (%px-device (%px-child-place hub p (car st)))))
      (let ((speed (%px-port-reset p)))
        (when speed (%px-device (list :root p :route 0 :depth 0 :speed speed)))))
  (and (%px-at hub p) t))

(defun %px-port-state (hub p)
  "%T4U-PORT-STATE's of port P of HUB, or of the root port P."
  (if hub
      (let ((st (%px-hub-port-status (getf hub :slot) p)))
        (if st (values (logbitp 0 (car st)) (logbitp 0 (cdr st)) t) (values nil nil nil)))
      (let ((sc (%px-r (%px-portsc p)))) (values (logbitp 0 sc) (logbitp 17 sc) t))))

(defun %px-look-at (hub p)
  (multiple-value-bind (on changed said) (%px-port-state hub p)
    (when said
      (let ((dev (%px-at hub p)))
        (unless (and dev (%px-owned-p dev))
          (setf (%px-lost)
                (%t4u-looked (%px-lost) (list (if hub (getf hub :slot) 0) p) on changed dev
                             (lambda ()
                               (if hub
                                   (%px-hub-req (getf hub :slot) #x23 1 16 p 0)      ; C_PORT_CONNECTION
                                   (let ((a (%px-portsc p)))
                                     (%px-w a (logior (logand (%px-r a) #x4E00FFE9) (ash 1 17))))))
                             (lambda ()
                               (%px-say "~A: unplugged" (%px-where dev))
                               (dolist (d (cons dev (%px-behind dev))) (%px-forget d))))))))))

(defun %px-unhalt ()
  "The endpoints that stopped on an error, going again; a device that only errs is enumerated again."
  (dolist (k (shiftf (%px-halted) nil))
    (let ((h (aref (%px-hid) k)))
      (when h
        (let* ((slot (first h)) (dci (second h)) (dev (find slot (%px-devices) :key (lambda (d) (getf d :slot)))))
          (cond ((and (> (incf (seventh h)) 10) dev (not (%px-owned-p dev)))
                 (%px-say "slot ~D stopped answering: its port again" slot)
                 (px-reenumerate dev))
                (t (px-endpoint-reset (list :slot slot) dci (%px-int-ring k))
                   (%px-control slot #x02 1 0 (logior #x80 (ash dci -1)) 0)             ; CLEAR_FEATURE: halt
                   (%px-arm k))))))))

(defun %px-look ()
  "*PX*'s round of looking at ports (t420-usb.lisp %T4U-LOOK's): the root ports, one hub port, what is due."
  (dotimes (i (getf *px* :ports)) (%px-look-at nil (+ i 1)))
  (let ((n (reduce #'+ (%px-devices) :key (lambda (d) (getf d :hub-ports 0)))))
    (when (plusp n)
      (let ((i (mod *t4u-watch-n* n)))
        (dolist (d (%px-devices))
          (let ((ports (getf d :hub-ports 0)))
            (when (< i ports) (%px-look-at d (+ i 1)) (return))
            (decf i ports))))))
  (when (%px-halted) (%px-unhalt))
  (setf (%px-lost)
        (%t4u-lost-due (%px-lost)
                       (lambda (key)
                         (destructuring-bind (slot p) key
                           (let ((hub (and (plusp slot) (find slot (%px-devices) :key (lambda (d) (getf d :slot))))))
                             (or (and (plusp slot) (null hub))
                                 (not (values (%px-port-state hub p)))
                                 (%px-at hub p)
                                 (%px-walk-port hub p))))))))

(defun px-reenumerate (dev)
  "Reset DEV's port and address what is there again (a new slot).  The new device, or NIL."
  (when *px*
    (let ((hub (%px-hub-of dev)) (place nil))
      (%px-forget dev)
      (if hub
          (let* ((p (logand (ash (getf dev :route 0) (* -4 (- (getf dev :depth) 1))) 15))
                 (st (%px-hub-port-reset hub p)))
            (when (and st (logbitp 1 (car st))) (setq place (%px-child-place hub p (car st)))))
          (let ((speed (%px-port-reset (getf dev :root))))
            (when speed (setq place (list :root (getf dev :root) :route 0 :depth 0 :speed speed)))))
      (when place
        (%px-device place)
        (find-if (lambda (d) (%px-same-place d place)) (%px-devices))))))

(defun px-scan-new ()
  "Walk root ports and hub ports with something on them that no device on the list sits at.
   How many devices were added."
  (let ((n (length (%px-devices))))
    (when *px*
      (flet ((walk (hub p)
               (when (and (values (%px-port-state hub p)) (not (%px-at hub p)))
                 (ignore-errors (%px-walk-port hub p)))))
        (dotimes (i (getf *px* :ports)) (walk nil (+ i 1)))
        (dolist (hub (copy-list (%px-devices)))
          (dotimes (i (getf hub :hub-ports 0)) (walk hub (+ i 1)))))
      (- (length (%px-devices)) n))))

;;; ---- the desk's calls ----------------------------------------------------------------------------
(defun %px-enumerate ()
  "Address what is on *PX*'s root ports, bind its keyboards and mice."
  (dotimes (p (getf *px* :ports))
    (let ((speed (ignore-errors (%px-port-reset (+ p 1)))))
      (when speed
        (%px-device (list :root (+ p 1) :route 0 :depth 0 :speed speed))))))

(defun px-start ()
  "Take the xHCI controllers, address what is on their root ports, bind their keyboards and
   mice.  Done once: the boot disk may need it before the desk does (pc-disk.lisp).  The number of
   devices found."
  (unless *px-started*
    (setq *px-started* t *px-log* nil *px-all* nil *px* nil)
    (let ((areas *px-areas*))
      (dolist (bdf (%px-find))
        (loop while (and areas (/= (car areas) #x0F400000) (not (pc-ram-free-p (car areas) (+ (car areas) #x100000))))
              do (pop areas))
        (if (null areas)
            (%px-say "~{~X:~X.~X~}: no memory left for one more controller" bdf)
            (let ((c (handler-case (apply #'%px-take (car areas) bdf)
                       (error (e) (%px-say "~{~X:~X.~X~}: ~A" bdf e) nil))))
              (when c
                (pop areas)
                (setq *px-all* (append *px-all* (list c)))))))
      (when *px-all* (%px-sleep 100))                       ; ports settle after the reset
      (dolist (c *px-all*) (let ((*px* c)) (%px-enumerate)))
      ;; the globals' one: a keyboard's or mouse's, else the first
      (setq *px* (or (find-if (lambda (c) (let ((*px* c)) (some #'identity (%px-hid)))) *px-all*)
                     (first *px-all*)))))
  (reduce #'+ *px-all* :key (lambda (c) (let ((*px* c)) (length (%px-devices))))))

(defun px-poll ()
  "The bound keyboards' and mice's reports since the last call, as desk events; and a look at the ports."
  (dolist (c *px-all*)
    (let ((*px* c))
      (%px-events)
      (when *t4u-watch-due* (%px-look)))))
