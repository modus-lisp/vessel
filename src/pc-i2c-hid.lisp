;;;; pc-i2c-hid.lisp -- a laptop's touchpad on I2C, for the PC desk (x64).
;;;;
;;;; From about 2015 a laptop's touchpad is a HID device on an I2C bus rather than a PS/2 mouse.  Three
;;;; things have to be found, and each has its own place:
;;;;   the bus   a Synopsys DesignWare I2C controller in the chipset: on Intel's a PCI function (class
;;;;             0C8000 or 118000) with Intel's own reset register at +#x204; on AMD's at fixed addresses
;;;;             #xFEDC2000 to #xFEDC5000.
;;;;   the device's address on it   ACPI names it, in a program (the DSDT) that only an interpreter can run.
;;;;             There is none here: the DSDT and SSDTs are searched for the I2C connections written in
;;;;             them (resource descriptor #x8E), and the two addresses most touchpads have are tried too.
;;;;   its HID descriptor   at a register ACPI also names; the few that are in use are tried.  A right one
;;;;             begins 1E 00 00 01, so a wrong one is not taken for it.
;;;; A touchpad starts by reporting as a mouse, its own firmware turning touches into movement, taps and
;;;; two-finger scrolling, until a driver asks for the touches themselves (Microsoft's rules for a
;;;; precision touchpad ask this of it).  That is what is read here; its report descriptor says where in a
;;;; report the buttons, X, Y and wheel are.
;;;;
;;;; It has an interrupt line to say it has something (a GPIO pin, which ACPI names); here it is asked
;;;; every *I2T-PERIOD-MS*: an empty report has the length 0.  A read is queued in the controller in one idle pass and
;;;; its answer taken in a later one, so that the desk does not wait for the bus.
;;;;
;;;; Checked against our QEMU's lpss-i2c-touchpad; NOT YET RUN ON A REAL LAPTOP.

(in-package :cl-user)

(defvar *i2t* nil
  "The touchpad in use: (:base registers :slave address :max octets of the longest report :pointer where its fields are).")
(defvar *i2t-buf* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0) "What was last read.")
(defvar *i2t-asked* nil "Octets of the read under way, or NIL.")
(defvar *i2t-got* 0)
(defvar *i2t-sent* 0)
(defvar *i2t-next* 0 "When (ms) to ask again.")
(defvar *i2t-until* 0 "When (ms) the read under way has taken too long.")
(defvar *i2t-stats* (vector 0 0 0) "Reports, empty reads, failed reads.")
(defparameter *i2t-period-ms* 8)
(defparameter *i2t-addresses* '(#x15 #x2C) "Tried on every bus: ELAN's touchpads, and Synaptics's.")
(defparameter *i2t-registers* '(1 #x20 0) "Where a HID descriptor is looked for.")

(defun %i2t-say (fmt &rest args) (t4-log "touchpad: ~A" (apply #'format nil fmt args)))

;;; ---- the DesignWare controller at BASE --------------------------------------------------------------
(defun %dwi-r (base o) (modus-int::%mmio-read32 (+ base o)))
(defun %dwi-w (base o v) (modus-int::%mmio-write32 (+ base o) v))

(defun %dwi-enable (base on)
  (%dwi-w base #x6C (if on 1 0))
  (%px-wait (lambda () (eq (logbitp 0 (%dwi-r base #x9C)) on)) 30))

(defun %dwi-start (base)
  "The controller at BASE made a master at up to 400 kHz.  T, or NIL: there is none."
  (when (= (%dwi-r base #xFC) #x44570140)                                 ; "DW" and its type
    (%dwi-enable base nil)
    (%dwi-w base 0 #x65)                                                 ; master, fast, repeated starts, no slave
    ;; the clock's halves in ticks of a clock of 100 to 216 MHz: kept if the firmware has set them
    (when (< (%dwi-r base #x1C) 20) (%dwi-w base #x1C 200))
    (when (< (%dwi-r base #x20) 20) (%dwi-w base #x20 320))
    (when (zerop (logand (%dwi-r base #x7C) #xFFFF)) (%dwi-w base #x7C 30))  ; SDA held after SCL falls
    (%dwi-w base #x30 0) (%dwi-w base #x38 0) (%dwi-w base #x3C 0)         ; no interrupts
    t))

(defun %dwi-target (base slave)
  (%dwi-enable base nil) (%dwi-w base 4 slave) (%dwi-r base #x40) (%dwi-enable base t))

(defun %dwi-aborted-p (base) (logbitp 6 (%dwi-r base #x34)))

(defun %dwi-transfer (base slave out n &optional (ms 100))
  "The octets OUT (a list) written to SLAVE, then N read into *I2T-BUF* without letting go of the bus.
   T, or NIL: nobody answers there."
  (%dwi-target base slave)
  (let ((end (+ (%t4u-now-ms) ms)) (sent 0) (got 0) (first (and out t)))
    (loop for (o . more) on out
          do (%dwi-w base #x10 (logior o (if (or more (plusp n)) 0 #x200))))
    (flet ((give-up () (%dwi-r base #x54) (%dwi-r base #x40) (%dwi-enable base nil) (return-from %dwi-transfer nil)))
      (loop
        (loop while (and (< sent n) (< (- sent got) 12))                      ; what the smallest FIFO holds
              do (%dwi-w base #x10 (logior #x100 (if first #x400 0) (if (= sent (- n 1)) #x200 0)))
                 (setq first nil) (incf sent))
        (loop repeat (%dwi-r base #x78)
              do (let ((o (logand (%dwi-r base #x10) #xFF)))
                   (when (< got n) (setf (aref *i2t-buf* got) o) (incf got))))
        (when (or (%dwi-aborted-p base) (> (%t4u-now-ms) end)) (give-up))
        (when (and (= got n) (= (logand (%dwi-r base #x70) #x25) 4))           ; all sent, the bus let go
          (when (%dwi-aborted-p base) (give-up))
          (%dwi-enable base nil)
          (return t))))))

;;; ---- where they are ----------------------------------------------------------------------------------
(defun %i2t-buses ()
  "The I2C controllers: ((base . \"dev.fn\" or the like) ...)."
  (append
   (loop for (bus dev fn id class) in (pc-pci-find '(#x0C8000 #x118000))
         for base = (and (= (logand id #xFFFF) #x8086)
                         (progn (%i2t-awake bus dev fn) (pc-pci-bar bus dev fn 0 #x1000)))
         when (and base (progn (%dwi-w base #x204 0) (%dwi-w base #x204 7)     ; Intel's: out of reset
                               (%dwi-start base)))
           collect (list base (logior (ash dev 16) fn)))
   (when (= (logand (modus-int::pci-config-read 0 0 0 0) #xFFFF) #x1022)
     (loop for base in '(#xFEDC2000 #xFEDC3000 #xFEDC4000 #xFEDC5000)
           when (%dwi-start base) collect (list base nil)))))

(defun %i2t-awake (bus dev fn)
  "PCI function BUS:DEV.FN in power state D0, by its power management capability."
  (when (logbitp 20 (modus-int::pci-config-read bus dev fn 4))
    (let ((at (logand (modus-int::pci-config-read bus dev fn #x34) #xFC)))
      (loop repeat 48 until (zerop at)
            do (let ((v (modus-int::pci-config-read bus dev fn at)))
                 (when (= (logand v #xFF) 1)
                   (let ((s (modus-int::pci-config-read bus dev fn (+ at 4))))
                     (when (logtest s 3)
                       (modus-int::pci-config-write bus dev fn (+ at 4) (logand s (lognot 3)))
                       (%px-sleep 20)))
                   (return))
                 (setq at (logand (ash v -8) #xFC)))))))

;;; ACPI's tables, as octets
(defun %acpi-u32 (a) (mem-ref a :u32))
(defun %acpi-u16 (a) (logior (mem-ref a :u8) (ash (mem-ref (+ a 1) :u8) 8)))
(defun %acpi-u64 (a) (+ (%acpi-u32 a) (ash (%acpi-u32 (+ a 4)) 32)))

(defun %acpi-table-p (a)
  "Whether a whole ACPI table is at A: a length that can be, and octets that add up to nothing."
  (and (< #xFFF a #xFFFFF000)
       (let ((n (%acpi-u32 (+ a 4))))
         (and (< 35 n 2000000)
              (let ((s 0)) (dotimes (i n (zerop (logand s 255))) (setq s (+ s (mem-ref (+ a i) :u8)))))))))

(defun acpi-tables ()
  "The machine's ACPI tables: ((signature address octets) ...), the DSDT with them.  NIL: the loader did not
   say where they are, or they are not whole."
  (let* ((t0 (and (= (mem-ref #x1D280 :u32) #x454C4946) (mem-ref #x1D288 :u32)))
         (rsdp (if t0 (%acpi-u64 (+ t0 64)) 0)) (out nil))
    (when (and (< #xFFF rsdp #xFFFFF000) (= (%acpi-u32 rsdp) #x20445352))         ; "RSD "
      (labels ((sig (a) (map 'string (lambda (i) (code-char (mem-ref (+ a i) :u8))) '(0 1 2 3)))
               (add (a) (when (%acpi-table-p a) (push (list (sig a) a (%acpi-u32 (+ a 4))) out) t)))
        (let* ((x (if (>= (mem-ref (+ rsdp 15) :u8) 2) (%acpi-u64 (+ rsdp 24)) 0))
               (wide (and (plusp x) (%acpi-table-p x))) (root (if wide x (%acpi-u32 (+ rsdp 16)))))
          (when (%acpi-table-p root)
            (loop for a from (+ root 36) below (+ root (%acpi-u32 (+ root 4))) by (if wide 8 4)
                  do (add (if wide (%acpi-u64 a) (%acpi-u32 a))))
            (let ((fadt (find "FACP" out :key #'first :test #'string=)))
              (when fadt
                (or (and (>= (third fadt) 148) (add (%acpi-u64 (+ (second fadt) 140))))
                    (add (%acpi-u32 (+ (second fadt) 40))))))))))
    (nreverse out)))

(defun %acpi-code ()
  "The DSDT and SSDTs: ((address octets) ...)."
  (loop for (s a n) in (acpi-tables) when (member s '("DSDT" "SSDT") :test #'string=) collect (list a n)))

(defun %i2t-acpi-devices (code)
  "The I2C connections written in ACPI's tables CODE: ((slave address . the controller's name) ...)."
  (let ((out nil))
    (loop for (a n) in code
          do (loop for i from (+ a 36) below (+ a n -20)
                   do (when (and (= (mem-ref i :u8) #x8E) (= (mem-ref (+ i 5) :u8) 1) (<= 1 (mem-ref (+ i 3) :u8) 2)
                                 (< 14 (%acpi-u16 (+ i 1)) 96) (<= 6 (%acpi-u16 (+ i 10)) 32))
                        (let* ((slave (%acpi-u16 (+ i 16)))
                               (s (with-output-to-string (o)
                                    (loop for j from (+ i 12 (%acpi-u16 (+ i 10))) below (+ i 3 (%acpi-u16 (+ i 1)))
                                          for c = (mem-ref j :u8) while (< 32 c 127) do (write-char (code-char c) o))))
                               (name (subseq s (let ((d (position #\. s :from-end t))) (if d (+ d 1) 0)))))
                          (when (plusp (length name))
                            (pushnew (cons slave (string-left-trim "\\^" name)) out :test #'equal))))))
    (nreverse out)))

(defun %i2t-acpi-place (name code)
  "The PCI place (device << 16 | function) ACPI gives the device called NAME (four letters), or NIL."
  (when (= (length name) 4)
    (loop for (a n) in code
          do (loop for i from (+ a 36) below (+ a n -32)
                   do (when (and (= (mem-ref i :u8) #x5B) (= (mem-ref (+ i 1) :u8) #x82))        ; Device (
                        (let ((p (+ i 3 (ash (mem-ref (+ i 2) :u8) -6))))                     ; past its length
                          (when (dotimes (k 4 t) (unless (= (mem-ref (+ p k) :u8) (char-code (char name k))) (return nil)))
                            ;; Name (_ADR, ...) near its start
                            (loop for j from (+ p 4) below (min (+ p 64) (+ a n -10))
                                  do (when (and (= (%acpi-u32 j) #x5244415F))                 ; "_ADR"
                                       (case (mem-ref (+ j 4) :u8)
                                         (#x0C (return-from %i2t-acpi-place (%acpi-u32 (+ j 5))))
                                         (#x0B (return-from %i2t-acpi-place (%acpi-u16 (+ j 5)))))))))))))
  nil)

;;; ---- HID ---------------------------------------------------------------------------------------------
(defun hid-input-fields (d)
  "The input fields the report descriptor D (octets) describes: (application usage, report ID or NIL, first bit after the
   ID, bits, signed, relative) each; usages are page << 16 | usage."
  (let ((pos 0) (n (length d)) (page 0) (size 0) (count 0) (id nil) (lmin 0) (stack nil) (bits nil) (out nil)
        (usages nil) (umin nil) (umax nil) (app nil) (depth 0))
    (flet ((u (v len) (if (= len 4) v (logior (ash page 16) v))))
      (loop while (< pos n)
            do (let* ((p (aref d pos)) (len (aref #(0 1 2 4) (logand p 3))) (type (logand (ash p -2) 3)) (tag (ash p -4)) (v 0))
                 (if (= p #xFE)
                     (incf pos (+ 3 (if (< (+ pos 1) n) (aref d (+ pos 1)) 0)))
                     (progn
                       (dotimes (i len) (when (< (+ pos 1 i) n) (setq v (logior v (ash (aref d (+ pos 1 i)) (* 8 i))))))
                       (case type
                         (1 (case tag
                              (0 (setq page v)) (7 (setq size v)) (8 (setq id v)) (9 (setq count v))
                              (1 (setq lmin (if (and (plusp len) (logbitp (- (* 8 len) 1) v)) -1 0)))
                              (10 (push (list page size count id lmin) stack))
                              (11 (let ((s (pop stack))) (when s (destructuring-bind (a b c e f) s (setq page a size b count c id e lmin f)))))))
                         (2 (case tag (0 (push (u v len) usages)) (1 (setq umin (u v len))) (2 (setq umax (u v len)))))
                         (0 (case tag
                              (10 (when (zerop depth) (setq app (car (last usages)))) (incf depth))
                              (12 (setq depth (max 0 (- depth 1))))
                              (8 (let ((cell (or (assoc id bits) (car (push (cons id 0) bits)))) (us (reverse usages)))
                                   (dotimes (i (min count 1024))
                                     (let ((x (cond (us (if (cdr us) (pop us) (car us)))
                                                    ((and umin umax) (min umax (+ umin i))))))
                                       (when (and x (not (logbitp 0 v)))               ; not a constant
                                         (push (list app id x (cdr cell) size (minusp lmin) (logbitp 2 v)) out))
                                       (incf (cdr cell) size))))))
                            (setq usages nil umin nil umax nil)))
                       (incf pos (+ 1 len)))))))
    (nreverse out)))

(defun hid-pointer (fields)
  "Where a mouse's report has its fields: (:id report ID or NIL :buttons (bit ...) :x (bit size signed) :y :wheel), or NIL."
  (let ((x (find-if (lambda (f) (and (= (third f) #x10030) (seventh f))) fields)))
    (when x
      (let ((mine (remove-if-not (lambda (f) (and (eql (first f) (first x)) (eql (second f) (second x)))) fields)))
        (flet ((at (u) (let ((f (find u mine :key #'third))) (and f (list (fourth f) (fifth f) (sixth f))))))
          (and (at #x10031)
               (list :id (second x) :x (at #x10030) :y (at #x10031) :wheel (at #x10038)
                     :buttons (loop for k from 1 to 3 for f = (at (+ #x90000 k)) collect (and f (first f))))))))))

(defun hid-bits (b at bit size signed)
  "The field of SIZE bits at BIT after octet AT of B."
  (let ((v 0) (last (floor (+ bit size -1) 8)))
    (loop for i from last downto (floor bit 8)
          do (setq v (logior (ash v 8) (if (< (+ at i) (length b)) (aref b (+ at i)) 0))))
    (setq v (logand (ash v (- (mod bit 8))) (- (ash 1 size) 1)))
    (if (and signed (logbitp (- size 1) v)) (- v (ash 1 size)) v)))

(defun %i2t-u16 (o) (logior (aref *i2t-buf* o) (ash (aref *i2t-buf* (+ o 1)) 8)))

(defun %i2t-descriptor (base slave)
  "SLAVE's HID descriptor in *I2T-BUF*: the register it was at, or NIL."
  (dolist (r *i2t-registers*)
    (cond ((not (%dwi-transfer base slave (list (logand r 255) (ash r -8)) 30))
           (when (eql r (first *i2t-registers*)) (return nil)))                   ; nobody there
          ((and (= (%i2t-u16 0) 30) (= (%i2t-u16 2) #x100)) (return r)))))

(defun %i2t-try (base slave)
  "The device at SLAVE taken if it is a touchpad (or a mouse).  True, or NIL."
  (let ((r (%i2t-descriptor base slave)))
    (when r
      (let ((dl (%i2t-u16 4)) (dr (%i2t-u16 6)) (max (%i2t-u16 10)) (cmd (%i2t-u16 16)) (vid (%i2t-u16 20)) (pid (%i2t-u16 22)))
        (flet ((command (op) (%dwi-transfer base slave (list (logand cmd 255) (ash cmd -8) 0 op) 0)))
          (command 8) (%px-sleep 60)                                         ; SET_POWER on
          (command 1) (%px-sleep 100)                                        ; RESET: a mouse again
          (%dwi-transfer base slave nil 2))                                   ; "reset done", an empty report
        (let* ((d (and (< 0 dl 4096)
                       (progn (when (> dl (length *i2t-buf*))
                                (setq *i2t-buf* (make-array dl :element-type '(unsigned-byte 8) :initial-element 0)))
                              (%dwi-transfer base slave (list (logand dr 255) (ash dr -8)) dl 500))
                       (subseq *i2t-buf* 0 dl)))
               (p (and d (hid-pointer (ignore-errors (hid-input-fields d))))))
          (%i2t-say "~(~4,'0X:~4,'0X~) at ~(~X~), its descriptor at ~(~X~)~:[: no mouse's report in it~;~]" vid pid slave r p)
          (when p
            (setq *i2t* (list :base base :slave slave :max (max 4 (min max (length *i2t-buf*))) :pointer p)
                  *i2t-asked* nil *i2t-next* 0)
            (%dwi-target base slave)
            t))))))

(defun pc-i2c-hid-start ()
  "Find the laptop's touchpad on I2C and use it: true, or NIL when there is none."
  (let ((buses (%i2t-buses)))
    (when buses
      (let* ((code (%acpi-code)) (named (%i2t-acpi-devices code))
             (at (mapcar (lambda (n) (cons (car n) (%i2t-acpi-place (cdr n) code))) named)))
        (%i2t-say "~D I2C bus~:P~@[; ACPI names~{ ~(~X~)~}~]" (length buses) (remove-duplicates (mapcar #'car named)))
        (or (loop for (base place) in buses
                  thereis (some (lambda (slave) (ignore-errors (%i2t-try base slave)))
                                (remove-duplicates
                                 (append (loop for (slave . where) in at
                                               when (and (<= 8 slave #x77) (or (null where) (null place) (eql where place))) collect slave)
                                         *i2t-addresses*)
                                 :from-end t)))
            (progn (%i2t-say "none answers") nil))))))

;;; ---- reports -----------------------------------------------------------------------------------------
(defun %i2t-report ()
  "The report in *I2T-BUF*, its length first, as desk events."
  (let ((n (%i2t-u16 0)) (p (getf *i2t* :pointer)))
    (if (<= n 2)
        (incf (svref *i2t-stats* 1))
        (let ((id (getf p :id)))
          (incf (svref *i2t-stats* 0))
          (when (or (null id) (= (aref *i2t-buf* 2) id))
            (let ((at (if id 3 2)) (buttons 0))
              (flet ((f (k) (let ((w (getf p k))) (if w (hid-bits *i2t-buf* at (first w) (second w) (third w)) 0))))
                (loop for bit in (getf p :buttons) for k from 0
                      do (when (and bit (= 1 (hid-bits *i2t-buf* at bit 1 nil))) (setq buttons (logior buttons (ash 1 k)))))
                (%t4u-pointer (f :x) (f :y) buttons (f :wheel)))))))))

(defun pc-i2c-hid-poll ()
  "The desk's: the read under way looked at, or the next one begun.  Never waits."
  (when *i2t*
    (let ((base (getf *i2t* :base)) (max (getf *i2t* :max)) (now (%t4u-now-ms)))
      (flet ((again (after) (setq *i2t-asked* nil *i2t-next* (+ now after))))
        (cond (*i2t-asked*
               (loop repeat (%dwi-r base #x78)
                     do (let ((o (logand (%dwi-r base #x10) #xFF)))
                          (when (< *i2t-got* *i2t-asked*) (setf (aref *i2t-buf* *i2t-got*) o) (incf *i2t-got*))))
               (cond ((or (%dwi-aborted-p base) (> now *i2t-until*))
                      (incf (svref *i2t-stats* 2))
                      (%dwi-r base #x54) (%dwi-target base (getf *i2t* :slave))
                      (again 100))
                     ((= *i2t-got* *i2t-asked*)
                      (let ((some (> (%i2t-u16 0) 2)))
                        (%i2t-report)
                        (again (if some 0 *i2t-period-ms*))))                      ; more may be waiting
                     (t (%i2t-ask base))))
              ((>= now *i2t-next*)
               (setq *i2t-asked* max *i2t-got* 0 *i2t-sent* 0 *i2t-until* (+ now 200))
               (%i2t-ask base)))))))

(defun %i2t-ask (base)
  "As many of the read's octets asked for as the controller surely holds."
  (loop while (and (< *i2t-sent* *i2t-asked*) (< (- *i2t-sent* *i2t-got*) 16))
        do (%dwi-w base #x10 (logior #x100 (if (= *i2t-sent* (- *i2t-asked* 1)) #x200 0)))
           (incf *i2t-sent*)))
