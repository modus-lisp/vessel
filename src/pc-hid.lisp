;;;; pc-hid.lisp -- what a USB or I2C input device's report descriptor says is in its reports.
;;;;
;;;; A keyboard or mouse of the "boot" kind has a report every driver knows.  Any other device -- a laptop's
;;;; touchpad on I2C (pc-i2c-hid.lisp), the tablet that is a virtual machine's pointer, a touchscreen
;;;; (pc-xhci.lisp) -- describes its own, in a small language of its own (USB's HID 1.11, 6.2.2).  This reads
;;;; that, finds a pointer's fields in it, and turns such reports into the desk's events.

(in-package :cl-user)

(defun hid-input-fields (d)
  "The input fields the report descriptor D (octets) describes: (application usage, report ID or NIL, first bit after the
   ID, bits, signed, relative, the largest value) each; usages are page << 16 | usage."
  (let ((pos 0) (n (length d)) (page 0) (size 0) (count 0) (id nil) (lmin 0) (lmax 0) (stack nil) (bits nil) (out nil)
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
                              (2 (setq lmax v))
                              (10 (push (list page size count id lmin lmax) stack))
                              (11 (let ((s (pop stack))) (when s (destructuring-bind (a b c e f g) s
                                                                       (setq page a size b count c id e lmin f lmax g)))))))
                         (2 (case tag (0 (push (u v len) usages)) (1 (setq umin (u v len))) (2 (setq umax (u v len)))))
                         (0 (case tag
                              (10 (when (zerop depth) (setq app (car (last usages)))) (incf depth))
                              (12 (setq depth (max 0 (- depth 1))))
                              (8 (let ((cell (or (assoc id bits) (car (push (cons id 0) bits)))) (us (reverse usages)))
                                   (dotimes (i (min count 1024))
                                     (let ((x (cond (us (if (cdr us) (pop us) (car us)))
                                                    ((and umin umax) (min umax (+ umin i))))))
                                       (when (and x (not (logbitp 0 v)))               ; not a constant
                                         (push (list app id x (cdr cell) size (minusp lmin) (logbitp 2 v) lmax) out))
                                       (incf (cdr cell) size))))))
                            (setq usages nil umin nil umax nil)))
                       (incf pos (+ 1 len)))))))
    (nreverse out)))

(defun hid-pointer (fields)
  "Where a pointer's report has its fields: (:id report ID or NIL :x (bit size signed) :y :wheel :buttons (bit ...)
   :max (X Y) when it says places and not movements), or NIL.  A mouse, or a tablet as a virtual machine's
   pointer is one, or a touchscreen: its first finger, the button down while it touches."
  (flet ((of (x)
           (let ((mine (remove-if-not (lambda (f) (and (eql (first f) (first x)) (eql (second f) (second x)))) fields)))
             (flet ((at (u) (let ((f (find u mine :key #'third))) (and f (list (fourth f) (fifth f) (sixth f)))))
                    (top (u) (let ((f (find u mine :key #'third))) (if f (eighth f) 0))))
               (and (at #x10031) (or (seventh x) (and (plusp (top #x10030)) (plusp (top #x10031))))
                    (list :id (second x) :x (at #x10030) :y (at #x10031) :wheel (at #x10038)
                          :max (and (not (seventh x)) (list (top #x10030) (top #x10031)))
                          :buttons (if (eql (first x) #xD0004)
                                       (list (first (at #xD0042)))
                                       (loop for k from 1 to 3 collect (first (at (+ #x90000 k)))))))))))
    (or (some (lambda (f) (and (= (third f) #x10030) (seventh f) (of f))) fields)
        (some (lambda (f) (and (= (third f) #x10030) (not (seventh f)) (member (first f) '(#x10001 #x10002 #xD0004)) (of f)))
              fields))))

(defun hid-bits (b at bit size signed)
  "The field of SIZE bits at BIT after octet AT of B."
  (let ((v 0) (last (floor (+ bit size -1) 8)))
    (loop for i from last downto (floor bit 8)
          do (setq v (logior (ash v 8) (if (< (+ at i) (length b)) (aref b (+ at i)) 0))))
    (setq v (logand (ash v (- (mod bit 8))) (- (ash 1 size) 1)))
    (if (and signed (logbitp (- size 1) v)) (- v (ash 1 size)) v)))

(defun hid-pointer-report (p b at)
  "The report whose octets begin at AT of the vector B, its ID first when it has one, by HID-POINTER's P: as desk
   events.  NIL when it is some other report."
  (let ((id (getf p :id)))
    (when (or (null id) (= (aref b at) id))
      (let ((at (if id (+ at 1) at)) (buttons 0) (max (getf p :max)))
        (flet ((f (k) (let ((w (getf p k))) (if w (hid-bits b at (first w) (second w) (third w)) 0))))
          (loop for bit in (getf p :buttons) for k from 0
                do (when (and bit (= 1 (hid-bits b at bit 1 nil))) (setq buttons (logior buttons (ash 1 k)))))
          (if max
              (%t4u-pointer-at (floor (* (f :x) (- *t4-w* 1)) (first max)) (floor (* (f :y) (- *t4-h* 1)) (second max))
                               buttons (f :wheel))
              (%t4u-pointer (f :x) (f :y) buttons (f :wheel)))
          t)))))
