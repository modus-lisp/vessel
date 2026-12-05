;;;; psion-rom.lisp IMAGE OUT -- a Psion 5mx PRO quickload ROM for MAME's psion5mxp:
;;;;   sbcl --script tools/psion/psion-rom.lisp /tmp/modus-psion.bin /tmp/modus-psion-rom.bin
;;;; MAME's quickload maps the file as the ROM at 0 (16 MB window) and resets into it.  At 0, a
;;;; pre-stub copies IMAGE (placed at ROM offset #x1000) to RAM #xC0010000 -- where QEMU's -kernel
;;;; would have put it, relative to the RAM base -- and jumps there with r0-r2 = 0: no ATAGs, the
;;;; build names the RAM (MODUS_ARM32_RAM_MB).  Hand-encoded ARM; nothing here needs an assembler.
;;;; It first clears the desk's "on" word (psion-desk.lisp's +PSDESK-ON-ADDR+, VA #x0E041000 = PA
;;;; #xC1F41000): the 5mx's RAM outlives a reset (and MAME's nvram restores it), so a word left by the
;;;; last run would send boot's first characters to panels that do not exist yet.

(defconstant +img-rom+ #x1000)
(defconstant +dest+ #xC0010000)
(defconstant +desk-on-pa+ #xC1F41000)

(defun le32 (w) (loop for i below 4 collect (ldb (byte 8 (* 8 i)) w)))

(let* ((args (cdr sb-ext:*posix-argv*))
       (img (with-open-file (s (first args) :element-type '(unsigned-byte 8))
              (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
                (read-sequence v s) v)))
       (len (* 4 (ceiling (length img) 4)))
       (lits (list +img-rom+ +dest+ (+ +img-rom+ len) +dest+ +desk-on-pa+))
       ;; (:lit REG K) = LDR REG, [pc, #pool+4K]; (:blo N) = BLO to word N
       (code '((:lit 0 4) #xE3A01000 #xE5801000   ; the desk's on word := 0
               (:lit 0 0) (:lit 1 1) (:lit 3 2)
               #xE4904004              ; loop: LDR r4, [r0], #4
               #xE4814004              ;       STR r4, [r1], #4
               #xE1500003              ;       CMP r0, r3
               (:blo 6)
               #xE3A00000 #xE3A01000 #xE3A02000   ; MOV r0/r1/r2, #0
               (:lit 15 3)))           ; LDR pc, =DEST
       (pool (* 4 (length code)))
       (words (loop for c in code for pc from 0 by 4
                    collect (cond ((integerp c) c)
                                  ((eq (first c) :lit)
                                   (logior #xE59F0000 (ash (second c) 12)
                                           (- (+ pool (* 4 (third c))) (+ pc 8))))
                                  (t (logior #x3A000000
                                             (ldb (byte 24 0) (floor (- (* 4 (second c)) (+ pc 8)) 4)))))))
       (stub (mapcan #'le32 (append words lits))))
  (assert (<= (+ +img-rom+ len) #x1000000) () "the image does not fit the 16 MB quickload window")
  (assert (<= (length stub) +img-rom+))
  (with-open-file (o (second args) :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (let ((rom (make-array (+ +img-rom+ len) :element-type '(unsigned-byte 8) :initial-element 0)))
      (replace rom stub)
      (replace rom img :start1 +img-rom+)
      (write-sequence rom o)))
  (format t "~A: stub ~D B, image ~D B -> RAM #x~X~%" (second args) (length stub) (length img) +dest+))
