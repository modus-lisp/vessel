;;;; app-windows-test-png.lisp -- a test picture for the app suites (app-windows-test.lisp, app-windows-win32-test.lisp):
;;;; a PNG written without a PNG library -- its data stored, not compressed.

(defpackage #:app-windows-test-png (:use #:cl) (:export #:write-test-png))
(in-package #:app-windows-test-png)

(defun write-test-png (path)
  "A 128 x 64 PNG: its left half transparent, its right half blue -- so a thumbnail over red shows both."
  (let ((w 128) (h 64))
    (with-open-file (o path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence (png-bytes w h (lambda (x y) (declare (ignore y)) (if (< x 64) '(0 0 0 0) '(0 0 255 255)))) o))))

(defun crc32 (bytes)
  (let ((c #xFFFFFFFF))
    (loop for b across bytes
          do (setf c (logxor c b))
             (dotimes (k 8) (setf c (if (logbitp 0 c) (logxor #xEDB88320 (ash c -1)) (ash c -1)))))
    (logxor c #xFFFFFFFF)))

(defun adler32 (bytes)
  (let ((a 1) (b 0))
    (loop for x across bytes do (setf a (mod (+ a x) 65521) b (mod (+ b a) 65521)))
    (logior (ash b 16) a)))

(defun png-bytes (w h px)
  "A PNG of W x H RGBA, PX (x y) -> (r g b a): its data stored, not compressed."
  (let ((raw (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (dotimes (y h)
      (vector-push-extend 0 raw)
      (dotimes (x w) (dolist (c (funcall px x y)) (vector-push-extend c raw))))
    (labels ((u32 (v to) (dolist (s '(24 16 8 0)) (vector-push-extend (ldb (byte 8 s) v) to)))
             (chunk (type data)
               (u32 (length data) out)
               (let ((td (concatenate '(vector (unsigned-byte 8)) (map 'vector #'char-code type) data)))
                 (loop for b across td do (vector-push-extend b out))
                 (u32 (crc32 td) out))))
      (loop for b in '(137 80 78 71 13 10 26 10) do (vector-push-extend b out))
      (let ((ihdr (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
        (u32 w ihdr) (u32 h ihdr)
        (loop for b in '(8 6 0 0 0) do (vector-push-extend b ihdr))
        (chunk "IHDR" ihdr))
      ;; zlib, stored blocks of at most 65535 bytes
      (let ((z (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
        (vector-push-extend #x78 z) (vector-push-extend #x01 z)
        (loop for start from 0 below (length raw) by 65535
              do (let* ((end (min (length raw) (+ start 65535))) (n (- end start)))
                   (vector-push-extend (if (= end (length raw)) 1 0) z)
                   (vector-push-extend (ldb (byte 8 0) n) z) (vector-push-extend (ldb (byte 8 8) n) z)
                   (vector-push-extend (ldb (byte 8 0) (lognot n)) z) (vector-push-extend (ldb (byte 8 8) (lognot n)) z)
                   (loop for i from start below end do (vector-push-extend (aref raw i) z))))
        (u32 (adler32 raw) z)
        (chunk "IDAT" z))
      (chunk "IEND" (make-array 0 :element-type '(unsigned-byte 8))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

