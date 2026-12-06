;;;; make-font.lisp — the Kindle desk's font: IosevkaTerm rasterized by scribe
;;;; into a grey-coverage atlas the desk blits as it is.
;;;;
;;;;   sbcl --script host/kindle/make-font.lisp TTF PPEM OUT
;;;;
;;;; Run on the build machine (SBCL), not on the Kindle: rasterizing outlines at
;;;; boot would cost the e-reader seconds for the same 95 glyphs every time.
;;;; Needs scribe with brotli-pure and cram beside it (MODUS_SCRIBE_DIR, default
;;;; ~/scribe and its siblings).
;;;;
;;;; OUT, all little-endian:
;;;;   "KFNT"  u16 cell-w  u16 cell-h  u16 baseline  u16 first-code (32)  u16 count (95)
;;;;   then COUNT cells of cell-w x cell-h bytes, row-major, 0 = paper .. 255 = full ink.
;;;; A monospace face, so every glyph is one cell and the desk's text is a grid.

(require :asdf)
(let* ((dir (or (sb-ext:posix-getenv "MODUS_SCRIBE_DIR")
                (namestring (merge-pathnames "scribe/" (user-homedir-pathname)))))
       (root (truename dir)))
  (dolist (name '("scribe/" "brotli-pure/" "cram/"))
    (push (merge-pathnames (concatenate 'string "../" name) root) asdf:*central-registry*)))
(asdf:load-system "scribe" :verbose nil)

(defun main (args)
  (destructuring-bind (ttf ppem-s out) args
    (let* ((ppem (parse-integer ppem-s))
           (bytes (with-open-file (s ttf :element-type '(unsigned-byte 8))
                    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
                      (read-sequence v s) v)))
           (font (scribe:open-font bytes))
           (upem (scribe:font-units-per-em font))
           (scale (/ ppem upem))
           (asc (ceiling (* (scribe:font-ascent font) scale)))
           (desc (ceiling (* (- (scribe:font-descent font)) scale)))
           (cell-h (+ asc desc))
           (cell-w nil)
           (first 32) (count 95)
           (cells '()))
      (loop for code from first below (+ first count)
            for gid = (scribe:font-glyph-index font code)
            do (multiple-value-bind (cov w h left top adv)
                   (scribe:rasterize-glyph font gid ppem)
                 (unless cell-w (setf cell-w (round adv)))
                 (let ((cell (make-array (* cell-w cell-h) :element-type '(unsigned-byte 8)
                                                           :initial-element 0)))
                   ;; (left, top) is the bitmap's origin from the pen, y down; the
                   ;; pen sits on the baseline, ASC rows below the cell's top.
                   (when cov
                     (dotimes (y h)
                       (dotimes (x w)
                         (let ((cx (+ x (round left))) (cy (+ asc (round top) y)))
                           (when (and (< -1 cx cell-w) (< -1 cy cell-h))
                             (setf (aref cell (+ cx (* cy cell-w)))
                                   (max (aref cell (+ cx (* cy cell-w)))
                                        (min 255 (round (* 255 (aref cov (+ x (* y w)))))))))))))
                   (push cell cells))))
      (with-open-file (o out :direction :output :if-exists :supersede
                             :element-type '(unsigned-byte 8))
        (flet ((u16 (v) (write-byte (ldb (byte 8 0) v) o) (write-byte (ldb (byte 8 8) v) o)))
          (map nil (lambda (c) (write-byte (char-code c) o)) "KFNT")
          (u16 cell-w) (u16 cell-h) (u16 asc) (u16 first) (u16 count)
          (dolist (c (nreverse cells)) (write-sequence c o))))
      (format t "~A: ~Dx~D cells, baseline ~D, ~D glyphs~%" out cell-w cell-h asc count))))

(main (cdr sb-ext:*posix-argv*))
