;;;; tools/palm/signer/tls-roots.lisp -- the Signer's TLS trust anchors, from the build machine's CA
;;;; bundle (as every image of ours that speaks TLS takes them: vessel zero-boot, kiln):
;;;;
;;;;   sbcl --script tools/palm/signer/tls-roots.lisp OUT.lisp|OUT.bin DIR...
;;;;
;;;; DIRs: seal and what it needs (natrium, cl-transport).  TLS_CA_BUNDLE names the bundle, else the
;;;; system's.
;;;; OUT sets tls.lisp's *TLS-ROOTS* -- each root cut to what path validation reads: its subject as
;;;; seal renders it, its SubjectPublicKeyInfo, its expiry -- and *TLS-BUILT*.  Roots that are not CAs
;;;; (seal would not anchor to them) and names seal renders outside Latin-1 are left out.  Nothing in
;;;; the repository holds the roots: OUT is made for each build.
;;;; OUT.bin is the records alone, for the Palm's payload (tls.lisp takes the entry tls-roots.bin):
;;;; a source file's literal would stay in the image's quote pool, 2 octets of text an octet.
;;;; Both start with a record of no subject and no key whose expiry is the build time.

(require :asdf)
(defun %arg (i) (nth i sb-ext:*posix-argv*))
(asdf:initialize-source-registry
 `(:source-registry ,@(mapcar (lambda (d) `(:tree ,(truename d))) (nthcdr 2 sb-ext:*posix-argv*))
                    :ignore-inherited-configuration))
(handler-bind ((warning #'muffle-warning)) (asdf:load-system :seal))

(let* ((out (%arg 1))
       (bundle (or (sb-ext:posix-getenv "TLS_CA_BUNDLE")
                   (find-if #'probe-file '("/etc/ssl/certs/ca-certificates.crt" "/etc/pki/tls/certs/ca-bundle.crt"
                                           "/etc/ssl/cert.pem"))
                   (error "no CA bundle here: name one")))
       (now (get-universal-time))
       (bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
       (kept 0) (left 0))
  (flet ((put (b) (vector-push-extend b bytes))
         (put16 (n) (vector-push-extend (ash n -8) bytes) (vector-push-extend (logand n 255) bytes)))
    (put16 0) (put16 0) (put (ldb (byte 8 32) now)) (put16 (ldb (byte 16 16) now)) (put16 (ldb (byte 16 0) now))
    (dolist (der (seal:pem-certificates (seal::read-file-string bundle)))
      (let* ((c (ignore-errors (seal::parse-certificate der)))
             (subject (and c (seal::certificate-subject c)))
             (spki (and c (seal::spki-raw (seal::certificate-spki c))))
             (after (and c (seal::certificate-not-after-univ c))))
        (if (and c (seal::certificate-ca-p c) after (> after now) subject
                 (every (lambda (ch) (< (char-code ch) 256)) subject) (< (length subject) 65536))
            (progn (incf kept)
                   (put16 (length subject)) (loop for ch across subject do (put (char-code ch)))
                   (put16 (length spki)) (loop for b across spki do (put b))
                   (put (ldb (byte 8 32) after)) (put16 (ldb (byte 16 16) after)) (put16 (ldb (byte 16 0) after)))
            (incf left)))))
  (if (string-equal (pathname-type out) "bin")
      (with-open-file (s out :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
        (write-sequence bytes s))
  (with-open-file (s out :direction :output :if-exists :supersede)
    (format s ";;;; Made by tools/palm/signer/tls-roots.lisp from ~A: ~D roots, ~D octets.~%" bundle kept (length bytes))
    (format s "(in-package :modus.mvm)~%(tls-use-roots (%tl-hex \"")
    (loop for b across bytes do (format s "~(~2,'0x~)" b))
    (format s "\"))~%")))
  (format t "~A: ~D roots (~D left out), ~D octets~%" out kept left (length bytes)))
