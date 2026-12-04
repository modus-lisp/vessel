;;;; darwin-sign.lisp -- a code-signing identity from the keychain, for modus's mvm/macho-sign.lisp: the certificate
;;;; chain, the team, the common name, and a function that signs with the identity's private key -- by
;;;; Security.framework (SecKeyCreateSignature), so the key never leaves the keychain.  Load after darwin-c.lisp and
;;;; macho-sign.lisp.
;;;;
;;;;   (sign-app "Modus.app" :identifier "org.modus-lisp.modus")      ; the first "Apple Development" identity
;;;;   (sign-exe "modus-sign" :identifier "org.modus-lisp.modus-sign")
;;;;   (signing-identity "Developer ID Application")                  ; (values identity certificate name)
;;;;
;;;; The first use by a program the keychain has not seen asks the person (the login password, "Always Allow"); for a
;;;; program signed by the same team and identifier, Always Allow holds from one build to the next.

(defpackage #:kiln-sign
  (:use #:cl)
  (:export #:signing-identity #:signing-chain #:identity-signer #:sign-app #:sign-exe))

(in-package #:kiln-sign)

#+kiln-c
(progn

(defun %security () (kiln-c:c-library "/System/Library/Frameworks/Security.framework/Security"))

(defun %text (ns) (if (zerop ns) "" (kiln-c:c-string (kiln-c:objc-send ns "UTF8String" :pointer))))

(defun %data-bytes (data)
  "A CFData's bytes, as an octet vector."
  (let* ((n (kiln-c:objc-send data "length" :u64)) (v (make-array n :element-type '(unsigned-byte 8))))
    (when (plusp n) (kiln-c:c-copy-out (kiln-c:objc-send data "bytes" :pointer) v))
    v))

(defun %out () (let ((p (kiln-c:c-alloc 8))) (kiln-c:c-set p 0 0) p))

(defun signing-identity (&optional (prefix "Apple Development"))
  "The keychain's first code-signing identity whose certificate's name starts with PREFIX: (values identity
   certificate name), retained, or NIL."
  (%security)
  (kiln-c:with-autorelease-pool ()
    (let ((query (kiln-c:objc-send (kiln-c:objc-class "NSMutableDictionary") "dictionary" :pointer))
          (out (%out)))
      (flet ((put (k v) (kiln-c:objc-send query "setObject:forKey:" :void (kiln-c:c-variable v) (kiln-c:c-variable k))))
        (put "kSecClass" "kSecClassIdentity")
        (put "kSecMatchLimit" "kSecMatchLimitAll")
        (put "kSecReturnRef" "kCFBooleanTrue"))
      (unwind-protect
           (when (zerop (kiln-c:c-call "SecItemCopyMatching" :s32 query out))
             (let ((all (kiln-c:c-ref out)))
               (multiple-value-prog1
                   (loop for i below (kiln-c:objc-send all "count" :u64)
                         do (let* ((identity (kiln-c:objc-send all "objectAtIndex:" :pointer i)) (cell (%out)))
                              (unwind-protect
                                   (when (zerop (kiln-c:c-call "SecIdentityCopyCertificate" :s32 identity cell))
                                     (let* ((cert (kiln-c:c-ref cell))
                                            (summary (kiln-c:c-call "SecCertificateCopySubjectSummary" :pointer cert))
                                            (name (%text summary)))
                                       (kiln-c:c-call "CFRelease" :void summary)
                                       (if (eql 0 (search prefix name))
                                           (return (values (kiln-c:objc-retain identity) cert name))
                                           (kiln-c:c-call "CFRelease" :void cert))))
                                (kiln-c:c-free cell))))
                 (kiln-c:c-call "CFRelease" :void all))))
        (kiln-c:c-free out)))))

(defun signing-chain (certificate)
  "CERTIFICATE's chain, as the system builds it: DER octet vectors, the leaf first, the root last."
  (%security)
  (let ((cell (%out)))
    (unwind-protect
         (let* ((policy (kiln-c:c-call "SecPolicyCreateBasicX509" :pointer)))
           (kiln-c:c-call "SecTrustCreateWithCertificates" :s32 certificate policy cell)
           (let ((trust (kiln-c:c-ref cell)))
             (kiln-c:c-call "SecTrustEvaluateWithError" :bool trust 0)
             (let ((chain (kiln-c:c-call "SecTrustCopyCertificateChain" :pointer trust)))
               (prog1 (loop for i below (kiln-c:objc-send chain "count" :u64)
                            collect (let ((data (kiln-c:c-call "SecCertificateCopyData" :pointer
                                                               (kiln-c:objc-send chain "objectAtIndex:" :pointer i))))
                                      (prog1 (%data-bytes data) (kiln-c:c-call "CFRelease" :void data))))
                 (kiln-c:c-call "CFRelease" :void chain)
                 (kiln-c:c-call "CFRelease" :void trust)
                 (kiln-c:c-call "CFRelease" :void policy)))))
      (kiln-c:c-free cell))))

(defun identity-signer (identity)
  "A function of octets: their RSA PKCS#1 v1.5 SHA-256 signature by IDENTITY's private key (in the keychain)."
  (%security)
  (let ((cell (%out)))
    (unless (zerop (kiln-c:c-call "SecIdentityCopyPrivateKey" :s32 identity cell))
      (kiln-c:c-free cell)
      (error "sign: the identity's private key is not to be had"))
    (let ((key (kiln-c:c-ref cell)))
      (kiln-c:c-free cell)
      (lambda (octets)
        (kiln-c:with-autorelease-pool ()
          (let* ((data (kiln-c:objc-send (kiln-c:objc-class "NSData") "dataWithBytes:length:" :pointer
                                         (coerce octets '(simple-array (unsigned-byte 8) (*))) (length octets)))
                 (err (%out))
                 (sig (kiln-c:c-call "SecKeyCreateSignature" :pointer key
                                     (kiln-c:c-variable "kSecKeyAlgorithmRSASignatureMessagePKCS1v15SHA256") data err)))
            (unwind-protect
                 (if (zerop sig)
                     (error "sign: the keychain did not sign (~a)"
                            (let ((e (kiln-c:c-ref err)))
                              (if (zerop e) "no reason given" (%text (kiln-c:objc-send e "localizedDescription" :pointer)))))
                     (prog1 (%data-bytes sig) (kiln-c:c-call "CFRelease" :void sig)))
              (kiln-c:c-free err))))))))

(defun %identity (prefix)
  "(values chain team common-name signer) for the identity PREFIX names."
  (multiple-value-bind (identity cert name) (signing-identity prefix)
    (unless identity (error "sign: no code-signing identity named ~a... in the keychain" prefix))
    (let* ((chain (signing-chain cert))
           (subject (modus.macho-sign:certificate-subject (first chain))))
      (values chain (cdr (assoc "2.5.4.11" subject :test #'string=)) (or (cdr (assoc "2.5.4.3" subject :test #'string=)) name)
              (identity-signer identity)))))

(defun sign-app (app &key identifier (identity "Apple Development") (executable "modus") entitlements entitlements-der)
  "APP signed by the keychain's IDENTITY (a name's start), as codesign --force --sign would; ENTITLEMENTS (an XML
   plist's octets) and ENTITLEMENTS-DER (their DER blob) for a device's app."
  (multiple-value-bind (chain team cn signer) (%identity identity)
    (modus.macho-sign:sign-bundle app :identifier identifier :team team :common-name cn :chain chain :signer signer
                                      :executable executable :entitlements entitlements
                                      :entitlements-der entitlements-der)
    (format t "~&sign: ~a, as ~a (team ~a)~%" app cn team)
    app))

(defun sign-exe (exe &key identifier (identity "Apple Development"))
  "The lone executable EXE signed by the keychain's IDENTITY."
  (multiple-value-bind (chain team cn signer) (%identity identity)
    (modus.macho-sign:sign-file exe :identifier identifier :team team :common-name cn :chain chain :signer signer)
    (format t "~&sign: ~a, as ~a (team ~a)~%" exe cn team)
    exe))

) ; #+kiln-c
