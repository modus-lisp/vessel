;;;; zero-rfbs.lisp — the Zero's desk as an RFB server over the board's SOCKETS.
;;;;
;;;; zero-rfb.lisp serves the desk on net/ip.lisp's single TCP connection, from the USB thread,
;;;; for a gateway at the other end of the cable.  The gateway now runs ON the board
;;;; (zero-gateway.lisp) and reaches the desk over LOOPBACK -- which is modus's many-connection
;;;; TCP (net/tcp-conns.lisp), not the kernel's one connection -- so this is the same server on
;;;; SB-BSD-SOCKETS.
;;;;
;;;; NO THREADS OF ITS OWN.  It used to be a listener thread and, per client, a reader and a sender
;;;; -- and modus never gives an exited thread's slot back, so every session the phone opened cost
;;;; the board two of its twelve slots for good.  It now runs on an event loop (cl-transport's,
;;;; the gateway's own NET-LOOP when RFBS-START is given it): the listener and each client are
;;;; socket watches, the client's messages are parsed from whatever bytes have arrived, and the
;;;; sender is a 10 ms timer.  Writes do not wait: a loopback write appends to the peer's buffer.
;;;;
;;;; RFB 3.8, security None, out of the HDMI scanout buffer (32-bit XRGB, BGRX in memory; swapped
;;;; to RGBX when the client asks for red at shift 0, noVNC's default).  ZRLE when the client
;;;; offers it (one persistent zlib stream per client, cram), else TRLE, else Raw: a raw 640x480
;;;; frame is 1.2 MB, and through DTLS on a Zero the link carries a few KB/s.  An incremental
;;;; request is answered with the rows that changed since the last update, as one rectangle;
;;;; nothing changed, the sender looks again in 10 ms (a look with nothing drawn is one compare).
;;;;
;;;;   (kiln-zero-rfbs:rfbs-start :loop L)    ; 127.0.0.1:5900; :address "0.0.0.0" to open it up
;;;;
;;;; IN THE SAME PROCESS, NO SOCKET.  A gateway that runs beside the desk need not reach it over
;;;; loopback at all: RFBS-ATTACH makes a client whose output is a function's argument (the
;;;; gateway's SCTP send) and RFBS-INPUT hands it what the viewer sent.  Without an event loop,
;;;; whoever drives the desk calls RFBS-TICK -- the T420 desk, from its frame loop.
;;;;
;;;; OTHER SCREENS.  *SCREEN* replaces the HDMI scanout: the T420 reads its desk's framebuffer
;;;; (vessel src/t420-desk.lisp); *ENCODINGS* is the order the server prefers -- TRLE first on a
;;;; machine where deflate costs more than the link (264 ms a frame on the T420).

(defpackage #:kiln-zero-rfbs
  (:use #:cl)
  (:export #:rfbs-start #:rfbs-stop #:rfbs-status #:*rfbs-port*
           #:rfbs-attach #:rfbs-input #:rfbs-detach #:rfbs-tick #:*screen* #:*encodings*))
(in-package #:kiln-zero-rfbs)

(defvar *rfbs-port* 5900)
(defvar *listener* nil)
(defvar *loop* nil "The event loop this server runs on.")
(defvar *clients* nil)
(defvar *lock* nil "Guards *CLIENTS* and *EVENTS*.")
(defvar *events* nil "Desk events from clients, newest first (the desk's encoding, kiln-zero).")
(defvar *screen* nil
  "NIL for the Zero's HDMI scanout, else a plist of the screen's functions:
   :GEOMETRY (no arguments; values address pitch width height -- address and pitch may be NIL)
   :COPY-ROW (Y ADDRESS BYTES; screen row Y to raw memory at ADDRESS, BYTES long, as 32-bit
   B,G,R,X pixels -- ADDRESS is a row buffer's, and nothing may allocate before the copy)
   or, where a collection can run during a copy (threads that share a heap and are preempted),
   :FILL-ROW (Y ROW; screen row Y into the byte vector ROW itself)
   and optionally :ROW-DIFF (A B FROM TO; the pixels FROM..TO-1 of the 32-bit rows at raw
   addresses A and B: (values FIRST LAST+1) where they differ, or NIL -- a native compare).")
(defvar *encodings* '(16 15 0)
  "The encodings this server sends, best first; a client gets the first it offered (Raw, 0, when
   it offered none of them).  16 ZRLE, 15 TRLE, 0 Raw.")

(defclass client ()
  ((sock :initarg :sock :initform nil :reader cl-sock) ; cl-transport TCP-SOCKET, or NIL ...
   (sink :initarg :sink :initform nil :reader cl-sink) ; ... and a function of the bytes to send
   (ready :initarg :ready :initform nil :reader cl-ready) ; NIL, or a function: may it send now?
   (in :initform (make-array 0 :element-type '(unsigned-byte 8)) :accessor cl-in) ; unparsed bytes
   (out :initform (make-array 4096 :element-type '(unsigned-byte 8))
        :accessor cl-out)                               ; what the next %FLUSH sends...
   (outn :initform 0 :accessor cl-outn)                 ; ...its first OUTN bytes
   (phase :initform :version :accessor cl-phase)      ; :version :security :init :normal
   (timer :initform nil :accessor cl-timer)           ; the sender's tick
   (seen :initform nil :accessor cl-seen)             ; *KZ-DAMAGE* at the last look
   (looked :initform 0 :accessor cl-looked)           ; when that was
   (sent :initform nil :accessor cl-sent)             ; per row, the desk's stamp last sent
   (rects :initform nil :accessor cl-rects)           ; the desk's column-ring count at the last look
   (want :initform nil :accessor cl-want)            ; NIL, :incremental or :full
   (ahead :initform 1 :accessor cl-ahead)            ; updates we may send before one is asked for
   (swap :initform nil :accessor cl-swap)            ; client wants red at shift 0
   (bpp :initform 32 :accessor cl-bpp)               ; the client's pixel format: 32, or 16 ...
   (shifts :initform '(16 8 0) :accessor cl-shifts)  ; ... red green blue shifts (16 bpp: 0 5 10)
   (mask :initform 0 :accessor cl-mask)              ; pointer buttons last seen
   (prev :initform nil :accessor cl-prev)            ; the frame last sent, rows of bytes
   (scratch :initform nil :accessor cl-scratch)      ; rows being compared against PREV
   (frames :initform 0 :accessor cl-frames)
   (encodings :initform nil :accessor cl-encodings) ; what SetEncodings offered
   (zs :initform nil :accessor cl-zs)                ; the connection's zlib stream (ZRLE)
   (bytes :initform 0 :accessor cl-bytes)            ; encoded bytes sent
   (open :initform t :accessor cl-open)))

;;; cl-transport is loaded after this file in a core, so its functions are named at call time
(defun %ct (pkg name &rest args)
  (apply (symbol-function (find-symbol name pkg)) args))
(defun %lp (name &rest args) (apply #'%ct "CL-TRANSPORT.LOOP" name args))
(defun %sk (name &rest args) (apply #'%ct "CL-TRANSPORT.SOCKETS" name args))

;;; ---- the screen ---------------------------------------------------------------------------

(defun %geometry ()
  "(values scanout-address pitch width height) of the HDMI console's framebuffer, or of *SCREEN*."
  (let ((g (getf *screen* :geometry)))
    (if g
        (funcall g)
        (values (modus-int::hcon-get #x04) (modus-int::hcon-get #x08)
                (modus-int::hcon-get #x0C) (modus-int::hcon-get #x10)))))

(defun %data-address (v)
  "Where byte vector V's elements start (V must not move before the address is used)."
  ;; %VAL->WORD, the register itself -- NOT %GC-WORD-OF through #x100050A0: that word is the
  ;; hosted window's scratch, and on bare x64 it is an ordinary HEAP address.  Every row looked
  ;; at stored the row there, over whatever lived at it -- on the T420 gateway an element of a
  ;; live vector of conses, so the ICE, SCTP-stats and relay-TLS code all failed with
  ;; "#(...a desk row...) is not of type LIST" a while into a session, layout permitting.
  (let ((off (%data-offset)))               ; first: finding it allocates, and V could move
    (+ (modus-int::%val->word v) off)))

(defvar *data-offset* nil "From a byte vector's word to its first element; %DATA-OFFSET.")
(defun %data-offset ()
  "From a byte vector's word (%VAL->WORD) to its first element: found once, by looking for a
   known vector's bytes -- 7 on x64 and AArch64, another number on a 32-bit target's layout
   (the PowerPC Mac's)."
  (or *data-offset*
      (setf *data-offset*
            (let* ((v (make-array 16 :element-type '(unsigned-byte 8)))
                   (w (progn (dotimes (i 16) (setf (aref v i) (- 200 (* 7 i))))
                             (modus-int::%val->word v))))
              (or (loop for d from -16 to 32
                        when (loop for i below 16
                                   always (eql (cl-user::mem-ref (+ w d i) :u8) (- 200 (* 7 i))))
                          return d)
                  (error "rfbs: no byte vector layout found"))))))

(defvar *big-endian* :unknown)
(defun %big-endian-p ()
  "True on a big-endian machine (the PowerPC Mac): a row's B,G,R,X bytes are not then the
   32-bit word #xXXRRGGBB."
  (if (eq *big-endian* :unknown)
      (setf *big-endian*
            (let ((v (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(1 0 0 0))))
              (/= 1 (cl-user::mem-ref (%data-address v) :u32))))
      *big-endian*))

(defun %row-diff-octets (a b from n)
  "(values FIRST LAST+1), the pixels FROM..N-1 where row buffers A and B differ, or NIL.  By
   AREF, never an address: where a thread's time slice can end in a loop (the PowerPC Mac),
   another's allocation may move the rows; and a word is a bignum there."
  (declare (type (simple-array (unsigned-byte 8) (*)) a b) (fixnum from n)
           (optimize (speed 3) (safety 0)))
  (let ((o (* 4 from)) (end (* 4 n)))
    (declare (fixnum o end))
    (loop (when (>= o end) (return-from %row-diff-octets nil))
          (unless (and (eq (aref a o) (aref b o)) (eq (aref a (+ o 1)) (aref b (+ o 1)))
                       (eq (aref a (+ o 2)) (aref b (+ o 2))))
            (return))
          (setq o (+ o 4)))
    (let ((e (- end 4)))
      (declare (fixnum e))
      (loop (unless (and (> e o) (eq (aref a e) (aref b e)) (eq (aref a (+ e 1)) (aref b (+ e 1)))
                         (eq (aref a (+ e 2)) (aref b (+ e 2))))
              (return))
            (setq e (- e 4)))
      (values (ash o -2) (+ 1 (ash e -2))))))

(defun %row-diff (a b &optional (from 0) to)
  "(values FIRST LAST+1), the byte range where row buffers A and B differ, or NIL -- four bytes
   per load.  CL:MISMATCH did this a byte at a time through the generic sequence path and was
   99% of the sender's time on the board.  FROM and TO (pixels) bound where to look."
  (let* ((n (min (floor (length a) 4) (or to most-positive-fixnum)))
         (native (getf *screen* :row-diff)))
    (when (or native (%big-endian-p))
      (multiple-value-bind (m e)
          (if native
              (funcall native (%data-address a) (%data-address b) (max 0 from) n)
              (%row-diff-octets a b (max 0 from) n))
        (return-from %row-diff (and m (values (* 4 m) (* 4 e))))))
    (let ((pa (%data-address a)) (pb (%data-address b)) (lo nil))
      (loop for k from (max 0 from) below n do
        (unless (eql (cl-user::mem-ref (+ pa (* 4 k)) :u32) (cl-user::mem-ref (+ pb (* 4 k)) :u32))
          (setf lo k)
          (return)))
      (when lo
        (let ((hi lo))
          (loop for k from (1- n) above lo
                do (unless (eql (cl-user::mem-ref (+ pa (* 4 k)) :u32)
                                (cl-user::mem-ref (+ pb (* 4 k)) :u32))
                     (setf hi k)
                     (return)))
          (values (* 4 lo) (* 4 (1+ hi))))))))

(defun %copy-rows (rows y0 y1)
  "Scanout rows Y0..Y1-1 into the byte vectors of ROWS, with the console's native copy -- in ONE
   call on the screen thread when there is one (it uses the same scratch block for its presents).
   A call per row was 480 cross-core round trips a frame."
  (let ((copy (getf *screen* :copy-row)) (fill (getf *screen* :fill-row)))
    (when fill
      (loop for y from y0 below y1 do (funcall fill y (aref rows y)))
      (return-from %copy-rows rows))
    (when copy
      (loop for y from y0 below y1
            do (let ((row (aref rows y)))
                 (funcall copy y (%data-address row) (length row))))
      (return-from %copy-rows rows)))
  (multiple-value-bind (fb pitch w) (%geometry)
    (let* ((rb (* 4 w))
           (fn (lambda ()
                 (loop for y from y0 below y1
                       do (modus-int::hcon-ncopy (%data-address (aref rows y)) (+ fb (* y pitch)) rb))
                 0))
           (scr (and (boundp 'cl-user::*kz-scr*) (symbol-value 'cl-user::*kz-scr*))))
      (if scr (modus-int::bt-call scr fn) (funcall fn))
      rows)))

(defun %row-buffers (prev)
  "PREV when it is a vector of row buffers the screen's shape, else a fresh one."
  (multiple-value-bind (fb pitch w h) (%geometry)
    (declare (ignore fb pitch))
    (let ((rb (* 4 w)))
      (if (and prev (= (length prev) h) (= (length (aref prev 0)) rb))
          prev
          (let ((v (make-array h)))
            (dotimes (y h v)
              (setf (aref v y) (make-array rb :element-type '(unsigned-byte 8)))))))))

(defun %grab (prev)
  "The screen now, as a fresh vector of row byte vectors (PREV is left as it was)."
  (let ((rows (%row-buffers nil)))
    (declare (ignorable prev))
    (%copy-rows rows 0 (length rows))))

;;; ---- writing ------------------------------------------------------------------------------
;;; Into the client's OUT buffer; %FLUSH sends it in one write.

(defun %room (c n)
  "C's OUT buffer, with room for N more bytes.  A simple vector and a count, not an adjustable
   vector: its every AREF and fill-pointer step was a generic call, and consed 32 bytes a byte
   on the T420."
  (let* ((out (cl-out c)) (need (+ (cl-outn c) n)))
    (if (<= need (length out))
        out
        (let ((new (make-array (max need (* 2 (length out))) :element-type '(unsigned-byte 8))))
          (replace new out :end2 (cl-outn c))
          (setf (cl-out c) new)))))
(defun %u8 (c n)
  (let ((out (%room c 1)) (k (cl-outn c)))
    (setf (aref out k) (logand n 255) (cl-outn c) (1+ k))))
(defun %u16 (c n) (%u8 c (ash n -8)) (%u8 c n))
(defun %u32 (c n) (%u16 c (ash n -16)) (%u16 c (logand n #xFFFF)))
(defun %put (c v &key (end (length v)))
  (let ((out (%room c end)) (k (cl-outn c)))
    (setf (cl-outn c) (+ k end))
    (replace out v :start1 k :end2 end)))

(defun %flush (c)
  (let ((out (cl-out c)) (n (cl-outn c)))
    (when (plusp n)
      (let ((r (if (cl-sink c)
                   (progn (funcall (cl-sink c) (subseq out 0 n)) :ok)
                   (%sk "TCP-WRITE" (cl-sock c) (subseq out 0 n)))))
        (setf (cl-outn c) 0)
        ;; a raw frame grows the buffer to a megabyte; don't keep it between frames
        (when (> (length out) 65536)
          (setf (cl-out c) (make-array 4096 :element-type '(unsigned-byte 8))))
        (unless (eq r :ok) (error "rfbs: client went away"))))))

;;; ---- ZRLE / TRLE tiles (RFC 6143 7.7.5-6) ---------------------------------------------------
;;; Each tile goes out in whichever subencoding is smallest: solid (1), packed palette of <= 16
;;; colours (2..16), plain RLE (128), palette RLE of <= 127 colours (130..255), or raw CPIXELs (0).
;;; Flat UI is mostly runs, and a tile with a gradient or text antialiasing still RLEs to a fraction
;;; of its raw size -- which matters because deflate's time goes with the bytes it is fed.
;;; CPIXELs are 3 bytes: the low three of the client's 32-bit pixel -- B,G,R natively, R,G,B for a
;;; client that asked for red at shift 0.  The palette is searched linearly, but only when the
;;; pixel differs from the one before it, so a run costs one compare per pixel.

(defvar *tile-buf* nil "%PACK-TILES' output, grown and kept: the caller copies out of it.")
(defvar *tile-pal* (make-array 127 :initial-element 0))

(defvar *tile-px* nil "One tile's pixels as #xRRGGBB fixnums, %PACK-TILES' scratch.")

(defun %tile-load (rows y0 x0 tw th px be)
  "The TW x TH pixels at X0,Y0 of ROWS into PX, row after row, as #xRRGGBB."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (fixnum y0 x0 tw th)
           (optimize (speed 3) (safety 0)))
  (let ((k 0))
    (declare (fixnum k))
    (dotimes (ly th)
      (declare (fixnum ly))
      (let ((row (aref (the simple-vector rows) (+ y0 ly))) (o (* 4 x0)))
        (declare (type (simple-array (unsigned-byte 8) (*)) row) (fixnum o))
        (if be
            ;; AREFs: with the types declared they cost less than two halves of a word, and the
            ;; word itself, #xBBGGRRXX, is a bignum on a 32-bit machine
            (dotimes (lx tw)
              (declare (fixnum lx))
              (setf (aref px k) (logior (ash (aref row (+ o 2)) 16) (ash (aref row (+ o 1)) 8) (aref row o)))
              (setq k (+ k 1) o (+ o 4)))
            ;; one 32-bit load a pixel; nothing here allocates, so the row cannot move
            (let ((a (+ (%data-address row) o)))
              (declare (fixnum a))
              (dotimes (lx tw)
                (declare (fixnum lx))
                (setf (aref px k) (logand (cl-user::mem-ref a :u32) #xFFFFFF))
                (setq k (+ k 1) a (+ a 4)))))))))

(defun %pack-tiles (rows y0 y1 tile fmt &optional (x0 0) x1)
  "Rows Y0..Y1-1, columns X0..X1-1 (all of them by default), as TILE-pixel tiles: (values BUF LEN).  FMT is the CPIXEL: :BGR or :RGB (3
   bytes), or the (RED GREEN BLUE) shifts of a 16-bit 5:5:5 pixel (2 bytes, little-endian).
   BUF is *TILE-BUF*, reused by the next call (the sender's thread is the only caller): it
   was a raw-sized vector per update, most of what an update allocated."
  (let* ((rb (length (aref rows 0))) (w (- (or x1 (floor rb 4)) x0)) (h (- y1 y0))
         (cp (if (or (eq fmt :bgr) (eq fmt :rgb)) 3 2))
         (need (+ (* w h cp) (* (ceiling w tile) (ceiling h tile) 52) 16))
         (buf (let ((b *tile-buf*))
                (if (and b (>= (length b) need))
                    b
                    (setf *tile-buf* (make-array (max need (if b (* 2 (length b)) 65536))
                                                 :element-type '(unsigned-byte 8))))))
         (px (let ((b *tile-px*))
               (if (and b (>= (length b) (* tile tile)))
                   b
                   (setf *tile-px* (make-array (* tile tile) :element-type '(unsigned-byte 32))))))
         (i 0) (be (%big-endian-p)))
    (loop for ty from 0 below h by tile for th = (min tile (- h ty)) do
      (loop for tx from 0 below w by tile for tw = (min tile (- w tx)) do
        (%tile-load rows (+ y0 ty) (+ x0 tx) tw th px be)
        (setf i (%pack-tile px tw th cp fmt buf i))))
    (values buf i)))

(defun %pack-tile (px tw th cp fmt buf i)
  "The tile PX (%TILE-LOAD) into BUF from I on, in its smallest form: where it ends.
   TYPED, AND EVERY COUNTER A LOCAL: as local functions closing over their counters, on pixels
   fetched one by one, this took a PowerBook G4 1.2 s for a 1024x768 frame."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (type (simple-array (unsigned-byte 8) (*)) buf)
           (fixnum tw th cp i) (optimize (speed 3) (safety 0)))
  (let* ((pal *tile-pal*) (np (* tw th)) (n 0) (over nil) (runs 0) (plen 0) (rlb 0) (prev -1) (len 0)
         (bgr (eq fmt :bgr)) (rgb (eq fmt :rgb))
         (s0 (if (consp fmt) (first fmt) 0)) (s1 (if (consp fmt) (second fmt) 0)) (s2 (if (consp fmt) (third fmt) 0)))
    (declare (type simple-vector pal) (fixnum np n runs plen rlb prev len s0 s1 s2))
    (macrolet ((cpix (form)
                 `(let ((p ,form))
                    (declare (fixnum p))
                    (cond (bgr (setf (aref buf i) (logand p 255) (aref buf (+ i 1)) (logand (ash p -8) 255)
                                     (aref buf (+ i 2)) (ash p -16))
                               (setq i (+ i 3)))
                          (rgb (setf (aref buf i) (ash p -16) (aref buf (+ i 1)) (logand (ash p -8) 255)
                                     (aref buf (+ i 2)) (logand p 255))
                               (setq i (+ i 3)))
                          (t (let ((v (logior (ash (ash p -19) s0) (ash (logand (ash p -11) 31) s1)
                                              (ash (logand (ash p -3) 31) s2))))
                               (declare (fixnum v))
                               (setf (aref buf i) (logand v 255) (aref buf (+ i 1)) (ash v -8))
                               (setq i (+ i 2)))))))
               (slot (p)                          ; P's place in the palette, or -1
                 `(let ((k 0)) (declare (fixnum k))
                    (loop (when (>= k n) (return -1))
                          (when (eq (svref pal k) ,p) (return k))
                          (setq k (+ k 1)))))
               (close-run ()
                 `(let ((lb (if (< len 256) 1 (+ 1 (floor (- len 1) 255)))))
                    (declare (fixnum lb))
                    (setq runs (+ runs 1) plen (+ plen lb) rlb (+ rlb (if (eq len 1) 1 (+ 1 lb))))))
               (run-length ()                     ; LEN-1 as 255s and a final byte < 255
                 `(let ((v (- len 1)))
                    (declare (fixnum v))
                    (loop (when (< v 255) (return))
                          (setf (aref buf i) 255) (setq i (+ i 1) v (- v 255)))
                    (setf (aref buf i) v) (setq i (+ i 1))))
               (emit-run ()
                 `(if pl
                      (let ((k (slot prev)))
                        (declare (fixnum k))
                        (if (eq len 1)
                            (progn (setf (aref buf i) k) (setq i (+ i 1)))
                            (progn (setf (aref buf i) (+ 128 k)) (setq i (+ i 1)) (run-length))))
                      (progn (cpix prev) (run-length)))))
      ;; Pass 1: the palette (up to 127), the runs, and what each RLE form would cost.
      (dotimes (x np)
        (declare (fixnum x))
        (let ((p (aref px x)))
          (declare (fixnum p))
          (if (eq p prev)
              (setq len (+ len 1))
              (progn
                (when (> len 0) (close-run))
                (setq prev p len 1)
                (unless (or over (>= (the fixnum (slot p)) 0))
                  (if (eq n 127) (setq over t)
                      (progn (setf (svref pal n) p) (setq n (+ n 1)))))))))
      (close-run)
      (let* ((raw (* np cp))
             (prle (+ (* runs cp) plen))
             (bpp (cond ((<= n 2) 1) ((<= n 4) 2) (t 4)))
             (packed (if (and (not over) (<= n 16)) (+ (* n cp) (* th (ash (+ (* tw bpp) 7) -3))) raw))
             (palrle (if over raw (+ (* n cp) rlb)))
             (best (min raw prle packed palrle)))
        (declare (fixnum raw prle bpp packed palrle best))
        (cond
          ((and (not over) (eq n 1)) (setf (aref buf i) 1) (setq i (+ i 1)) (cpix (svref pal 0)))
          ((eq best raw)
           (setf (aref buf i) 0) (setq i (+ i 1))
           (dotimes (x np) (declare (fixnum x)) (cpix (aref px x))))
          ((eq best packed)
           (setf (aref buf i) n) (setq i (+ i 1))
           (dotimes (k n) (declare (fixnum k)) (cpix (svref pal k)))
           (let ((lp -1) (li 0) (x 0))
             (declare (fixnum lp li x))
             (dotimes (ly th)
               (declare (fixnum ly))
               (let ((acc 0) (nbits 0))
                 (declare (fixnum acc nbits))
                 (dotimes (lx tw)
                   (declare (fixnum lx))
                   (let ((p (aref px x)))
                     (declare (fixnum p))
                     (unless (eq p lp) (setq lp p li (slot p))))
                   (setq x (+ x 1)
                         acc (logior (ash acc bpp) li)
                         nbits (+ nbits bpp))
                   (when (>= nbits 8)               ; BPP divides 8: exactly 8
                     (setf (aref buf i) acc)
                     (setq i (+ i 1) acc 0 nbits 0)))
                 (when (> nbits 0)
                   (setf (aref buf i) (logand (ash acc (- 8 nbits)) 255)) (setq i (+ i 1)))))))
          (t
           ;; Pass 2: the runs again, as plain RLE (CPIXEL + length) or palette RLE (index,
           ;; with bit 7 set and a length after it when the run is longer than one pixel).
           (let ((pl (eq best palrle)))
             (setq prev -1 len 0)
             (setf (aref buf i) (if pl (+ 128 n) 128)) (setq i (+ i 1))
             (when pl (dotimes (k n) (declare (fixnum k)) (cpix (svref pal k))))
             (dotimes (x np)
               (declare (fixnum x))
               (let ((p (aref px x)))
                 (declare (fixnum p))
                 (if (eq p prev)
                     (setq len (+ len 1))
                     (progn (when (> len 0) (emit-run))
                            (setq prev p len 1)))))
             (emit-run)))))
      i)))

(defun %cpixel-format (c)
  "The CPIXEL a tile carries for client C.  At 32 bpp glass's B,G,R -- what glass's own server
   sends and what the shell's noVNC reads, whatever shifts it asked for; at 16 bpp the client's
   5:5:5 layout."
  (if (= (cl-bpp c) 16) (cl-shifts c) :bgr))

(defun %encoding (c)
  (let ((e (cl-encodings c)))
    (or (find-if (lambda (k) (member k e)) *encodings*) 0)))

(defun %send-rows (c rows y0 y1 &optional (x0 0) x1)
  "Rows Y0..Y1-1, columns X0..X1-1 (all by default), as one FramebufferUpdate of one rectangle, in
   the best encoding the client offered (ZRLE, TRLE, Raw -- Raw always sends whole rows)."
  (let* ((enc (%encoding c))
         (x0 (if (member enc '(16 15)) x0 0))
         (x1 (if (member enc '(16 15)) (or x1 (floor (length (aref rows 0)) 4)) (floor (length (aref rows 0)) 4))))
    (%u8 c 0) (%u8 c 0) (%u16 c 1)                         ; FramebufferUpdate, 1 rectangle
    (%u16 c x0) (%u16 c y0) (%u16 c (- x1 x0)) (%u16 c (- y1 y0)) (%u32 c enc)
    (case enc
      (16 (multiple-value-bind (buf len) (%pack-tiles rows y0 y1 64 (%cpixel-format c) x0 x1)
            (let ((zs (or (cl-zs c) (setf (cl-zs c) (cram:make-zstream :max-chain 16)))))
              (cram:compress zs buf :end len)
              ;; the stream's own buffer, copied straight into OUT: nothing allocated
              (multiple-value-bind (z zn) (cram:sync-flush zs :shared t)
                (%u32 c zn) (%put c z :end zn)
                (incf (cl-bytes c) (+ 4 zn))))))
      (15 (multiple-value-bind (buf len) (%pack-tiles rows y0 y1 16 (%cpixel-format c) x0 x1)
            (%put c buf :end len)
            (incf (cl-bytes c) len)))
      (t (%send-raw-rows c rows y0 y1)))
    (%flush c)
    (incf (cl-frames c))))

(defun %send-raw-rows (c rows y0 y1)
  (incf (cl-bytes c) (* (- y1 y0) (length (aref rows 0))))
  (loop for y from y0 below y1
        do (let ((row (aref rows y)))
             (cond
               ((= (cl-bpp c) 16)                         ; 5:5:5, little-endian
                (let* ((sh (cl-shifts c)) (n (floor (length row) 4))
                       (out (make-array (* 2 n) :element-type '(unsigned-byte 8))))
                  (dotimes (k n)
                    (let* ((o (* 4 k))
                           (v (logior (ash (ash (aref row (+ o 2)) -3) (first sh))
                                      (ash (ash (aref row (+ o 1)) -3) (second sh))
                                      (ash (ash (aref row o) -3) (third sh)))))
                      (setf (aref out (* 2 k)) (logand v 255) (aref out (1+ (* 2 k))) (ash v -8))))
                  (%put c out)))
               ((cl-swap c)
                (let ((out (copy-seq row)))
                  (loop for i from 0 below (length out) by 4
                        do (rotatef (aref out i) (aref out (+ i 2))))
                  (%put c out)))
               (t (%put c row))))))

(defun %changed (prev rows)
  "(values first last+1) of the rows of ROWS that differ from PREV, or NIL."
  (let ((y0 nil) (y1 nil))
    (dotimes (y (length rows))
      (when (or (null prev) (mismatch (aref prev y) (aref rows y)))
        (unless y0 (setf y0 y))
        (setf y1 (1+ y))))
    (and y0 (values y0 y1))))

(defun %damage ()
  "The desk's draw counter (kiln-zero *KZ-DAMAGE*), or NIL without a desk."
  (and (boundp 'cl-user::*kz-damage*) (symbol-value 'cl-user::*kz-damage*)))

(defun %row-gen ()
  "The desk's per-row draw stamps (kiln-zero *KZ-ROW-GEN*), or NIL without a desk."
  (and (boundp 'cl-user::*kz-row-gen*) (symbol-value 'cl-user::*kz-row-gen*)))

(defun %drawn-columns (c)
  "(values X0 X1), the columns the desk drew since C's last look (its ring of blit columns,
   *KZ-RECTS*: the T420's), or NIL for all of them -- no ring, a first look, or more drawn than
   the ring holds.  The look is recorded: call it where the row stamps are taken."
  (let ((next (and (boundp 'cl-user::*kz-rect-next*) (symbol-value 'cl-user::*kz-rect-next*))))
    (when next
      (let ((from (cl-rects c)) (ring (symbol-value 'cl-user::*kz-rects*)))
        (setf (cl-rects c) next)
        (when (and from (<= (- next from) (floor (length ring) 2)))
          (let ((x0 nil) (x1 nil) (slots (floor (length ring) 2)))
            (loop for i from from below next
                  do (let ((k (* 2 (mod i slots))))
                       (setf x0 (if x0 (min x0 (svref ring k)) (svref ring k))
                             x1 (if x1 (max x1 (svref ring (+ k 1))) (svref ring (+ k 1))))))
            (if x0 (values x0 x1) (values 0 0))))))))

(defun %sender-tick (c)
  ;; a sink that cannot take more (the gateway's SCTP queue at its bound): nothing is looked at,
  ;; and the next tick after it drains sends everything drawn meanwhile as one update
  (unless (and (cl-ready c) (not (funcall (cl-ready c))))
    (if (%row-gen) (%send-stamped c) (%sender-tick-compare c))))

(defun %send-stamped (c)
  "Send the rows the desk has drawn since they were last sent: no screen copy, no compare, to
   find them -- only the band that changed is copied.  A full request sends everything."
  (let* ((asked (cl-want c)) (gens (%row-gen))
         ;; ONE UPDATE AHEAD: noVNC asks for the next update only once this one arrives, so
         ;; waiting for the ask costs a round trip per frame (0.3-0.7 s on cellular).  With a
         ;; prior frame sent, one more may go unasked; the ask it draws restores the credit.
         (want (or asked (and (cl-prev c) (> (cl-ahead c) 0) :incremental))))
    ;; NOTHING DRAWN SINCE THE LAST LOOK: one compare, so the sender can look every few ms.  SEEN
    ;; is the counter a look found every row stamp caught up with -- or, when the counter was
    ;; ahead of them all, (COUNTER), and the NEXT look settles it.  The counter runs ahead for
    ;; two reasons: draws that stamp no row (the board's fill/blit/present calls), and
    ;; %KZ-TOUCH bumping it before it stamps, from another thread.  The second must not mark the
    ;; rows about to be stamped as seen; one more look gives that thread its time.
    (let ((dmg (%damage)) (seen (cl-seen c)))
      (when (and (eq want :incremental) (cl-prev c) (eql dmg seen))
        (setf want nil)))
    (when want
      (multiple-value-bind (fb pitch w h) (%geometry)
        (declare (ignore fb pitch w))
        (let ((sent (or (cl-sent c) (setf (cl-sent c) (make-array h :initial-element -1))))
              (y0 nil) (y1 nil))
          (if (or (eq want :full) (null (cl-prev c)))
              (setf y0 0 y1 h)
              (let ((newest 0))
                (dotimes (y h)
                  (let ((g (svref gens y)))
                    (when (> g newest) (setf newest g))
                    (unless (eql g (svref sent y))
                      (unless y0 (setf y0 y))
                      (setf y1 (1+ y)))))
                (let ((dmg (%damage)) (seen (cl-seen c)))
                  (setf (cl-seen c)
                        (cond ((>= newest dmg) dmg)
                              ((and (consp seen) (eql (car seen) dmg)) dmg)
                              (t (list dmg)))))))
          (multiple-value-bind (dx0 dx1) (%drawn-columns c)
          (when y0
            ;; the stamps are recorded BEFORE the copy: a draw landing after this is resent
            (loop for y from y0 below y1 do (setf (svref sent y) (svref gens y)))
            (if (or (eq want :full) (null (cl-prev c)))
                (let ((rows (%copy-rows (%row-buffers (cl-prev c)) y0 y1)))
                  (if asked (setf (cl-want c) nil) (decf (cl-ahead c)))
                  (setf (cl-prev c) rows)
                  (%send-rows c rows y0 y1))
                ;; A STAMP SAYS A ROW WAS DRAWN, NOT THAT IT CHANGED: the desk repaints rows whose
                ;; pixels come out the same, and a band of them cost a near-full-frame encode per
                ;; update on the board.  So copy the band aside, keep only what differs from what
                ;; this client last got, and send that rectangle.
                (let* ((prev (cl-prev c))
                       (scr (setf (cl-scratch c) (%row-buffers (cl-scratch c))))
                       (cy0 nil) (cy1 nil) (bx0 nil) (bx1 nil))
                  (%copy-rows scr y0 y1)
                  (loop for y from y0 below y1
                        do (let ((a (aref scr y)) (b (aref prev y)))
                             (multiple-value-bind (m e) (%row-diff a b (or dx0 0) dx1)
                               (when m
                                 (unless cy0 (setf cy0 y))
                                 (setf cy1 (1+ y)
                                       bx0 (if bx0 (min bx0 m) m)
                                       bx1 (if bx1 (max bx1 e) e))
                                 (replace b a)))))
                  (when cy0
                    (if asked (setf (cl-want c) nil) (decf (cl-ahead c)))
                    (%send-rows c prev cy0 cy1 (floor bx0 4) (ceiling bx1 4))))))))))))

(defun %sender-tick-compare (c)
  ;; WITHOUT A DESK (the text console): the screen is copied and compared
  ;; once a second.
  (let ((want (cl-want c)) (dmg (%damage)) (now (get-internal-real-time)))
    (unless (or (null want)
                (and (eq want :incremental) (cl-prev c) (eql dmg (cl-seen c))
                     (< (- now (cl-looked c)) internal-time-units-per-second)))
      (setf (cl-seen c) dmg (cl-looked c) now)
      (%send-if-changed c want))))

(defun %send-if-changed (c want)
  "Grab the screen; send what changed (all of it for a :FULL request or a first update)."
  (let ((rows (%grab (cl-prev c))))
    (multiple-value-bind (y0 y1)
        (if (or (eq want :full) (null (cl-prev c)))
            (values 0 (length rows))
            (%changed (cl-prev c) rows))
      (when y0
        (setf (cl-want c) nil)
        (%send-rows c rows y0 y1)
        (setf (cl-prev c) rows)))))

;;; ---- reading ------------------------------------------------------------------------------
;;; Whatever bytes have arrived are appended to IN, and every message that is WHOLE is taken off
;;; the front; a partial one waits for the next read.  NEED says how long the message at the
;;; front is, or NIL while that is not yet known.

(defun %event (e)
  (sb-thread:with-mutex (*lock*) (push e *events*)))

(defun %ev (type x y) (+ (* type 1099511627776) (* y 1048576) x))

(defun %be (v i n) (let ((x 0)) (dotimes (k n x) (setf x (+ (* 256 x) (aref v (+ i k)))))))

(defun %need (c in)
  "Bytes the message at the front of IN takes, or NIL when IN does not yet say."
  (let ((n (length in)))
    (case (cl-phase c)
      (:version 12)
      ((:security :init) 1)
      (t (when (plusp n)
           (case (aref in 0)
             (0 20) (3 10) (4 8) (5 6)
             (2 (and (>= n 4) (+ 4 (* 4 (%be in 2 2)))))
             (6 (and (>= n 8) (+ 8 (%be in 4 4))))
             (t (error "rfbs: unknown client message ~a" (aref in 0)))))))))

(defun %server-init (c)
  (multiple-value-bind (fb pitch w h) (%geometry)
    (declare (ignore fb pitch))
    (%u16 c w) (%u16 c h)
    (dolist (b '(32 24 0 1 0 255 0 255 0 255 16 8 0 0 0 0)) (%u8 c b))
    (let ((name "kiln zero"))
      (%u32 c (length name))
      (%put c (map '(vector (unsigned-byte 8)) #'char-code name)))))

(defun %message (c m)
  "One whole message M (a byte vector, type byte included)."
  (case (cl-phase c)
    (:version (%u8 c 1) (%u8 c 1) (setf (cl-phase c) :security))      ; one security type: None
    (:security (%u32 c 0) (setf (cl-phase c) :init))                  ; SecurityResult OK
    (:init (%server-init c) (setf (cl-phase c) :normal)               ; ClientInit -> ServerInit
     (%desk-pointer nil))
    (t
     (case (aref m 0)
       (0 (let ((pf (subseq m 1)))                                    ; SetPixelFormat
            (setf (cl-swap c) (and (= (aref pf 13) 0) (= (aref pf 15) 16))
                  (cl-bpp c) (if (= (aref pf 3) 16) 16 32)
                  (cl-shifts c) (list (aref pf 13) (aref pf 14) (aref pf 15)))))
       (2 (setf (cl-encodings c)                                      ; SetEncodings
                (loop for k from 4 below (length m) by 4
                      collect (let ((e (%be m k 4)))
                                (if (>= e #x80000000) (- e #x100000000) e)))))
       (3 (when (cl-want c) (setf (cl-ahead c) (min 1 (1+ (cl-ahead c)))))  ; asked for one sent ahead
          (setf (cl-want c) (if (zerop (aref m 1)) :full (or (cl-want c) :incremental))))
       (4 (when (= (aref m 1) 1)                                      ; KeyEvent: down, keysym
            (%event (+ (* 4 1099511627776) (%be m 4 4)))))
       (5 (let* ((nb (aref m 1)) (x (%be m 2 2)) (y (%be m 4 2))     ; PointerEvent
                 (down (logbitp 0 nb)) (was (logbitp 0 (cl-mask c))))
            (%event (%ev (cond ((and down (not was)) 1) ((and was (not down)) 3) (down 2) (t 5)) x y))
            (setf (cl-mask c) nb)))
       (6 nil)))))                                                    ; ClientCutText: ignored

(defun %readable (c &optional given)
  "The client's socket has input (or GIVEN is what it sent): take it, act on every whole message."
  (multiple-value-bind (bytes eof) (if given (values given nil) (%sk "TCP-READ-AVAILABLE" (cl-sock c)))
    (let ((in (if (plusp (length (cl-in c))) (concatenate '(vector (unsigned-byte 8)) (cl-in c) bytes) bytes)))
      (loop
        (let ((n (%need c in)))
          (unless (and n (>= (length in) n)) (return))
          (%message c (subseq in 0 n))
          (setf in (subseq in n))))
      (setf (cl-in c) in)
      (%flush c)
      (when eof (%drop c)))))

;;; ---- the desk's pointer ----------------------------------------------------------------
;;; An RFB client draws its own pointer, so while one is connected the desk draws none into the
;;; scanout (kiln-zero *KZ-POINTER-OFF*): a second, lagging arrow in the picture, and every move
;;; of it rows to send.  Back on the HDMI screen when the last client leaves.

(defun %on-screen (fn)
  (if (fboundp 'cl-user::%kz-on-screen) (cl-user::%kz-on-screen fn) (funcall fn)))

(defun %desk-pointer (on)
  (when (boundp 'cl-user::*kz-pointer-off*)
    (setf (symbol-value 'cl-user::*kz-pointer-off*) (not on))
    (when (and (fboundp 'cl-user::%zero-pointer-hide) (fboundp 'cl-user::%zero-pointer-show))
      (%on-screen (if on
                      (lambda () (cl-user::%zero-pointer-show) 0)
                      (lambda () (cl-user::%zero-pointer-hide) 0))))))

;;; ---- a client -----------------------------------------------------------------------------

(defun %drop (c)
  "End client C: no more reads, no more ticks."
  (when (cl-open c)
    (setf (cl-open c) nil)
    (ignore-errors (%lp "CANCEL" *loop* (cl-timer c)))
    (ignore-errors (%lp "UNWATCH" *loop* (cl-sock c)))
    (when (cl-sock c) (ignore-errors (%sk "TCP-CLOSE" (cl-sock c))))
    (sb-thread:with-mutex (*lock*) (setf *clients* (remove c *clients*)))
    (unless (find :normal *clients* :key #'cl-phase)
      (ignore-errors (%desk-pointer t)))))

(defun %guarded (c fn)
  "FN of C, and an error ends C rather than reaching the loop -- and says why: a silent drop left
   a viewer at rfb=connecting with nothing anywhere to say the server had erred."
  (handler-case (funcall fn c)
    (error (e)
      (ignore-errors (format *error-output* "~&[rfbs] client dropped (~(~a~)): ~a~%" (cl-phase c) e))
      (%drop c))))

(defun %accept (listener)
  (let ((ts (%sk "TCP-ACCEPT" listener :timeout-ms 0)))
    (when ts
      (let ((c (make-instance 'client :sock ts)))
        (sb-thread:with-mutex (*lock*) (push c *clients*))
        (%put c (map '(vector (unsigned-byte 8)) #'char-code (format nil "RFB 003.008~c" #\Newline)))
        (%guarded c #'%flush)
        (when (cl-open c)
          (%lp "WATCH" *loop* ts (lambda (s) (declare (ignore s)) (%guarded c #'%readable))
               :what "rfbs client")
          (setf (cl-timer c)
                (%lp "EVERY-SECONDS" *loop* 0.01
                     (lambda ()
                       (when (eq (cl-phase c) :normal) (%guarded c #'%sender-tick)))
                     :what "rfbs sender")))))))

;;; ---- the server ---------------------------------------------------------------------------

(defun %take-events ()
  "The desk's event source: what clients sent since the last call, oldest first."
  (when *events*
    (sb-thread:with-mutex (*lock*) (prog1 (nreverse *events*) (setf *events* nil)))))

(defun rfbs-start (&key (port *rfbs-port*) (address "127.0.0.1") loop)
  "Serve the desk on ADDRESS:PORT, on LOOP (a cl-transport event loop -- the gateway's).  Without
   one it makes one and gives it the one thread it needs."
  (unless *lock* (setf *lock* (sb-thread:make-mutex :name "rfbs")))
  (let ((l (%sk "TCP-LISTEN" :host address :port port :backlog 4))
        (lp (or loop (%lp "MAKE-EVENT-LOOP"))))
    (setf *listener* l *loop* lp)
    (setf (symbol-value 'cl-user::*kz-event-source*) #'%take-events)
    (flet ((arm () (%lp "WATCH" lp l (lambda (s) (ignore-errors (%accept s))) :what "rfbs listen")))
      (if loop
          (%lp "POST" lp #'arm)       ; the loop may be turning on another thread already
          (progn (arm)
                 (sb-thread:make-thread (lambda () (%lp "RUN" lp)) :name "rfbs-loop"))))
    l))

;;; ---- in the same process ---------------------------------------------------------------------

(defun rfbs-attach (sink &key ready)
  "A client whose bytes go to SINK (a function of one byte vector, which it may keep) instead of a
   socket -- a gateway beside the desk, sending them down its data channel.  READY, if given, says
   whether SINK can take more now; while it cannot, no update is made.  Ticks on the loop
   RFBS-START was given, if any; else RFBS-TICK sends.  The client, for RFBS-INPUT and RFBS-DETACH."
  (unless *lock* (setf *lock* (sb-thread:make-mutex :name "rfbs")))
  (unless (and (boundp 'cl-user::*kz-event-source*) (symbol-value 'cl-user::*kz-event-source*))
    (setf (symbol-value 'cl-user::*kz-event-source*) #'%take-events))
  (let ((c (make-instance 'client :sink sink :ready ready)))
    (sb-thread:with-mutex (*lock*) (push c *clients*))
    (%put c (map '(vector (unsigned-byte 8)) #'char-code (format nil "RFB 003.008~c" #\Newline)))
    (%guarded c #'%flush)
    (when (and (cl-open c) *loop*)
      (setf (cl-timer c)
            (%lp "EVERY-SECONDS" *loop* 0.01
                 (lambda () (when (eq (cl-phase c) :normal) (%guarded c #'%sender-tick)))
                 :what "rfbs sender")))
    c))

(defun rfbs-input (c bytes)
  "What client C's viewer sent: BYTES, any part of the RFB stream."
  (when (cl-open c)
    (%guarded c (lambda (c) (%readable c (coerce bytes '(vector (unsigned-byte 8))))))))

(defun rfbs-detach (c)
  "End client C (the viewer went away)."
  (%drop c))

(defun rfbs-tick ()
  "Send each attached client what was drawn since its last update -- for a desk with no event
   loop, from its frame loop."
  (dolist (c *clients*)
    (when (and (cl-open c) (null (cl-timer c)) (eq (cl-phase c) :normal))
      (%guarded c #'%sender-tick))))

(defun rfbs-stop ()
  (let ((l *listener*) (lp *loop*))
    (setf *listener* nil)
    (when lp
      (%lp "POST" lp (lambda ()
                       (when l (%lp "UNWATCH" lp l) (%sk "TCP-LISTENER-CLOSE" l))
                       (dolist (c *clients*) (%drop c)))))
    t))

(defun rfbs-status ()
  (mapcar (lambda (c) (list :frames (cl-frames c) :bytes (cl-bytes c) :encoding (%encoding c)
                            :swap (cl-swap c) :open (cl-open c) :phase (cl-phase c)))
          *clients*))
