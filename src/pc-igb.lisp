;;;; pc-igb.lisp -- Intel's later wired Ethernet cards and chips, for the PC desk (x64).
;;;;
;;;; The 82575, 82576, 82580, I350, I354, I210 and I211 (gigabit: Linux's igb) and the I225 and I226 (2.5
;;;; Gbit/s: igc).  Their queues have registers of their own (#xC000 receiving, #xE000 sending) and
;;;; descriptors of a newer kind than the E1000's, so kernel/net/e1000.lisp does not drive them; the desk
;;;; asks here when that and pc-rtl8169.lisp find nothing (*T4-NIC-PROBES*).
;;;;
;;;; One queue each way, polled.  The chip loads its address from its own memory at a reset; its PHY is told
;;;; to negotiate when there is no link.  Checked against QEMU's
;;;; igb (an 82576); NOT YET RUN ON A REAL CHIP, and nothing simulates an I225.
;;;;
;;;; MEMORY: pc-rtl8169.lisp's, laid out the same: only one of the two is ever running.

(in-package :cl-user)

(defvar *igb-base* 0 "The registers of the chip in use, or 0.")
(defvar *igb-rx* 0 "The RX descriptor looked at next.")
(defvar *igb-tx* 0 "The TX descriptor used next.")
(defvar *igb-stats* (vector 0 0 0 0) "Frames in, frames out, bad frames, frames not sent (ring full).")

(defparameter *igb-ids*
  '(#x10A7 #x10A9 #x10D6 #x10C9 #x10E6 #x10E7 #x10E8 #x1526 #x150A #x1518 #x150D                ; 82575, 82576
    #x150E #x150F #x1510 #x1511 #x1516 #x1527 #x1521 #x1522 #x1523 #x1524 #x1546              ; 82580, I350
    #x1533 #x1536 #x1537 #x1538 #x157B #x157C #x1539 #x1F40 #x1F41 #x1F45                     ; I210, I211, I354
    #x15F2 #x15F3 #x15F7 #x15F8 #x3100 #x3101 #x3102 #x5502 #x5503 #x0D9F                      ; I225
    #x125B #x125C #x125D #x125F #x3103)                                                    ; I226
  "The device IDs, all of vendor 8086.")

(defun %igb-r (o) (modus-int::%mmio-read32 (+ *igb-base* o)))
(defun %igb-w (o v) (modus-int::%mmio-write32 (+ *igb-base* o) (logand v #xFFFFFFFF)))
(defun %igb-link-p () (logbitp 1 (%igb-r 8)))
(defun %igb-say (fmt &rest args) (t4-log "network: Intel: ~A" (apply #'format nil fmt args)))

(defun %igb-mdic (v)
  "One turn of the PHY's bus: the word it answers, or NIL."
  (%igb-w #x20 v)
  (and (%px-wait (lambda () (logbitp 28 (%igb-r #x20))) 10)
       (let ((r (%igb-r #x20))) (and (not (logbitp 30 r)) (logand r #xFFFF)))))

(defun %igb-reset ()
  "The chip quiet and reset, whatever the firmware had it doing.  T, or NIL: it does not finish."
  (%igb-w #x150C #xFFFFFFFF) (%igb-w #x1528 #xFFFFFFFF)                  ; no interrupts
  (%igb-w #x100 0) (%igb-w #x400 8) (%px-sleep 10)                       ; neither receiving nor sending
  (%igb-w 0 (logior (%igb-r 0) #x04000000))
  (%px-sleep 5)
  (and (%px-wait (lambda () (let ((v (%igb-r 0))) (and (/= v #xFFFFFFFF) (not (logbitp 26 v))))) 100)
       (progn (%px-wait (lambda () (logbitp 9 (%igb-r #x10))) 100)          ; its address read again
              (%igb-w #x150C #xFFFFFFFF) (%igb-w #x1528 #xFFFFFFFF) (%igb-r #x1500)
              t)))

(defun %igb-rx-arm (i)
  (let ((d (+ +rtg-rx+ (* 16 i))))
    (modus-int::%mmio-write32 d (+ +rtg-rx-bufs+ (* 2048 i))) (modus-int::%mmio-write32 (+ d 4) 0)
    (modus-int::%mmio-write32 (+ d 8) 0) (modus-int::%mmio-write32 (+ d 12) 0)))

(defun %igb-start ()
  (loop for o from 0 below #x500 by 4 do (modus-int::%mmio-write32 (+ +rtg-area+ o) 0))
  (dotimes (i +rtg-nrx+) (%igb-rx-arm i))
  (setq *igb-rx* 0 *igb-tx* 0)
  (%igb-w #x18 (logior (%igb-r #x18) #x10000000))                       ; a driver is here
  (dotimes (i 128) (%igb-w (+ #x5200 (* 4 i)) 0))                       ; no multicast
  (%igb-w 0 (logior (%igb-r 0) #x40))                                  ; link up when it can
  ;; receiving: 2 KB a buffer, one buffer a frame, the newer descriptors
  (%igb-w #xC028 0)
  (%igb-w #xC000 +rtg-rx+) (%igb-w #xC004 0) (%igb-w #xC008 (* 16 +rtg-nrx+)) (%igb-w #xC00C #x02000002)
  (%igb-w #xC010 0) (%igb-w #xC018 0)
  (%igb-w #xC028 #x02000000) (%px-wait (lambda () (logbitp 25 (%igb-r #xC028))) 20)
  (%igb-w #x100 #x04008002)                                            ; on: ours and to all, without checksums
  (%igb-w #xC018 (- +rtg-nrx+ 1))
  ;; sending
  (%igb-w #xE028 0)
  (%igb-w #xE000 +rtg-tx+) (%igb-w #xE004 0) (%igb-w #xE008 (* 16 +rtg-ntx+)) (%igb-w #xE010 0) (%igb-w #xE018 0)
  (%igb-w #xE028 #x02000108) (%px-wait (lambda () (logbitp 25 (%igb-r #xE028))) 20)
  (%igb-w #x400 #x010400FA)
  ;; the PHY: powered down, or with no link (nothing says it will look for one by itself), it negotiates
  ;; from the start, as Linux has it do every time
  (let ((c (%igb-mdic #x08200000)))
    (when (and c (or (logbitp 11 c) (not (%igb-link-p)))) (%igb-mdic #x04201200))))

(defun pc-igb-receive ()
  "The length of the next frame received, or 0; its octets at PC-IGB-RX-BUF until the next call."
  (loop
    (let* ((i *igb-rx*) (d (+ +rtg-rx+ (* 16 i))) (s (modus-int::%mmio-read32 (+ d 8))))
      (unless (logbitp 0 s) (return 0))
      ;; the frame before this one has been read by now: its descriptor is the chip's again
      (let ((n (logand (modus-int::%mmio-read32 (+ d 12)) #xFFFF)) (prev (if (zerop i) (- +rtg-nrx+ 1) (- i 1))))
        (%igb-rx-arm prev) (%igb-w #xC018 prev)
        (setq *igb-rx* (if (= i (- +rtg-nrx+ 1)) 0 (+ i 1)))
        (cond ((and (logbitp 1 s) (< 0 n 2049) (zerop (logand s #x80000000)))
               (incf (svref *igb-stats* 0))
               (return n))
              (t (incf (svref *igb-stats* 2))))))))

(defun pc-igb-rx-buf () (+ +rtg-rx-bufs+ (* 2048 (if (zerop *igb-rx*) (- +rtg-nrx+ 1) (- *igb-rx* 1)))))

(defun pc-igb-send (pkt len)
  "The LEN octets of PKT as a frame.  1, or 0: the chip is not sending."
  (let* ((i *igb-tx*) (d (+ +rtg-tx+ (* 16 i))) (b (+ +rtg-tx-bufs+ (* 2048 i))) (n (max len 60)))
    (flet ((free-p () (let ((c (modus-int::%mmio-read32 (+ d 8))))
                        (or (zerop c) (logbitp 0 (modus-int::%mmio-read32 (+ d 12)))))))      ; never used, or done
      (cond ((or (> len 2048) (not (or (free-p) (%px-wait #'free-p 20))))
             (incf (svref *igb-stats* 3))
             0)
            (t (dotimes (k len) (setf (mem-ref (+ b k) :u8) (aref pkt k)))
               (loop for k from len below n do (setf (mem-ref (+ b k) :u8) 0))
               (modus-int::%mmio-write32 d b) (modus-int::%mmio-write32 (+ d 4) 0)
               (modus-int::%mmio-write32 (+ d 12) (ash n 14))
               (modus-int::%mmio-write32 (+ d 8) (logior #x2B300000 n))    ; a whole frame, its checksum added, say when done
               (setq *igb-tx* (if (= i (- +rtg-ntx+ 1)) 0 (+ i 1)))
               (%igb-w #xE018 *igb-tx*)
               (incf (svref *igb-stats* 1))
               1)))))

(defun pc-igb-probe ()
  "Find one of these chips, start it and bind the stack to it: true, or NIL."
  (loop for (bus dev fn id) in (pc-pci-find '(#x020000))
        when (and (= (logand id #xFFFF) #x8086) (member (ash id -16) *igb-ids*)
                  (pc-ram-free-p +rtg-area+ (+ +rtg-area+ #x30000)))
          do (let ((base (pc-pci-bar bus dev fn 0 #x20000)))
               (when base
                 (setq *igb-base* base)
                 (if (not (%igb-reset))
                     (progn (%igb-say "~(~4,'0X~) does not reset" (ash id -16)) (setq *igb-base* 0))
                     (let ((lo (%igb-r #x5400)) (hi (%igb-r #x5404)) (s (modus-int::e1000-state-base)))
                       (dotimes (i 6)
                         (setf (mem-ref (+ s 8 i) :u8) (logand (if (< i 4) (ash lo (* -8 i)) (ash hi (* -8 (- i 4)))) #xFF)))
                       (%igb-start)
                       (setf (fdefinition 'modus.net:nic-send) #'pc-igb-send
                             (fdefinition 'modus.net:nic-receive) #'pc-igb-receive
                             (fdefinition 'modus.net:nic-rx-buf) #'pc-igb-rx-buf
                             *t4-carrier* '%igb-link-p)
                       (%igb-say "~(~4,'0X~), PCI ~D:~D.~D" (ash id -16) bus dev fn)
                       (return t)))))))

(pushnew 'pc-igb-probe *t4-nic-probes*)
