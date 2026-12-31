;;;; pc-nvme.lisp -- an NVMe disk, for pc-disk.lisp (x64 desk).
;;;;
;;;; PCI class 01/08/02: the M.2 disk of most PCs from about 2016 on.  Commands of 64 bytes go into a
;;;; submission queue in memory, their answers of 16 come back in a completion queue whose entries'
;;;; phase bit says which are new; a doorbell register each tells the controller how far we have got.
;;;; One pair of queues for the controller itself (Identify, making queues) and one for reading and
;;;; writing, 16 entries each, one command at a time, polled.
;;;;
;;;; The controller is stopped and started again (CC.EN): its queues were the firmware's.
;;;;
;;;; MEMORY: 32 KB at +PCD-NVME-AREA+: pages 0 and 1 the first pair of queues, 2 and 3 the second, 4
;;;; what Identify answers, 5 the list of pages of a transfer of more than two.

(in-package :cl-user)

(defun %nv-page (k) (+ +pcd-nvme-area+ (* k #x1000)))
(defun %nv-w64 (a v) (%ahc-w a v) (%ahc-w (+ a 4) (ash v -32)))

;;; A controller here is a vector: 0 its registers, 1 the doorbells' stride, then for each queue pair Q
;;; (0, 1) at 2+4Q: the submission queue's tail, the completion queue's head, its phase, the last status.
;;; 10 the last answer's first word; 11 T after a command that never answered.
(defun %nv-command (c q op nsid prp1 prp2 &key (dw10 0) (dw11 0) (dw12 0) (ms 10000))
  "Command OP on queue pair Q.  T when it went well; its first answer word at slot 10."
  (let* ((s (+ 2 (* 4 q))) (tail (svref c s)) (e (+ (%nv-page (* 2 q)) (* 64 tail)))
         (head (svref c (+ s 1))) (a (+ (%nv-page (+ 1 (* 2 q))) (* 16 head))) (bell (+ (svref c 0) #x1000 (* 2 q (svref c 1)))))
    (loop for o from 0 below 64 by 4 do (%ahc-w (+ e o) 0))
    (%ahc-w e (logior op (ash (+ 1 tail) 16))) (%ahc-w (+ e 4) nsid)
    (%nv-w64 (+ e 24) prp1) (%nv-w64 (+ e 32) prp2)
    (%nv-w64 (+ e 40) (logior dw10 (ash dw11 32))) (%ahc-w (+ e 48) dw12)
    (setf (svref c s) (logand (+ tail 1) 15))
    (%ahc-w bell (svref c s))
    (if (not (%px-wait (lambda () (= (logand (ash (%ahc-r (+ a 12)) -16) 1) (svref c (+ s 2)))) ms))
      (progn (setf (svref c 11) t) nil)
      (let ((st (ash (%ahc-r (+ a 12)) -17)))
        (setf (svref c 10) (%ahc-r a) (svref c (+ s 3)) st
              (svref c (+ s 1)) (logand (+ head 1) 15))
        (when (= head 15) (setf (svref c (+ s 2)) (logxor 1 (svref c (+ s 2)))))
        (%ahc-w (+ bell (svref c 1)) (svref c (+ s 1)))
        (zerop (logand st #x7FF))))))

(defun %nv-start (b)
  "The controller whose registers are at B, stopped, given our queues and started: its vector, or NIL."
  (let* ((cap (%ahc-r b)) (hi (%ahc-r (+ b 4))) (ms (* 500 (+ 1 (ash cap -24))))
         (c (vector b (ash 4 (logand hi 15)) 0 0 1 0 0 0 1 0 0 nil)))
    (when (zerop (logand (ash hi -16) 15))                                  ; 4 KB pages
      (%ahc-w (+ b #x14) (logand (%ahc-r (+ b #x14)) (lognot 1)))             ; CC.EN off
      (%px-wait (lambda () (not (logbitp 0 (%ahc-r (+ b #x1C))))) ms)
      (loop for o from 0 below #x6000 by 4 do (%ahc-w (+ +pcd-nvme-area+ o) 0))
      (%ahc-w (+ b #x24) #xF000F) (%nv-w64 (+ b #x28) (%nv-page 0)) (%nv-w64 (+ b #x30) (%nv-page 1))
      (%ahc-w (+ b #xC) #xFFFFFFFF)                                          ; no interrupts
      (%ahc-w (+ b #x14) #x460001)                                            ; 16- and 64-byte entries, 4 KB pages, on
      (and (%px-wait (lambda () (logtest (%ahc-r (+ b #x1C)) 3)) ms)
           (not (logbitp 1 (%ahc-r (+ b #x1C))))                              ; CSTS.CFS: it gave up
           (%nv-command c 0 5 0 (%nv-page 3) 0 :dw10 #xF0001 :dw11 1)          ; Create I/O Completion Queue 1
           (%nv-command c 0 1 0 (%nv-page 2) 0 :dw10 #xF0001 :dw11 #x10001)     ; ... and the Submission Queue onto it
           c))))

(defun %nv-io (c op nsid lba nsec most &optional (at #x30000))
  "NSEC sectors at LBA, read (OP 2) to AT, where a page begins, or written (1), MOST sectors a command, 4096 at most."
  (let ((done 0))
    (loop
      (when (>= done nsec) (return t))
      (let* ((n (min most (- nsec done))) (a (+ at (* 512 done))) (pages (ceiling n 8)))
        (loop for k from 1 below pages do (%nv-w64 (+ (%nv-page 5) (* 8 (- k 1))) (+ a (* 4096 k))))
        (unless (%nv-command c 1 op nsid a (case pages (1 0) (2 (+ a 4096)) (t (%nv-page 5)))
                             :dw10 (logand (+ lba done) #xFFFFFFFF) :dw11 (ash (+ lba done) -32) :dw12 (- n 1))
          (return nil))
        (incf done n)))))

(defun %nv-stop (b)
  "The controller told we are leaving, and off."
  (%ahc-w (+ b #x14) (logior (logand (%ahc-r (+ b #x14)) (lognot #xC000)) #x4000))
  (%px-wait (lambda () (= (logand (ash (%ahc-r (+ b #x1C)) -2) 3) 2)) 2000)
  (%ahc-w (+ b #x14) (logand (%ahc-r (+ b #x14)) (lognot 1))))

(defun %nv-open (bdf b)
  "The first namespace of the controller at B, as pc-disk.lisp has it, or NIL."
  (let ((c (%nv-start b)) (id (%nv-page 4)))
    (when (and c (%nv-command c 0 6 0 id 0 :dw10 1))                          ; Identify: the controller
      (let* ((model (%pcd-text (+ id 24) 40)) (mdts (mem-ref (+ id 77) :u8))
             (much (if (zerop mdts) 1024 (min 1024 (ash 8 mdts)))) (most (min 64 much)) (cache (logbitp 0 (mem-ref (+ id 525) :u8))) (nsid 1))
        ;; the namespaces there are (one, on a PC's disk), and the first's size and sectors
        (when (%nv-command c 0 6 0 id 0 :dw10 2) (setq nsid (max 1 (mem-ref id :u32))))
        (when (%nv-command c 0 6 nsid id 0 :dw10 0)
          (let* ((sectors (+ (mem-ref id :u32) (ash (mem-ref (+ id 4) :u32) 32)))
                 (f (mem-ref (+ id 128 (* 4 (logand (mem-ref (+ id 26) :u8) 15))) :u32)))
            (if (and (plusp sectors) (= (logand (ash f -16) 255) 9) (zerop (logand f #xFFFF)))
                (labels ((again ()                          ; one that never answered: the queues made anew
                           (if (svref c 11) (let ((n (%nv-start b))) (when n (replace c n))) (%px-sleep 10)))
                         (io (op lba n) (%pcd-tries (lambda () (%nv-io c op nsid lba n most)) #'again)))
                  (list :model model :sectors sectors :where (format nil "~{~X:~X.~X~} NVMe" bdf)
                        :read (lambda (lba n) (io 2 lba n))
                        :write (lambda (lba n) (io 1 lba n))
                        :straight (lambda (what lba n at) (%pcd-tries (lambda () (%nv-io c (if (eq what :read) 2 1) nsid lba n much at)) #'again))
                        :flush (lambda () (or (not cache) (%pcd-tries (lambda () (%nv-command c 1 0 nsid 0 0 :ms 30000)) #'again)))
                        :close (lambda () (%nv-stop b))
                        :why (lambda () (format nil "status ~X~:[~;, no answer~]" (svref c 9) (svref c 11)))))
                (progn (%pcd-say "~A: sectors of ~D bytes: not used" model (ash 1 (logand (ash f -16) 255)))
                       (%nv-stop b) nil))))))))

(defun %nv-disks ()
  (loop for (bus dev fn) in (pc-pci-find '(#x010802))
        collect (let ((bdf (list bus dev fn)))
                  (lambda () (let ((b (pc-pci-bar (first bdf) (second bdf) (third bdf) 0 #x2000))) (and b (%nv-open bdf b)))))))
(pcd-driver '(#x17) '%nv-disks)
