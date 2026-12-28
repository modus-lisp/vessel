;;;; pc-kepler-switch.lisp -- what the graphics engine's own processors run: they put one channel's state away and
;;;; bring another's in.  There are two programs, in the Lisp of pc-kepler-falcon.lisp: the hub's, and one that
;;;; every cluster of shader units (GPC) has a copy of.  The hub is told what to do by the card's scheduler, or by the
;;;; host for the very first channel; it tells the clusters.
;;;;
;;;; A channel's state is kept in one piece of memory, its context: 256 bytes of the hub's own, the registers of the
;;;; hub's side, its "strands", and then each cluster's registers and strands.  The registers are in lists the driver
;;;; gives us.  A strand is a chain of state inside the units that no register shows; hardware shifts it in and out.
;;;;
;;;; Which steps there are and in what order is from nouveau (nvkm/engine/gr/fuc: hub.fuc, gpc.fuc, com.fuc), whose
;;;; assembly had to be found out by watching NVIDIA's.  Where its authors say they do not know what a step is for,
;;;; neither do we, and it says so here.  Its notice:
;;;;
;;;; Copyright 2011 Red Hat Inc.
;;;;
;;;; Permission is hereby granted, free of charge, to any person obtaining a copy of this software and associated
;;;; documentation files (the "Software"), to deal in the Software without restriction, including without limitation
;;;; the rights to use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of the Software, and
;;;; to permit persons to whom the Software is furnished to do so, subject to the following conditions:
;;;;
;;;; The above copyright notice and this permission notice shall be included in all copies or substantial portions of
;;;; the Software.
;;;;
;;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO
;;;; THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.  IN NO EVENT SHALL THE
;;;; COPYRIGHT HOLDER(S) OR AUTHOR(S) BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF
;;;; CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS
;;;; IN THE SOFTWARE.
;;;;
;;;; Authors of the original: Ben Skeggs

(in-package :cl-user)

(setq *nvf-io*
  '(;; any falcon's
    (:interrupts-taken #x004) (:interrupts #x008) (:interrupt-levels #x00C) (:interrupts-wanted #x010) (:interrupt-routes #x01C)
    (:orders-allowed #x048) (:order-data #x064) (:order #x068) (:order-taken #x074) (:sizes #x108)
    ;; the graphics engine's
    (:signals #x400) (:signal-routes #x404)                          ; what the hardware around has finished, a bit each
    (:barrier-units #x40C) (:barrier-units-2 #x410) (:barrier #x414) ; the hub's: a bit for each cluster that is done
    (:units #x608) (:power #x614) (:which-cluster #x618)
    (:save-place #x700) (:load-place #x704) (:list-words #x74C)      ; registers moved to and from memory by lists
    (:list-base #x710) (:list-control #x714) (:list-stride #x718) (:list-units #x71C) (:list-queue #x720)
    (:bus-order #x728) (:bus-read #x72C) (:bus-write #x730)          ; the way to every other register
    (:scratch #x800 :row) (:scratch-set #x820 :row)                  ; words the host sees
    (:strands #x880) (:strand-save-place #x908) (:strand-load-place #x90C) (:strand-size #x910) (:strand-data #x918)
    (:strand-at #x91C) (:strand-order #x928) (:strand-filter #x93C)
    (:memory-place #xA04) (:memory-channel #xA0C) (:memory-order #xA10) (:memory-kind #xA20)
    (:channel-now #xB00) (:channel-next #xB04) (:switch-done #xB0C)
    (:tell-host #xC1C) (:tell-host-wanted #xC24)))

(defparameter *nvf-both*
  '((defconstant every 63)                      ; an index that means all strands
    (defconstant valid #x80000000)              ; in a channel's number, and in what says we are ready

    (defun mmio (address)
      "Another unit's register."
      (setf (io :bus-order) (logior address #x80000000))
      (loop while (logbitp 31 (io :bus-order)))
      (wait-until-set 6)
      (io :bus-read))
    (defun (setf mmio) (value address)
      (setf (io :bus-write) value)
      (setf (io :bus-order) (logior address #xC0000000))
      (loop while (logbitp 31 (io :bus-order))))

    ;; Scratch word 6 says what we wait for, should we wait for ever.
    (defun wait-until-set (signal)
      (setf (io :scratch 6) signal)
      (loop until (logbitp signal (io :signals))))
    (defun wait-until-clear (signal)
      (setf (io :scratch 6) signal)
      (loop while (logbitp signal (io :signals))))

    (defun move-registers (load first last base stride units from to)
      "Have the registers in the list between FROM and TO loaded (LOAD 1) or saved (0): each is BASE and an offset, or that
for each of the UNITS, STRIDE apart.  FIRST and LAST say which of the transfer's lists this is."
      (let ((how 0) (way (logior #x1000 (ash load 16))))
        (when base (setf (io :list-base) base) (setq how 1))
        (when stride
          (setf (io :list-stride) stride)
          (setf (io :list-units) units)
          (setq how (logior how 2)))
        (setf (io :list-control) (logior way (ash first 17)))
        (loop for entry from from below to by 4
              do (loop until (logtest (io :list-control) #x1F))         ; room for how many more
                 (setf (io :list-queue) (logior (mem entry) how)))
        (cond (last (setf (io :list-control) (logior way #x40000))
                    (loop while (logbitp 18 (io :list-control))))
              (t (loop until (= (logand (io :list-control) #x1F) 16))
                 (wait-until-clear 5)))))

    ;; Strands.  The orders: 1 go to :STRAND-AT, 2 say how long they are, 3 save, 4 load, 10 and 11 filter and do not,
    ;; 12 and 13 come before and after the others.
    (defun order-strands (order) (setf (io :strand-order every) order))
    (defun finish-strands () (wait-until-clear 2))
    (defun begin-strands () (order-strands 12) (finish-strands))
    (defun end-strands () (order-strands 13) (finish-strands))
    (defun move-strands (load)
      "Begin to save or load them."
      (begin-strands)
      (setf (io :strand-at every) 0)
      (order-strands (+ 3 load)))
    (defun place-strands (start)
      "Give each strand its place in a context, from START, a multiple of 256: where the last one ends."
      (begin-strands)
      (setf (io :strand-filter every) 15)       ; unknown: the filter is only ever 3
      (order-strands 11)
      (setf (io :strand-filter every) 3)
      (order-strands 10)
      (finish-strands)
      (setf (io :strand-at every) 0)
      (order-strands 1)
      (finish-strands)
      (setf (io :strand-data every) #xFFFFFFFF)
      (order-strands 2)
      (finish-strands)
      (end-strands)
      (let ((page (ash start -8)))
        (dotimes (i (io :strands))
          (setf (io :strand-save-place i) page)
          (setf (io :strand-load-place i) page)
          (incf page (+ 1 (ash (io :strand-size i) -6))))
        (ash page 8)))))

(defparameter *nvf-hub*
  '((defvar context)                            ; where the channel's context is, in units of 256 bytes
    (defbuffer page 256)

    (defun start ()
      (setf (special :stack) (ash (ldb (byte 9 9) (io :sizes)) 8))  ; the end of the data memory
      (setf (special :transfer-base) 0)
      (setf (io :orders-allowed) 2)
      (setf (special :interrupt) (function work))
      (setf (io :interrupt-routes) 0)           ; all of them to WORK
      (setf (io :signal-routes 0) #x2003)       ; interrupt 8: the scheduler wants another channel
      (setf (io :signal-routes 1) #x2004)       ; 9: unknown; NVIDIA routes it
      (setf (io :signal-routes 2) #x200B)       ; 10: a firmware method
      (setf (io :signal-routes 7) #x200C)       ; 15: unknown; NVIDIA routes it
      (setf (io :tell-host-wanted) #xFFFFFFFF)
      (setf (io :interrupts-wanted) #x8704)
      (setf (io :interrupt-levels) 4)
      (let* ((clusters (ldb (byte 5 0) (mmio #x409604))) (units (- (ash 1 clusters) 1)) (size (+ 256 registers-bytes)))
        (setf (io :barrier-units) units)
        (setf (io :barrier-units-2) units)
        (set-4170 2)
        (wait-4170)
        (set-86c #x10)
        ;; how large a context is, and what is where in it
        (setf (io :save-place) 1)
        (setf (io :load-place) 1)
        (setf (io :list-words) (ash registers-bytes -2))
        (setq size (place-strands (* 256 (+ 1 (ash size -8)))))
        (dotimes (i clusters)
          (let ((cluster (+ #x502000 (* i #x8000))))
            (setf (mmio (+ cluster #x804)) size)
            (setf (mmio (+ cluster #x10C)) 0)
            (setf (mmio (+ cluster #x104)) 0)   ; it starts at 0
            (setf (mmio (+ cluster #x100)) 2)
            (loop until (logbitp 31 (mmio (+ cluster #x800))))
            (incf size (mmio (+ cluster #x804)))))
        (set-86c 0)
        (set-4170 0)
        (setf (io :scratch 1) size)
        (setf (io :scratch-set 0) valid))
      (allow-interrupts)
      (sleep-between-interrupts))

    ;; Everything after that is done here, before the next interrupt is let in; START has nothing left to lose.
    (definterrupt work ()
      (let ((why (io :interrupts)))
        (setf (io :interrupts-taken) why)
        (when (logbitp 2 why)
          (let ((order (io :order)) (data (io :order-data)))
            (setf (io :order-taken) 1)
            (cond ((= order 1) (set-channel data) (setf (io :scratch-set 0) valid))
                  (t (report (logior (ash order 16) 1))))))
        (when (logbitp 8 why) (switch))
        (when (logbitp 10 why) (refuse-method))
        (let ((unknown (logand why #xFFFFFAFB)))
          (when unknown (setf (io :tell-host) unknown)))))

    (defun report (error)
      (setf (io :scratch 5) error)
      (setf (io :tell-host) 1))
    (defun refuse-method ()
      "A program used a method that firmware is to do.  There are none: tell the host which it was."
      (let ((at (mmio #x400704)))
        (setf (io :scratch 4) (mmio #x400708))
        (setf (io :scratch 3) at)
        (setf (io :scratch 2) (mmio (+ #x400700 (* 4 (ldb (byte 3 16) at))))))
      (report 3)
      (setf (mmio #x400144) #x100))

    (defun switch ()
      "The scheduler wants another channel."
      (let ((old (io :channel-now)) (new (io :channel-next)))
        (cond ((logtest old valid)
               (cond ((logtest new valid) (save-channel 1) (load-channel new 1))
                     (t (save-channel 0) (setf (io :channel-now) new))))
              ((logtest new valid) (load-channel new 0)))
        (setf (io :switch-done) 1)))
    (defun set-channel (channel)
      "Make CHANNEL the one we have without loading it: how the host makes the first context."
      (take-channel channel)
      (leave-memory))

    ;; BOTH is 1 when a save and a load follow each other; what is between them is then done once.
    (defun save-channel (both)
      (wait-until-idle)
      (set-86c #x10)
      (move-context 0 both)
      (leave-memory)
      (unless both (settle)))
    (defun load-channel (channel both)
      (wait-until-idle)
      (unless both (set-86c #x10))
      (set-4170 2)
      (wait-4170)
      (power-cycle)
      (set-4170 0)
      (take-channel channel)
      (move-context 1 both)
      (settle)
      (let ((count (mem page)))
        (when count (write-registers count (mem (+ page 4))))))

    (defun move-context (load both)
      "Save the context or load it, the clusters their parts and we ours."
      (setf (io :barrier) 0)
      (setf (mmio #x41A500) context)            ; an order to every cluster
      (setf (mmio #x41A504) (logior load (ash both 1)))
      (move-strands load)
      (move-registers load 1 1 0 0 0 registers registers-end)
      (wait-until-set 8)                        ; the barrier: all clusters are done
      (finish-strands))
    (defun settle ()
      (set-4170 2)
      (set-86c 0)
      (end-strands)
      (wait-4170)
      (set-4170 0))

    (defun take-channel (channel)
      "Make CHANNEL's memory the one we work in, and get the first 256 bytes of its context."
      (wait-until-clear 12)
      (setf (io #xA24) 0)
      (setf (io :channel-next) channel)
      (setf (io :memory-channel) channel)
      (order-memory 7)
      (setf (io :channel-now) channel)
      (setf (special :transfer-ports) 0)
      ;; the channel's own block of memory says at 210h where its context is
      (setf (io :memory-place) (+ 2 (ash channel 4)))
      (setf (io :memory-kind) #x80000002)       ; the card's memory
      (fetch page #x10 16)
      (setq context (logior (ash (mem (+ page 4)) 24) (ash (mem page) -8)))
      (setf (io :memory-place) context)
      (setf (io :memory-kind) 1)                ; the channel's address space
      (fetch page 0 256))
    (defun leave-memory ()
      (wait-until-clear 12)
      (order-memory 5))                         ; unknown
    (defun order-memory (order)
      (setf (io :memory-order) order)
      (loop until (zerop (io :memory-order))))

    (defun write-registers (count place)
      "The first time a channel runs, its context starts with a list of COUNT registers and values to write."
      (setf (io :memory-place) place)
      (dotimes (i count)
        (let ((at (logand (* 8 i) 255)))
          (unless at (fetch page (* 8 i) 256))
          (setf (mmio (mem (+ page at))) (mem (+ page at 4)))))
      (setf (io :memory-place) context)
      (setf (mem page) 0)                       ; not a second time
      (put page 0 4))

    (defun wait-until-idle ()
      (setf (io #xC08) 4)
      (loop while (logbitp 13 (io #xC00))))
    (defun power-cycle ()
      "Parts of the engine off, a moment, and on again.  Without it funny things happen, nouveau says."
      (setf (io :power) #x270)
      (loop repeat 8)
      (setf (io :power) #x770))
    ;; Unknown, both.  Strands are saved wrong unless 86C is 10h meanwhile.
    (defun set-86c (value)
      (setf (io #x86C) value)
      (setf (mmio #x408A14) value)
      (setf (mmio #x41A86C) value))
    (defun set-4170 (value) (setf (mmio #x404170) (logior value #x10)))
    (defun wait-4170 () (loop while (logbitp 4 (mmio #x404170))))))

(defparameter *nvf-cluster*
  '((defvar cluster)                            ; where our registers are: 500000h, 508000h ...
    (defvar shaders)                            ; a bit for each of our shader units (TPCs)
    (defvar primitives)                         ; and for the unit that makes primitives (PPC), if we have it

    (defun start ()
      (setf (special :stack) (ash (ldb (byte 9 9) (io :sizes)) 8))
      (setf (io :orders-allowed) 2)
      (setf (special :interrupt) (function work))
      (setf (io :interrupt-routes) 0)
      (setf (io :interrupts-wanted) 4)
      (setq cluster (+ #x500000 (* #x8000 (io :which-cluster))))
      (let* ((count (ldb (byte 5 0) (io :units))) (start (io :scratch 1)) (bytes (+ cluster-bytes (* count shader-bytes))))
        (setq shaders (- (ash 1 count) 1))
        (when (mmio (+ cluster #xC30))
          (setq primitives 1)
          (incf bytes primitive-bytes))
        (setf (io :save-place) (ash start -8))
        (setf (io :load-place) (ash start -8))
        (setf (io :list-words) (ash bytes -2))
        (setf (io :scratch 1) (- (place-strands (* 256 (+ 1 (ash (+ start bytes) -8)))) start)))
      (setf (io :scratch-set 0) valid)
      (allow-interrupts)
      (sleep-between-interrupts))

    (definterrupt work ()
      (when (logbitp 2 (io :interrupts))
        (let ((order (io :order)) (data (io :order-data)))
          (setf (io :order-taken) 1)
          (cond ((< order 4) (move-context data (logand order 1) (ash order -1)))
                (t (setf (mmio #x409814) (logior (ash order 16) 1))
                   (setf (mmio #x409C1C) 1)))))
      (setf (io :interrupts-taken) (io :interrupts)))

    (defun move-context (context load both)
      (setf (io :memory-place) context)
      (when load (power-cycle))
      (move-strands load)
      (move-registers load 1 0 cluster 0 0 cluster-registers cluster-registers-end)
      (move-registers load 0 0 (+ cluster #x4000) #x800 shaders shader-registers shader-registers-end)
      (move-registers load 0 1 (+ cluster #x3000) #x200 primitives primitive-registers primitive-registers-end)
      (finish-strands)
      (when (or load both) (end-strands))       ; the hub ends its own after a save alone, and not between two
      (setf (mmio #x409418) (ash 1 (io :which-cluster))))   ; the hub's barrier

    (defun power-cycle ()
      (setf (io :power) #x20)
      (loop repeat 8)
      (setf (io :power) #xA20))))

(defun nvf-registers (tables base &optional more)
  "The registers of TABLES as the list MOVE-REGISTERS takes, each word a run of up to 32 at an offset from BASE; and their bytes."
  (let ((out more) (first nil) (last nil) (n 0))
    (flet ((end () (when first (push (logior (ash (- n 1) 26) first) out)) (setq first nil)))
      (setq out (reverse out))
      (dolist (table tables)
        (loop for i from 0 below (length table) by 4
              do (loop for r from (- (svref table i) base) by (svref table (+ i 2)) repeat (svref table (+ i 1))
                       do (when (or (null first) (/= r (+ last 4)) (>= n 32)) (end) (setq first r n 0))
                          (setq last r) (incf n)))
        (end)))
    (let ((words (nreverse out)))
      (values words (loop for w in words sum (* 4 (+ 1 (ash w -26))))))))

(defun nvf-programs (hub cluster shader primitive)
  "The two programs for these lists of register tables, each a list of its code and its data."
  (flet ((given (&rest lists)
           (loop for (name bytes tables base more) in lists
                 append (multiple-value-bind (words size) (nvf-registers tables base more) (list (cons name words) (cons bytes size))))))
    (list (multiple-value-list
           (nvf-compile (append *nvf-both* *nvf-hub*) (given (list 'registers 'registers-bytes hub 0 (list #x0417E91C)))))
          (multiple-value-list
           (nvf-compile (append *nvf-both* *nvf-cluster*)
                        (given (list 'cluster-registers 'cluster-bytes cluster #x418000) (list 'shader-registers 'shader-bytes shader #x419800)
                               (list 'primitive-registers 'primitive-bytes primitive #x41BE00)))))))
