;;;; bare-threads-x64.lisp - preemptive threads on one x86-64 core (MODUS_X64_THREADS=1).
;;;;
;;;; Linked after net/bare-threads.lisp, whose CORE 0 model it puts on bare x86-64 by
;;;; last-defun-wins (modus docs/x64-bare-threads.md, phase 1).  The main thread is the
;;;; scheduler; a thread (SB-THREAD:MAKE-THREAD, BT-SPAWN) is a SLOT: a stack, a
;;;; per-thread window (FS) and a per-CPU block (GS) of its own, run as a coroutine of
;;;; main and allocating in REGION 0 with it, so it may store anything anywhere.  A slot
;;;; runs until it blocks, yields, ends or its 10 ms slice is over; main runs ready slots
;;;; wherever it waits.  Main is never preempted.
;;;;
;;;; THE IMAGE SIDE (translate-x64 with *X64-STW* on bare metal): region-0
;;;; stop-the-world scans every SAFE record's stack and window, so a slot switched out
;;;; is a root set like a parked hosted thread; the waits spin.  PREEMPTION: the timer
;;;; ISR below sets the preempt word (#x10000D40) once the running thread's TSC deadline
;;;; (per-CPU +0x3F00) has passed; a loop back-edge then clamps the allocation limit and
;;;; the next allocation reaches the collector's entry, which calls the PREEMPT stub
;;;; (its address in #x10000D48) with every register saved.  Never from the interrupt.
;;;;
;;;; THE NATIVE HALF is test/x64-threads/stubs.s (gen-bytes.sh prints the hex below):
;;;;   S+0x000 SWITCH  S+0x200 PREEMPT  S+0x300 ISR  S+0x400 INIT  S+0x500 DEAD
;;;;   S+0x600 FAULT (#GP/#PF/#UD)
;;;;   S+0x800 data: from rec, to rec, to per-CPU, table, main's per-CPU, old ISR, IDTR,
;;;;           the boot fault ISR's three entries, the handler-frame base
;;;;
;;;; FAULTS: the boot fault ISR (boot-x64, IDT+0x820) pops ABSOLUTE handler state and
;;;; stored the faulting RIP at #x10000C30, main's self slot, so one caught hardware fault
;;;; broke every special and the next collection (modus keeps it at #x10000CD8 since
;;;; 2026-12-27).  INIT points #GP/#PF/#UD at FAULT: the same recovery on THIS thread's
;;;; (FS-relative) handler state, the RIP at #x10000CD8, the pending-fault word (#x10000CB0) set; with no handler armed, the boot
;;;; ISR (rescue or halt).
;;;;
;;;; MEMORY: one block A carved from the JIT exec arena (identity RAM the UEFI stub
;;;; backed with pages of its own), so nothing here needs a free physical range:
;;;;   A + i*0x20000          record i's handler frames (FS:#x0FD00000 = W - 0x300000)
;;;;   A + 0x300000 + i*0x20000  record i's window W (0x11000 used), its wide filter after it (0x1000)
;;;;   A + 0x500000 + i*0x4000   record i's per-CPU block (GS)
;;;;   A + 0x540000           the thread page (table at +0x13000)
;;;;   A + 0x560000           the sync-cell arena (512 KB)
;;;;   A + 0x5E0000 + i*0x4000   record i's dynamic-binding stack (16 KB)
;;;;   A + 0x620000 + (i-4)*0x10000  slot i's result buffer
;;;;   A + 0x700000 + (i-4)*0x100000 slot i's stack (1 MB)
;;;; Records: 0 main, 1..3 unused (phase 2: the second core), 4..15 slots in A.
;;;;
;;;; MORE RECORDS AS THREADS START.  When 4..15 are all in use, MAKE-NATIVE-THREAD adds
;;;; record 16, 17, ... up to %BT-MAX-RECS, each with a BLOCK of its own taken then
;;;; (%BT-GROW) and kept for the record's next thread -- memory follows the most
;;;; threads ever alive at once, not a fixed table.  A block, B:
;;;;   B + 0x000000           handler frames (32 KB used; FS:#x0FD00000 = W - 0x300000)
;;;;   B + 0x010000           per-CPU block (GS), 16 KB
;;;;   B + 0x014000           dynamic-binding stack, 16 KB
;;;;   B + 0x018000           result buffer, 64 KB
;;;;   B + 0x028000..0x2F0000 stack, about 2.8 MB (the room the window's distance from
;;;;                          its frames leaves anyway)
;;;;   B + 0x300000           window W (0x11000 used), its wide filter after it (0x1000)
;;;; The records themselves are in the thread page after record 15; the collector walks
;;;; as many as the table's +0xF8 word says (translate-x64 EMIT-STW-LOAD-NRECS).

(defvar *bt-x64-area* 0)
(defun %bt-x64-area-bytes () #x1300000)
(defun %bt-max-recs () 128)
(defun %bt-block-bytes () #x312000)
(defvar *bt-nrecs* 16)
(defun %bt-nrecs () *bt-nrecs*)
(defvar *bt-blocks* nil "Record -> its block's address (records 16 and up), or 0.")
(defun %bt-blk (i) (svref *bt-blocks* i))
(defvar *bt-arena-blocks* 0 "Blocks %BT-GROW took from the JIT arena.")
(defun %bt-arena-blocks-max () 8)

(defun %bt-page () (+ *bt-x64-area* #x540000))
(defun %bt-window (i)
  (if (< i 16) (+ *bt-x64-area* #x300000 (* i #x20000)) (+ (%bt-blk i) #x300000)))
(defun %bt-percpu (i)
  (if (< i 16) (+ *bt-x64-area* #x500000 (* i #x4000)) (+ (%bt-blk i) #x10000)))
(defun %bt-stack-top (i)
  (if (< i 16) (+ *bt-x64-area* #x700000 (* (- i 3) #x100000)) (+ (%bt-blk i) #x2F0000)))
(defun %bt-dynb-stack (i)
  (if (< i 16) (+ *bt-x64-area* #x5E0000 (* i #x4000)) (+ (%bt-blk i) #x14000)))
(defun %bt-result-buf (i)
  (if (< i 16) (+ *bt-x64-area* #x620000 (* (- i 4) #x10000)) (+ (%bt-blk i) #x18000)))

(defun %bt-grow ()
  "Add a record with a block of its own: its number, or -1 at %BT-MAX-RECS or when no
   memory can be had.  Called with the spawn lock held."
  (let ((i *bt-nrecs*))
    (if (>= i (%bt-max-recs))
        -1
        ;; The JIT's overflow region first (idle RAM below the stack on a sized heap);
        ;; else the JIT arena, but only for %BT-ARENA-BLOCKS-MAX blocks: that is where
        ;; native code goes, and a full arena leaves new code interpreted.  Measured in
        ;; QEMU (no overflow region) before the cap: 35 blocks, ~105 MB of arena.
        (let ((b (let* ((n (%bt-block-bytes))
                        (o (if (fboundp '%jit-ovf-page) (funcall '%jit-ovf-page n) 0)))
                   (cond ((and (integerp o) (> o 4095)) o)
                         ((< *bt-arena-blocks* (%bt-arena-blocks-max))
                          (let ((a (%mmap-exec-page n)))
                            (when (and (integerp a) (> a 4095))
                              (setq *bt-arena-blocks* (+ *bt-arena-blocks* 1)))
                            a))
                         (t 0)))))
          (if (or (not (integerp b)) (< b 4096))
              -1
              (progn
                (setf (svref *bt-blocks* i) b)
                ;; a record the collector will walk is all zero first (not live)
                (dotimes (k 16) (%gc-write64 (+ (%bt-rec i) (* k 8)) 0))
                (mfence)
                (setq *bt-nrecs* (+ i 1))
                (%gc-write64 (+ (%bt-table) #xF8) *bt-nrecs*)
                i))))))
(defun %bare-sync-arena ()
  (if (zerop *bt-x64-area*)
      (values #x50000 #x58000)
      (values (+ *bt-x64-area* #x560000) (+ *bt-x64-area* #x5E0000))))
(defun %bt-ncores () 1)

(defun %bt-up-p ()
  (and (not (zerop *bt-x64-area*)) (not (zerop (mem-ref (+ (%bt-table) 8) :u32)))))
(defun %bt-stub () (%gc-read64 (%bt-table)))

;;; Ticks are the TSC's (%PC-TSC-HZ calibrates it).
(defun %bt-ms-ticks (ms) (floor (* ms (%pc-tsc-hz)) 1000))
(defun %bt-quantum () (floor (%pc-tsc-hz) 100))   ; 10 ms

(defun %bt-slot-p () (and (%bt-up-p) (>= (percpu-ref 16) (%bt-first-slot))))
(defun %thr-cpu () (if (%bt-up-p) (percpu-ref 16) 0))
(defun %bt-core-id () 0)
(defun %kmsg-core () 0)

;;; ------------------------------------------------------------------ the native half

;; test/x64-threads/gen-bytes.sh's output, from stubs.s
(defparameter *bt-x64-stub-hex*
  "fa535152565755415041514152415341554881ec00010000f30f7f0424f30f7f4c2410f30f7f542420f30f7f5c2430f3
   0f7f642440f30f7f6c2450f30f7f742460f30f7f7c2470f3440f7f842480000000f3440f7f8c2490000000f3440f7f94
   24a0000000f3440f7f9c24b0000000f3440f7fa424c0000000f3440f7fac24d0000000f3440f7fb424e0000000f3440f
   7fbc24f0000000488b056207000048896070b9400000104c8961304d85f674044c89713848c7406802000000488b1d45
   070000488b43384889c248c1ea20b9000100c00f30488b05340700004889c248c1ea20b9010100c00f3048c743680300
   000048c70425400d001000000000488b6370b9400000104c8b61304c8b7138f30f6f0424f30f6f4c2410f30f6f542420
   f30f6f5c2430f30f6f642440f30f6f6c2450f30f6f742460f30f6f7c2470f3440f6f842480000000f3440f6f8c249000
   0000f3440f6f9424a0000000f3440f6f9c24b0000000f3440f6fa424c0000000f3440f6fac24d0000000f3440f6fb424
   e0000000f3440f6fbc24f00000004881c400010000415d415b415a415941585d5f5e5a595b31c0fbc300000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000065488b0425100000004883f808724f48
   8b0d0206000048c1e006488d840100010000c74060010000006548c70425003f000000000000488905c3050000488d81
   00010000488905bd050000488b05ce050000488905b7050000e9a2fdffffc30000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   50515265488b0c25003f00004885c9741a0f3148c1e2204809d04839c8720c48c70425400d0010010000005a5958ff25
   f40400000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   00000000000000000000000000000000fa488b05180400004889c248c1ea20b9010100c00f3031c031d2b9000100c00f
   300f010d08040000488b0d030400004881c1000200000fb7010fb7510648c1e2104809d08b510848c1e2204809d04889
   05d3030000488d05a4feffff66890148c1e8106689410648c1e810894108e8b7020000fb31c0c3000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   0000000000000000000000000000000000000000000000000000000000000000faf4ebfd000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000
   5064488b0425800100104885c0587532ff252a0200005064488b0425800100104885c058751cff251c0200005064488b
   0425800100104885c0587517ff250e0200004883c408c70425b00c00100b000000eb0bc70425b00c0010040000004c8b
   1c244c891c25d80c001064488b04258001001064488b2c258801001064488b14259001001064488b1c259801001048c7
   0425200d001000000000644c8b1425000400104d85d2745049ffca644c8914250004001049c1e2054c03159901000064
   4d8b1a644c891c2580010010644d8b5a08644c891c2588010010644d8b5a10644c891c2590010010644d8b5a18644c89
   1c2598010010eb274d31db644c891c2580010010644c891c2588010010644c891c2590010010644c891c259801001048
   89c4b80910addefbffe2488b0d010100004881c1d0000000e8780000008b505a81e2ffffff0081fa4981c30075668b50
   5d48891500010000488905e1000000488d059afeffffe863000000488b0dc00000004881c1e0000000e8370000004889
   05c3000000488d058afeffffe83d000000488b0d9a0000004883c160e814000000488905a8000000488d057dfeffffe8
   1a000000c30fb7010fb7510648c1e2104809d08b510848c1e2204809d0c366890148c1e8106689410648c1e810894108
   c300000000000000000000000000000000000000000000000000000000000000")

(defun %bt-x64-hex (c)
  (let ((n (char-code c)))
    (cond ((<= 48 n 57) (- n 48)) ((<= 97 n 102) (- n 87)) ((<= 65 n 70) (- n 55)) (t -1))))

(defun %bt-stub-install ()
  "The stubs into an 8 KB exec page: S.  Its data block zeroed, the table's and main's
   per-CPU block's addresses in it."
  (let ((s (%mmap-exec-page 8192)) (hex *bt-x64-stub-hex*) (n 0) (hi -1))
    (when (or (not (integerp s)) (< s 4096)) (return-from %bt-stub-install 0))
    (dotimes (k 8192) (setf (mem-ref (+ s k) :u8) 0))
    (dotimes (k (length hex))
      (let ((v (%bt-x64-hex (char hex k))))
        (when (>= v 0)
          (if (< hi 0)
              (setq hi v)
              (progn (setf (mem-ref (+ s n) :u8) (+ (* hi 16) v))
                     (setq n (+ n 1) hi -1))))))
    (%gc-write64 (+ s #x818) (%bt-table))
    (%gc-write64 (+ s #x820) (%bt-percpu 0))
    s))

(defun %bt-switch (from to)
  "Leave record FROM (published SAFE) for record TO.  Returns when something switches
   back to FROM."
  (let ((d (+ (%bt-stub) #x800)))
    (%gc-write64 d (%bt-rec from))
    (%gc-write64 (+ d 8) (%bt-rec to))
    (%gc-write64 (+ d 16) (%bt-percpu to))
    (%jit-call (%bt-stub))
    0))

(defun %bt-hold (i)
  "As bare-threads.lisp's.  The preempt word may be set already; and a slot preempted in
   here comes back with a new slice, so once more until there is none."
  (let ((dl (+ (%bt-percpu i) #x3F00)))
    (loop
      (%gc-write64 dl 0)
      (%gc-write64 #x10000D40 0)
      (when (zerop (%gc-read64 dl)) (return 0)))))

;;; ------------------------------------------------------------------ records

(defun %bt-prepare-record (i core sp-entry)
  "A fresh window, per-CPU block and record for slot I.  SP-ENTRY: the raw entry address
   the switch's RET lands on -- its stack gets the switch's frame (256 bytes of XMM, 11
   registers, all zero) and then that address, then the DEAD stub's."
  (declare (ignore core))
  (let ((w (%bt-window i)) (pc (%bt-percpu i)) (rec (%bt-rec i)) (top (%bt-stack-top i)))
    (dotimes (k 9216) (%gc-write64 (+ w (* k 8)) 0))  ; and the filter after it
    (dotimes (k 2048) (%gc-write64 (+ pc (* k 8)) 0))
    ;; its handler frames, when the image keeps them at FS:#x0FD00000 (32 KB)
    (dotimes (k 4096) (%gc-write64 (+ (- w #x300000) (* k 8)) 0))
    (%gc-write64 (+ w #xC30) (- w #x10000000))        ; the self slot: its delta
    ;; ITS BINDING STACK, laid out as modus's prelude reads one (THE EXTENSION, AN EXTENSION
    ;; GROWS): the capacity in the word below entry 0, the entries from +16, the 1 KB index
    ;; cache after the last of them -- 959 entries and the cache fill the 16 KB.  Pointed at
    ;; the area itself, with no capacity word, the capacity was read from the word before it
    ;; (the last of the previous slot's cache) and the cache was written wherever that said:
    ;; the T420's relay threads corrupted the heap -- desks hung at their first frame, or the
    ;; gateway's start died on an illegal instruction.
    (setf (mem-ref (+ (%bt-dynb-stack i) 8) :u64) 959)
    (setf (mem-ref (+ w #xC60) :u64) (+ (%bt-dynb-stack i) 16))
    ;; ITS WIDE FILTER, 4096 counters in the page after the window (modus prelude %DYNB-FILTER), as
    ;; a hosted thread has one.  With the narrow one's 256 and the forty or so specials a thread
    ;; starts with, a read of one it never bound often walked them all: 670 ns on an i3 where the
    ;; main thread needs 4, and 32 with this.
    (setf (mem-ref (+ w #xC70) :u64) (+ w #x11000))
    (setf (mem-ref (+ pc 16) :u64) i)                 ; CPU id = record index (2i raw)
    (dotimes (k 16) (%gc-write64 (+ rec (* k 8)) 0))
    (setf (mem-ref (+ rec #x20) :u32) 0)              ; home: core 0
    (%gc-write64 (+ rec #x38) (- w #x10000000))
    (%gc-write64 (+ rec #x40) (%gc-region-0))
    (%gc-write64 (+ rec #x48) 2)
    (%gc-write64 (+ rec #x78) top)
    (when sp-entry
      (let ((f (- top (+ 256 (* 8 11) 16))))
        (dotimes (k (+ 32 11 2)) (%gc-write64 (+ f (* k 8)) 0))
        (%gc-write64 (+ f 256 88) sp-entry)
        (%gc-write64 (+ f 256 96) (+ (%bt-stub) #x500))
        (%gc-write64 (+ rec #x70) f)
        (%gc-write64 (+ rec #x68) 2)))
    rec))

(defun %bt-init ()
  "Turn the layer on: carve the block, install the stubs and the timer ISR, arm
   stop-the-world.  1, or 0 when there is no room in the JIT arena."
  (if (%bt-up-p)
      1
      (progn
        (when (zerop *bt-x64-area*)
          ;; The JIT's overflow region first (modus mvm-eval %JIT-OVF-PAGE: idle RAM below the
          ;; stack on a sized-heap T420), which leaves the arena to code; the arena without it.
          (let ((a (let* ((n (%bt-x64-area-bytes))
                          (o (if (fboundp '%jit-ovf-page) (funcall '%jit-ovf-page n) 0)))
                     (if (and (integerp o) (> o 4095)) o (%mmap-exec-page n)))))
            (when (or (not (integerp a)) (< a 4096)) (return-from %bt-init 0))
            (setq *bt-x64-area* a)))
        (let ((tt (%bt-table)) (r0 (%gc-region-0)))
          (dotimes (k 512) (%gc-write64 (+ tt (* k 8)) 0))
          (let ((a (%bare-sync-arena))) (dotimes (k 16) (%gc-write64 (+ a (* k 8)) 0)))
          (dotimes (k 2048) (%gc-write64 (+ (%bt-percpu 0) (* k 8)) 0))
          (setq *bt-funs* (make-array (%bt-max-recs)))
          (setq *bt-results* (make-array (%bt-max-recs)))
          (setq *bt-blocks* (make-array (%bt-max-recs) :initial-element 0))
          (setq *bt-nrecs* 16)
          (%gc-write64 (+ tt #xF8) 16)
          (let ((s (%bt-stub-install)))
            (when (zerop s) (return-from %bt-init 0))
            (%gc-write64 tt s))
          (%gc-write64 #x10000DA8 (%bt-page))
          ;; No carved thread regions and no lock arena.  The collector counts the regions in
          ;; +0x60, but it reads the arena's base and frontier at the band's (+0x58) +0xBC00
          ;; without asking whether there is a band: with 0 there, those were the words at
          ;; #xBC00, in RAM the firmware leaves as it likes, and a collection walked, and wrote
          ;; into, whatever they named (test/x64-threads/gc-room.l).  So the band is the thread
          ;; page, where these words are 0: no arena.
          (%gc-write64 (+ tt #x60) 0)
          (%gc-write64 (+ (%bt-page) #xBC00) 0)
          (%gc-write64 (+ (%bt-page) #xBC08) 0)
          (%gc-write64 (+ tt #x58) (%bt-page))
          (let ((rec0 (%bt-rec 0)))
            (%gc-write64 (+ rec0 #x00) 1)
            (%gc-write64 (+ rec0 #x38) 0)
            (%gc-write64 (+ rec0 #x40) r0)
            (%gc-write64 (+ rec0 #x78) (%gc-read64 (+ r0 #x18)))
            (%gc-write64 (+ rec0 #x68) 3))
          ;; main: GS = its per-CPU block (CPU id 0), FS = 0; the timer ISR in
          (%jit-call (+ (%bt-stub) #x400))
          (%gc-write64 #x10000D40 0)
          (%gc-write64 #x10000D48 (+ (%bt-stub) #x200))
          (mfence)
          (%gc-write64 (+ tt #x50) 1)                   ; stop-the-world ARMED
          (%rt-threads-on)
          (setf (mem-ref (+ tt 8) :u32) 1)
          1))))

;;; ------------------------------------------------------------------ starting

;; THE SPAWN'S JIT-EAGER only when something may be new: it walks every registered module
;; even with nothing to translate -- 45 ms a spawn on the T420 desk (11,137 runtime
;; DEFUNs).  Here it only warms the slot's callees (they still go native when hot), so a
;; cheap test will do: the registry's size and the native count as the last call left them.
(defvar *bt-jit-seen* nil)
(defun %bt-jit-state ()
  (list (if (and (boundp '*jit-module-registry*) (hash-table-p *jit-module-registry*))
            (hash-table-count *jit-module-registry*)
            0)
        (if (and (boundp '*jit-native-defun-count*) (integerp *jit-native-defun-count*))
            *jit-native-defun-count*
            0)))
(defun %bt-jit-warm ()
  "JIT-EAGER unless the state is as the last one here left it (then nothing is new)."
  (unless (equal (%bt-jit-state) *bt-jit-seen*)
    (handler-case (jit-eager) (error () nil))
    (setq *bt-jit-seen* (%bt-jit-state))))

(defun %make-native-thread (fn &rest args)
  "Start FN (no arguments) as a thread on this core, sharing the main thread's heap.
   Its record number (4 up), -1 when every slot is in use and no more can be added,
   -2 when the layer could not start."
  (declare (ignore args))
  (if (zerop (%bt-init))
      -2
      (progn
        (when (and (zerop (%thr-cpu)) (fboundp 'jit-eager))
          (%bt-jit-warm))
        (let ((lk (%bt-spawn-lock)))
          ;; a slot holding the lock may be switched out: both sides let it run
          (loop (when (zerop (xchg-mem lk 1)) (return nil)) (bt-yield))
          (let ((i (let ((f (%bt-free-slot))) (if (< f 0) (%bt-grow) f))))
            (if (< i 0)
                (progn (%mutex-unlock lk) -1)
                (progn
                  (setf (svref *bt-funs* i) fn)
                  (let ((rec (%bt-prepare-record i 0 (%bt-entry '%bt-slot-main))))
                    (setf (mem-ref (+ rec #x08) :u32) 1)
                    (mfence)
                    (setf (mem-ref (+ rec #x60) :u32) 1))
                  (%mutex-unlock lk)
                  i)))))))

;;; A thread's value comes back BY POINTER: there is one heap.  Kept in a global vector
;;; (a GC root) until joined.
(defvar *bt-results* nil)
(defun %bt-publish-result (i v)
  (unless *bt-results* (setq *bt-results* (make-array (%bt-max-recs))))
  (setf (svref *bt-results* i) v)
  (%gc-write64 (+ (%bt-rec i) #x28) 4))
(defun %bt-result (i)
  (let ((v (and *bt-results* (svref *bt-results* i))))
    (when *bt-results* (setf (svref *bt-results* i) nil))
    v))

(defun bt-pin-next (core) (declare (ignore core)) nil)
(defun bt-spawn (fn &optional core)
  "Start FN (a function of no arguments) as a thread; its handle (BT-JOIN)."
  (declare (ignore core))
  (let ((i (%make-native-thread fn)))
    (if (< i 0) (error "bt-spawn: no thread could be started (~D)" i) i)))

;;; ------------------------------------------------------------------ the runtime lock
;;; Every thread allocates in region 0, so a locked section needs no arena: the lock is
;;; a mutex with an owner and a depth (0x10000DC0 lock, DC8 owner = cpu+1, DD0 depth).

(defun %rt-enter-locked ()
  (let ((me (+ (%thr-cpu) 1)))
    (if (= (%gc-read64 (%rt-owner-addr)) me)
        (%gc-write64 (%rt-depth-addr) (+ (%gc-read64 (%rt-depth-addr)) 1))
        (progn
          (unless (zerop (%gc-read64 (%rt-mutex-addr)))
            (%gc-write64 #x10000DE8 (+ (%gc-read64 #x10000DE8) 1)))
          (%mutex-lock (%rt-mutex-addr))
          (%gc-write64 #x10000DE0 (+ (%gc-read64 #x10000DE0) 1))
          (%gc-write64 (%rt-owner-addr) me)
          (%gc-write64 (%rt-depth-addr) 1)))
    0))

(defun %rt-leave-locked ()
  (let ((me (+ (%thr-cpu) 1)))
    (when (= (%gc-read64 (%rt-owner-addr)) me)
      (let ((d (- (%gc-read64 (%rt-depth-addr)) 1)))
        (if (> d 0)
            (%gc-write64 (%rt-depth-addr) d)
            (progn
              (%gc-write64 (%rt-depth-addr) 0)
              (%gc-write64 (%rt-owner-addr) 0)
              (%mutex-unlock (%rt-mutex-addr))))))
    0))

(defun %rt-enter-sized (bytes) (declare (ignore bytes)) (%rt-enter))
;; ... and none to carve: bare-threads.lisp's found no room at the top of a sized heap, and
;; since modus e90422d8 MAKE-THREAD refuses when this says 0 -- no gateway, no SSH.
(defun %rt-arena-carve () 1)
(defun %rt-arena-refill-check () 0)
(defun %gc-collect-region-0 ()
  "A stop-the-world collection of region 0, now (every thread's heap)."
  (set-alloc-limit (get-alloc-ptr))
  (%gc-collect-now)
  0)

(defun %rt-threads-on ()
  "Open the threads gate (slots bind specials in their own windows from now on)."
  (unless (= (mem-ref (%rt-gate-addr) :u32) 1)
    (%gc-write64 (%rt-owner-addr) 0)
    (%gc-write64 (%rt-depth-addr) 0)
    (%gc-write64 (%rt-mutex-addr) 0)
    (%gc-write64 #x10000DE0 0)
    (%gc-write64 #x10000DE8 0)
    (mfence)
    (setf (mem-ref (%rt-gate-addr) :u32) 1))
  1)

(defun %ha-carve () (if (= (%bt-init) 1) 1 0))
(defun %ha-percpu-base () (%bt-percpu 0))
(defun %ha-set-percpu-mode (v) (declare (ignore v)) 0)
(defun %ha-percpu-mode () (if (%bt-up-p) 1 0))
(defun %ha-nregions () 1)
;; no per-thread region layout (the SB-THREAD shim reaps exited threads only after a
;; full table, which is when it matters here)
(defun %ha-layout-p () nil)

;;; The Pi's stack guard pages and guard traps have no x64 counterpart yet.
(defun %bt-stack-guards () 0)
