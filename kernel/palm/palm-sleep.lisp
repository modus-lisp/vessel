;;;; palm-sleep.lisp -- the Tungsten|E2 off as Palm OS turns it off: the PXA255's sleep mode, the core and
;;;; every peripheral without power, the RAM refreshing itself, a button bringing it all back where it was.
;;;; With the screen dark and the core idling (what this replaces) a charge lasted hours; asleep the Palm
;;;; is meant to keep for days.
;;;;
;;;; The core's own state, and the way back through the Palm's ROM, are the boot stub's :PALM-SLEEP
;;;; routine (modus boot/boot-arm32-cl.lisp).  Here: the peripherals.  Their registers are lost, so those
;;;; nobody sets up again (the pins, the clocks, the backlight's PWM, the timer, the interrupts, the console's UART) are read
;;;; before and written after; the rest -- the screen, the pen's codec, the card, USB -- start afresh, and
;;;; the radio stays off until something asks for it (the Signer dials again by itself).

(defconstant +pm-pwr+ #x0EE00000
  "VA of the power manager, PA #x40F00000: PSSR +4, PWER +#xC, PRER +#x10, PFER +#x14, PEDR +#x18, PGSR0-2 +#x20.")
(defconstant +pm-rtc+ #x30200000
  "VA of the RTC, PA #x40900000 (the board's third device section): RCNR +0, RTAR +4, RTSR +8.")

(defconstant +pm-pwm0+ #x0C400000
  "VA of PWM 0, PA #x40B00000: control +0, duty +4, period +8.  The backlight's brightness (GPIO 16); Palm OS
   sets it and we never do, so what it was is all we know.")
(defconstant +pm-pwm1+ #x0C500000 "VA of PWM 1, PA #x40C00000.")

(defvar *pm-sleeps* 0 "How many times the Palm has slept since it started.")
(defvar *pm-woken-by* 0 "PEDR after the last sleep: the bit of the GPIO that woke it (31: the alarm).")
(defvar *pm-slept* 0 "The seconds the last sleep lasted, by the RTC.")

(defun %pm-sleep-entry ()
  "The VA of the boot stub's :PALM-SLEEP (its variables +232), or NIL."
  (let ((at (+ (* 65536 (mem-ref #x10EA :u16)) (mem-ref #x10E8 :u16))))
    (and (< 0 at #x100000) at)))

(defun %pm-regs (base offsets)
  "The registers at BASE + each of OFFSETS: (ADDRESS . VALUE) each, for %PM-REGS-SET."
  (mapcar (lambda (o) (cons (+ base o) (%ip-in32 (+ base o)))) offsets))

(defun %pm-regs-set (regs)
  (dolist (r regs) (%ip-out32 (car r) (cdr r))))

(defun %pm-uart-divisor ()
  "FFUART's divisor latch, DLL and DLH, behind LCR's DLAB."
  (let ((lcr (%ip-in32 (+ +ip-uart+ #xC))))
    (%ip-out32 (+ +ip-uart+ #xC) (logior lcr #x80))
    (prog1 (list (%ip-in32 +ip-uart+) (%ip-in32 (+ +ip-uart+ 4)))
      (%ip-out32 (+ +ip-uart+ #xC) lcr))))

(defun %pm-codec-off ()
  "The WM9712 without power, its AC97 link too (as Linux's driver leaves it): it hangs on the battery, not
   on the PXA, and would go on drawing.  PM-TOUCH-INIT's cold reset brings it back."
  (when *pm-touch-ok*
    (pm-codec-write #x78 0)                                  ; DIGITISER2: no detector, no digitiser
    (pm-codec-write #x3C #xFFFF)
    (pm-codec-write #x3E #xFFFF)
    (pm-codec-write #x26 #xFFFF)))

(defun pm-sleep (&optional seconds)
  "Sleep until the power button or an application button is pressed, or SECONDS have gone: T; or NIL, having
   done nothing, when the boot stub has no sleep routine.  The screen, the radio and USB must be off, no
   FIQ on.  After it the pins, the clocks, the timer, the interrupts and the console's UART are as they were."
  (let ((at (%pm-sleep-entry)))
    (when at
      (%pm-codec-off)
      (let* ((levels (%pm-regs +pm-gpio+ '(0 4 8)))          ; GPLR: what the outputs drive
             (dirs (%pm-regs +pm-gpio+ '(#x0C #x10 #x14)))
             (gpio (%pm-regs +pm-gpio+ '(#x30 #x34 #x38 #x3C #x40 #x44 #x54 #x58 #x5C #x60 #x64 #x68)))
             (clocks (%pm-regs +pm-clk+ '(4)))
             (pwm (append (%pm-regs +pm-pwm0+ '(0 8 4)) (%pm-regs +pm-pwm1+ '(0 8 4))))
             (timer (%pm-regs +pm-ost+ '(0 4 8 #xC #x1C)))
             (intc (%pm-regs +pm-intc+ '(8 #x14 4)))
             (div (%pm-uart-divisor))
             (uart (%pm-regs +ip-uart+ '(#x10 4)))
             (lcr (%ip-in32 (+ +ip-uart+ #xC)))
             (alarm (if seconds #x80000000 0))
             (t0 (%ip-in32 +pm-rtc+)))
        ;; what wakes it: GPIO 1 rising (reset let go; the ROM then starts Palm OS), 2 rising (power),
        ;; 5 7 11 13 falling (the application buttons), the RTC's alarm
        (%ip-out32 (+ +pm-pwr+ #x0C) (logior #x28A6 alarm))
        (%ip-out32 (+ +pm-pwr+ #x10) #x0006)
        (%ip-out32 (+ +pm-pwr+ #x14) #x28A0)
        ;; the pins meanwhile, as Palm OS has them: low the radio's (32 33 80), the panel's, the
        ;; backlight's and the card's (37 56 55); and USB's pull-up (53), which it keeps
        (%ip-out32 (+ +pm-pwr+ #x20) #x04780000)
        (%ip-out32 (+ +pm-pwr+ #x24) #x02000000)
        (%ip-out32 (+ +pm-pwr+ #x28) 0)
        (when seconds
          (%ip-out32 (+ +pm-rtc+ 8) 1)                       ; RTSR: AL cleared, the alarm off
          (%ip-out32 (+ +pm-rtc+ 4) (logand (+ t0 seconds) #xFFFFFFFF))
          (%ip-out32 (+ +pm-rtc+ 8) 4))                      ; ALE
        (jump-to-address at)
        ;; ---- awake ----
        (setq *pm-woken-by* (%ip-in32 (+ +pm-pwr+ #x18)))
        (when seconds (%ip-out32 (+ +pm-rtc+ 8) 1))
        (loop for (l . level) in levels for (d . dir) in dirs
              do (%ip-out32 (+ l #x18) (logand level dir))              ; GPSR
                 (%ip-out32 (+ l #x24) (logand (lognot level) dir)))    ; GPCR
        (%pm-regs-set gpio) (%pm-regs-set dirs)
        (%pm-regs-set clocks)
        (%pm-regs-set pwm)                                   ; after their clocks
        (%ip-out32 (+ +ip-uart+ #xC) (logior lcr #x80))
        (%ip-out32 +ip-uart+ (first div)) (%ip-out32 (+ +ip-uart+ 4) (second div))
        (%ip-out32 (+ +ip-uart+ #xC) lcr)
        (%ip-out32 (+ +ip-uart+ 8) 7)                                   ; FCR: the FIFOs on, empty
        (%pm-regs-set uart)
        (%ip-out32 (+ +pm-ost+ #x14) #xF)
        (%pm-regs-set timer) (%pm-regs-set intc)
        (incf *pm-sleeps*)
        (setq *pm-slept* (- (%ip-in32 +pm-rtc+) t0))
        t))))
