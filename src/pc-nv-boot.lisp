;;; pc-nv-boot.lisp -- structures the GSP boot hands to the card
;;;
;;; Pure layout: each builder takes physical (bus) addresses and a
;;; WRITE64 function (pa value), so the same code fills real memory on
;;; the card's host and a table in a test.

(defconstant +nv-page+ 4096)

(defun nv-radix3-bytes (size)
  "Bytes of table a radix3 map of a SIZE-byte image needs: one page
each for levels 0 and 1, then level 2's page-address list."
  (let ((pages (ceiling size +nv-page+)))
    (+ (* 2 +nv-page+)
       (* +nv-page+ (ceiling (* 8 pages) +nv-page+)))))

(defun nv-radix3 (image-pa size table-pa write64)
  "Map the SIZE-byte image at IMAGE-PA (physically contiguous) as GSP
radix3 tables at TABLE-PA.  Level 0 is one entry pointing at level 1;
level 1 lists level 2's pages; level 2 lists the image's pages.  The
GSP's limit is 512 level-2 pages, so 1 GB of image.  Returns level 0's
address, which goes into the WPR metadata."
  (let* ((pages (ceiling size +nv-page+))
         (l1 (+ table-pa +nv-page+))
         (l2 (+ table-pa (* 2 +nv-page+)))
         (l2-pages (ceiling (* 8 pages) +nv-page+)))
    (when (> l2-pages 512) (error "image of ~D bytes is past radix3's 1 GB" size))
    (unless (zerop (mod (logior image-pa table-pa) +nv-page+))
      (error "radix3 needs page-aligned image and tables"))
    (funcall write64 table-pa l1)
    (dotimes (i l2-pages)
      (funcall write64 (+ l1 (* 8 i)) (+ l2 (* i +nv-page+))))
    (dotimes (i pages)
      (funcall write64 (+ l2 (* 8 i)) (+ image-pa (* i +nv-page+))))
    table-pa))

;;; ------------------------------------------------------------------
;;; The framebuffer's top: what the boot carves out of VRAM
;;;
;;; From the top down (nouveau tu102_gsp_oneinit, r570 libos3 on GA102):
;;;   the VBIOS's VGA workspace
;;;   FRTS, 1 MB (FWSEC-FRTS fills it; WPR2 ends with it)
;;;   the RISC-V bootloader, GSP-RM's ELF, GSP's heap   } WPR2
;;;   the WPR metadata (256 bytes)                       }
;;;   a 1 MB heap outside WPR2

(defun %nv-down (x align) (* align (floor x align)))

(defun nv-wpr-heap-size (fb-size)
  "GSP-RM's heap for an FB-SIZE-byte card: libos3 (GA10x on 570.144):
22 MB for the OS, 8 MB base, 96 KB per GB of VRAM, 96 MB for clients
(2048 channels), each rounded to 1 MB -- at least 88 MB (OpenRM's
production minimum; nouveau's r570 header has the coverage build's 170)."
  (let ((gb (ceiling fb-size (ash 1 30))))
    (flet ((mb (x) (* (ash 1 20) (ceiling x (ash 1 20)))))
      (max (+ (ash 22 20) (ash 8 20) (mb (* 96 1024 gb)) (mb (* 48 1024 2048)))
           (* 88 (ash 1 20))))))

(defun nv-vga-workspace (fb-size reg)
  "Where the VBIOS's VGA workspace starts, from register #x625F04's
value REG."
  (let ((base (- fb-size #x100000)))
    (if (not (logbitp 3 reg))
        base
        (let ((addr (ash (logand reg #xFFFFFF00) 8)))
          (if (< addr base) (- fb-size #x20000) addr)))))

(defun nv-fb-layout (fb-size vga-reg boot-size elf-size)
  "The VRAM layout for GSP's boot: a plist of addresses and sizes.
BOOT-SIZE is the RISC-V bootloader's payload, ELF-SIZE GSP-RM's image."
  (let* ((vga (nv-vga-workspace fb-size vga-reg))
         (frts-size #x100000)
         (frts (- (%nv-down vga #x20000) frts-size))
         (boot (%nv-down (- frts boot-size) #x1000))
         (elf (%nv-down (- boot elf-size) #x10000))
         (heap (%nv-down (- elf (nv-wpr-heap-size fb-size)) #x100000))
         (heap-size (%nv-down (- elf heap) #x100000))
         (wpr2 (%nv-down (- heap 256) #x100000)))
    (list :fb-size fb-size :vga vga :vga-size (- fb-size vga)
          :frts frts :frts-size frts-size
          :boot boot :boot-size boot-size :elf elf :elf-size elf-size
          :heap heap :heap-size heap-size
          :wpr2 wpr2 :wpr2-size (- (+ frts frts-size) wpr2)
          :wpr2-end (%nv-down vga #x20000)
          :non-wpr-heap (- wpr2 #x100000) :non-wpr-heap-size #x100000)))

(defun nv-wpr-meta (at layout write64 &key radix3 bootloader bootloader-size
                                            code-offset data-offset manifest-offset
                                            signature signature-size)
  "Write GspFwWprMeta (570.144's, 256 bytes) at AT.  RADIX3, BOOTLOADER
and SIGNATURE are system-memory addresses."
  (let ((fields
          (list #xDC3AAE21371A60B3 1                       ; magic, revision
                radix3 (getf layout :elf-size)
                bootloader bootloader-size code-offset data-offset manifest-offset
                signature signature-size
                (getf layout :non-wpr-heap)                ; gspFwRsvdStart
                (getf layout :non-wpr-heap) (getf layout :non-wpr-heap-size)
                (getf layout :wpr2)
                (getf layout :heap) (getf layout :heap-size)
                (getf layout :elf) (getf layout :boot)
                (getf layout :frts) (getf layout :frts-size)
                (getf layout :wpr2-end) (getf layout :fb-size)
                (getf layout :vga) (getf layout :vga-size)
                0)))                                       ; bootCount
    (loop for v in fields for o from 0 by 8
          do (funcall write64 (+ at o) v))
    ;; partition RPC, ELF offsets, flags, PMU reserve, verified: all zero
    (loop for o from (* 8 (length fields)) below 256 by 8
          do (funcall write64 (+ at o) 0))
    at))
