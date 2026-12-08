;;;; android-ui-widgets.lisp -- the rest of ios-swift.lisp's components on Android (android-host.lisp has the basic
;;;; ones): dates and colours, sheets and navigation, pages, gestures and animation, shapes and images.  Loaded after
;;;; android-host.lisp, in its package.
;;;;
;;;; Where Android's framework has no such view, the nearest it has stands in, as on Windows: a page control is a row
;;;; of dots, a sheet a Dialog at the bottom of the screen, a page view a HorizontalScrollView that snaps, a stepper two
;;;; buttons, pull-to-refresh a drag down at the list's top.  (androidx's ViewPager and SwipeRefreshLayout are a
;;;; library, not the phone's.)  Gestures are a touch listener whose events come to Lisp a moment later, so a gesture
;;;; is recognized from DOWN to UP, not as it moves.

(in-package #:vessel-android)

(defun accent () (if *dark* #x0A84FF #x007AFF))

;;; ---- dates -----------------------------------------------------------------------------------------------------------

(defun calendar-of (seconds)
  (let ((c (jcall "java.util.Calendar" "getInstance" "()Ljava/util/Calendar;")))
    (jcall c "setTimeInMillis" "(J)V" (* 1000 seconds))
    c))

(defun ymd-of (seconds)
  (let ((c (calendar-of seconds)))
    (prog1 (list (jcall c "get" "(I)I" 1) (jcall c "get" "(I)I" 2) (jcall c "get" "(I)I" 5)) (jfree c))))

(defun seconds-of (year month day)
  (let ((c (jcall "java.util.Calendar" "getInstance" "()Ljava/util/Calendar;")))
    (jcall c "set" "(III)V" year month day)
    (prog1 (floor (jcall c "getTimeInMillis" "()J") 1000) (jfree c))))

(defun date-text (seconds)
  (let ((df (jcall "java.text.DateFormat" "getDateInstance" "(I)Ljava/text/DateFormat;" 2))   ; MEDIUM
        (d (jnew "java.util.Date" "(J)V" (* 1000 seconds))))
    (prog1 (jcall df "format" "(Ljava/util/Date;)Ljava/lang/String;" d) (jfree df d))))

(defun date-new (seconds x y)
  "iOS's compact date picker: a button showing the date, whose tap opens the date dialog."
  (let* ((v (view-new "android.widget.Button"))
         (handle (add-view :date v x y 0 0 :value seconds)))
    (compact v)
    (jcall v "setMinHeight" "(I)V" (px 34))
    (set-text v (date-text seconds))
    (on-click v (lambda ()
                  (destructuring-bind (yy mm dd) (ymd-of (ctl-value (ctl-of handle)))
                    (let ((d (jnew "android.app.DatePickerDialog"
                                   "(Landroid/content/Context;Landroid/app/DatePickerDialog$OnDateSetListener;III)V"
                                   *ctx* (listener "android.app.DatePickerDialog$OnDateSetListener"
                                                   (lambda (m args)
                                                     (declare (ignore m))
                                                     (let ((s (apply #'seconds-of (rest args))))
                                                       (date-set handle s)
                                                       (ui-event (list :date handle s)))))
                                   yy mm dd)))
                      (jcall d "show" "()V")
                      (jfree d)))))
    handle))

(defun date-set (h seconds)
  (let ((ctl (ctl-of h)))
    (setf (ctl-value ctl) seconds)
    (case (ctl-kind ctl)
      (:date (set-text (ctl-view ctl) (date-text seconds)))
      (:calendar (jcall (ctl-view ctl) "setDate" "(J)V" (* 1000 seconds))))))

(defhandler *set-value-handlers* (:date :calendar) (h v) (date-set h v))

(defun calendar-new (seconds x y w h)
  (let* ((v (view-new "android.widget.CalendarView"))
         (handle (add-view :calendar v x y w h :value seconds)))
    (jcall v "setDate" "(J)V" (* 1000 seconds))
    (jcall v "setOnDateChangeListener" "(Landroid/widget/CalendarView$OnDateChangeListener;)V"
           (listener "android.widget.CalendarView$OnDateChangeListener"
                     (lambda (m args)
                       (declare (ignore m))
                       (let ((s (apply #'seconds-of (rest args))))
                         (setf (ctl-value (ctl-of handle)) s)
                         (ui-event (list :date handle s))))))
    handle))

;;; ---- colours and fonts -------------------------------------------------------------------------------------------------

(defparameter *swatches*
  '(("Red" . #xFF3B30) ("Orange" . #xFF9500) ("Yellow" . #xFFCC00) ("Green" . #x34C759) ("Mint" . #x00C7BE)
    ("Teal" . #x30B0C7) ("Cyan" . #x32ADE6) ("Blue" . #x007AFF) ("Indigo" . #x5856D6) ("Purple" . #xAF52DE)
    ("Pink" . #xFF2D55) ("Brown" . #xA2845E) ("Gray" . #x8E8E93) ("Black" . #x000000) ("White" . #xFFFFFF))
  "The colour dialog's colours (iOS's system colours): Android has no colour picker of its own.")

(defun choose (title items fn)
  "A dialog of ITEMS (strings); the index picked goes to FN."
  (let ((b (jnew "android.app.AlertDialog$Builder" "(Landroid/content/Context;)V" *ctx*)))
    (jcall b "setTitle" "(Ljava/lang/CharSequence;)Landroid/app/AlertDialog$Builder;" title)
    (jcall b "setItems" "([Ljava/lang/CharSequence;Landroid/content/DialogInterface$OnClickListener;)Landroid/app/AlertDialog$Builder;"
           (coerce items 'vector)
           (listener "android.content.DialogInterface$OnClickListener"
                     (lambda (m args) (declare (ignore m)) (funcall fn (second args)))))
    (jcall b "show" "()Landroid/app/AlertDialog;")
    (jfree b)))

(defun swatch (view rgb)
  (jcall view "setBackground" "(Landroid/graphics/drawable/Drawable;)V" (rounded rgb 8)))

(defun color-well-new (rgb x y w h)
  (let* ((v (view-new "android.view.View"))
         (handle (add-view :color v x y (if (plusp w) w 44) (if (plusp h) h 32) :value rgb)))
    (swatch v rgb)
    (on-click v (lambda ()
                  (choose "Colour" (mapcar #'car *swatches*)
                          (lambda (i)
                            (let ((c (cdr (nth i *swatches*))))
                              (setf (ctl-value (ctl-of handle)) c)
                              (swatch v c)
                              (ui-event (list :color handle c)))))))
    handle))

(defhandler *set-value-handlers* :color (h v)
  (setf (ctl-value (ctl-of h)) v)
  (swatch (ctl-view (ctl-of h)) v))

(defun color-picker-show ()
  (let ((handle (new-handle (make-ctl :kind :picker-sheet))))
    (choose "Colour" (mapcar #'car *swatches*)
            (lambda (i) (ui-event (list :color handle (cdr (nth i *swatches*))))))
    handle))

(defparameter *fonts* '("sans-serif" "sans-serif-medium" "sans-serif-condensed" "serif" "monospace" "casual" "cursive"))

(defun font-picker-show ()
  (let ((handle (new-handle (make-ctl :kind :picker-sheet))))
    (choose "Font" *fonts* (lambda (i) (ui-event (list :font handle (nth i *fonts*)))))
    handle))

;;; ---- the page control ------------------------------------------------------------------------------------------------

(defun page-dots (h)
  (let ((ctl (ctl-of h)))
    (loop for d in (getf (ctl-data ctl) :dots) for i from 0
          do (set-text-color d (if (= i (ctl-value ctl)) (ink) (if *dark* #x48484A #xC7C7CC))))))

(defun page-control-new (pages current x y)
  (let* ((row (view-new "android.widget.LinearLayout"))
         (handle (add-view :page row x y 0 0 :value current))
         (dots '()))
    (dotimes (i pages)
      (let ((d (view-new "android.widget.TextView")) (index i))
        (set-text d (string (code-char #x25CF)))
        (text-size d 11)
        (jcall d "setPadding" "(IIII)V" (px 5) (px 4) (px 5) (px 4))
        (jcall row "addView" "(Landroid/view/View;)V" d)
        (on-click d (lambda ()
                      (setf (ctl-value (ctl-of handle)) index)
                      (page-dots handle)
                      (ui-event (list :page handle index))))
        (push d dots)))
    (setf (ctl-data (ctl-of handle)) (list :dots (nreverse dots)))
    (page-dots handle)
    handle))

(defhandler *set-value-handlers* :page (h v)
  (setf (ctl-value (ctl-of h)) v)
  (page-dots h))

;;; ---- gestures --------------------------------------------------------------------------------------------------------
;;;
;;; A view's touches come to Lisp (a touch listener's calls, queued); a gesture is read from them as they arrive.  The
;;; listener answers at once, so it cannot wait for Lisp to decide: it takes the touches (true) on a view that takes
;;; none of its own (a label, a panel), and lets them through (false) on one that does (a button, a list).

(defvar *gestures* (make-hash-table) "A handle -> its gestures: a plist of :swipe :pan :edge :down ...")

(defun gesture-touch (h ev)
  (destructuring-bind (tag action x y rx ry) ev
    (declare (ignore tag x y))
    (let ((g (gethash h *gestures*)))
      (case action
        (0 (setf (getf g :down) (list rx ry)))
        ((1 3) (let ((down (getf g :down)))
                 (when down
                   (let* ((dx (/ (- rx (first down)) *density*)) (dy (/ (- ry (second down)) *density*)))
                     (when (getf g :pan) (ui-event (list :pan h (round dx))))
                     (when (and (getf g :edge) (< (/ (first down) *density*) 24) (> dx 50))
                       (ui-event (list :edge h)))
                     (dolist (dir (getf g :swipes))
                       (when (case dir
                               (0 (and (< dx -50) (> (abs dx) (abs dy))))
                               (1 (and (> dx 50) (> (abs dx) (abs dy))))
                               (2 (and (< dy -50) (> (abs dy) (abs dx))))
                               (3 (and (> dy 50) (> (abs dy) (abs dx)))))
                         (ui-event (list :swipe h dir))))))
                 (setf (getf g :down) nil))))
      (setf (gethash h *gestures*) g))))

(defun gesture-on (h key value)
  (let ((new (not (gethash h *gestures*))) (g (gethash h *gestures*)))
    (if (eq key :swipes) (pushnew value (getf g :swipes)) (setf (getf g key) value))
    (setf (gethash h *gestures*) g)
    (when new
      (let ((ctl (ctl-of h)))
        (jcall (ctl-view ctl) "setOnTouchListener" "(Landroid/view/View$OnTouchListener;)V"
               (listener "android.view.View$OnTouchListener"
                         (lambda (m args)
                           (declare (ignore m))
                           (let ((ev (second args))) (when (consp ev) (gesture-touch h ev))))
                         (member (ctl-kind ctl) '(:label :panel :image :shape :view :stack))))))
    0))

(defun long-press-on (h fn)
  (let ((v (ctl-view (ctl-of h))))
    (jcall v "setOnLongClickListener" "(Landroid/view/View$OnLongClickListener;)V"
           (listener "android.view.View$OnLongClickListener"
                     (lambda (m args) (declare (ignore m args)) (funcall fn)) t))
    0))

(defun popup-menu (view choices fn)
  (let* ((pm (jnew "android.widget.PopupMenu" "(Landroid/content/Context;Landroid/view/View;)V" *ctx* view))
         (menu (jcall pm "getMenu" "()Landroid/view/Menu;")))
    (loop for c in choices for i from 0
          do (jcall menu "add" "(IIILjava/lang/CharSequence;)Landroid/view/MenuItem;" 0 i i c))
    (jcall pm "setOnMenuItemClickListener" "(Landroid/widget/PopupMenu$OnMenuItemClickListener;)V"
           (listener "android.widget.PopupMenu$OnMenuItemClickListener"
                     (lambda (m args) (declare (ignore m)) (funcall fn (jcall (first args) "getItemId" "()I")))
                     t))
    (jcall pm "show" "()V")
    (jfree pm menu)))

;;; ---- animation -------------------------------------------------------------------------------------------------------

(defun runnable (fn)
  (listener "java.lang.Runnable" (lambda (m args) (declare (ignore m args)) (funcall fn))))

(defun animate-to (h x y w hh ms)
  "The view's frame to X Y W HH: its size at once, its place by a translation that runs back to 0 over MS."
  (let* ((ctl (ctl-of h)) (v (ctl-view ctl)) (old (or (ctl-frame ctl) (list x y w hh))))
    (set-frame h x y w hh)
    (jcall v "setTranslationX" "(F)V" (float (px (- (first old) x))))
    (jcall v "setTranslationY" "(F)V" (float (px (- (second old) y))))
    (let ((a (jcall v "animate" "()Landroid/view/ViewPropertyAnimator;")))
      (jcall a "translationX" "(F)Landroid/view/ViewPropertyAnimator;" 0.0)
      (jcall a "translationY" "(F)Landroid/view/ViewPropertyAnimator;" 0.0)
      (jcall a "setDuration" "(J)Landroid/view/ViewPropertyAnimator;" ms)
      (jcall a "start" "()V")
      (jfree a))
    0))

(defun fade-to (h percent ms)
  (let ((a (jcall (ctl-view (ctl-of h)) "animate" "()Landroid/view/ViewPropertyAnimator;")))
    (jcall a "alpha" "(F)Landroid/view/ViewPropertyAnimator;" (/ percent 100.0))
    (jcall a "setDuration" "(J)Landroid/view/ViewPropertyAnimator;" ms)
    (jcall a "withEndAction" "(Ljava/lang/Runnable;)Landroid/view/ViewPropertyAnimator;"
           (runnable (lambda () (ui-event (list :fade h)))))
    (jcall a "start" "()V")
    (jfree a)
    0))

(defun gravity-drop (h)
  (let* ((v (ctl-view (ctl-of h)))
         (parent (jcall v "getParent" "()Landroid/view/ViewParent;"))
         (bottom (- (jcall parent "getHeight" "()I") (jcall v "getBottom" "()I")))
         (a (jcall v "animate" "()Landroid/view/ViewPropertyAnimator;")))
    (jcall a "translationY" "(F)Landroid/view/ViewPropertyAnimator;" (float (max 0 bottom)))
    (jcall a "setInterpolator" "(Landroid/animation/TimeInterpolator;)Landroid/view/ViewPropertyAnimator;"
           (jnew "android.view.animation.BounceInterpolator" "()V"))
    (jcall a "setDuration" "(J)Landroid/view/ViewPropertyAnimator;" 900)
    (jcall a "start" "()V")
    (jfree a parent)
    0))

;;; ---- shapes, images, labels ------------------------------------------------------------------------------------------

(defun shape-drawable (oval rgb radius)
  (let ((g (jnew "android.graphics.drawable.GradientDrawable" "()V")))
    (jcall g "setColor" "(I)V" (argb rgb))
    (if oval (jcall g "setShape" "(I)V" 1) (jcall g "setCornerRadius" "(F)V" (float (px radius))))
    g))

(defun shape-new (oval x y w h rgb)
  (let ((v (view-new "android.view.View")))
    (jcall v "setBackground" "(Landroid/graphics/drawable/Drawable;)V" (shape-drawable oval rgb (/ (min w h) 5)))
    (add-view :shape v x y w h)))

(defun file-image-new (oval rgb size x y)
  "A shape drawn into a bitmap, written as a PNG in the app's cache, and shown from that file (BitmapFactory)."
  (let* ((n (px size))
         (bm (jcall "android.graphics.Bitmap" "createBitmap" "(IILandroid/graphics/Bitmap$Config;)Landroid/graphics/Bitmap;"
                    n n (jget "android.graphics.Bitmap$Config" "ARGB_8888" "Landroid/graphics/Bitmap$Config;")))
         (canvas (jnew "android.graphics.Canvas" "(Landroid/graphics/Bitmap;)V" bm))
         (d (shape-drawable oval rgb (/ size 5)))
         (dir (jcall +activity+ "getCacheDir" "()Ljava/io/File;"))
         (path (format nil "~A/shape-~D.png" (jcall dir "getPath" "()Ljava/lang/String;") *next-handle*)))
    (jcall d "setBounds" "(IIII)V" 0 0 n n)
    (jcall d "draw" "(Landroid/graphics/Canvas;)V" canvas)
    (let ((out (jnew "java.io.FileOutputStream" "(Ljava/lang/String;)V" path)))
      (jcall bm "compress" "(Landroid/graphics/Bitmap$CompressFormat;ILjava/io/OutputStream;)Z"
             (jget "android.graphics.Bitmap$CompressFormat" "PNG" "Landroid/graphics/Bitmap$CompressFormat;") 100 out)
      (jcall out "close" "()V")
      (jfree out))
    (let ((iv (view-new "android.widget.ImageView"))
          (loaded (jcall "android.graphics.BitmapFactory" "decodeFile" "(Ljava/lang/String;)Landroid/graphics/Bitmap;" path)))
      (jcall iv "setImageBitmap" "(Landroid/graphics/Bitmap;)V" loaded)
      (jfree bm canvas d dir loaded)
      (add-view :image iv x y size size))))

(defun drawn-image-new (oval rgb size x y)
  (let* ((n (px size))
         (bm (jcall "android.graphics.Bitmap" "createBitmap" "(IILandroid/graphics/Bitmap$Config;)Landroid/graphics/Bitmap;"
                    n n (jget "android.graphics.Bitmap$Config" "ARGB_8888" "Landroid/graphics/Bitmap$Config;")))
         (canvas (jnew "android.graphics.Canvas" "(Landroid/graphics/Bitmap;)V" bm))
         (d (shape-drawable oval rgb (/ size 5)))
         (iv (view-new "android.widget.ImageView")))
    (jcall d "setBounds" "(IIII)V" 0 0 n n)
    (jcall d "draw" "(Landroid/graphics/Canvas;)V" canvas)
    (jcall iv "setImageBitmap" "(Landroid/graphics/Bitmap;)V" bm)
    (jfree bm canvas d)
    (add-view :image iv x y size size)))

(defun unavailable-new (text x y w h)
  (let ((col (view-new "android.widget.LinearLayout"))
        (icon (view-new "android.widget.TextView"))
        (label (view-new "android.widget.TextView")))
    (jcall col "setOrientation" "(I)V" 1)
    (jcall col "setGravity" "(I)V" 17)
    (set-text icon (string (code-char #x2205)))
    (text-size icon 44)
    (set-text-color icon (ink2))
    (set-text label text)
    (text-size label 17)
    (set-text-color label (ink2))
    (jcall label "setGravity" "(I)V" 17)
    (jcall col "addView" "(Landroid/view/View;)V" icon)
    (jcall col "addView" "(Landroid/view/View;)V" label)
    (add-view :unavailable col x y w h)))

(defun attributed-label-new (text x y w h)
  (let ((v (view-new "android.widget.TextView"))
        (sp (jnew "android.text.SpannableString" "(Ljava/lang/CharSequence;)V" text))
        (n (length text)))
    (jcall sp "setSpan" "(Ljava/lang/Object;III)V" (jnew "android.text.style.UnderlineSpan" "()V") 0 n 0)
    (jcall sp "setSpan" "(Ljava/lang/Object;III)V" (jnew "android.text.style.ForegroundColorSpan" "(I)V" (argb (accent))) 0 n 0)
    (jcall v "setText" "(Ljava/lang/CharSequence;)V" sp)
    (text-size v 17)
    (jfree sp)
    (add-view :label v x y w h)))

(defun dynamic-label-new (text x y w h)
  (let ((v (view-new "android.widget.TextView")))
    (set-text v text)
    (set-text-color v (ink))
    (jcall v "setTextSize" "(IF)V" 2 17.0)                ; sp: follows the phone's font size
    (add-view :label v x y w h)))

;;; ---- containers: sheets, navigation, tabs, pages ---------------------------------------------------------------------

(defun frame-view () (view-new "android.widget.FrameLayout"))

(defun content-ctl (kind &key data)
  "A container not yet on the screen (a sheet's content, a tab's, a page's)."
  (let ((v (frame-view)))
    (jcall v "setBackgroundColor" "(I)V" (argb (if *dark* #x1C1C1E #xFFFFFF)))
    (new-handle (make-ctl :kind kind :view v :data data :frame (list 0 0 0 0)))))

(defun modal-new () (content-ctl :modal))

(defun dialog-for (h large)
  "A Dialog holding the view of H at the bottom of the screen, MEDIUM or LARGE high: a sheet."
  (let* ((ctl (ctl-of h))
         (d (jnew "android.app.Dialog" "(Landroid/content/Context;)V" *ctx*))
         (win (jcall d "getWindow" "()Landroid/view/Window;")))
    (jcall d "requestWindowFeature" "(I)Z" 1)                ; FEATURE_NO_TITLE
    (detach (ctl-view ctl))
    (jcall d "setContentView" "(Landroid/view/View;)V" (ctl-view ctl))
    (jcall win "setLayout" "(II)V" -1 (round (* *screen-h* (if large 0.92 0.55))))
    (jcall win "setGravity" "(I)V" 80)                      ; BOTTOM
    (jcall win "setBackgroundDrawable" "(Landroid/graphics/drawable/Drawable;)V"
           (rounded (if *dark* #x1C1C1E #xFFFFFF) 12))
    (jcall d "setOnDismissListener" "(Landroid/content/DialogInterface$OnDismissListener;)V"
           (listener "android.content.DialogInterface$OnDismissListener"
                     (lambda (m args)
                       (declare (ignore m args))
                       (if (getf (ctl-data (ctl-of h)) :quiet)
                           (setf (getf (ctl-data (ctl-of h)) :quiet) nil)
                           (ui-event (list :dismiss h))))))
    (jcall d "show" "()V")
    (setf (getf (ctl-data ctl) :dialog) d)
    (jfree win)
    0))

(defun modal-dismiss (h)
  (let* ((ctl (ctl-of h)) (d (getf (ctl-data ctl) :dialog)))
    (when d
      (setf (getf (ctl-data ctl) :quiet) t)
      (jcall d "dismiss" "()V")
      (jfree d)
      (setf (getf (ctl-data ctl) :dialog) nil))
    0))

;; navigation: a bar (back, title, a right button) over a stack of views

(defun nav-bar-view (h)
  "The bar of the navigation H: back · title · right, in a row."
  (let ((row (view-new "android.widget.LinearLayout"))
        (back (jnew "android.widget.Button" "(Landroid/content/Context;Landroid/util/AttributeSet;I)V"
                    *ctx* nil (jget "android.R$attr" "borderlessButtonStyle" "I")))
        (title (view-new "android.widget.TextView"))
        (right (jnew "android.widget.Button" "(Landroid/content/Context;Landroid/util/AttributeSet;I)V"
                     *ctx* nil (jget "android.R$attr" "borderlessButtonStyle" "I"))))
    (jcall row "setGravity" "(I)V" 16)
    (jcall row "setBackgroundColor" "(I)V" (argb (if *dark* #x1C1C1E #xF9F9F9)))
    (dolist (b (list back right)) (compact b) (set-text-color b (accent)) (text-size b 17))
    (set-text back (format nil "~C Back" (code-char #x2039)))
    (text-size title 17)
    (set-text-color title (ink))
    (jcall title "setGravity" "(I)V" 17)
    (jcall title "setTypeface" "(Landroid/graphics/Typeface;I)V" nil 1)        ; BOLD
    (jcall row "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" back
           (jnew "android.widget.LinearLayout$LayoutParams" "(IIF)V" 0 -1 1.0))
    (jcall row "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" title
           (jnew "android.widget.LinearLayout$LayoutParams" "(IIF)V" 0 -2 2.0))
    (jcall row "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" right
           (jnew "android.widget.LinearLayout$LayoutParams" "(IIF)V" 0 -1 1.0))
    (on-click back (lambda () (nav-back h)))
    (on-click right (lambda () (ui-event (list :navtap h))))
    (list :back back :title title :right right)))

(defun nav-show (h)
  "The bar as the top item of H's stack says: its title, a back button when there is one under it, its right button."
  (let* ((d (ctl-data (ctl-of h))) (items (getf d :items)) (top (first items)))
    (set-text (getf d :title) (or (first top) ""))
    (jcall (getf d :back) "setVisibility" "(I)V" (if (rest items) 0 4))
    (let ((r (second top)))
      (jcall (getf d :right) "setVisibility" "(I)V" (if (and r (plusp (length r))) 0 4))
      (when r (set-text (getf d :right) r)))
    (let ((views (getf d :views)) (box (getf d :box)))
      (when box
        (jcall box "removeAllViews" "()V")
        (when (first views)
          (detach (first views))
          (jcall box "addView" "(Landroid/view/View;)V" (first views)))))))

(defun nav-back (h)
  (let ((d (ctl-data (ctl-of h))))
    (when (rest (getf d :items))
      (pop (getf d :items))
      (when (getf d :views) (pop (getf d :views)))
      (setf (ctl-data (ctl-of h)) d)
      (nav-show h)
      (ui-event (list :pop h)))))

(defun nav-bar-new (x y w h)
  (let* ((handle (new-handle (make-ctl :kind :navbar :frame (list x y w h))))
         (parts (nav-bar-view handle)))
    (setf (ctl-view (ctl-of handle)) (jcall (getf parts :back) "getParent" "()Landroid/view/ViewParent;"))
    (place (ctl-view (ctl-of handle)) x y w (if (plusp h) h 44))
    (setf (ctl-data (ctl-of handle)) (append parts (list :items '())))
    (nav-show handle)
    handle))

(defun nav-push (bar title right)
  (let ((d (ctl-data (ctl-of bar))))
    (push (list title right) (getf d :items))
    (setf (ctl-data (ctl-of bar)) d)
    (nav-show bar)
    0))

(defun nav-pop (bar)
  (let ((d (ctl-data (ctl-of bar))))
    (when (rest (getf d :items))
      (pop (getf d :items))
      (when (getf d :views) (pop (getf d :views)))
      (setf (ctl-data (ctl-of bar)) d)
      (nav-show bar))
    0))

(defun nav-controller-new ()
  "A column: the bar, and under it the top view of the stack.  UI-NAV-ROOT is the first view."
  (let* ((col (view-new "android.widget.LinearLayout"))
         (handle (new-handle (make-ctl :kind :navctl :view col :frame (list 0 0 0 0))))
         (parts (nav-bar-view handle))
         (box (frame-view))
         (root (content-ctl :view)))
    (jcall col "setOrientation" "(I)V" 1)
    (jcall col "setBackgroundColor" "(I)V" (argb (if *dark* #x1C1C1E #xFFFFFF)))
    (jcall col "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V"
           (jcall (getf parts :back) "getParent" "()Landroid/view/ViewParent;")
           (jnew "android.widget.LinearLayout$LayoutParams" "(II)V" -1 (px 48)))
    (jcall col "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" box
           (jnew "android.widget.LinearLayout$LayoutParams" "(IIF)V" -1 0 1.0))
    (setf (ctl-data (ctl-of handle))
          (append parts (list :items (list (list "" nil)) :views (list (ctl-view (ctl-of root))) :box box :root root)))
    (nav-show handle)
    handle))

(defun nav-push-view (nav title)
  (let ((page (content-ctl :view)) (d (ctl-data (ctl-of nav))))
    (push (list title nil) (getf d :items))
    (push (ctl-view (ctl-of page)) (getf d :views))
    (setf (ctl-data (ctl-of nav)) d)
    (nav-show nav)
    page))

;; tabs: a column of the tab's view over a tab bar

(defun tab-controller-new (titles)
  (let* ((col (view-new "android.widget.LinearLayout"))
         (handle (new-handle (make-ctl :kind :tabctl :view col :frame (list 0 0 0 0))))
         (box (frame-view))
         (pages (loop repeat (max 1 (length titles)) collect (content-ctl :view)))
         (bar (choice-row :tabs titles 0 0 0 0 :style :tabs)))
    (jcall col "setOrientation" "(I)V" 1)
    (jcall col "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" box
           (jnew "android.widget.LinearLayout$LayoutParams" "(IIF)V" -1 0 1.0))
    (let ((bv (ctl-view (ctl-of bar))))
      (detach bv)
      (jcall col "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" bv
             (jnew "android.widget.LinearLayout$LayoutParams" "(II)V" -1 (px 52))))
    (setf (ctl-data (ctl-of handle)) (list :box box :pages pages :bar bar))
    (tab-show handle 0)
    (setf (gethash bar *tab-owner*) handle)
    handle))

(defun tab-show (h index)
  (let* ((d (ctl-data (ctl-of h))) (page (nth index (getf d :pages))))
    (when page
      (jcall (getf d :box) "removeAllViews" "()V")
      (detach (ctl-view (ctl-of page)))
      (jcall (getf d :box) "addView" "(Landroid/view/View;)V" (ctl-view (ctl-of page))))))

;; pages: a HorizontalScrollView of page-wide frames, snapped to a page when a drag ends

(defun pager-new (kind pages x y w h)
  (let* ((sv (view-new "android.widget.HorizontalScrollView"))
         (row (view-new "android.widget.LinearLayout"))
         (handle (add-view kind sv x y w h :value 0))
         (width (if (plusp w) w (pt *screen-w*)))
         (frames (loop repeat pages
                       collect (let ((f (frame-view)))
                                 (jcall f "setBackgroundColor" "(I)V" 0)
                                 (jcall row "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" f
                                        (jnew "android.widget.LinearLayout$LayoutParams" "(II)V" (px width) -1))
                                 f))))
    (jcall sv "setHorizontalScrollBarEnabled" "(Z)V" nil)
    (jcall sv "addView" "(Landroid/view/View;)V" row)
    (setf (ctl-data (ctl-of handle)) (list :frames frames :width width :row row))
    (jcall sv "setOnTouchListener" "(Landroid/view/View$OnTouchListener;)V"
           (listener "android.view.View$OnTouchListener"
                     (lambda (m args)
                       (declare (ignore m))
                       (let ((ev (second args)))
                         (when (and (consp ev) (member (second ev) '(1 3)))
                           (pager-snap handle))))
                     nil))
    handle))

(defun pager-snap (h)
  (let* ((ctl (ctl-of h)) (sv (ctl-view ctl)) (d (ctl-data ctl))
         (wpx (px (getf d :width)))
         (n (length (getf d :frames)))
         (page (max 0 (min (1- n) (round (jcall sv "getScrollX" "()I") wpx)))))
    (jcall sv "smoothScrollTo" "(II)V" (* page wpx) 0)
    (unless (eql page (ctl-value ctl))
      (setf (ctl-value ctl) page)
      (ui-event (list :page h page)))))

(defhandler *add-handlers* :paging (parent child)
  ;; a child at its own x: it goes in the page under that x, at x within the page
  (let* ((p (ctl-of parent)) (c (ctl-of child)) (d (ctl-data p))
         (fr (or (ctl-frame c) '(0 0 0 0)))
         (page (max 0 (min (1- (length (getf d :frames))) (floor (first fr) (getf d :width))))))
    (detach (ctl-view c))
    (place (ctl-view c) (- (first fr) (* page (getf d :width))) (second fr) (third fr) (fourth fr)
           (nth page (getf d :frames)))
    (setf (ctl-parent c) parent)))

(defun page-controller-new (count)
  "Pages that fill a sheet, each a view from UI-PAGE-CONTENT."
  (let* ((handle (pager-new :pagectl count 0 0 0 0))
         (d (ctl-data (ctl-of handle)))
         (contents (loop for f in (getf d :frames)
                         collect (new-handle (make-ctl :kind :view :view f :frame (list 0 0 0 0))))))
    (detach (ctl-view (ctl-of handle)))
    (setf (ctl-data (ctl-of handle)) (append d (list :contents contents)))
    handle))

;; zoom: a scroll view whose content a double tap zooms (1x / 2x): Android's framework has no pinch-zoom scroll view

(defun zoom-scroll-new (x y w h)
  (let* ((sv (view-new "android.widget.ScrollView"))
         (content (frame-view))
         (handle (add-view :zoom sv x y w h :value 100)))
    (jcall sv "addView" "(Landroid/view/View;)V" content)
    (let ((ch (new-handle (make-ctl :kind :view :view content :frame (list 0 0 w h)))))
      (setf (ctl-data (ctl-of handle)) (list :content ch :taps 0))
      (jcall content "setOnClickListener" "(Landroid/view/View$OnClickListener;)V"
             (listener "android.view.View$OnClickListener"
                       (lambda (m args)
                         (declare (ignore m args))
                         (let* ((ctl (ctl-of handle)) (now (get-internal-real-time))
                                (last (getf (ctl-data ctl) :taps)))
                           (setf (getf (ctl-data ctl) :taps) now)
                           (when (< (- now last) (* 0.35 internal-time-units-per-second))
                             (let ((z (if (= (ctl-value ctl) 100) 200 100)))
                               (setf (ctl-value ctl) z)
                               (jcall content "setPivotX" "(F)V" 0.0)
                               (jcall content "setPivotY" "(F)V" 0.0)
                               (jcall content "setScaleX" "(F)V" (/ z 100.0))
                               (jcall content "setScaleY" "(F)V" (/ z 100.0))
                               (ui-event (list :zoom handle z)))))))))
    handle))

;;; ---- lists: refresh, actions, editing --------------------------------------------------------------------------------

(defun list-touch (h ev)
  (destructuring-bind (tag action x y rx ry) ev
    (declare (ignore tag x y rx))
    (let ((d (ctl-data (ctl-of h))))
      (case action
        (0 (setf (getf d :down) ry))
        ((1 3) (let ((down (getf d :down)) (lv (ctl-view (ctl-of h))))
                 (when (and down (getf d :refresh) (> (/ (- ry down) *density*) 80)
                            (zerop (jcall lv "getFirstVisiblePosition" "()I")))
                   (list-refreshing h t)
                   (ui-event (list :refresh h)))
                 (setf (getf d :down) nil))))
      (setf (ctl-data (ctl-of h)) d))))

(defun list-refreshing (h on)
  "The spinner over the list H's top: shown while a refresh runs (UI-SET-VALUE 0 ends it)."
  (let* ((ctl (ctl-of h)) (sp (getf (ctl-data ctl) :spinner)))
    (when (and on (not sp))
      (setf sp (view-new "android.widget.ProgressBar"))
      (let ((f (ctl-frame ctl)))
        (place sp (+ (first f) (/ (third f) 2) -16) (+ (second f) 8) 32 32))
      (setf (getf (ctl-data ctl) :spinner) sp))
    (when sp (jcall sp "setVisibility" "(I)V" (if on 0 8)))))

(defun refresh-on (h)
  (setf (getf (ctl-data (ctl-of h)) :refresh) t)
  (jcall (ctl-view (ctl-of h)) "setOnTouchListener" "(Landroid/view/View$OnTouchListener;)V"
         (listener "android.view.View$OnTouchListener"
                   (lambda (m args)
                     (declare (ignore m))
                     (when (consp (second args)) (list-touch h (second args))))
                   nil))
  0)

(defhandler *set-value-handlers* :list (h v)
  (when (eql v 0) (list-refreshing h nil)))

(defun list-actions (h titles)
  "A long press on a row offers TITLES; one picked is (:rowaction list (action row))."
  (setf (getf (ctl-data (ctl-of h)) :actions) titles)
  (jcall (ctl-view (ctl-of h)) "setOnItemLongClickListener" "(Landroid/widget/AdapterView$OnItemLongClickListener;)V"
         (listener "android.widget.AdapterView$OnItemLongClickListener"
                   (lambda (m args)
                     (declare (ignore m))
                     (let ((row (third args)) (view (second args)))
                       (popup-menu view (getf (ctl-data (ctl-of h)) :actions)
                                   (lambda (i) (ui-event (list :rowaction h (list i row)))))))
                   t))
  0)

(defun list-editing (h on)
  "Editing: each row shows a delete mark, and a tap deletes the row ((:delete list row))."
  (let ((d (ctl-data (ctl-of h))))
    (setf (getf d :editing) (/= on 0))
    (setf (ctl-data (ctl-of h)) d)
    (list-show h)
    0))

(defun list-show (h)
  (let* ((ctl (ctl-of h)) (d (ctl-data ctl)) (edit (getf d :editing))
         (ad (string-adapter (mapcar (lambda (r) (if edit (format nil "~C  ~A" (code-char #x2296) (row-text r)) (row-text r)))
                                     (getf d :rows)))))
    (jcall (ctl-view ctl) "setAdapter" "(Landroid/widget/ListAdapter;)V" ad)
    (jfree ad)))

;;; ---- the rest --------------------------------------------------------------------------------------------------------

(defun start-intent (intent)
  (handler-case (jcall +activity+ "startActivity" "(Landroid/content/Intent;)V" intent)
    (jni-error (e) (format t "~&vessel-android: ~A~%" e))))

(defun share-present (text)
  (let ((handle (new-handle (make-ctl :kind :share)))
        (i (jnew "android.content.Intent" "(Ljava/lang/String;)V" "android.intent.action.SEND")))
    (jcall i "setType" "(Ljava/lang/String;)Landroid/content/Intent;" "text/plain")
    (jcall i "putExtra" "(Ljava/lang/String;Ljava/lang/String;)Landroid/content/Intent;" "android.intent.extra.TEXT" text)
    (start-intent (jcall "android.content.Intent" "createChooser"
                         "(Landroid/content/Intent;Ljava/lang/CharSequence;)Landroid/content/Intent;" i nil))
    (ui-event (list :share handle 1))
    handle))

(defun input-keys-on (field keys)
  "The field's keyboard is a row of KEYS along the screen's bottom, where the phone's own keyboard would be (that one
   does not come up for it), as iOS shows an input view."
  (let* ((v (ctl-view (ctl-of field)))
         (row (view-new "android.widget.LinearLayout"))
         (lp (jnew "android.widget.FrameLayout$LayoutParams" "(III)V" -1 (px 52) 80)))   ; BOTTOM
    (jcall v "setShowSoftInputOnFocus" "(Z)V" nil)
    (jcall row "setBackgroundColor" "(I)V" (argb (if *dark* #x2C2C2E #xD1D3D9)))
    (jcall row "setPadding" "(IIII)V" (px 4) (px 4) (px 4) (px 4))
    (dolist (k keys)
      (let ((b (view-new "android.widget.Button")) (key k)
            (blp (jnew "android.widget.LinearLayout$LayoutParams" "(IIF)V" 0 -1 1.0)))
        (compact b)
        (set-text b key)
        (text-size b 20)
        (jcall blp "setMargins" "(IIII)V" (px 3) 0 (px 3) 0)
        (jcall row "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" b blp)
        (jfree blp)
        (on-click b (lambda () (jcall v "append" "(Ljava/lang/CharSequence;)V" key)))))
    (jcall *root* "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" row lp)
    (jfree lp)
    (push (lambda () (detach row)) (gethash field *on-remove*))
    0))

(defhandler *add-handlers* (:modal :view :navctl) (parent child)
  (let ((c (ctl-of child)) (box (container-view (ctl-of parent))))
    (detach (ctl-view c))
    (apply #'place (ctl-view c) (append (or (ctl-frame c) '(0 0 0 0)) (list box)))
    (setf (ctl-parent c) parent)))

;;; ---- the calls -------------------------------------------------------------------------------------------------------

(defswift "ui_date_new" (secs x y) (date-new secs x y))
(defswift "ui_calendar_new" (secs x y w h) (calendar-new secs x y w h))
(defswift "ui_color_well_new" (rgb x y w h) (color-well-new rgb x y w h))
(defswift "ui_color_picker_show" () (color-picker-show))
(defswift "ui_font_picker_show" () (font-picker-show))
(defswift "ui_page_new" (pages current x y) (page-control-new pages current x y))
(defswift "ui_long_press_on" (h ms) (long-press-on h (lambda () (ui-event (list :longpress h)))))
(defswift "ui_tap_on" (h)
  (let ((v (ctl-view (ctl-of h)))) (on-click v (lambda () (ui-event (list :tap h))))) 0)
(defswift "ui_swipe_on" (h dir) (gesture-on h :swipes dir))
(defswift "ui_pan_on" (h) (gesture-on h :pan t))
(defswift "ui_edge_pan_on" (h) (gesture-on h :edge t))
(defswift "ui_context_menu_on" (h a n)
  (let ((choices (term-titles a n)) (v (ctl-view (ctl-of h))))
    (long-press-on h (lambda () (popup-menu v choices (lambda (i) (ui-event (list :context h i))))))))
(defswift "ui_edit_menu_on" (h a n)
  (let ((choices (term-titles a n)) (v (ctl-view (ctl-of h))))
    (long-press-on h (lambda () (popup-menu v choices (lambda (i) (ui-event (list :edit h i))))))))
(defswift "ui_animate_to" (h x y w hh ms) (animate-to h x y w hh ms))
(defswift "ui_fade_to" (h percent ms) (fade-to h percent ms))
(defswift "ui_gravity_drop" (h) (gravity-drop h))
(defswift "ui_set_accessibility" (h a n)
  (jcall (ctl-view (ctl-of h)) "setContentDescription" "(Ljava/lang/CharSequence;)V" (utf8-text a n)) 0)
(defswift "ui_announce" (a n) (jcall *root* "announceForAccessibility" "(Ljava/lang/CharSequence;)V" (utf8-text a n)) 0)
(defswift "ui_haptic" (strength)
  (jcall *root* "performHapticFeedback" "(I)Z" (case strength (0 1) (1 3) (t 0))) 0)   ; VIRTUAL_KEY, KEYBOARD_TAP, LONG_PRESS
(defswift "ui_parallax_on" (h amount) 0)
(defswift "ui_keyboard_avoid_on" (h) 0)                     ; the panel resizes above the keyboard (ADJUST_RESIZE)
(defswift "ui_keyboard_post" (height) 0)
(defswift "ui_input_keys_on" (field a n) (input-keys-on field (term-titles a n)))
(defswift "ui_shape_new" (kind x y w h rgb) (shape-new (zerop kind) x y w h rgb))
(defswift "ui_drawn_image_new" (kind rgb size x y) (drawn-image-new (zerop kind) rgb size x y))
(defswift "ui_file_image_new" (kind rgb size x y) (file-image-new (zerop kind) rgb size x y))
(defswift "ui_unavailable_new" (a n x y w h) (unavailable-new (utf8-text a n) x y w h))
(defswift "ui_attributed_label_new" (a n x y w h) (attributed-label-new (utf8-text a n) x y w h))
(defswift "ui_dynamic_label_new" (a n x y w h) (dynamic-label-new (utf8-text a n) x y w h))
(defswift "ui_gauge_new" (v x y w h) (progress-new v x y w h))
(defswift "ui_crown_new" (a n x y w h) (slider-new 50 x y w h))
(defswift "ui_modal_new" () (modal-new))
(defswift "ui_modal_present" (h large) (dialog-for h (/= large 0)))
(defswift "ui_modal_dismiss" (h) (modal-dismiss h))
(defswift "ui_popover_present" (h source) (dialog-for h nil))
(defswift "ui_split_present" (primary secondary) (dialog-for primary t))
(defswift "ui_nav_bar_new" (x y w h) (nav-bar-new x y w h))
(defswift "ui_nav_push" (bar ta tn ra rn) (nav-push bar (utf8-text ta tn) (utf8-text ra rn)))
(defswift "ui_nav_pop" (bar) (nav-pop bar))
(defswift "ui_nav_controller_new" () (nav-controller-new))
(defswift "ui_nav_root" (nav) (getf (ctl-data (ctl-of nav)) :root))
(defswift "ui_nav_push_view" (nav a n) (nav-push-view nav (utf8-text a n)))
(defswift "ui_tab_controller_new" (a n) (tab-controller-new (term-titles a n)))
(defswift "ui_tab_content" (tabs index) (nth index (getf (ctl-data (ctl-of tabs)) :pages)))
(defswift "ui_page_controller_new" (count) (page-controller-new count))
(defswift "ui_page_content" (pager index) (nth index (getf (ctl-data (ctl-of pager)) :contents)))
(defswift "ui_paging_new" (pages x y w h) (pager-new :paging pages x y w h))
(defswift "ui_zoom_scroll_new" (x y w h) (zoom-scroll-new x y w h))
(defswift "ui_zoom_content" (scroll) (getf (ctl-data (ctl-of scroll)) :content))
(defswift "ui_refresh_on" (h) (refresh-on h))
(defswift "ui_send_refresh" (h) (list-refreshing h t) (ui-event (list :refresh h)) 0)
(defswift "ui_list_actions" (h a n) (list-actions h (term-titles a n)))
(defswift "ui_list_editing" (h on) (list-editing h on))
(defswift "ui_share_present" (a n) (share-present (utf8-text a n)))
(defswift "ui_document_picker_show" ()
  (let ((i (jnew "android.content.Intent" "(Ljava/lang/String;)V" "android.intent.action.OPEN_DOCUMENT")))
    (jcall i "addCategory" "(Ljava/lang/String;)Landroid/content/Intent;" "android.intent.category.OPENABLE")
    (jcall i "setType" "(Ljava/lang/String;)Landroid/content/Intent;" "text/*")
    (start-intent i) (jfree i) 0))
(defswift "ui_image_picker_show" ()
  (let ((i (jnew "android.content.Intent" "(Ljava/lang/String;)V" "android.provider.action.PICK_IMAGES")))
    (start-intent i) (jfree i) 0))
