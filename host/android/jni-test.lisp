;;;; jni-test.lisp -- the JNI bridge, by hand: a panel window over the desk with a few Android views.
;;;; build-apk.sh IMAGE OUT.apk host/android/jni-test.lisp, with MODUS_ANDROID_ASSETS holding android-jni.lisp

(load "android-jni.lisp")
(in-package #:modus-jni)

(defun say (fmt &rest args) (apply #'format t fmt args) (terpri) (finish-output))

(handler-case
    (let* ((ctx (jnew "android.view.ContextThemeWrapper" "(Landroid/content/Context;I)V" +activity+
                      (jget "android.R$style" "Theme_DeviceDefault_DayNight" "I")))
           (dm (jcall (jcall ctx "getResources" "()Landroid/content/res/Resources;")
                      "getDisplayMetrics" "()Landroid/util/DisplayMetrics;"))
           (density (jget dm "density" "F"))
           (root (jnew "android.widget.FrameLayout" "(Landroid/content/Context;)V" ctx))
           (col (jnew "android.widget.LinearLayout" "(Landroid/content/Context;)V" ctx))
           (label (jnew "android.widget.TextView" "(Landroid/content/Context;)V" ctx))
           (button (jnew "android.widget.Button" "(Landroid/content/Context;)V" ctx))
           (sw (jnew "android.widget.Switch" "(Landroid/content/Context;)V" ctx))
           (field (jnew "android.widget.EditText" "(Landroid/content/Context;)V" ctx)))
      (say "density ~A, root ~A" density root)
      (handler-case (jcall ctx "noSuchMethod" "()V")
        (jni-error (e) (say "expected: ~A" e)))
      (jcall col "setOrientation" "(I)V" 1)
      (jcall col "setBackgroundColor" "(I)V" (jcall "android.graphics.Color" "argb" "(IIII)I" 230 32 34 40))
      (jcall col "setPadding" "(IIII)V" 40 40 40 40)
      (jcall label "setText" "(Ljava/lang/CharSequence;)V" "Hello from modus — ünïcødé ✓ 🙂")
      (jcall label "setTextColor" "(I)V" -1)
      (jcall label "setTextSize" "(F)V" 20.0)
      (jcall button "setText" "(Ljava/lang/CharSequence;)V" "Press me")
      (jcall sw "setText" "(Ljava/lang/CharSequence;)V" "A switch")
      (jcall sw "setTextColor" "(I)V" -1)
      (jcall field "setHint" "(Ljava/lang/CharSequence;)V" "Type here")
      (jcall field "setTextColor" "(I)V" -1)
      (dolist (v (list label button sw field))
        (jcall col "addView" "(Landroid/view/View;)V" v))
      (let ((lp (jnew "android.widget.FrameLayout$LayoutParams" "(III)V" -1 -2 80)))   ; MATCH, WRAP, BOTTOM
        (jcall root "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" col lp))
      (jcall button "setOnClickListener" "(Landroid/view/View$OnClickListener;)V"
             (jproxy "android.view.View$OnClickListener" 1))
      (jcall sw "setOnCheckedChangeListener" "(Landroid/widget/CompoundButton$OnCheckedChangeListener;)V"
             (jproxy "android.widget.CompoundButton$OnCheckedChangeListener" 2))
      (jcall root "setOnTouchListener" "(Landroid/view/View$OnTouchListener;)V" (jproxy "android.view.View$OnTouchListener" -1))
      ;; the panel: a window of its own over the activity's (whose surface the desk draws), full-screen, see-through
      (let* ((wm (jcall +activity+ "getWindowManager" "()Landroid/view/WindowManager;"))
             (decor (jcall (jcall +activity+ "getWindow" "()Landroid/view/Window;") "getDecorView" "()Landroid/view/View;"))
             (lp (jnew "android.view.WindowManager$LayoutParams" "()V")))
        (jset lp "type" "I" 1000)                               ; TYPE_APPLICATION_PANEL
        (jset lp "token" "Landroid/os/IBinder;" (jcall decor "getWindowToken" "()Landroid/os/IBinder;"))
        (jset lp "format" "I" -3)                               ; TRANSLUCENT
        (jset lp "width" "I" -1) (jset lp "height" "I" -1)
        (jcall wm "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" root lp))
      (say "panel up")
      (ui-send 1002 0 (logior 720 (ash 1280 16)) #x203040)
      (ui-send 1003 0 0 0)
      (loop
        (ui-send 1004 0 0 0)
        (let ((e (ui-reply)))
          (cond ((zerop e) (sleep 0.02))
                ((= (ash e -40) 5)
                 (loop for c = (jpoll) while c
                       do (say "callback ~S" c)
                          (when (= (first c) 1)
                            (jcall label "setText" "(Ljava/lang/CharSequence;)V"
                                   (format nil "pressed; field says ~S"
                                           (jstring-of (jcall field "getText" "()Landroid/text/Editable;")))))
                          (apply #'jfree (remove-if-not #'jref-p (third c)))))
                (t (let ((x (ldb (byte 20 0) e)) (y (ldb (byte 20 20) e)))
                     (ui-send 1002 (logior (max 0 (- x 6)) (ash (max 0 (- y 6)) 16)) (logior 12 (ash 12 16)) #xffa040)
                     (ui-send 1003 0 0 0)))))))
  (error (e) (say "jni-test: ~A" e)))
