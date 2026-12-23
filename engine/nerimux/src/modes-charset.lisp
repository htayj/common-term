(in-package #:nerimux/terminal/actions)

(defun screen-invoked-charset (screen g)
  "Return the charset currently designated to G (:g0 or :g1) on SCREEN."
  (%charset-slot-ref screen g))

(defun designate-charset (screen g charset)
  "Designate G (:g0 or :g1) of SCREEN to CHARSET, the effect of ESC ( X (G0)
   or ESC ) X (G1).  Updates the effective charset ONLY when G is the currently
   invoked set, so ESC ) 0 designates G1 without activating line-drawing until a
   SO (0x0E) locking shift selects G1."
  (%charset-slot-set screen g charset)
  (when (eq (screen-active-g screen) g)
    (setf (screen-charset screen) charset)))

(defun invoke-charset (screen g)
  "Invoke G (:g0 or :g1) as the active charset: SO (0x0E) invokes G1, SI (0x0F)
   invokes G0.  Sets the effective charset to G's current designation."
  (setf (screen-active-g screen) g
        (screen-charset screen) (screen-invoked-charset screen g)))

(defun %find-charset (screen designator size)
  "The character set of SIZE characters DESIGNATOR names, or NIL to keep the present
   one.  A downloaded set comes before a built-in one of the same name."
  (cond ((gethash (soft-font-key designator size) (screen-soft-charsets screen)))
        ((= size 96) nil)
        ((string= designator "0") :dec-graphics)
        ((string= designator "A") :british)
        ((national-charset designator)
         (when (screen-national-charsets screen) (national-charset designator)))
        (t :ascii)))

(defun select-charset (screen g designator size)
  "SCS: designate the set of SIZE (94 or 96) characters named DESIGNATOR, its
   intermediate and final characters, as G."
  (let ((charset (%find-charset screen designator size)))
    (when charset
      (designate-charset screen g charset))))

(defun download-soft-charset (screen string)
  "DECDLD: load the soft character set STRING describes, if it is well formed."
  (let ((font (parse-soft-font string)))
    (when font
      (load-soft-font font (screen-soft-charsets screen)))))
