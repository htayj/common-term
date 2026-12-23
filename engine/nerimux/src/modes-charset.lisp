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

(defun %selectable-national-charset (screen designator)
  (let ((charset (when (screen-national-charsets screen)
                   (national-charset designator (screen-operating-level screen)))))
    (if (and (eq charset :norwegian-danish)
             (eq (profile-norwegian-danish-set (screen-profile screen)) :vt320))
        :norwegian-danish-vt320
        charset)))

(defun %find-charset (screen designator size)
  "The character set of SIZE characters DESIGNATOR names, ASCII for one that is not
   available, or NIL for an unknown 96-character set.  A downloaded set comes before a
   built-in one of the same name."
  (cond ((gethash (soft-font-key designator size) (screen-soft-charsets screen)))
        ((= size 96) nil)
        ((string= designator "0") :dec-graphics)
        ((string= designator "A") :british)
        ((%selectable-national-charset screen designator))
        (t :ascii)))

(defun select-charset (screen g designator size)
  "SCS: designate the set of SIZE (94 or 96) characters named DESIGNATOR, its
   intermediate and final characters, as G."
  (let ((charset (%find-charset screen designator size)))
    (when charset
      (designate-charset screen g charset))))

(defun reset-charsets (screen)
  "Return the designated and invoked character sets to their power-on state."
  (setf (screen-charset screen) :ascii
        (screen-g0-charset screen) :ascii
        (screen-g1-charset screen) :ascii
        (screen-g2-charset screen) :ascii
        (screen-g3-charset screen) :ascii
        (screen-single-shift screen) nil
        (screen-active-g screen) :g0))

(defun change-national-charsets (screen on-p)
  "DECNRCM."
  (unless (eq on-p (screen-national-charsets screen))
    (setf (screen-national-charsets screen) on-p)
    (when (profile-national-mode-resets-charsets (screen-profile screen))
      (reset-charsets screen))))

(defun download-soft-charset (screen string)
  "DECDLD: load the soft character set STRING describes, if it is well formed."
  (let ((font (parse-soft-font string)))
    (when font
      (load-soft-font font (screen-soft-charsets screen)))))
