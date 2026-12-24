;;;; Fonts read by FreeType: outline fonts, drawn antialiased at any size, and the
;;;; bitmap formats the native reader does not know, such as PCF.

(in-package #:lispterm.display)

(cffi:define-foreign-library freetype (:unix "libfreetype.so.6"))

(defvar *freetype-library-loaded-p* nil)
(defvar *freetype* nil "The FT_Library of this process.")

(defstruct (freetype-font (:include font))
  face
  size)

(cffi:defcfun ("FT_Init_FreeType" %ft-init) :int (library :pointer))
(cffi:defcfun ("FT_New_Face" %ft-new-face) :int
  (library :pointer) (path :string) (index :long) (face :pointer))
(cffi:defcfun ("FT_Set_Pixel_Sizes" %ft-set-pixel-sizes) :int
  (face :pointer) (width :unsigned-int) (height :unsigned-int))
(cffi:defcfun ("FT_Select_Size" %ft-select-size) :int (face :pointer) (strike :int))
(cffi:defcfun ("FT_Get_Char_Index" %ft-char-index) :unsigned-int
  (face :pointer) (code :unsigned-long))
(cffi:defcfun ("FT_Load_Glyph" %ft-load-glyph) :int
  (face :pointer) (glyph :unsigned-int) (flags :int32))

(defconstant +ft-load-render+ 4)
(defconstant +ft-load-target-light+ (ash 1 16))
(defconstant +ft-face-scalable+ 1)

;;; Offsets in FT_FaceRec, FT_SizeRec, FT_GlyphSlotRec and FT_Bitmap_Size of the
;;; x86-64 ABI, which FreeType 2 keeps fixed.
(defun face-flags (face) (cffi:mem-ref face :long 16))
(defun face-strike-count (face) (cffi:mem-ref face :int 56))
(defun face-strike-height (face strike)
  "The pixel height of bitmap strike STRIKE, in 26.6 fixed point."
  (cffi:mem-ref (cffi:mem-ref face :pointer 64) :long (+ 24 (* 32 strike))))
(defun face-slot (face) (cffi:mem-ref face :pointer 152))
(defun face-metric (face offset)
  "A 26.6 fixed point measure of the size selected in FACE."
  (cffi:mem-ref (cffi:mem-ref face :pointer 160) :long offset))
(defun face-ascender (face) (face-metric face 48))
(defun face-descender (face) (face-metric face 56))
(defun face-line-height (face) (face-metric face 64))
(defun face-max-advance (face) (face-metric face 72))
(defun slot-advance (slot) (cffi:mem-ref slot :long 128))
(defun slot-rows (slot) (cffi:mem-ref slot :unsigned-int 152))
(defun slot-width (slot) (cffi:mem-ref slot :unsigned-int 156))
(defun slot-pitch (slot) (cffi:mem-ref slot :int 160))
(defun slot-buffer (slot) (cffi:mem-ref slot :pointer 168))
(defun slot-pixel-mode (slot) (cffi:mem-ref slot :unsigned-char 178))
(defun slot-left (slot) (cffi:mem-ref slot :int 192))
(defun slot-top (slot) (cffi:mem-ref slot :int 196))

(defun pixels (fixed) (round fixed 64))

(defun ensure-freetype ()
  (unless *freetype-library-loaded-p*
    (let ((path (or (let ((public (uiop:getenv "COMTERM_FREETYPE_LIBRARY")))
                      (and public (plusp (length public)) public))
                    (uiop:getenv "LISPTERM_FREETYPE_LIBRARY"))))
      (if (and path (plusp (length path)))
          (cffi:load-foreign-library path)
          (cffi:use-foreign-library freetype)))
    (setf *freetype-library-loaded-p* t))
  (or *freetype*
      (cffi:with-foreign-object (library :pointer)
        (unless (zerop (%ft-init library)) (error "FreeType would not start"))
        (setf *freetype* (cffi:mem-ref library :pointer)))))

(defun nearest-strike (face size)
  (loop with best = 0
        for strike from 1 below (face-strike-count face)
        when (< (abs (- (face-strike-height face strike) (* 64 size)))
                (abs (- (face-strike-height face best) (* 64 size))))
          do (setf best strike)
        finally (return best)))

(defun select-face-size (face size path)
  (unless (zerop (cond ((logtest +ft-face-scalable+ (face-flags face))
                        (%ft-set-pixel-sizes face 0 size))
                       ((plusp (face-strike-count face))
                        (%ft-select-size face (nearest-strike face size)))
                       (t 1)))
    (error "Font ~A has no size near ~D pixels" path size)))

(defun load-face-glyph (face code)
  "Draw the glyph of character CODE into the slot of FACE, and return whether it could be."
  (zerop (%ft-load-glyph face (%ft-char-index face code)
                         (logior +ft-load-render+ +ft-load-target-light+))))

(defun face-cell-width (face)
  "The advance of a digit, which every monospaced font has at its one width. The
widest advance is that of the double-width characters when the font has them."
  (max 1 (pixels (if (and (plusp (%ft-char-index face (char-code #\0)))
                          (load-face-glyph face (char-code #\0)))
                     (slot-advance (face-slot face))
                     (face-max-advance face)))))

(defun read-freetype-font (path size)
  "The font in the file PATH, drawn SIZE pixels high or at its bitmap size nearest that."
  (let ((name (uiop:native-namestring path)))
    (cffi:with-foreign-object (pointer :pointer)
      (unless (zerop (%ft-new-face (ensure-freetype) name 0 pointer))
        (error "~A is not a font FreeType can read" name))
      (let ((face (cffi:mem-ref pointer :pointer)))
        (select-face-size face size name)
        (let* ((ascender (pixels (face-ascender face)))
               (descender (- (pixels (face-descender face))))
               (height (max 1 (pixels (face-line-height face)) (+ ascender descender))))
          (make-freetype-font
           :face face :size size :path name
           :bytes (read-octets path)
           :width (face-cell-width face) :height height
           ;; Leading is shared between the top and the bottom of the cell.
           :ascent (+ ascender (floor (- height ascender descender) 2))))))))

(defun freetype-draws-p (font char)
  (plusp (%ft-char-index (freetype-font-face font) (char-code char))))

(defun freetype-glyph (font char &optional (span 1))
  "The coverage of CHAR in SPAN cells of FONT side by side: an octet for each pixel,
by rows."
  (let* ((width (* span (font-width font))) (height (font-height font))
         (out (make-array (* width height) :element-type '(unsigned-byte 8) :initial-element 0))
         (face (freetype-font-face font)))
    (when (load-face-glyph face (char-code char))
      (let* ((slot (face-slot face)) (buffer (slot-buffer slot)) (pitch (slot-pitch slot))
             (mode (slot-pixel-mode slot))
             (left (slot-left slot)) (top (- (font-ascent font) (slot-top slot))))
        (when (member mode '(1 2))
          (dotimes (y (slot-rows slot))
            (dotimes (x (slot-width slot))
              (let ((dx (+ left x)) (dy (+ top y)))
                (when (and (< -1 dx width) (< -1 dy height))
                  (setf (aref out (+ dx (* dy width)))
                        (if (= mode 1)
                            (if (logbitp (- 7 (mod x 8))
                                         (cffi:mem-ref buffer :unsigned-char
                                                       (+ (* y pitch) (floor x 8))))
                                255 0)
                            (cffi:mem-ref buffer :unsigned-char (+ (* y pitch) x)))))))))))
    out))
