;;;; Shaping: which glyphs of a font show a text together, and where, by HarfBuzz.
;;;; Its glyph numbers are those FreeType loads from the same font of the same file.

(in-package #:lispterm.display)

(cffi:define-foreign-library harfbuzz (:unix "libharfbuzz.so.0"))

(defvar *harfbuzz-library-loaded-p* nil)

(cffi:defcfun ("hb_blob_create_from_file_or_fail" %hb-blob-from-file) :pointer (path :string))
(cffi:defcfun ("hb_blob_destroy" %hb-blob-destroy) :void (blob :pointer))
(cffi:defcfun ("hb_face_create" %hb-face-create) :pointer (blob :pointer) (index :unsigned-int))
(cffi:defcfun ("hb_face_destroy" %hb-face-destroy) :void (face :pointer))
(cffi:defcfun ("hb_font_create" %hb-font-create) :pointer (face :pointer))
(cffi:defcfun ("hb_font_set_scale" %hb-font-set-scale) :void
  (font :pointer) (x :int) (y :int))
(cffi:defcfun ("hb_font_destroy" %hb-font-destroy) :void (font :pointer))
(cffi:defcfun ("hb_buffer_create" %hb-buffer-create) :pointer)
(cffi:defcfun ("hb_buffer_destroy" %hb-buffer-destroy) :void (buffer :pointer))
(cffi:defcfun ("hb_buffer_reset" %hb-buffer-reset) :void (buffer :pointer))
(cffi:defcfun ("hb_buffer_set_flags" %hb-buffer-set-flags) :void
  (buffer :pointer) (flags :unsigned-int))
(cffi:defcfun ("hb_buffer_add_codepoints" %hb-buffer-add) :void
  (buffer :pointer) (codes :pointer) (length :int) (offset :unsigned-int) (count :int))
(cffi:defcfun ("hb_buffer_guess_segment_properties" %hb-buffer-guess) :void (buffer :pointer))
(cffi:defcfun ("hb_buffer_set_direction" %hb-buffer-set-direction) :void
  (buffer :pointer) (direction :int))
(cffi:defcfun ("hb_buffer_get_glyph_infos" %hb-buffer-infos) :pointer
  (buffer :pointer) (count :pointer))
(cffi:defcfun ("hb_buffer_get_glyph_positions" %hb-buffer-positions) :pointer
  (buffer :pointer) (count :pointer))
(cffi:defcfun ("hb_feature_from_string" %hb-feature-from-string) :int
  (text :string) (length :int) (feature :pointer))
(cffi:defcfun ("hb_shape" %hb-shape) :void
  (font :pointer) (buffer :pointer) (features :pointer) (count :unsigned-int))

(defconstant +hb-remove-default-ignorables+ 8)
(defconstant +hb-left-to-right+ 4)
;;; Octets of hb_glyph_info_t, hb_glyph_position_t and hb_feature_t.
(defconstant +hb-glyph-size+ 20)
(defconstant +hb-feature-size+ 16)

(defstruct (shaper (:constructor make-shaper (font buffer)))
  "A font that texts are shaped with, held outside Lisp until CLOSE-SHAPER."
  font buffer)

(defstruct shaped-glyph
  "Glyph INDEX of a font. CLUSTER is the place in the text of the first character it
shows. The advances and offsets are pixels, as rationals, with y upwards."
  index cluster x-advance y-advance x-offset y-offset)

(defun ensure-harfbuzz ()
  (unless *harfbuzz-library-loaded-p*
    (let ((path (loop for name in '("COMTERM_HARFBUZZ_LIBRARY" "LISPTERM_HARFBUZZ_LIBRARY")
                      for value = (uiop:getenv name)
                      when (plusp (length value)) return value)))
      (if path
          (cffi:load-foreign-library path)
          (cffi:use-foreign-library harfbuzz)))
    (setf *harfbuzz-library-loaded-p* t)))

(defun open-shaper (path index size)
  "A shaper for font INDEX of the file PATH, drawn SIZE pixels high."
  (ensure-harfbuzz)
  (let ((blob (%hb-blob-from-file path)))
    (when (cffi:null-pointer-p blob) (error "~A cannot be read" path))
    (let* ((face (%hb-face-create blob index)) (font (%hb-font-create face)))
      (%hb-blob-destroy blob)
      (%hb-face-destroy face)
      (%hb-font-set-scale font (* 64 size) (* 64 size))
      (make-shaper font (%hb-buffer-create)))))

(defun close-shaper (shaper)
  (let ((font (shiftf (shaper-font shaper) nil)) (buffer (shiftf (shaper-buffer shaper) nil)))
    (when buffer (%hb-buffer-destroy buffer))
    (when font (%hb-font-destroy font))))

(defun shaped-glyphs (buffer)
  (cffi:with-foreign-object (count :unsigned-int)
    (let ((infos (%hb-buffer-infos buffer count))
          (positions (%hb-buffer-positions buffer count)))
      (loop for start from 0 by +hb-glyph-size+
            repeat (cffi:mem-ref count :unsigned-int)
            collect (flet ((measure (offset)
                             (/ (cffi:mem-ref positions :int32 (+ start offset)) 64)))
                      (make-shaped-glyph
                       :index (cffi:mem-ref infos :uint32 start)
                       :cluster (cffi:mem-ref infos :uint32 (+ start 8))
                       :x-advance (measure 0) :y-advance (measure 4)
                       :x-offset (measure 8) :y-offset (measure 12)))))))

(defun shape-text (shaper text &key features)
  "The glyphs that show TEXT, from left to right, as SHAPED-GLYPHs. A character the font
lacks is glyph 0, and one that shows nothing may have none. FEATURES are strings that
turn features of the font on or off, as \"-liga\" or \"ss01\"."
  (let ((buffer (shaper-buffer shaper)) (length (length text)) (count (length features)))
    (%hb-buffer-reset buffer)
    (%hb-buffer-set-flags buffer +hb-remove-default-ignorables+)
    (cffi:with-foreign-objects ((codes :uint32 (max 1 length))
                                (settings :uint8 (max 1 (* +hb-feature-size+ count))))
      (loop for char across text for index from 0
            do (setf (cffi:mem-aref codes :uint32 index) (char-code char)))
      (loop for feature in features for start from 0 by +hb-feature-size+
            do (when (zerop (%hb-feature-from-string feature -1 (cffi:inc-pointer settings start)))
                 (error "~S is not a font feature" feature)))
      (%hb-buffer-add buffer codes length 0 length)
      (%hb-buffer-guess buffer)
      (%hb-buffer-set-direction buffer +hb-left-to-right+)
      (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :inexact)
        (%hb-shape (shaper-font shaper) buffer settings count)))
    (shaped-glyphs buffer)))
