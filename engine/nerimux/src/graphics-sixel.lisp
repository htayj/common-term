(in-package #:nerimux/terminal/actions)

;;; Sixel pictures (DCS P1 ; P2 ; P3 q), read as they arrive.  Malformed commands are
;;; skipped and what lies beyond the largest picture allowed is not kept, so any
;;; data gives some picture.

(defparameter *default-sixel-colors*
  #((0 0 0) (20 20 80) (80 13 13) (20 80 20) (80 20 80) (20 80 80) (80 80 20) (53 53 53)
    (26 26 26) (33 33 60) (60 26 26) (33 60 33) (60 33 60) (33 60 60) (60 60 33) (80 80 80))
  "The colour registers every picture starts with, those of the VT340, in percent of
   red, green and blue.  Later registers are black.")

(defconstant +maximum-sixel-registers+ 1024)

(defconstant +maximum-sixel-parameter+ 99999)

(deftype sixel-canvas () '(simple-array (unsigned-byte 32) (*)))

(defstruct (sixel-decoder (:conc-name sixel-))
  "A picture being read.  CANVAS holds LINES rows of STRIDE pixels, and WIDTH by
   HEIGHT of them are the picture.  A pixel is 0 where nothing is drawn, and
   otherwise 1 more than its register, or with EARLY-COLORS-P its opaque colour.
   PARAMETERS are those of COMMAND, the octet of the control being read, or 0."
  (limit 0 :type (integer 0 #.+maximum-image-dimension+))
  (register-count +maximum-sixel-registers+ :type (integer 1 #.+maximum-sixel-registers+))
  (early-colors-p nil :type boolean)
  (background-p t :type boolean)
  (aspect 1 :type rational)
  (palette (make-array +maximum-sixel-registers+ :element-type '(unsigned-byte 32)
                                                 :initial-element #xFF000000)
   :type sixel-canvas)
  (canvas (make-array 0 :element-type '(unsigned-byte 32)) :type sixel-canvas)
  (stride 0 :type (integer 0 #.+maximum-image-dimension+))
  (lines 0 :type (integer 0 #.+maximum-image-dimension+))
  (width 0 :type (integer 0 #.+maximum-image-dimension+))
  (height 0 :type (integer 0 #.+maximum-image-dimension+))
  (column 0 :type (integer 0 #.+maximum-image-dimension+))
  (row 0 :type (integer 0 #.+maximum-image-dimension+))
  (register 3 :type (integer 0 #.(1- +maximum-sixel-registers+)))
  (started-p nil :type boolean)
  (command 0 :type (unsigned-byte 8))
  (parameters (make-array 5 :initial-element nil) :type simple-vector)
  (parameter 0 :type (integer 0 5)))

(defun %percent-color (red green blue)
  "The opaque colour with these percentages of each primary."
  (flet ((octet (percent) (round (* 255 percent) 100)))
    (logior #xFF000000 (ash (octet red) 16) (ash (octet green) 8) (octet blue))))

(defun %hls-color (hue lightness saturation)
  "The opaque colour at HUE degrees, where 0 is blue, 120 red and 240 green."
  (let* ((turned (mod (- hue 120) 360))
         (chroma (* (- 100 (abs (- (* 2 lightness) 100))) saturation 1/100))
         (between (* chroma (- 60 (abs (- (mod turned 120) 60))) 1/60))
         (base (- lightness (/ chroma 2))))
    (apply #'%percent-color
           (mapcar (lambda (part) (floor (+ part base 1/2)))
                   (ecase (floor turned 60)
                     (0 (list chroma between 0))
                     (1 (list between chroma 0))
                     (2 (list 0 chroma between))
                     (3 (list 0 between chroma))
                     (4 (list between 0 chroma))
                     (5 (list chroma 0 between)))))))

(defun %macro-aspect (parameter)
  "The height of a pixel in widths that P1 selects."
  (case parameter
    (2 5)
    ((3 4) 3)
    ((7 8 9) 1)
    (t 2)))

(defun begin-sixel-picture (screen parameters)
  "A decoder for the picture that DCS PARAMETERS q introduces."
  (let* ((profile (screen-profile screen))
         (decoder (make-sixel-decoder
                   :limit (profile-sixel-maximum-size profile)
                   :register-count (screen-sixel-color-registers screen)
                   :early-colors-p (eq :early (profile-sixel-color-binding profile))
                   :background-p (not (eql 1 (second parameters)))
                   :aspect (%macro-aspect (first parameters)))))
    (loop for color across *default-sixel-colors*
          for register from 0
          do (setf (aref (sixel-palette decoder) register) (apply #'%percent-color color)))
    decoder))

(defun %reserve-canvas (decoder width height)
  (let* ((stride (sixel-stride decoder))
         (lines (sixel-lines decoder))
         (limit (sixel-limit decoder)))
    (when (or (> width stride) (> height lines))
      (let* ((new-stride (if (> width stride) (min limit (max width (* 2 stride))) stride))
             (new-lines (if (> height lines) (min limit (max height (* 2 lines))) lines))
             (canvas (make-array (* new-stride new-lines) :element-type '(unsigned-byte 32)
                                                          :initial-element 0)))
        (dotimes (line lines)
          (replace canvas (sixel-canvas decoder) :start1 (* line new-stride)
                                                 :start2 (* line stride)
                                                 :end2 (* (1+ line) stride)))
        (setf (sixel-canvas decoder) canvas
              (sixel-stride decoder) new-stride
              (sixel-lines decoder) new-lines)))))

(defun %register-pixel (decoder register)
  (if (sixel-early-colors-p decoder)
      (aref (sixel-palette decoder) register)
      (1+ register)))

(defun %start-sixels (decoder)
  "Give the size declared before the first sixel the background, register 0."
  (setf (sixel-started-p decoder) t)
  (when (sixel-background-p decoder)
    (let ((width (sixel-width decoder)) (height (sixel-height decoder)))
      (%reserve-canvas decoder width height)
      (dotimes (line height)
        (let ((start (* line (sixel-stride decoder))))
          (fill (sixel-canvas decoder) (%register-pixel decoder 0)
                :start start :end (+ start width)))))))

(defun %draw-sixels (decoder bits count)
  "Draw COUNT columns with the pixels BITS says, lowest bit on top."
  (declare (type sixel-decoder decoder) (type (unsigned-byte 6) bits)
           (type (integer 1 #.+maximum-sixel-parameter+) count))
  (unless (sixel-started-p decoder)
    (%start-sixels decoder))
  (let* ((limit (sixel-limit decoder))
         (row (sixel-row decoder))
         (column (sixel-column decoder))
         (end (min limit (+ column count)))
         (bottom (min limit (+ row (integer-length bits)))))
    (when (and (plusp bits) (< column end) (< row bottom))
      (%reserve-canvas decoder end bottom)
      (let ((canvas (sixel-canvas decoder))
            (stride (sixel-stride decoder))
            (pixel (%register-pixel decoder (sixel-register decoder))))
        (loop for line from row below bottom
              for bit from 0
              when (logbitp bit bits)
                do (let ((start (* line stride)))
                     (fill canvas pixel :start (+ start column) :end (+ start end)))))
      (setf (sixel-width decoder) (max end (sixel-width decoder))
            (sixel-height decoder) (max bottom (sixel-height decoder))))
    (setf (sixel-column decoder) end)))

(defun %select-sixel-color (decoder)
  "DECGCI, # register, and with ; space ; x ; y ; z a new colour for it."
  (destructuring-bind (register space x y z) (coerce (sixel-parameters decoder) 'list)
    (when register
      (setf (sixel-register decoder) (mod register (sixel-register-count decoder)))
      (when (and x y z (<= y 100) (<= z 100))
        (let ((color (case space
                       (1 (when (<= x 360) (%hls-color x y z)))
                       (2 (when (<= x 100) (%percent-color x y z))))))
          (when color
            (setf (aref (sixel-palette decoder) (sixel-register decoder)) color)))))))

(defun %set-raster-attributes (decoder)
  "DECGRA, \" height ; width of a pixel ; width ; height of the picture."
  (destructuring-bind (pixel-height pixel-width width height &rest rest)
      (coerce (sixel-parameters decoder) 'list)
    (declare (ignore rest))
    (flet ((positive (value) (max 1 (or value 1)))
           (extent (value) (min (or value 0) (sixel-limit decoder))))
      (setf (sixel-aspect decoder) (/ (positive pixel-height) (positive pixel-width))
            (sixel-width decoder) (max (sixel-width decoder) (extent width))
            (sixel-height decoder) (max (sixel-height decoder) (extent height))))))

(defun %finish-sixel-command (decoder)
  "Carry out the control whose parameters are now complete.  Returns how often the
   sixel that follows is drawn."
  (let ((command (sixel-command decoder)))
    (setf (sixel-command decoder) 0)
    (case (code-char command)
      (#\! (max 1 (or (svref (sixel-parameters decoder) 0) 1)))
      (#\# (%select-sixel-color decoder) 1)
      (#\" (%set-raster-attributes decoder) 1)
      (t 1))))

(defun %add-sixel-digit (decoder digit)
  (let ((index (sixel-parameter decoder)) (parameters (sixel-parameters decoder)))
    (when (and (plusp (sixel-command decoder)) (< index (length parameters)))
      (setf (svref parameters index)
            (min +maximum-sixel-parameter+
                 (+ digit (* 10 (the fixnum (or (svref parameters index) 0)))))))))

(defun feed-sixel (decoder byte)
  "Read the next BYTE of the picture data."
  (declare (type sixel-decoder decoder) (type (unsigned-byte 8) byte))
  (cond ((<= #x30 byte #x39) (%add-sixel-digit decoder (- byte #x30)))
        ((or (<= byte #x20) (>= byte #x7F)))
        ((and (= byte (char-code #\;)) (plusp (sixel-command decoder)))
         (setf (sixel-parameter decoder) (min 5 (1+ (sixel-parameter decoder)))))
        (t
         (let ((count (%finish-sixel-command decoder)))
           (if (>= byte #x3F)
               (%draw-sixels decoder (- byte #x3F) count)
               (case (code-char byte)
                 (#\$ (setf (sixel-column decoder) 0))
                 (#\- (setf (sixel-column decoder) 0
                            (sixel-row decoder) (min (sixel-limit decoder)
                                                     (+ 6 (sixel-row decoder)))))
                 ((#\! #\# #\")
                  (fill (sixel-parameters decoder) nil)
                  (setf (sixel-command decoder) byte
                        (sixel-parameter decoder) 0))))))))

(defun sixel-pixels (decoder)
  "The RGBA pixels of the picture, transparent where nothing was drawn."
  (let* ((width (sixel-width decoder))
         (height (sixel-height decoder))
         (stride (sixel-stride decoder))
         (canvas (sixel-canvas decoder))
         (palette (sixel-palette decoder))
         (early-p (sixel-early-colors-p decoder))
         (pixels (make-array (* 4 width height) :element-type '(unsigned-byte 8)
                                                :initial-element 0)))
    (dotimes (line (min height (sixel-lines decoder)) pixels)
      (loop for source of-type fixnum from (* line stride)
            for target of-type fixnum from (* 4 width line) by 4
            repeat (min width stride)
            do (let ((pixel (aref canvas source)))
                 (when (plusp pixel)
                   (let ((color (if early-p pixel (aref palette (1- pixel)))))
                     (setf (aref pixels target) (ldb (byte 8 16) color)
                           (aref pixels (+ target 1)) (ldb (byte 8 8) color)
                           (aref pixels (+ target 2)) (ldb (byte 8 0) color)
                           (aref pixels (+ target 3)) 255))))))))

(defun %sixel-layout (screen decoder)
  "The whole picture, pixel for pixel, or stretched where the profile has the pixel
   shape honoured."
  (multiple-value-bind (cell-width cell-height) (graphics-cell-size screen)
    (let* ((width (sixel-width decoder))
           (height (sixel-height decoder))
           (aspect (if (profile-sixel-aspect-ratio (screen-profile screen))
                       (max 1/10 (min 10 (sixel-aspect decoder)))
                       1)))
      (flet ((stretched (size ratio)
               (max 1 (min +maximum-image-dimension+ (round (* size ratio))))))
        (let ((drawn-width (stretched width (max 1 (/ aspect))))
              (drawn-height (stretched height (max 1 aspect))))
          (make-graphics-layout
           :source-x 0 :source-y 0 :source-width width :source-height height
           :offset-x 0 :offset-y 0 :width drawn-width :height drawn-height
           :columns (ceiling drawn-width cell-width)
           :rows (ceiling drawn-height cell-height)))))))

(defun %show-sixels-at-home (screen image layout)
  "Show the picture at the top left of the screen, leaving the cursor alone."
  (let ((column (screen-cursor-x screen))
        (line (screen-cursor-y screen)))
    (setf (screen-cursor-x screen) 0
          (screen-cursor-y screen) 0)
    (unwind-protect (add-graphics-placement screen image layout :stay)
      (setf (screen-cursor-x screen) column
            (screen-cursor-y screen) line))))

(defun %show-sixels-at-cursor (screen image layout)
  "Show the picture at the cursor, which ends on its last line: below its first
   column, or right of it with mode 8452, going on to the next line where there is
   no column left."
  (let* ((column (screen-cursor-x screen))
         (right (+ column (layout-columns layout))))
    (add-graphics-placement screen image layout :last-line)
    (cond ((not (screen-sixel-scrolls-right screen))
           (set-cursor screen column (screen-cursor-y screen)))
          ((<= right (rightmost-column screen))
           (set-cursor screen right (screen-cursor-y screen)))
          (t (cursor-lf screen)
             (set-cursor screen (if (column-in-margins-p screen) (screen-left-margin screen) 0)
                         (screen-cursor-y screen))))))

(defun finish-sixel-picture (screen decoder)
  "Show the picture DECODER has read.  One without a single pixel does nothing, and
   neither does one there is no room for."
  (%finish-sixel-command decoder)
  (when (and (plusp (sixel-width decoder)) (plusp (sixel-height decoder)))
    (handler-case
        (let ((image (store-graphics-image screen '() (sixel-width decoder)
                                           (sixel-height decoder) (sixel-pixels decoder)))
              (layout (%sixel-layout screen decoder)))
          (if (screen-sixel-display-mode screen)
              (%show-sixels-at-home screen image layout)
              (%show-sixels-at-cursor screen image layout)))
      (graphics-failure () nil))))

(defun %sixel-geometry (screen)
  "The largest picture that fits both the window and the limit, in pixels."
  (multiple-value-bind (cell-width cell-height) (graphics-cell-size screen)
    (let ((limit (profile-sixel-maximum-size (screen-profile screen))))
      (list (min limit (* cell-width (screen-width screen)))
            (min limit (* cell-height (screen-height screen)))))))

(defun graphics-attribute (screen item action value)
  "Carry out XTSMGRAPHICS: read (ACTION 1), reset (2), set to VALUE (3) or read the
   maximum (4) of the colour registers (ITEM 1), the Sixel geometry (2) or the ReGIS
   geometry (3).  Returns the status, 0 for success, 1 for a bad ITEM, 2 for a bad
   ACTION and 3 for failure, and then the values to report."
  (let ((limit (profile-sixel-maximum-size (screen-profile screen))))
    (cond ((not (<= 1 item 3)) '(1))
          ((not (<= 1 action 4)) '(2))
          ((or (= item 3) (not (profile-sixel-graphics (screen-profile screen)))) '(3))
          ((= item 2)
           (case action
             (1 (cons 0 (%sixel-geometry screen)))
             (4 (list 0 limit limit))
             (t '(3))))
          ((= action 4) (list 0 +maximum-sixel-registers+))
          (t
           (case action
             (2 (reset-sixel-color-registers screen))
             (3 (when (<= 2 value +maximum-sixel-registers+)
                  (setf (screen-sixel-color-registers screen) value))))
           (if (and (= action 3) (/= value (screen-sixel-color-registers screen)))
               '(3)
               (list 0 (screen-sixel-color-registers screen)))))))
