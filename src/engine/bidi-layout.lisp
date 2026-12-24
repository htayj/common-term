(defpackage #:lispterm.engine.bidi
  (:nicknames #:common-term.engine.bidi)
  (:use #:cl)
  (:export #:+bidi-classes+ #:bidi-class #:bidi-class-name #:class-code
           #:strong-rtl-p #:mirrored-character #:line-may-reorder-p
           #:first-strong-level #:resolve-levels #:line-levels #:visual-order
           #:reorder-indices #:*shaper*))
(in-package #:lispterm.engine.bidi)

;;; Each code point has one octet: its Bidi_Class in the low five bits, its
;;; Bidi_Paired_Bracket_Type above them, and a bit for Bidi_Mirrored characters
;;; that have a mirror image. The generator writes these and the algorithm reads them.

(defparameter +bidi-classes+
  '("L" "R" "AL" "EN" "ES" "ET" "AN" "CS" "NSM" "BN" "B" "S" "WS" "ON"
    "LRE" "LRO" "RLE" "RLO" "PDF" "LRI" "RLI" "FSI" "PDI")
  "Bidi_Class values, in the order of their numbers.")

(defparameter +bidi-class-long-names+
  '("Left_To_Right" "Right_To_Left" "Arabic_Letter" "European_Number"
    "European_Separator" "European_Terminator" "Arabic_Number" "Common_Separator"
    "Nonspacing_Mark" "Boundary_Neutral" "Paragraph_Separator" "Segment_Separator"
    "White_Space" "Other_Neutral" "Left_To_Right_Embedding" "Left_To_Right_Override"
    "Right_To_Left_Embedding" "Right_To_Left_Override" "Pop_Directional_Format"
    "Left_To_Right_Isolate" "Right_To_Left_Isolate" "First_Strong_Isolate"
    "Pop_Directional_Isolate")
  "The names the @missing lines of DerivedBidiClass.txt use, in the same order.")

(define-symbol-macro +class-field+ (byte 5 0))
(define-symbol-macro +bracket-field+ (byte 2 5))
(defconstant +bracket-open+ 1)
(defconstant +bracket-close+ 2)
(defconstant +mirrored+ #x80)
