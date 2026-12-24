(defpackage #:lispterm.engine.unicode
  (:nicknames #:common-term.engine.unicode)
  (:use #:cl)
  (:export #:*unicode-version* #:property-word #:word-width #:word-break-class
           #:word-conjunct-class #:word-flag-p #:class-case
           #:+break-classes+ #:+conjunct-classes+
           #:+pictographic+ #:+variation-base+ #:+emoji-modifier+
           #:+emoji-modifier-base+ #:+emoji-presentation+ #:+spacing-mark+ #:+virama+ #:+consonant+))
(in-package #:lispterm.engine.unicode)

;;; Each code point has one 16-bit property word.  The generator writes these
;;; fields and the engine reads them.

(defconstant +code-point-count+ #x110000)

(define-symbol-macro +width-field+ (byte 2 0))
(define-symbol-macro +break-field+ (byte 4 2))
(define-symbol-macro +conjunct-field+ (byte 2 6))

(defparameter +break-classes+
  '("Other" "CR" "LF" "Control" "Extend" "ZWJ" "Regional_Indicator" "Prepend"
    "SpacingMark" "L" "V" "T" "LV" "LVT")
  "Grapheme_Cluster_Break values, in the order of their numbers.")

(defparameter +conjunct-classes+
  '("None" "Consonant" "Linker" "Extend")
  "Indic_Conjunct_Break values, in the order of their numbers.")

(defconstant +pictographic+ #x100)
(defconstant +variation-base+ #x200)
(defconstant +emoji-modifier+ #x400)
(defconstant +emoji-modifier-base+ #x800)
(defconstant +spacing-mark+ #x1000)
(defconstant +virama+ #x2000 "Virama or Invisible_Stacker.")
(defconstant +consonant+ #x4000)
(defconstant +emoji-presentation+ #x8000)
