(defpackage #:nerimux/terminal/cluster
  (:use #:cl #:lispterm.engine.unicode)
  (:documentation
   "DOMAIN layer: which characters share a cell, and how wide the result is.  A
    CLUSTER follows the text being written one character at a time.  It knows
    nothing of the grid: CELL and the position slots are the writer's own notes on
    where the cluster was put, kept here so that they end together.

    There are two policies.  With grapheme clusters (mode 2027 set) UAX 29 decides
    what joins and the terminal-unicode-core rules decide the width.  Without them
    the wcwidth specification decides both.")
  (:export
   #:cluster #:make-cluster #:begin-cluster #:end-cluster
   #:joined-width #:join-cluster #:ascii-joins-p
   #:cluster-cell #:cluster-column #:cluster-row
   #:cluster-end-column #:cluster-end-pending-wrap))
(in-package #:nerimux/terminal/cluster)

(defstruct cluster
  "CELL is the grid cell holding the cluster, or NIL when no text can join."
  (cell nil)
  (column 0 :type fixnum)
  (row 0 :type fixnum)
  (end-column 0 :type fixnum)
  (end-pending-wrap nil :type boolean)
  (word 0 :type (unsigned-byte 16))
  (indicators 0 :type fixnum)
  (pictographic-p nil :type boolean)
  (emoji-base-p nil :type boolean)
  (virama-p nil :type boolean)
  (linker-p nil :type boolean))

(defconstant +text-selector+ #xFE0E "VS15.")
(defconstant +emoji-selector+ #xFE0F "VS16.")

(declaim (inline end-cluster))

(defun end-cluster (cluster)
  (setf (cluster-cell cluster) nil))

(defun %note-character (cluster word)
  "Record WORD, the properties of the character just added, as the latest."
  (let ((after-joiner-p (class-case (word-break-class (cluster-word cluster)) +break-classes+
                          (("ZWJ") t))))
    (class-case (word-break-class word) +break-classes+
      (("Regional_Indicator") (incf (cluster-indicators cluster)))
      (t (setf (cluster-indicators cluster) 0)))
    (class-case (word-break-class word) +break-classes+
      (("Extend"))
      (("ZWJ") (when after-joiner-p (setf (cluster-pictographic-p cluster) nil)))
      (t (setf (cluster-pictographic-p cluster) (word-flag-p word +pictographic+))))
    (class-case (word-conjunct-class word) +conjunct-classes+
      (("Linker") (setf (cluster-linker-p cluster) t))
      (("Consonant" "None") (setf (cluster-linker-p cluster) nil)))
    (cond ((word-flag-p word +virama+) (setf (cluster-virama-p cluster) t))
          ((plusp (word-width word)) (setf (cluster-virama-p cluster) nil)))
    (when (word-flag-p word +emoji-modifier-base+)
      (setf (cluster-emoji-base-p cluster) t))
    (setf (cluster-word cluster) word)))

(defun begin-cluster (cluster character)
  "Forget the previous text and start again with CHARACTER."
  (setf (cluster-word cluster) 0
        (cluster-indicators cluster) 0
        (cluster-pictographic-p cluster) nil
        (cluster-emoji-base-p cluster) nil
        (cluster-virama-p cluster) nil
        (cluster-linker-p cluster) nil)
  (%note-character cluster (property-word character)))

(defun join-cluster (cluster character)
  "Record that CHARACTER, for which JOINED-WIDTH gave a width, was added."
  (%note-character cluster (property-word character)))

(defun %emoji-joined-p (cluster word)
  "UAX 29 GB11: a pictograph, extenders, a ZWJ and then the pictograph WORD."
  (and (word-flag-p word +pictographic+)
       (cluster-pictographic-p cluster)
       (class-case (word-break-class (cluster-word cluster)) +break-classes+
         (("ZWJ") t))))

(defun %grapheme-joins-p (cluster word)
  "UAX 29: true when there is no cluster boundary before the character WORD."
  (let ((next (word-break-class word)))
    (or (class-case next +break-classes+
          (("Extend" "ZWJ" "SpacingMark")
           (class-case (word-break-class (cluster-word cluster)) +break-classes+
             (("CR" "LF" "Control") nil)
             (t t))))
        (class-case (word-break-class (cluster-word cluster)) +break-classes+
          (("Prepend")
           (class-case next +break-classes+
             (("CR" "LF" "Control") nil)
             (t t)))
          (("L") (class-case next +break-classes+ (("L" "V" "LV" "LVT") t)))
          (("LV" "V") (class-case next +break-classes+ (("V" "T") t)))
          (("LVT" "T") (class-case next +break-classes+ (("T") t)))
          (("Regional_Indicator")
           (class-case next +break-classes+
             (("Regional_Indicator") (oddp (cluster-indicators cluster))))))
        (and (cluster-linker-p cluster)
             (class-case (word-conjunct-class word) +conjunct-classes+
               (("Consonant") t)))
        (%emoji-joined-p cluster word))))

(defun %grapheme-width (cluster code word width)
  (cond ((not (%grapheme-joins-p cluster word)) nil)
        ((and (= code +emoji-selector+)
              (word-flag-p (cluster-word cluster) +variation-base+))
         2)
        ((and (word-flag-p word +emoji-modifier+) (cluster-emoji-base-p cluster)) 2)
        ((%emoji-joined-p cluster word) 2)
        (t width)))

(defun %wcwidth-width (cluster code word width)
  (let ((previous (cluster-word cluster)))
    (cond ((class-case (word-break-class word) +break-classes+
             (("Regional_Indicator") t))
           (when (oddp (cluster-indicators cluster)) width))
          ((%emoji-joined-p cluster word) width)
          ((and (= code +text-selector+) (word-flag-p previous +variation-base+))
           (if (= (word-width previous) 2) 1 width))
          ((and (= code +emoji-selector+) (word-flag-p previous +variation-base+)) 2)
          ((word-flag-p word +virama+) width)
          ((and (word-flag-p word +emoji-modifier+) (cluster-emoji-base-p cluster)) width)
          ((word-flag-p word +spacing-mark+) 2)
          ((zerop (word-width word)) width)
          ((and (cluster-virama-p cluster) (word-flag-p word +consonant+))
           (min 2 (+ width (word-width word)))))))

(defun joined-width (cluster character width graphemes-p)
  "The width CLUSTER, now WIDTH columns, has once CHARACTER joins it, or NIL when
   CHARACTER starts a cluster of its own.  GRAPHEMES-P selects the policy."
  (let ((code (char-code character)) (word (property-word character)))
    (if graphemes-p
        (%grapheme-width cluster code word width)
        (%wcwidth-width cluster code word width))))

(defun ascii-joins-p (cluster graphemes-p)
  "Whether JOINED-WIDTH can give a width for a printable ASCII character.  Such a
   character joins nothing but a prepended mark, and that only under UAX 29."
  (and graphemes-p
       (cluster-cell cluster)
       (class-case (word-break-class (cluster-word cluster)) +break-classes+
         (("Prepend") t))))
