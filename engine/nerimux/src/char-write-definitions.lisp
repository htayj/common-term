(in-package #:nerimux/terminal/actions)

(defmacro define-dec-graphics-table (&rest mappings)
  "Generate %DEC-GRAPHICS-CHAR and its inverse %DEC-GRAPHICS-CODE from a
declarative character-mapping table.
Each MAPPING is (ASCII-CHAR UNICODE-CHAR DESCRIPTION); DESCRIPTION documents the
fact at compile time and is not retained at runtime."
  `(progn
     (defun %dec-graphics-char (ch)
       "Map CH from DEC special graphics to Unicode, or return CH unchanged."
       (case ch
         ,@(mapcar
            (lambda (mapping)
              `(,(first mapping) ,(second mapping)))
            mappings)
         (t ch)))
     (defun %dec-graphics-code (ch)
       "The code DEC special graphics gives the Unicode character CH, or NIL."
       (case ch
         ,@(mapcar
            (lambda (mapping)
              `(,(second mapping) ,(char-code (first mapping))))
            mappings)))))

(define-dec-graphics-table (#\j #\┘ "lower-right corner")
                           (#\k #\┐ "upper-right corner")
                           (#\l #\┌ "upper-left corner")
                           (#\m #\└ "lower-left corner")
                           (#\n #\┼ "crossing")
                           (#\t #\├ "left tee")
                           (#\u #\┤ "right tee")
                           (#\v #\┴ "bottom tee")
                           (#\w #\┬ "top tee")
                           (#\x #\│ "vertical line")
                           (#\o #\⎺ "scan line 1 (top)")
                           (#\p #\⎻ "scan line 3")
                           (#\q #\─ "scan line 5 / horizontal line")
                           (#\r #\⎼ "scan line 7")
                           (#\s #\⎽ "scan line 9 (bottom)")
                           (#\a #\▒ "checkerboard")
                           (#\` #\◆ "diamond")
                           (#\f #\° "degree symbol")
                           (#\g #\± "plus-minus")
                           (#\y #\≤ "less-than-or-equal")
                           (#\z #\≥ "greater-than-or-equal")
                           (#\{ #\π "pi")
                           (#\| #\≠ "not-equal")
                           (#\} #\£ "UK pound sign")
                           (#\~ #\· "centred dot / bullet")
                           (#\_ #\Space "blank")
                           (#\b #\␉ "horizontal tab (HT)")
                           (#\c #\␌ "form feed (FF)")
                           (#\d #\␍ "carriage return (CR)")
                           (#\e #\␊ "line feed (LF)")
                           (#\h #\␤ "newline (NL)")
                           (#\i #\␋ "vertical tab (VT)"))

;; xterm 411 charsets.h, map_NRCS_*, and charproc.c, scs_table; the VT220 manual,
;; tables 2-5 to 2-15, agrees but for the end of the Dutch set.  The smaller Norwegian/Danish set is that of the VT320
;; manual, appendix E, and the VT420 manual, table 2-1.
(defparameter *national-charsets*
  '((:british "£" "#" ("A"))
    (:dutch "£¾ĳ½|¨ƒ¼´" "#@[\\]{|}~" ("4"))
    (:finnish "ÄÖÅÜéäöåü" "[\\]^`{|}~" ("5" "C"))
    (:french "£à°ç§éùè¨" "#@[\\]{|}~" ("R" "f"))
    (:french-canadian "àâçêîôéùèû" "@[\\]^`{|}~" ("Q") ("9"))
    (:german "§ÄÖÜäöüß" "@[\\]{|}~" ("K"))
    (:italian "£§°çéùàòèì" "#@[\\]`{|}~" ("Y"))
    (:norwegian-danish "ÄÆØÅÜäæøåü" "@[\\]^`{|}~" ("E" "6") ("`"))
    (:norwegian-danish-vt320 "ÆØÅæøå" "[\\]{|}" ())
    (:portuguese "ÃÇÕãçõ" "[\\]{|}" () ("%6"))
    (:spanish "£§¡Ñ¿°ñç" "#@[\\]{|}" ("Z"))
    (:swedish "ÉÄÖÅÜéäöåü" "@[\\]^`{|}~" ("7" "H"))
    (:swiss "ùàéçêîèôäöüû" "#@[\\]^_`{|}~" ("=")))
  "Each national set as (NAME REPLACEMENTS REPLACED DESIGNATORS LEVEL-3-DESIGNATORS).")

(defun national-charset (designator level)
  "The name of the national set DESIGNATOR selects at operating LEVEL, or NIL."
  (loop for (name nil nil designators level-3-designators) in *national-charsets*
        when (or (and (>= level 2) (member designator designators :test #'string=))
                 (and (>= level 3) (member designator level-3-designators :test #'string=)))
          return name))

(defun national-charset-designator (name)
  "The first designator of the national set NAME, or NIL when there is none."
  (destructuring-bind (&optional replacements replaced designators level-3-designators)
      (rest (assoc name *national-charsets*))
    (declare (ignore replacements replaced))
    (first (or designators level-3-designators))))

(defun %national-char (charset ch)
  (when (eq charset :ascii)
    (return-from %national-char ch))
  (destructuring-bind (&optional name (replacements "") (replaced "") &rest designators)
      (assoc charset *national-charsets*)
    (declare (ignore name designators))
    (let ((index (position ch replaced)))
      (if index (char replacements index) ch))))

(defun %control-char-p (ch)
  "Return true when CH is a C0 or C1 control code point."
  (let ((codepoint (char-code ch)))
    (or (< codepoint #x20) (<= #x7F codepoint #x9F))))

(defun combining-char-p (ch)
  "Return true when CH is a printable zero-width combining character.
Controls are excluded because their zero width means that they are commands,
not members of the preceding grapheme cluster."
  (and (not (%control-char-p ch)) (zerop (char-width ch))))
