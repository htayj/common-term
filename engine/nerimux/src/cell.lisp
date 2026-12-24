(in-package #:nerimux/terminal/types)

(defconstant +attr-bold+
  #b00000001)

(defconstant +attr-dim+
  #b00000010)

(defconstant +attr-reverse+
  #b00000100)

(defconstant +attr-underline+
  #b00001000)

(defconstant +attr-blink+
  #b00010000)

(defconstant +attr-italic+
  #b00100000)

(defconstant +attr-conceal+
  #b01000000)

(defconstant +attr-strikethrough+
  #b10000000)

(defconstant +attr2-double-underline+
  #b00000001)

(defconstant +attr2-overline+
  #b00000010)

(defconstant +attr2-curly-underline+
  #b00000100)

(defconstant +attr2-dotted-underline+
  #b00001000)

(defconstant +attr2-dashed-underline+
  #b00010000)

(defconstant +attr2-underline-styles+
  #b00011101
  "Every underline bit of ATTRS2.  The single underline is +ATTR-UNDERLINE+.")

(defconstant +mark-occupied+
  #b00000001
  "A character was written here.  DEC calls a position without one unoccupied:
   it shows as a blank but is not a Space.")

(defconstant +mark-protected+
  #b00000010
  "Written while DECSCA protection was on; the selective erases spare it.")

(defconstant +mark-guarded+
  #b00000100
  "Written between SPA and EPA; the ordinary erases spare it too.")

(defconstant +mark-wrap-padding+
  #b00001000
  "Left empty at the end of a line because the wide character that came next did
   not fit there.  It is no part of the text.")

(defconstant +mark-prompt+
  #b00010000
  "Written as part of a shell prompt, as OSC 133 told.")

(defconstant +mark-command+
  #b00100000
  "Written as part of the command line typed at a prompt.")

(defconstant +mark-output+
  #b00110000
  "Written by a command.  It is also the mask of the three kinds.")

(defconstant +mark-zone-start+
  #b01000000
  "The first character of a prompt or of the output of a command.")

(defconstant +mark-bidi-explicit+
  #x100
  "Written or erased in explicit bidirectional mode (BDSM reset): the application
   sends the text in visual order.")

(defconstant +mark-bidi-rtl+
  #x200
  "Written or erased while SCP had chosen the right-to-left direction.")

(defconstant +mark-bidi-autodetect+
  #x400
  "Written or erased while the paragraph direction was to be found from the text
   (mode 2501).")

(defconstant +mark-bidi+
  #x700
  "The bidirectional marks.  Those of the first cell of a paragraph are the
   paragraph's.")

(defconstant +true-color-flag+
  #x1000000
  "Bit 24 of a colour slot: when set, bits 23-16 are R, 15-8 are G, 7-0 are B.
   Values 0-255 are palette indices; values >= +true-color-flag+ are true-colour RGB.")

(defconstant +default-color+
  256
  "Sentinel colour value meaning \"the terminal default\" (SGR 39 fg / SGR 49 bg).
   Placed at 256, just above the 0-255 palette and without the
   +true-color-flag+ bit, so it is distinct from palette index 7 (white)
   and 0 (black).  Cells carrying this value are the only ones
   window-style / window-active-style may recolour.")

(defconstant +unicode-replacement-char+
  #xFFFD
  "Unicode code point U+FFFD REPLACEMENT CHARACTER.
   Used as a fallback for invalid or unrepresentable code points.")

(defconstant +error-character+
  (code-char +unicode-replacement-char+)
  "What stands for a character that cannot be shown.")

(defconstant +default-screen-width+
  80
  "Default virtual terminal width in columns (VT100 standard).")

(defconstant +default-screen-height+
  24
  "Default virtual terminal height in rows (VT100 standard).")

(defconstant +title-stack-max-depth+
  8
  "Maximum depth of the XTPUSHTITLE / XTPOPTITLE title stack (matches xterm).")

(defconstant +osc-default-fg+
  #xFFFFFF
  "Default foreground colour for OSC 10/110 colour resets (white).")

(defconstant +osc-default-bg+
  #x000000
  "Default background colour for OSC 11/111 colour resets (black).")

(defstruct text-block
  "Text of the kitty text sizing protocol (OSC 66), shown over COLUMNS columns and
   SCALE rows of cells.  CLUSTERS lists its text as (STRING . WIDTH): what shares a
   cell and how many scaled cells it takes.  With 0 < NUMERATOR < DENOMINATOR the
   text is drawn at that fraction of the size and placed in the block by VERTICAL
   (0 top, 1 bottom, 2 centre) and HORIZONTAL (0 left, 1 right, 2 centre).
   EXPLICIT-WIDTH-P says that the program gave the width."
  (scale 1 :type (integer 1 7) :read-only t)
  (columns 1 :type (integer 1 49) :read-only t)
  (clusters nil :type list)
  (numerator 0 :type (integer 0 15) :read-only t)
  (denominator 0 :type (integer 0 15) :read-only t)
  (vertical 0 :type (integer 0 2) :read-only t)
  (horizontal 0 :type (integer 0 2) :read-only t)
  (explicit-width-p nil :read-only t))

(defstruct block-part
  "The cell of BLOCK in its column COLUMN and row ROW, counted from 0."
  (block nil :type text-block :read-only t)
  (column 0 :type (integer 0 48) :read-only t)
  (row 0 :type (integer 0 6) :read-only t))

(declaim (inline %make-pen-cell))

(defstruct (cell (:constructor make-cell)
                 (:constructor %make-pen-cell
                     (char fg bg attrs attrs2 ul-color hyperlink width marks)))
  "One character position on the virtual screen.

   WIDTH encodes East-Asian double-width handling:
     1, normal single-column cell
     2, lead cell of a double-width character
     0, continuation placeholder occupied by the wide char to its left

   CHAR and COMBINING together hold one cluster: its first character, then every
   character that joined it, in order.

   GLYPH, when set, is the downloaded dot matrix to draw in place of CHAR, which
   then holds the code the program sent.

   MARKS holds the +MARK-...+ bits, which concern editing and are never drawn.

   IMAGE, when set, is the part of a placed picture drawn in this cell.

   BLOCK, when set, makes this one cell of a text block.  Its first cell holds the
   text and has width 1; every other cell is a blank of width 0.

   Color encoding (fg, bg, ul-color):
     0-255           means palette index (0-7 standard, 8-15 bright, 16-255 extended)
     +default-color+ the terminal default, for UL-COLOR the colour of the text
     >= +true-color-flag+, true-colour RGB: bits 23-16 R, 15-8 G, 7-0 B"
  (char  #\Space :type character)
  (fg    +default-color+ :type (unsigned-byte 25))
  (bg    +default-color+ :type (unsigned-byte 25))
  (attrs 0       :type (unsigned-byte 8))
  (attrs2 0      :type (unsigned-byte 8))
  (ul-color +default-color+ :type (unsigned-byte 25))
  (combining nil :type list)
  (glyph nil :type (or null soft-glyph))
  (hyperlink nil :type (or null string))
  (width 1       :type (integer 0 2))
  (marks 0       :type (unsigned-byte 16))
  (image nil     :type (or null image-slice))
  (block nil     :type (or null block-part)))

(declaim (inline wide-tail-p))

(defun wide-tail-p (cell)
  "Whether CELL is the second half of a double-width character."
  (and (zerop (cell-width cell)) (null (cell-block cell))))

(defun blank-cell ()
  "Return a fresh default (space, default fg/bg sentinel, no attrs, single-width) cell."
  (make-cell))

(declaim (inline clamp))

(defun clamp (v lo hi)
  "Clamp integer V to the closed interval [LO, HI]."
  (max lo (min hi v)))

(defconstant +surrogate-first+
  #xD800
  "First UTF-16 surrogate code point.  D800-DFFF are reserved for UTF-16 pairing
   and are NOT Unicode scalar values, so no well-formed UTF-8 encodes one.")

(defconstant +surrogate-last+
  #xDFFF
  "Last UTF-16 surrogate code point.  See +SURROGATE-FIRST+.")

(defun surrogate-code-point-p (cp)
  "Return T when CP lies in the UTF-16 surrogate block D800-DFFF.

   SBCL's CHAR-CODE-LIMIT does not exclude this block: (CODE-CHAR #xD800) yields
   a real character object, so a bare (< cp CHAR-CODE-LIMIT) guard admits a lone
   surrogate into a string.  Such a string cannot be UTF-8 encoded, SBCL's
   encoder signals on it, so it must be rejected where it enters, not where it
   is written out."
  (<= +surrogate-first+ cp +surrogate-last+))

(defun safe-code-char (cp)
  "CODE-CHAR guarded against invalid code points; falls back to U+FFFD.

   A lone surrogate counts as invalid.  A child process can emit the three bytes
   ED A0 80, which nerimux's own UTF-8 continuation decoder (parser-utf8.lisp)
   reassembles into code point #xD800; without this guard that lone surrogate
   would be stored in a screen cell and then reach
   CL-CODEC-KIT:STRING-TO-OCTETS on the render/broadcast path (protocol.lisp
   MSG-FRAME), which signals rather than encoding it.  Substituting U+FFFD here
   is what a terminal should display for an unpaired surrogate anyway, and it
   keeps every octet-encoding call site on the strict :ERRORP T default, so a
   genuine defect still surfaces."
  (or
   (and (< cp char-code-limit) (not (surrogate-code-point-p cp)) (code-char cp))
   (code-char +unicode-replacement-char+)))

(declaim (inline char-width))

(defun char-width (ch)
  "Display column width of CH: 0 for zero-width characters (combining marks,
   enclosing marks, format controls), 2 for East-Asian Wide / Fullwidth
   characters (CJK, kana, hangul, fullwidth forms, most emoji), 1 otherwise.
   Ambiguous-width ranges (box drawing) are treated as 1.

   This is the width of CH alone.  What CH adds after other characters depends
   on the cluster it joins; see nerimux/terminal/cluster."
  (lispterm.engine.compat:char-width ch))
