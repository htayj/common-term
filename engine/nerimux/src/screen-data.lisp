(in-package #:nerimux/terminal/types)

(deftype charset ()
  "What G0 to G3 may hold: the name of a built-in set or a downloaded one."
  '(or keyword soft-charset))

(defstruct (screen (:constructor %allocate-screen))
  "Virtual terminal screen: cursor, cell grid, and CPS parser continuation."
  ;; Monotonic intent, independent of actual user-resized grid dimensions.
  (geometry-generation 0 :type integer)
  ;; How often the terminal was reset (RIS).
  (reset-generation 0 :type integer)
  (geometry-columns nil :type (or null fixnum))
  (geometry-rows nil :type (or null fixnum))
  (column-mode nil :type boolean)
  (keep-screen-on-column-change nil :type boolean)
  (width    +default-screen-width+  :type fixnum)
  (height   +default-screen-height+ :type fixnum)
  ;; The rows, each a vector of its cells.  The row at the top of the screen is at
  ;; index ROW-BASE of ROWS and the rows above that index follow the last, so that
  ;; scrolling the whole screen moves nothing.  SCREEN-ROW gives a row as shown and
  ;; SCREEN-CELLS all of them in one vector.
  (rows     #() :type simple-vector)
  (row-base 0 :type fixnum)
  (cursor-x 0 :type fixnum)
  (cursor-y 0 :type fixnum)
  (cur-fg    +default-color+ :type (unsigned-byte 25))
  (cur-bg    +default-color+ :type (unsigned-byte 25))
  (cur-attrs 0 :type (unsigned-byte 8))
  (cursor-visible t :type boolean)
  (scroll-top    0                             :type fixnum)
  (scroll-bottom (1- +default-screen-height+) :type fixnum)
  (left-right-margin-mode nil :type boolean)
  (left-margin 0 :type fixnum)
  ;; NIL while the right margin is the last column of the page.
  (set-right-margin nil :type (or null fixnum))
  (parser #'identity :type function)
  (%dirty-p t :type boolean)
  ;; Changes whenever something other than the cells of the rows and their line sizes
  ;; may have changed what the screen shows.
  (look-stamp 0 :type fixnum)
  (lock nil :type (or null lispterm.engine.compat:lock))
  (alt-cells nil)
  (alt-cursor-x 0 :type fixnum)
  (alt-cursor-y 0 :type fixnum)
  ;; LINE-SIZES and WRAPPED-ROWS of the primary screen while the other is in view.
  (alt-line-sizes (make-hash-table) :type hash-table)
  (alt-wrap-flags nil :type (or null simple-bit-vector))
  (saved-cursor nil :type list)
  (copy-mode-p  nil  :type boolean)
  (copy-hide-position nil :type boolean)
  (copy-offset  0    :type fixnum)
  (history (make-history) :type history)
  ;; The cells of the line the scrollback dropped last, for the next line it gets.
  (spare-line nil :type (or null simple-vector))
  ;; Lines of the primary screen that a resize left no room for below the cursor,
  ;; kept until the application writes.
  (rows-below nil :type list)
  ;; May still hold the marks of lines that the scrollback dropped since it was
  ;; last read; SCREEN-PROMPT-MARKS leaves them out.
  (kept-prompt-marks nil :type list)
  (history-trimmed 0 :type integer)
  (line-sizes (make-hash-table) :type hash-table)
  ;; Whether a text block was written since the last reset, and whether the grid
  ;; or the lines just above it may hold one.
  (text-blocks-used nil :type boolean)
  (text-blocks-near nil :type boolean)
  (copy-mark    nil  :type list)
  (copy-mark-offset 0 :type fixnum)
  (copy-cursor  nil  :type list)
  (copy-selecting nil :type boolean)
  (copy-exit-on-bottom nil :type boolean)
  (copy-mode-entered-by-mouse-p nil :type boolean)
  (last-char nil :type (or null character))
  (cursor-shape 1 :type (unsigned-byte 8))
  (insert-mode nil :type boolean)
  (newline-mode nil :type boolean)
  (reverse-screen nil :type boolean)
  (bracketed-paste nil :type boolean)
  (app-cursor-keys nil :type boolean)
  (app-keypad nil :type boolean)
  ;; VT52 uses its own graphics selection, independent of ANSI G0..G3.
  (vt52-mode nil :type boolean)
  (vt52-graphics nil :type boolean)
  (title "" :type string)
  (icon-label "" :type string)
  ;; Pushed together; NIL marks the name a push left out.
  (title-stack nil :type list)
  (icon-label-stack nil :type list)
  (title-hex-input nil :type boolean)
  (title-hex-reports nil :type boolean)
  ;; NIL while no window shows the screen.
  (window-state nil :type (member nil :open :iconified))
  (saved-modes nil :type list)
  (sgr-stack nil :type list)
  ;; Pushes refused by a full stack, whose pops must restore nothing.
  (sgr-stack-overflow 0 :type (integer 0))
  (cwd "" :type string)
  ;; The host OSC 7 named with the directory, or NIL when it named none.
  (cwd-host nil :type (or null string))
  ;; What OSC 133 has the characters written now marked as.
  (zone-marks 0 :type (unsigned-byte 8))
  ;; OSC 8 links with an id, by (ID . URI): equal ones share one string.
  (hyperlinks (make-hash-table :test 'equal) :type hash-table)
  (alternate-scroll nil :type boolean)
  ;; Notifications for the host to show, newest first, and those of OSC 99 that
  ;; are not complete yet or still shown, by identifier.
  (desktop-notifications nil :type list)
  (partial-notifications nil :type list)
  (live-notifications nil :type list)
  (notification-reports-p nil :type boolean)
  (autowrap t :type boolean)
  (reverse-wrap nil :type boolean)
  (extended-reverse-wrap nil :type boolean)
  (pending-wrap nil :type boolean)
  ;; The +MARK-BIDI-...+ bits that BDSM, SCP and mode 2501 have in force, and
  ;; whether the Left and Right keys change places in a right-to-left paragraph.
  (bidi-marks 0 :type (unsigned-byte 16))
  (arrow-key-swap t :type boolean)
  (origin-mode nil :type boolean)
  (grapheme-clusters nil :type boolean)
  (cluster (make-cluster) :type cluster :read-only t)
  ;; The blank that rows cleared now are filled with.
  (row-blank nil :type (or null cell))
  ;; The cells written for printable ASCII characters, by pen.  Each element is NIL
  ;; or a vector with a cell for each such character that was written and, last, a
  ;; cell that says which pen they are in.  The first element is for the pen used
  ;; last; a pen's place among the others follows from its colours and attributes,
  ;; and a pen that comes to a place in use takes it over.
  (ascii-cells (make-array 1025 :initial-element nil) :type simple-vector :read-only t)
  ;; Cells written for characters outside ASCII, each at a place that follows from
  ;; its character and pen, and how many of them another cell has put out of its
  ;; place.  NIL until one is written.
  (text-cells nil :type (or null simple-vector))
  (text-cells-lost 0 :type fixnum)
  ;; Where a run of text put its last character, while that character is not yet
  ;; recorded as the cluster being written.  Set only while SCREEN-PROCESS-BYTES
  ;; reads on without anything that could tell the difference.
  (run-row nil :type (or null simple-vector))
  (run-x 0 :type fixnum)
  (run-y 0 :type fixnum)
  (focus-events nil :type boolean)
  (mouse-tracking nil :type (member nil :button :highlight :button-motion :any-motion))
  (mouse-encoding nil :type (member nil :utf8 :sgr :urxvt :sgr-pixel))
  (mouse-buttons nil :type list)
  (mouse-position nil :type list)
  (mouse-highlight nil)
  ;; The kitty flags and their saved entries belong to the screen in view; the
  ;; other screen's pair waits in OTHER-KITTY-KEYBOARD as (flags . stack).
  (kitty-keyboard-flags 0 :type (unsigned-byte 5))
  (kitty-keyboard-stack nil :type list)
  (other-kitty-keyboard (list 0) :type cons)
  (modify-other-keys 0 :type (integer 0 2))
  (format-other-keys 0 :type (integer 0 1))
  (backarrow-sends-backspace nil :type boolean)
  ;; DECUDK key number to the string the shifted function key sends.
  (user-defined-keys nil :type list)
  (user-defined-keys-locked nil :type boolean)
  (synchronized-output nil :type boolean)
  ;; Called with the screen just before a synchronized update begins, while the
  ;; grid still holds the last complete frame.
  (synchronize-hook nil :type (or null function))
  (resize-notifications nil :type boolean)
  (cell-pixel-width 0 :type (integer 0))
  (cell-pixel-height 0 :type (integer 0))
  (reported-size nil :type list)
  (charset :ascii :type charset)
  (g0-charset :ascii :type charset)
  (g1-charset :ascii :type charset)
  (g2-charset :ascii :type charset)
  (g3-charset :ascii :type charset)
  (active-g :g0 :type (member :g0 :g1 :g2 :g3))
  (national-charsets nil :type boolean)
  (soft-charsets (make-hash-table :test 'equal) :type hash-table)
  (supplemental-set :dec-supplemental :type (member :dec-supplemental :latin-1))
  (graphics (make-graphics-store) :type graphics-store)
  (sixel-display-mode nil :type boolean)
  (sixel-scrolls-right nil :type boolean)
  (sixel-color-registers 1024 :type (integer 2 1024))
  (single-shift nil :type (member nil :g2 :g3))
  (tab-stops :default)
  (cur-ul-color +default-color+ :type (unsigned-byte 25))
  (cur-attrs2 0 :type (unsigned-byte 8))
  (cur-protection 0 :type (unsigned-byte 8))
  ;; Every protection mark a cell of this screen may carry: those that were in
  ;; force when a character was written.  Cells get these marks nowhere else.
  (protection-written 0 :type (unsigned-byte 8))
  (attribute-extent 0 :type (integer 0 2))
  (checksum-extension 0 :type (unsigned-byte 6))
  (response-queue nil :type list)
  (passthrough-queue nil :type list)
  (clipboard-queue nil :type list)
  (selections nil :type list)
  (selection-requests nil :type list)
  (notification-queue nil :type list)
  (bell-pending nil :type boolean)
  (copy-search-term nil :type (or null string))
  (copy-search-direction nil :type (or null keyword))
  (copy-search-index nil :type (or null fixnum))
  (copy-search-total 0 :type fixnum)
  (copy-line-selection-p nil :type boolean)
  (copy-rect-select-p nil :type boolean)
  (base-foreground +osc-default-fg+ :type (unsigned-byte 24))
  (base-background +osc-default-bg+ :type (unsigned-byte 24))
  (base-palette nil :type (or null simple-vector))
  ;; NIL draws the cursor in the colours of the text it is on.
  (base-cursor-color nil :type (or null (unsigned-byte 24)))
  (osc-default-fg +osc-default-fg+ :type (unsigned-byte 24))
  (osc-default-bg +osc-default-bg+ :type (unsigned-byte 24))
  (osc-cursor-color nil :type (or null (unsigned-byte 24)))
  (current-hyperlink nil :type (or null string))
  (palette-overrides nil :type (or null simple-vector))
  ;; 1 at the index of each row whose text continues on the next one.  NIL until a
  ;; line wraps.
  (wrap-flags nil :type (or null simple-bit-vector))
  (profile (make-profile) :type terminal-profile)
  (operating-level +maximum-operating-level+
   :type (integer #.+minimum-operating-level+ #.+maximum-operating-level+))
  (c1-transmission :7bit :type (member :7bit :8bit))
  (reported-terminal-id 420 :type (integer 100 525)))

(defun %split-cells (cells width height)
  "The HEIGHT rows of WIDTH cells that CELLS holds one after the other."
  (let ((rows (make-array height)))
    (dotimes (row height rows)
      (setf (svref rows row)
            (subseq cells (min (length cells) (* row width))
                    (min (length cells) (* (1+ row) width)))))))

(defun %make-screen (&rest slots &key (cells #()) (width +default-screen-width+)
                                   (height +default-screen-height+)
                     &allow-other-keys)
  "A screen with the given slots, whose grid is the vector CELLS, row after row."
  (let ((slots (copy-list slots)))
    (remf slots :cells)
    (apply #'%allocate-screen :rows (%split-cells cells width height) slots)))

(declaim (inline plain-lines-p))

(defun plain-lines-p (screen)
  "Whether no line of SCREEN has a size of its own.  This is asked at every line
   feed and every run of text, so it reads the count of SCREEN-LINE-SIZES where it
   is kept, without a call."
  (declare (type screen screen))
  (zerop (the fixnum (sb-impl::hash-table-%count (screen-line-sizes screen)))))

(declaim (inline screen-dirty-p (setf screen-dirty-p) screen-mark-rows-dirty))

(defun screen-dirty-p (screen) (screen-%dirty-p screen))

(defun (setf screen-dirty-p) (value screen)
  "Say that SCREEN has to be drawn again, and that anything it shows may have changed."
  (when value
    (setf (screen-look-stamp screen) (logand (1+ (screen-look-stamp screen)) most-positive-fixnum)))
  (setf (screen-%dirty-p screen) value))

(defun screen-mark-rows-dirty (screen)
  "Say that SCREEN has to be drawn again because cells were put into rows, rows were
moved, or line sizes changed, and for no other reason."
  (setf (screen-%dirty-p screen) t))
