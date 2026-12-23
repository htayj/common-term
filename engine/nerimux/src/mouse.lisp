(in-package #:nerimux/terminal/actions)

;;; Mouse tracking: the modes that choose what is reported (1000 to 1003) and
;;; how it is spelled (1005, 1006, 1015, 1016), the highlight-tracking
;;; handshake, and the encoder that turns a pointer event into a report.
;;; Buttons carry their X11 numbers: 1 to 3 are left, middle and right, 4 to 7
;;; the wheel (up, down, left, right), 8 and up the extra buttons.

(defstruct (highlight-tracking (:conc-name highlight-))
  "One handshake of mode 1001.  While WAITING-P the application has been sent
   the press and has not answered with CSI Ps ; Ps ; Ps ; Ps ; Ps T; a release
   in that time is kept in RELEASE.  Cells are (column . row), zero-based."
  (waiting-p t :type boolean)
  (release nil :type list)
  (release-modifiers 0 :type (unsigned-byte 8))
  (start nil :type list)
  (first-row 0 :type fixnum)
  (last-row 0 :type fixnum))

(defun set-mouse-tracking (screen tracking)
  (unless (eq tracking (screen-mouse-tracking screen))
    (setf (screen-mouse-tracking screen) tracking
          (screen-mouse-position screen) nil
          (screen-mouse-highlight screen) nil)))

(defun set-mouse-encoding (screen encoding)
  (unless (eq encoding (screen-mouse-encoding screen))
    (setf (screen-mouse-encoding screen) encoding
          (screen-mouse-position screen) nil)))

(defun reset-mouse-state (screen)
  (set-mouse-tracking screen nil)
  (set-mouse-encoding screen nil)
  (setf (screen-mouse-buttons screen) nil))

(defmacro define-mouse-tracking-mode (name number tracking documentation)
  "The tracking modes share one state: setting one replaces another, and
   resetting any of them turns tracking off, as in xterm."
  `(define-terminal-mode ,name (:dec ,number)
     ,documentation
     :state (eq (screen-mouse-tracking screen) ,tracking)
     :set ((set-mouse-tracking screen ,tracking))
     :reset ((set-mouse-tracking screen nil))))

(defmacro define-mouse-encoding-mode (name number encoding documentation)
  "The encodings share one state: setting one replaces another.  Unlike the
   tracking modes, resetting one that is not in force does nothing, as in xterm."
  `(define-terminal-mode ,name (:dec ,number)
     ,documentation
     :state (eq (screen-mouse-encoding screen) ,encoding)
     :set ((set-mouse-encoding screen ,encoding))
     :reset ((when (eq (screen-mouse-encoding screen) ,encoding)
               (set-mouse-encoding screen nil)))))

(define-mouse-tracking-mode mouse-button-tracking 1000 :button
  "Report button presses and releases.")
(define-mouse-tracking-mode mouse-highlight-tracking 1001 :highlight
  "Report a button press, then the text selected once the application answers.")
(define-mouse-tracking-mode mouse-button-motion-tracking 1002 :button-motion
  "Report presses, releases and motion while a button is held.")
(define-mouse-tracking-mode mouse-any-motion-tracking 1003 :any-motion
  "Report presses, releases and all motion.")

(define-mouse-encoding-mode mouse-utf8-encoding 1005 :utf8
  "Mouse coordinates are UTF-8 characters.")
(define-mouse-encoding-mode mouse-sgr-encoding 1006 :sgr
  "Mouse reports are decimal, with a distinct final byte for release.")
(define-mouse-encoding-mode mouse-urxvt-encoding 1015 :urxvt
  "Mouse reports are decimal, in the rxvt-unicode form.")
(define-mouse-encoding-mode mouse-sgr-pixel-encoding 1016 :sgr-pixel
  "SGR mouse reports whose coordinates are text-area pixels.")

(defconstant +mouse-release-code+ 3)
(defconstant +mouse-motion-flag+ 32)

(defun mouse-wheel-button-p (button)
  (<= 4 button 7))

(defun mouse-button-code (button)
  "The Cb bits for X11 BUTTON: 0 to 2, then groups of four from 64 (the
   wheel), 128 and 192."
  (if (<= button 3)
      (1- button)
      (multiple-value-bind (group index) (floor button 4)
        (+ (* 64 group) index))))

(defun mouse-modifier-code (shift alt control)
  (logior (if shift 4 0) (if alt 8 0) (if control 16 0)))

(defun %ascii-octets (string)
  (map 'list #'char-code string))

(defun %utf8-value-octets (value)
  (if (< value #x80)
      (list value)
      (list (logior #xC0 (ash value -6)) (logior #x80 (logand value #x3F)))))

(defun %mouse-value-octets (encoding value)
  "VALUE, already offset by 32 where the encoding asks for that."
  (ecase encoding
    ((nil) (list value))
    (:utf8 (%utf8-value-octets value))
    ((:sgr :urxvt :sgr-pixel) (%ascii-octets (princ-to-string value)))))

(defun %mouse-coordinate-octets (encoding coordinate)
  "One-based COORDINATE.  One that the character encodings cannot hold is NUL."
  (let ((limit (ecase encoding
                 ((nil) 223)
                 (:utf8 2015)
                 ((:sgr :urxvt :sgr-pixel) nil))))
    (%mouse-value-octets encoding (cond ((null limit) coordinate)
                                        ((> coordinate limit) 0)
                                        (t (+ 32 coordinate))))))

(defun %mouse-report-octets (screen &rest parts)
  "CSI followed by PARTS, each a character or a list of octets."
  (coerce (append (if (eq (screen-c1-transmission screen) :8bit) (list #x9B) (list #x1B #x5B))
                  (loop for part in parts
                        append (if (characterp part) (list (char-code part)) part)))
          '(simple-array (unsigned-byte 8) (*))))

(defun encode-mouse-report (screen code release-p x y)
  "The report for button CODE (the Cb bits, without the offset of 32) at
   one-based X and Y in SCREEN's mouse encoding.  A release names its button
   only in the SGR encodings; the others send code 3 for it."
  (let* ((encoding (screen-mouse-encoding screen))
         (sgr-p (member encoding '(:sgr :sgr-pixel)))
         (code (if (and release-p (not sgr-p))
                   (logior +mouse-release-code+ (logand code #b11100))
                   code)))
    (flet ((coordinate (value) (%mouse-coordinate-octets encoding value)))
      (cond (sgr-p
             (%mouse-report-octets screen #\< (%mouse-value-octets encoding code)
                                   #\; (coordinate x) #\; (coordinate y)
                                   (if release-p #\m #\M)))
            ((eq encoding :urxvt)
             (%mouse-report-octets screen (%mouse-value-octets encoding (+ 32 code))
                                   #\; (coordinate x) #\; (coordinate y) #\M))
            (t
             (%mouse-report-octets screen #\M (%mouse-value-octets encoding (+ 32 code))
                                   (coordinate x) (coordinate y)))))))

(defun %encode-highlight-report (screen final cells)
  "The end of a highlight selection: FINAL is #\\t or #\\T and CELLS the
   zero-based (column . row) positions it carries."
  (let* ((encoding (screen-mouse-encoding screen))
         (values (loop for (column . row) in cells
                       collect (%mouse-coordinate-octets encoding (1+ column))
                       collect (%mouse-coordinate-octets encoding (1+ row)))))
    (if (member encoding '(nil :utf8))
        (apply #'%mouse-report-octets screen final values)
        (apply #'%mouse-report-octets screen
               (append (unless (eq encoding :urxvt) (list #\<))
                       (loop for (value . more) on values
                             collect value
                             when more collect #\;)
                       (list final))))))

(defun %last-text-column (screen row)
  "The last non-blank column of ROW, or -1."
  (or (loop for column from (1- (screen-width screen)) downto 0
            unless (char= #\Space (cell-char (screen-cell screen column row)))
              return column)
      -1))

(defun %selectable-position (screen cell)
  "CELL, or the start of the next row when CELL is beyond the text of its row."
  (destructuring-bind (column . row) cell
    (if (and (< row (1- (screen-height screen)))
             (> column (1+ (%last-text-column screen row))))
        (cons 0 (1+ row))
        cell)))

(defun %cell-before-p (left right)
  (or (< (cdr left) (cdr right))
      (and (= (cdr left) (cdr right)) (< (car left) (car right)))))

(defun %finish-highlight (screen highlight release)
  "The report for a selection from the application's start position to RELEASE.
   The short form means the selection runs exactly from the one to the other.
   An empty selection has no report."
  (let* ((start (highlight-start highlight))
         (mouse (cons (car release)
                      (clamp (cdr release)
                             (highlight-first-row highlight)
                             (highlight-last-row highlight))))
         (backwards-p (%cell-before-p mouse start))
         (from (%selectable-position screen (if backwards-p mouse start)))
         (to (%selectable-position screen (if backwards-p start mouse))))
    (setf (screen-mouse-highlight screen) nil)
    (cond ((equal from to) nil)
          ((and (equal from start) (equal to mouse))
           (%encode-highlight-report screen #\t (list to)))
          (t (%encode-highlight-report screen #\T (list from to mouse))))))

(defun highlight-tracking-reply (screen function start-column start-row first-row last-row)
  "CSI Ps ; Ps ; Ps ; Ps ; Ps T, the application's half of the mode 1001
   handshake.  FUNCTION zero declines the selection.  Positions are one-based
   and LAST-ROW is the first row the selection may not enter."
  (let ((highlight (screen-mouse-highlight screen)))
    (when (and highlight (highlight-waiting-p highlight))
      (let ((release (highlight-release highlight))
            (bottom (1- (screen-height screen))))
        (cond ((zerop function)
               (setf (screen-mouse-highlight screen) nil)
               (when release
                 (push (encode-mouse-report screen (highlight-release-modifiers highlight) t
                                            (1+ (car release)) (1+ (cdr release)))
                       (screen-response-queue screen))))
              (t
               (let ((first (clamp (1- first-row) 0 bottom)))
                 (setf (highlight-waiting-p highlight) nil
                       (highlight-start highlight)
                       (cons (clamp (1- start-column) 0 (1- (screen-width screen)))
                             (clamp (1- start-row) 0 bottom))
                       (highlight-first-row highlight) first
                       (highlight-last-row highlight) (clamp (- last-row 2) first bottom)))
               (let ((report (and release (%finish-highlight screen highlight release))))
                 (when report
                   (push report (screen-response-queue screen))))))))))

(defun %mouse-press (screen button modifiers x y)
  (unless (mouse-wheel-button-p button)
    (pushnew button (screen-mouse-buttons screen)))
  (when (and (= button 1) (eq (screen-mouse-tracking screen) :highlight))
    (setf (screen-mouse-highlight screen) (make-highlight-tracking)))
  (setf (screen-mouse-position screen) (cons x y))
  (encode-mouse-report screen (logior modifiers (mouse-button-code button)) nil x y))

(defun %mouse-release (screen button modifiers x y cell)
  (let ((highlight (and (= button 1) (screen-mouse-highlight screen))))
    (setf (screen-mouse-buttons screen) (remove button (screen-mouse-buttons screen))
          (screen-mouse-position screen) (cons x y))
    (cond ((null highlight)
           (encode-mouse-report screen (logior modifiers (mouse-button-code button)) t x y))
          ((highlight-waiting-p highlight)
           (setf (highlight-release highlight) cell
                 (highlight-release-modifiers highlight) modifiers)
           nil)
          (t (%finish-highlight screen highlight cell)))))

(defun %mouse-motion (screen modifiers x y)
  (let ((held (screen-mouse-buttons screen))
        (position (cons x y)))
    (when (and (or (eq (screen-mouse-tracking screen) :any-motion)
                   (and held (eq (screen-mouse-tracking screen) :button-motion)))
               (not (equal position (screen-mouse-position screen))))
      (setf (screen-mouse-position screen) position)
      (encode-mouse-report screen
                           (logior modifiers +mouse-motion-flag+
                                   (if held
                                       (mouse-button-code (reduce #'min held))
                                       +mouse-release-code+))
                           nil x y))))

(defun %encodable-button-p (screen button)
  (<= 1 button (if (member (screen-mouse-encoding screen) '(nil :utf8)) 11 15)))

(defun report-mouse-event (screen action button column row pixel-x pixel-y
                           &key shift alt control)
  "Tell SCREEN about a pointer event.  ACTION is :press, :release or :motion,
   BUTTON the X11 button number (NIL for motion), COLUMN and ROW the zero-based
   cell and PIXEL-X and PIXEL-Y the zero-based text-area pixel.  A cell
   outside the screen is moved to its edge; the caller, which knows the pixel
   size of the text area, does the same for the pixel.

   Returns the octets to send the application or NIL, and as a second value
   true when the event belongs to the application.  When it does not, because
   tracking is off or Shift keeps the event for the terminal, the caller may
   use it for a local action.  A release always goes where its press went."
  (let ((held (screen-mouse-buttons screen))
        (tracking (screen-mouse-tracking screen)))
    (when (or (null tracking)
              (ecase action
                (:press (or shift (not (%encodable-button-p screen button))))
                (:release (not (member button held)))
                (:motion (and shift (null held)))))
      (when (eq action :release)
        (setf (screen-mouse-buttons screen) (remove button held)))
      (return-from report-mouse-event (values nil nil)))
    (let* ((cell (cons (clamp column 0 (1- (screen-width screen)))
                       (clamp row 0 (1- (screen-height screen)))))
           (pixels-p (eq (screen-mouse-encoding screen) :sgr-pixel))
           (x (1+ (if pixels-p pixel-x (car cell))))
           (y (1+ (if pixels-p pixel-y (cdr cell))))
           (modifiers (mouse-modifier-code shift alt control)))
      (values (ecase action
                (:press (%mouse-press screen button modifiers x y))
                (:release (%mouse-release screen button modifiers x y cell))
                (:motion (%mouse-motion screen modifiers x y)))
              t))))
