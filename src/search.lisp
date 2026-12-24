;;;; Finding text in the scrollback: the matches, the prompt that asks for the pattern
;;;; and the keys that work in it. Call everything here under the session lock.
(in-package #:lispterm)

;;; A match is (START . END), points as in the view: its first cell, and the edge after
;;; its last. Lines that wrap are searched as one, and each cell is one character
;;; together with those that joined it, in Unicode's composed form (NFC).

(defstruct (text-search (:conc-name search-) (:constructor make-search))
  (pattern "") regexp-p
  ;; The function that finds PATTERN, or NIL, and why it finds nothing: :INVALID or :SLOW.
  matcher problem
  ;; Every match, oldest first, and the one shown, or NIL.
  (matches #()) current
  ;; Lines before number SCANNED cannot change any more. SHAPE and LAST-CELLS tell
  ;; whether they did after all.
  (scanned 0) shape last-cells
  ;; Where to look for the first match from, and what to go back to.
  origin top cursor)

(defparameter *search-time-limit* 1/2
  "Seconds a regular expression may take to look through a scrollback of up to 10000
lines, and as much longer as there are more.")

(defparameter *pattern-limit* 1000)

;;; Matching

(defun case-sensitive-pattern-p (pattern regexp-p)
  "Whether PATTERN has an upper case letter, other than in an escape such as \\W."
  (loop with escaped-p = nil
        for char across pattern
        when (and (upper-case-p char) (not escaped-p)) return t
        do (setf escaped-p (and regexp-p (char= char #\\) (not escaped-p)))))

(defun make-matcher (pattern regexp-p)
  "What CL-PPCRE scans text with for PATTERN. Signal PPCRE-SYNTAX-ERROR for a
regular expression that is not one."
  (let ((pattern (sb-unicode:normalize-string pattern :nfc)))
    (cl-ppcre:create-scanner (if regexp-p pattern (list :sequence pattern))
                             :case-insensitive-mode
                             (not (case-sensitive-pattern-p pattern regexp-p)))))

(defun composed-code-p (code)
  "Whether the character CODE is certainly its own composed form."
  (or (< code #x300) (<= #x2500 code #x27bf) (<= #x3000 code #xd7ff)))

(deftype place () '(unsigned-byte 62))
(defun make-place (number column width) (logior (ash number 18) (ash column 2) width))
(defun place-start (place) (cons (ash place -18) (ldb (byte 16 2) place)))
(defun place-end (place)
  (cons (ash place -18) (+ (ldb (byte 16 2) place) (ldb (byte 2 0) place))))

(defstruct buffer
  "The first COUNT characters of TEXT, and the cell each of them is in, as a PLACE."
  (text (make-string 4096) :type (simple-array character (*)))
  (places (make-array 4096 :element-type 'place) :type (simple-array place (*)))
  (count 0 :type (integer 0 #.(ash most-positive-fixnum -1))))

(defun add-character (buffer char place)
  (let ((count (buffer-count buffer)))
    (when (= count (length (buffer-text buffer)))
      (setf (buffer-text buffer)
            (replace (make-string (* 2 count)) (buffer-text buffer))
            (buffer-places buffer)
            (replace (make-array (* 2 count) :element-type 'place) (buffer-places buffer))))
    (setf (char (buffer-text buffer) count) char
          (aref (buffer-places buffer) count) place
          (buffer-count buffer) (1+ count))))

(defun add-line-text (screen number line buffer)
  "Add the characters of LINE to BUFFER."
  (loop with columns = (lispterm.engine:text-line-columns screen line)
        for column to (lispterm.engine:text-line-last-column screen line)
        for cell = (lispterm.engine:text-line-cell line column)
        for width = (min (lispterm.engine:cell-width cell) (- columns column))
        unless (zerop width)
          do (let ((char (lispterm.engine:cell-character cell))
                   (combining (lispterm.engine:cell-combining cell))
                   (place (make-place number column width)))
               (if (and (null combining) (composed-code-p (char-code char)))
                   (add-character buffer char place)
                   (loop for char across (sb-unicode:normalize-string
                                          (coerce (cons char combining) 'string) :nfc)
                         do (add-character buffer char place))))))

(defun text-matches (matcher buffer)
  "The matches in BUFFER that are not empty, oldest first, each starting after the
last cell of the one before it."
  (let ((matches '()) (last -1) (places (buffer-places buffer)))
    (cl-ppcre:do-matches (start end matcher (buffer-text buffer) (nreverse matches)
                          :end (buffer-count buffer))
      (when (and (< start end) (> (aref places start) last))
        (setf last (aref places (1- end)))
        (push (cons (place-start (aref places start)) (place-end last)) matches)))))

(defun scan-lines (screen matcher first)
  "The matches from line FIRST on, which must begin a line of text, and the number of
the last line at or above the top of the grid that begins one."
  (let ((buffer (make-buffer)) (top (lispterm.engine:top-line screen)) (last (last-line screen))
        (settled first) (start first))
    (values (loop for line in (lispterm.engine:text-lines screen first)
                  for number from first
                  when (<= start top) do (setf settled start)
                  do (add-line-text screen number line buffer)
                  unless (and (lispterm.engine:text-line-wrapped-p line) (< number last))
                    nconc (text-matches matcher buffer)
                    and do (setf (buffer-count buffer) 0 start (1+ number)))
            settled)))

(defun search-time-limit (screen)
  (* *search-time-limit*
     (max 1 (/ (- (lispterm.engine:top-line screen) (lispterm.engine:first-line screen)) 10000))))

(defun find-matches (screen matcher regexp-p first)
  "As SCAN-LINES, but give up on a regular expression that takes too long. The third
value is :SLOW then."
  (if regexp-p
      (handler-case (sb-ext:with-timeout (search-time-limit screen)
                      (scan-lines screen matcher first))
        ((or sb-ext:timeout storage-condition) () (values '() first :slow)))
      (scan-lines screen matcher first)))

(defun screen-shape (screen)
  "What changes when lines are numbered or shown differently: the size, and which of
the two screens is in use, since only one has a scrollback."
  (let ((first (lispterm.engine:first-line screen)))
    (list (lispterm.engine:rows screen) (lispterm.engine:columns screen)
          (= first (lispterm.engine:top-line screen)))))

(defun line-cells (screen number)
  (let ((line (lispterm.engine:text-line screen number)))
    (and line (lispterm.engine:text-line-cells line))))

(defun find-new-matches (search screen)
  "Bring the matches up to date. Those in lines that cannot have changed are kept."
  (let ((shape (screen-shape screen)) (first (lispterm.engine:first-line screen))
        (scanned (search-scanned search)))
    (unless (and (equal shape (search-shape search)) (> scanned first)
                 (eq (search-last-cells search) (line-cells screen (1- scanned))))
      (setf scanned first))
    (multiple-value-bind (new settled problem)
        (find-matches screen (search-matcher search) (search-regexp-p search) scanned)
      (setf (search-matches search)
            (concatenate 'simple-vector
                         (unless problem
                           (remove-if-not (lambda (match) (<= first (caar match) (1- scanned)))
                                          (search-matches search)))
                         new)
            (search-problem search) problem
            (search-scanned search) settled
            (search-shape search) shape
            (search-last-cells search) (line-cells screen (1- settled))))))

(defun neighbour-match (matches point direction)
  "The nearest match that starts before POINT, for :OLDER, or after it, for :NEWER.
At either end the search goes on from the other. NIL if there are no matches."
  (when (plusp (length matches))
    (if (eq direction :older)
        (or (find-if (lambda (match) (point-before-p (car match) point)) matches :from-end t)
            (aref matches (1- (length matches))))
        (or (find-if (lambda (match) (point-before-p point (car match))) matches)
            (aref matches 0)))))

;;; The match shown is the selection, so that it can be copied like any other.

(defun match-last-cell (screen match)
  (destructuring-bind (number . column) (cdr match)
    (cons number (whole-cell-column screen (lispterm.engine:text-line screen number)
                                    (1- column) :start))))

(defun match-selection (screen match)
  (let ((selection (make-selection :anchor (car match) :head (match-last-cell screen match)
                                   :inclusive-p t :columns (lispterm.engine:columns screen))))
    (update-selection selection screen)
    (setf (selection-end selection) (cdr match))
    selection))

(defun choose-match (view screen match)
  (setf (search-current (view-search view)) match
        (view-selection view) (and match (match-selection screen match))))

(defun reveal-match (view screen match)
  "Scroll unless MATCH is in view and above the prompt."
  (let* ((rows (lispterm.engine:rows screen)) (first (view-first-line view screen))
         (start (caar match)) (end (cadr match)))
    (unless (and (<= first start) (<= end (max first (+ first rows -2))))
      (scroll-view view screen (+ (- first start) (floor rows 2))))))

(defun show-match (view screen match)
  (choose-match view screen match)
  (if match
      (reveal-match view screen match)
      (setf (view-top view) (search-top (view-search view)))))

(defun refresh-search (view screen)
  "Look again after SCREEN changed, without moving the view."
  (let* ((search (view-search view)) (current (search-current search)))
    (when (and (search-matcher search) (not (search-problem search)))
      (find-new-matches search screen)
      (let ((matches (search-matches search)))
        (choose-match view screen
                      (if current
                          (or (find-if-not (lambda (match) (point-before-p (car match) (car current)))
                                           matches)
                              (neighbour-match matches (car current) :older))
                          (neighbour-match matches (search-origin search) :older)))))))

(defun refresh-resized-search (view screen)
  (refresh-search view screen)
  (let ((match (search-current (view-search view))))
    (when match (reveal-match view screen match))))

(defun change-pattern (view screen pattern regexp-p)
  "Search for PATTERN from where the search began."
  (let ((search (view-search view)))
    (setf (search-pattern search) pattern (search-regexp-p search) regexp-p
          (search-scanned search) 0 (search-shape search) nil
          (search-matches search) #()
          (values (search-matcher search) (search-problem search))
          (cond ((string= pattern "") (values nil nil))
                (t (handler-case (values (make-matcher pattern regexp-p) nil)
                     (cl-ppcre:ppcre-syntax-error () (values nil :invalid))))))
    (when (search-matcher search) (find-new-matches search screen))
    (show-match view screen
                (neighbour-match (search-matches search) (search-origin search) :older))))

;;; Beginning and ending

(defun view-bottom-point (view screen)
  "The end of the last line in view."
  (cons (+ (view-first-line view screen) (1- (lispterm.engine:rows screen)))
        most-positive-fixnum))

(defun begin-search (view screen)
  (setf (view-search view)
        (make-search :regexp-p (view-regexp-p view)
                     :origin (let ((point (keyboard-point view screen)))
                               (if point (after-cell screen point) (view-bottom-point view screen)))
                     :top (view-top view) :cursor (view-keyboard-cursor view))
        (view-keyboard-cursor view) nil (view-selection view) nil (view-dragging-p view) nil))

(defun close-search (view)
  "Take the prompt away and leave the view and the match as they are."
  (let ((search (view-search view)))
    (when search
      (when (search-matcher search)
        (setf (view-last-search view) (cons (search-pattern search) (search-regexp-p search))))
      (setf (view-search view) nil))))

(defun cancel-search (view)
  "Return to where the search began."
  (let ((search (view-search view)))
    (close-search view)
    (setf (view-selection view) nil
          (view-top view) (search-top search)
          (view-keyboard-cursor view) (search-cursor search))))

(defun select-found (view screen match)
  "Select MATCH as if with the keyboard, which goes on from there."
  (setf (view-selection view) nil)
  (place-keyboard-cursor view screen (car match))
  (place-keyboard-cursor view screen (match-last-cell screen match))
  (setf (view-selection view) (match-selection screen match)))

(defun accept-search (view screen)
  (let ((match (search-current (view-search view))))
    (cond (match (close-search view) (select-found view screen match))
          (t (cancel-search view)))))

(defun next-match (view screen direction)
  (let* ((search (view-search view)) (current (search-current search)))
    (when current
      (let ((match (neighbour-match (search-matches search) (car current) direction)))
        (setf (search-origin search) (cdr match))
        (show-match view screen match)))))

(defun repeat-search (view screen direction)
  "Select the next match of the last search from where the keyboard selects."
  (let ((point (keyboard-point view screen)) (last (view-last-search view)))
    (when (and point last)
      (let* ((start (selection-bounds (view-selection view)))
             (matches (find-matches screen (make-matcher (car last) (cdr last)) (cdr last)
                                    (lispterm.engine:first-line screen)))
             (match (neighbour-match (coerce matches 'simple-vector) (or start point) direction)))
        (when match (select-found view screen match))))))

(defun move-search (search moved)
  "Follow the text after lines were wrapped again. MOVED maps a point to its new
place, or to NIL when it has none."
  (flet ((follow (point) (and point (funcall moved point))))
    (setf (search-origin search) (or (follow (search-origin search)) (search-origin search))
          (search-top search) (car (follow (and (search-top search) (cons (search-top search) 0))))
          (search-cursor search) (follow (search-cursor search)))
    (when (search-current search)
      (let ((start (follow (car (search-current search)))))
        (setf (search-current search) (and start (cons start start)))))))

;;; Drawing. The prompt covers the bottom row, or the top one while the match shown is
;;; at the bottom of the grid, from where nothing can scroll it up.

(defparameter *match-colors* '(#x000000 . #xc0a040) "The text and background of a match.")
(defparameter *current-match-colors* '(#x000000 . #xff8c1a))
(defparameter *prompt-colors* '(#xffffff . #x303850))

(defun search-prompt-row (view screen)
  (let* ((match (search-current (view-search view))) (rows (lispterm.engine:rows screen))
         (first (view-first-line view screen)) (last (+ first (1- rows))))
    (if (and match (< first (caar match)) (<= (caar match) last (cadr match))) 0 (1- rows))))

(defun text-cells (text)
  "A display cell for each column TEXT takes."
  (let ((cells '()))
    (loop for char across text
          do (case (lispterm.engine.compat:char-width char)
               (0 (let ((base (find 0 cells :key #'ltd:cell-width :test-not #'eql)))
                    (when base
                      (setf (ltd:cell-combining base)
                            (append (ltd:cell-combining base) (list char))))))
               (1 (push (ltd:make-cell :char char) cells))
               (t (push (ltd:make-cell :char char :width 2) cells)
                  (push (ltd:make-cell :width 0) cells))))
    (nreverse cells)))

(defun search-status (search)
  (let ((matches (search-matches search)) (current (search-current search)))
    (cond ((eq :invalid (search-problem search)) " bad pattern ")
          ((eq :slow (search-problem search)) " too slow ")
          (current (format nil " ~D/~D " (- (length matches) (position current matches))
                           (length matches)))
          ((search-matcher search) " no match ")
          (t ""))))

(defun search-prompt (search columns)
  "The cells of the prompt, COLUMNS of them, and the column of its cursor. What does
not fit is cut off at the start of the pattern, and a narrow window has no status."
  (let* ((status (text-cells (search-status search)))
         (status (when (<= (+ 12 (length status)) columns) status))
         (room (- columns (length status) 1))
         (typed (text-cells (concatenate 'string (if (search-regexp-p search) "Regexp: " "Find: ")
                                         (search-pattern search))))
         (shown (last typed (max 0 room))))
    (when (and shown (zerop (ltd:cell-width (first shown))))
      (setf shown (cons (ltd:make-cell) (rest shown))))
    (values (append shown
                    (loop repeat (- columns (length shown) (length status)) collect (ltd:make-cell))
                    status)
            (length shown))))

(defun color-cell (cell colors reverse-p)
  "Give CELL two colours that stay what they are on a reversed screen."
  (setf (ltd:cell-fg cell) (car colors) (ltd:cell-bg cell) (cdr colors)
        (ltd:cell-inverse cell) reverse-p
        (ltd:cell-fg-default-p cell) nil (ltd:cell-bg-default-p cell) nil
        (ltd:cell-faint cell) nil (ltd:cell-image cell) nil))

(defun draw-search (view screen grid)
  "Mark the matches in GRID, which shows VIEW, and draw the prompt over it."
  (let* ((search (view-search view)) (first (view-first-line view screen))
         (reverse-p (and (lispterm.engine:reverse-screen-p screen) t))
         (rows (array-dimension grid 0)) (columns (array-dimension grid 1)))
    (loop for match across (search-matches search)
          for (start . end) = match
          do (loop for number from (max first (car start)) to (min (car end) (+ first rows -1))
                   do (multiple-value-bind (from to) (selected-columns screen number start end nil)
                        (loop for column from from below (min to columns)
                              do (color-cell (aref grid (- number first) column)
                                             (if (eq match (search-current search))
                                                 *current-match-colors*
                                                 *match-colors*)
                                             reverse-p)))))
    (loop with row = (search-prompt-row view screen)
          for cell in (search-prompt search columns) for column from 0
          do (color-cell cell *prompt-colors* reverse-p)
             (setf (aref grid row column) cell))
    grid))

(defun search-cursor-state (view screen)
  (list (search-prompt-row view screen)
        (nth-value 1 (search-prompt (view-search view) (lispterm.engine:columns screen)))
        t :bar))

(defun search-appearance (search)
  (list (search-pattern search) (search-regexp-p search) (search-problem search)
        (search-matches search) (search-current search)))

;;; Keys

(defun search-key (repeats-p function &rest arguments)
  "A command that does nothing once the search is over, as when the key that ended
it repeats."
  (list* repeats-p 'session-in-search function arguments))

(defun session-in-search (session function &rest arguments)
  (when (view-search (session-view session)) (apply function session arguments)))

(defparameter *search-keys*
  (flet ((next (direction) (search-key t 'session-next-match direction)))
    (let ((enter (search-key t 'session-search-enter))
          (shorten (search-key t 'session-shorten-pattern)))
      (chord-table "Return" enter "Kp-Enter" enter
                   "S-Return" (next :newer) "S-Kp-Enter" (next :newer)
                   "Up" (next :older) "Down" (next :newer)
                   "C-Return" (search-key nil 'session-accept-search)
                   "Escape" (search-key nil 'session-cancel-search)
                   "Backspace" shorten "C-h" shorten
                   "C-u" (search-key nil 'session-clear-pattern)
                   "M-r" (search-key nil 'session-toggle-regexp))))
  "The commands of the keys that mean something only in the prompt of a search.")

(defun search-command (event)
  "The command EVENT gives the prompt: one of *SEARCH-KEYS*, or its text."
  (let ((text (ltd:key-event-text event)))
    (or (loop for chord in (event-chords event)
              thereis (cdr (assoc chord *search-keys* :test #'equal)))
        (when (and text (string/= text "")
                   (null (intersection '(:control :alt :meta :super :hyper)
                                       (ltd:key-event-modifiers event))))
          (search-key t 'session-extend-pattern text)))))

(defun session-change-pattern (session pattern &optional
                                                 (regexp-p (search-regexp-p
                                                            (view-search (session-view session)))))
  (change-pattern (session-view session) (session-screen session) pattern regexp-p))

(defun session-pattern (session) (search-pattern (view-search (session-view session))))

(defun session-extend-pattern (session text)
  "Add the first line of TEXT to the pattern."
  (let* ((line (subseq text 0 (position-if (lambda (char) (find char '(#\Newline #\Return))) text)))
         (pattern (concatenate 'string (session-pattern session)
                               (remove-if-not (lambda (char) (ltd::text-code-p (char-code char)))
                                              line))))
    (session-change-pattern session (subseq pattern 0 (min *pattern-limit* (length pattern))))))

(defun session-shorten-pattern (session)
  (let ((pattern (session-pattern session)))
    (session-change-pattern session (subseq pattern 0 (max 0 (1- (length pattern)))))))

(defun session-clear-pattern (session) (session-change-pattern session ""))

(defun session-toggle-regexp (session)
  (session-change-pattern session (session-pattern session)
                          (not (search-regexp-p (view-search (session-view session))))))

(defun session-next-match (session direction)
  (next-match (session-view session) (session-screen session) direction))

(defun session-accept-search (session)
  (accept-search (session-view session) (session-screen session)))

(defun session-cancel-search (session) (cancel-search (session-view session)))

(defun session-search-enter (session)
  "Go to the next match, or in a search begun while selecting with the keyboard, back
to that with the match selected, as in vi."
  (if (search-cursor (view-search (session-view session)))
      (session-accept-search session)
      (session-next-match session :older)))

(defun session-search (session)
  (if (view-search (session-view session))
      (session-next-match session :older)
      (begin-search (session-view session) (session-screen session))))

(defun session-repeat-search (session direction)
  (repeat-search (session-view session) (session-screen session) direction))

(defun session-search-takes-text (session text)
  "Add TEXT to the pattern if a search is asking for one, and return whether it is."
  (when (view-search (session-view session))
    (session-extend-pattern session text)
    t))
