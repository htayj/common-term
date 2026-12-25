;;;; Session state survives replacement of the graphical window.
(in-package #:lispterm)

(define-condition host-error (lispterm-error)
  ((host :initarg :host :initform nil :reader host-error-host)))
(define-condition host-timeout (host-error) ())

(define-condition input-backpressure (host-error)
  ((pending :initarg :pending :reader input-backpressure-pending)
   (requested :initarg :requested :reader input-backpressure-requested)))
(define-condition input-cancelled (host-error)
  ((bytes :initarg :bytes :reader input-cancelled-bytes)))

(defparameter *input-queue-limit* 262144)

(defstruct (session (:constructor %make-session))
  pty screen
  (geometry-generation 0) geometry-intent geometry-status pty-rows pty-columns
  pty-x-pixels pty-y-pixels cell-width cell-height
  ;; (rows . columns) from actual window geometry, or NIL outside X11.
  x11-grid
  ;; Pause is independent of whether the triggering read had a suffix.
  geometry-paused-p output-bytes (output-offset 0)
  ;; The most octets asked of the PTY at once: about what one slice of time feeds.
  (read-size 16384)
  (lock (sb-thread:make-mutex :name "lispterm screen"))
  (transport-state :open) process-state
  (bytes-received 0) (frames 0) (force-frame t) last-cursor last-title
  (last-icon-label "")
  (blink-phase t) (blink-visible nil) next-blink
  ;; Blink receipts, published with their completed frame. Times are exact
  ;; rational seconds of the monotonic internal real time at toggle decisions.
  ;; BLINK-EVENT-AT is the latest reset or toggle of the current epoch.
  (blink-epoch 0) blink-epoch-at (blink-toggles 0) blink-toggled-at blink-previous-at
  blink-toggle-frame blink-event-at
  ;; The last complete frame, captured when a synchronized update began before
  ;; it could be drawn, and when the update in progress was first withheld.
  held-frame hold-started
  ;; The last frame drawn, without the text being composed, and that text in it.
  last-frame last-preedit row-cache
  ;; The resets of the screen seen, and whether the input method is to start afresh.
  (reset-generation 0) (input-method-reset-p nil)
  (view (make-view)) last-appearance
  (focused-p nil)
  ;; Whether the window is to ask for attention: NIL, :WANTED, :SHOWN or :WITHDRAWN.
  attention
  (flash-wanted-p nil) flash-until (flash-shown-p nil)
  ;; Programs to start, oldest first, as (ARGV . DIRECTORY). The window owner starts them
  ;; without SESSION-LOCK, and keeps the processes until they have ended.
  programs processes
  ;; Notifications to show, oldest first, and those shown whose end matters.
  notifications shown-notifications
  (notification-allowance (make-allowance 5 2)) (bell-allowance (make-allowance 4 1/4))
  ;; What the window still has to do to its font, the latest first: :UP, :DOWN, :RESET.
  font-changes
  ;; A plist of *COLOR-OPTIONS*, of which the screen has all but the selection's.
  colors
  ;; Whether the cursor is lit and its colour, as last drawn, and since when a
  ;; blinking cursor has been where it is.
  last-cursor-look (cursor-still-since 0)
  ;; The window owner alone enqueues/drains. Observers use INPUT-LOCK.
  (input-lock (sb-thread:make-mutex :name "lispterm input"))
  input-head input-tail (input-offset 0) (input-pending 0))

(defun make-session (pty rows columns &optional profile)
  (multiple-value-bind (pty-rows pty-columns pty-x-pixels pty-y-pixels)
      (when pty (lispterm.pty:pty-window-size pty :pixels t))
    (let ((session
            (%make-session :pty pty :screen (lispterm.engine:make-screen :rows rows :columns columns
                                                                         :profile profile)
                           :pty-rows pty-rows :pty-columns pty-columns
                           :pty-x-pixels pty-x-pixels :pty-y-pixels pty-y-pixels)))
      (lispterm.engine:on-synchronized-output
       (session-screen session)
       (lambda (screen) (session-begin-hold session screen)))
      (setf (lispterm.engine:notification-reports-p (session-screen session))
            (eq :notify-send (notifier)))
      session)))

(defun session-set-colors (session colors)
  "Use COLORS, a plist of *COLOR-OPTIONS*. Call under SESSION-LOCK."
  (setf (session-colors session) colors)
  (lispterm.engine:set-colors (session-screen session)
                              :foreground (getf colors :foreground)
                              :background (getf colors :background)
                              :cursor-color (getf colors :cursor-color)
                              :palette (getf colors :palette)))

(defun session-set-view-options (session scrollbar-p regexp-p)
  "Show a scrollbar or not, and begin searches as regular expressions or not."
  (let ((view (session-view session)))
    (setf (view-scrollbar-p view) scrollbar-p (view-scrollbar-grip view) nil
          (view-regexp-p view) regexp-p)))

(defun session-change-profile (session profile)
  "Put PROFILE in force while the session runs. Call under SESSION-LOCK."
  (let ((view (session-view session)) (screen (session-screen session)))
    (lispterm.engine:change-profile screen profile)
    (let ((selection (view-selection view)))
      (when (and selection (selection-start selection)
                 (not (line-kept-p screen (selection-start selection))))
        (setf (view-selection view) nil)))
    (when (view-search view) (refresh-search view screen))
    (when (zerop (view-offset view screen)) (setf (view-top view) nil))))

(defun session-blink-receipt (session)
  "Blink state of the latest completed frame; call with SESSION-LOCK held."
  (list :blink-phase (session-blink-phase session)
        :blink-visible (session-blink-visible session)
        :blink-epoch (session-blink-epoch session)
        :blink-epoch-at (session-blink-epoch-at session)
        :blink-toggles (session-blink-toggles session)
        :blink-toggled-at (session-blink-toggled-at session)
        :blink-previous-at (session-blink-previous-at session)
        :blink-toggle-frame (session-blink-toggle-frame session)))

(defun utf8 (text)
  (babel:string-to-octets text :encoding :utf-8))

(defvar *enqueueing-response* nil)
(defun session-write (session bytes)
  "Accept a private copy into the bounded FIFO, not a delivery receipt."
  (check-type bytes (vector (unsigned-byte 8)))
  (sb-thread:with-mutex ((session-input-lock session))
    (let ((count (length bytes)))
      (when (or (> (+ (session-input-pending session) count) *input-queue-limit*)
                (and (not *enqueueing-response*)
                     (nerimux/terminal:screen-response-queue (session-screen session))))
        (error 'input-backpressure :operation :input
               :pending (session-input-pending session) :requested count
               :detail "Pending PTY input queue is full; retry after draining"))
      (when (plusp count)
        (let ((entry (list (copy-seq bytes))))
          (if (session-input-tail session)
              (setf (cdr (session-input-tail session)) entry)
              (setf (session-input-head session) entry))
          (setf (session-input-tail session) entry)
          (incf (session-input-pending session) count)
          (lispterm.trace:trace-event :input-enqueue :bytes count
            :response-p *enqueueing-response*)))
      count)))

(defun session-flush-input (session &key (max-writes 1) (max-bytes 4096))
  "Drain bounded nonblocking prefixes. Return bytes accepted and drain status.
A zero write ends this attempt immediately; a positive partial write may retry."
  (sb-thread:with-mutex ((session-input-lock session))
    (let ((total 0))
      (dotimes (attempt max-writes)
        (declare (ignorable attempt))
        (unless (session-input-head session)
          (return-from session-flush-input (values total :empty)))
        (when (>= total max-bytes)
          (return-from session-flush-input (values total :budget)))
        (let* ((bytes (car (session-input-head session)))
               (offset (session-input-offset session))
               (chunk (subseq bytes offset
                              (min (length bytes) (+ offset 4096)
                                   (+ offset (- max-bytes total)))))
               (count (lispterm.pty:pty-write (session-pty session) chunk :timeout 0)))
          (unless (<= 0 count (length chunk))
            (error 'host-error :operation :input :detail "Invalid PTY accepted prefix"))
          (incf (session-input-offset session) count)
          (decf (session-input-pending session) count)
          (incf total count)
          (lispterm.trace:trace-event :pty-write :accepted count :offered (length chunk))
          (when (= (session-input-offset session) (length bytes))
            (setf (session-input-head session) (cdr (session-input-head session))
                  (session-input-offset session) 0)
            (unless (session-input-head session) (setf (session-input-tail session) nil)))
          (when (zerop count)
            (return-from session-flush-input (values total :blocked)))))
      (values total (if (session-input-head session) :budget :empty)))))

(defun session-queue-responses (session)
  ;; Keep engine replies until the complete batch fits. Stop reading more output
  ;; while backpressured, bounding the unqueued batch to one PTY read's replies.
  (sb-thread:with-mutex ((session-lock session))
    (let* ((screen (session-screen session))
           (replies (reverse (nerimux/terminal:screen-response-queue screen))))
      (when replies
        (let ((count (loop for reply in replies sum (length (lispterm.engine:reply-octets reply)))))
          (sb-thread:with-mutex ((session-input-lock session))
            (when (> (+ count (session-input-pending session)) *input-queue-limit*)
              (return-from session-queue-responses nil))))
        (let ((*enqueueing-response* t))
          (dolist (reply replies) (session-write session (lispterm.engine:reply-octets reply))))
        (setf (nerimux/terminal:screen-response-queue screen) nil)))
    t))

(defun session-reported-grid (session)
  "Return actual rows and columns. Call with SESSION-LOCK held."
  (let ((grid (session-x11-grid session)) (screen (session-screen session)))
    (if grid (values (car grid) (cdr grid))
        (values (lispterm.engine:rows screen) (lispterm.engine:columns screen)))))

(defun session-screen-size-p (session rows columns)
  (let ((screen (session-screen session)))
    (and (= rows (lispterm.engine:rows screen)) (= columns (lispterm.engine:columns screen)))))

(defun session-resize-screen (session rows columns)
  "Resize the engine's grid. A paused feed waits for a size the application chose."
  (let* ((screen (session-screen session))
         (move (lispterm.engine:resize screen rows columns
                                       :window-p (not (session-geometry-paused-p session)))))
    (when move (move-view (session-view session) screen move))
    (when (view-search (session-view session))
      (refresh-resized-search (session-view session) screen))))

(defun session-restore-x11-grid (session)
  "Adopt the last grid published by a successful configure. Call under SESSION-LOCK."
  (let ((grid (session-x11-grid session)))
    (when (and grid (not (session-screen-size-p session (car grid) (cdr grid))))
      (session-resize-screen session (car grid) (cdr grid))
      (setf (session-force-frame session) t))))
(defun winsize-pixels (cells cell-pixels)
  ;; Zero means unknown, including an axis not representable by struct winsize.
  (let ((pixels (* cells (or cell-pixels 0))))
    (if (typep pixels '(unsigned-byte 16)) pixels 0)))

(defun session-winsize-pixels (session rows columns)
  (values (winsize-pixels columns (session-cell-width session))
          (winsize-pixels rows (session-cell-height session))))

(defun session-update-winsize (session rows columns)
  ;; Caller holds SESSION-LOCK. Publish only after the single ioctl succeeds.
  (multiple-value-bind (x y) (session-winsize-pixels session rows columns)
    (unless (and (eql rows (session-pty-rows session))
                 (eql columns (session-pty-columns session))
                 (eql x (session-pty-x-pixels session))
                 (eql y (session-pty-y-pixels session)))
      (when (session-pty session)
        (lispterm.pty:pty-resize (session-pty session) rows columns :x-pixels x :y-pixels y))
      (setf (session-pty-rows session) rows (session-pty-columns session) columns
            (session-pty-x-pixels session) x (session-pty-y-pixels session) y))))

(defun session-update-current-winsize (session)
  ;; Never use a requested X11 grid, even when only the cell metrics changed.
  (let ((grid (session-x11-grid session)) (screen (session-screen session)))
    (session-update-winsize session
                            (if grid (car grid) (lispterm.engine:rows screen))
                            (if grid (cdr grid) (lispterm.engine:columns screen)))))

(defun session-report-size (session)
  "Send a pending in-band size report. Call under SESSION-LOCK, with the PTY
window size already updated."
  (let ((grid (session-x11-grid session)))
    (unless (or (session-geometry-paused-p session)
                (and grid (not (session-screen-size-p session (car grid) (cdr grid)))))
      (lispterm.engine:report-size-change (session-screen session)))))

(defun session-observe-geometry (session)
  ;; Called under SESSION-LOCK after a feed boundary. Outside attached X11
  ;; the engine has already resized its grid.
  (let* ((screen (session-screen session))
         (generation (nerimux/terminal/types:screen-geometry-generation screen)))
    (unless (= generation (session-geometry-generation session))
      (let ((rows (if (session-geometry-paused-p session)
                      (nerimux/terminal/types:screen-geometry-rows screen)
                      (lispterm.engine:rows screen)))
            (columns (if (session-geometry-paused-p session)
                         (nerimux/terminal/types:screen-geometry-columns screen)
                         (lispterm.engine:columns screen))))
        (unless (session-x11-grid session)
          (session-update-winsize session rows columns))
        (setf (session-geometry-generation session) generation
              (session-geometry-intent session) (list generation rows columns)
              (session-force-frame session) t)))))

(defun session-observe-reset (session)
  "A reset of the terminal also drops the text being composed. Call under SESSION-LOCK."
  (let ((generation (lispterm.engine:reset-generation (session-screen session))))
    (unless (= generation (session-reset-generation session))
      (setf (session-reset-generation session) generation)
      (when (shiftf (view-preedit (session-view session)) nil)
        (setf (session-input-method-reset-p session) t)))))

(defparameter *read-slice* 1/125
  "Seconds of a turn of the window owner that go to feeding output before it sees to
input and the window again.")
(defparameter *feed-piece* 512
  "Octets fed between two looks at the clock. A slice ends at most one piece late, and
some output takes the engine tens of milliseconds for each thousand octets.")
(defparameter *most-read* 65536
  "The most octets asked of the PTY at once.")
(defparameter *least-read* 1024
  "The fewest octets asked of the PTY at once. A read that brings as many as were asked
for is followed by another in the same slice: the program writes faster than it is read.")
(defparameter *read-clock* #'get-internal-real-time)

(defun session-feed-slice (session bytes start deadline)
  "Feed BYTES from START in pieces until they end, a deferred resize pauses them or
DEADLINE passes. Return where the next octet is and whether a resize paused them.
Call under SESSION-LOCK."
  (let ((screen (session-screen session)) (end (length bytes))
        (defer-p (not (null (session-x11-grid session)))))
    (call-with-view-kept (session-view session) screen
      (lambda ()
        (loop with next = start
              do (multiple-value-bind (reached paused-p)
                     (lispterm.engine:feed screen bytes :start next
                                                        :end (min end (+ next *feed-piece*))
                                                        :defer-geometry defer-p)
                   (setf next reached)
                   (when (or paused-p (= next end) (>= (funcall *read-clock*) deadline))
                     (return (values next paused-p)))))))))

(defun session-read-output (session)
  "Drain input, then feed output for one slice of time: the saved suffix of an earlier
read first, then PTY reads for as long as each is large. Return the bytes first
fed, or :EOF or NIL when there were none."
  (session-flush-input session)
  (unless (session-queue-responses session) (return-from session-read-output nil))
  (let ((pty (session-pty session)) (result nil) (fed 0)
        (deadline (+ (funcall *read-clock*) (* *read-slice* internal-time-units-per-second))))
    (loop
      (let* ((saved (session-output-bytes session))
             (bytes (unless (session-geometry-paused-p session)
                      (or saved
                          (let ((bytes (let ((lispterm.pty:*read-size* (session-read-size session)))
                                         (lispterm.pty:pty-read pty :timeout 0))))
                            (when (vectorp bytes)
                              (lispterm.trace:trace-event :pty-read :bytes (length bytes)))
                            bytes))))
             (process (lispterm.pty:pty-process pty))
             (process-state (and process (lispterm.pty:process-poll process))))
        (sb-thread:with-mutex ((session-lock session))
          (setf (session-process-state session) process-state)
          (cond ((eq bytes :eof)
                 (setf (session-transport-state session)
                       (if process :hangup :waiting-for-slave)))
                (bytes
                 (setf (session-transport-state session) :open)
                 (unless saved (incf (session-bytes-received session) (length bytes)))
                 (let ((start (session-output-offset session)))
                   (multiple-value-bind (next paused-p)
                       (session-feed-slice session bytes start deadline)
                     (setf (session-geometry-paused-p session) paused-p
                           (session-output-bytes session) (and (< next (length bytes)) bytes)
                           (session-output-offset session) (if (session-output-bytes session) next 0))
                     (incf fed (- next start))
                     (lispterm.trace:trace-event :feed-done :bytes (- next start)
                       :screen (session-screen session))))
                 (session-observe-geometry session)
                 (session-observe-reset session)
                 (session-take-signals session)
                 (setf (nerimux/terminal:screen-passthrough-queue (session-screen session)) nil
                       (nerimux/terminal:screen-clipboard-queue (session-screen session)) nil
                       (nerimux/terminal:screen-notification-queue (session-screen session)) nil))))
        (unless (vectorp result) (setf result bytes))
        (let* ((size (session-read-size session))
               (full-p (and (vectorp bytes) (>= (length bytes) size)))
               (left-p (and (session-output-bytes session) t))
               (time-p (< (funcall *read-clock*) deadline)))
          ;; Ask for no more than a slice feeds, so that what is read but not yet shown
          ;; stays a matter of milliseconds whatever the speed of the engine.
          (cond ((and left-p (not (session-geometry-paused-p session)))
                 (setf (session-read-size session)
                       (max *least-read* (min fed *most-read*))))
                ((and full-p time-p)
                 (setf (session-read-size session) (min *most-read* (* 2 size)))))
          (unless (and (session-queue-responses session) full-p time-p (not left-p)
                       (not (session-geometry-paused-p session)))
            (return result)))))))


(defun session-resize (session rows columns &key x11-configure-p)
  ;; Bound allocations from compositor or client supplied geometry.
  (unless (and (typep rows '(integer 1 300)) (typep columns '(integer 1 500)))
    (error 'host-error :operation :resize :detail "Grid exceeds 500 columns or 300 rows"))
  (sb-thread:with-mutex ((session-lock session))
    (cond (x11-configure-p
           (session-update-winsize session rows columns)
           (setf (session-x11-grid session) (cons rows columns))
           (session-restore-x11-grid session))
          ((not (session-x11-grid session))
           (session-update-winsize session rows columns)
           (session-resize-screen session rows columns)))
    (session-report-size session)
    (setf (session-force-frame session) t)))

(defparameter *pointer-clock* #'get-internal-real-time)

(defun session-now () (/ (funcall *pointer-clock*) internal-time-units-per-second))

(defun session-setting (session setting)
  (lispterm.engine:profile-setting (lispterm.engine:profile (session-screen session)) setting))

;;; Pasting

(defparameter *paste-end-markers*
  (list (format nil "~C[201~~" #\Esc) (format nil "~C201~~" (code-char #x9b))))

(defun without-paste-end (text)
  "TEXT without the sequences that end a bracketed paste, or any that would be left where
one was taken out."
  (let ((out (make-array (length text) :element-type 'character :fill-pointer 0)))
    (loop for char across text
          do (vector-push char out)
             (loop for marker in *paste-end-markers*
                   for start = (- (length out) (length marker))
                   when (and (>= start 0) (string= marker out :start2 start))
                     do (setf (fill-pointer out) start)))
    (coerce out 'simple-string)))

(defun paste-control-p (char)
  "The controls xterm does not paste: NUL, EOT, ENQ, BS, ESC and DEL."
  (member (char-code char) '(0 4 5 8 27 127)))

(defun pasted-text (text bracketed-p controls-p)
  "What is sent for a paste of TEXT. CONTROLS-P keeps its control characters."
  (let ((text (if bracketed-p (without-paste-end text) text)))
    (unless controls-p (setf text (substitute-if #\Space #'paste-control-p text)))
    (if bracketed-p (format nil "~c[200~~~a~c[201~~" #\Esc text #\Esc) text)))

(defun session-paste (session text)
  "Send TEXT as pasted input, or add it to the pattern of a search. Call under SESSION-LOCK."
  (unless (session-search-takes-text session text)
    (session-write session
      (utf8 (pasted-text text (lispterm.engine:bracketed-paste-p (session-screen session))
                         (session-setting session :allow-paste-controls))))))

;;; Programs the window starts

(defparameter *maximum-waiting-programs* 16)

(defun session-start (session argv &optional directory)
  "Have the window owner start ARGV, unless it is empty. Call under SESSION-LOCK."
  (when (and argv (< (length (session-programs session)) *maximum-waiting-programs*))
    (setf (session-programs session)
          (append (session-programs session) (list (cons argv directory))))))

(defun session-open-uri (session uri)
  (let ((command (window-option :link-command)))
    (when command (session-start session (append command (list uri))))))

(defun session-open-link (session)
  "Open the link at the cursor of selection mode, or under the pointer."
  (let* ((view (session-view session)) (screen (session-screen session))
         (uri (link-at view screen (or (keyboard-point view screen) (pointer-point view screen)))))
    (when uri (session-open-uri session uri))))

(defun session-directory (session)
  "The directory OSC 7 last named, if it is on this machine and exists, or NIL."
  (multiple-value-bind (path host) (lispterm.engine:working-directory (session-screen session))
    (and (local-host-p host) (native-directory path))))

(defun session-open-window (session)
  (session-start session (new-window-command) (session-directory session)))

;;; What the application signals: the bell and notifications

(defun session-ring (session)
  (when (and (session-setting session :bell-is-urgent) (not (session-focused-p session))
             (not (eq :shown (session-attention session))))
    (setf (session-attention session) :wanted))
  (when (session-setting session :visual-bell) (setf (session-flash-wanted-p session) t))
  (let ((command (window-option :bell-command)))
    (when (and command (allow-p (session-bell-allowance session) (session-now)))
      (session-start session command))))

(defun notification-due-p (session notification)
  "Whether NOTIFICATION is to be shown while the window is as it is."
  (ecase (getf notification :when)
    ((nil :always) t)
    (:unfocused (not (session-focused-p session)))
    (:invisible (and (not (session-focused-p session))
                     (not (eq :open (nerimux/terminal:screen-window-state
                                     (session-screen session))))))))

(defun session-take-signals (session)
  "Act on the bell and on what is to be done about notifications since the last call.
Call under SESSION-LOCK."
  (let ((screen (session-screen session)))
    (when (lispterm.engine:consume-bell screen) (session-ring session))
    (dolist (entry (lispterm.engine:take-notifications screen))
      (when (or (eq :close (first entry))
                (and (notification-due-p session entry)
                     (allow-p (session-notification-allowance session) (session-now))))
        (setf (session-notifications session)
              (append (session-notifications session) (list entry)))))))

(defun find-shown-notification (session id)
  (find id (session-shown-notifications session) :key #'shown-notification-id :test #'equal))

(defun session-update-live-notifications (session)
  (setf (lispterm.engine:live-notifications (session-screen session))
        (mapcar #'shown-notification-id (session-shown-notifications session))))

(defun session-show-notification (session notification)
  "Show NOTIFICATION, in place of one with the same identifier that is still shown."
  (let* ((notifier (notifier)) (id (getf notification :show))
         (old (and id (find-shown-notification session id)))
         (follow-p (and id (eq notifier :notify-send)
                        (or old (< (length (session-shown-notifications session))
                                   *maximum-shown-notifications*)))))
    (when notifier
      (let ((process (start-program
                      (if follow-p
                          (notification-command notifier notification :follow-p t
                                                :replace (and old (desktop-number old)))
                          (notification-command notifier notification))
                      :output-p follow-p)))
        (sb-thread:with-mutex ((session-lock session))
          (cond (follow-p
                 ;; The process that waits for the old one learns nothing more.
                 (when old (forget-shown-notification session old))
                 (setf (session-shown-notifications session)
                       (append (session-shown-notifications session)
                               (list (make-shown-notification
                                      :id id :process process
                                      :report-p (getf notification :report-p)
                                      :close-report-p (getf notification :close-report-p)))))
                 (session-update-live-notifications session))
                (t (push process (session-processes session)))))))))

(defun forget-shown-notification (session shown)
  (setf (session-shown-notifications session) (remove shown (session-shown-notifications session)))
  ; mallet:suppress no-ignore-errors -- a stream already broken needs no closing
  (ignore-errors (cl:close (sb-ext:process-output (shown-notification-process shown))))
  (when (sb-ext:process-alive-p (shown-notification-process shown))
    ; mallet:suppress no-ignore-errors -- the process may have ended since it was asked
    (ignore-errors (sb-ext:process-kill (shown-notification-process shown) sb-posix:sigterm))
    (push (shown-notification-process shown) (session-processes session)))
  (session-update-live-notifications session))

(defun session-follow-notifications (session)
  "Report to the application which notifications it asked about were activated or closed.
Call under SESSION-LOCK."
  (dolist (shown (session-shown-notifications session))
    (let ((ended-p (not (sb-ext:process-alive-p (shown-notification-process shown))))
          (screen (session-screen session)) (id (shown-notification-id shown)))
      (read-shown-notification shown)
      (when ended-p
        (when (desktop-number shown)
          (when (and (shown-notification-report-p shown) (rest (shown-notification-lines shown)))
            (lispterm.engine:report-notification-activated screen id))
          (when (shown-notification-close-report-p shown)
            (lispterm.engine:report-notification-closed screen id)))
        (forget-shown-notification session shown)))))

(defun session-serve-programs (session report-error)
  "Start the programs and show the notifications that wait, and let go of those that have
ended. REPORT-ERROR is called with the condition when one cannot be started. Only the
window owner calls this, without SESSION-LOCK."
  (when (or (session-programs session) (session-notifications session)
            (session-processes session) (session-shown-notifications session))
    (multiple-value-bind (programs notifications)
        (sb-thread:with-mutex ((session-lock session))
          (session-follow-notifications session)
          (setf (session-processes session)
                (remove-if-not #'sb-ext:process-alive-p (session-processes session)))
          (values (shiftf (session-programs session) '())
                  (shiftf (session-notifications session) '())))
      (flet ((attempt (function)
               (handler-case (funcall function)
                 (error (condition) (funcall report-error condition)))))
        (loop for (argv . directory) in programs
              do (attempt (lambda ()
                            (let ((process (start-program argv :directory directory)))
                              (push process (session-processes session))))))
        (dolist (entry notifications)
          (attempt (lambda ()
                     (if (eq :close (first entry))
                         (let ((shown (find-shown-notification session (second entry))))
                           (when shown (close-shown-notification shown)))
                         (session-show-notification session entry)))))))))

(defun session-paste-selection (session selection)
  "Paste SELECTION, :PRIMARY or :CLIPBOARD, at once if this window owns it."
  (let* ((screen (session-screen session))
         (text (lispterm.engine:owned-selection screen selection)))
    (if text (session-paste session text)
        (lispterm.engine:request-selection screen selection :paste))))

(defun session-select (session event)
  "Use a mouse event no tracking mode claims: the left button selects,
a rectangle with Control, or opens a link when clicked with Control, the middle one
pastes and the wheel scrolls through the scrollback, or sends cursor keys in mode 1007."
  (let* ((view (session-view session)) (screen (session-screen session))
         (action (ltd:mouse-event-action event)) (button (ltd:mouse-event-button event))
         (selection (view-selection view))
         (point (view-point view screen (ltd:mouse-event-x event) (ltd:mouse-event-y event)
                            (session-cell-width session) (session-cell-height session)
                            (if (eq action :press)
                                (member :control (ltd:mouse-event-modifiers event))
                                (and selection (selection-block-p selection)))))
         (now (session-now)))
    (cond ((and (view-scrollbar-p view)
                (drag-scrollbar view screen event (session-cell-width session)
                                (session-cell-height session))))
          ((eq action :motion)
           (when (view-dragging-p view) (drag-selection view screen point)))
          ((and (eq action :press) (eql button 1))
           (setf (view-pressed-link view)
                 (let ((uri (view-link view screen))) (and uri (cons point uri))))
           (begin-selection view screen point now
                            (member :control (ltd:mouse-event-modifiers event))))
          ((and (eq action :release) (eql button 1) (view-dragging-p view))
           (let ((text (end-selection view screen point now))
                 (link (shiftf (view-pressed-link view) nil)))
             (cond (text (lispterm.engine:own-selection screen :primary text))
                   ((and link (equal point (car link))) (session-open-uri session (cdr link))))))
          ((and (eq action :release) (eql button 2)) (session-paste-selection session :primary))
          ((and (eq action :press) (wheel-lines button)
                (lispterm.engine:wheel-sends-keys-p screen)
                (not (or (view-keyboard-cursor view) (view-search view))))
           (let ((key (if (plusp (wheel-lines button)) :up :down)))
             (loop repeat (abs (wheel-lines button))
                   do (session-write session (lispterm.engine:encode-key-event screen key)))))
          ((and (eq action :press) (wheel-lines button))
           (scroll-view-and-cursor view screen (wheel-lines button))))))

(defun session-note-modifiers (session modifiers)
  "With Control held a click opens a link, and with Shift as well where the application
has the mouse."
  (setf (view-pointing-p (session-view session))
        (and (member :control modifiers)
             (or (member :shift modifiers)
                 (not (lispterm.engine:mouse-tracking-p (session-screen session))))
             t)))

(defun session-report-mouse (session event)
  "Report EVENT if a mouse tracking mode claims it, and return whether one does."
  (let ((screen (session-screen session))
        (cell-width (session-cell-width session))
        (cell-height (session-cell-height session)))
    (flet ((inside (pixel cells cell-pixels)
             (max 0 (min pixel (1- (* cells cell-pixels))))))
      (let ((x (inside (ltd:mouse-event-x event) (lispterm.engine:columns screen) cell-width))
            (y (inside (ltd:mouse-event-y event) (lispterm.engine:rows screen) cell-height)))
        (setf x (logical-pixel-x screen x (floor y cell-height) cell-width))
        (multiple-value-bind (report claimed-p)
            (lispterm.engine:report-mouse-event screen
              (ltd:mouse-event-action event) (ltd:mouse-event-button event)
              (floor x cell-width) (floor y cell-height) x y
              (ltd:mouse-event-modifiers event))
          (when report (session-write session report))
          claimed-p)))))

(defun session-mouse-event (session event)
  "Send EVENT to the application if a mouse tracking mode claims it, and otherwise
use it here. A drag that began here stays here until its button goes up, and a
search keeps all of them."
  (sb-thread:with-mutex ((session-lock session))
    (when (and (session-cell-width session) (session-cell-height session))
      (note-pointer (session-view session) (session-screen session)
                    (ltd:mouse-event-x event) (ltd:mouse-event-y event)
                    (session-cell-width session) (session-cell-height session))
      (session-note-modifiers session (ltd:mouse-event-modifiers event))
      (when (or (view-search (session-view session))
                (and (or (view-dragging-p (session-view session))
                         (view-scrollbar-grip (session-view session)))
                     (member (ltd:mouse-event-button event) '(nil 1)))
                (not (session-report-mouse session event)))
        (session-select session event)))))

(defun session-copy (session)
  "Copy the selected text to the clipboard, and return whether there is any."
  (let* ((screen (session-screen session))
         (text (view-selected-text (session-view session) screen)))
    (when text
      (lispterm.engine:own-selection screen :clipboard text)
      t)))

(defun session-scroll (session unit direction)
  "Scroll by UNIT, back when DIRECTION is 1 and forward when it is -1."
  (let ((view (session-view session)) (screen (session-screen session)))
    (scroll-view-and-cursor view screen (* direction (scroll-distance screen unit)))))

(defun session-scroll-to-prompt (session direction)
  (scroll-to-prompt (session-view session) (session-screen session) direction))

(defun session-select-last-output (session)
  "Select the output of the last command, and own the primary selection with it."
  (let ((text (select-last-output (session-view session) (session-screen session))))
    (when text (lispterm.engine:own-selection (session-screen session) :primary text))))

(defun session-change-font-size (session direction)
  "Have the window draw its font larger, smaller or as at first."
  (push direction (session-font-changes session)))

(defun session-toggle-selection-mode (session)
  (let ((view (session-view session)))
    (cond ((view-search view) (session-accept-search session))
          ((view-keyboard-cursor view) (end-keyboard-selection view))
          (t (begin-keyboard-selection view (session-screen session))))))

(defun session-leave-selection-mode (session)
  (end-keyboard-selection (session-view session)))

(defun session-copy-and-leave (session)
  (when (session-copy session) (session-leave-selection-mode session)))

(defun session-move-keyboard-cursor (session motion)
  (move-keyboard-cursor (session-view session) (session-screen session) motion))

(defun session-toggle-keyboard-selection (session unit)
  (toggle-keyboard-selection (session-view session) (session-screen session) unit))

(defun session-key-command (session event)
  "The command of a key the window keeps, or NIL. While the keyboard selects, the
window keeps every key but the modifiers, though most do nothing. The prompt of a
search keeps the modifiers too."
  (let ((selecting-p (view-keyboard-cursor (session-view session)))
        (searching-p (view-search (session-view session)))
        (profile (lispterm.engine:profile (session-screen session))))
    (or (and searching-p (search-command event))
        (and selecting-p (selection-mode-command event))
        (action-command
         (key-action event (lispterm.engine:profile-setting profile :scrollback-keys)
                     (lispterm.engine:profile-setting profile :default-keys)))
        (and (or searching-p
                 (and selecting-p (not (ltd:key-modifier (ltd:key-event-key event)))))
             '(nil identity)))))

(defun session-claim-key (session event)
  "Do what the window does with a key it keeps, and return whether it keeps it. The
repeats and the release of a key go where its press went."
  (let* ((view (session-view session)) (key (ltd:key-event-key event))
         (claim (assoc key (view-claimed-keys view))))
    (flet ((forget () (setf (view-claimed-keys view) (remove claim (view-claimed-keys view)))))
      (ecase (ltd:key-event-action event)
        (:release (when claim (forget) t))
        (:repeat (cond (claim (when (cdr claim) (funcall (cdr claim))) t)
                       (t (or (view-search view)
                              (and (view-keyboard-cursor view) (not (ltd:key-modifier key)))))))
        (:press
         (when claim (forget))
         (let ((command (session-key-command session event)))
           (when command
             (destructuring-bind (repeats-p function &rest arguments) command
               (flet ((run () (apply function session arguments)))
                 (push (cons key (and repeats-p #'run)) (view-claimed-keys view))
                 (run)))
             t)))))))

(defun session-return-to-bottom (session)
  "Follow the bottom again after something was typed, where the profile says so."
  (when (session-setting session :scroll-on-key)
    (setf (view-top (session-view session)) nil)))

(defun session-type-text (session text)
  "Send TEXT, which no key stands for, as typed. It goes where keys go: to the prompt of
a search, and nowhere while the keyboard selects. Call under SESSION-LOCK."
  (setf (view-preedit (session-view session)) nil)
  (unless (or (session-search-takes-text session text)
              (view-keyboard-cursor (session-view session)))
    (let ((bytes (lispterm.engine:encode-text (session-screen session) text)))
      (when bytes
        (session-write session bytes)
        (session-return-to-bottom session)))))

(defun session-compose-text (session event)
  "Show the text of the PREEDIT-EVENT EVENT as being composed. Call under SESSION-LOCK."
  (let ((composing-p (string/= "" (ltd:preedit-event-text event))))
    (setf (view-preedit (session-view session)) (and composing-p event))
    (when (and composing-p (not (view-search (session-view session)))
               (not (view-keyboard-cursor (session-view session))))
      (session-return-to-bottom session))))

(defun session-key-event (session event)
  "Act on a key the window keeps, or send the application what the key gives. Call
under SESSION-LOCK."
  (let ((screen (session-screen session)) (key (ltd:key-event-key event)) (action (ltd:key-event-action event)))
    (unless (session-claim-key session event)
      (let ((bytes (lispterm.engine:encode-key-event screen key
                     :modifiers (ltd:key-event-modifiers event)
                     :text (ltd:key-event-text event)
                     :shifted-key (ltd:key-event-shifted-key event)
                     :base-key (ltd:key-event-base-key event)
                     :action action)))
        (when bytes
          (session-write session bytes)
          (when (and (not (eq action :release)) (not (ltd:key-modifier key)))
            (session-return-to-bottom session)))))))

(defun session-event (session event)
  (typecase event
    (ltd:resize-event
     (session-resize session (ltd:resize-event-rows event) (ltd:resize-event-columns event)))
    (ltd:key-event
     (sb-thread:with-mutex ((session-lock session))
       (session-note-modifiers session (ltd:key-event-modifiers event))
       (session-key-event session event)))
    (ltd:mouse-event (session-mouse-event session event))
    (ltd:text-event
     (sb-thread:with-mutex ((session-lock session))
       (session-type-text session (ltd:text-event-text event))))
    (ltd:preedit-event
     (sb-thread:with-mutex ((session-lock session)) (session-compose-text session event)))
    (ltd:paste-event
     (sb-thread:with-mutex ((session-lock session))
       (session-paste session (ltd:paste-event-text event))))
    (ltd:focus-event
     (sb-thread:with-mutex ((session-lock session))
       ;; The release of a key held now goes to another window.
       (setf (view-claimed-keys (session-view session)) nil
             (view-pointing-p (session-view session)) nil
             (session-focused-p session) (and (ltd:focus-event-focused-p event) t))
       (unless (session-focused-p session) (setf (view-preedit (session-view session)) nil))
       (when (session-focused-p session)
         (setf (session-attention session)
               (and (eq :shown (session-attention session)) :withdrawn)))
       (when (nerimux/terminal/types:screen-focus-events (session-screen session))
         (session-write session (utf8 (format nil "~c[~a" #\Esc
                           (if (ltd:focus-event-focused-p event) "I" "O")))))))
    (ltd:selection-event
     (let ((token (ltd:selection-event-token event)) (text (ltd:selection-event-text event)))
       (sb-thread:with-mutex ((session-lock session))
         (if (eq token :paste)
             (when text (session-paste session text))
             (lispterm.engine:answer-selection-read (session-screen session) token text)))))
    (ltd:selection-lost-event
     (sb-thread:with-mutex ((session-lock session))
       (lispterm.engine:release-selection (session-screen session)
                                          (ltd:selection-lost-event-selection event))
       (when (and (eq :primary (ltd:selection-lost-event-selection event))
                  (not (view-dragging-p (session-view session)))
                  (not (view-keyboard-cursor (session-view session)))
                  (not (view-search (session-view session))))
         (setf (view-selection (session-view session)) nil))))))
