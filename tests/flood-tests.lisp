;;;; Output floods: the bounded read slice, frame pacing, and the fast paths of a frame
;;;; against the plain definitions they replace. Device boundaries are simulated and
;;;; time is virtual, except where a real PTY is read.
(defpackage #:lispterm.flood.tests (:use #:cl) (:export #:run))
(in-package #:lispterm.flood.tests)

(defvar *checks* 0)
(defvar *seed* 0 "The seed of the generated case being checked, printed when it fails.")

(defun check (name value)
  (incf *checks*)
  (unless value (error "Flood check failed: ~S (seed ~D)" name *seed*)))

(defun call-with-functions (bindings thunk)
  "Call THUNK with the functions named in BINDINGS replaced, and put them back."
  (let ((saved (mapcar (lambda (binding) (cons (car binding) (symbol-function (car binding))))
                       bindings)))
    (unwind-protect
         (progn
           (dolist (binding bindings) (setf (symbol-function (car binding)) (cdr binding)))
           (funcall thunk))
      (dolist (binding saved) (setf (symbol-function (car binding)) (cdr binding))))))

(defun ignoring (&rest ignored) (declare (ignore ignored)) nil)

(defmacro for-seeds ((state count) &body body)
  "Run BODY COUNT times, STATE bound to a random state made from *SEED*."
  `(dotimes (case ,count)
     (let* ((*seed* (+ 1000 case)) (,state (sb-ext:seed-random-state *seed*)))
       ,@body)))

(defun pick (state &rest choices)
  (nth (random (length choices) state) choices))

(defun ms (n) (* n (/ internal-time-units-per-second 1000)))

;;; The fast paths of a frame

(defun reference-image-rows (framebuffer width y count stride octets lsb-first-p masks)
  "The octets X11 is sent for COUNT rows, each pixel converted by itself."
  (let ((bytes (make-array (* stride count) :element-type '(unsigned-byte 8) :initial-element 0)))
    (destructuring-bind (alpha red green blue) masks
      (dotimes (dy count bytes)
        (dotimes (x width)
          (let* ((rgb (aref framebuffer (+ x (* (+ y dy) width))))
                 (pixel (logior (if (zerop alpha) 0
                                    (lispterm.display.x11::channel-pixel (ldb (byte 8 24) rgb) alpha))
                                (lispterm.display.x11::channel-pixel (ldb (byte 8 16) rgb) red)
                                (lispterm.display.x11::channel-pixel (ldb (byte 8 8) rgb) green)
                                (lispterm.display.x11::channel-pixel (ldb (byte 8 0) rgb) blue)))
                 (p (+ (* dy stride) (* x octets))))
            (dotimes (i octets)
              (setf (aref bytes (+ p i))
                    (ldb (byte 8 (* 8 (if lsb-first-p i (- octets i 1)))) pixel)))))))))

(defun x11-packing ()
  "Rows packed from tables are those converted pixel by pixel, for any visual."
  (for-seeds (state 400)
    (let* ((format (pick state '(4 (0 #xff0000 #xff00 #xff)) '(4 (#xff000000 #xff0000 #xff00 #xff))
                         '(4 (0 #xff #xff00 #xff0000)) '(3 (0 #xff0000 #xff00 #xff))
                         '(2 (0 #xf800 #x7e0 #x1f)) '(4 (0 #x3ff00000 #xffc00 #x3ff))))
           (octets (first format)) (masks (second format))
           (width (1+ (random 9 state))) (height (1+ (random 5 state)))
           (y (random height state)) (count (- height y))
           (stride (+ (* octets width) (random 4 state)))
           (lsb-first-p (zerop (random 2 state)))
           (framebuffer (make-array (* width height) :element-type '(unsigned-byte 32)))
           (bytes (make-array (* stride count) :element-type '(unsigned-byte 8) :initial-element 0)))
      (dotimes (index (length framebuffer))
        (setf (aref framebuffer index) (random (expt 2 32) state)))
      (apply #'lispterm.display.x11::pack-image-rows framebuffer bytes width y count stride octets
             lsb-first-p (mapcar #'lispterm.display.x11::channel-table masks))
      (check :x11-rows-as-converted-singly
             (equalp bytes (reference-image-rows framebuffer width y count stride octets
                                                 lsb-first-p masks)))))
  (for-seeds (state 300)
    (let* ((height (1+ (random 40 state)))
           (rectangles (loop repeat (1+ (random 5 state))
                             collect (list (random 50 state) (- (random 60 state) 10)
                                           (random 20 state) (random 30 state)))))
      (multiple-value-bind (first end) (lispterm.display.x11::damaged-rows rectangles height)
        (check :damaged-rows-inside-the-window (<= 0 first height))
        (check :damaged-rows-end-inside-the-window (<= 0 end height))
        (check :damaged-rows-cover-every-rectangle
               (loop for (nil y nil rows) in rectangles
                     always (loop for row from (max 0 y) below (min height (+ y rows))
                                  always (and (<= first row) (< row end)))))))))

(defun x11-requests ()
  "The request written for rows of pixels is the one the general encoder writes."
  (for-seeds (state 200)
    (let* ((bytes (make-array (pick state 0 1 3 4 5 64 1000 4099 70000)
                              :element-type '(unsigned-byte 8)))
           (arguments (list (random (expt 2 29) state) (random (expt 2 29) state)
                            (random 4000 state) (random 400 state) (random 3000 state)
                            (pick state 24 32)))
           (first (pick state 1 77 #xffff)))
      (dotimes (index (length bytes)) (setf (aref bytes index) (random 256 state)))
      (flet ((written (writer)
               (uiop:with-temporary-file (:pathname path)
                 (with-open-file (stream path :direction :output :if-exists :supersede
                                              :element-type '(unsigned-byte 8))
                   (let ((client (xclhb:make-client :stream stream)))
                     (setf (xclhb:client-request-sequence-number client) first)
                     (check :request-numbered (eql first (funcall writer client)))
                     (check :request-counted
                            (eql (xclhb:client-request-sequence-number client)
                                 (if (= first #xffff) 0 (1+ first))))))
                 (with-open-file (stream path :element-type '(unsigned-byte 8))
                   (let ((octets (make-array (file-length stream)
                                             :element-type '(unsigned-byte 8))))
                     (read-sequence octets stream)
                     octets)))))
        (destructuring-bind (window gc width height y depth) arguments
          (check :x11-request-as-the-general-encoder
                 (equalp (written (lambda (client)
                                    (lispterm.display.x11::put-image-rows
                                     client window gc width height y depth bytes)))
                         (written (lambda (client)
                                    (xclhb:put-image client 2 window gc width height 0 y 0
                                                     depth bytes))))))))))

(defun shm-copy ()
  "The block copy fills the buffer as the copy of single pixels did."
  (for-seeds (state 300)
    (let* ((width (1+ (random 12 state))) (height (1+ (random 12 state)))
           (scale (1+ (random 3 state)))
           (pixels (make-array (+ (* width height) (random 3 state))
                               :element-type '(unsigned-byte 32)))
           (bw (* width scale)) (bh (* height scale)))
      (dotimes (index (length pixels)) (setf (aref pixels index) (random (expt 2 32) state)))
      (cffi:with-foreign-object (buffer :uint32 (* bw bh))
        (dotimes (index (* bw bh)) (setf (cffi:mem-aref buffer :uint32 index) #xdeadbeef))
        (lispterm.display.wayland::copy-pixels pixels buffer width height scale)
        (check :shm-buffer-as-copied-singly
               (loop for y below bh
                     always (loop for x below bw
                                  always (= (cffi:mem-aref buffer :uint32 (+ x (* y bw)))
                                            (aref pixels (+ (floor x scale)
                                                            (* (floor y scale) width)))))))))))

(defun random-cell (state)
  (let ((wide-p (zerop (random 12 state))))
    (ltd:make-cell
     :char (if wide-p (code-char #x754c)
               (pick state #\A #\g #\_ #\| #\Space #\@ (code-char #x2500) (code-char #x3bb) #\M #\.))
     :width (if wide-p 2 1)
     :fg (and (plusp (random 4 state)) (random #x1000000 state))
     :bg (and (plusp (random 4 state)) (random #x1000000 state))
     :bold (zerop (random 4 state)) :italic (zerop (random 6 state))
     :faint (zerop (random 6 state)) :inverse (zerop (random 5 state))
     :underline (pick state nil nil nil :single :double :curly :dotted :dashed t)
     :underline-color (and (zerop (random 3 state)) (random #x1000000 state))
     :strike (zerop (random 6 state)) :overline (zerop (random 6 state))
     :conceal (zerop (random 12 state)) :blink (zerop (random 8 state)))))

(defun random-grid (state rows columns)
  (let ((grid (make-array (list rows columns))))
    (dotimes (row rows grid)
      (let ((column 0))
        (loop while (< column columns)
              do (let ((cell (random-cell state)))
                   (when (and (= 2 (ltd:cell-width cell)) (= column (1- columns)))
                     (setf cell (ltd:make-cell :char #\x)))
                   (setf (aref grid row column) cell)
                   (incf column)
                   (when (= 2 (ltd:cell-width cell))
                     (setf (aref grid row column)
                           (let ((half (ltd::copy-cell cell)))
                             (setf (ltd:cell-char half) #\Space (ltd:cell-width half) 0)
                             half))
                     (incf column))))))))

(defun offscreen-display (font width height &key general-p)
  "A display that draws with the CPU into memory. With GENERAL-P its framebuffer is not a
simple array, so that every cell takes the general loop."
  (let ((display (ltd::make-display :font font :owner sb-thread:*current-thread*)))
    (ltd::resize-display display width height)
    (when general-p
      (let ((pixels (ltd::display-framebuffer-storage display)))
        (setf (ltd::display-framebuffer-storage display)
              (make-array (length pixels) :element-type '(unsigned-byte 32) :adjustable t
                                          :initial-contents pixels))))
    display))

(defun plain-cells (font)
  "The typed loop for plain cells draws the pixels of the general loop."
  (for-seeds (state 300)
    (let* ((rows (1+ (random 3 state))) (columns (+ 2 (random 6 state)))
           (width (+ (* columns (ltd:font-width font)) (random (ltd:font-width font) state)))
           (height (+ (* rows (ltd:font-height font)) (random (ltd:font-height font) state)))
           (fast (offscreen-display font width height))
           (general (offscreen-display font width height :general-p t)))
      (dotimes (frame 3)
        (let ((grid (random-grid state rows columns))
              (arguments (list :cursor-row (random rows state) :cursor-col (random columns state)
                               :cursor-visible (plusp (random 3 state))
                               :cursor-shape (pick state :block :underline :bar)
                               :cursor-color (and (zerop (random 3 state)) (random #x1000000 state))
                               :reverse-screen (zerop (random 5 state))
                               :blink-phase (plusp (random 3 state)))))
          (apply #'ltd:draw-frame fast grid arguments)
          (apply #'ltd:draw-frame general grid arguments)
          (check :plain-cells-as-the-general-loop
                 (every #'= (ltd::display-framebuffer-storage fast)
                        (ltd::display-framebuffer-storage general))))))))

;;; Reading a real PTY

(defun pty-reads ()
  "A read gathers what the PTY has, up to the size asked for, and loses nothing."
  (let ((pty (lispterm.pty:open-pty :rows 24 :columns 80)) (total 0) (largest 0)
        (state (sb-ext:seed-random-state 7)) (wanted 400000))
    (unwind-protect
         (progn
           (lispterm.pty:spawn-on-pty
            pty (list "/bin/sh" "-c"
                      (format nil "stty raw -echo; head -c ~D /dev/zero | tr '\\0' 'x'" wanted)))
           (loop with deadline = (+ (get-internal-real-time) (* 60 internal-time-units-per-second))
                 while (< total wanted)
                 do (when (> (get-internal-real-time) deadline) (error "PTY read test timed out"))
                    (let* ((size (pick state 1 100 4096 5000 20000 65536 100000))
                           (bytes (let ((lispterm.pty:*read-size* size))
                                    (lispterm.pty:pty-read pty :timeout 1))))
                      (when (vectorp bytes)
                        (check :read-within-the-size-asked (<= 1 (length bytes) size))
                        (check :read-octets-intact (every (lambda (octet) (= octet 120)) bytes))
                        (setf largest (max largest (length bytes)))
                        (incf total (length bytes))
                        ;; Let the program run ahead, so that several reads wait at once.
                        (when (>= size 20000) (sleep .02)))))
           (check :every-octet-read-once (= total wanted))
           (check :one-read-gathers-several (> largest 4096)))
      (lispterm.pty:close-pty pty :terminate t :timeout 1))))

;;; Waiting for the PTY and the display

(defun elapsed (thunk)
  "The value of THUNK and the seconds it took."
  (let ((start (get-internal-real-time)))
    (values (funcall thunk)
            (/ (- (get-internal-real-time) start) internal-time-units-per-second))))

(defun call-with-shell (command thunk)
  "Call THUNK with a PTY on which /bin/sh runs COMMAND."
  (let ((pty (lispterm.pty:open-pty :rows 24 :columns 80)))
    (unwind-protect
         (progn (lispterm.pty:spawn-on-pty pty (list "/bin/sh" "-c" command))
                (funcall thunk pty))
      (lispterm.pty:close-pty pty :terminate t :timeout 1))))

(defun waits ()
  "A wait ends when the PTY or another descriptor has something to read, and not before.
The programs write when they are told to and not after a time, and what is checked is
which waits there were and what ended them: a loaded machine stretches every time, and
the clock of ELAPSED moves a millisecond at a time."
  ;; The program says when it has set the terminal, then writes x once it has read an
  ;; octet: nothing arrives before the test sends one.
  (call-with-shell "stty raw -echo; printf r; dd bs=1 count=1 >/dev/null 2>&1; printf x; sleep 30"
    (lambda (pty)
      (multiple-value-bind (pipe-read pipe-write) (sb-posix:pipe)
        (unwind-protect
             (progn
               (check :program-ready
                      (and (eq :pty (lispterm.pty:pty-wait pty 10))
                           (equalp (lispterm.pty:pty-read pty :timeout 0) (lispterm::utf8 "r"))))
               (multiple-value-bind (woke seconds)
                   (elapsed (lambda () (lispterm.pty:pty-wait pty 1/20 :descriptors (list pipe-read))))
                 (check :nothing-to-read-waits-the-time (and (null woke) (>= seconds 4/100))))
               (lispterm.pty:pty-write pty (lispterm::utf8 "k"))
               (multiple-value-bind (woke seconds)
                   (elapsed (lambda () (lispterm.pty:pty-wait pty 10 :descriptors (list pipe-read))))
                 (check :output-ends-the-wait (and (eq woke :pty) (< seconds 5))))
               (check :output-ends-the-next-wait-at-once
                      (eq :pty (lispterm.pty:pty-wait pty 10)))
               (multiple-value-bind (woke seconds)
                   (elapsed (lambda () (lispterm.pty:pty-wait pty 1/20 :pty-p nil
                                                                    :descriptors (list pipe-read))))
                 (check :unwatched-pty-ends-no-wait (and (null woke) (>= seconds 4/100))))
               (sb-posix:write pipe-write (sb-sys:vector-sap (coerce #(1) '(simple-array (unsigned-byte 8) (*)))) 1)
               (check :descriptor-ends-the-wait
                      (eql pipe-read (lispterm.pty:pty-wait pty 10 :pty-p nil
                                                                  :descriptors (list pipe-read))))
               (check :read-what-ended-the-wait
                      (equalp (lispterm.pty:pty-read pty :timeout 0) (lispterm::utf8 "x"))))
          (sb-posix:close pipe-read) (sb-posix:close pipe-write)))))
  ;; A key that the program echoes once the owner waits: the turn that writes it is
  ;; followed by one wait, which the echo ends, and the next turn feeds the echo. The
  ;; program echoes a key when it has read an octet from a FIFO, and the octet is sent
  ;; as the wait begins. The wait is given 20 seconds.
  (let ((fifo (format nil "~Alispterm-flood-~D-~D.fifo" (namestring (uiop:temporary-directory))
                      (sb-posix:getpid) (random 1000000 (make-random-state t))))
        (fifo-fd nil))
    (sb-posix:mkfifo fifo #o600)
    (unwind-protect
         (call-with-shell
          (format nil "stty raw -echo; exec 3<>'~A'; printf r; ~
                       while :; do dd bs=1 count=1 <&3 >/dev/null 2>&1; dd bs=1 count=1 2>/dev/null; done"
                  fifo)
          (lambda (pty)
            (setf fifo-fd (sb-posix:open fifo sb-posix:o-rdwr))
            (let* ((session (lispterm::make-session pty 6 20))
                   (host (lispterm::%make-host :session session :display nil :state :attached))
                   (schedule (lispterm::make-owner-schedule))
                   (rests '()) (ended '()) (echo-at-wait-p nil)
                   (real-wait (symbol-function 'lispterm.pty:pty-wait))
                   (lispterm::*owner-wait* (lambda (host seconds)
                                             (declare (ignore host))
                                             (when (plusp seconds) (push seconds rests)))))
              (flet ((echo ()
                       (sb-posix:write fifo-fd
                                       (sb-sys:vector-sap
                                        (coerce #(1) '(simple-array (unsigned-byte 8) (*))))
                                       1)))
                (call-with-functions
                 (list (cons 'lispterm.pty:pty-wait
                             (lambda (&rest arguments)
                               (when (shiftf echo-at-wait-p nil) (echo))
                               (let ((woke (apply real-wait arguments)))
                                 (push woke ended)
                                 woke))))
                 (lambda ()
                   (check :echo-program-ready (eq :pty (funcall real-wait pty 10)))
                   (loop repeat 100 until (plusp (lispterm::session-bytes-received session))
                         do (lispterm::owner-iteration host schedule))
                   (check :echo-program-ready-read
                          (= 1 (lispterm::session-bytes-received session)))
                   (dotimes (index 20)
                     (let ((before (lispterm::session-bytes-received session)) (waited 0))
                       (setf ended '() echo-at-wait-p t)
                       (lispterm::session-write session (lispterm::utf8 "k"))
                       (multiple-value-bind (ignored seconds)
                           (elapsed (lambda ()
                                      (loop repeat 10
                                            do (lispterm::owner-iteration host schedule)
                                            until (> (lispterm::session-bytes-received session) before)
                                            do (incf waited) (lispterm::owner-rest host schedule 20))))
                         (declare (ignore ignored))
                         (check :echo-waited-for (= 1 waited))
                         (check :echo-ends-the-wait (and (equal ended '(:pty)) (< seconds 5)))
                         (check :echo-fed-by-the-next-turn
                                (> (lispterm::session-bytes-received session) before)))))
                   (check :echo-never-slept (null rests))
                   ;; While the size of the window is awaited the PTY is not read, and so it
                   ;; ends no wait, whatever it has: the owner rests the whole time it chose
                   ;; and does not look at the PTY.
                   (setf (lispterm::session-geometry-paused-p session) t)
                   (lispterm::session-write session (lispterm::utf8 "k"))
                   (lispterm::owner-iteration host schedule)
                   (echo)
                   (check :paused-pty-has-the-echo (eq :pty (funcall real-wait pty 10)))
                   (setf ended '())
                   (let ((wait (lispterm::owner-iteration host schedule)))
                     (lispterm::owner-rest host schedule wait)
                     (check :paused-pty-ends-no-wait
                            (and (plusp wait) (null ended) (equal rests (list wait)))))
                   (check :paused-pty-still-has-the-echo (eq :pty (funcall real-wait pty 10)))
                   (setf (lispterm::session-geometry-paused-p session) nil)))))))
      (when fifo-fd (sb-posix:close fifo-fd))
      (delete-file fifo)))
  ;; A PTY that has something a turn does not take ends two waits and no more, and a
  ;; PTY at its end none: neither makes the owner spin.
  (call-with-shell "stty raw -echo; printf x; sleep 30"
    (lambda (pty)
      (let* ((session (lispterm::make-session pty 6 20))
             (host (lispterm::%make-host :session session :display nil :state :attached))
             (schedule (lispterm::make-owner-schedule))
             (sleeps 0)
             (lispterm::*owner-wait* (lambda (host seconds)
                                       (declare (ignore host))
                                       (when (plusp seconds) (incf sleeps)))))
        (check :unread-output-arrived (eq :pty (lispterm.pty:pty-wait pty 10)))
        (call-with-functions
         (list (cons 'lispterm::session-read-output #'ignoring))
         (lambda ()
           (dotimes (index 10)
             (lispterm::owner-rest host schedule (lispterm::owner-iteration host schedule)))))
        (check :unread-pty-ends-two-waits (= sleeps 8))
        (lispterm::owner-iteration host schedule)
        (check :output-read-watches-the-pty-again
               (and (plusp (lispterm::session-bytes-received session))
                    (lispterm::owner-schedule-watch-pty-p schedule))))))
  (call-with-shell "exit 0"
    (lambda (pty)
      (let* ((session (lispterm::make-session pty 6 20))
             (host (lispterm::%make-host :session session :display nil :state :attached))
             (schedule (lispterm::make-owner-schedule))
             (sleeps 0) (turns 0) (rested 0)
             (lispterm::*owner-wait* (lambda (host seconds)
                                       (declare (ignore host))
                                       (when (plusp seconds)
                                         (incf sleeps) (incf rested seconds) (sleep seconds)))))
        (check :end-of-the-pty-arrived (eq :pty (lispterm.pty:pty-wait pty 10)))
        (loop repeat 40
              for wait = (lispterm::owner-iteration host schedule)
              while wait
              do (incf turns) (lispterm::owner-rest host schedule wait))
        ;; The time the owner chose to rest, added up, and not the time that passed.
        (when (= turns 40)
          (check :ended-pty-ends-no-wait (and (>= sleeps 38) (>= rested 1/10))))))))

;;; The slice of time that feeds output

(defun random-output (state length)
  "LENGTH octets of text with line ends, colours, cursor movement and erasing."
  (let ((out (make-array length :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (flet ((add (text) (loop for char across text
                             while (< (fill-pointer out) length)
                             do (vector-push (char-code char) out))))
      (loop while (< (fill-pointer out) length)
            do (case (random 12 state)
                 (0 (add (format nil "~C~C" #\Return #\Newline)))
                 (1 (add (format nil "~C[~D;~DH" #\Escape (1+ (random 6 state)) (1+ (random 20 state)))))
                 (2 (add (format nil "~C[~Dm" #\Escape (pick state 0 1 4 7 31 42 93 104))))
                 (3 (add (format nil "~C[~DK" #\Escape (random 3 state))))
                 (4 (add (format nil "~C[~DJ" #\Escape (random 3 state))))
                 (5 (add (format nil "~C[38;2;~D;~D;~Dm" #\Escape (random 256 state)
                                 (random 256 state) (random 256 state))))
                 (t (add (coerce (loop repeat (1+ (random 30 state))
                                       collect (code-char (+ 32 (random 95 state))))
                                 'string))))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun screen-text (screen)
  (with-output-to-string (out)
    (dotimes (row (lispterm.engine:rows screen))
      (dotimes (column (lispterm.engine:columns screen))
        (write-char (lispterm.engine:cell-character (lispterm.engine:cell-at screen row column))
                    out)))
    (format out "~D,~D" (lispterm.engine:cursor-row screen) (lispterm.engine:cursor-column screen))))

(defun make-flood-session (rows columns)
  (let ((session (lispterm::make-session nil rows columns)))
    (setf (lispterm::session-pty session) (lispterm.pty::%make-pty :open-p nil))
    session))

(defun read-slices ()
  "Fed in slices of time from reads of any size, a stream leaves the screen it leaves fed
at once; a slice ends on time; and what is asked of the PTY follows what a slice feeds."
  (for-seeds (state 200)
    (let* ((output (random-output state (+ 2000 (random 30000 state))))
           (session (make-flood-session 6 20))
           (whole (lispterm::make-session nil 6 20))
           (offset 0) (now 0) (piece-cost (ms (pick state 0 0 1 3 9)))
           (pieces-in-call 0) (most-pieces 0) (sizes nil)
           (feed (symbol-function 'lispterm.engine:feed))
           (lispterm::*read-clock* (lambda () now)))
      (lispterm.engine:feed (lispterm::session-screen whole) output)
      (call-with-functions
       (list (cons 'lispterm.pty:pty-read
                   (lambda (pty &key timeout &aux (size lispterm.pty:*read-size*))
                     (declare (ignore pty timeout))
                     (push size sizes)
                     ;; Sometimes the program has written less than is asked for.
                     (let ((count (min (- (length output) offset)
                                       (if (zerop (random 4 state)) (1+ (random size state)) size))))
                       (when (plusp count)
                         (prog1 (subseq output offset (+ offset count)) (incf offset count))))))
             (cons 'lispterm.pty:pty-process #'ignoring)
             (cons 'lispterm.engine:feed
                   (lambda (&rest arguments)
                     (incf pieces-in-call) (incf now piece-cost)
                     (apply feed arguments))))
       (lambda ()
         (loop repeat 100000
               until (and (= offset (length output))
                          (null (lispterm::session-output-bytes session)))
               do (setf pieces-in-call 0)
                  (lispterm::session-read-output session)
                  (setf most-pieces (max most-pieces pieces-in-call))
                  ;; A read the slice could not finish is followed by one of what it fed.
                  (when (lispterm::session-output-bytes session)
                    (check :reads-follow-the-engine
                           (<= (lispterm::session-read-size session)
                               (max lispterm::*least-read*
                                    (* pieces-in-call lispterm::*feed-piece*))))))))
      (check :sliced-stream-all-fed
             (and (= offset (length output)) (null (lispterm::session-output-bytes session))))
      (check :sliced-stream-leaves-the-same-screen
             (string= (screen-text (lispterm::session-screen session))
                      (screen-text (lispterm::session-screen whole))))
      (check :every-octet-counted-once
             (= (length output) (lispterm::session-bytes-received session)))
      (check :reads-within-bounds
             (every (lambda (size) (<= lispterm::*least-read* size lispterm::*most-read*)) sizes))
      (when (plusp piece-cost)
        ;; A slice feeds until its time is over and not one piece longer.
        (check :slice-ends-on-time
               (<= most-pieces (ceiling (* lispterm::*read-slice* internal-time-units-per-second)
                                        piece-cost)))))))

;;; Rows shown again

(defun rich-output (state length)
  "LENGTH octets that scroll, erase, insert and delete, change line sizes, colours, the
palette and the screen that is shown, among text."
  (let ((out (make-array length :element-type '(unsigned-byte 8) :fill-pointer 0))
        (escape (string #\Escape)))
    (flet ((add (control &rest arguments)
             (loop for octet across (lispterm::utf8 (apply #'format nil control arguments))
                   while (< (fill-pointer out) length)
                   do (vector-push octet out))))
      (loop while (< (fill-pointer out) length)
            do (case (random 40 state)
                 ((0 1 2 3) (add "~C~C" #\Return #\Newline))
                 (4 (add "~A[~D;~DH" escape (1+ (random 6 state)) (1+ (random 20 state))))
                 (5 (add "~A[~Dm" escape (pick state 0 1 3 4 5 7 9 31 42 93 104 53)))
                 (6 (add "~A[~DK" escape (random 3 state)))
                 (7 (add "~A[~DJ" escape (random 3 state)))
                 (8 (add "~A[38;2;~D;~D;~Dm" escape (random 256 state) (random 256 state)
                         (random 256 state)))
                 (9 (add "~A[~DS" escape (1+ (random 3 state))))
                 (10 (add "~A[~DT" escape (1+ (random 3 state))))
                 (11 (add "~A[~DL" escape (1+ (random 2 state))))
                 (12 (add "~A[~DM" escape (1+ (random 2 state))))
                 (13 (add "~A[~D@" escape (1+ (random 3 state))))
                 (14 (add "~A[~DP" escape (1+ (random 3 state))))
                 (15 (add "~A[~D;~Dr" escape (1+ (random 3 state)) (+ 4 (random 3 state))))
                 (16 (add "~A[r" escape))
                 (17 (add "~A#~D" escape (pick state 3 4 5 6 6)))
                 (18 (add "~A]4;~D;rgb:~2,'0X/~2,'0X/~2,'0X~A\\" escape (random 16 state)
                          (random 256 state) (random 256 state) (random 256 state) escape))
                 (19 (add "~A]1~D;rgb:~2,'0X/~2,'0X/~2,'0X~A\\" escape (random 2 state)
                          (random 256 state) (random 256 state) (random 256 state) escape))
                 (20 (add "~A[?1049~A" escape (pick state "h" "l")))
                 (21 (add "~A[?5~A" escape (pick state "h" "l")))
                 (22 (add "~AM" escape))
                 (23 (add "~AD" escape))
                 (24 (add "~A" (pick state (string (code-char #x754c)) (string (code-char #x3bb))
                                     (format nil "e~C" (code-char #x301)))))
                 (25 (add "~A[~DX" escape (1+ (random 5 state))))
                 (26 (add "~A[4:~Dm" escape (random 6 state)))
                 (27 (add "~A[10~Dm" escape (random 2 state)))
                 (t (add "~A" (coerce (loop repeat (1+ (random 30 state))
                                           collect (code-char (+ 32 (random 95 state))))
                                     'string))))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun shown-rows (font)
  "Rows shown again from the frame before are the rows a frame made from nothing shows,
and a display that is given them again shows what a display given new cells shows."
  (let ((taken 0))
    (for-seeds (state 300)
      (let* ((rows (+ 2 (random 7 state))) (columns (+ 4 (random 30 state)))
             (screen (lispterm.engine:make-screen :rows rows :columns columns))
             (cache (lispterm::make-row-cache))
             (output (rich-output state (+ 500 (random 6000 state))))
             (offset 0) (again nil) (anew nil))
        (flet ((displays ()
                 (let ((width (* columns (ltd:font-width font)))
                       (height (* rows (ltd:font-height font))))
                   (setf again (offscreen-display font width height)
                         anew (offscreen-display font width height)))))
          (displays)
        (loop while (< offset (length output))
              do (let ((end (min (length output) (+ offset 1 (random (pick state 3 40 400) state)))))
                   (lispterm.engine:feed screen output :start offset :end end)
                   (setf offset end))
                 (when (zerop (random 30 state))
                   (setf rows (+ 2 (random 7 state)) columns (+ 4 (random 30 state)))
                   (lispterm.engine:resize screen rows columns)
                   (displays))
                 (let* ((before (loop for entry across (lispterm::row-cache-rows cache)
                                      when entry
                                        collect (svref (lispterm::cached-row-shown entry) 0)))
                        (kept (let ((lispterm::*row-cache* cache)) (lispterm::screen-grid screen)))
                        (fresh (lispterm::screen-grid screen)))
                   (check :rows-shown-again-are-the-rows-made-anew (equalp kept fresh))
                   (dotimes (row (array-dimension kept 0))
                     (when (member (aref kept row 0) before :test #'eq) (incf taken)))
                   (let ((arguments
                           (list :cursor-row (random rows state) :cursor-col (random columns state)
                                 :cursor-visible (plusp (random 4 state))
                                 :cursor-shape (pick state :block :underline :bar)
                                 :reverse-screen (zerop (random 12 state))
                                 :blink-phase (plusp (random 6 state))
                                 :scrollbar (and (zerop (random 5 state))
                                                 (list (random 50 state) rows (+ rows 50))))))
                     (let ((ltd:*kept-cells-p* t)) (apply #'ltd:draw-frame again kept arguments))
                     (apply #'ltd:draw-frame anew fresh arguments)
                     (check :display-given-rows-again-shows-the-same
                            (every #'= (ltd::display-framebuffer-storage again)
                                   (ltd::display-framebuffer-storage anew)))))))))
    (check :rows-were-shown-again (> taken 10000))))

;;; The window owner under a flood

(defstruct flood
  (now 0) (flooding-p t) (trickle nil) (piece-cost (ms 3)) (frame-cost (ms 5))
  (dirty nil) (draws nil) (events nil) (written nil) (turn-pieces 0))

(defun call-with-owner (flood thunk)
  "Call THUNK with a session, a host and a schedule whose PTY, engine, window and clock
FLOOD stands in for. Feeding a piece and drawing a frame take its virtual time."
  (let* ((session (make-flood-session 6 20))
         (host (lispterm::%make-host :session session :display :fake :state :attached))
         (schedule (lispterm::make-owner-schedule))
         (clock (lambda () (flood-now flood)))
         (lispterm::*owner-clock* clock) (lispterm::*read-clock* clock))
    (call-with-functions
     (list (cons 'lispterm.pty:pty-read
                 (lambda (pty &key timeout &aux (size lispterm.pty:*read-size*))
                   (declare (ignore pty timeout))
                   (cond ((flood-flooding-p flood)
                          (make-array size :element-type '(unsigned-byte 8) :initial-element 120))
                         ((flood-trickle flood)
                          (make-array (flood-trickle flood) :element-type '(unsigned-byte 8)
                                                            :initial-element 120)))))
           (cons 'lispterm.pty:pty-process #'ignoring)
           (cons 'lispterm.pty:pty-resize #'ignoring)
           (cons 'lispterm.pty:pty-write
                 (lambda (pty bytes &key timeout)
                   (declare (ignore pty timeout))
                   (push (cons (flood-now flood) (copy-seq bytes)) (flood-written flood))
                   (length bytes)))
           (cons 'lispterm.engine:feed
                 (lambda (screen octets &key (start 0) (end (length octets)) defer-geometry)
                   (declare (ignore screen defer-geometry))
                   (when (< start end)
                     (incf (flood-turn-pieces flood))
                     (incf (flood-now flood)
                           (if (flood-flooding-p flood) (flood-piece-cost flood) 0))
                     (setf (flood-dirty flood) t))
                   (values end nil)))
           (cons 'lispterm::window-geometry-intent #'ignoring)
           (cons 'lispterm::window-set-cell-metrics #'ignoring)
           (cons 'lispterm::window-publish-state #'ignoring)
           (cons 'ltd:poll-events
                 (lambda (&rest ignored)
                   (declare (ignore ignored))
                   (shiftf (flood-events flood) nil)))
           (cons 'ltd:geometry-tick #'ignoring)
           (cons 'ltd:geometry-status #'ignoring)
           (cons 'ltd:display-metrics #'ignoring)
           (cons 'lispterm::render-session
                 (lambda (session display &key now)
                   (declare (ignore display now))
                   (when (flood-dirty flood)
                     (push (flood-now flood) (flood-draws flood))
                     (incf (flood-now flood) (flood-frame-cost flood))
                     (incf (lispterm::session-frames session))
                     (setf (flood-dirty flood) nil)))))
     (lambda () (funcall thunk session host schedule)))))

(defun turn (flood host schedule)
  "One turn of the owner. An idle turn passes the time it would sleep."
  (setf (flood-turn-pieces flood) 0)
  (let ((wait (lispterm::owner-iteration host schedule)))
    (when (lispterm:host-errors host)
      (error "The owner recorded ~S (seed ~D)" (lispterm:host-errors host) *seed*))
    (check :owner-still-attached (eq :attached (lispterm::host-state-value host)))
    (when (and wait (plusp wait))
      (incf (flood-now flood) (ceiling (* wait internal-time-units-per-second))))
    wait))

(defun gaps (times)
  "The differences between the successive TIMES, given latest first."
  (loop for (later earlier) on times while earlier collect (- later earlier)))

(defun owner-flood ()
  (let ((period (/ internal-time-units-per-second 60))
        (slice (* lispterm::*read-slice* internal-time-units-per-second)))
    ;; A key pressed in the middle of a flood is written in the turn that polls it, and
    ;; a turn is no longer than a slice, a piece and a frame.
    (for-seeds (state 100)
      (let ((flood (make-flood :piece-cost (ms (pick state 1 3 10 25))
                               :frame-cost (ms (pick state 1 5 40)))))
        (call-with-owner flood
          (lambda (session host schedule)
            (declare (ignore session))
            (let ((longest 0))
              (dotimes (index (+ 20 (random 40 state))) (turn flood host schedule))
              (dotimes (index 30)
                (let ((start (flood-now flood)) (key (code-char (+ 97 (mod index 26)))))
                  (setf (flood-events flood) (list (ltd:make-key-event :key key)))
                  (check :turn-returns-at-once-under-flood (eql 0 (turn flood host schedule)))
                  (setf longest (max longest (- (flood-now flood) start)))
                  (check :key-written-in-its-turn
                         (equalp (cdr (first (flood-written flood)))
                                 (lispterm::utf8 (string key))))
                  (check :turn-feeds-at-least-one-piece (plusp (flood-turn-pieces flood)))
                  (check :turn-feeds-for-one-slice
                         (<= (flood-turn-pieces flood)
                             (ceiling slice (flood-piece-cost flood))))))
              (check :turn-no-longer-than-slice-piece-and-frame
                     (<= longest (+ slice (flood-piece-cost flood) (flood-frame-cost flood)))))))))
    ;; Under a flood there is at most one frame for each frame period, drawing takes a
    ;; bounded share of the time, and the flood never goes long without a frame.
    (for-seeds (state 100)
      (let* ((flood (make-flood :piece-cost (ms (pick state 1 3 10))
                                :frame-cost (ms (pick state 1 5 20 60 200))))
             (share lispterm::*flood-frame-share*)
             (gap (* lispterm::*flood-frame-gap* internal-time-units-per-second)))
        (call-with-owner flood
          (lambda (session host schedule)
            (declare (ignore session))
            (dotimes (index 600) (turn flood host schedule))
            (let* ((draws (flood-draws flood)) (gaps (gaps draws))
                   (cost (flood-frame-cost flood)) (turn-time (+ slice (flood-piece-cost flood))))
              (check :frames-drawn-under-flood (> (length draws) 2))
              ;; Deadlines keep their phase, so a late frame may be followed sooner, but
              ;; any N frames take up N periods of the deadlines.
              (check :at-most-one-frame-a-period
                     (let ((times (coerce (reverse draws) 'vector)))
                       (loop for first from 0 below (length times)
                             always (loop for last from (1+ first) below (length times)
                                          always (>= (- (aref times last) (aref times first))
                                                     (* (- last first 1) period))))))
              (check :frame-followed-by-its-hold
                     (every (lambda (between) (>= between (+ cost (min gap (* share cost)))))
                            gaps))
              (check :flood-never-long-without-a-frame
                     (every (lambda (between)
                              (<= between (+ cost (max period (min gap (* share cost)))
                                             turn-time period)))
                            gaps))
              (when (<= (* share cost) gap)
                (check :drawing-takes-a-bounded-share
                       (<= (* (length gaps) cost (1+ share))
                           (- (first draws) (first (last draws)))))))
            ;; When the flood stops, what it left is drawn a frame period later at most.
            (setf (flood-flooding-p flood) nil)
            (let ((stopped (flood-now flood)) (before (length (flood-draws flood))))
              (setf (flood-dirty flood) t)
              (dotimes (index 6) (turn flood host schedule))
              (check :final-state-drawn (not (flood-dirty flood)))
              (check :final-state-drawn-once (= (1+ before) (length (flood-draws flood))))
              (check :final-state-drawn-promptly
                     (<= (- (first (flood-draws flood)) stopped) (+ period (ms 10)))))))))
    ;; Output that takes little time to feed is not a flood: its frames keep their pace.
    (let ((flood (make-flood :flooding-p nil :trickle 100 :frame-cost (ms 5))))
      (call-with-owner flood
        (lambda (session host schedule)
          (declare (ignore session))
          (dotimes (index 400)
            (turn flood host schedule)
            (incf (flood-now flood) (ms 1)))
          (let ((gaps (gaps (flood-draws flood))))
            (check :steady-output-draws (> (length gaps) 10))
            (check :steady-output-keeps-the-frame-rate
                   (every (lambda (between) (<= (- period (ms 1)) between (+ period (ms 7))))
                          gaps))))))))

;;; The frame after a flood

(defun final-frame (font)
  "The frame shown after a flood, most of whose frames were skipped, is the frame a new
window draws of the same output."
  (for-seeds (state 150)
    (let* ((rows 6) (columns 20) (now 0)
           (output (random-output state (+ 3000 (random 20000 state))))
           (offset 0) (draws 0)
           (width (* columns (ltd:font-width font))) (height (* rows (ltd:font-height font)))
           (display (offscreen-display font width height))
           (session (make-flood-session rows columns))
           (host (lispterm::%make-host :session session :display display :state :attached))
           (schedule (lispterm::make-owner-schedule))
           (feed (symbol-function 'lispterm.engine:feed))
           (render (symbol-function 'lispterm::render-session))
           (piece-cost (ms (pick state 2 6 12)))
           (clock (lambda () now))
           (lispterm::*owner-clock* clock) (lispterm::*read-clock* clock))
      (call-with-functions
       (list (cons 'lispterm.pty:pty-read
                   (lambda (pty &key timeout &aux (size lispterm.pty:*read-size*))
                     (declare (ignore pty timeout))
                     (let ((count (min size (- (length output) offset))))
                       (when (plusp count)
                         (prog1 (subseq output offset (+ offset count)) (incf offset count))))))
             (cons 'lispterm.pty:pty-process #'ignoring)
             (cons 'lispterm.pty:pty-resize #'ignoring)
             (cons 'lispterm.pty:pty-write (lambda (pty bytes &key timeout)
                                             (declare (ignore pty timeout)) (length bytes)))
             (cons 'lispterm.engine:feed
                   (lambda (&rest arguments) (incf now piece-cost) (apply feed arguments)))
             (cons 'lispterm::window-geometry-intent #'ignoring)
             (cons 'ltd:present (lambda (display) (setf (ltd::display-damage display) nil)))
             (cons 'ltd:set-title #'ignoring)
             (cons 'ltd:set-icon-name #'ignoring)
             (cons 'lispterm::render-session
                   (lambda (session display &rest ignored)
                     (declare (ignore ignored))
                     (let ((frames (lispterm::session-frames session)))
                       (funcall render session display :now (/ now internal-time-units-per-second))
                       (when (/= frames (lispterm::session-frames session))
                         (incf draws) (incf now (ms 30)))))))
       (lambda ()
         (let ((turns 0))
           (loop repeat 100000
                 until (and (= offset (length output))
                            (null (lispterm::session-output-bytes session)))
                 do (lispterm::owner-iteration host schedule) (incf turns))
           (dotimes (index 4)
             (incf now (ms 20))
             (lispterm::owner-iteration host schedule))
           (when (lispterm:host-errors host)
             (error "The owner recorded ~S (seed ~D)" (lispterm:host-errors host) *seed*))
           (check :flood-skipped-frames (< draws (max 3 (floor turns 2))))
           (let ((fresh (offscreen-display font width height))
                 (whole (lispterm::make-session nil rows columns)))
             (funcall feed (lispterm::session-screen whole) output)
             (funcall render whole fresh :now (/ now internal-time-units-per-second))
             (check :final-frame-is-the-frame-from-scratch
                    (equalp (ltd::display-framebuffer-storage display)
                            (ltd::display-framebuffer-storage fresh))))))))))

(defun run ()
  (let ((font (ltd::load-font nil 16)))
    (x11-packing)
    (x11-requests)
    (shm-copy)
    (plain-cells font)
    (pty-reads)
    (waits)
    (read-slices)
    (shown-rows font)
    (owner-flood)
    (final-frame font))
  (format t "FLOOD PASS: ~D checks~%" *checks*))
