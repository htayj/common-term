;;;; Scrolling back, selecting and pasting in the real window on a private Xvfb:
;;;; the gestures of ttest's xterm-alt-screen/alt-screen/ed-three-erases-saved-lines,
;;;; made with XTEST. The application is a raw-mode child on the session's PTY, and
;;;; what it reads is what is checked. Then links, prompts, new windows and the bell.
;;;; Runs with both renderers and compares them.
(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(defpackage #:lispterm.x11-selection.gate (:use #:cl))
(in-package #:lispterm.x11-selection.gate)

(defvar *display-name*)
(defvar *directory*)
(defvar *host*)
(defvar *window*)
(defvar *application* nil "The stream whose text the child writes to its terminal.")
(defvar *peer* nil "Another client of the display, with selections of its own.")
(defvar *read* 0 "Octets of the child's input already checked.")
(defvar *pictures* nil)
(defvar *checks* 0)
(defvar *failures* 0)

(defun check (label expected actual)
  (incf *checks*)
  (let ((ok (equalp expected actual)))
    (unless ok (incf *failures*))
    (format t "~&(~:[:FAIL~;:ok~] ~S~@[ :expected ~S~]~:[~; :actual ~S~])~%"
            ok label (unless ok expected) (not ok) actual)))

(defun wait-until (predicate &optional (seconds 5))
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        thereis (funcall predicate)
        while (< (get-internal-real-time) deadline) do (sleep .01)))

(defun xdotool (&rest arguments)
  (uiop:run-program (list* "env" (format nil "DISPLAY=~A" *display-name*)
                           (or (uiop:getenv "XDOTOOL") "xdotool")
                           (mapcar #'princ-to-string arguments))
                    :error-output :output))

;;; The application

(defun child-file (name) (namestring (merge-pathnames name *directory*)))

(defun start-host (renderer)
  (setf *read* 0)
  (dolist (name '("output" "input")) (uiop:delete-file-if-exists (child-file name)))
  (uiop:run-program (list "mkfifo" (child-file "output")))
  (setf *host* (lispterm:open
                :backend :x11 :renderer renderer :display-name *display-name*
                :argv (list "/bin/sh" "-c" "stty raw -echo; cat \"$1\" & exec cat > \"$2\"" "child"
                            (child-file "output") (child-file "input")))
        *application* (open (child-file "output") :direction :output :if-exists :append
                                                  :external-format :utf-8)
        *window* (wait-until (lambda ()
                               (getf (getf (lispterm:status *host*) :geometry) :window-id))))
  (xdotool "windowfocus" "--sync" *window*)
  (unless (wait-until (lambda () (probe-file (child-file "input")))) (error "The child did not start")))

(defun stop-host ()
  (when *application* (close *application*) (setf *application* nil))
  (when *host* (lispterm:close *host*) (setf *host* nil)))

(defun esc (control &rest arguments) (format nil "~c~?" #\Esc control arguments))

(defun output (&rest texts)
  (let* ((text (apply #'concatenate 'string texts))
         (target (+ (getf (lispterm:status *host*) :bytes-received)
                    (length (lispterm::utf8 text)))))
    (write-string text *application*)
    (finish-output *application*)
    (unless (wait-until (lambda () (>= (getf (lispterm:status *host*) :bytes-received) target)))
      (error "The terminal did not read the application's output"))))

(defun input-so-far ()
  (with-open-file (stream (child-file "input") :element-type '(unsigned-byte 8))
    (let ((octets (make-array (max 0 (- (file-length stream) *read*)) :element-type '(unsigned-byte 8))))
      (file-position stream *read*)
      (read-sequence octets stream)
      (babel:octets-to-string octets :encoding :utf-8))))

(defun check-input (label expected)
  "The child reads EXPECTED and then, as ttest asks, nothing for 300 ms."
  (wait-until (lambda ()
                (ltd:poll-events *peer*) ; so that it answers a request for its selection
                (>= (length (input-so-far)) (max 1 (length expected))))
              (if (string= expected "") 0 3))
  (sleep .3)
  (let ((input (input-so-far)))
    (incf *read* (length (lispterm::utf8 input)))
    (check label expected input)))

;;; Gestures. Rows and columns are one-based, as in ttest.

(defun cell-position (row column)
  (list (+ (* 8 (1- column)) 4) (+ (* 16 (1- row)) 8)))
(defun move (row column)
  (apply #'xdotool "mousemove" "--window" *window* (cell-position row column)))
(defun drag (row column end-row end-column)
  (move row column) (xdotool "mousedown" 1)
  (move end-row end-column) (xdotool "mouseup" 1))
(defun clicks (count row column)
  (sleep .3)
  (move row column)
  (xdotool "click" "--repeat" count "--delay" 40 1))
(defun middle-click (row column) (move row column) (xdotool "click" 2))
(defun key (name) (xdotool "key" name))
(defun select-and-paste (label expected row column)
  (drag row 1 row column)
  (middle-click 5 1)
  (check-input label expected))

;;; Pictures

(defun window-pixels ()
  "The window's pixels as the X server has them, once no more frames are drawn."
  (let ((frames nil))
    (wait-until (lambda ()
                  (let ((now (getf (lispterm:status *host*) :frames)))
                    (prog1 (eql now frames) (setf frames now) (sleep .05))))))
  (let ((client (lispterm.display.x11::x-state-client (ltd:display-backend-state *peer*))))
    (xclhb:get-image-reply-data
     (xclhb:get-image-sync client 2 *window* 0 0 640 384 #xffffffff))))

(defun picture (name)
  (let ((pixels (window-pixels)))
    (push (cons name pixels) *pictures*)
    pixels))

(defun cell-pixels (pixels row column)
  (loop for y from (* 16 (1- row)) repeat 16
        append (loop for x from (* 8 (1- column)) repeat 8
                     collect (let ((at (* 4 (+ x (* 640 y)))))
                               (loop for byte from at repeat 3 collect (aref pixels byte))))))

(defun inverted-p (plain highlighted row column)
  "Whether the cell has traded its two colours, or its one for the text colour."
  (let* ((before (cell-pixels plain row column)) (after (cell-pixels highlighted row column))
         (pairs (remove-duplicates (mapcar #'cons before after) :test #'equal)))
    (and (every (lambda (pair) (not (equal (car pair) (cdr pair)))) pairs)
         (case (length pairs)
           (1 t)
           (2 (and (equal (car (first pairs)) (cdr (second pairs)))
                   (equal (cdr (first pairs)) (car (second pairs)))))))))

(defun changed-cells (before after)
  (loop for row from 1 to 24
        append (loop for column from 1 to 80
                     unless (equal (cell-pixels before row column) (cell-pixels after row column))
                       collect (list row column))))

;;; The checks

(defun saved-lines-gestures ()
  (output (esc "[?1049l") (esc "[2J") (esc "[r") (esc "[4l") (esc "[1;1H") "OLD" (esc "[2;1H") "LIVE"
          (esc "[3;1H") "GUARD" (esc "[24;1H") (string #\Newline))
  (let ((live (picture :live)))
    (key "shift+Prior")
    (select-and-paste :scrolled-back "OLD" 1 4)
    (let ((scrolled (picture :scrolled-back)))
      (check :scrolled-picture-differs nil (equalp live scrolled)))
    (key "shift+Next")
    (select-and-paste :bottom "LIVE" 1 5)
    (let ((highlighted (picture :highlighted)))
      (check :highlight '((1 1) (1 2) (1 3) (1 4)) (changed-cells live highlighted))
      (check :highlight-is-inverse t
             (loop for column from 1 to 4 always (inverted-p live highlighted 1 column)))))
  (output (esc "[3J"))
  (select-and-paste :screen-kept "GUARD" 2 6)
  (key "shift+Prior")
  (select-and-paste :nothing-saved "LIVE" 1 5)
  (output (esc "[1;1H") (esc "[2K") "NEW" (esc "[24;1H") (string #\Newline))
  (key "shift+Prior")
  (select-and-paste :saved-again "NEW" 1 4)
  (key "shift+Next")
  (select-and-paste :bottom-again "GUARD" 1 6))

(defun fill-scrollback ()
  (output (esc "[3J") (esc "[2J") (esc "[H")
          (format nil "~{word~D some/path~D~^~c~c~}"
                  (loop for (number . more) on (loop for n from 1 to 60 collect n)
                        collect number collect number
                        when more collect #\Return and collect #\Newline))))

(defun scrolling-and-units ()
  (fill-scrollback)
  (let ((bottom (picture :bottom)))
    (key "shift+Prior")
    (clicks 2 1 2)
    (middle-click 5 1)
    (check-input :word-twelve-lines-up "word25")
    (clicks 3 1 2)
    (middle-click 5 1)
    (check-input :line (format nil "word25 some/path25~%"))
    (picture :line-highlighted)
    (output (esc "[24;30H"))
    (clicks 1 3 40)
    (check :output-returned-to-bottom t
           (null (remove 24 (changed-cells bottom (picture :back-at-bottom)) :key #'first))))
  (move 24 7) (xdotool "mousedown" 1)
  (key "shift+Prior") (key "shift+Prior")
  (move 23 1) (xdotool "mouseup" 1)
  (middle-click 5 1)
  (check-input :drag-across-scrolled-view
               (format nil "~{word~D some/path~:*~D~%~}word60"
                       (loop for number from 35 to 59 collect number)))
  (key "shift+Insert")
  (check-input :shift-insert-pastes
               (format nil "~{word~D some/path~:*~D~%~}word60"
                       (loop for number from 35 to 59 collect number)))
  (key "x")
  (check-input :plain-key "x")
  (key "ctrl+Prior")
  (check-input :control-page-up (esc "[5;5~~"))
  (key "shift+Home")
  (check-input :shift-home (esc "[1;2H"))
  (clicks 2 24 2)
  (middle-click 5 1)
  (check-input :key-returned-to-bottom "word60"))

(defun rectangle-and-keyboard-selections ()
  (output (esc "[2J") (esc "[H")
          (format nil "abcdefgh~c~cwide 漢字 text~c~cmore of it" #\Return #\Newline #\Return #\Newline))
  (let ((plain (picture :nothing-selected)))
    (xdotool "keydown" "Control_L")
    (drag 1 3 3 7)
    (xdotool "keyup" "Control_L")
    (let ((rectangle (picture :rectangle)))
      (check :rectangle-cells '((1 3) (1 4) (1 5) (1 6) (2 3) (2 4) (2 5) (2 6) (2 7)
                                (3 3) (3 4) (3 5) (3 6))
             (changed-cells plain rectangle)))
    (middle-click 5 1)
    (check-input :rectangle-text (format nil "cdef~%de 漢~%re o"))
    (key "ctrl+shift+space")
    (picture :keyboard-cursor)
    (dolist (name '("k" "0" "v" "l" "Down" "ctrl+v")) (key name))
    (check :keyboard-rectangle-cells '((2 1) (2 2) (3 1) (3 2))
           (remove 24 (changed-cells plain (picture :keyboard-rectangle)) :key #'first))
    (key "y")
    (check-input :nothing-sent "")
    (key "ctrl+shift+v")
    (check-input :keyboard-rectangle-text (format nil "wi~%mo")))
  (fill-scrollback)
  (clicks 2 24 2)
  (middle-click 5 1)
  (check-input :word-again "word60"))

(defun peer-events (type)
  (let ((found nil))
    (wait-until (lambda ()
                  (setf found (find-if (lambda (event) (typep event type))
                                       (ltd:poll-events *peer* :timeout .02)))))
    found))

(defun other-clients ()
  (ltd:request-selection *peer* :primary :test)
  (check :another-client-reads-it "word60"
         (ltd:selection-event-text (peer-events 'ltd:selection-event)))
  (let ((before (picture :before-losing-selection)))
    (ltd:set-selection *peer* :primary "from elsewhere")
    (ltd:poll-events *peer* :timeout .2)
    (check :highlight-goes-with-the-selection nil (equalp before (picture :selection-lost))))
  (middle-click 5 1)
  (check-input :foreign-paste "from elsewhere")
  (output (esc "[?2004h"))
  (middle-click 5 1)
  (check-input :bracketed-foreign-paste (esc "[200~~from elsewhere~a" (esc "[201~~")))
  (output (esc "[?2004l")))

(defun tracking-and-alternate-screen ()
  (output (esc "[?1000h") (esc "[?1006h"))
  (drag 24 1 24 5)
  (check-input :application-has-the-mouse (format nil "~a~a" (esc "[<0;1;24M") (esc "[<0;5;24m")))
  (xdotool "keydown" "Shift_L")
  (drag 24 1 24 5)
  (middle-click 5 1)
  (xdotool "keyup" "Shift_L")
  (check-input :shift-selects-and-pastes "word")
  (output (esc "[?1000l") (esc "[?1006l") (esc "[?1049h") (esc "[H") "full screen")
  (let ((before (picture :alternate-screen)))
    (key "shift+Prior")
    (check :no-scrollback-there t (equalp before (picture :alternate-screen-scrolled))))
  (check-input :nor-any-bytes "")
  (output (esc "[?1049l")))

(defun osc (text) (format nil "~c]~a~c\\" #\Esc text #\Esc))

(defun recorder (name script)
  "A command that writes what SCRIPT prints to the file NAME, and that file."
  (let ((file (child-file name)))
    (uiop:delete-file-if-exists file)
    (values (list "sh" "-c" (format nil "~A > \"$0.new\" && mv \"$0.new\" \"$0\"" script) file) file)))

(defun recorded (file)
  (wait-until (lambda () (probe-file file)))
  (and (probe-file file) (uiop:read-file-lines file)))

(defun links-and-windows ()
  (output (esc "[H") (esc "[2J") "see https://example.com/page now" (esc "[3;1H")
          (osc "8;;http://osc8.example/") "a link" (osc "8;;") (osc "7;file:///usr") (esc "[10;1H"))
  (move 5 1)
  (let ((plain (picture :no-link)))
    (multiple-value-bind (command file) (recorder "opened" "printf '%s\\n' \"$@\"")
      (setf (getf lispterm::*window-options* :link-command) command)
      (xdotool "keydown" "Control_L")
      (move 1 8)
      (check :link-underlined (loop for column from 5 to 28 collect (list 1 column))
             (changed-cells plain (picture :link-underlined)))
      (xdotool "click" 1)
      (check :link-opened '("https://example.com/page") (recorded file))
      (move 3 3)
      (check :osc-8-link-underlined (loop for column from 1 to 6 collect (list 3 column))
             (changed-cells plain (picture :osc-8-link-underlined)))
      (uiop:delete-file-if-exists file)
      (xdotool "click" 1)
      (check :osc-8-link-opened '("http://osc8.example/") (recorded file))
      (xdotool "keyup" "Control_L")
      (check :underline-goes-with-control nil (changed-cells plain (picture :no-link-again)))))
  (multiple-value-bind (command file) (recorder "window" "pwd")
    (setf (getf lispterm::*window-options* :new-window-command) command)
    (key "ctrl+shift+n")
    (check :new-window-in-the-reported-directory '("/usr") (recorded file)))
  (check-input :links-send-nothing ""))

(defun prompt-keys ()
  (output (esc "[H") (esc "[2J"))
  (dotimes (command 3)
    (output (osc "133;A") "$ " (osc "133;B") (format nil "command ~D" command)
            (format nil "~c~c" #\Return #\Newline) (osc "133;C"))
    (dotimes (line 30) (output (format nil "~D.~D~c~c" command line #\Return #\Newline)))
    (output (osc "133;D")))
  (let ((bottom (picture :newest-output)))
    (key "ctrl+shift+z")
    (key "ctrl+shift+z")
    (picture :previous-prompt)
    (clicks 3 1 1)
    (middle-click 5 1)
    (check-input :prompt-is-on-top (format nil "$ command 1~%"))
    (key "ctrl+shift+x")
    (key "ctrl+shift+x")
    (check-input :prompt-keys-send-nothing "")
    (check :next-prompt-returned-to-the-bottom nil
           (remove 24 (changed-cells bottom (picture :newest-output-again)) :key #'first))))

(defun session () (lispterm::host-session *host*))
(defun peer-client () (lispterm.display.x11::x-state-client (ltd:display-backend-state *peer*)))

(defun urgency-hint-p ()
  (let ((reply (xclhb:get-property-sync (peer-client) 0 *window* xclhb:+atom--wm-hints+
                                        xclhb:+atom--wm-hints+ 0 9)))
    (and (= 32 (xclhb:get-property-reply-format reply))
         (logbitp 0 (aref (xclhb:get-property-reply-value reply) 1)))))

(defun bell ()
  (let* ((client (peer-client)) (requests '())
         (root (xclhb:screen-root (elt (xclhb:setup-roots (xclhb:client-server-information client)) 0)))
         (attention (lispterm.display.x11::atom-id client "_NET_WM_STATE_DEMANDS_ATTENTION"))
         (peer-window (getf (ltd:display-metrics *peer*) :window-id)))
    ;; Stand in for the window manager, which gets SubstructureNotify events of the root.
    (apply #'xclhb:change-window-attributes client root (ash 1 11)
           (append (make-list 11 :initial-element 0) (list (ash 1 19)) (make-list 3 :initial-element 0)))
    (xclhb:set-event-handler client 33
      (lambda (event)
        (let ((data (xclhb:client-message-event-data event)))
          (when (eql attention (aref data 1)) (push (aref data 0) requests)))))
    (flet ((requested (count)
             (wait-until (lambda () (ltd:poll-events *peer* :timeout .02) (>= (length requests) count)))
             (reverse requests)))
      (output (string (code-char 7)))
      (check :focused-window-asks-for-nothing nil (progn (sleep .2) (urgency-hint-p)))
      (xdotool "windowfocus" "--sync" peer-window)
      (wait-until (lambda () (not (lispterm::session-focused-p (session)))))
      (output (string (code-char 7)) (string (code-char 7)))
      (check :asks-the-window-manager '(1) (requested 1))
      (check :urgency-hint t (urgency-hint-p))
      (xdotool "windowfocus" "--sync" *window*)
      (check :stops-asking '(1 0) (requested 2))
      (check :no-urgency-hint nil (urgency-hint-p))))
  (let ((plain (picture :before-the-flash)))
    (setf (nerimux/terminal:profile-setting
           (lispterm.engine:profile (lispterm::session-screen (session))) :visual-bell)
          t
          lispterm::*flash-time* 2)
    (output (string (code-char 7)))
    (wait-until (lambda () (lispterm::session-flash-shown-p (session))))
    (check :flash-changes-every-cell (* 24 80) (length (changed-cells plain (picture :flash))))
    (wait-until (lambda () (not (lispterm::session-flash-shown-p (session)))))
    (check :flash-ends nil (changed-cells plain (picture :after-the-flash)))))

(defun resize-window (columns)
  (xdotool "windowsize" *window* (* 8 columns) 384)
  (check (list :window-columns columns) t
         (and (wait-until (lambda ()
                            (= columns (lispterm.engine:columns
                                        (lispterm::session-screen (lispterm::host-session *host*))))))
              t)))

(defun wrapping-in-a-narrower-window ()
  (let ((line (format nil "~{word~D~^ ~}" (loop for number from 10 to 19 collect number))))
    (output (esc "[2J") (esc "[H") line (format nil "~c~c" #\Return #\Newline) "漢字 next")
    (let ((wide (picture :before-resizing)))
      (resize-window 30)
      (clicks 3 2 4)
      (middle-click 5 1)
      (check-input :wrapped-line (format nil "~A~%" line))
      (clicks 2 4 7)
      (middle-click 5 1)
      (check-input :moved-down "next")
      (clicks 1 10 1)
      (resize-window 80)
      (check :same-picture-again '() (changed-cells wide (picture :resized-back))))))

(defun run (renderer)
  (let ((*pictures* nil))
    (format t "~&(:renderer ~S)~%" renderer)
    (unwind-protect
         (progn
           (start-host renderer)
           (check :renderer renderer (getf (getf (lispterm:status *host*) :geometry) :renderer))
           (saved-lines-gestures)
           (scrolling-and-units)
           (rectangle-and-keyboard-selections)
           (other-clients)
           (tracking-and-alternate-screen)
           (links-and-windows)
           (prompt-keys)
           (bell)
           (wrapping-in-a-narrower-window)
           (check :host-errors nil (lispterm:host-errors *host*)))
      (stop-host))
    *pictures*))

(defun start-server ()
  "Start an Xvfb that picks its own display number; return its process and name."
  (let* ((process (uiop:launch-program
                   (list "Xvfb" "-displayfd" "1" "-screen" "0" "1024x768x24" "-nolisten" "tcp")
                   :output :stream))
         (number (read-line (uiop:process-info-output process))))
    (values process (format nil ":~A" number))))

(uiop:with-temporary-file (:pathname marker)
  (let ((*directory* (uiop:ensure-directory-pathname (format nil "~A.d" (namestring marker)))))
    (ensure-directories-exist *directory*)
    (multiple-value-bind (server *display-name*) (start-server)
      (unwind-protect
           (progn
             (setf *peer* (ltd:open-display :backend :x11 :renderer :cpu :display-name *display-name*
                                            :window-class "peer" :columns 10 :rows 2))
             (let ((cpu (run :cpu)) (gpu (run :gpu)))
               (loop for (name . pixels) in (reverse cpu)
                     do (check (list :renderers-agree name) t
                               (equalp pixels (cdr (assoc name gpu)))))))
        (when *peer* (ltd:close-display *peer*))
        (uiop:terminate-process server)
        (uiop:wait-process server)
        (uiop:delete-directory-tree *directory* :validate (constantly t))))))
(format t "~&X11 SELECTION GATE ~:[FAIL ~D of ~D~;PASS ~*~D~]~%" (zerop *failures*) *failures* *checks*)
(unless (zerop *failures*) (uiop:quit 1))
