;;;; The X Input Method protocol in the whole program on a private Xvfb. The input method
;;;; is a small server here that turns the keys k, a, n and Space into Japanese text. An
;;;; xterm, whose client is Xlib, types through it as well: that shows the server right.
(defpackage #:lispterm.x11-input-method.gate
  (:use #:cl) (:export #:run) (:local-nicknames (#:x11 #:lispterm.display.x11)))
(in-package #:lispterm.x11-input-method.gate)

(defvar *directory*)
(defvar *display-name*)
(defvar *observer* nil "A display that sets the focus and takes pictures.")
(defvar *server* nil)
(defvar *window*)
(defvar *read* 0)
(defvar *checks* 0)
(defvar *failures* 0)

(defun check (label expected actual)
  (incf *checks*)
  (let ((ok (equalp expected actual)) (*print-pretty* nil))
    (unless ok (incf *failures*))
    (format t "~&(~:[:FAIL~;:ok~] ~S~@[ :expected ~S~]~:[~; :actual ~S~])~%"
            ok label (unless ok expected) (not ok) actual)
    (finish-output)))

(defun path (name) (namestring (merge-pathnames name *directory*)))
(defun client-of (display) (x11::x-state-client (ltd:display-backend-state display)))

;;; The server

;; STYLES and ENCODING are what it offers. INBOX has client messages not acted on yet, and
;; LOG the names of the protocol's messages, newest first.
(defstruct server
  display styles encoding peer (inbox nil) (leftovers nil) (encoding-index 0) (log nil)
  (text "") (shown "") style spot (deaf-p nil))

(defun server-state () (ltd:display-backend-state (server-display *server*)))
(defun server-client () (client-of (server-display *server*)))
(defun server-window () (x11::x-state-window (server-state)))
(defun server-atom (name) (x11::atom-id (server-client) name))

(defun start-server (&key (styles '(#x402 #x408)) (encoding "UTF8_STRING"))
  (let ((display (ltd:open-display :backend :x11 :renderer :cpu :display-name *display-name*
                                   :columns 2 :rows 1 :input-method nil)))
    (setf *server* (make-server :display display :styles styles :encoding encoding))
    (let* ((server *server*) (client (server-client)) (name (server-atom "@server=fake")))
      (xclhb:unmap-window client (server-window))
      ;; Xlib looks these up without making them.
      (mapc #'server-atom '("LOCALES" "TRANSPORT" "_XIM_XCONNECT" "_XIM_PROTOCOL" "_XIM_MOREDATA"))
      (xclhb:set-event-handler client 33
        (lambda (event)
          (setf (server-inbox server)
                (append (server-inbox server)
                        (list (list (xclhb:client-message-event-type event)
                                    (xclhb:client-message-event-format event)
                                    (copy-seq (xclhb:client-message-event-data event))))))))
      (xclhb:set-event-handler client 30 #'answer-selection)
      (xclhb:set-selection-owner client (server-window) name 0)
      (xclhb:change-property client 0 (x11::x-state-root (server-state)) (server-atom "XIM_SERVERS")
                             xclhb:+atom--atom+ 32 1 (x11::atom-octets (list name)))
      (xclhb:flush client))))

(defun stop-server ()
  "Destroy the window first: a child of this process may still hold the connection."
  (when *server*
    (xclhb:destroy-window (server-client) (server-window))
    (xclhb:flush (server-client))
    (ltd:close-display (server-display (shiftf *server* nil)))))

(defun answer-selection (event)
  "Xlib asks for the locales and transports of a server."
  (let* ((target (xclhb:selection-request-event-target event)) (client (server-client))
         (text (cond ((= target (server-atom "LOCALES")) "@locale=en_US,en,C")
                     ((= target (server-atom "TRANSPORT")) "@transport=X/")))
         (property (xclhb:selection-request-event-property event)))
    (when text
      (xclhb:change-property client 0 (xclhb:selection-request-event-requestor event) property
                             target 8 (length text) (x11::ascii-octets text)))
    (x11::send-selection-notify (server-state) event (if text property 0))
    (xclhb:flush client)))

(defun answer (opcode &rest fields)
  "Send the message with the number OPCODE, inside a client message or by a property."
  (let* ((body (apply #'x11::xim-octets (append fields '(:align))))
         (octets (x11::xim-octets (list 8 opcode) '(8 0) (list 16 (/ (length body) 4)) body))
         (state (server-state)) (client (server-client)) (peer (server-peer *server*))
         (protocol (server-atom "_XIM_PROTOCOL")))
    (if (<= (length octets) 20)
        (let ((message (x11::client-message-octets peer protocol nil)))
          (setf (aref message 1) 8)
          (replace message octets :start1 12)
          (x11::note-foreign-request state (xclhb:send-event client 0 peer 0 message)))
        (let ((property (server-atom "FAKE_XIM_DATA")))
          (x11::note-foreign-request
           state (xclhb:change-property client 2 peer property xclhb:+atom--string+ 8 (length octets) octets))
          (x11::send-client-message state peer peer protocol (list (length octets) property 0 0 0))))
    (xclhb:flush client)))
(defun answer-context (opcode &rest fields) (apply #'answer opcode '(16 1) '(16 1) fields))

(defun encoded (text)
  (if (string= "UTF8_STRING" (server-encoding *server*))
      (babel:string-to-octets text :encoding :utf-8)
      (apply #'x11::xim-octets
             (loop for char in (coerce text 'list)
                   for code = (cdr (assoc char '((#\か . #x242b) (#\ん . #x2473))))
                   collect (if code
                               (x11::xim-octets '(8 27) (x11::ascii-octets "$(B") (list 8 (ash code -8))
                                                (list 8 (logand code 255)) '(8 27) (x11::ascii-octets "(B"))
                               (vector (char-code char)))))))

(defun attribute-list (&rest names-and-types)
  (apply #'x11::xim-octets
         (loop for (name type) on names-and-types by #'cddr for id from 1
               append (list (list 16 id) (list 16 type) (list 16 (length name)) (x11::ascii-octets name) :align))))
(defun context-attributes ()
  (attribute-list "inputStyle" 3 "clientWindow" 5 "focusWindow" 5 "filterEvents" 3 "preeditAttributes" #x7fff
                  "statusAttributes" #x7fff "fontSet" 13 "spotLocation" 12 "area" 11 "areaNeeded" 11
                  "foreground" 3 "background" 3 "lineSpace" 2 "separatorofNestedList" 0))

(defun show (text)
  "Draw what is being composed, if the client does that."
  (when (eql #x402 (logand #x4ff (server-style *server*)))
    (let ((old (length (server-shown *server*))) (octets (encoded text)))
      (when (and (zerop old) (string/= text "")) (answer-context 73))
      (answer-context 75 (list 32 (length text)) '(32 0) (list 32 old) (list 32 (if (string= text "") 3 0))
                      (list 16 (length octets)) octets :align
                      (list 16 (* 4 (length text))) '(16 0)
                      (apply #'x11::xim-octets (loop repeat (length text) collect '(32 2))))
      (when (string= text "") (answer-context 78))
      (setf (server-shown *server*) text)))
  (setf (server-text *server*) text))

(defun commit-text (text)
  (let ((octets (encoded text)))
    (answer-context 63 '(16 2) (list 16 (length octets)) octets)))

(defun key-of (event)
  "The keycodes of evdev keyboards."
  (case (aref event 1) (45 #\k) (38 #\a) (57 #\n) (65 #\Space)))

(defun serve-key (event)
  (let* ((text (server-text *server*)) (key (key-of event)) (composing-p (string/= text "")))
    (cond ((eql key #\k) (show (concatenate 'string text "k")))
          ((and composing-p (eql key #\a)) (show (substitute #\か #\k text)))
          ((and composing-p (eql key #\n)) (show (concatenate 'string text "ん")))
          ((and composing-p (eql key #\Space)) (commit-text text) (show ""))
          (t (answer-context 60 '(16 0) '(16 0) event)))
    (answer-context 62)))

(defun nested (reader-octets)
  (x11::read-attribute-values (x11::make-xim-reader reader-octets) (length reader-octets)))
(defun note-context-values (attributes)
  (loop for (id . value) in attributes
        do (case id
             (1 (setf (server-style *server*) (card32 value 0)))
             (5 (let ((spot (cdr (assoc 8 (nested value)))))
                  (when spot (setf (server-spot *server*) (list (card16 spot 0) (card16 spot 2)))))))))
(defun card16 (octets start) (+ (aref octets start) (ash (aref octets (1+ start)) 8)))
(defun card32 (octets start) (+ (card16 octets start) (ash (card16 octets (+ 2 start)) 16)))

(defun serve-message (opcode body)
  (push (or (x11::xim-message-name opcode) opcode) (server-log *server*))
  (case opcode
    (1 (assert (= #x6c (aref body 0))) (answer 2 '(16 1) '(16 0)))
    (3 (answer 4))
    (30 (let ((im (attribute-list "queryInputStyle" 10)) (ic (context-attributes)))
          (answer 31 '(16 1) (list 16 (length im)) im (list 16 (length ic)) '(16 0) ic)))
    (32 (answer 33 '(16 1) '(16 0)))
    (38 (let* ((end (+ 4 (card16 body 2))) (names (loop with start = 4 while (< start end)
                                                        collect (let ((next (+ start 1 (aref body start))))
                                                                  (prog1 (map 'string #'code-char (subseq body (1+ start) next))
                                                                    (setf start next)))))
               (index (or (position (server-encoding *server*) names :test #'string=)
                          (position "COMPOUND_TEXT" names :test #'string=))))
          (setf (server-encoding *server*) (nth index names))
          (answer 39 '(16 1) '(16 0) (list 16 index) '(16 0))))
    (40 (answer 41 '(16 1) '(16 0)))
    (44 (let ((value (apply #'x11::xim-octets (list 16 (length (server-styles *server*))) '(16 0)
                            (loop for style in (server-styles *server*) collect (list 32 style)))))
          (answer 45 '(16 1) (list 16 (+ 4 (length value))) (x11::xim-attribute 1 value))))
    (50 (note-context-values (nested (subseq body 4 (+ 4 (card16 body 2)))))
     (answer 51 '(16 1) '(16 1))
     (answer-context 37 '(32 1) '(32 1)))
    (52 (answer 53 '(16 1) '(16 1)))
    (54 (note-context-values (nested (subseq body 8 (+ 8 (card16 body 4)))))
     (answer-context 55))
    (56 (answer-context 57 '(16 0) '(16 0)))
    (60 (unless (server-deaf-p *server*) (serve-key (subseq body 8 40))))
    (64 (setf (server-text *server*) "" (server-shown *server*) "")
     (answer-context 65 '(16 0) '(16 0)))))

(defun serve ()
  "Act on what came, outside the handlers, as answers are waited for here."
  (when *server*
    (ltd:poll-events (server-display *server*) :timeout .005)
    (loop while (server-inbox *server*)
          do (destructuring-bind (type format data) (pop (server-inbox *server*))
               (cond ((= type (server-atom "_XIM_XCONNECT"))
                      (setf (server-peer *server*) (aref data 0))
                      (x11::send-client-message (server-state) (aref data 0) (aref data 0) type
                                                (list (server-window) 0 0 0 0)))
                     ((/= type (server-atom "_XIM_PROTOCOL")))
                     (t (loop for (opcode . body)
                                in (x11::split-messages
                                    (if (= format 8) (coerce data 'vector) (property-message (aref data 0) (aref data 1))))
                              do (serve-message opcode body))))))))

(defun property-message (size property)
  (let ((all (concatenate 'vector (getf (server-leftovers *server*) property)
                          (xclhb:get-property-reply-value
                           (xclhb:get-property-sync (server-client) 1 (server-window) property 0 0 65536)))))
    (setf (getf (server-leftovers *server*) property) (subseq all size))
    (subseq all 0 size)))

(defun wait-until (predicate &optional (seconds 3))
  (loop with deadline = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        do (serve) (ltd:poll-events *observer* :timeout .005)
        thereis (funcall predicate)
        while (< (get-internal-real-time) deadline)))
(defun pause (seconds) (wait-until (constantly nil) seconds))
(defun logged-p (name) (and *server* (member name (server-log *server*)) t))
(defun last-logged (&rest names) (find-if (lambda (name) (member name names)) (server-log *server*)))

;;; Windows

(defun focus (window)
  (xclhb:set-input-focus (client-of *observer*) 0 window 0)
  (xclhb:flush (client-of *observer*))
  (pause .15))

(defun type-keys (&rest keys)
  "Type one key after the other without waiting for the input method."
  (uiop:run-program (list* "env" (format nil "DISPLAY=~A" *display-name*) "xdotool" "key" "--delay" "4" keys)))

(defun picture ()
  (pause .25)
  (let ((geometry (xclhb:get-geometry-sync (client-of *observer*) *window*)))
    (list (xclhb:get-geometry-reply-width geometry)
          (xclhb:card8-vector->card32-vector
           (coerce (xclhb:get-image-reply-data
                    (xclhb:get-image-sync (client-of *observer*) 2 *window* 0 0
                                          (xclhb:get-geometry-reply-width geometry)
                                          (xclhb:get-geometry-reply-height geometry) #xffffffff))
                   '(simple-array (unsigned-byte 8) (*)))))))

(defun changed-cells (before after)
  "The first and last row and column of the cells with other pixels, or NIL."
  (let ((rows nil) (columns nil))
    (loop for old across (second before) for new across (second after) for index from 0
          unless (= (logand #xffffff old) (logand #xffffff new))
            do (multiple-value-bind (y x) (floor index (first before))
                 (push (floor y 16) rows) (push (floor x 8) columns)))
    (and rows (list (reduce #'min rows) (reduce #'max rows) (reduce #'min columns) (reduce #'max columns)))))

(defun check-input (label expected)
  (flet ((input () (subseq (uiop:read-file-string (path "input") :external-format :utf-8) *read*)))
    (wait-until (lambda () (string= expected (input))))
    (let ((input (input)))
      (incf *read* (length input))
      (check label expected input))))

(defun child-command ()
  (list "/bin/sh" "-c" "stty raw -echo; echo \"$WINDOWID\" > \"$3\"; tty > \"$1\"; exec cat > \"$2\"" "child"
        (path "tty") (path "input") (path "window")))
(defun terminal-output (text)
  (with-open-file (out (string-trim '(#\Newline) (uiop:read-file-string (path "tty")))
                       :direction :output :if-exists :append)
    (write-string text out))
  (pause .15))
(defun esc (text) (format nil "~C~A" #\Esc text))

(defun forget-files ()
  (dolist (name '("tty" "input" "window")) (uiop:delete-file-if-exists (path name)))
  (setf *read* 0))

(defun call-with-host (function &rest options)
  (forget-files)
  (let ((host (apply #'lispterm:open :backend :x11 :renderer :cpu :display-name *display-name*
                     :rows 8 :columns 40 :argv (child-command) options)))
    (unwind-protect
         (progn
           (wait-until (lambda () (probe-file (path "input"))))
           (wait-until (lambda () (setf *window* (getf (getf (lispterm:status host) :geometry) :window-id))))
           (focus *window*)
           (funcall function host)
           (check :host-errors nil (lispterm:host-errors host)))
      (handler-case (lispterm:close host) (lispterm:host-error () nil))
      (pause .1))))

(defun ready-p () (wait-until (lambda () (and *server* (logged-p :create-ic) (logged-p :set-ic-focus)))))

(defun xterm-types ()
  (let ((xterm (find-if #'probe-file '("/run/current-system/sw/bin/xterm" "/usr/bin/xterm"))))
    (if (null xterm)
        (format t "~&(:skipped :xterm-is-not-installed)~%")
        (progn
          (forget-files)
          (start-server :styles '(#x404 #x408))
          (let ((process (uiop:launch-program
                          (append (list "env" "-u" "WAYLAND_DISPLAY" (format nil "DISPLAY=~A" *display-name*)
                                        "XMODIFIERS=@im=fake" "LC_ALL=en_US.UTF-8" xterm "-u8" "-e")
                                  (child-command))
                          :output (path "xterm.log") :error-output :output)))
            (unwind-protect
                 (progn
                   (wait-until (lambda () (and (probe-file (path "input")) (probe-file (path "window")))) 10)
                   (focus (parse-integer (uiop:read-file-string (path "window")) :junk-allowed t))
                   (check :xlib-connects t (wait-until (lambda () (logged-p :set-ic-focus)) 5))
                   (type-keys "k" "a" "n" "space" "x")
                   (check-input :xlib-types-through-the-server "かんx"))
              (uiop:terminate-process process)
              (uiop:wait-process process)
              (stop-server)))))))

(defun composing-on-the-spot ()
  (start-server)
  (call-with-host
   (lambda (host)
     (declare (ignore host))
     (check :connected t (ready-p))
     (check :style #x402 (server-style *server*))
     (terminal-output (format nil "~A~A" (esc "[3;6Hold text") (esc "[3;6H")))
     (check :spot-is-below-the-cursor '(40 48) (progn (pause .1) (server-spot *server*)))
     (let ((before (picture)))
       (type-keys "k" "a" "n")
       (check :server-has-the-keys t (wait-until (lambda () (string= "かん" (server-text *server*)))))
       (check-input :composing-sends-nothing "")
       (destructuring-bind (&optional top bottom left right) (changed-cells before (picture))
         (check :drawn-at-the-cursor '(2 2 5 t) (list top bottom left (and right (<= right 9)))))
       (type-keys "space" "x" "y")
       (check-input :committed-and-returned-in-order "かんxy")
       (check :commit-ends-the-preedit nil (changed-cells before (picture)))
       (type-keys "k" "a")
       (focus (x11::x-state-window (ltd:display-backend-state *observer*)))
       (check :focus-out :unset-ic-focus (last-logged :set-ic-focus :unset-ic-focus))
       (check :focus-loss-hides-the-preedit nil (changed-cells before (picture)))
       (focus *window*)
       (check :focus-in :set-ic-focus (last-logged :set-ic-focus :unset-ic-focus))
       (check :still-composed '(2 2 5) (subseq (changed-cells before (picture)) 0 3))
       (terminal-output (esc "c"))
       (check :reset-is-sent-on t (logged-p :reset-ic))
       (check :reset-drops-the-preedit "" (server-text *server*))
       (terminal-output (esc "[=24;1u"))
       (type-keys "k" "a" "space")
       (check-input :kitty-text (esc "[0;;12363u"))
       (terminal-output (esc "[=0;1u")))
     (type-keys "k")
     (pause .1)
     (stop-server)
     (pause .2)
     (type-keys "k" "a")
     (check-input :keyboard-alone-when-the-server-has-gone "ka")
     (start-server)
     (check :next-server-is-found t (ready-p))
     (type-keys "k" "a" "space")
     (check-input :next-server-types "か")
     (setf (server-deaf-p *server*) t)
     (type-keys "x" "y")
     (check-input :silent-server-keeps-keys "")
     (wait-until (lambda () (>= (length (uiop:read-file-string (path "input"))) (+ 2 *read*))) 8)
     (check-input :until-it-is-given-up "xy")))
  (stop-server))

(defun composing-over-the-spot ()
  (call-with-host
   (lambda (host)
     (declare (ignore host))
     (type-keys "k")
     (check-input :no-server-yet "k")
     (start-server :styles '(#x404) :encoding "COMPOUND_TEXT")
     (check :late-server-is-found t (ready-p))
     (check :over-the-spot '(#x404 "COMPOUND_TEXT") (list (server-style *server*) (server-encoding *server*)))
     (terminal-output (esc "[5;11H"))
     (check :spot-follows-inside-the-padding '(90 86) (progn (pause .1) (server-spot *server*)))
     (type-keys "k" "a" "n" "space" "x")
     (check-input :compound-text "かんx"))
   :padding '(10 6))
  (stop-server))

(defun turned-off ()
  (start-server)
  (call-with-host
   (lambda (host)
     (declare (ignore host))
     (type-keys "k" "a")
     (check-input :keys-are-only-keys "ka")
     (check :server-is-left-alone nil (server-log *server*)))
   :input-method nil)
  (sb-posix:setenv "XMODIFIERS" "@im=none" 1)
  (call-with-host
   (lambda (host)
     (declare (ignore host))
     (type-keys "k")
     (check-input :xmodifiers-can-turn-it-off "k")
     (check :server-is-left-alone-again nil (server-log *server*))))
  (sb-posix:setenv "XMODIFIERS" "@im=fake" 1)
  (stop-server))

(defun run ()
  (uiop:with-temporary-file (:pathname marker)
    (let* ((*directory* (uiop:ensure-directory-pathname (format nil "~A.d" (namestring marker))))
           (*display-name* (uiop:run-program "tests/free-display" :output '(:string :stripped t)))
           (server (uiop:launch-program
                    (list "Xvfb" *display-name* "-screen" "0" "1024x768x24" "-nolisten" "tcp"))))
      (ensure-directories-exist *directory*)
      (sb-posix:setenv "XMODIFIERS" "@im=fake" 1)
      (unwind-protect
           (progn
             (loop repeat 250
                   until (probe-file (format nil "/tmp/.X11-unix/X~A" (subseq *display-name* 1)))
                   do (sleep .02))
             (setf *observer* (ltd:open-display :backend :x11 :renderer :cpu :display-name *display-name*
                                                :columns 2 :rows 1 :input-method nil))
             (xclhb:configure-window (client-of *observer*)
                                     (x11::x-state-window (ltd:display-backend-state *observer*))
                                     3 900 600 0 0 0 0 0)
             (xterm-types)
             (composing-on-the-spot)
             (composing-over-the-spot)
             (turned-off))
        (stop-server)
        (when *observer* (ltd:close-display *observer*))
        (uiop:terminate-process server)
        (uiop:wait-process server)
        (uiop:delete-directory-tree *directory* :validate (constantly t)))))
  (format t "~&X11 INPUT METHOD GATE ~:[FAIL ~D of ~D~;PASS ~*~D~]~%" (zerop *failures*) *failures* *checks*)
  (zerop *failures*))
