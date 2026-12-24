(in-package #:nerimux/terminal/parser)

(defun %parse-osc-command (payload semicolon-position)
  "Parse the OSC command integer from PAYLOAD up to SEMICOLON-POSITION."
  (handler-case (parse-integer (subseq payload 0 semicolon-position))
    (parse-error ()
      nil)))

(defun %notification-command-p (command)
  (member command '(9 99 777) :test #'=))

(defun %dispatch-osc-notification (screen command body raw-sequence)
  (when (and raw-sequence (%notification-command-p command))
    (screen-record-notification screen raw-sequence body)))

(defun %osc52-text (data)
  "The text DATA encodes, with or without its padding.  Data that is not Base64
   clears the selection, so it is the empty text; Base64 that is not UTF-8 is
   NIL."
  (let* ((digits (string-right-trim "=" data))
         (excess (mod (length digits) 4)))
    (if (and (/= excess 1)
             (every (lambda (char) (%alphabet-index +base64-alphabet+ char)) digits))
        (handler-case (lispterm.engine.compat:octets-to-string
                       (%base64-decode
                        (format nil "~A~[~;~;==~;=~]" digits excess))
                       :encoding :utf-8)
          (lispterm.engine.compat:decode-error ()
            nil))
        "")))

(defun %handle-osc-52 (text &optional screen)
  "Handle OSC 52, Pc ; Pd: read the selection when Pd is ?, and otherwise call
   *osc52-handler* with the decoded text.  The built-in pass-through also needs
   SCREEN and the selectors."
  (let ((inner-semi (position #\; text)))
    (when inner-semi
      (let ((selectors (%osc52-selectors (subseq text 0 inner-semi)))
            (data (subseq text (1+ inner-semi))))
        (if (string= data "?")
            (when screen (%osc52-read screen selectors))
            (let ((decoded-text (%osc52-text data)))
              (when (and decoded-text *osc52-handler*)
                (if (eq *osc52-handler* #'%osc52-inbound-passthrough)
                    (when screen (%osc52-inbound-passthrough screen decoded-text selectors))
                    (funcall *osc52-handler* decoded-text)))))))))

(defun %hex-title-text (hex)
  "The title HEX encodes in UTF-8, or NIL when it is not hexadecimal."
  (if (string= hex "")
      ""
      (let ((octets (%hex-decode-string hex)))
        (and octets
             (lispterm.engine.compat:octets-to-string
              (map '(simple-array (unsigned-byte 8) (*)) #'char-code octets)
              :encoding :utf-8 :errorp nil :replacement #\REPLACEMENT_CHARACTER)))))

(defun %handle-osc-title (screen command body)
  (let ((text (if (screen-title-hex-input screen) (%hex-title-text body) body)))
    (when text (change-titles screen command text))))

(defun %continued-prompt-p (body)
  "Whether BODY announces the prompt of a further line of one command (k=c or k=s)
   or a prompt on the right (k=r)."
  (loop for option in (rest (lispterm.engine.compat:split-string body :separator #\;))
        thereis (member option '("k=c" "k=s" "k=r") :test #'string=)))

(defun %handle-osc-133 (screen body)
  "OSC 133 (shell integration / semantic prompts): A, N and P begin a prompt, B and I
   the command typed at it, C the output of the command, and D ends that.  What is
   written in between is marked so."
  (when (plusp (length body))
    (let ((kind (char-upcase (char body 0))))
      (when (or (= 1 (length body)) (char= #\; (char body 1)))
        (case kind
          ((#\A #\N #\P)
           (setf (screen-zone-marks screen)
                 (if (%continued-prompt-p body)
                     +mark-prompt+
                     (logior +mark-prompt+ +mark-zone-start+))))
          ((#\B #\I) (setf (screen-zone-marks screen) +mark-command+))
          (#\C (setf (screen-zone-marks screen) (logior +mark-output+ +mark-zone-start+)))
          (#\D (setf (screen-zone-marks screen) 0))))))
  (when (and (plusp (length body)) (char-equal (char body 0) #\A))
    (let ((absolute
           (+ (screen-history-trimmed screen)
              (length (screen-scrollback screen))
              (screen-cursor-y screen))))
      (pushnew absolute (screen-prompt-marks screen)))))

;;; XTQALLOWED and XTQDISALLOWED.  xterm holds a switch for each category and a list
;;; of what goes with it when it is off.  Here a category counts as allowed when
;;; the profile refuses nothing in it, and the list is what the profile refuses.

(defun %report-allowed-features (screen terminator)
  "OSC 60: name the feature categories of which the profile refuses nothing."
  (screen-enqueue-reply
   screen
   (format nil "~C]60;~{~A~^,~}~A" #\Escape
           (loop for category in *feature-categories*
                 when (feature-category-allowed-p screen category) collect category)
           terminator)))

(defun %report-disallowed-features (screen name terminator)
  "OSC 61 ; NAME: list what the profile refuses in the category NAME."
  (let ((category (find name *feature-categories* :test #'string-equal)))
    (screen-enqueue-reply
     screen
     (format nil "~C]61;~{~A~^,~}~A" #\Escape
             (when category (refused-features screen category)) terminator))))

(defun %text-size-keys (metadata)
  "The keys of OSC 66 METADATA, key=value pairs between colons, as a plist of
   characters and numbers.  A pair that is not one letter and a number is left out,
   and of two for one key the later counts."
  (let ((keys nil))
    (loop for start = 0 then (1+ end)
          for end = (position #\: metadata :start start)
          for pair = (subseq metadata start end)
          do (when (and (<= 3 (length pair) 6)
                        (char= #\= (char pair 1))
                        (every #'digit-char-p (subseq pair 2)))
               (setf (getf keys (char pair 0)) (parse-integer pair :start 2)))
          while end)
    keys))

(defun %handle-osc-66 (screen body)
  "OSC 66 ; metadata ; text: the kitty text sizing protocol.  A value beyond its
   range counts as the nearest one in it."
  (let ((semicolon (position #\; body)))
    (when semicolon
      (let ((keys (%text-size-keys (subseq body 0 semicolon))))
        (flet ((key (name low high)
                 (clamp (getf keys name 0) low high)))
          (write-sized-text screen (subseq body (1+ semicolon))
                            :scale (key #\s 1 7) :width (key #\w 0 7)
                            :numerator (key #\n 0 15) :denominator (key #\d 0 15)
                            :vertical (key #\v 0 2) :horizontal (key #\h 0 2)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro define-osc-rules (&rest rules)
    "Build %DISPATCH-OSC-COMMAND from a declarative OSC command table."
    `(defun %dispatch-osc-command (screen command body
                                   &optional (terminator *string-terminator*))
       (declare (type screen screen)
                (ignorable body))
       (cond
         ,@(loop for rule in rules
                 collect (destructuring-bind (command-designator &body
                                                                 body-forms)
                             rule
                           (let ((commands
                                  (if (listp command-designator)
                                      command-designator
                                      (list command-designator))))
                             `((member command ',commands)
                               (progn
                                 ,@body-forms)))))
         (t nil)))))

(define-osc-rules ((0 1 2) (%handle-osc-title screen command body))
                  (8 (%handle-osc-8 screen body))
                  (7 (set-screen-cwd screen (%osc7-path body) (%osc7-host body)))
                  (10
                   (%osc-color-command screen
                                       10
                                       body
                                       (screen-osc-default-fg screen)
                                       #'(lambda (rgb)
                                           (set-osc-default-color screen :foreground rgb))
                                       terminator))
                  (110 (reset-osc-default-fg screen))
                  (11
                   (%osc-color-command screen
                                       11
                                       body
                                       (screen-osc-default-bg screen)
                                       #'(lambda (rgb)
                                           (set-osc-default-color screen :background rgb))
                                       terminator))
                  (111 (reset-osc-default-bg screen))
                  (12
                   (%osc-color-command screen
                                       12
                                       body
                                       (reported-cursor-color screen)
                                       #'(lambda (rgb) (set-osc-cursor-color screen rgb))
                                       terminator))
                  (112 (reset-osc-cursor-color screen))
                  (4 (%handle-osc-4 screen body terminator))
                  (104 (%handle-osc-104 screen body))
                  (52 (%handle-osc-52 body screen))
                  (60 (%report-allowed-features screen terminator))
                  (61 (%report-disallowed-features screen body terminator))
                  (9 (%handle-osc-9 screen body))
                  (99 (%handle-osc-99 screen body terminator))
                  (777 (%handle-osc-777 screen body))
                  (66 (%handle-osc-66 screen body))
                  (133 (%handle-osc-133 screen body)))

(defun %dispatch-osc (screen payload-buffer &optional raw-sequence)
  "Parse accumulated OSC payload PAYLOAD-BUFFER and apply side effects to SCREEN.

   OSC payloads arrive from the child process and are untrusted, so a malformed
   UTF-8 sequence must not signal out of the parser: :ERRORP NIL substitutes
   :REPLACEMENT for each one instead.

   :REPLACEMENT is passed explicitly rather than defaulted.  CL-CODEC-KIT's own
   default is #\\SUB (U+001A), which is a C0 control character, wrong for a
   terminal emulator, where this string is scanned for #\\; and then handed to
   title/clipboard/cwd handlers as display text.  U+FFFD is both what babel did
   here originally (its UTF-8 decoder hardcodes +REPL+ = #xFFFD for every
   decoding error, regardless of the encoding's own :DEFAULT-REPLACEMENT slot)
   and what nerimux substitutes everywhere else it cannot represent a code
   point, see SAFE-CODE-CHAR and +UNICODE-REPLACEMENT-CHAR+ in cell.lisp.

   How MANY U+FFFD one bad sequence yields is not guaranteed: CL-CODEC-KIT
   emits one per decode error and resyncs one octet at a time, so ED A0 80
   yields three.  Nothing here is length-sensitive: PAYLOAD is only scanned for
   the first #\\; and split there, and BODY reaches title/colour/clipboard/cwd
   handlers that treat it as opaque text."
  (let* ((payload
          (lispterm.engine.compat:octets-to-string payload-buffer
                                         :encoding
                                         :utf-8
                                         :errorp
                                         nil
                                         :replacement
                                         #\REPLACEMENT_CHARACTER))
         (semi-pos (position #\; payload))
         (command (%parse-osc-command payload (or semi-pos (length payload))))
         (body
          (if semi-pos
              (subseq payload (1+ semi-pos))
              "")))
    (when command
      (progn
        (%dispatch-osc-notification screen command body raw-sequence)
        (%dispatch-osc-command screen command body
                               (%osc-terminator raw-sequence))))))
