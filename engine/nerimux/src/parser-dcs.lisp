(in-package #:nerimux/terminal/parser)

(defconstant +dcs-max-payload+
  1048576
  "Maximum DCS passthrough payload bytes buffered (1 MiB).  Beyond this the
   payload is truncated, a safety bound against a runaway/malformed stream.")

(defun %buffer-prefix-p (buffer &rest expected)
  "T when BUFFER's first (length EXPECTED) bytes match EXPECTED."
  (and (>= (fill-pointer buffer) (length expected))
       (loop for b in expected
             for i from 0
             always (= (aref buffer i) b))))

(defmacro define-buffer-prefix-checkers (&rest specs)
  "Generate buffer prefix predicate functions from a declarative fact table.
   Each SPEC is (fn-name docstring byte...), the bytes are matched literally."
  `(progn
     ,@(mapcar
        (lambda (spec)
          (destructuring-bind (name doc &rest bytes) spec
            `(defun ,name (buffer)
               ,doc
               (%buffer-prefix-p buffer ,@bytes))))
        specs)))

(define-buffer-prefix-checkers
  (%dcs-tmux-prefix-p
   "T when BUFFER begins with ASCII \"tmux;\" (DCS passthrough tag)."
   116 109 117 120 59)
  (%dcs-xtgettcap-prefix-p
   "T when BUFFER begins with \"+q\" (XTGETTCAP terminfo capability request)."
   43 113)
  (%dcs-decrqss-prefix-p
   "T when BUFFER begins with \"$q\" (DECRQSS request status string query)."
   36 113))

(defun %dcs-numbered-string (buffer tag)
  "When BUFFER is one digit, then TAG, then a string, return the digit's value and
   the string."
  (let ((start (1+ (length tag))))
    (when (and (>= (length buffer) start)
               (<= #x30 (aref buffer 0) #x39)
               (loop for ch across tag
                     for index from 1
                     always (= (aref buffer index) (char-code ch))))
      (values (- (aref buffer 0) #x30)
              (map 'string #'code-char (subseq buffer start))))))

(defun %dcs-decdld-p (buffer)
  "T when BUFFER is a DECDLD request: numeric parameters and then \"{\"."
  (let ((end (position-if-not (lambda (byte) (or (<= #x30 byte #x39) (= byte #x3B))) buffer)))
    (and end (= (aref buffer end) #x7B))))

(defun %hex-digit-16 (digit)
  "Return the numeric value of an ASCII hexadecimal digit DIGIT, or NIL."
  (let ((code (char-code digit)))
    (cond
      ((<= (char-code #\0) code (char-code #\9)) (- code (char-code #\0)))
      ((<= (char-code #\A) code (char-code #\F))
       (+ 10 (- code (char-code #\A))))
      ((<= (char-code #\a) code (char-code #\f))
       (+ 10 (- code (char-code #\a)))))))

(defun %hex-decode-string (hex)
  "Decode an even-length hex string to its ASCII characters, or NIL if malformed.
   XTGETTCAP encodes capability names in hex (\"Tc\" → \"5463\")."
  (when
      (and (stringp hex)
           (plusp (length hex))
           (evenp (length hex))
           (loop for ch of-type character across hex
                 always (%hex-digit-16 ch)))
    (with-output-to-string (out)
      (loop for i from 0 below (length hex) by 2
            for high = (%hex-digit-16 (aref hex i))
            for low = (%hex-digit-16 (aref hex (1+ i)))
            do (write-char (code-char (+ (* high 16) low)) out)))))

(defun %hex-encode-string (string)
  "Hex-encode STRING's characters as lowercase hex (for XTGETTCAP reply values)."
  (with-output-to-string (out)
    (loop for ch across string
          do (format out "~(~2,'0X~)" (char-code ch)))))

(defconstant +terminal-colors+ 256
  "The colors capability of terminfo/common-term.terminfo.")

(defparameter *terminal-name* "xterm-256color"
  "The terminfo entry programs are told to use, in TERM and by XTGETTCAP TN.")

(defun %xtgettcap-value (capname)
  "The XTGETTCAP answer for terminfo capability CAPNAME:
   :BOOLEAN for a present boolean cap, a string for a numeric/string cap, or NIL
   when unknown.  nerimux renders 24-bit colour, so it advertises Tc and RGB
   (true-colour) and colors=256, letting apps that probe via XTGETTCAP enable
   true-colour output.  Co and TN are the termcap names of colors and name."
  (cond
    ((string= capname "Tc")     :boolean)
    ((string= capname "RGB")    :boolean)
    ((member capname '("Co" "colors") :test #'string=) (princ-to-string +terminal-colors+))
    ((member capname '("TN" "name") :test #'string=) *terminal-name*)
    (t nil)))

(defun %dcs-split-fields (string)
  "Split STRING on ';' into fields (empty fields preserved)."
  (loop with start = 0
        for pos = (position #\; string :start start)
        collect (subseq string start (or pos (length string)))
        while pos
        do (setf start (1+ pos))))

(defun %dcs-reply (ok-p body)
  "Build a DCS string-terminator reply: ESC P {1=ok/0=err} BODY ST."
  (format nil
          "~CP~D~A~C\\"
          #\Escape
          (if ok-p
              1
              0)
          body
          #\Escape))

(defun %xtgettcap-reply-1 (hex-name)
  "Build one XTGETTCAP DCS reply for the requested HEX-NAME (echoed verbatim):
   known cap → ESC P 1 + r <hexname>[=<hexvalue>] ST; unknown → ESC P 0 + r <hexname> ST."
  (let* ((name (%hex-decode-string hex-name))
         (val (and name (%xtgettcap-value name))))
    (cond
      ((null val) (%dcs-reply nil (format nil "+r~A" hex-name)))
      ((eq val :boolean) (%dcs-reply t (format nil "+r~A" hex-name)))
      (t
       (%dcs-reply t (format nil "+r~A=~A" hex-name (%hex-encode-string val)))))))

(defun %handle-xtgettcap (screen request)
  "Handle an XTGETTCAP request (the payload after \"+q\"): a ';'-separated list of
   hex-encoded capability names.  Enqueue one DCS reply per requested cap onto
   SCREEN's response-queue (drained to the PTY like DA1/DSR)."
  (dolist (hex-name (%dcs-split-fields request))
    (when (plusp (length hex-name))
      (screen-enqueue-reply screen (%xtgettcap-reply-1 hex-name)))))

(defun %decrqss-status-reply (screen valid-p body)
  "Build a DECRPSS reply, ESC P digit $ r BODY ST, whose digit says whether the
   request was valid in the convention SCREEN's profile selects."
  (format nil "~CP~D$r~A~C\\" #\Escape (decrqss-validity-digit screen valid-p) body #\Escape))

(defun %decrqss-reply (screen request)
  "Build the DECRQSS reply for REQUEST (the setting queried, after \"$q\").
   Valid: ESC P 1 $ r <value><request> ST; unsupported: ESC P 0 $ r ST, with
   the digits exchanged when the profile's DECRQSS-VALID-FLAG is 0.
   Supported settings:
     m    current SGR pen        (ESC P 1 $ r <params> m ST)
     r    DECSTBM scroll region  (1-based top;bottom)
     SP q DECSCUSR cursor style  (the shape number)
     \"p   DECSCL operating level and C1 transmission
     \"q  DECSCA protection       (1 protected, 0 not)
     s    DECSLRM side margins   (1-based left;right, from level 4)
     t    DECSLPP, $| DECSCPP and *| DECSNLS: the page and screen size
     *x   DECSACE extent         (0 and 1 stream, 2 rectangle)
     > Ps t  XTSMTITLE feature   (as in xterm, > 1 t when set and > 0 t when not)
     > Ps m  XTQMODKEYS          (the key modifier option in its XTMODKEYS form)"
  (cond
    ((string= request "m")
     (%decrqss-status-reply screen t
                            (format nil
                                    "~Am"
                                    (nerimux/terminal/sgr:%pen-to-sgr-params
                                     (screen-cur-fg screen)
                                     (screen-cur-bg screen)
                                     (screen-cur-attrs screen)
                                     (screen-cur-attrs2 screen)
                                     (screen-cur-ul-color screen)))))
    ((string= request "r")
     (%decrqss-status-reply screen t
                            (format nil
                                    "~D;~Dr"
                                    (1+ (screen-scroll-top screen))
                                    (1+ (screen-scroll-bottom screen)))))
    ((string= request " q")
     (%decrqss-status-reply screen t (format nil "~D q" (reported-cursor-style screen))))
    ((string= request "\"p")
     (%decrqss-status-reply screen t (format nil "~A\"p" (screen-decscl-setting screen))))
    ((string= request "\"q")
     (%decrqss-status-reply screen t (format nil "~D\"q" (if (screen-protected-p screen) 1 0))))
    ((and (string= request "s") (sequence-honoured-p screen :declrmm))
     (%decrqss-status-reply screen t
                            (format nil "~D;~Ds"
                                    (1+ (screen-left-margin screen))
                                    (1+ (screen-right-margin screen)))))
    ((string= request "t")
     (%decrqss-status-reply screen t (format nil "~Dt" (screen-height screen))))
    ((string= request "$|")
     (%decrqss-status-reply screen t (format nil "~D$|" (screen-width screen))))
    ((and (string= request "*|") (sequence-honoured-p screen :decsnls))
     (%decrqss-status-reply screen t (format nil "~D*|" (screen-height screen))))
    ((and (string= request "*x") (sequence-honoured-p screen :rectangles))
     (%decrqss-status-reply screen t
                            (format nil "~D*x" (screen-attribute-extent screen))))
    ((and (= (length request) 3)
          (char= (char request 0) #\>)
          (find (char request 1) "0123")
          (char= (char request 2) #\t))
     (%decrqss-status-reply screen t
                            (format nil ">~Dt"
                                    (if (case (char request 1)
                                          (#\0 (screen-title-hex-input screen))
                                          (#\1 (screen-title-hex-reports screen))
                                          (t t))
                                        1 0))))
    ((and (= (length request) 3)
          (char= (char request 0) #\>)
          (digit-char-p (char request 1))
          (char= (char request 2) #\m)
          (key-modifier-option-report screen (digit-char-p (char request 1))))
     (%decrqss-status-reply
      screen t (key-modifier-option-report screen (digit-char-p (char request 1)))))
    (t (%decrqss-status-reply screen nil ""))))

(defun %decudk-header-end (buffer)
  "The index of the | ending a DECUDK header, Pc ; Pl, or NIL when BUFFER is
   not a DECUDK string."
  (let ((bar (position #x7C buffer)))
    (and bar
         (every (lambda (byte) (or (<= #x30 byte #x39) (= byte #x3B))) (subseq buffer 0 bar))
         bar)))

(defun %decudk-definitions (text)
  "Parse Ky/St;Ky/St..., St being hex pairs, into (key-number . string) pairs.
   A definition that is not well formed is left out."
  (loop for field in (%dcs-split-fields text)
        for slash = (position #\/ field)
        for number = (and slash (plusp slash) (every #'digit-char-p (subseq field 0 slash))
                          (parse-integer field :end slash))
        for string = (and number (%hex-decode-string (subseq field (1+ slash))))
        when string collect (cons number string)))

(defun %handle-decudk (screen buffer bar)
  "DECUDK, DCS Pc ; Pl | Ky/St ; ... ST.  Pc 0 clears every key first and Pc 1
   only the keys defined; Pl 0 locks the keys afterwards and Pl 1 does not."
  (let* ((header (%dcs-split-fields (map 'string #'code-char (subseq buffer 0 bar))))
         (clear (or (and (first header) (parse-integer (first header) :junk-allowed t)) 0))
         (lock (or (and (second header) (parse-integer (second header) :junk-allowed t)) 0)))
    (load-user-defined-keys
     screen (zerop clear) (zerop lock)
     (%decudk-definitions (map 'string #'code-char (subseq buffer (1+ bar)))))))

(defun %finish-dcs (screen buffer)
  "Process a completed DCS payload in BUFFER (ESCs already un-doubled).
   - DCS passthrough (\"tmux;<inner>\")  → push <inner> onto the passthrough-queue.
   - XTGETTCAP (\"+q<hexcaps>\")         → enqueue capability replies (Tc/RGB/colors).
   - DECRQSS (\"$q<setting>\")           → enqueue a status-string reply (SGR/region/cursor).
   - DECRSPS (\"Ps$t<state>\")          → restore the cursor state or tab stops.
   - DECAUPSS (\"Ps!u<set>\")           → assign the preferred supplemental set.
   - DECUDK (\"Pc;Pl|Ky/St;...\")        → load the user-defined keys.
   - DECDLD (parameters, \"{\", a font)     → load a soft character set.
   - anything else                      → discard.
   A Sixel picture is read as it arrives instead; see MAKE-SIXEL-K."
  (cond
    ((%dcs-tmux-prefix-p buffer)
     (push (map 'string #'code-char (subseq buffer 5))
           (screen-passthrough-queue screen)))
    ((%dcs-xtgettcap-prefix-p buffer)
     (%handle-xtgettcap screen (map 'string #'code-char (subseq buffer 2))))
    ((%dcs-decrqss-prefix-p buffer)
     (when (sequence-honoured-p screen :decrqss)
       (screen-enqueue-reply
        screen (%decrqss-reply screen (map 'string #'code-char (subseq buffer 2))))))
    ((%dcs-numbered-string buffer "$t")
     (when (sequence-honoured-p screen :decrqpsr)
       (multiple-value-call #'restore-presentation-state
         screen (%dcs-numbered-string buffer "$t"))))
    ((%dcs-numbered-string buffer "!u")
     (when (sequence-honoured-p screen :decrqupss)
       (multiple-value-call #'assign-supplemental-set
         screen (%dcs-numbered-string buffer "!u"))))
    ((%dcs-decdld-p buffer)
     (when (sequence-honoured-p screen :decdld)
       (download-soft-charset screen (map 'string #'code-char buffer))))
    ((%decudk-header-end buffer)
     (%handle-decudk screen buffer (%decudk-header-end buffer)))))

(defun %dcs-accumulate (buffer byte)
  "Append BYTE to BUFFER unless the payload cap is reached (truncate silently)."
  (when (< (fill-pointer buffer) +dcs-max-payload+)
    (vector-push-extend byte buffer)))

(defun control-string-cancel-p (byte)
  "T when BYTE is CAN or SUB, which abort a control string."
  (or (= byte #x18) (= byte #x1A)))

(defun make-dcs-st-k (buffer)
  "Bridge state after an ESC inside a DCS payload (BUFFER accumulated so far).
   On backslash: ST confirmed, finish the DCS and return to ground.
   On ESC in a tmux passthrough, which doubles every ESC it carries: append one
   literal ESC and keep accumulating.
   On any other byte: discard the DCS; the ESC began a new escape sequence."
  (lambda (screen byte)
    (declare (type screen screen) (type (unsigned-byte 8) byte))
    (cond
      ((= byte #x5C)
       (%finish-dcs screen buffer)
       #'ground-state)
      ((and (= byte #x1B) (%dcs-tmux-prefix-p buffer))
       (%dcs-accumulate buffer #x1B)
       (make-dcs-k buffer))
      (t (escape-state screen byte)))))

(defun %sixel-parameters (buffer)
  "The parameters in BUFFER, each an integer or NIL, or :NONE when it holds
   anything else or far more than three of them."
  (if (and (<= (length buffer) 64)
           (every (lambda (byte) (or (<= #x30 byte #x39) (= byte #x3B))) buffer))
      (mapcar (lambda (field) (parse-integer field :junk-allowed t))
              (%dcs-split-fields (map 'string #'code-char buffer)))
      :none))

(defun make-sixel-k (decoder)
  "Return a state that feeds DECODER the picture data up to ST and then shows the
   picture.  CAN, SUB and an ESC that does not begin ST discard it."
  (labels ((data-state (screen byte)
             (declare (type screen screen) (type (unsigned-byte 8) byte) (ignore screen))
             (cond ((= byte #x1B) #'terminator-state)
                   ((control-string-cancel-p byte) #'ground-state)
                   (t (feed-sixel decoder byte) #'data-state)))
           (terminator-state (screen byte)
             (declare (type screen screen) (type (unsigned-byte 8) byte))
             (cond ((= byte #x5C)
                    (finish-sixel-picture screen decoder)
                    #'ground-state)
                   (t (escape-state screen byte)))))
    #'data-state))

(defun %sixel-introducer-parameters (screen buffer byte)
  "The parameters of the Sixel picture that BYTE after BUFFER introduces, or :NONE."
  (if (and (= byte (char-code #\q)) (profile-sixel-graphics (screen-profile screen)))
      (%sixel-parameters buffer)
      :none))

(defun make-dcs-k (&optional buffer)
  "Return a continuation that accumulates DCS payload bytes into BUFFER until
   ST (ESC \\).  Allocates a fresh adjustable buffer when none is supplied.
   On ESC (#x1B): transition to make-dcs-st-k to await the backslash.
   On CAN or SUB: discard the DCS and return to ground.
   On a q after nothing but parameters: read a Sixel picture.
   On all other bytes: accumulate (capped) and continue."
  (let ((buf (or buffer (make-array 64 :element-type '(unsigned-byte 8)
                                       :fill-pointer 0 :adjustable t))))
    (lambda (screen byte)
      (declare (type screen screen) (type (unsigned-byte 8) byte)
               (ignorable screen))
      (cond ((= byte #x1B) (make-dcs-st-k buf))
            ((control-string-cancel-p byte) #'ground-state)
            (t (let ((parameters (%sixel-introducer-parameters screen buf byte)))
                 (cond ((listp parameters)
                        (make-sixel-k (begin-sixel-picture screen parameters)))
                       (t (%dcs-accumulate buf byte)
                          (make-dcs-k buf)))))))))

(defun make-charset-designator-k (g &optional (size 94) (intermediates ""))
  "Return a CPS state that collects the designator of a character set of SIZE
   characters, any intermediate characters and then a final one, and designates G
   to that set:
     '0' → DEC special graphics (line-drawing)
     'A' → British (US ASCII with # replaced by £)
     'B' → US ASCII
     a national set, while DECNRCM is set, or one DECDLD loaded
     '1'/'2' (optional alternate ROMs), and other designators → ASCII fallback.
   Designating does NOT activate G1, that requires a SO (0x0E) locking shift."
  (lambda (screen byte)
    (declare (type screen screen)
             (type (unsigned-byte 8) byte))
    (let ((designator (concatenate 'string intermediates (string (code-char byte)))))
      (cond ((<= #x20 byte #x2F)
             (make-charset-designator-k g size designator))
            (t (select-charset screen g designator size)
               #'ground-state)))))

(defun make-ignore-final-byte-k ()
  "Return a CPS state that consumes one trailing byte and returns to ground with
   no effect, for two-byte ESC sequences nerimux accepts but does not model:
     ESC %  <final>   charset selection (ESC % G = UTF-8, which nerimux already is)
   Consuming the trailing byte avoids it printing as a stray char (the bug when
   the introducer was unhandled and the sequence aborted)."
  (lambda (screen byte)
    (declare (ignore screen byte))
    #'ground-state))

(defun make-announcer-k ()
  "Return a CPS state for ESC SP: F is S7C1T, G is S8C1T, and any other final (the
   ANSI conformance levels L, M and N) is consumed without effect."
  (lambda (screen byte)
    (declare (type screen screen) (type (unsigned-byte 8) byte))
    (case byte
      (#x46 (select-c1-transmission screen :7bit))
      (#x47 (select-c1-transmission screen :8bit)))
    #'ground-state))

(defun make-hash-line-size-k ()
  "Return a CPS state for ESC #, the next byte is a DEC line-size / alignment
   selector:
     #x38 '8' → DECALN: fill the screen with 'E' (the alignment test pattern).
     '3'/'4'  → DECDHL (double-height line top/bottom): recorded per row.
     '5'      → DECSWL (single-width line): clears the row's size flag.
     '6'      → DECDWL (double-width line): recorded per row.
   Transitions use the shared logical-width action, including cursor clamping
   and discarding the inaccessible right half. Returns to ground."
  (lambda (screen byte)
    (declare (type screen screen) (type (unsigned-byte 8) byte))
    (case byte
      (#x38 (decaln-action screen))
      ((#x33 #x34 #x36)
       (nerimux/terminal/actions::designate-line-size screen (code-char byte)))
      (#x35 (nerimux/terminal/actions::designate-line-size screen nil)))
    #'ground-state))
