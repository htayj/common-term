(in-package #:nerimux/terminal/parser)

(defun %scale-hex-channel (channel)
  "Scale a 4-bit or 8-bit hex channel to 8-bit integer."
  (if (< channel 16)
      (* channel 17)
      channel))

(defun %parse-hash-color (hex)
  "Parse a #RGB or #RRGGBB hex string (without the leading #) to 0xRRGGBB, or NIL."
  (case (length hex)
    (6 (let ((rgb (lispterm.engine.compat:parse-integer-or-nil hex :radix 16)))
         (when (typep rgb (quote (unsigned-byte 24))) rgb)))
    (3
     (let ((r (lispterm.engine.compat:parse-integer-or-nil (subseq hex 0 1) :radix 16))
           (g (lispterm.engine.compat:parse-integer-or-nil (subseq hex 1 2) :radix 16))
           (b (lispterm.engine.compat:parse-integer-or-nil (subseq hex 2 3) :radix 16)))
       (when (and r g b)
         (logior (ash (%scale-hex-channel r) 16)
                 (ash (%scale-hex-channel g) 8)
                 (%scale-hex-channel b)))))
    (otherwise nil)))

(defun %scale-rgb-channel (value digits)
  "Scale VALUE (a hex channel of DIGITS hex digits, 1-4) to an 8-bit integer."
  (case digits
    (1 (%scale-hex-channel value))
    (2 value)
    (3 (ldb (byte 8 4) value))
    (4 (ldb (byte 8 8) value))))

(defun %parse-rgb-color (spec)
  "Parse rgb:R/G/B where each channel is 1-4 hex digits.

   HOST-KIT:SPLIT-STRING, not a regex: the delimiter is the single fixed
   character #\\/, so compiling a pattern to find it buys nothing.

   This also TIGHTENS one case.  cl-ppcre:split drops trailing empty fields, so
   the malformed `rgb:1/2/3/` split into exactly three parts and was accepted as
   a colour.  SPLIT-STRING keeps them (as the upstream split operation would), giving four
   parts and a rejection, which is what xterm's rgb: syntax, exactly three
   channels, actually calls for."
  (let* ((parts (lispterm.engine.compat:split-string spec :separator #\/))
         (valid (= (length parts) 3)))
    (when valid
      (let ((channels
             (mapcar
              (lambda (s)
                (and (> (length s) 0)
                     (<= (length s) 4)
                     (lispterm.engine.compat:parse-integer-or-nil s :radix 16)))
              parts)))
        (when (every (lambda (channel) (typep channel (quote (unsigned-byte 16)))) channels)
          (destructuring-bind (r g b) channels
            (let ((r (%scale-rgb-channel r (length (first parts))))
                  (g (%scale-rgb-channel g (length (second parts))))
                  (b (%scale-rgb-channel b (length (third parts)))))
              (logior (ash r 16) (ash g 8) b))))))))

(defun %parse-osc-color (spec)
  "Parse an X11/xterm colour SPEC to a 24-bit 0xRRGGBB integer, or NIL."
  (when (and (stringp spec) (> (length spec) 0))
    (cond
      ((char= (char spec 0) #\#) (%parse-hash-color (subseq spec 1)))
      ((and (>= (length spec) 4) (string-equal (subseq spec 0 4) "rgb:"))
       (%parse-rgb-color (subseq spec 4)))
      (t nil))))

(defun %osc-hex-channel (byte)
  "Format an 8-bit BYTE as a four-digit uppercase hex channel for OSC replies."
  (format nil "~(~4,'0X~)" (* byte #x101)))

(defun %osc-rgb-components (rgb)
  "Return the 8-bit R, G and B components of RGB (0xRRGGBB)."
  (values (ldb (byte 8 16) rgb) (ldb (byte 8 8) rgb) (ldb (byte 8 0) rgb)))

(defparameter *string-terminator* (format nil "~C\\" #\Escape))

(defun %osc-terminator (raw-sequence)
  "How to end the reply to RAW-SEQUENCE, the octets of an OSC query: as it ended."
  (if (and raw-sequence (plusp (length raw-sequence))
           (= #x07 (aref raw-sequence (1- (length raw-sequence)))))
      (string (code-char #x07))
      *string-terminator*))

(defun %osc-rgb-reply (prefix rgb &optional (terminator *string-terminator*))
  "Build an OSC reply with PREFIX followed by rgb:RRRR/GGGG/BBBB data."
  (multiple-value-bind (r g b) (%osc-rgb-components rgb)
    (format nil
            "~C~A~A/~A/~A~A"
            #\Escape
            prefix
            (%osc-hex-channel r)
            (%osc-hex-channel g)
            (%osc-hex-channel b)
            terminator)))

(defun %osc-color-reply (command rgb &optional (terminator *string-terminator*))
  "Build the OSC reply reporting RGB (0xRRGGBB) for an OSC COMMAND query."
  (%osc-rgb-reply (format nil "]~D;rgb:" command) rgb terminator))

(defun %osc-color-command (screen command body current-rgb set-fn
                           &optional (terminator *string-terminator*))
  "Handle an OSC 10, 11 or 12 colour command."
  (if (string= body "?")
      (screen-enqueue-reply screen (%osc-color-reply command current-rgb terminator))
      (let ((rgb (%parse-osc-color body)))
        (when rgb
          (funcall set-fn rgb)))))

(defun %osc4-reply (index rgb &optional (terminator *string-terminator*))
  "Build the OSC 4 palette reply for INDEX with RGB value 0xRRGGBB."
  (%osc-rgb-reply (format nil "]4;~D;rgb:" index) rgb terminator))

(defun %osc-split-fields (body)
  "Split OSC 4 BODY into a list of non-empty fields separated by ';'."
  (loop with start = 0
        for pos = (position #\; body :start start)
        collect (subseq body start pos)
        while pos
        do (setf start (1+ pos))))

(defun %handle-osc-4 (screen body &optional (terminator *string-terminator*))
  "Handle OSC 4 (set/query palette colours)."
  (let ((fields (%osc-split-fields body)))
    (loop for (index-spec spec) on fields by #'cddr
          while spec
          for index = (lispterm.engine.compat:parse-integer-or-nil index-spec
                                                         :junk-allowed
                                                         t)
          when index
            do (if (string= spec "?")
                   (let ((rgb (screen-palette-color screen index)))
                     (when rgb
                       (screen-enqueue-reply screen (%osc4-reply index rgb terminator))))
                   (let ((rgb (%parse-osc-color spec)))
                     (when rgb
                       (%palette-override-set screen index rgb)))))))

(defun %handle-osc-104 (screen body)
  "Handle OSC 104 (reset palette colours)."
  (let ((fields (%osc-split-fields body)))
    (if (or (null fields)
            (and (= (length fields) 1) (string= (first fields) "")))
        (%palette-override-clear-all screen)
        (dolist (index-spec fields)
          (let ((index
                 (lispterm.engine.compat:parse-integer-or-nil index-spec :junk-allowed t)))
            (when index
              (%palette-override-clear screen index)))))))
