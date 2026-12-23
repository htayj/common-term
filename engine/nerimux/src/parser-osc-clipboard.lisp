(in-package #:nerimux/terminal/parser)

(defvar *osc52-handler*
  nil
  "A function of two arguments (screen, text) called when OSC 52 clipboard
   data is received from a pane's SCREEN.  Wired to %osc52-inbound-passthrough
   at load time, at the bottom of this file (after osc52-clipboard-sequence,
   which it calls, is defined).")

(defparameter +base64-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  "The standard (RFC 4648 §4) Base64 alphabet, shared by %base64-decode and
   %base64-encode so both stay in sync should a variant ever be needed.")

(defun %alphabet-index (alphabet char)
  "Return the zero-based index of CHAR in ALPHABET, or NIL if absent."
  (position char alphabet :test #'char=))

(defun %b64-byte0 (index-a index-b)
  (logior (ash index-a 2) (ldb (byte 2 4) index-b)))

(defun %b64-byte1 (index-b index-c)
  (logior (ash (ldb (byte 4 0) index-b) 4) (ldb (byte 4 2) index-c)))

(defun %b64-byte2 (index-c index-d)
  (logior (ash (ldb (byte 2 0) index-c) 6) index-d))

(defun %decode-base64-group (alphabet encoded-string group-start)
  "Decode one 4-character Base64 group starting at GROUP-START in ENCODED-STRING.
   Returns (values byte0-or-nil byte1-or-nil byte2-or-nil)."
  (let* ((index-a (%alphabet-index alphabet (char encoded-string group-start)))
         (index-b
          (%alphabet-index alphabet (char encoded-string (1+ group-start))))
         (index-c
          (%alphabet-index alphabet (char encoded-string (+ group-start 2))))
         (index-d
          (%alphabet-index alphabet (char encoded-string (+ group-start 3)))))
    (when (and index-a index-b)
      (values (%b64-byte0 index-a index-b)
              (when index-c
                (%b64-byte1 index-b index-c))
              (when index-d
                (%b64-byte2 index-c index-d))))))

(defun %base64-decode (encoded-string)
  "Decode Base64-encoded ENCODED-STRING into a byte vector."
  (when (and (stringp encoded-string) (zerop (mod (length encoded-string) 4)))
    (let* ((alphabet +base64-alphabet+)
           (input-length (length encoded-string))
           (output
            (make-array 0
                        :element-type
                        '(unsigned-byte 8)
                        :fill-pointer
                        0
                        :adjustable
                        t)))
      (loop for group-start from 0 below input-length by 4
            do (multiple-value-bind (byte0 byte1 byte2)
                   (%decode-base64-group alphabet encoded-string group-start)
                 (when byte0
                   (vector-push-extend byte0 output))
                 (when byte1
                   (vector-push-extend byte1 output))
                 (when byte2
                   (vector-push-extend byte2 output))))
      output)))

(defun %base64-encode (bytes)
  "Encode a sequence of (unsigned-byte 8) BYTES to a padded Base64 string."
  (let ((alphabet +base64-alphabet+)
        (n (length bytes)))
    (with-output-to-string (out)
      (loop for i from 0 below n by 3
            for b0 = (aref bytes i)
            for b1 = (and (< (1+ i) n) (aref bytes (1+ i)))
            for b2 = (and (< (+ i 2) n) (aref bytes (+ i 2)))
            do (let* ((x (ash b0 -2))
                      (y
                       (logior (ash (ldb (byte 2 0) b0) 4)
                               (if b1
                                   (ash b1 -4)
                                   0)))
                      (z
                       (if b1
                           (logior (ash (ldb (byte 4 0) b1) 2)
                                   (if b2
                                       (ash b2 -6)
                                       0))
                           64))
                      (w
                       (if b2
                           (ldb (byte 6 0) b2)
                           64)))
                 (write-char (char alphabet x) out)
                 (write-char (char alphabet y) out)
                 (write-char
                  (if (< (1+ i) n)
                      (char alphabet z)
                      #\=)
                  out)
                 (write-char
                  (if (< (+ i 2) n)
                      (char alphabet w)
                      #\=)
                  out))))))

(defun osc52-clipboard-sequence (text &optional (selectors "c"))
  "Build the OSC 52 sequence that sets SELECTORS to TEXT, which is also the one
   that reports them."
  (format nil
          "~C]52;~A;~A~C\\"
          #\Escape
          selectors
          (%base64-encode (lispterm.engine.compat:string-to-octets text :encoding :utf-8))
          #\Escape))

(defparameter *maximum-pending-selection-reads* 16
  "Reads beyond this many awaiting the host are dropped.")

(defun %selector-selection (selector)
  "The desktop selection an OSC 52 selector letter names.  The secondary
   selection and the cut buffers are not kept."
  (case selector
    (#\c :clipboard)
    ((#\p #\s) :primary)))

(defun %osc52-selectors (parameter)
  "The selector letters in PARAMETER.  An empty one means s0, as in xterm."
  (if (string= parameter "")
      "s0"
      (remove-if-not (lambda (char) (find char "cpqs01234567")) parameter)))

(defun %osc52-selections (selectors)
  (remove-duplicates (remove nil (map 'list #'%selector-selection selectors))
                     :from-end t))

(defun %own-selection (screen selection text)
  "Make TEXT the contents of SELECTION and ask the host to claim it, in place of
   any earlier claim the host has not taken yet."
  (setf (getf (screen-selections screen) selection) text
        (screen-selection-requests screen)
        (cons (list :write selection text)
              (remove-if (lambda (request)
                           (and (eq (first request) :write) (eq (second request) selection)))
                         (screen-selection-requests screen)))))

(defun release-selection (screen selection)
  "Forget SELECTION's contents: another client owns it now."
  (remf (screen-selections screen) selection)
  screen)

(defun take-selection-requests (screen)
  "Return the selection requests for the host oldest first, and clear them.
   Each is (:write SELECTION TEXT) or (:read SELECTION SELECTORS)."
  (prog1 (reverse (screen-selection-requests screen))
    (setf (screen-selection-requests screen) nil)))

(defun discard-selection-reads (screen)
  "Drop reads no host has taken, so that they are not answered long after the
   application asked."
  (setf (screen-selection-requests screen)
        (remove :read (screen-selection-requests screen) :key #'first)))

(defun answer-selection-read (screen selectors text)
  "Report TEXT as the contents of SELECTORS.  NIL, for a selection that has no
   text, is reported as empty."
  (when (profile-allow-osc52-read (screen-profile screen))
    (screen-enqueue-reply screen (osc52-clipboard-sequence (or text "") selectors))))

(defun %osc52-read (screen selectors)
  "Answer from the screen when it owns the selection, so that the report keeps
   its place among the other replies.  Otherwise leave the read to the host."
  (when (and (profile-allow-osc52-read (screen-profile screen))
             (string/= selectors ""))
    (let* ((selection (first (%osc52-selections selectors)))
           (text (getf (screen-selections screen) selection)))
      (cond ((or text (null selection))
             (answer-selection-read screen selectors text))
            ((< (count :read (screen-selection-requests screen) :key #'first)
                *maximum-pending-selection-reads*)
             (push (list :read selection selectors) (screen-selection-requests screen)))))))

(defun %osc52-inbound-passthrough (screen text &optional (selectors "c"))
  "Give the selections SELECTORS names the contents TEXT, and queue the rebuilt
   escape sequence for a host that is itself a terminal client."
  (when (and (profile-allow-osc52-write (screen-profile screen))
             (string/= selectors ""))
    (push (osc52-clipboard-sequence text selectors) (screen-clipboard-queue screen))
    (dolist (selection (%osc52-selections selectors))
      (%own-selection screen selection text))))

(defun initialize-osc52-handler ()
  "Wire the OSC 52 clipboard handler to the pass-through above.  Called once
   at load time; separated from top-level to make the coupling explicit and
   allow re-initialisation if the handler variable is reset."
  (setf *osc52-handler* #'%osc52-inbound-passthrough))

(initialize-osc52-handler)
