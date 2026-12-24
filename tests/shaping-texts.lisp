;;;; Generated rows of cells to shape: ligatures, marks, joined scripts and nonsense,
;;;; for the display and GPU tests.
(in-package #:lispterm.display)

(defun shaping-test-font-file (name)
  (namestring (asdf:system-relative-pathname
               "lispterm" (format nil ".build/test-tools/share/fonts/~A" name))))

(defparameter *shaping-test-words*
  '("!==" "->" "=>" "<=" ">=" "fi" "www" "0x1F" "==" "===" ">>=" "|>" "::" "<->" "/*" "*/"
    "a" "b" "if" "x" "1x0" "fi->" "-->" "a-" ">" "ab" "c" "L" "!=" "<!--" "#{" "0" "f" "i"))

(defparameter *shaping-test-marks* '(#x301 #x323 #x302 #x308 #x20d7 #x327 #x30a))

(defparameter *shaping-test-arabic*
  '(#x633 #x644 #x627 #x645 #x628 #x62a #x646 #x64a #x647 #x631 #x62f #x639 #x64e #x651 #x640))

(defparameter *shaping-test-indic*
  '(#x915 #x93f #x94d #x937 #x924 #x930 #x92e #x947 #x902 #x93e #x928 #x9b7 #xb95 #xbbf))

(defun generated-shaping-row (state columns &key plain)
  "COLUMNS cells in stretches of one look. With PLAIN they are text of single characters
that need no shaping but for ligatures; otherwise some are clusters with marks, of
scripts that join or reorder, read from right to left, wide, or nonsense."
  (let ((cells '()) (look '()) (rtl nil))
    (labels ((pick (list) (nth (random (length list) state) list))
             (new-look ()
               (setf rtl (and (not plain) (zerop (random 4 state)))
                     look (append (when (zerop (random 4 state)) '(:bold t))
                                  (when (zerop (random 5 state)) '(:italic t))
                                  (when (zerop (random 6 state)) '(:inverse t))
                                  (when (zerop (random 6 state)) '(:faint t))
                                  (when (zerop (random 6 state))
                                    (list :underline (pick '(:single :double :curly :dotted))))
                                  (list :fg (random #x1000000 state) :bg (random #x1000000 state)))))
             (add (char &optional combining (width 1))
               (push (apply #'make-cell :char char :combining combining :width width :rtl rtl look)
                     cells)
               (when (= width 2)
                 (push (apply #'make-cell :char #\Space :width 0 look) cells)))
             (marks () (loop repeat (1+ (random 3 state))
                             collect (code-char (pick *shaping-test-marks*)))))
      (new-look)
      (loop while (< (length cells) columns)
            do (when (zerop (random 4 state)) (new-look))
               (case (if plain (random 3 state) (random 12 state))
                 ((0 1 2 3) (loop for char across (pick *shaping-test-words*) do (add char)))
                 (4 (add #\Space))
                 (5 (add (pick '(#\a #\b #\c #\e #\o)) (marks)))
                 ((6 7) (loop repeat (1+ (random 6 state))
                              do (let ((code (pick *shaping-test-arabic*)))
                                   (if (and cells (member code '(#x64e #x651))
                                            (plusp (cell-width (first cells))))
                                       (setf (cell-combining (first cells))
                                             (append (cell-combining (first cells))
                                                     (list (code-char code))))
                                       (add (code-char code))))))
                 (8 (loop repeat (1+ (random 5 state))
                          do (let ((code (pick *shaping-test-indic*)))
                               (if (and cells (member code '(#x94d #x902 #x947))
                                        (plusp (cell-width (first cells))))
                                   (setf (cell-combining (first cells))
                                         (append (cell-combining (first cells))
                                                 (list (code-char code))))
                                   (add (code-char code))))))
                 (9 (add (code-char (pick '(#x4e2d #x6587 #xac00))) (when (zerop (random 3 state)) (marks)) 2))
                 (10 (add (code-char (+ #x21 (random #x2ff0 state)))
                          (when (zerop (random 2 state))
                            (loop repeat (1+ (random 3 state))
                                  collect (code-char (pick '(#x200d #x301 #xfe0f #x94d #x651 #x20e3)))))))
                 (11 (add (pick '(#\( #\) #\[ #\<)))))))
    (let ((row (subseq (nreverse cells) 0 columns)))
      ;; A wide cell cut off at the end of the row is made narrow.
      (let ((last (first (last row))))
        (when (= 2 (cell-width last)) (setf (cell-width last) 1)))
      row)))
