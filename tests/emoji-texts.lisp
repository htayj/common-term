;;;; Generated texts of emoji, well formed and not, for the display and GPU tests.
(in-package #:lispterm.display)

(defun emoji-test-font-file (name)
  (namestring (asdf:system-relative-pathname
               "lispterm" (format nil ".build/test-tools/share/fonts/~A" name))))

(defparameter *emoji-test-bases*
  '(#x1f600 #x1f44d #x1f468 #x1f469 #x1f467 #x1f3f4 #x1f525 #x1f308 #x1f5e8 #x2764 #x2600
    #x261d #xa9 #x203c #x231a #x3030 #x3297 #x1f202 #x1f3fd #x1fae0 #x1fbff #x31 #x23))

(defun generated-emoji-cluster (state)
  "One cluster as a list of characters, often a valid emoji, sometimes nonsense."
  (labels ((pick (list) (nth (random (length list) state) list))
           (selector () (pick '(() () (#xfe0f) (#xfe0f) (#xfe0e))))
           (tone () (when (zerop (random 3 state)) (list (+ #x1f3fb (random 5 state)))))
           (element () (append (list (pick *emoji-test-bases*)) (selector) (tone)))
           (indicator () (+ #x1f1e6 (random 26 state))))
    (mapcar #'code-char
            (case (random 8 state)
              ((0 1) (element))
              ((2 3) (append (element) (loop repeat (1+ (random 4 state)) append (cons #x200d (element)))))
              (4 (if (zerop (random 3 state))
                     (list (pick '(#x1f1e9 #x1f1ea)) (pick '(#x1f1e9 #x1f1ea)))
                     (loop repeat (1+ (random 3 state)) collect (indicator))))
              (5 (append (list (pick '(#x23 #x2a #x30 #x31 #x39))) (selector) (list #x20e3)))
              (6 (append (list #x1f3f4) (loop repeat (random 6 state) collect (+ #xe0061 (random 26 state)))
                         (when (plusp (random 4 state)) (list #xe007f))))
              (7 (loop repeat (1+ (random 6 state))
                       collect (pick (append '(#x200d #xfe0e #xfe0f #x20e3 #x1f3ff #x301 #xe007f #x41)
                                             *emoji-test-bases*))))))))
