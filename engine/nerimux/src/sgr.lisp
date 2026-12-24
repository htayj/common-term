(in-package #:nerimux/terminal/sgr)

(defun %apply-sgr-parameters (screen parameters)
  "Consume PARAMETERS iteratively and apply each SGR arm to SCREEN."
  (let ((tail parameters))
    (loop while tail
          do (let ((parameter (first tail)))
               (cond
                 ((consp parameter)
                   (%apply-sgr-group screen parameter)
                   (setf tail (rest tail)))
                 ((member parameter '(38 48 58))
                  (setf tail (%apply-sgr-color-arm screen tail)))
                 (t
                   (%dispatch-sgr-code screen parameter)
                   (setf tail (rest tail))))))
    (values)))

(defun apply-sgr (screen params)
  "Apply SGR parameter values PARAMS to SCREEN; NIL means reset."
  (%apply-sgr-parameters screen (or params '(0))))

(defconstant +sgr-stack-limit+
  10
  "Entries the XTPUSHSGR stack holds, as in xterm.")

(defun %selected-bits (selectors table)
  (loop for (selector . bit) in table
        when (member selector selectors)
          sum bit))

(defun %merge-selected-bits (saved current mask)
  (logior (logand saved mask) (logandc2 current mask)))

(defun push-sgr (screen params)
  "XTPUSHSGR (CSI Pm # {): save the pen, or only the attributes PARAMS name by
   their SGR codes, with 30 for the foreground and 31 for the background."
  (if (< (length (screen-sgr-stack screen)) +sgr-stack-limit+)
      (push (list (remove 0 params)
                  (screen-cur-fg screen) (screen-cur-bg screen)
                  (screen-cur-attrs screen) (screen-cur-attrs2 screen)
                  (screen-cur-ul-color screen))
            (screen-sgr-stack screen))
      (incf (screen-sgr-stack-overflow screen))))

(defun %restore-sgr-entry (screen selectors fg bg attrs attrs2 ul-color)
  (let ((all-p (null selectors)))
    (when (or all-p (member 30 selectors)) (setf (screen-cur-fg screen) fg))
    (when (or all-p (member 31 selectors)) (setf (screen-cur-bg screen) bg))
    (when all-p (setf (screen-cur-ul-color screen) ul-color))
    (setf (screen-cur-attrs screen)
          (%merge-selected-bits
           attrs (screen-cur-attrs screen)
           (if all-p
               #xFF
               (%selected-bits selectors
                               (list (cons 1 +attr-bold+) (cons 2 +attr-dim+)
                                     (cons 3 +attr-italic+) (cons 4 +attr-underline+)
                                     (cons 5 +attr-blink+) (cons 7 +attr-reverse+)
                                     (cons 8 +attr-conceal+)
                                     (cons 9 +attr-strikethrough+)))))
          (screen-cur-attrs2 screen)
          (%merge-selected-bits
           attrs2 (screen-cur-attrs2 screen)
           (if all-p
               #xFF
               (%selected-bits selectors
                               (list (cons 4 (logior +attr2-curly-underline+
                                                     +attr2-dotted-underline+
                                                     +attr2-dashed-underline+))
                                     (cons 21 +attr2-double-underline+))))))))

(defun pop-sgr (screen)
  "XTPOPSGR (CSI # }): restore what the newest XTPUSHSGR saved and drop its entry.
   Attributes it did not save, and the pen when the stack is empty, stay as they are."
  (cond ((plusp (screen-sgr-stack-overflow screen))
         (decf (screen-sgr-stack-overflow screen)))
        ((screen-sgr-stack screen)
         (apply #'%restore-sgr-entry screen (pop (screen-sgr-stack screen))))))
