(in-package #:nerimux/terminal/actions)

;;; Where the prompts and the output of commands are, read from the marks OSC 133 had
;;; put on their cells.  The marks move and vanish with the text, so there is nothing
;;; to keep in step with scrolling, erasing or resizing.  Lines are numbered as in
;;; SCREEN-TEXT-LINE.

(defun map-lines-upward (function screen)
  "Call FUNCTION with the number of each line, from the last to the oldest, a vector
   that holds its cells, and where they start and end there."
  (let ((width (screen-width screen)) (top (screen-top-line screen)))
    (loop for row from (1- (screen-height screen)) downto 0
          do (funcall function (+ top row) (screen-grid screen) (row-start screen row)
                      (+ (row-start screen row) width)))
    (unless (screen-alt-cells screen)
      (do-history (cells (screen-history screen) :age age)
        (funcall function (- top age 1) cells 0 (length cells))))))

(defun %zone-kind (cell) (logand +mark-output+ (cell-marks cell)))
(defun %zone-start-p (cell) (logtest +mark-zone-start+ (cell-marks cell)))

(defun screen-prompt-lines (screen)
  "The numbers of the lines a prompt starts on, in ascending order."
  (let ((numbers '()))
    (map-lines-upward
     (lambda (number cells start end)
       (when (find-if (lambda (cell)
                        (and (%zone-start-p cell) (= +mark-prompt+ (%zone-kind cell))))
                      cells :start start :end end)
         (push number numbers)))
     screen)
    numbers))

(defun screen-last-output (screen)
  "The first cell of the output of the last command that wrote something and the one
   after the last, each as (LINE . COLUMN), or NIL."
  (let ((first nil) (after nil))
    (map-lines-upward
     (lambda (number cells start end)
       (loop for index from (1- end) downto start
             for cell = (aref cells index)
             for output-p = (= +mark-output+ (%zone-kind cell))
             when (logtest +mark-occupied+ (cell-marks cell))
               do (cond (output-p
                         (setf first (cons number (- index start)))
                         (unless after (setf after (cons number (1+ (- index start)))))
                         (when (%zone-start-p cell)
                           (return-from screen-last-output (values first after))))
                        (after (return-from screen-last-output (values first after))))))
     screen)
    (values first after)))
