(in-package #:nerimux/terminal/actions)

;;; Inline images of iTerm2, OSC 1337 ; File = KEY=VALUE;... : Base64 data.

(defun %inline-arguments (text)
  "The KEY=VALUE pairs of TEXT, as an association list of strings."
  (loop for field in (lispterm.engine.compat:split-string text :separator #\;)
        for equals = (position #\= field)
        when equals
          collect (cons (subseq field 0 equals) (subseq field (1+ equals)))))

(defun %inline-size (text cell-size available)
  "The pixels TEXT stands for: N cells, Npx pixels or N% of the AVAILABLE ones.  NIL
   for auto and for anything else."
  (let* ((end (or (position-if-not #'digit-char-p text) (length text)))
         (number (%parse-graphics-integer (subseq text 0 end)))
         (unit (subseq text end)))
    (when (and number (plusp number))
      (let ((size (cond ((string= unit "") (* number cell-size))
                        ((string= unit "px") number)
                        ((string= unit "%") (floor (* number available) 100)))))
        (and size (max 1 (min size +maximum-image-dimension+)))))))

(defun %fitted-size (width height box-width box-height)
  "The largest size with the proportions of WIDTH by HEIGHT that fits the box."
  (let ((scale (min (/ box-width width) (/ box-height height))))
    (values (max 1 (round (* scale width))) (max 1 (round (* scale height))))))

(defun %inline-layout (screen arguments width height)
  "Where a WIDTH by HEIGHT picture goes.  With one size given the other follows from
   the proportions; with both the picture is centred in them.  A picture without a
   size that is wider than the screen is made to fit."
  (multiple-value-bind (cell-width cell-height) (graphics-cell-size screen)
    (flet ((argument (key default)
             (or (cdr (assoc key arguments :test #'string-equal)) default)))
      (let* ((screen-width (* cell-width (screen-width screen)))
             (keep-p (string/= "0" (argument "preserveAspectRatio" "1")))
             (box-width (%inline-size (argument "width" "auto") cell-width screen-width))
             (box-height (%inline-size (argument "height" "auto") cell-height
                                       (* cell-height (screen-height screen)))))
        (unless (or box-width box-height (<= width screen-width))
          (setf box-width screen-width
                keep-p t))
        (multiple-value-bind (drawn-width drawn-height)
            (if (and keep-p (or box-width box-height))
                (%fitted-size width height
                              (or box-width +maximum-image-dimension+)
                              (or box-height +maximum-image-dimension+))
                (values (or box-width width) (or box-height height)))
          (let ((box-width (or box-width drawn-width))
                (box-height (or box-height drawn-height)))
            (make-graphics-layout
             :source-x 0 :source-y 0 :source-width width :source-height height
             :offset-x (floor (- box-width drawn-width) 2)
             :offset-y (floor (- box-height drawn-height) 2)
             :width drawn-width :height drawn-height
             :columns (ceiling box-width cell-width)
             :rows (ceiling box-height cell-height))))))))

(defun show-inline-file (screen octets)
  "Show the file that OCTETS, what follows File=, hold, if it is a PNG picture meant
   to be seen.  The cursor ends right of the picture on its last line.  Nothing is
   answered, so what cannot be shown is ignored."
  (let ((colon (position (char-code #\:) octets)))
    (when (and colon (profile-inline-images (screen-profile screen)))
      (let ((arguments (%inline-arguments (map 'string #'code-char (subseq octets 0 colon)))))
        (flet ((flag-p (key)
                 (equal "1" (cdr (assoc key arguments :test #'string-equal)))))
          (when (flag-p "inline")
            (handler-case
                (multiple-value-bind (width height pixels)
                    (decode-png (decode-graphics-payload
                                 (delete-if (lambda (octet) (<= octet #x20))
                                            (subseq octets (1+ colon)))))
                  (let ((image (store-graphics-image screen '() width height pixels))
                        (layout (%inline-layout screen arguments width height))
                        (column (screen-cursor-x screen))
                        (stay-p (flag-p "doNotMoveCursor")))
                    (add-graphics-placement screen image layout (if stay-p :stay :last-line))
                    (unless stay-p
                      (move-cursor-right-of-picture screen column layout))))
              (graphics-failure () nil))))))))
