;;;; Saving settings in custom.lisp. The file has one CONFIGURE form that is
;;;; rewritten in place; whatever else is in it stays as it is.
(in-package #:lispterm)

(defparameter *option-order*
  '(:theme :foreground :background :cursor-color :selection-foreground :selection-background
    :palette :font :font-size :bold-font :italic-font :bold-italic-font :emoji-font :font-features :ligatures :rows :columns :backend :renderer :title :window-class :decorations :input-method :term
    :padding :center-grid :background-opacity :resize-increments
    :scrollbar :search-regexp :profile :settings :keys)
  "The order in which options are written; others follow in that of their names.")

(defun configure-form-options (form)
  "The options of FORM when it is a call of CONFIGURE with nothing to evaluate, and
whether it is."
  (flet ((literal-p (argument)
           (or (typep argument '(or keyword string number pathname null (eql t)))
               (and (consp argument) (eq 'quote (first argument)) (= 2 (length argument))))))
    (if (and (consp form) (eq 'configure (first form)) (listp (cdr (last form)))
             (evenp (length (rest form)))
             (loop for (name) on (rest form) by #'cddr always (keywordp name))
             (every #'literal-p (rest form)))
        (values (loop for (name value) on (rest form) by #'cddr
                      append (list name (if (consp value) (second value) value)))
                t)
        (values nil nil))))

(defun call-with-custom-syntax (function)
  (unless (find-package '#:common-term-user)
    (make-package '#:common-term-user :use '(#:cl)))
  (with-standard-io-syntax
    (let ((*package* (find-package '#:common-term-user)) (*read-eval* nil))
      (funcall function))))

(defun form-start (text start)
  "Where the form after START begins in TEXT, past any blanks and comments."
  (loop
    (let ((next (position-if-not (lambda (char) (member char '(#\Space #\Tab #\Newline #\Return #\Page)))
                                 text :start start)))
      (cond ((null next) (return (length text)))
            ((char= #\; (char text next))
             (setf start (or (position #\Newline text :start next) (length text))))
            ((eql next (search "#|" text :start2 next))
             (setf start (block-comment-end text next)))
            (t (return next))))))

(defun block-comment-end (text start)
  (loop with depth = 0
        for index = start then (+ index step)
        for pair = (subseq text (min index (length text)) (min (+ index 2) (length text)))
        for step = (cond ((string= pair "#|") (incf depth) 2)
                         ((string= pair "|#") (decf depth) 2)
                         (t 1))
        when (or (zerop depth) (string= pair "")) return (min (+ index step) (length text))))

(defun saved-options (text)
  "The options of the last CONFIGURE form in TEXT that can be rewritten, and where it
begins and ends, or NIL."
  (call-with-custom-syntax
   (lambda ()
     (loop with options = nil with from = nil with to = nil
           for start = 0 then end
           for (form end) = (multiple-value-list (read-from-string text nil text :start start))
           until (eq form text)
           do (multiple-value-bind (found found-p) (configure-form-options form)
                (when found-p
                  (setf options found to (position #\) text :end end :from-end t)
                        from (form-start text start))))
           finally (return (values options from (and to (1+ to))))))))

(defun merge-options (options changes)
  "OPTIONS with CHANGES made as a later call of CONFIGURE makes them."
  (flet ((merge-plist (old new test)
           (loop for (name value) on new by #'cddr
                 for tail = (loop for cell on old by #'cddr
                                  when (funcall test name (first cell)) return cell)
                 do (if tail
                        (setf (second tail) value)
                        (setf old (append old (list name value))))
                 finally (return old))))
    (let ((options (copy-tree options)))
      (when (member :theme changes)
        (dolist (name *color-options*) (remf options name)))
      (loop for (name value) on changes by #'cddr
            do (setf (getf options name)
                     (case name
                       (:settings (merge-plist (getf options name) value #'eq))
                       (:keys (merge-plist (getf options name) value #'equal))
                       (t value))))
      options)))

(defun saved-value (name value)
  (flet ((text (color) (and color (color-text color))))
    (cond ((eq name :palette) (mapcar #'text (parse-color-option name value)))
          ((member name *color-options*) (text (parse-color-option name value)))
          (t value))))

(defun write-options (options stream)
  "Write a CONFIGURE form that LOAD reads as OPTIONS. The same options always give
the same text. A value that could not be read back is an error."
  (let ((names (sort (loop for (name) on options by #'cddr collect name) #'string<)))
    (format stream "(common-term:configure")
    (dolist (name (stable-sort names #'< :key (lambda (name)
                                                (or (position name *option-order*)
                                                    (length *option-order*)))))
      (let ((value (saved-value name (getf options name))))
        (format stream "~% ~(~S~) " name)
        (cond ((atom value) (write-atom value stream))
              (t (let ((indent (+ 5 (length (string name)))))
                   (format stream "'(")
                   (loop with step = (if (member name '(:settings :keys)) 2 8)
                         for (element . rest) on value for index from 1
                         do (write-atom element stream)
                            (when rest
                              (if (zerop (mod index step))
                                  (format stream "~%~V@T" indent)
                                  (write-char #\Space stream))))
                   (write-char #\) stream))))))
    (write-char #\) stream)))

(defun write-atom (value stream)
  (let ((*print-case* :downcase))
    (prin1 (if (stringp value) (coerce value '(simple-array character (*))) value) stream)))

(defun file-text (file)
  (if (probe-file file) (uiop:read-file-string file :external-format :utf-8) ""))

(defun replace-file (file text)
  "Give FILE the contents TEXT so that a reader, or a crash, finds the old ones or the
new. A symbolic link stays one."
  (ensure-directories-exist file)
  (let* ((file (or (probe-file file) file))
         (mode (when (probe-file file)
                 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (uiop:native-namestring file))))))
         (new (format nil "~A.~D.new" (uiop:native-namestring file) (sb-posix:getpid)))
         (done-p nil))
    (unwind-protect
         (progn
           (with-open-file (out (uiop:parse-native-namestring new)
                                :direction :output :if-exists :supersede :external-format :utf-8)
             (write-string text out)
             (finish-output out)
             (sb-posix:fsync (sb-sys:fd-stream-fd out)))
           (when mode (sb-posix:chmod new mode))
           (sb-posix:rename new (uiop:native-namestring file))
           (setf done-p t))
      (unless done-p
        ; mallet:suppress no-ignore-errors -- the error that ended the save is the one to report
        (ignore-errors (sb-posix:unlink new))))
    file))

(defun save-configuration (&rest changes)
  "Save CHANGES, options as CONFIGURE takes them, in custom.lisp, and return the file.
Those saved before stay unless CHANGES gives them another value. A file that cannot
be read is left alone and signals an error. The windows follow it only after
RELOAD-CONFIGURATION, and init.lisp still has the last word."
  (let ((*configuration* '()) (*key-bindings* '()) (*window-options* '()))
    (apply #'configure changes)
    (apply #'lispterm.engine:make-profile :default (getf *configuration* :settings)))
  (let* ((file (configuration-file "custom")) (text (file-text file)))
    (multiple-value-bind (options start end) (saved-options text)
      (let ((form (call-with-custom-syntax
                   (lambda ()
                     (with-output-to-string (out)
                       (write-options (merge-options options changes) out))))))
        (replace-file file
                      (if start
                          (concatenate 'string (subseq text 0 start) form (subseq text end))
                          (format nil "~A~:[~;~%~]~A~%" text
                                  (and (plusp (length text))
                                       (char/= #\Newline (char text (1- (length text)))))
                                  form)))))))
