(in-package #:nerimux/terminal/types)

;;; The scrollback: the lines that scrolled off the top of the primary screen.  It
;;; is a ring, so that adding a line, dropping the oldest and reading any one line
;;; take the same time however many lines it holds.  A line is named by its age: 0
;;; is the newest.

(defstruct (history (:constructor %make-history))
  "COUNT lines, the oldest at index START of LINES, SIZES and WRAPPED, whose common
   length is a power of two.  LINES holds the cells of each line, SIZES its entry
   in SCREEN-LINE-SIZES and WRAPPED whether its text continues on the next line."
  (lines (make-array 16 :initial-element nil) :type simple-vector)
  (sizes (make-array 16 :initial-element nil) :type simple-vector)
  (wrapped (make-array 16 :initial-element nil) :type simple-vector)
  (start 0 :type fixnum)
  (count 0 :type fixnum))

(defun make-history () (%make-history))

(declaim (inline %history-index))

(defun %history-index (history age)
  (declare (type history history) (type fixnum age))
  (logand (- (+ (history-start history) (history-count history) -1) age)
          (1- (length (history-lines history)))))

(declaim (inline history-line history-size history-wrapped-p))

(defun history-line (history age)
  "The cells of the line of AGE, or NIL when there is no such line."
  (declare (type history history) (type fixnum age))
  (and (< -1 age (history-count history))
       (svref (history-lines history) (%history-index history age))))

(defun history-size (history age)
  (declare (type history history) (type fixnum age))
  (and (< -1 age (history-count history))
       (svref (history-sizes history) (%history-index history age))))

(defun history-wrapped-p (history age)
  (declare (type history history) (type fixnum age))
  (and (< -1 age (history-count history))
       (svref (history-wrapped history) (%history-index history age))))

(defun (setf history-wrapped-p) (wrapped-p history age)
  (declare (type history history) (type fixnum age))
  (when (< -1 age (history-count history))
    (setf (svref (history-wrapped history) (%history-index history age)) wrapped-p)))

(defun (setf history-size) (size history age)
  (declare (type history history) (type fixnum age))
  (when (< -1 age (history-count history))
    (setf (svref (history-sizes history) (%history-index history age)) size)))

(defun %grow-history (history)
  "Double the room, with the oldest line at index 0."
  (let* ((old-length (length (history-lines history)))
         (start (history-start history)))
    (flet ((grown (old)
             (let ((new (make-array (* 2 old-length) :initial-element nil)))
               (replace new old :start2 start)
               (replace new old :start1 (- old-length start) :end2 start)
               new)))
      (setf (history-lines history) (grown (history-lines history))
            (history-sizes history) (grown (history-sizes history))
            (history-wrapped history) (grown (history-wrapped history))
            (history-start history) 0))))

(declaim (inline history-push history-drop-oldest))

(defun history-push (history cells size wrapped-p)
  "Add a line as the newest."
  (declare (type history history))
  (when (= (history-count history) (length (history-lines history)))
    (%grow-history history))
  (incf (history-count history))
  (let ((index (%history-index history 0)))
    (setf (svref (history-lines history) index) cells
          (svref (history-sizes history) index) size
          (svref (history-wrapped history) index) wrapped-p))
  history)

(defun history-pop (history)
  "Take the newest line away.  Return its cells, size and wrap flag, or NIL when
   there is no line."
  (declare (type history history))
  (when (plusp (history-count history))
    (let ((index (%history-index history 0)))
      (multiple-value-prog1
          (values (svref (history-lines history) index)
                  (svref (history-sizes history) index)
                  (svref (history-wrapped history) index))
        (setf (svref (history-lines history) index) nil
              (svref (history-sizes history) index) nil
              (svref (history-wrapped history) index) nil)
        (decf (history-count history))))))

(defun history-drop-oldest (history)
  "Take the oldest line away and return its cells."
  (declare (type history history))
  (when (plusp (history-count history))
    (let ((index (history-start history)))
      (prog1 (svref (history-lines history) index)
        (setf (svref (history-lines history) index) nil
              (svref (history-sizes history) index) nil
              (svref (history-wrapped history) index) nil
              (history-start history) (logand (1+ index) (1- (length (history-lines history)))))
        (decf (history-count history))))))

(defun history-clear (history)
  (declare (type history history))
  (fill (history-lines history) nil)
  (fill (history-sizes history) nil)
  (fill (history-wrapped history) nil)
  (setf (history-start history) 0
        (history-count history) 0)
  history)

(defmacro do-history ((cells history &key (age (gensym "AGE")) size wrapped-p) &body body)
  "Run BODY for each line of HISTORY from the newest to the oldest, with CELLS bound
   to its cells and AGE, SIZE and WRAPPED-P to what else is known of it."
  (let ((ring (gensym "HISTORY")))
    `(let ((,ring ,history))
       (dotimes (,age (history-count ,ring))
         (let ((,cells (history-line ,ring ,age))
               ,@(when size `((,size (history-size ,ring ,age))))
               ,@(when wrapped-p `((,wrapped-p (history-wrapped-p ,ring ,age)))))
           ,@body)))))
