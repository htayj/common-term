(in-package #:nerimux/terminal/actions)

;;; The kitty text sizing protocol, OSC 66.  Text is written as blocks of cells: one
;;; for all of it when the program gives the width, and otherwise one for each
;;; cluster.  See TEXT-BLOCK in cell.lisp and text-blocks.lisp.

(defun %unwritable-char-p (ch)
  "Whether CH is a control or a noncharacter, which sized text leaves out."
  (let ((code (char-code ch)))
    (or (%control-char-p ch)
        (<= #xFDD0 code #xFDEF)
        (= #xFFFE (logand code #xFFFE)))))

(defun %sized-clusters (text)
  "TEXT as a list of (STRING . WIDTH): its grapheme clusters, in order, and the
   columns each takes before scaling."
  (let ((cluster (make-cluster))
        (clusters nil)
        (characters nil)
        (width 0))
    (flet ((finish ()
             (when characters
               (push (cons (coerce (reverse characters) 'string) width) clusters)
               (setf characters nil))))
      (loop for ch across text
            for joined = (and characters (not (%unwritable-char-p ch))
                              (joined-width cluster ch width t))
            do (cond ((%unwritable-char-p ch))
                     (joined
                      (setf width joined)
                      (push ch characters)
                      (join-cluster cluster ch))
                     ((zerop (char-width ch))
                      (when characters (push ch characters)))
                     (t
                      (finish)
                      (begin-cluster cluster ch)
                      (push ch characters)
                      (setf width (if (= (char-width ch) 2) 2 1)))))
      (finish))
    (nreverse clusters)))

(defun %text-block-row-end (screen x y)
  "The column after the text block of which a row below its first covers X,Y, or
   NIL when there is none."
  (let ((part (cell-block (screen-cell screen x y))))
    (when (and part (plusp (block-part-row part)))
      (+ (- x (block-part-column part))
         (text-block-columns (block-part-block part))))))

(defun %skip-text-block-rows (screen columns)
  "Move the cursor right, past the lower rows of the text blocks that lie in the
   COLUMNS cells from it, and on to the next line when they reach the end of this
   one.  Autowrap has no say in that."
  (when (screen-text-blocks-near screen)
    (loop repeat (+ 8 (screen-height screen))
          do (let ((y (screen-cursor-y screen))
                   (last (rightmost-column screen))
                   (x (screen-cursor-x screen)))
               (loop for end = (loop for column from x to (min last (+ x columns -1))
                                     thereis (%text-block-row-end screen column y))
                     while end
                     do (setf x end))
               (cond ((= x (screen-cursor-x screen)) (return))
                     ((<= x last)
                      (setf (screen-cursor-x screen) x
                            (screen-pending-wrap screen) nil)
                      (return))
                     (t (%wrap-line screen)))))))

(defun %pad-line-end (screen x)
  "Mark the cells from X to the end of the cursor line as left empty by a wrap."
  (let ((y (screen-cursor-y screen)))
    (loop for column from x to (rightmost-column screen x)
          unless (cell-block (screen-cell screen column y))
            do (setf (screen-cell screen column y) (%wrap-padding-cell)))
    (repair-row screen y)))

(defun %make-columns-for-text-block (screen columns)
  "Bring the cursor to where COLUMNS cells fit before the right margin: on the next
   line with autowrap, and otherwise as far left on this one as it takes."
  (loop repeat (+ 8 (screen-height screen))
        do (%skip-text-block-rows screen columns)
           (let ((x (screen-cursor-x screen))
                 (last (rightmost-column screen)))
             (cond ((<= (+ x columns -1) last) (return))
                   ((and (screen-autowrap screen) (> x (leftmost-column screen x)))
                    (%pad-line-end screen x)
                    (%wrap-line screen))
                   (t (setf (screen-cursor-x screen) (max 0 (- last columns -1)))
                      (return))))))

(defun %make-rows-for-text-block (screen rows)
  "Scroll, inside the margins, until ROWS rows fit from the cursor row down.
   Outside them the cursor moves up instead."
  (let* ((y (screen-cursor-y screen))
         (limit (if (row-in-margins-p screen)
                    (screen-scroll-bottom screen)
                    (1- (screen-height screen))))
         (excess (- (+ y rows -1) limit)))
    (when (plusp excess)
      (when (cursor-in-margins-p screen)
        (loop repeat excess do (scroll-up-one screen)))
      (setf (screen-cursor-y screen) (max 0 (- y excess))))))

(defun %text-block-fits-p (screen columns rows)
  "Whether the page and the margins have room for a block at all."
  (and (<= columns (row-columns screen))
       (<= columns (- (right-margin screen) (screen-left-margin screen) -1))
       (<= rows (- (screen-scroll-bottom screen) (screen-scroll-top screen) -1))))

(defun %place-text-block (screen x y block)
  "Store the cells of BLOCK with its first cell at X,Y, in the current pen."
  (let* ((text (text-block-text block))
         (width (screen-width screen))
         (height (screen-height screen)))
    (setf (screen-text-blocks-used screen) t
          (screen-text-blocks-near screen) t)
    (dotimes (row (text-block-scale block))
      (when (< (+ y row) height)
        (dotimes (column (text-block-columns block))
          (when (< (+ x column) width)
            (let* ((first-p (and (zerop row) (zerop column)))
                   (cell (%pen-cell screen (if first-p (char text 0) #\Space)
                                    (if first-p 1 0))))
              (when first-p
                (setf (cell-combining cell) (coerce (subseq text 1) 'list)))
              (setf (cell-block cell) (make-block-part :block block :column column :row row)
                    (screen-cell screen (+ x column) (+ y row)) cell))))
        (repair-row screen (+ y row))))
    (repair-text-blocks screen)
    (setf (screen-dirty-p screen) t)))

(defun %write-text-block (screen block)
  "Write BLOCK at the cursor and leave the cursor after its first row."
  (let ((columns (text-block-columns block))
        (rows (text-block-scale block)))
    (when (%text-block-fits-p screen columns rows)
      (%consume-pending-wrap screen)
      (%make-columns-for-text-block screen columns)
      (%make-rows-for-text-block screen rows)
      (when (screen-insert-mode screen)
        (insert-chars screen columns))
      (let ((x (screen-cursor-x screen))
            (y (screen-cursor-y screen)))
        (%place-text-block screen x y block)
        (when (>= (+ x columns -1) (rightmost-column screen x))
          (%clear-line-wrapped screen y))
        (setf (screen-pending-wrap screen) nil
              (screen-last-char screen) (char (text-block-text block) 0))
        (%advance-cursor screen columns)
        (end-cluster (screen-cluster screen))))))

(defun %append-to-text-block (screen x y ch)
  "Add CH, a combining character, to the text of the block that has a cell at X,Y."
  (let* ((part (cell-block (screen-cell screen x y)))
         (block (block-part-block part))
         (clusters (text-block-clusters block))
         (last (car (last clusters)))
         (left (- x (block-part-column part)))
         (top (- y (block-part-row part))))
    (setf (text-block-clusters block)
          (append (butlast clusters)
                  (list (cons (concatenate 'string (car last) (string ch)) (cdr last)))))
    (when (and (>= left 0) (>= top 0))
      (let* ((lead (screen-cell screen left top))
             (lead-part (cell-block lead)))
        (when (and lead-part (eq block (block-part-block lead-part))
                   (zerop (block-part-column lead-part)) (zerop (block-part-row lead-part)))
          (setf (screen-cell screen left top) (%cell-with-combining lead ch)))))))

(defun %write-plain-char (screen ch)
  "Write CH as ordinary text, past the character sets, which are not for Unicode text."
  (cond ((%join-open-cluster screen ch))
        ((combining-char-p ch) (%append-combining-char screen ch))
        (t (%consume-pending-wrap screen)
           (setf (screen-last-char screen) ch)
           (%write-new-cluster screen ch))))

(defun write-sized-text (screen text &key (scale 1) (width 0) (numerator 0) (denominator 0)
                                       (vertical 0) (horizontal 0))
  "OSC 66: write TEXT at SCALE times its size.  A WIDTH above 0 puts all of it in one
   block SCALE times WIDTH columns wide; 0 gives every cluster its own block, as wide
   as the cluster times SCALE.  NUMERATOR and DENOMINATOR, when the first is the
   smaller and not 0, draw the text at that fraction of the size, placed in its
   block by VERTICAL and HORIZONTAL.  Text of the usual size and no given width is
   written as ordinary text.  Nothing is written unless the profile allows it."
  (when (profile-text-sizing (screen-profile screen))
    (let ((clusters (%sized-clusters text)))
      (flet ((write-block (clusters columns)
               (%write-text-block
                screen
                (make-text-block :scale scale :columns columns :clusters clusters
                                 :numerator numerator :denominator denominator
                                 :vertical vertical :horizontal horizontal
                                 :explicit-width-p (plusp width)))))
        (cond ((null clusters))
              ((plusp width) (write-block clusters (* scale width)))
              ((and (= scale 1) (not (< 0 numerator denominator)))
               (loop for ch across text
                     unless (%unwritable-char-p ch)
                       do (%write-plain-char screen ch)))
              (t (dolist (cluster clusters)
                   (write-block (list cluster) (* scale (cdr cluster))))))))))
