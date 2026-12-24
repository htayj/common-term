;;;; The Unicode Bidirectional Algorithm, UAX #9, on vectors of Bidi_Class numbers.
(in-package #:lispterm.engine.bidi)

(defconstant +code-point-count+ #x110000)

(defun expand-bidi-runs (runs)
  (let ((octets (make-array +code-point-count+ :element-type '(unsigned-byte 8))))
    (loop for index from 0 below (length runs) by 2
          for next = (+ index 2)
          do (fill octets (aref runs (1+ index))
                   :start (aref runs index)
                   :end (if (< next (length runs)) (aref runs next) +code-point-count+)))
    octets))

(declaim (type (simple-array (unsigned-byte 8) (*)) *bidi-octets*))
(defvar *bidi-octets* (expand-bidi-runs *bidi-runs*))

(defun pair-table (pairs)
  (let ((table (make-hash-table)))
    (loop for index from 0 below (length pairs) by 2
          do (setf (gethash (aref pairs index) table) (aref pairs (1+ index))))
    table))

(defvar *mirrors* (pair-table *mirror-pairs*))
(defvar *brackets* (pair-table *bracket-pairs*))

(defmacro class-code (name)
  "The number of the Bidi_Class NAME, a symbol or string."
  (or (position (string name) +bidi-classes+ :test #'string=)
      (error "~S is not a Bidi_Class" name)))

(defmacro class-case (class &body clauses)
  "CASE on a Bidi_Class number, with class names as keys."
  `(case ,class
     ,@(loop for (keys . body) in clauses
             collect (if (eq keys t)
                         `(t ,@body)
                         `(,(mapcar (lambda (key) (macroexpand `(class-code ,key))) keys)
                           ,@body)))))

(declaim (inline bidi-class))
(defun bidi-class (character)
  "The number of CHARACTER's Bidi_Class, its place in +BIDI-CLASSES+."
  (ldb +class-field+ (aref *bidi-octets* (char-code character))))

(defun bidi-class-name (class) (nth class +bidi-classes+))

(declaim (inline strong-rtl-p))
(defun strong-rtl-p (character)
  "Whether CHARACTER alone can make a left-to-right paragraph reorder."
  (and (>= (char-code character) #x590)
       (class-case (bidi-class character)
         ((r al rle rlo rli) t))))

(defun mirrored-character (character)
  "The mirror image of CHARACTER, or NIL when it has none."
  (and (logtest +mirrored+ (aref *bidi-octets* (char-code character)))
       (let ((code (gethash (char-code character) *mirrors*)))
         (and code (code-char code)))))

(defun canonical-bracket (code)
  (case code (#x2329 #x3008) (#x232A #x3009) (t code)))

(defvar *shaper* nil
  "NIL, or a function that joins letters. Without one, Arabic letters are shown in
their isolated forms. It is called for each row that holds right-to-left text, with
a vector of the row's display cells in the order they are drawn and a vector of
their embedding levels, odd for right to left, and may change the cells.")

;;; Paragraph level, P2 and P3

(defun first-strong-level (classes &optional (start 0) (end (length classes)))
  "0 or 1 for the first strong character from START below END that is outside
every isolate, or NIL when there is none."
  (let ((depth 0))
    (loop for index from start below end
          do (class-case (aref classes index)
               ((lri rli fsi) (incf depth))
               ((pdi) (when (plusp depth) (decf depth)))
               ((l) (when (zerop depth) (return 0)))
               ((r al) (when (zerop depth) (return 1)))))))

;;; Explicit levels, X1 to X8

(defconstant +max-depth+ 125)

(defun removed-class-p (class)
  "Whether rule X9 removes characters of CLASS."
  (class-case class ((rle lre rlo lro pdf bn) t)))

(defun isolate-initiator-p (class)
  (class-case class ((lri rli fsi) t)))

(defun match-isolates (classes)
  "For each isolate initiator the index of its PDI, or the length when it has none;
for each PDI the index of its initiator, or -1."
  (let* ((count (length classes))
         (match (make-array count :initial-element -1))
         (open nil))
    (dotimes (index count)
      (class-case (aref classes index)
        ((lri rli fsi) (push index open) (setf (aref match index) count))
        ((pdi) (when open
                 (let ((initiator (pop open)))
                   (setf (aref match initiator) index (aref match index) initiator))))))
    match))

(defun explicit-levels (classes types levels match base)
  "Rules X1 to X8: set LEVELS, and TYPES where an override is in force."
  (let ((stack-level (make-array (+ 2 +max-depth+)))
        (stack-override (make-array (+ 2 +max-depth+)))
        (stack-isolate (make-array (+ 2 +max-depth+)))
        (top 0) (overflow-isolates 0) (overflow-embeddings 0) (valid-isolates 0))
    (labels ((reset ()
               (setf top 0 overflow-isolates 0 overflow-embeddings 0 valid-isolates 0
                     (aref stack-level 0) base (aref stack-override 0) nil
                     (aref stack-isolate 0) nil))
             (level () (aref stack-level top))
             (next-level (rtl-p)
               (let ((level (level)))
                 (if (eq rtl-p (oddp level)) (+ level 2) (+ level 1))))
             (push-entry (level override isolate-p)
               (incf top)
               (setf (aref stack-level top) level (aref stack-override top) override
                     (aref stack-isolate top) isolate-p))
             (fits-p (level)
               (and (<= level +max-depth+) (zerop overflow-isolates)
                    (zerop overflow-embeddings)))
             (place (index)
               (setf (aref levels index) (level))
               (when (aref stack-override top)
                 (setf (aref types index) (aref stack-override top))))
             (embed (index rtl-p override)
               (setf (aref levels index) (level))
               (let ((level (next-level rtl-p)))
                 (cond ((fits-p level) (push-entry level override nil))
                       ((zerop overflow-isolates) (incf overflow-embeddings)))))
             (isolate (index rtl-p)
               (place index)
               (let ((level (next-level rtl-p)))
                 (cond ((fits-p level) (incf valid-isolates) (push-entry level nil t))
                       (t (incf overflow-isolates))))))
      (reset)
      (dotimes (index (length classes))
        (class-case (aref classes index)
          ((rle) (embed index t nil))
          ((lre) (embed index nil nil))
          ((rlo) (embed index t (class-code r)))
          ((lro) (embed index nil (class-code l)))
          ((rli) (isolate index t))
          ((lri) (isolate index nil))
          ((fsi) (isolate index (eql 1 (first-strong-level classes (1+ index)
                                                           (aref match index)))))
          ((pdi)
           (cond ((plusp overflow-isolates) (decf overflow-isolates))
                 ((plusp valid-isolates)
                  (setf overflow-embeddings 0)
                  (loop until (aref stack-isolate top) do (decf top))
                  (decf top)
                  (decf valid-isolates)))
           (place index))
          ((pdf)
           (setf (aref levels index) (level))
           (cond ((plusp overflow-isolates))
                 ((plusp overflow-embeddings) (decf overflow-embeddings))
                 ((and (plusp top) (not (aref stack-isolate top))) (decf top))))
          ((b) (reset) (setf (aref levels index) base))
          ((bn) (setf (aref levels index) (level)))
          (t (place index)))))))

;;; Isolating run sequences, X10

(defun isolating-run-sequences (classes levels match kept)
  "A list of vectors of indices into CLASSES, one for each isolating run sequence.
KEPT holds the indices of the characters rule X9 keeps."
  (let* ((count (length kept))
         (run-of (make-array (length classes) :initial-element nil))
         (runs (loop with start = 0
                     for position from 1 to count
                     when (or (= position count)
                              (/= (aref levels (aref kept position))
                                  (aref levels (aref kept start))))
                       collect (let ((run (list start position nil)))
                                 (loop for at from start below position
                                       do (setf (aref run-of (aref kept at)) run))
                                 run)
                       and do (setf start position))))
    (loop for run in runs
          unless (third run)
            collect (let ((indices nil))
                      (loop for part = run then next
                            for last = (aref kept (1- (second part)))
                            for next = (and (isolate-initiator-p (aref classes last))
                                            (< (aref match last) (length classes))
                                            (aref run-of (aref match last)))
                            do (setf (third part) t)
                               (loop for at from (first part) below (second part)
                                     do (push (aref kept at) indices))
                            while (and next (not (third next))))
                      (coerce (nreverse indices) 'simple-vector)))))

(defun sequence-ends (sequence classes levels base position-of kept)
  "The classes, L or R, that stand before and after SEQUENCE: sos and eos."
  (let* ((first (aref sequence 0)) (last (aref sequence (1- (length sequence))))
         (level (aref levels first))
         (before (if (plusp (aref position-of first))
                     (aref levels (aref kept (1- (aref position-of first))))
                     base))
         (after (if (or (isolate-initiator-p (aref classes last))
                        (= (1+ (aref position-of last)) (length kept)))
                    base
                    (aref levels (aref kept (1+ (aref position-of last)))))))
    (flet ((direction (level) (if (oddp level) (class-code r) (class-code l))))
      (values (direction (max level before)) (direction (max level after))))))

;;; Weak types, W1 to W7

(defun resolve-weak-types (ts sos)
  (let ((count (length ts)))
    (flet ((strong-before (index classes)
             (loop for at from (1- index) downto 0
                   when (member (aref ts at) classes) return (aref ts at)
                   finally (return sos))))
      (dotimes (index count)
        (when (eql (aref ts index) (class-code nsm))
          (let ((previous (if (zerop index) sos (aref ts (1- index)))))
            (setf (aref ts index)
                  (class-case previous
                    ((lri rli fsi pdi) (class-code on))
                    (t previous))))))
      (dotimes (index count)
        (when (and (eql (aref ts index) (class-code en))
                   (eql (class-code al)
                        (strong-before index '#.(list (class-code l) (class-code r)
                                                      (class-code al)))))
          (setf (aref ts index) (class-code an))))
      (dotimes (index count)
        (when (eql (aref ts index) (class-code al))
          (setf (aref ts index) (class-code r))))
      (loop for index from 1 below (1- count)
            for before = (aref ts (1- index))
            for after = (aref ts (1+ index))
            do (class-case (aref ts index)
                 ((es) (when (and (eql before (class-code en)) (eql after (class-code en)))
                         (setf (aref ts index) (class-code en))))
                 ((cs) (when (and (eql before after)
                                  (or (eql before (class-code en))
                                      (eql before (class-code an))))
                         (setf (aref ts index) before)))))
      (loop with index = 0
            while (< index count)
            do (if (eql (aref ts index) (class-code et))
                   (let ((end (or (position (class-code et) ts :start index :test-not #'eql)
                                  count)))
                     (when (or (and (plusp index) (eql (aref ts (1- index)) (class-code en)))
                               (and (< end count) (eql (aref ts end) (class-code en))))
                       (fill ts (class-code en) :start index :end end))
                     (setf index end))
                   (incf index)))
      (dotimes (index count)
        (class-case (aref ts index)
          ((es et cs) (setf (aref ts index) (class-code on)))))
      (dotimes (index count)
        (when (and (eql (aref ts index) (class-code en))
                   (eql (class-code l)
                        (strong-before index '#.(list (class-code l) (class-code r)))))
          (setf (aref ts index) (class-code l)))))))

;;; Neutral types, N0 to N2

(defun strong-direction (class)
  "L or R for a class that counts as strong among neutrals, or NIL."
  (class-case class
    ((l) (class-code l))
    ((r en an) (class-code r))))

(defconstant +bracket-stack-size+ 63)

(defun bracket-pairs (ts sequence characters)
  "The bracket pairs of the sequence, as (OPEN . CLOSE) positions in TS, by rule BD16."
  (let ((stack nil) (depth 0) (pairs nil))
    (dotimes (index (length ts))
      (when (eql (aref ts index) (class-code on))
        (let* ((code (char-code (aref characters (aref sequence index))))
               (kind (ldb +bracket-field+ (aref *bidi-octets* code))))
          (cond ((eql kind +bracket-open+)
                 (when (= depth +bracket-stack-size+) (return))
                 (push (cons (canonical-bracket (gethash code *brackets*)) index) stack)
                 (incf depth))
                ((eql kind +bracket-close+)
                 (let ((found (member (canonical-bracket code) stack :key #'car)))
                   (when found
                     (push (cons (cdr (first found)) index) pairs)
                     (setf stack (rest found) depth (length stack)))))))))
    (sort pairs #'< :key #'car)))

(defun resolve-brackets (ts sequence classes characters sos embedding)
  "Rule N0. EMBEDDING is the class, L or R, of the sequence's level."
  (flet ((direction-before (index)
           (loop for at from (1- index) downto 0
                 for direction = (strong-direction (aref ts at))
                 when direction return direction
                 finally (return sos)))
         (set-bracket (index class)
           (setf (aref ts index) class)
           (loop for at from (1+ index) below (length ts)
                 while (eql (aref classes (aref sequence at)) (class-code nsm))
                 do (setf (aref ts at) class))))
    (loop for (open . close) in (bracket-pairs ts sequence characters)
          do (let ((opposite-p nil) (embedding-p nil))
               (loop for at from (1+ open) below close
                     for direction = (strong-direction (aref ts at))
                     do (cond ((eql direction embedding) (setf embedding-p t) (return))
                              (direction (setf opposite-p t))))
               (let ((class (cond (embedding-p embedding)
                                  ((not opposite-p) nil)
                                  ((eql (direction-before open) embedding) embedding)
                                  (t (direction-before open)))))
                 (when class
                   (set-bracket open class)
                   (set-bracket close class)))))))

(defun neutral-p (class)
  (class-case class ((b s ws on fsi lri rli pdi) t)))

(defun resolve-neutral-types (ts sos eos embedding)
  "Rules N1 and N2."
  (let ((count (length ts)))
    (loop with index = 0
          while (< index count)
          do (if (neutral-p (aref ts index))
                 (let* ((end (or (position-if-not #'neutral-p ts :start index) count))
                        (before (if (zerop index) sos (strong-direction (aref ts (1- index)))))
                        (after (if (= end count) eos (strong-direction (aref ts end)))))
                   (fill ts (if (eql before after) before embedding) :start index :end end)
                   (setf index end))
                 (incf index)))))

;;; The whole resolution

(defun resolve-sequence (sequence classes types levels characters sos eos)
  (let* ((ts (map 'simple-vector (lambda (index) (aref types index)) sequence))
         (level (aref levels (aref sequence 0)))
         (embedding (if (oddp level) (class-code r) (class-code l))))
    (resolve-weak-types ts sos)
    (when characters (resolve-brackets ts sequence classes characters sos embedding))
    (resolve-neutral-types ts sos eos embedding)
    (loop for index across sequence
          for class across ts
          do (incf (aref levels index)
                   (if (oddp level)
                       (class-case class ((l en an) 1) (t 0))
                       (class-case class ((r) 1) ((an en) 2) (t 0)))))))

(defun resolve-levels (classes base &optional characters)
  "The embedding level of each character of a paragraph whose level is BASE, by the
rules X1 to I2. CLASSES holds Bidi_Class numbers. CHARACTERS, when given, holds the
characters themselves, for the pairing of brackets. A character that rule X9
removes has the level of the one before it."
  (let* ((count (length classes))
         (types (copy-seq classes))
         (levels (make-array count :initial-element base))
         (match (match-isolates classes))
         (kept (coerce (loop for index below count
                             unless (removed-class-p (aref classes index))
                               collect index)
                       'simple-vector))
         (position-of (make-array count :initial-element -1)))
    (explicit-levels classes types levels match base)
    (loop for index across kept
          for position from 0
          do (setf (aref position-of index) position))
    ;; The ends depend on the levels of other sequences, so take them all first.
    (let* ((sequences (isolating-run-sequences classes levels match kept))
           (ends (mapcar (lambda (sequence)
                           (multiple-value-list
                            (sequence-ends sequence classes levels base position-of kept)))
                         sequences)))
      (loop for sequence in sequences
            for (sos eos) in ends
            do (resolve-sequence sequence classes types levels characters sos eos)))
    (dotimes (index count)
      (when (removed-class-p (aref classes index))
        (setf (aref levels index) (if (zerop index) base (aref levels (1- index))))))
    levels))

;;; Lines, L1 and L2

(defun line-levels (levels classes base &optional (start 0) (end (length levels)))
  "The levels of the line from START below END, with the spaces at its end and
before its separators at the paragraph's level, by rule L1."
  (let ((line (subseq levels start end)) (trailing-p t))
    (loop for index from (1- end) downto start
          do (class-case (aref classes index)
               ((s b) (setf (aref line (- index start)) base trailing-p t))
               ((ws fsi lri rli pdi rle lre rlo lro pdf bn)
                (when trailing-p (setf (aref line (- index start)) base)))
               (t (setf trailing-p nil))))
    line))

(defun visual-order (levels)
  "The places of a line's characters in the order they are shown, left to right, by
rule L2. LEVELS are those of the line."
  (let* ((count (length levels))
         (order (make-array count))
         (highest (reduce #'max levels :initial-value 0))
         (lowest-odd (reduce (lambda (lowest level)
                               (if (and (oddp level) (or (null lowest) (< level lowest)))
                                   level
                                   lowest))
                             levels :initial-value nil)))
    (dotimes (index count) (setf (aref order index) index))
    (when (and lowest-odd (plusp count))
      (loop for level from highest downto lowest-odd
            do (loop with index = 0
                     while (< index count)
                     do (if (>= (aref levels (aref order index)) level)
                            (let ((end (or (position-if (lambda (at) (< (aref levels at) level))
                                                        order :start index)
                                           count)))
                              (setf (subseq order index end)
                                    (nreverse (subseq order index end)))
                              (setf index end))
                            (incf index)))))
    order))

(defun reorder-indices (classes base &optional characters)
  "The levels of a paragraph that is one line, and the places of its characters in
visual order."
  (let ((levels (line-levels (resolve-levels classes base characters) classes base)))
    (values levels (visual-order levels))))
