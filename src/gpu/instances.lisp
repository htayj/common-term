(in-package #:lispterm.gpu)

(defconstant +instance-stride+ 32)
(defconstant +instance-bold+ 1)
(defconstant +instance-underline+ 2)
(defconstant +instance-hidden+ 4)
(defconstant +instance-underline-cursor+ 8)
(defconstant +instance-bar-cursor+ 16)
(defconstant +instance-strike+ 32)
(defconstant +instance-overline+ 64)
(defconstant +instance-underline-style-shift+ 7)
(defconstant +instance-underline-color+ 1024)

(defparameter *instance-underline-styles* '(:single :double :curly :dotted :dashed)
  "The kinds of underline, in the order of their codes in a record's flags.")

(defparameter *instance-cell-keys*
  '(:foreground :background :bold :underline :hidden :span :line-size :cursor
    :strike :overline :underline-color)
  "What a record takes from a retained cell, besides its position and glyph slot.")

(defclass cell-instance-buffer ()
  ((columns :initarg :columns :reader instance-buffer-columns)
   (rows :initarg :rows :reader instance-buffer-rows)
   (slot-limit :initarg :slot-limit :reader instance-buffer-slot-limit)
   (octets :initarg :octets :reader instance-buffer-octets)
   (dirty :initarg :dirty :reader instance-buffer-dirty)))

(defun make-instance-buffer (&key columns rows (max-instances #xffffffff)
                                 (slot-limit #x100000000))
  "Allocate row-major 32-byte records. Limits are supplied from device queries.
SLOT-LIMIT is exclusive. OCTETS is borrowed read-only storage for GPU upload."
  (model-positive-integer columns :columns)
  (model-positive-integer rows :rows)
  (model-positive-integer max-instances :max-instances)
  (model-positive-integer slot-limit :slot-limit #x100000000)
  (let ((count (* columns rows)))
    (unless (and (<= count max-instances)
                 (< (* count +instance-stride+) array-total-size-limit))
      (error "Instance grid exceeds configured or Lisp capacity"))
    (make-instance 'cell-instance-buffer :columns columns :rows rows :slot-limit slot-limit
                   :octets (make-array (* count +instance-stride+)
                                       :element-type '(unsigned-byte 8) :initial-element 0)
                   :dirty (make-array count :element-type 'bit :initial-element 1))))

(defun instance-line-size-code (line-size)
  (case line-size
    (:single 0) (:double-width 1) (:double-height-top 2) (:double-height-bottom 3)
    (t (error "Invalid instance line size: ~S" line-size))))

(defun instance-unsigned (value maximum name)
  (unless (and (integerp value) (<= 0 value maximum))
    (error "Invalid ~A: expected integer in [0,~D]" name maximum))
  value)

(defun instance-put-u32 (octets offset value)
  (dotimes (byte 4) (setf (aref octets (+ offset byte)) (ldb (byte 8 (* byte 8)) value))))

(defun instance-cell-fields (foreground background bold underline hidden span line-size cursor
                             strike overline underline-color)
  "Validate what a record says of a cell wherever it is, and return its last five uint32
fields in wire order: flags,fg,bg,span,line-code."
  (instance-unsigned foreground #xffffff :foreground)
  (instance-unsigned background #xffffffff :background)
  (flet ((flag (value) (or (null value) (eq value t))))
    (unless (and (flag bold) (flag hidden) (flag strike) (flag overline))
      (error "Instance flags must be boolean")))
  (let ((style (cond ((or (null underline) (eq underline t)) 0)
                     ((position underline *instance-underline-styles*))
                     (t (error "Invalid instance underline: ~S" underline)))))
    (when underline-color (instance-unsigned underline-color #xffffff :underline-color))
    (unless (or (eql span 1) (eql span 2)) (error "Instance span must be 1 or 2"))
    (list (logior (if bold +instance-bold+ 0) (if underline +instance-underline+ 0)
                  (if hidden +instance-hidden+ 0)
                  (case cursor ((nil) 0) (:underline +instance-underline-cursor+)
                    (:bar +instance-bar-cursor+)
                    (t (error "Invalid instance cursor: ~S" cursor)))
                  (if strike +instance-strike+ 0) (if overline +instance-overline+ 0)
                  (ash style +instance-underline-style-shift+)
                  (if underline-color +instance-underline-color+ 0))
          foreground background (logior span (ash (or underline-color 0) 8))
          (instance-line-size-code line-size))))

(defun instance-record-fields (columns rows slot-limit column row
                               &key (slot 0) (foreground 0) (background 0)
                                 bold underline hidden (span 1) (line-size :single) cursor
                                 strike overline underline-color)
  "Validate one complete record and return its eight uint32 fields in wire order:
column,row,slot,flags,fg,bg,span,line-code. SLOT-LIMIT is exclusive. UNDERLINE is
NIL, T or one of *INSTANCE-UNDERLINE-STYLES*, whose code is three bits of the
flags. UNDERLINE-COLOR, when given, is the 24 bits above the span. The highest octet of
BACKGROUND is how transparent it is, and its colour is premultiplied."
  (instance-unsigned column (1- columns) :column)
  (instance-unsigned row (1- rows) :row)
  (instance-unsigned slot (1- slot-limit) :slot)
  (list* column row slot
         (instance-cell-fields foreground background bold underline hidden span line-size cursor
                               strike overline underline-color)))

(defun instance-store-record (octets offset fields)
  "Store FIELDS as little-endian uint32s at OFFSET when the bytes differ.
Return true when OCTETS changed."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type (integer 0 #.(- most-positive-fixnum 64)) offset)
           (optimize speed))
  (let ((changed nil) (index offset))
    (declare (type (integer 0 #.most-positive-fixnum) index))
    (dolist (value fields changed)
      (let ((value value))
        (declare (type (unsigned-byte 32) value))
        (dotimes (byte 4)
          (let ((octet (ldb (byte 8 (* byte 8)) value)))
            (unless (= (aref octets index) octet)
              (setf (aref octets index) octet changed t))
            (incf index)))))))

(defun instance-encode-record (octets offset columns rows slot-limit column row &rest fields)
  "The one definition of the 32-byte record: validate completely, then store at
OFFSET. FIELDS are the INSTANCE-BUFFER-WRITE keywords. Return true when OCTETS changed."
  (instance-store-record
   octets offset (apply #'instance-record-fields columns rows slot-limit column row fields)))

(defgeneric instance-buffer-write (buffer column row &key slot foreground background
                                                        bold underline hidden span line-size
                                                        cursor strike overline underline-color))
(defmethod instance-buffer-write ((buffer cell-instance-buffer) column row
                                 &key (slot 0) (foreground 0) (background 0)
                                   bold underline hidden (span 1) (line-size :single) cursor
                                   strike overline underline-color)
  "Validate the complete record before mutation; dirty only changed records.
Fields: column,row,slot,flags,fg,bg,span,line-code, all little-endian uint32."
  (let* ((fields (instance-record-fields
                  (instance-buffer-columns buffer) (instance-buffer-rows buffer)
                  (instance-buffer-slot-limit buffer) column row
                  :slot slot :foreground foreground :background background
                  :bold bold :underline underline :hidden hidden :span span :line-size line-size
                  :cursor cursor :strike strike :overline overline
                  :underline-color underline-color))
         (index (+ column (* row (instance-buffer-columns buffer)))))
    (when (instance-store-record (instance-buffer-octets buffer) (* index +instance-stride+) fields)
      (setf (sbit (instance-buffer-dirty buffer) index) 1)
      t)))

(defun instance-buffer-dirty-ranges (buffer)
  "Return merged half-open byte intervals. Retain dirty bits until upload succeeds."
  (let ((bits (instance-buffer-dirty buffer)) (start nil) (ranges nil))
    (loop for index from 0 below (length bits)
          do (if (= 1 (sbit bits index))
                 (unless start (setf start index))
                 (when start
                   (push (list (* start +instance-stride+) (* index +instance-stride+)) ranges)
                   (setf start nil))))
    (when start (push (list (* start +instance-stride+) (* (length bits) +instance-stride+)) ranges))
    (nreverse ranges)))

(defun instance-buffer-dirty-rows (buffer)
  (loop with bits = (instance-buffer-dirty buffer)
        with columns = (instance-buffer-columns buffer)
        for row below (instance-buffer-rows buffer)
        when (position 1 bits :start (* row columns) :end (* (1+ row) columns)) collect row))

(defun instance-buffer-clear-dirty (buffer)
  "Acknowledge successful upload of all reported ranges on the owner thread."
  (fill (instance-buffer-dirty buffer) 0)
  buffer)

(export '(+instance-stride+ +instance-bold+ +instance-underline+ +instance-hidden+
          +instance-underline-cursor+ +instance-bar-cursor+
          +instance-strike+ +instance-overline+ +instance-underline-style-shift+
          +instance-underline-color+
          instance-buffer-columns instance-buffer-rows instance-buffer-slot-limit
          instance-buffer-dirty-ranges instance-buffer-dirty-rows instance-buffer-clear-dirty
          instance-line-size-code))
