(in-package #:nerimux/terminal/actions)

;;; Decompression of zlib streams (RFC 1950 and 1951).

(defconstant +fast-code-bits+ 10
  "Codes up to this long are looked up in one step.")

(defconstant +longest-code+ 15)

(deftype code-table () '(simple-array (unsigned-byte 16) (*)))

(defstruct (bit-reader (:conc-name reader-) (:constructor make-bit-reader (data position)))
  "Reads DATA from POSITION on, lowest bits first.  BITS holds COUNT bits taken from
   DATA and not yet used."
  (data nil :type octets)
  (position 0 :type fixnum)
  (bits 0 :type (unsigned-byte 62))
  (count 0 :type (integer 0 62)))

(defstruct (prefix-code (:conc-name code-))
  "A canonical Huffman code.  FAST maps the next bits of the input to 16 * symbol +
   length for the short codes.  COUNTS says how many codes have each length, and
   SYMBOLS lists the symbols in code order, for the longer ones."
  (fast nil :type code-table)
  (counts nil :type code-table)
  (symbols nil :type code-table))

(defun %fail-to-inflate ()
  (graphics-fail "EINVAL" "the compressed data is damaged"))

(declaim (inline %fill-reader %skip-bits))

(defun %fill-reader (reader)
  (declare (type bit-reader reader) (optimize speed))
  (let ((data (reader-data reader)))
    (loop while (and (<= (reader-count reader) 54)
                     (< (reader-position reader) (length data)))
          do (setf (reader-bits reader)
                   (logior (reader-bits reader)
                           (the (unsigned-byte 62)
                                (ash (aref data (reader-position reader))
                                     (the (integer 0 54) (reader-count reader))))))
             (incf (reader-count reader) 8)
             (incf (reader-position reader)))))

(defun %skip-bits (reader count)
  (declare (type bit-reader reader) (type (integer 0 16) count) (optimize speed))
  (when (> count (reader-count reader))
    (%fail-to-inflate))
  (setf (reader-bits reader) (ash (reader-bits reader) (- count)))
  (decf (reader-count reader) count))

(defun %read-bits (reader count)
  (declare (type bit-reader reader) (type (integer 0 16) count) (optimize speed))
  (when (< (reader-count reader) count)
    (%fill-reader reader))
  (let ((value (ldb (byte count 0) (reader-bits reader))))
    (%skip-bits reader count)
    value))

(defun %reversed-bits (value count)
  (let ((reversed 0))
    (dotimes (bit count reversed)
      (setf reversed (logior (ash reversed 1) (ldb (byte 1 bit) value))))))

(defun %make-code (lengths)
  "The canonical code whose symbols, counted from 0, have LENGTHS; 0 is no code."
  (let ((counts (make-array (1+ +longest-code+) :element-type '(unsigned-byte 16)
                                                :initial-element 0))
        (symbols (make-array (length lengths) :element-type '(unsigned-byte 16)
                                              :initial-element 0))
        (fast (make-array (ash 1 +fast-code-bits+) :element-type '(unsigned-byte 16)
                                                   :initial-element 0))
        (code 0)
        (index 0))
    (map nil (lambda (length) (incf (aref counts length))) lengths)
    (setf (aref counts 0) 0)
    (loop for length from 1 to +longest-code+
          do (setf code (ash code 1))
             (when (> (+ code (aref counts length)) (ash 1 length))
               (%fail-to-inflate))
             (when (plusp (aref counts length))
               (loop for symbol from 0 below (length lengths)
                     when (= length (aref lengths symbol))
                       do (setf (aref symbols index) symbol)
                          (incf index)
                          (when (<= length +fast-code-bits+)
                            (loop for slot from (%reversed-bits code length)
                                    below (length fast) by (ash 1 length)
                                  do (setf (aref fast slot) (+ (* 16 symbol) length))))
                          (incf code))))
    (make-prefix-code :fast fast :counts counts :symbols symbols)))

(defun %read-long-symbol (reader code)
  (declare (type bit-reader reader) (type prefix-code code))
  (let ((value 0) (first 0) (index 0))
    (declare (type fixnum value first index))
    (loop for length from 1 to +longest-code+
          for count = (aref (code-counts code) length)
          do (setf value (logior value (the bit (%read-bits reader 1))))
             (when (< (- value first) count)
               (return (aref (code-symbols code) (+ index (- value first)))))
             (incf index count)
             (setf first (ash (+ first count) 1)
                   value (ash value 1))
          finally (%fail-to-inflate))))

(defun %read-symbol (reader code)
  (declare (type bit-reader reader) (type prefix-code code) (optimize speed))
  (when (< (reader-count reader) +longest-code+)
    (%fill-reader reader))
  (let ((entry (aref (code-fast code) (ldb (byte +fast-code-bits+ 0) (reader-bits reader)))))
    (cond ((zerop entry) (the (unsigned-byte 16) (%read-long-symbol reader code)))
          (t (%skip-bits reader (ldb (byte 4 0) entry))
             (ash entry -4)))))

(defparameter *literal-code*
  (%make-code (concatenate 'vector (make-list 144 :initial-element 8)
                           (make-list 112 :initial-element 9)
                           (make-list 24 :initial-element 7)
                           (make-list 8 :initial-element 8)))
  "The fixed code for literals and match lengths.")

(defparameter *distance-code* (%make-code (make-array 32 :initial-element 5))
  "The fixed code for match distances.")

(defun %read-code-lengths (reader code count)
  "Read COUNT code lengths, themselves written in CODE."
  (let ((lengths (make-array count :element-type '(unsigned-byte 8) :initial-element 0))
        (index 0))
    (flet ((repeat (length times)
             (when (> (+ index times) count)
               (%fail-to-inflate))
             (fill lengths length :start index :end (+ index times))
             (incf index times)))
      (loop while (< index count)
            do (let ((symbol (%read-symbol reader code)))
                 (case symbol
                   (16 (when (zerop index)
                         (%fail-to-inflate))
                    (repeat (aref lengths (1- index)) (+ 3 (%read-bits reader 2))))
                   (17 (repeat 0 (+ 3 (%read-bits reader 3))))
                   (18 (repeat 0 (+ 11 (%read-bits reader 7))))
                   (t (repeat symbol 1))))))
    lengths))

(defun %read-block-codes (reader)
  "The literal and distance codes that start a dynamic block."
  (let* ((literals (+ 257 (%read-bits reader 5)))
         (distances (+ 1 (%read-bits reader 5)))
         (listed (+ 4 (%read-bits reader 4)))
         (lengths (make-array 19 :initial-element 0)))
    (loop repeat listed
          for symbol in '(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15)
          do (setf (aref lengths symbol) (%read-bits reader 3)))
    (let ((all (%read-code-lengths reader (%make-code lengths) (+ literals distances))))
      (values (%make-code (subseq all 0 literals)) (%make-code (subseq all literals))))))

(defstruct (inflate-output (:conc-name output-) (:constructor make-inflate-output (data limit)))
  "What has been decompressed: the first SIZE octets of DATA, never more than LIMIT."
  (data nil :type octets)
  (size 0 :type fixnum)
  (limit 0 :type fixnum))

(defun %reserve-output (output count)
  "Make room for COUNT more octets, or leave INFLATE-ZLIB when they exceed the limit."
  (declare (type inflate-output output) (type fixnum count))
  (let ((needed (+ (output-size output) count)))
    (when (> needed (output-limit output))
      (throw 'output-full t))
    (let ((data (output-data output)))
      (when (> needed (length data))
        (setf (output-data output)
              (replace (make-array (min (output-limit output) (max needed (* 2 (length data))))
                                   :element-type '(unsigned-byte 8))
                       data :end2 (output-size output)))))))

(defun %copy-match (output distance length)
  (declare (type inflate-output output) (type fixnum distance length) (optimize speed))
  (when (> distance (output-size output))
    (%fail-to-inflate))
  (let ((available (min length (- (output-limit output) (output-size output)))))
    (declare (type fixnum available))
    (%reserve-output output available)
    (loop with data = (output-data output)
          with start of-type fixnum = (output-size output)
          for target of-type fixnum from start below (the fixnum (+ start available))
          do (setf (aref data target) (aref data (the fixnum (- target distance)))))
    (incf (output-size output) available)
    (when (< available length)
      (throw 'output-full t))))

(defun %inflate-stored-block (reader output)
  (%skip-bits reader (mod (reader-count reader) 8))
  (let ((length (%read-bits reader 16)))
    (unless (= length (logxor #xFFFF (%read-bits reader 16)))
      (%fail-to-inflate))
    (let* ((start (- (reader-position reader) (floor (reader-count reader) 8)))
           (end (+ start length)))
      (when (> end (length (reader-data reader)))
        (%fail-to-inflate))
      (let ((available (min length (- (output-limit output) (output-size output)))))
        (%reserve-output output available)
        (replace (output-data output) (reader-data reader)
                 :start1 (output-size output) :start2 start :end2 (+ start available))
        (incf (output-size output) available)
        (when (< available length)
          (throw 'output-full t)))
      (setf (reader-position reader) end
            (reader-bits reader) 0
            (reader-count reader) 0))))

(declaim (type (simple-array (unsigned-byte 16) (*)) *length-bases* *distance-bases*))
(defparameter *length-bases*
  (coerce '(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258)
          '(simple-array (unsigned-byte 16) (*))))
(defparameter *distance-bases*
  (coerce '(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073
            4097 6145 8193 12289 16385 24577)
          '(simple-array (unsigned-byte 16) (*))))

(defun %inflate-coded-block (reader output literal-code distance-code)
  (declare (type bit-reader reader) (type inflate-output output) (optimize speed))
  (loop
    (let ((symbol (%read-symbol reader literal-code)))
      (declare (type (unsigned-byte 16) symbol))
      (cond ((< symbol 256)
             (when (>= (output-size output) (length (output-data output)))
               (%reserve-output output 1))
             (setf (aref (output-data output) (output-size output)) symbol)
             (incf (output-size output)))
            ((= symbol 256) (return))
            ((> symbol 285) (%fail-to-inflate))
            (t (let* ((extra (if (or (< symbol 265) (= symbol 285)) 0 (ash (- symbol 261) -2)))
                      (length (+ (aref *length-bases* (- symbol 257))
                                 (the (unsigned-byte 16) (%read-bits reader extra))))
                      (step (%read-symbol reader distance-code)))
                 (declare (type (unsigned-byte 16) step) (type (integer 0 16) extra))
                 (when (> step 29)
                   (%fail-to-inflate))
                 (%copy-match output
                              (+ (aref *distance-bases* step)
                                 (the (unsigned-byte 16)
                                      (%read-bits reader (if (< step 4) 0 (1- (ash step -1))))))
                              length)))))))

(defun %inflate-blocks (reader output)
  (loop
    (let ((last-p (= 1 (%read-bits reader 1))))
      (ecase (%read-bits reader 2)
        (0 (%inflate-stored-block reader output))
        (1 (%inflate-coded-block reader output *literal-code* *distance-code*))
        (2 (multiple-value-bind (literal-code distance-code) (%read-block-codes reader)
             (%inflate-coded-block reader output literal-code distance-code)))
        (3 (%fail-to-inflate)))
      (when last-p (return)))))

(defun adler-32 (data end)
  (declare (type octets data) (type fixnum end) (optimize speed))
  (let ((low 1) (high 0))
    (declare (type (unsigned-byte 32) low high))
    (dotimes (index end (logior (ash high 16) low))
      (setf low (mod (+ low (aref data index)) 65521)
            high (mod (+ high low) 65521)))))

(defun %check-adler (reader output)
  (%skip-bits reader (mod (reader-count reader) 8))
  (let ((sum 0))
    (loop repeat 4 do (setf sum (logior (ash sum 8) (%read-bits reader 8))))
    (unless (= sum (adler-32 (output-data output) (output-size output)))
      (%fail-to-inflate))))

(defun inflate-zlib (data limit)
  "Decompress the zlib stream DATA, or fail.  Returns the octets, of which there may
   be more than there are in the stream, how many are valid, and true when it holds
   more than LIMIT, the most that are decompressed."
  (when (or (< (length data) 2)
            (/= 8 (ldb (byte 4 0) (aref data 0)))
            (> (ldb (byte 4 4) (aref data 0)) 7)
            (logtest #x20 (aref data 1))
            (plusp (mod (+ (* 256 (aref data 0)) (aref data 1)) 31)))
    (%fail-to-inflate))
  (let* ((reader (make-bit-reader data 2))
         (output (make-inflate-output
                  (make-array (min limit (* 4 (length data))) :element-type '(unsigned-byte 8))
                  limit))
         (full-p (catch 'output-full
                   (%inflate-blocks reader output)
                   (%check-adler reader output)
                   nil)))
    (values (output-data output) (output-size output) full-p)))
