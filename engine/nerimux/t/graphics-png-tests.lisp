(in-package #:nerimux/test/terminal)

;;; Encoders written for these tests alone, so that the decoders are checked against
;;; something other than themselves.

(defun call-with-seeds (count function)
  "Call FUNCTION with COUNT random states, naming the seed of one that fails."
  (dotimes (seed count)
    (handler-bind ((error (lambda (condition)
                            (format *error-output* "~&Failing seed: ~D~%~A~%" seed condition))))
      (funcall function (sb-ext:seed-random-state seed)))))

(defmacro with-seeds ((state count) &body body)
  `(call-with-seeds ,count (lambda (,state) ,@body)))

(defun check-seeded (value label)
  "Fail with LABEL unless VALUE is true, in a form that names what went wrong."
  (unless value (error "~S does not hold" label)))

(defun octet-vector (size &optional (initial 0))
  (make-array size :element-type '(unsigned-byte 8) :initial-element initial))

(defun random-octets (state size &optional (range 256))
  (let ((octets (octet-vector size)))
    (dotimes (index size octets)
      (setf (aref octets index) (random range state)))))

(defstruct bit-writer (octets (make-array 64 :element-type '(unsigned-byte 8)
                                             :adjustable t :fill-pointer 0))
  (bits 0) (count 0))

(defun write-bits (writer value count)
  (setf (bit-writer-bits writer) (logior (bit-writer-bits writer)
                                         (ash value (bit-writer-count writer))))
  (incf (bit-writer-count writer) count)
  (loop while (>= (bit-writer-count writer) 8)
        do (vector-push-extend (ldb (byte 8 0) (bit-writer-bits writer)) (bit-writer-octets writer))
           (setf (bit-writer-bits writer) (ash (bit-writer-bits writer) -8))
           (decf (bit-writer-count writer) 8)))

(defun align-writer (writer)
  (when (plusp (bit-writer-count writer))
    (write-bits writer 0 (- 8 (bit-writer-count writer)))))

(defun random-code-lengths (state used size)
  "Lengths up to 15 of a complete code for the symbols USED, 0 for the rest of SIZE."
  (let ((lengths (make-list 2 :initial-element 1)))
    (loop while (< (length lengths) (length used))
          do (let* ((splittable (remove-if (lambda (length) (>= length 15)) lengths))
                    (deepest (reduce #'max splittable))
                    (length (if (zerop (random 3 state))
                                (nth (random (length splittable) state) splittable)
                                (if (< deepest 13) deepest (reduce #'min splittable)))))
               (setf lengths (list* (1+ length) (1+ length)
                                    (remove length lengths :count 1)))))
    (let ((result (make-array size :initial-element 0)))
      (loop for symbol in used
            for length in lengths
            do (setf (aref result symbol) length))
      result)))

(defun canonical-codes (lengths)
  "The code of each symbol, as RFC 1951 3.2.2 assigns them."
  (let ((codes (make-array (length lengths) :initial-element 0)) (code 0))
    (loop for length from 1 to 15
          do (setf code (ash code 1))
             (loop for symbol from 0 below (length lengths)
                   when (= length (aref lengths symbol))
                     do (setf (aref codes symbol) code)
                        (incf code)))
    codes))

(defun write-symbol (writer lengths codes symbol)
  (loop for bit from (1- (aref lengths symbol)) downto 0
        do (write-bits writer (ldb (byte 1 bit) (aref codes symbol)) 1)))

(defun match-symbol (value bases extras first-symbol)
  "The symbol for a match length or distance VALUE, its extra bits and their count."
  (let ((index (position value bases :test #'>= :from-end t)))
    (values (+ first-symbol index) (- value (nth index bases)) (nth index extras))))

(defparameter *test-length-bases*
  '(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258))
(defparameter *test-length-extras* '(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0))
(defparameter *test-distance-bases*
  '(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073 4097 6145
    8193 12289 16385 24577))
(defparameter *test-distance-extras*
  '(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13))

(defun match-at (data index distance)
  "How many octets at INDEX repeat those DISTANCE before, up to 258."
  (loop for length from 0 below (min 258 (- (length data) index))
        while (= (aref data (+ index length)) (aref data (- (+ index length) distance)))
        finally (return length)))

(defun find-match (state data index start)
  "A length and distance that copy the octets at INDEX, or NIL.  Tries a few places."
  (declare (ignore start))
  (loop repeat 6
        do (let ((distance (1+ (random (min index 32768) state))))
             (let ((length (match-at data index distance)))
               (when (>= length 3) (return (values length distance)))))
        finally (let ((length (match-at data index 1)))
                  (return (when (>= length 3) (values length 1))))))

(defun deflate-tokens (state data start end)
  (loop with index = start
        while (< index end)
        collect (multiple-value-bind (length distance)
                    (and (plusp index) (find-match state data index start))
                  (cond (length
                         (let ((length (min length (- end index))))
                           (cond ((>= length 3) (incf index length) (list length distance))
                                 (t (prog1 (aref data index) (incf index))))))
                        (t (prog1 (aref data index) (incf index)))))))

(defun write-tokens (writer tokens literal-lengths distance-lengths)
  (let ((literal-codes (canonical-codes literal-lengths))
        (distance-codes (canonical-codes distance-lengths)))
    (dolist (token tokens)
      (if (integerp token)
          (write-symbol writer literal-lengths literal-codes token)
          (destructuring-bind (length distance) token
            (multiple-value-bind (symbol extra count)
                (match-symbol length *test-length-bases* *test-length-extras* 257)
              (write-symbol writer literal-lengths literal-codes symbol)
              (write-bits writer extra count))
            (multiple-value-bind (symbol extra count)
                (match-symbol distance *test-distance-bases* *test-distance-extras* 0)
              (write-symbol writer distance-lengths distance-codes symbol)
              (write-bits writer extra count)))))
    (write-symbol writer literal-lengths literal-codes 256)))

(defun write-dynamic-block (state writer tokens)
  (let ((literals (list 256 (random 256 state))) (distances (list 0 1)))
    (dolist (token tokens)
      (cond ((integerp token) (pushnew token literals))
            (t (pushnew (match-symbol (first token) *test-length-bases* *test-length-extras* 257)
                        literals)
               (pushnew (match-symbol (second token) *test-distance-bases* *test-distance-extras* 0)
                        distances))))
    (let* ((literal-lengths (random-code-lengths state (remove-duplicates literals) 286))
           (distance-lengths (random-code-lengths state distances 30))
           (all (concatenate 'list literal-lengths distance-lengths))
           ;; Symbols 0 to 15 and 18 in five bits or fewer: a complete code of 17.
           (order '(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15))
           (meta-lengths (let ((lengths (make-array 19 :initial-element 0)))
                           (loop for symbol in '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14)
                                 do (setf (aref lengths symbol) 4))
                           (setf (aref lengths 15) 5 (aref lengths 18) 5)
                           lengths))
           (meta-codes (canonical-codes meta-lengths)))
      (write-bits writer 2 2)
      (write-bits writer (- 286 257) 5)
      (write-bits writer (- 30 1) 5)
      (write-bits writer (- 19 4) 4)
      (dolist (symbol order) (write-bits writer (aref meta-lengths symbol) 3))
      (loop while all
            do (let ((zeros (or (position 0 all :test #'/=) (length all))))
                 (cond ((>= zeros 11)
                        (let ((run (min zeros 138)))
                          (write-symbol writer meta-lengths meta-codes 18)
                          (write-bits writer (- run 11) 7)
                          (setf all (nthcdr run all))))
                       (t (write-symbol writer meta-lengths meta-codes (pop all))))))
      (write-tokens writer tokens literal-lengths distance-lengths))))

(defun write-fixed-block (writer tokens)
  (write-bits writer 1 2)
  (write-tokens writer tokens
                (coerce (append (make-list 144 :initial-element 8) (make-list 112 :initial-element 9)
                                (make-list 24 :initial-element 7) (make-list 8 :initial-element 8))
                        'vector)
                (make-array 30 :initial-element 5)))

(defun write-stored-block (writer data start end)
  (write-bits writer 0 2)
  (align-writer writer)
  (write-bits writer (- end start) 16)
  (write-bits writer (logxor #xFFFF (- end start)) 16)
  (loop for index from start below end do (write-bits writer (aref data index) 8)))

(defun slow-adler (data)
  (let ((low 1) (high 0))
    (loop for octet across data
          do (setf low (mod (+ low octet) 65521) high (mod (+ high low) 65521)))
    (+ (* 65536 high) low)))

(defun big-endian-octets (value count)
  (loop for shift from (* 8 (1- count)) downto 0 by 8 collect (ldb (byte 8 shift) value)))

(defun deflate (state data &optional (kinds '(:stored :fixed :dynamic)))
  "A zlib stream of DATA in blocks of random sizes and KINDS."
  (let ((writer (make-bit-writer)) (start 0) (size (length data)))
    (write-bits writer #x78 8)
    (write-bits writer #x9C 8)
    (loop
      (let* ((end (min size (+ start (random (1+ (min 65535 (max 1 size))) state))))
             (last-p (= end size)))
        (write-bits writer (if last-p 1 0) 1)
        (ecase (nth (random (length kinds) state) kinds)
          (:stored (write-stored-block writer data start end))
          (:fixed (write-fixed-block writer (deflate-tokens state data start end)))
          (:dynamic (write-dynamic-block state writer (deflate-tokens state data start end))))
        (setf start end)
        (when last-p (return))))
    (align-writer writer)
    (dolist (octet (big-endian-octets (slow-adler data) 4)) (write-bits writer octet 8))
    (coerce (bit-writer-octets writer) '(simple-array (unsigned-byte 8) (*)))))

(defun inflated (stream limit)
  (multiple-value-bind (data size more-p) (nerimux/terminal/actions::inflate-zlib stream limit)
    (values (subseq data 0 size) more-p)))

(defun refusal (function)
  "The error name FUNCTION is refused with, or :ACCEPTED."
  (handler-case (progn (funcall function) :accepted)
    (nerimux/terminal/actions::graphics-failure (failure)
      (nerimux/terminal/actions::graphics-failure-code failure))))

(defun from-base64 (text)
  (nerimux/terminal/actions::decode-graphics-payload (octets text)))

(defun to-base64 (data)
  (nerimux/terminal/parser::%base64-encode data))

(describe "terminal-suite/inflate"
  (it "reads what another compressor wrote"
    ;; zlib at level 9: a block with the fixed codes and one with its own.
    (let ((squares (octet-vector 600)))
      (dotimes (index 600) (setf (aref squares index) (mod (floor (* index index) 7) 97)))
      (expect (equalp squares (inflated (from-base64 (concatenate 'string
        "eNot0OuScgAAAFB0G+VSVhGK6S5ldEMlmRVNZak0kmHW+z/Ftz++8wgHAAAQKpQqcA1rkDQnDER5tT06"
        "t+cnr+AUP1nsTn4MIlRP3rnP3xo9Wn/ff1FuZngp0pGtZ6E52ftgUzw8y+zinBGi9cZGZoSNreRrfgY5"
        "LcSmLsQbCbUJG0qAyT4qB/giJNUPa4LDC7KIGKskPSizOHuxdm2dje5tG9UhORk+OtfWqXFE9rBe0cpq"
        "WatsqwZqEQ7t8eE4VUr7usuFIqDjZz5WYJuLlKojpBoRSBWnlx/YRKfeajNSW/GWSU0BckXkvqaz7zHy"
        "1LtFb8WA1yVT+FF5+GWKZH7T+nh21QYEEJhzrpZ6xryLA6GjTTv1QuxZmylPVoG37xgrqc+SaDlPXv7l"
        "dNypS1maDHtCl2OZNv2nzbBcV+gNJ5K8VHfH08V/JXkZJdm+tDIc/w1USX66sby4UO9MNScE8O78b7TG"
        "zc0AIAbaNcP72i0nRfMF8+pPgVleQWblFbv6Exl/Z/T6joguJJgps41batRU35SesIe851SkgNBSwakq"
        "EWfDSsyfcR0QQ86t70tKOg55j3YICzWq2/+lOrxHjo1T69p5DBMZ0lG7fR9l65rNvmZFk3pIJYuJFshl"
        "CJrsRyXDBR7IqC9jgdIIN1Ri8JA7xUKNA8/zr8QaY5E5wt6W+A9j8Gt0")) 10000))))
    (expect (equalp (octets (repeated "sixel and png " 40))
                    (inflated (from-base64 "eNorzqxIzVFIzEtRKMhLVyge5Y3y8PIAE03HiQ==") 10000))))

  (it "gives back what was compressed, whatever the blocks, codes and matches"
    (with-seeds (state 400)
      (let* ((data (random-octets state (random 3000 state) (1+ (random 256 state))))
             (stream (deflate state data)))
        (check-seeded (equalp data (inflated stream (length data))) :round-trip)
        (when (plusp (length data))
          (multiple-value-bind (part more-p) (inflated stream (floor (length data) 2))
            (check-seeded more-p :more-than-the-limit)
            (check-seeded (equalp part (subseq data 0 (floor (length data) 2))) :prefix))))))

  (it "refuses damaged and truncated streams, and only as a graphics failure"
    (with-seeds (state 400)
      (let* ((data (random-octets state (1+ (random 400 state)) 20))
             (stream (deflate state data))
             (damaged (copy-seq stream)))
        (check-seeded (equal "EINVAL" (refusal (lambda ()
                                                 (inflated (subseq stream 0 (random (length stream) state))
                                                           100000))))
                      :truncated)
        (loop repeat (1+ (random 4 state))
              do (setf (aref damaged (random (length damaged) state)) (random 256 state)))
        (check-seeded (or (equal "EINVAL" (refusal (lambda () (inflated damaged 100000))))
                          (equalp damaged stream)
                          (equalp data (inflated damaged 100000)))
                      :damaged)
        (refusal (lambda ()
                   (inflated (concatenate '(simple-array (unsigned-byte 8) (*)) #(#x78 #x9C)
                                          (random-octets state 200))
                             100000))))))

  (it "never holds more than the limit for a small stream that expands greatly"
    (let ((stream (deflate (sb-ext:seed-random-state 1) (octet-vector 200000) '(:fixed))))
      (expect (< (length stream) 4000))
      (multiple-value-bind (data size more-p) (nerimux/terminal/actions::inflate-zlib stream 1000)
        (expect (and more-p (= size 1000) (= (length data) 1000)))))))

;;; PNG files.

(defun slow-crc (octets)
  (let ((crc #xFFFFFFFF))
    (loop for octet across octets
          do (setf crc (logxor crc octet))
             (loop repeat 8
                   do (setf crc (logxor (ash crc -1) (if (oddp crc) #xEDB88320 0)))))
    (logxor crc #xFFFFFFFF)))

(defun png-chunk (type data)
  (let ((body (concatenate 'vector (octets type) data)))
    (concatenate 'vector (big-endian-octets (length data) 4) body
                 (big-endian-octets (slow-crc body) 4))))

(defun png-file (&rest chunks)
  (coerce (apply #'concatenate 'vector #(137 80 78 71 13 10 26 10) chunks)
          '(simple-array (unsigned-byte 8) (*))))

(defun png-header-chunk (width height depth color-type interlace)
  (png-chunk "IHDR" (append (big-endian-octets width 4) (big-endian-octets height 4)
                            (list depth color-type 0 0 interlace))))

(defun png-pass-positions (width height interlaced-p)
  "For each pass its rows, each a list of the (X Y) of its pixels, by the Adam7 table."
  (if interlaced-p
      (loop for pass from 1 to 7
            collect (loop for y below height
                          for row = (loop for x below width
                                          when (= pass (char-to-pass x y)) collect (list x y))
                          when row collect row))
      (list (loop for y below height
                  collect (loop for x below width collect (list x y))))))

(defun char-to-pass (x y)
  (digit-char-p (char (nth (mod y 8) '("16462646" "77777777" "56565656" "77777777"
                                       "36463646" "77777777" "56565656" "77777777"))
                      (mod x 8))))

(defun pack-samples (samples depth)
  (let ((value 0) (bits (* depth (length samples))))
    (dolist (sample samples) (setf value (logior (ash value depth) sample)))
    (let ((size (ceiling bits 8)))
      (coerce (big-endian-octets (ash value (- (* 8 size) bits)) size) 'vector))))

(defun paeth (a b c)
  (let* ((p (- (+ a b) c)) (pa (abs (- p a))) (pb (abs (- p b))) (pc (abs (- p c))))
    (cond ((and (<= pa pb) (<= pa pc)) a) ((<= pb pc) b) (t c))))

(defun filter-row (row previous filter distance)
  (flet ((at (vector index) (if (and vector (>= index 0)) (aref vector index) 0)))
    (cons filter
          (loop for index below (length row)
                for a = (at row (- index distance))
                for b = (at previous index)
                for c = (at previous (- index distance))
                collect (mod (- (aref row index)
                                (ecase filter
                                  (0 0) (1 a) (2 b) (3 (floor (+ a b) 2)) (4 (paeth a b c))))
                             256)))))

(defparameter *png-kinds*
  '((0 1) (0 2) (0 4) (0 8) (0 16) (2 8) (2 16) (3 1) (3 2) (3 4) (3 8) (4 8) (4 16) (6 8) (6 16)))

(defun random-png (state)
  "A random PNG file, its width and height and the RGBA pixels it stands for."
  (destructuring-bind (color-type depth) (nth (random (length *png-kinds*) state) *png-kinds*)
    (let* ((width (1+ (random 20 state))) (height (1+ (random 20 state)))
           (interlaced-p (zerop (random 2 state)))
           (channels (ecase color-type ((0 3) 1) (4 2) (2 3) (6 4)))
           (colors (if (= color-type 3) (min (ash 1 depth) (1+ (random 256 state))) nil))
           (palette (and colors (random-octets state (* 3 colors))))
           (samples (make-array (list height width)))
           (keyed-p (and (member color-type '(0 2)) (zerop (random 2 state))))
           (alphas (and colors (random-octets state (random (1+ colors) state))))
           (pixels (octet-vector (* 4 width height))))
      (dotimes (y height)
        (dotimes (x width)
          (setf (aref samples y x)
                (loop repeat channels collect (random (or colors (ash 1 depth)) state)))))
      (let ((key (and keyed-p (aref samples 0 0))))
        (flet ((octet (sample)
                 (if (= depth 16) (floor sample 256) (floor (* 255 sample) (1- (ash 1 depth))))))
          (dotimes (y height)
            (dotimes (x width)
              (let* ((sample (aref samples y x))
                     (shown (mapcar #'octet sample)))
                (replace pixels
                         (ecase color-type
                           (0 (list (first shown) (first shown) (first shown)
                                    (if (equal sample key) 0 255)))
                           (2 (append shown (list (if (equal sample key) 0 255))))
                           (3 (let ((index (first sample)))
                                (append (coerce (subseq palette (* 3 index) (* 3 (1+ index))) 'list)
                                        (list (if (< index (length alphas)) (aref alphas index) 255)))))
                           (4 (list (first shown) (first shown) (first shown) (second shown)))
                           (6 shown))
                         :start1 (* 4 (+ x (* y width))))))))
        (let* ((rows (loop for pass in (png-pass-positions width height interlaced-p)
                           append (loop for previous = nil then row
                                        for positions in pass
                                        for row = (pack-samples
                                                   (loop for (x y) in positions
                                                         append (aref samples y x))
                                                   depth)
                                        append (filter-row row previous (random 5 state)
                                                           (ceiling (* depth channels) 8)))))
               (stream (deflate state (coerce rows '(simple-array (unsigned-byte 8) (*)))))
               (split (random (1+ (length stream)) state)))
          (values
           (png-file (png-header-chunk width height depth color-type (if interlaced-p 1 0))
                     (png-chunk "tEXt" (random-octets state (random 9 state)))
                     (if palette (png-chunk "PLTE" palette) #())
                     (cond (alphas (png-chunk "tRNS" alphas))
                           (key (png-chunk "tRNS" (loop for sample in key
                                                        append (big-endian-octets sample 2))))
                           (t #()))
                     (png-chunk "IDAT" (subseq stream 0 split))
                     (png-chunk "IDAT" (subseq stream split))
                     (png-chunk "IEND" #()))
           width height pixels))))))

(defun solid-png (width height red green blue &optional (alpha 255))
  (let ((rows (loop repeat height
                    append (cons 0 (loop repeat width append (list red green blue alpha))))))
    (png-file (png-header-chunk width height 8 6 0)
              (png-chunk "IDAT" (deflate (sb-ext:seed-random-state 0)
                                         (coerce rows '(simple-array (unsigned-byte 8) (*)))
                                         '(:fixed)))
              (png-chunk "IEND" #()))))

(describe "terminal-suite/png"
  (it "gives the pixels of every colour type, depth, filter and interlacing"
    (with-seeds (state 600)
      (multiple-value-bind (file width height pixels) (random-png state)
        (multiple-value-bind (read-width read-height read-pixels)
            (nerimux/terminal/actions::decode-png file)
          (check-seeded (equal (list width height) (list read-width read-height)) :size)
          (check-seeded (equalp pixels read-pixels) :pixels)))))

  (it "refuses damaged files, and only as a graphics failure"
    (with-seeds (state 600)
      (let ((file (random-png state)))
        (check-seeded (stringp (refusal (lambda ()
                                          (nerimux/terminal/actions::decode-png
                                           (subseq file 0 (random (- (length file) 12) state))))))
                      :truncated)
        (setf (aref file (random (length file) state)) (random 256 state))
        (refusal (lambda () (nerimux/terminal/actions::decode-png file))))))

  (it "survives sound chunks with any content"
    (with-seeds (state 600)
      (let ((kind (nth (random (length *png-kinds*) state) *png-kinds*)))
        (refusal
         (lambda ()
           (nerimux/terminal/actions::decode-png
            (png-file (if (zerop (random 4 state))
                          (png-chunk "IHDR" (random-octets state (random 20 state)))
                          (png-header-chunk (1+ (random 9 state)) (1+ (random 9 state))
                                            (second kind) (first kind) (random 2 state)))
                      (png-chunk "PLTE" (random-octets state (* (1+ (random 2 state)) (random 30 state))))
                      (png-chunk "tRNS" (random-octets state (random 300 state)))
                      (png-chunk "IDAT" (deflate state (random-octets state (random 600 state) 6)))
                      (png-chunk "IEND" #()))))))))

  (it "names what is wrong"
    (loop for (code . file)
            in (list (cons "EBADPNG" (octets "GIF89a"))
                     (cons "EBADPNG" (png-file))
                     (cons "EBADPNG" (png-file (png-header-chunk 1 1 8 3 0)
                                               (png-chunk "IDAT" (deflate (sb-ext:seed-random-state 0)
                                                                          (octet-vector 2)))))
                     (cons "EBADPNG" (png-file (png-header-chunk 1 1 3 0 0)))
                     (cons "EBADPNG" (png-file (png-header-chunk 1 1 8 0 0) (png-chunk "ABCD" #())))
                     (cons "EBADPNG" (png-file (png-header-chunk 2 2 8 0 0)
                                               (png-chunk "IDAT" (deflate (sb-ext:seed-random-state 0)
                                                                          (octet-vector 5)))))
                     (cons "EINVAL" (png-file (png-header-chunk 10001 1 8 0 0)))
                     (cons "EINVAL" (png-file (png-header-chunk 0 1 8 0 0)))
                     (cons "ENOSPC" (png-file (png-header-chunk 10000 10000 8 0 0))))
          do (expect (equal code (refusal (lambda ()
                                            (nerimux/terminal/actions::decode-png file))))))))

(defun chunked-commands (keys data chunk-size)
  "The commands that transmit DATA with KEYS in payloads of CHUNK-SIZE characters."
  (let ((text (to-base64 data)))
    (loop for start from 0 below (length text) by chunk-size
          for end = (min (length text) (+ start chunk-size))
          collect (format nil "G~A~Am=~D;~A" (if (zerop start) keys "") (if (zerop start) "," "")
                          (if (< end (length text)) 1 0) (subseq text start end)))))

(defun first-image-pixels (screen)
  (nerimux/terminal/types:graphics-image-pixels
   (first (nerimux/terminal/types:graphics-store-images
           (nerimux/terminal/types:screen-graphics screen)))))

(describe "terminal-suite/kitty-graphics-png"
  (it "shows a PNG file, sent whole or in chunks, at its own size"
    (with-seeds (state 100)
      (multiple-value-bind (file width height pixels) (random-png state)
        (with-screen (s 20 5)
          (let ((replies (apply #'graphics-replies s
                                (chunked-commands "a=T,f=100,i=7" file
                                                  (* 4 (1+ (random 1000 state)))))))
            (check-seeded (equal '("Gi=7;OK") replies) :answer))
          (check-seeded (equalp pixels (first-image-pixels s)) :pixels)
          (check-seeded (equal (list width height) (picture-size s 0 0)) :size)))))

  (it "accepts compressed pixels and compressed PNG files"
    (with-seeds (state 100)
      (let* ((width (1+ (random 12 state))) (height (1+ (random 12 state)))
             (pixels (random-octets state (* 4 width height) 5)))
        (with-screen (s 20 5)
          (check-seeded (equal '("Gi=1;OK")
                               (graphics-replies s (format nil "Ga=t,o=z,i=1,s=~D,v=~D;~A" width height
                                                           (to-base64 (deflate state pixels)))))
                        :answer)
          (check-seeded (equalp pixels (first-image-pixels s)) :pixels)
          (multiple-value-bind (file png-width png-height png-pixels) (random-png state)
            (declare (ignore png-width png-height))
            (check-seeded (equal '("Gi=2;OK")
                                 (graphics-replies s (format nil "Ga=t,f=100,o=z,i=2,S=~D;~A" (length file)
                                                             (to-base64 (deflate state file)))))
                          :png-answer)
            (check-seeded (equalp png-pixels (first-image-pixels s)) :png-pixels))))))

  (it "refuses compressed pixels of the wrong size"
    (with-screen (s 20 5)
      (dolist (size '(2 4))
        (check-replies s (list (format nil "Ga=q,o=z,f=24,i=1,s=1,v=1;~A"
                                       (to-base64 (deflate (sb-ext:seed-random-state 0)
                                                           (octet-vector size)))))
                       '("Gi=1;EINVAL:*")))
      (expect (null (stored-ids s)))))

  (it "answers a PNG query without storing the picture"
    (with-screen (s 20 5)
      (check-replies s (list (format nil "Ga=q,f=100,i=1;~A" (to-base64 (solid-png 2 2 1 2 3))))
                     '("Gi=1;OK"))
      (expect (null (stored-ids s)))))

  (it "reads a PNG file named by its path, with or without its size"
    (with-graphics-file (path "picture.png")
      (let ((file (solid-png 3 2 9 8 7))
            (s (profile-screen :default :allow-graphics-file-transmission t)))
        (with-open-file (out path :direction :output :if-exists :supersede
                                  :element-type '(unsigned-byte 8))
          (write-sequence file out))
        (flet ((command (keys)
                 (format nil "Ga=t,f=100,t=f,i=1,~A;~A" keys (to-base64 (octets path)))))
          (check-replies s (list (command "") (command (format nil "S=~D" (length file)))
                                 (command (format nil "S=~D" (1+ (length file)))) (command "O=99999"))
                         '("Gi=1;OK" "Gi=1;OK" "Gi=1;EBADF:*" "Gi=1;EBADF:*")))))))
