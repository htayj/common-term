(in-package #:nerimux/terminal/actions)

;;; PNG pictures, of every colour type, bit depth and interlacing.

(defparameter *png-signature*
  (coerce '(137 80 78 71 13 10 26 10) '(simple-array (unsigned-byte 8) (*))))

(defun png-p (octets)
  (and (>= (length octets) 8)
       (not (mismatch *png-signature* octets :end2 8))))

(defun %fail-to-read-png (control &rest arguments)
  (graphics-fail "EBADPNG" "~?" control arguments))

(defstruct (png-header (:conc-name png-))
  (width 0 :type (integer 0 #.+maximum-image-dimension+))
  (height 0 :type (integer 0 #.+maximum-image-dimension+))
  (depth 8 :type (member 1 2 4 8 16))
  (color-type 0 :type (member 0 2 3 4 6))
  (interlaced-p nil :type boolean))

(defun %big-endian (octets start count)
  (loop with value = 0
        for index from start below (+ start count)
        do (setf value (logior (ash value 8) (aref octets index)))
        finally (return value)))

(declaim (type (simple-array (unsigned-byte 32) (256)) *crc-table*))
(defparameter *crc-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (index 256 table)
      (let ((value index))
        (loop repeat 8
              do (setf value (if (logtest 1 value)
                                 (logxor #xEDB88320 (ash value -1))
                                 (ash value -1))))
        (setf (aref table index) value)))))

(defun crc-32 (octets start end)
  (declare (type octets octets) (type fixnum start end) (optimize speed))
  (let ((crc #xFFFFFFFF))
    (declare (type (unsigned-byte 32) crc))
    (loop for index of-type fixnum from start below end
          do (setf crc (logxor (aref *crc-table* (logand #xFF (logxor crc (aref octets index))))
                               (ash crc -8))))
    (logxor crc #xFFFFFFFF)))

(defun %png-chunks (octets)
  "The chunks of the PNG file OCTETS up to IEND, as (TYPE START END).  Damaged
   chunks that a picture can do without are left out."
  (loop with position = 8 and size = (length octets)
        while (< position size)
        collect (let* ((start (+ position 8))
                       (end (and (<= start size)
                                 (+ start (%big-endian octets position 4)))))
                  (unless (and end (<= (+ end 4) size))
                    (%fail-to-read-png "the file is cut short"))
                  (let ((type (map 'string #'code-char (subseq octets (+ position 4) start)))
                        (sound-p (= (%big-endian octets end 4)
                                    (crc-32 octets (+ position 4) end))))
                    (unless (or sound-p (logtest #x20 (aref octets (+ position 4))))
                      (%fail-to-read-png "the ~S chunk is damaged" type))
                    (setf position (if (string= type "IEND") size (+ end 4)))
                    (and sound-p (list type start end))))
          into chunks
        finally (return (remove nil chunks))))

(defun %parse-png-header (octets start end)
  (unless (= 13 (- end start))
    (%fail-to-read-png "the header is malformed"))
  (let ((width (%big-endian octets start 4))
        (height (%big-endian octets (+ start 4) 4))
        (depth (aref octets (+ start 8)))
        (color-type (aref octets (+ start 9)))
        (interlace (aref octets (+ start 12))))
    (unless (and (<= 1 width +maximum-image-dimension+)
                 (<= 1 height +maximum-image-dimension+))
      (graphics-fail "EINVAL" "the image must be 1 to ~D pixels wide and high"
                     +maximum-image-dimension+))
    (unless (and (member depth (case color-type
                                 (0 '(1 2 4 8 16))
                                 (3 '(1 2 4 8))
                                 ((2 4 6) '(8 16))))
                 (zerop (aref octets (+ start 10)))
                 (zerop (aref octets (+ start 11)))
                 (<= interlace 1))
      (%fail-to-read-png "the header is malformed"))
    (make-png-header :width width :height height :depth depth :color-type color-type
                     :interlaced-p (= interlace 1))))

(defun %png-channels (header)
  (ecase (png-color-type header) ((0 3) 1) (4 2) (2 3) (6 4)))

(defun %png-passes (header)
  "The passes of the picture, each as its first column and row, the steps between
   its columns and rows, and its width and height."
  (loop for (x y step-x step-y)
          in (if (png-interlaced-p header)
                 '((0 0 8 8) (4 0 8 8) (0 4 4 8) (2 0 4 4) (0 2 2 4) (1 0 2 2) (0 1 1 2))
                 '((0 0 1 1)))
        for width = (ceiling (- (png-width header) x) step-x)
        for height = (ceiling (- (png-height header) y) step-y)
        when (and (plusp width) (plusp height))
          collect (list x y step-x step-y width height)))

(defun %png-row-size (header width)
  "The octets of a row of WIDTH pixels, without its filter."
  (ceiling (* width (png-depth header) (%png-channels header)) 8))

(defun %png-data-size (header)
  (loop for (nil nil nil nil width height) in (%png-passes header)
        sum (* height (1+ (%png-row-size header width)))))

(declaim (inline %paeth))
(defun %paeth (left above corner)
  (declare (type (unsigned-byte 8) left above corner))
  (let* ((estimate (- (+ left above) corner))
         (from-left (abs (- estimate left)))
         (from-above (abs (- estimate above)))
         (from-corner (abs (- estimate corner))))
    (cond ((and (<= from-left from-above) (<= from-left from-corner)) left)
          ((<= from-above from-corner) above)
          (t corner))))

(defun %unfilter-png-rows (data start row-size height distance)
  "Undo the filters of HEIGHT rows in DATA, each a filter octet and ROW-SIZE octets,
   from START on.  DISTANCE is that between an octet and the one it is filtered by."
  (declare (type octets data) (type fixnum start row-size) (type (integer 0 10000) height)
           (type (integer 1 8) distance) (optimize speed))
  (dotimes (row height)
    (let* ((first (+ start 1 (the fixnum (* row (1+ row-size)))))
           (end (+ first row-size))
           (up (1+ row-size)))
      (declare (type fixnum first end up))
      (macrolet ((undo (predictor)
                   `(loop for index of-type fixnum from first below end
                          do (let ((left (if (>= (- index distance) first)
                                             (aref data (- index distance)) 0))
                                   (above (if (plusp row) (aref data (- index up)) 0))
                                   (corner (if (and (plusp row) (>= (- index distance) first))
                                               (aref data (- index up distance)) 0)))
                               (declare (ignorable left above corner))
                               (setf (aref data index)
                                     (logand #xFF (+ (aref data index) ,predictor)))))))
        (case (aref data (1- first))
          (0)
          (1 (undo left))
          (2 (undo above))
          (3 (undo (ash (+ left above) -1)))
          (4 (undo (%paeth left above corner)))
          (t (%fail-to-read-png "a row has an unknown filter")))))))

(declaim (inline %png-sample))
(defun %png-sample (data row index depth)
  "Sample INDEX of the row whose octets start at ROW."
  (declare (type octets data) (type fixnum row index) (type (integer 1 16) depth))
  (case depth
    (8 (aref data (+ row index)))
    (16 (logior (ash (aref data (+ row (* 2 index))) 8) (aref data (+ row (* 2 index) 1))))
    (t (let ((bit (the fixnum (* index depth))))
         (ldb (byte depth (- 8 depth (logand bit 7))) (aref data (+ row (ash bit -3))))))))

(defun %png-pass-pixels (header data start pass palette transparent pixels)
  "Put the pixels of PASS, whose rows start at START in DATA, into the RGBA PIXELS.
   PALETTE holds the RGBA colours of 256 indices.  TRANSPARENT lists the samples of
   the one colour that is not opaque, if any."
  (declare (type octets data palette pixels) (type fixnum start) (optimize speed))
  (destructuring-bind (left top step-x step-y width height) pass
    (declare (type (integer 0 10000) left top step-x step-y width height))
    (let* ((depth (png-depth header))
           (color-type (png-color-type header))
           (channels (%png-channels header))
           (row-size (1+ (the fixnum (%png-row-size header width))))
           (stride (* 4 (png-width header)))
           (greatest (1- (ash 1 depth))))
      (declare (type (integer 1 4) channels) (type fixnum row-size stride))
      (dotimes (y height)
        (loop with row of-type fixnum = (+ start 1 (the fixnum (* y row-size)))
              for x of-type fixnum below width
              for target of-type fixnum from (+ (the fixnum (* stride (+ top (* y step-y))))
                                                (* 4 left))
                by (* 4 step-x)
              do (flet ((sample (channel)
                          (%png-sample data row (+ (* x channels) channel) depth))
                        (octet (sample)
                          (declare (type (unsigned-byte 16) sample))
                          (case depth
                            (8 sample)
                            (16 (ash sample -8))
                            (t (truncate (* 255 sample) greatest))))
                        (put (red green blue alpha)
                          (setf (aref pixels target) red
                                (aref pixels (+ target 1)) green
                                (aref pixels (+ target 2)) blue
                                (aref pixels (+ target 3)) alpha)))
                   (declare (inline sample octet put))
                   (ecase color-type
                     (0 (let* ((grey (sample 0)) (shown (octet grey)))
                          (put shown shown shown (if (eql grey (first transparent)) 0 255))))
                     (2 (let ((red (sample 0)) (green (sample 1)) (blue (sample 2)))
                          (put (octet red) (octet green) (octet blue)
                               (if (and transparent
                                        (eql red (first transparent))
                                        (eql green (second transparent))
                                        (eql blue (third transparent)))
                                   0 255))))
                     (3 (replace pixels palette :start1 target
                                                :start2 (* 4 (the (unsigned-byte 8) (sample 0)))
                                                :end2 (* 4 (1+ (the (unsigned-byte 8) (sample 0))))))
                     (4 (let ((grey (octet (sample 0))))
                          (put grey grey grey (octet (sample 1)))))
                     (6 (put (octet (sample 0)) (octet (sample 1)) (octet (sample 2))
                             (octet (sample 3)))))))))))

(defun %png-palette (octets header color-chunk alpha-chunk)
  "The colours of the 256 indices: opaque black for those the file does not define."
  (let ((palette (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for index from 3 below 1024 by 4 do (setf (aref palette index) 255))
    (when (= 3 (png-color-type header))
      (unless color-chunk
        (%fail-to-read-png "the palette is missing"))
      (destructuring-bind (start end) (rest color-chunk)
        (unless (and (zerop (mod (- end start) 3)) (<= 3 (- end start) 768))
          (%fail-to-read-png "the palette is malformed"))
        (loop for source from start below end by 3
              for target from 0 by 4
              do (replace palette octets :start1 target :start2 source :end2 (+ source 3))))
      (when alpha-chunk
        (loop for source from (second alpha-chunk) below (third alpha-chunk)
              for target from 3 below 1024 by 4
              do (setf (aref palette target) (aref octets source)))))
    palette))

(defun %png-transparent-samples (octets header alpha-chunk)
  "The samples of the colour that a grey or RGB picture declares transparent."
  (let ((count (case (png-color-type header) (0 1) (2 3))))
    (when (and count alpha-chunk (= (* 2 count) (- (third alpha-chunk) (second alpha-chunk))))
      (loop repeat count
            for start from (second alpha-chunk) by 2
            collect (ldb (byte (png-depth header) 0) (%big-endian octets start 2))))))

(defun %png-image-data (octets chunks size)
  "The SIZE octets of filtered rows in the IDAT chunks."
  (let* ((parts (remove "IDAT" chunks :key #'first :test-not #'string=))
         (stream (make-array (loop for (nil start end) in parts sum (- end start))
                             :element-type '(unsigned-byte 8)))
         (position 0))
    (loop for (nil start end) in parts
          do (replace stream octets :start1 position :start2 start :end2 end)
             (incf position (- end start)))
    (multiple-value-bind (data count) (inflate-zlib stream size)
      (unless (= count size)
        (%fail-to-read-png "the file has too few pixels"))
      data)))

(defun decode-png (octets)
  "The width, the height and the RGBA pixels of the PNG file OCTETS, or fail."
  (unless (png-p octets)
    (%fail-to-read-png "the data is not a PNG file"))
  (let ((chunks (%png-chunks octets)))
    (unless (equal "IHDR" (first (first chunks)))
      (%fail-to-read-png "the header is missing"))
    (flet ((chunk (type) (assoc type chunks :test #'string=)))
      (loop for (type) in chunks
            unless (or (lower-case-p (char type 0))
                       (member type '("IHDR" "PLTE" "IDAT" "IEND") :test #'string=))
              do (%fail-to-read-png "the ~S chunk is unknown" type))
      (let* ((header (%parse-png-header octets (second (first chunks)) (third (first chunks))))
             (width (png-width header))
             (height (png-height header))
             (size (%png-data-size header)))
        (when (> (max size (* 4 width height)) *graphics-storage-quota*)
          (graphics-fail "ENOSPC" "the picture does not fit in the storage quota"))
        (let ((data (%png-image-data octets chunks size))
              (palette (%png-palette octets header (chunk "PLTE") (chunk "tRNS")))
              (transparent (%png-transparent-samples octets header (chunk "tRNS")))
              (pixels (make-array (* 4 width height) :element-type '(unsigned-byte 8)))
              (start 0))
          (dolist (pass (%png-passes header))
            (destructuring-bind (pass-width pass-height) (last pass 2)
              (let ((row-size (%png-row-size header pass-width)))
                (%unfilter-png-rows data start row-size pass-height
                                    (ceiling (* (png-depth header) (%png-channels header)) 8))
                (%png-pass-pixels header data start pass palette transparent pixels)
                (incf start (* pass-height (1+ row-size))))))
          (values width height pixels))))))
