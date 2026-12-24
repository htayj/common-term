(in-package #:nerimux/terminal/actions)

(defconstant +maximum-graphics-path-length+ 4096)

(defconstant +maximum-encoded-picture-size+ (* 64 1024 1024)
  "The most octets of compressed or PNG data accepted for one picture.")

(defun %png-format-p (keys)
  (= 100 (graphics-key keys #\f 32)))

(defun %compressed-p (keys)
  (and (assoc #\o keys) t))

(defun %transmitted-size (keys)
  "How many octets of pixels KEYS announce."
  (* (graphics-key keys #\s) (graphics-key keys #\v)
     (if (= 24 (graphics-key keys #\f 32)) 3 4)))

(defun %file-transmission-p (keys)
  (char/= #\d (graphics-key keys #\t #\d)))

(defun %check-picture-size (width height)
  (unless (and (<= 1 width +maximum-image-dimension+)
               (<= 1 height +maximum-image-dimension+))
    (graphics-fail "EINVAL" "the image must be 1 to ~D pixels wide and high"
                   +maximum-image-dimension+))
  (when (> (* 4 width height) *graphics-storage-quota*)
    (graphics-fail "ENOSPC" "the picture does not fit in the storage quota")))

(defun %check-transmission (screen keys)
  "Refuse the image KEYS announce when it cannot be accepted whatever its data."
  (let ((format (graphics-key keys #\f 32))
        (medium (graphics-key keys #\t #\d)))
    (when (eql #\T (graphics-key keys #\a #\t))
      (check-placement-keys keys))
    (case medium
      (#\d)
      ((#\f #\t)
       (unless (profile-allow-graphics-file-transmission (screen-profile screen))
         (graphics-fail "EINVAL" "reading image files is not allowed")))
      (#\s (graphics-fail "EINVAL" "shared memory is not supported"))
      (t (graphics-fail "EINVAL" "unknown transmission medium")))
    (unless (eql #\z (graphics-key keys #\o #\z))
      (graphics-fail "EINVAL" "unknown compression"))
    (case format
      (100)
      ((24 32)
       (%check-picture-size (graphics-key keys #\s) (graphics-key keys #\v))
       (when (and (%file-transmission-p keys) (not (%compressed-p keys))
                  (< 0 (graphics-key keys #\S) (%transmitted-size keys)))
         (graphics-fail "EINVAL" "the image needs more data than the S key announces")))
      (t (graphics-fail "EINVAL" "image format ~D is not supported" format)))))

(defun %upload-limit (keys)
  "How many octets the payloads of the upload KEYS begin may decode to."
  (cond ((%file-transmission-p keys) +maximum-graphics-path-length+)
        ((or (%png-format-p keys) (%compressed-p keys)) +maximum-encoded-picture-size+)
        (t (%transmitted-size keys))))

(defun %add-upload-chunk (upload payload)
  "Decode PAYLOAD and add it to UPLOAD, which may hold no more than announced."
  (let* ((keys (graphics-upload-keys upload))
         (data (decode-graphics-payload payload))
         (size (+ (graphics-upload-size upload) (length data))))
    (when (> size (%upload-limit keys))
      (graphics-fail "EINVAL" "more data than the image needs"))
    (push data (graphics-upload-chunks upload))
    (setf (graphics-upload-size upload) size)))

(defun %upload-octets (upload)
  (let ((octets (make-array (graphics-upload-size upload) :element-type '(unsigned-byte 8)))
        (end (graphics-upload-size upload)))
    (dolist (chunk (graphics-upload-chunks upload) octets)
      (decf end (length chunk))
      (replace octets chunk :start1 end))))

(defun %opaque-pixels (data)
  "The RGBA pixels of the RGB octets DATA."
  (declare (type (simple-array (unsigned-byte 8) (*)) data))
  (let ((pixels (make-array (* 4 (floor (length data) 3)) :element-type '(unsigned-byte 8)
                                                          :initial-element 255)))
    (loop for source of-type fixnum from 0 below (length data) by 3
          for target of-type fixnum from 0 by 4
          do (replace pixels data :start1 target :start2 source :end2 (+ source 3)))
    pixels))

(defun %received-octets (upload)
  "What the finished UPLOAD transmitted, from the file it names if it names one."
  (let* ((keys (graphics-upload-keys upload))
         (octets (%upload-octets upload))
         (announced (graphics-key keys #\S)))
    (if (%file-transmission-p keys)
        (read-graphics-file octets (graphics-key keys #\O)
                            (cond ((not (or (%png-format-p keys) (%compressed-p keys)))
                                   (%transmitted-size keys))
                                  ((plusp announced) announced))
                            (eql #\t (graphics-key keys #\t)))
        octets)))

(defun %decompressed-octets (octets limit)
  (multiple-value-bind (data size more-p) (inflate-zlib octets limit)
    (when more-p
      (graphics-fail "EINVAL" "the compressed data holds more than the image needs"))
    (if (= size (length data)) data (subseq data 0 size))))

(defun %uploaded-picture (upload)
  "The width, the height and the RGBA pixels of the finished UPLOAD."
  (let* ((keys (graphics-upload-keys upload))
         (png-p (%png-format-p keys))
         (size (if png-p +maximum-encoded-picture-size+ (%transmitted-size keys)))
         (octets (%received-octets upload))
         (data (if (%compressed-p keys) (%decompressed-octets octets size) octets)))
    (cond (png-p (decode-png data))
          ((/= size (length data))
           (graphics-fail "EINVAL" "~D octets of data for an image that needs ~D"
                          (length data) size))
          (t (values (graphics-key keys #\s) (graphics-key keys #\v)
                     (if (= 24 (graphics-key keys #\f 32)) (%opaque-pixels data) data))))))

(defun %finish-upload (screen upload)
  "Carry out the a=q, a=t or a=T command whose data is now complete.  Returns the
   id to answer with."
  (when (graphics-upload-failure upload)
    (error (graphics-upload-failure upload)))
  (let* ((keys (graphics-upload-keys upload))
         (action (graphics-key keys #\a #\t))
         (anonymous-p (and (zerop (graphics-key keys #\i)) (zerop (graphics-key keys #\I)))))
    (multiple-value-bind (width height pixels) (%uploaded-picture upload)
      (if (or (eql action #\q) (and anonymous-p (eql action #\t)))
          (graphics-key keys #\i)
          (let ((image (store-graphics-image screen keys width height pixels)))
            (when (eql action #\T)
              (place-graphics-image screen keys image))
            (graphics-image-id image))))))

(defun %receive-chunk (screen upload keys payload)
  "Add PAYLOAD, sent with KEYS, to UPLOAD, which ends unless the m key promises
   more.  What is wrong with it is not reported before its end."
  (let ((store (screen-graphics screen))
        (more-p (= 1 (graphics-key keys #\m))))
    (unless (graphics-upload-failure upload)
      (handler-case (%add-upload-chunk upload payload)
        (graphics-failure (failure)
          (setf (graphics-upload-failure upload) failure
                (graphics-upload-chunks upload) nil))))
    (setf (graphics-store-upload store) (when more-p upload))
    (unless more-p
      (%finish-upload screen upload))))

(defun %begin-upload (screen keys payload)
  (let ((upload (make-graphics-upload :keys keys)))
    (handler-case (%check-transmission screen keys)
      (graphics-failure (failure)
        (setf (graphics-upload-failure upload) failure)))
    (%receive-chunk screen upload keys payload)))

(defun %later-chunk-p (upload keys)
  "True when a command with KEYS carries on UPLOAD: it has no key but m, q and the
   same action."
  (every (lambda (entry)
           (case (car entry)
             ((#\m #\q) t)
             (#\a (eql (cdr entry) (graphics-key (graphics-upload-keys upload) #\a #\t)))))
         keys))

(defun %visible-placements (screen left top right bottom)
  "The placements shown in the cells from LEFT, TOP to RIGHT, BOTTOM, counted from
   0 and including the last."
  (let ((found '()))
    (loop for y from (max 0 top) to (min bottom (1- (screen-height screen)))
          do (loop for x from (max 0 left) to (min right (1- (screen-width screen)))
                   for slice = (cell-image (screen-cell screen x y))
                   for placement = (and slice (image-slice-placement slice))
                   when (and placement (graphics-placement-pixels placement))
                     do (pushnew placement found)))
    found))

(defun %deletion-targets (screen keys)
  "The placements the d key of KEYS selects, and the images it names itself."
  (let ((placements (graphics-store-placements (screen-graphics screen)))
        (images (graphics-store-images (screen-graphics screen)))
        (last-column (1- (screen-width screen)))
        (last-row (1- (screen-height screen)))
        (x (1- (graphics-key keys #\x)))
        (y (1- (graphics-key keys #\y)))
        (z (graphics-key keys #\z)))
    (flet ((with-z (candidates)
             (remove z candidates :key #'graphics-placement-z :test-not #'=))
           (of-image (image)
             (let ((id (graphics-key keys #\p)))
               (when image
                 (values (remove-if-not (lambda (placement)
                                          (or (zerop id) (= id (graphics-placement-id placement))))
                                        (image-placements screen image))
                         (list image)))))
           (at-cell (x y)
             (%visible-placements screen x y x y)))
      (case (char-downcase (graphics-key keys #\d #\a))
        (#\a (%visible-placements screen 0 0 last-column last-row))
        (#\c (at-cell (screen-cursor-x screen) (screen-cursor-y screen)))
        (#\p (at-cell x y))
        (#\q (with-z (at-cell x y)))
        (#\x (%visible-placements screen x 0 x last-row))
        (#\y (%visible-placements screen 0 y last-column y))
        (#\z (with-z placements))
        (#\i (of-image (and (plusp (graphics-key keys #\i)) (find-graphics-image screen keys))))
        (#\n (of-image (and (plusp (graphics-key keys #\I)) (find-graphics-image screen keys))))
        (#\r (let ((selected (remove-if-not
                              (lambda (image)
                                (and (plusp (graphics-image-id image))
                                     (<= (1+ x) (graphics-image-id image) (1+ y))))
                              images)))
               (values (loop for image in selected append (image-placements screen image))
                       selected)))
        (#\f (graphics-fail "EINVAL" "animation is not supported"))
        (t (graphics-fail "EINVAL" "unknown deletion"))))))

(defun %delete-graphics (screen keys)
  "Carry out a=d.  An upper-case d key also frees the images left without a
   placement.  A deletion that succeeds has no answer."
  (multiple-value-bind (placements images) (%deletion-targets screen keys)
    (let ((affected (union images (mapcar #'graphics-placement-image placements))))
      (dolist (placement placements)
        (remove-graphics-placement screen placement))
      (when (upper-case-p (graphics-key keys #\d #\a))
        (free-unplaced-images screen affected))))
  nil)

(defun %put-graphics (screen keys)
  "Carry out a=p.  Returns the id of the image."
  (let ((image (find-graphics-image screen keys)))
    (unless image
      (graphics-fail "ENOENT" "there is no such image"))
    (place-graphics-image screen keys image)
    (graphics-image-id image)))

(defun %run-graphics-command (screen keys payload)
  (when (and (plusp (graphics-key keys #\i)) (plusp (graphics-key keys #\I)))
    (graphics-fail "EINVAL" "an image id and an image number exclude each other"))
  (case (graphics-key keys #\a #\t)
    ((#\q #\t #\T) (%begin-upload screen keys payload))
    (#\p (%put-graphics screen keys))
    (#\d (%delete-graphics screen keys))
    ((#\a #\c #\f) (graphics-fail "EINVAL" "animation is not supported"))
    (t (graphics-fail "EINVAL" "unknown action"))))

(defun execute-graphics-command (screen octets)
  "Carry out the kitty graphics command OCTETS, control data and then a payload
   after a semicolon.  A malformed command is ignored."
  (when (profile-kitty-graphics (screen-profile screen))
    (let ((end (or (position (char-code #\;) octets) (length octets)))
          (upload (graphics-store-upload (screen-graphics screen))))
      (multiple-value-bind (keys well-formed-p)
          (parse-graphics-keys (map 'string #'code-char (subseq octets 0 end)))
        (when well-formed-p
          (let ((payload (subseq octets (min (1+ end) (length octets)))))
            (cond ((and upload (%later-chunk-p upload keys))
                   (when (assoc #\q keys)
                     (push (assoc #\q keys) (graphics-upload-keys upload)))
                   (call-with-graphics-reply
                    screen (graphics-upload-keys upload)
                    (lambda () (%receive-chunk screen upload keys payload))))
                  (t
                   (setf (graphics-store-upload (screen-graphics screen)) nil)
                   (call-with-graphics-reply
                    screen keys
                    (lambda () (%run-graphics-command screen keys payload)))))))))))
