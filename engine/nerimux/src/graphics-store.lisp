(in-package #:nerimux/terminal/actions)

(defconstant +maximum-image-dimension+ 10000
  "The widest and the tallest picture accepted, in pixels.")

(defparameter *graphics-storage-quota* (* 320 1024 1024)
  "Octets of pixels one screen may keep, its images and the scaled or cropped
   copies of its placements together.")

(defun find-graphics-image (screen keys)
  "The image the i key of KEYS names, or the latest with the number its I key
   gives, or NIL."
  (let ((id (graphics-key keys #\i))
        (number (graphics-key keys #\I))
        (images (graphics-store-images (screen-graphics screen))))
    (cond ((plusp id) (find id images :key #'graphics-image-id))
          ((plusp number) (find number images :key #'graphics-image-number)))))

(defun image-placements (screen image)
  (remove image (graphics-store-placements (screen-graphics screen))
          :key #'graphics-placement-image :test-not #'eq))

(defun remove-graphics-placement (screen placement)
  "Stop showing PLACEMENT, wherever its cells are now."
  (let ((store (screen-graphics screen)))
    (setf (graphics-store-placements store)
          (delete placement (graphics-store-placements store))
          (graphics-placement-pixels placement) nil
          (graphics-placement-image placement) nil
          (screen-dirty-p screen) t)))

(defun remove-graphics-image (screen image)
  "Forget IMAGE and stop showing it."
  (let ((store (screen-graphics screen)))
    (dolist (placement (image-placements screen image))
      (remove-graphics-placement screen placement))
    (setf (graphics-store-images store) (delete image (graphics-store-images store)))))

(defun reset-graphics (screen)
  "Forget every image, placement and unfinished upload."
  (dolist (placement (graphics-store-placements (screen-graphics screen)))
    (remove-graphics-placement screen placement))
  (setf (screen-graphics screen) (make-graphics-store)))

(defun %placements-in-cells (screen)
  "A table of the placements that some cell of either screen or of the scrollback
   still shows."
  (let ((found (make-hash-table :test 'eq)))
    (flet ((visit (cells)
             (loop for cell across (the simple-vector cells)
                   for slice = (cell-image cell)
                   when slice
                     do (setf (gethash (image-slice-placement slice) found) t))))
      (loop for row across (screen-rows screen) do (visit row))
      (when (screen-alt-cells screen)
        (visit (screen-alt-cells screen)))
      (do-history (cells (screen-history screen))
        (visit cells)))
    found))

(defun prune-graphics (screen)
  "Drop the placements no cell shows any more, and then the images that nothing
   shows or can name."
  (let ((store (screen-graphics screen)))
    (when (graphics-store-placements store)
      (let ((shown (%placements-in-cells screen)))
        (dolist (placement (graphics-store-placements store))
          (unless (gethash placement shown)
            (remove-graphics-placement screen placement)))))
    (setf (graphics-store-images store)
          (delete-if (lambda (image)
                       (and (zerop (graphics-image-id image))
                            (null (image-placements screen image))))
                     (graphics-store-images store))
          (graphics-store-prune-at store)
          (max +graphics-prune-threshold+
               (* 2 (length (graphics-store-placements store)))))))

(defun free-unplaced-images (screen images)
  "Forget those of IMAGES that no placement uses."
  (when images
    (prune-graphics screen)
    (dolist (image images)
      (unless (image-placements screen image)
        (remove-graphics-image screen image)))))

(defun %graphics-storage-used (store)
  (+ (loop for image in (graphics-store-images store)
           sum (length (graphics-image-pixels image)))
     (loop for placement in (graphics-store-placements store)
           for pixels = (graphics-placement-pixels placement)
           unless (eq pixels (graphics-image-pixels (graphics-placement-image placement)))
             sum (length pixels))))

(defun make-graphics-room (screen size &optional kept-image)
  "Make room for SIZE more octets of pixels, giving up the oldest images first and
   those on show last, but never KEPT-IMAGE.  Fail when that is not enough."
  (let ((store (screen-graphics screen)))
    (flet ((room-p ()
             (<= (+ size (%graphics-storage-used store)) *graphics-storage-quota*)))
      (unless (room-p)
        (prune-graphics screen)
        (flet ((evict (evictable-p)
                 (dolist (image (reverse (graphics-store-images store)))
                   (when (room-p) (return))
                   (when (and (not (eq image kept-image)) (funcall evictable-p image))
                     (remove-graphics-image screen image)))))
          (evict (lambda (image) (null (image-placements screen image))))
          (evict (constantly t)))
        (unless (room-p)
          (graphics-fail "ENOSPC" "the picture does not fit in the storage quota"))))))

(defun %allocate-image-id (store)
  (loop for id = (graphics-store-next-id store)
        do (setf (graphics-store-next-id store)
                 (if (= id #xFFFFFFFF) +first-allocated-image-id+ (1+ id)))
        unless (find id (graphics-store-images store) :key #'graphics-image-id)
          return id))

(defun store-graphics-image (screen keys width height pixels)
  "Keep a picture under the id or number KEYS gives, replacing the image that has
   the id, and return it."
  (let* ((store (screen-graphics screen))
         (id (graphics-key keys #\i))
         (number (graphics-key keys #\I))
         (replaced (and (plusp id) (find-graphics-image screen keys))))
    (when replaced
      (remove-graphics-image screen replaced))
    (make-graphics-room screen (length pixels))
    (let ((image (make-graphics-image
                  :id (if (plusp number) (%allocate-image-id store) id)
                  :number number :width width :height height :pixels pixels)))
      (push image (graphics-store-images store))
      image)))
