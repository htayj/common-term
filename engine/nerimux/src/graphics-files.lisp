(in-package #:nerimux/terminal/actions)

(eval-when (:compile-toplevel :load-toplevel :execute) (require :sb-posix))

(defun %fail-to-read-file ()
  "Every failure is reported alike, so that a program that cannot read a file
   itself learns nothing about it from the answer."
  (graphics-fail "EBADF" "the image file could not be read"))

(defun %path-below-p (path directory)
  (let ((prefix (concatenate 'string (string-right-trim "/" directory) "/")))
    (and (> (length prefix) 1)
         (> (length path) (length prefix))
         (string= prefix path :end2 (length prefix)))))

(defun %sensitive-path-p (path)
  (and (some (lambda (directory) (%path-below-p path directory)) '("/proc" "/sys" "/dev"))
       (not (%path-below-p path "/dev/shm"))))

(defun %regular-file-p (status)
  (sb-posix:s-isreg (sb-posix:stat-mode status)))

(defun %resolve-path (path)
  "PATH, which must be absolute, with every symbolic link followed."
  (unless (and (plusp (length path)) (char= (char path 0) #\/) (not (find (code-char 0) path)))
    (%fail-to-read-file))
  (sb-ext:native-namestring (truename (sb-ext:parse-native-namestring path))))

(defun %read-file-part (path offset size)
  "SIZE octets of the regular file PATH from OFFSET on, or all of them when SIZE is
   NIL."
  ;; Merely opening a special file can have effects, so its kind is checked first,
  ;; and again once open because the name may have come to mean another file.
  (unless (and (not (%sensitive-path-p path)) (%regular-file-p (sb-posix:stat path)))
    (%fail-to-read-file))
  (let ((descriptor (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock
                                                sb-posix:o-nofollow))))
    (unwind-protect
         (let* ((status (sb-posix:fstat descriptor))
                (available (- (sb-posix:stat-size status) offset))
                (size (or size (max 0 available))))
           (unless (and (%regular-file-p status)
                        (<= size (min available *graphics-storage-quota*)))
             (%fail-to-read-file))
           (let ((data (make-array size :element-type '(unsigned-byte 8)))
                 (stream (sb-sys:make-fd-stream descriptor :input t :auto-close nil
                                                           :element-type '(unsigned-byte 8)
                                                           :buffering :full)))
             (file-position stream offset)
             (unless (= size (read-sequence data stream))
               (%fail-to-read-file))
             data))
      (sb-posix:close descriptor))))

(defun %temporary-graphics-file-p (path)
  "True when PATH is a file a program made for the terminal to read and delete."
  (and (search "tty-graphics-protocol" path)
       (some (lambda (directory) (and directory (%path-below-p path directory)))
             (list "/tmp" "/dev/shm" (sb-ext:posix-getenv "TMPDIR")))))

(defun read-graphics-file (name offset size temporary-p)
  "SIZE octets, or all if it is NIL, from OFFSET on of the file whose path the octets
   NAME encode.  A TEMPORARY-P one is deleted afterwards if it is marked as made for that."
  (handler-case
      (let* ((path (%resolve-path (lispterm.engine.compat:octets-to-string name)))
             (data (%read-file-part path offset size)))
        (when (and temporary-p (%temporary-graphics-file-p path))
          (handler-case (sb-posix:unlink path) (sb-posix:syscall-error () nil)))
        data)
    (graphics-failure (failure) (error failure))
    (error () (%fail-to-read-file))))
