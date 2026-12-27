;;;; Finite synthetic controls only. Load the driver explicitly before this file.
(defpackage #:vttest-screen-driver-tests (:use #:cl) (:export #:run-tests))
(in-package #:vttest-screen-driver-tests)

(defun geometry ()
  ;; Exact producer order: geometry-status APPEND display-metrics/X11 metrics.
  '(:request-id 7 :display-epoch 2 :epoch 3 :metric-generation 0
    :cell-width 8 :cell-height 16 :phase :settled :reason :server-compatible
    :requested-columns 80 :requested-rows 24 :deadline 12345
    :requested-width 640 :requested-height 384 :actual-width 640 :actual-height 384
    :columns 80 :rows 24 :presentation 10 :target-presentation 8
    :columns 80 :rows 24 :width 640 :height 384 :cell-width 8 :cell-height 16
    :backend :x11 :configure-sequence 42 :window-id 123 :depth 24 :bits-per-pixel 32))
(defun status-record (frame phase)
  (list :id 1 :state :attached :backend :x11 :worker-alive-p t :error-count 0
        :rows 24 :columns 80 :engine-geometry-generation 7 :pty-rows 24 :pty-columns 80
        :geometry (copy-list (geometry)) :frames frame :blink-phase phase :blink-visible t
        :bytes-received 100 :transport-state :open :process-state :running
        :child-pid 456 :input-pending 0 :input-limit 65536))
(defun fixture (&optional (phase t) (pause 13))
  (let* ((before (status-record 9 (not phase))) (ready (status-record 10 phase))
         (identity (list :area (copy-seq "screen-features") :pause pause :backend :x11
                         :host-id 1 :child-pid 456 :window-id 123 :target-output 100
                         :engine-geometry-generation 7 :request-id 7 :display-epoch 2
                         :epoch 3 :metric-generation 0 :scale 1))
         (barrier (list :recorder-version 3 :desired-scale 1 :target-output 100
                        :before-frame 9 :before-status (copy-tree before)
                        :status (copy-tree ready) :native-ack-output -1)))
    (list before ready (copy-tree ready) (copy-tree ready) barrier identity)))
(defun without-key (plist key &optional only-first)
  (let ((removed nil))
    (loop for (k v) on plist by #'cddr
          unless (and (eq k key) (or (not only-first) (not removed))
                      (setf removed t)) append (list k v))))
(defun occurrence-cell (plist key occurrence)
  (loop for tail on plist by #'cddr when (eq (car tail) key)
        do (when (zerop (decf occurrence)) (return (cdr tail)))))

(defun run-tests ()
  (let ((count 0))
    (labels ((check (test label)
               (incf count) (unless test (error "Control failed: ~s" label)))
             (admit (f) (apply #'vttest-screen-driver:validate-screen-interval f))
             (refuse (label mutate)
               (let ((f (fixture)))
                 (funcall mutate f)
                 (check (handler-case (progn (admit f) nil)
                          (vttest-screen-driver:interval-refusal (c)
                            (and (vttest-screen-driver:refusal-field c)
                                 (vttest-screen-driver:refusal-reason c)))) label)))
             (change (index key value)
               (refuse (list index key value)
                       (lambda (f) (setf (getf (nth index f) key) value))))
             (geometry-change (index key value)
               (refuse (list :geometry index key value)
                       (lambda (f) (setf (getf (getf (nth index f) :geometry) key) value)))))
      (dolist (phase '(nil t))
        (dolist (pause '(13 14 15))
          (let* ((f (fixture phase pause)) (original (copy-tree f)))
            (multiple-value-bind (binding actual) (admit f)
              (check (eq actual phase) (list :phase phase pause))
              (check (equal f original) :unchanged-input)
              (let ((saved (vttest-screen-driver:binding-records binding)))
                (setf (getf (first f) :frames) 999
                      (char (getf (sixth f) :area) 0) #\X)
                (check (equal saved (vttest-screen-driver:binding-records binding))
                       :input-isolated)
                (let ((exposed (vttest-screen-driver:binding-records binding)))
                  (setf (getf (getf exposed :ready) :frames) 999
                        (char (getf (getf exposed :identity) :area) 0) #\Y)
                  (check (equal saved (vttest-screen-driver:binding-records binding))
                         :output-isolated)))))))
      ;; Source-realistic reproducer, now positive for every supported capture.
      ;; X11 publishes :SERVER-COMPATIBLE, propagated through geometry-status.
      (dolist (phase '(nil t))
        (dolist (pause '(13 14 15))
          (let ((f (fixture phase pause)))
            (dolist (s (subseq f 0 4))
              (setf (getf (getf s :geometry) :reason) :server-compatible))
            (setf (getf (fifth f) :before-status) (copy-tree (first f))
                  (getf (fifth f) :status) (copy-tree (second f)))
            (multiple-value-bind (binding actual) (admit f)
              (check (and (functionp binding) (eq actual phase))
                     (list :source-settled-reason phase pause))))
          ;; Each raw status and each independent barrier copy must retain
          ;; the exact reason and cardinality, including a present NIL phase.
          (dolist (target '(0 1 2 3 :before-status :status))
            (dolist (bad '(:nil :missing :duplicate :wrong))
              (let* ((f (fixture phase pause))
                     (record (if (integerp target) (nth target f)
                                 (getf (fifth f) target)))
                     (g (getf record :geometry)))
                (setf (getf record :geometry)
                      (ecase bad
                        (:nil (setf (getf g :reason) nil) g)
                        (:missing (without-key g :reason))
                        (:duplicate (append g '(:reason :server-compatible)))
                        (:wrong (setf (getf g :reason) :arbitrary) g)))
                (check
                 (handler-case (progn (admit f) nil)
                   (vttest-screen-driver:interval-refusal (c)
                     (and (eq (vttest-screen-driver:refusal-field c)
                              (if (integerp target) :reason target))
                          (eq (vttest-screen-driver:refusal-reason c)
                              (if (and (integerp target)
                                       (member bad '(:missing :duplicate)))
                                  :cardinality :unexpected-value)))))
                 (list :settled-reason phase pause target bad)))))))
      ;; Every required field independently missing, including each status phase.
      (loop for index from 0 to 5
            for keys in (list vttest-screen-driver::+status-keys+
                              vttest-screen-driver::+status-keys+
                              vttest-screen-driver::+status-keys+
                              vttest-screen-driver::+status-keys+
                              vttest-screen-driver::+barrier-keys+
                              vttest-screen-driver::+identity-keys+)
            do (dolist (key keys)
                 (refuse (list :missing index key)
                         (lambda (f) (setf (nth index f) (without-key (nth index f) key))))
                 (refuse (list :duplicate index key)
                         (lambda (f) (setf (nth index f)
                                           (append (nth index f) (list key (getf (nth index f) key))))))))
      (dolist (key '(:columns :rows :cell-width :cell-height))
        (loop for occurrence from 1 to 2 do
          (dolist (bad '(nil "8" 0 999))
            (refuse (list :geometry-duplicate-value key occurrence bad)
                    (lambda (f)
                      (setf (car (occurrence-cell (getf (second f) :geometry) key occurrence)) bad)))))
        (refuse (list :geometry-missing key)
                (lambda (f) (setf (getf (second f) :geometry)
                                 (without-key (getf (second f) :geometry) key t))))
        (refuse (list :geometry-extra key)
                (lambda (f) (let ((g (getf (second f) :geometry)))
                             (setf (getf (second f) :geometry)
                                   (append g (list key (getf g key))))))))
      (dolist (key (remove-duplicates vttest-screen-driver::+geometry-keys+))
        (refuse (list :geometry-all-missing key)
                (lambda (f) (setf (getf (second f) :geometry)
                                 (without-key (getf (second f) :geometry) key))))
        (unless (member key '(:columns :rows :cell-width :cell-height))
          (refuse (list :geometry-forbidden-duplicate key)
                  (lambda (f) (let ((g (getf (second f) :geometry)))
                               (setf (getf (second f) :geometry)
                                     (append g (list key (getf g key)))))))))
      (loop for index from 0 to 5 do
        (refuse (list :unknown index)
                (lambda (f) (setf (nth index f) (append (nth index f) '(:unknown 1 :unknown 1)))))
        (dolist (bad (list nil '(:id) '(:id . 1) (make-list 9000)))
          (refuse (list :malformed index (if bad :nonempty :nil))
                  (lambda (f) (setf (nth index f) bad))))
        (refuse (list :circular index)
                (lambda (f) (let ((x (list :id 1))) (setf (cddr x) x (nth index f) x)))))
      (loop for index from 0 to 3 do
        (dolist (key '(:blink-phase :blink-visible))
          (dolist (bad '(0 :yes "true")) (change index key bad)))
        (change index :blink-visible nil)
        (dolist (bytes '(99 101)) (change index :bytes-received bytes))
        (dolist (kv '((:id 2) (:child-pid 457) (:backend :wayland)
                      (:state :detached) (:worker-alive-p nil) (:error-count 1)
                      (:input-pending 1) (:process-state :exited) (:transport-state :closed)
                      (:engine-geometry-generation 8) (:rows 25) (:pty-columns 81)))
          (change index (first kv) (second kv)))
        (dolist (kv '((:phase :pending) (:request-id 8) (:epoch 4)
                      (:display-epoch 3) (:metric-generation 1) (:window-id 124)
                      (:actual-width 641) (:requested-height 385)
                      (:target-presentation 11)))
          (geometry-change index (first kv) (second kv))))
      (change 3 :blink-phase nil)
      (change 2 :blink-phase nil)
      (change 1 :frames 9)
      (change 3 :frames 11)
      (change 3 :frames 12) ; same phase after two possible flips still refuses
      (change 4 :before-frame 8)
      (change 4 :target-output 99)
      (change 4 :target-output 101)
      (change 4 :desired-scale 2)
      (change 4 :recorder-version 2)
      (change 4 :native-ack-output 100)
      (change 4 :status (status-record 11 t))
      (change 4 :before-status (status-record 8 t))
      (change 5 :scale 2)
      (change 5 :pause 12)
      (change 5 :request-id 8)
      ;; Full original record ordering matters, not only GETF values.
      (refuse :reordered-final
              (lambda (f) (let ((s (fourth f)))
                            (setf (fourth f) (append (cddr s) (subseq s 0 2))))))
      (change 1 :frames 8)
      (dolist (bad (list '(:phase . :settled) '(:phase) (make-list 9000)))
        (refuse :nested-malformed
                (lambda (f) (setf (getf (second f) :geometry) bad))))
      (refuse :nested-circular
              (lambda (f) (let ((g (getf (second f) :geometry)))
                            (setf (cdr (last g)) g))))
      (refuse :unknown-geometry-duplicate
              (lambda (f) (setf (getf (second f) :geometry)
                               (append (getf (second f) :geometry) '(:alien 1 :alien 1)))))
      (let* ((f (fixture)) (original (copy-tree f)))
        (setf (getf (fourth f) :frames) 11
              (getf (fourth original) :frames) 11)
        (handler-case (admit f) (vttest-screen-driver:interval-refusal () nil))
        (check (equal original f) :refusal-input-unchanged))
      (dolist (sequence '(nil 0 65535))
        (let ((f (fixture)))
          (dolist (s (subseq f 0 4))
            (setf (getf (getf s :geometry) :configure-sequence) sequence))
          (setf (getf (fifth f) :before-status) (copy-tree (first f))
                (getf (fifth f) :status) (copy-tree (second f)))
          (check (functionp (admit f)) (list :diagnostic-sequence sequence))))
      (dolist (bad '(-1 65536 :unknown))
        (geometry-change 1 :configure-sequence bad))
      (format t "~d finite screen interval controls passed.~%" count)
      count)))
