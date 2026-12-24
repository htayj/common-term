;;;; The X11 keyboard: the server's XKB keymap and what each key gives in it.

(in-package #:lispterm.display.x11)

(defconstant +xkb-use-extension+ 0)
(defconstant +xkb-select-events+ 1)
(defconstant +xkb-get-map+ 8)
(defconstant +xkb-per-client-flags+ 21)
(defconstant +xkb-core-keyboard+ #x100)
;; Key types, keysyms and the modifier map: the parts of the keymap read here.
(defconstant +xkb-map-parts+ 7)

;; ENTRIES holds a (modifiers . level) pair for every level above the first.
(defstruct key-type mask entries)
(defstruct layout-key types group-info width keysyms)
(defstruct keyboard
  keys
  (modifiers (ltd::modifier-names nil)))

(defun card16-octets (&rest values)
  (loop for value in values collect (ldb (byte 8 0) value) collect (ldb (byte 8 8) value)))

(defun card32-octets (&rest values)
  (loop for value in values append (coerce (xclhb:card32->card8-vector value) 'list)))

(defun xkb-request (client minor octets &optional callback)
  "Send an XKB request whose body is OCTETS. CALLBACK takes the octets of the reply."
  (let ((opcode (xclhb:extension-major-opcode client "XKEYBOARD"))
        (sequence (xclhb:client-request-sequence-number client)))
    (write-sequence (coerce (list* opcode minor (append (card16-octets (/ (+ 4 (length octets)) 4))
                                                        octets))
                            '(vector (unsigned-byte 8)))
                    (xclhb:client-stream client))
    (when callback
      (push (cons sequence (xclhb::make-reply-collback :major-opcode opcode :minor-opcode minor
                                                       :fn callback))
            (xclhb:client-request-reply-callback-table client)))
    (setf (xclhb:client-request-sequence-number client) (ldb (byte 16 0) (1+ sequence)))
    sequence))

(defun xkb-reply (client minor octets)
  (let ((reply (xclhb:wait-reply client (lambda (callback) (xkb-request client minor octets callback)))))
    (unless (vectorp reply) (error 'display-error :detail reply))
    reply))

(defun read-reply-octets (buffer offset length)
  (declare (ignore offset))
  (subseq buffer 0 (+ 32 (* 4 length))))

(defun start-xkb (client)
  "Without this the server gives core clients a group folded into the modifiers,
and a release before every repeated press."
  (xclhb:init-extension client "XKEYBOARD")
  (xclhb:set-extension-reply-readers client "XKEYBOARD"
    (loop for minor in (list +xkb-use-extension+ +xkb-get-map+ +xkb-per-client-flags+)
          collect (list minor #'read-reply-octets)))
  (xclhb:set-extension-event-readers client "XKEYBOARD"
    (list (list 0 (lambda (buffer offset) (declare (ignore offset)) (aref buffer 1)))))
  (when (zerop (aref (xkb-reply client +xkb-use-extension+ (card16-octets 1 0)) 1))
    (error 'display-error :detail "The X server does not support XKB 1.0"))
  (xkb-reply client +xkb-per-client-flags+
             (append (card16-octets +xkb-core-keyboard+ 0)
                     (card32-octets 1 1 0 0 0))) ; detectable auto-repeat
  ;; The server sends a client that uses XKB these in place of MappingNotify.
  (xkb-request client +xkb-select-events+
               (card16-octets +xkb-core-keyboard+ 3 0 3 +xkb-map-parts+ +xkb-map-parts+)))

(defun parse-key-types (octets start count)
  "Return the key types and the offset after them."
  (let ((types (make-array count)))
    (dotimes (index count (values types start))
      (let ((entry-count (aref octets (+ start 5))))
        (setf (aref types index)
              (make-key-type
               :mask (aref octets start)
               :entries (loop repeat entry-count for entry from (+ start 8) by 8
                              unless (zerop (aref octets entry))
                                collect (cons (aref octets (+ entry 1)) (aref octets (+ entry 2))))))
        (incf start (+ 8 (* entry-count (if (zerop (aref octets (+ start 6))) 8 12))))))))

(defun parse-layout-key (octets start types)
  "Return a key and the offset after it."
  (let* ((count (xclhb:read-card16 octets (+ start 6)))
         (keysyms (make-array count)))
    (dotimes (index count)
      (setf (aref keysyms index) (xclhb:read-card32 octets (+ start 8 (* 4 index)))))
    (values (make-layout-key
             :types (loop for group below 4
                          for index = (aref octets (+ start group))
                          collect (and (< index (length types)) (aref types index)))
             :group-info (aref octets (+ start 4)) :width (aref octets (+ start 5))
             :keysyms keysyms)
            (+ start 8 (* 4 count)))))

(defun parse-keymap (octets)
  (multiple-value-bind (types start) (parse-key-types octets 40 (aref octets 15))
    (let ((keys (make-array 256 :initial-element nil)) (modifier-map nil))
      (loop repeat (aref octets 20) for code from (aref octets 17)
            do (setf (values (aref keys code) start) (parse-layout-key octets start types)))
      (loop repeat (aref octets 33) for entry from start by 2
            do (push (cons (aref octets entry) (aref octets (1+ entry))) modifier-map))
      (let ((keyboard (make-keyboard :keys keys)))
        (setf (keyboard-modifiers keyboard)
              (ltd::modifier-names
               (loop for (code . mask) in modifier-map
                     collect (cons (ltd::keysym-key (key-keysym keyboard code 0 0)) mask))))
        keyboard))))

(defun read-keyboard (client)
  (parse-keymap
   (xkb-reply client +xkb-get-map+
              (append (card16-octets +xkb-core-keyboard+ +xkb-map-parts+ 0)
                      (make-list 18 :initial-element 0)))))

(defun effective-group (info group)
  "The group a key uses when GROUP is in force, or NIL for a key without symbols."
  (let ((count (ldb (byte 4 0) info)))
    (cond ((zerop count) nil)
          ((< group count) group)
          (t (case (ldb (byte 2 6) info)
               (1 (1- count))
               (2 (let ((redirect (ldb (byte 2 4) info))) (if (< redirect count) redirect 0)))
               (t (mod group count)))))))

(defun upcase-keysym (keysym)
  "KEYSYM as Caps Lock changes it, in the Unicode range when it changes at all."
  (let* ((char (ltd::keysym-char keysym)) (upper (and char (char-upcase char))))
    (if (eql char upper) keysym (+ #x1000000 (char-code upper)))))

(defun key-keysym (keyboard code group mask)
  "The keysym key CODE gives in GROUP with the modifier bits MASK, 0 for none."
  (let* ((key (aref (keyboard-keys keyboard) code))
         (group (and key (effective-group (layout-key-group-info key) group)))
         (type (and group (nth group (layout-key-types key)))))
    (if (null type) 0
        (let* ((level (or (cdr (assoc (logand mask (key-type-mask type)) (key-type-entries type))) 0))
               (index (+ level (* group (layout-key-width key))))
               (keysym (if (< level (layout-key-width key)) (aref (layout-key-keysyms key) index) 0)))
          (if (and (logbitp 1 mask) (not (logbitp 1 (key-type-mask type))))
              (upcase-keysym keysym) keysym)))))

(defun state-modifiers (keyboard state)
  (ltd::mask-modifiers (ldb (byte 8 0) state) (keyboard-modifiers keyboard)))

(defun state-chord-p (keyboard state)
  (logtest (ldb (byte 8 0) state) (ltd::chord-mask (keyboard-modifiers keyboard))))

(defun typed-keysym (keyboard code state)
  "The keysym key CODE types under STATE, whatever chord it is part of."
  (key-keysym keyboard code (ldb (byte 2 13) state)
              (logandc2 (ldb (byte 8 0) state) (ltd::chord-mask (keyboard-modifiers keyboard)))))

(defun translate-key (keyboard code state)
  "Describe key CODE under the STATE field of a core event, as key-event initargs."
  (let* ((names (keyboard-modifiers keyboard))
         (group (ldb (byte 2 13) state)) (mask (ldb (byte 8 0) state)))
    (ltd::key-description code (logtest mask (ltd::chord-mask names))
     (lambda (level)
       (ecase level
         (:plain (key-keysym keyboard code group 0))
         (:locked (key-keysym keyboard code group
                              (logand mask (ltd::modifiers-mask '(:num-lock) names))))
         (:shifted (key-keysym keyboard code group 1))
         (:typed (key-keysym keyboard code group (logandc2 mask (ltd::chord-mask names))))
         (:base (key-keysym keyboard code 0 0)))))))
