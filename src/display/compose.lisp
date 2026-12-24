;;;; Dead keys and Compose: sequences of keys that type one text together, by the
;;;; tables of libxkbcommon, which are those of X11 and the user's ~/.XCompose.
(in-package #:lispterm.display)

(cffi:define-foreign-library xkbcommon (:unix "libxkbcommon.so.0"))
(defvar *xkb-library* nil)
(defun ensure-xkb-library ()
  (or *xkb-library*
      (let ((path (or (let ((public (uiop:getenv "COMTERM_XKBCOMMON_LIBRARY")))
                        (and public (plusp (length public)) public))
                      (uiop:getenv "LISPTERM_XKBCOMMON_LIBRARY"))))
        (setf *xkb-library*
              (if (and path (plusp (length path)))
                  (cffi:load-foreign-library path)
                  (cffi:use-foreign-library xkbcommon))))))

(cffi:defcfun ("xkb_context_new" %xkb-context-new) :pointer (flags :int))
(cffi:defcfun ("xkb_context_unref" %xkb-context-unref) :void (context :pointer))
(cffi:defcfun ("xkb_compose_table_new_from_locale" %compose-table-from-locale) :pointer
  (context :pointer) (locale :string) (flags :int))
(cffi:defcfun ("xkb_compose_table_new_from_buffer" %compose-table-from-buffer) :pointer
  (context :pointer) (buffer :pointer) (length :unsigned-long) (locale :string)
  (format :int) (flags :int))
(cffi:defcfun ("xkb_compose_table_unref" %compose-table-unref) :void (table :pointer))
(cffi:defcfun ("xkb_compose_state_new" %compose-state-new) :pointer (table :pointer) (flags :int))
(cffi:defcfun ("xkb_compose_state_unref" %compose-state-unref) :void (state :pointer))
(cffi:defcfun ("xkb_compose_state_feed" %compose-feed) :int (state :pointer) (keysym :uint32))
(cffi:defcfun ("xkb_compose_state_reset" %compose-reset) :void (state :pointer))
(cffi:defcfun ("xkb_compose_state_get_status" %compose-status) :int (state :pointer))
(cffi:defcfun ("xkb_compose_state_get_utf8" %compose-utf8) :int
  (state :pointer) (buffer :pointer) (size :unsigned-long))

(defconstant +xkb-no-default-includes+ 1)

;; SWALLOWED holds the codes of the keys that are down and went into a sequence.
(defstruct compose state swallowed)

(defun compose-locales ()
  "The locales whose sequences to try. The text typed is UTF-8 in any of them, so
one without sequences of its own, such as C, has those of en_US.UTF-8."
  (let ((locale (loop for name in '("LC_ALL" "LC_CTYPE" "LANG")
                      for value = (uiop:getenv name)
                      when (plusp (length value)) return value)))
    (append (when (and locale (not (member locale '("C" "POSIX") :test #'string=))) (list locale))
            '("en_US.UTF-8"))))

(defun make-compose-from (table-function)
  "A COMPOSE with the table that TABLE-FUNCTION gives for a context, or NIL for none."
  (let ((context (%xkb-context-new +xkb-no-default-includes+)))
    (unless (cffi:null-pointer-p context)
      (unwind-protect
           (let ((table (funcall table-function context)))
             (unless (cffi:null-pointer-p table)
               (unwind-protect
                    (let ((state (%compose-state-new table 0)))
                      (unless (cffi:null-pointer-p state) (make-compose :state state)))
                 (%compose-table-unref table))))
        (%xkb-context-unref context)))))

(defun open-compose ()
  "The sequences of the user's locale, or NIL without libxkbcommon or any table."
  (handler-case (ensure-xkb-library)
    (error () (return-from open-compose nil)))
  (loop for locale in (compose-locales)
        thereis (make-compose-from
                 (lambda (context) (%compose-table-from-locale context locale 0)))))

(defun close-compose (compose)
  (when (and compose (compose-state compose))
    (%compose-state-unref (shiftf (compose-state compose) nil))))

(defun reset-compose (compose)
  "Forget the sequence begun and the keys that are down, as when the focus goes."
  (when compose
    (%compose-reset (compose-state compose))
    (setf (compose-swallowed compose) nil)))

(defun composed-text (compose)
  (cffi:with-foreign-object (buffer :uint8 256)
    (let ((length (%compose-utf8 (compose-state compose) buffer 256)))
      (when (< 0 length 256)
        (cffi:foreign-string-to-lisp buffer :count length :encoding :utf-8)))))

(defun composed-description (description text)
  "The key-event initargs of a key that ends a sequence with TEXT. One that types
nothing itself, or is on the keypad, counts as the key of the text."
  (let ((key (getf description :key)))
    (if (characterp key)
        (let ((description (copy-list description)))
          (setf (getf description :text) text)
          description)
        (list :key (char text 0) :text text))))

(defun compose-press (compose code keysym description &key chord-p repeat-p)
  "What a press of key CODE, which types KEYSYM, gives after the keys before it: key-event
initargs like DESCRIPTION, or NIL when the key only goes into a sequence. REPEAT-P is true
of a key that is already down. A chord ends the sequence, and so does a key that does not
belong to it, which is then lost as in Xlib."
  (cond ((null compose) description)
        ((member code (compose-swallowed compose)) nil)
        (repeat-p description)
        (chord-p
         (unless (or (null description) (key-modifier (getf description :key)))
           (%compose-reset (compose-state compose)))
         description)
        ((or (zerop keysym) (zerop (%compose-feed (compose-state compose) keysym))) description)
        (t (ecase (%compose-status (compose-state compose))
             (0 description)
             (2 (let ((text (composed-text compose)))
                  (%compose-reset (compose-state compose))
                  (when text (composed-description description text))))
             ((1 3)
              (push code (compose-swallowed compose))
              nil)))))

(defun compose-release (compose code)
  (when compose
    (setf (compose-swallowed compose) (remove code (compose-swallowed compose)))))
