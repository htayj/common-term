(in-package #:nerimux/test/terminal)

(describe "terminal-suite/osc52-coverage"

  (it "osc52-handler-invoked-with-decoded-text"
    (with-screen (s 20 5)
      (let* ((received nil)
             (nerimux/terminal/parser:*osc52-handler*
               (lambda (text) (setf received text))))
        (screen-process-bytes s
          (lispterm.engine.compat:string-to-octets
            (format nil "~C]52;c;aGVsbG8=~C" #\Escape (code-char 7))
            :encoding :utf-8))
        (expect (string= "hello" received)))))

  (it "osc52-write-with-the-built-in-handler-fills-the-clipboard-queue"
    (with-screen (s 20 5)
      (finishes
        (screen-process-bytes s
          (lispterm.engine.compat:string-to-octets
            (format nil "~C]52;c;aGVsbG8=~C\\after" #\Escape #\Escape)
            :encoding :utf-8)))
      (expect (equal (list (nerimux/terminal/parser:osc52-clipboard-sequence "hello"))
                     (nerimux/terminal/types:screen-clipboard-queue s)))
      (expect (string= "after" (row-string s 0 :end 5)))))

  (it "osc52-nil-handler-silently-dropped"
    (with-screen (s 20 5)
      (let ((nerimux/terminal/parser:*osc52-handler* nil))
        (finishes
          (screen-process-bytes s
            (lispterm.engine.compat:string-to-octets
              (format nil "~C]52;c;SGVsbG8=~C" #\Escape (code-char 7))
              :encoding :utf-8))))))

  (it "osc52-read-request-silently-ignored"
    (with-screen (s 20 5)
      (let* ((received :not-called)
             (nerimux/terminal/parser:*osc52-handler*
               (lambda (text) (setf received text))))
        (screen-process-bytes s
          (lispterm.engine.compat:string-to-octets
            (format nil "~C]52;c;?~C" #\Escape (code-char 7))
            :encoding :utf-8))
        (expect (eq :not-called received)))))

  (it "osc52-invalid-utf8-payload-is-dropped"
    (let* ((received :not-called)
           (nerimux/terminal/parser:*osc52-handler*
             (lambda (text) (setf received text))))
      (finishes
        (nerimux/terminal/parser::%handle-osc-52 "c;7aCA"))
      (expect (eq :not-called received))))


  (it "osc52-clipboard-sequence-round-trips-through-base64-decode"
    (let* ((text   "hello, nerimux!")
           (seq    (nerimux/terminal/parser:osc52-clipboard-sequence text))
           (prefix (format nil "~C]52;c;" #\Escape)))
      (expect (string= prefix (subseq seq 0 (length prefix))))
      (expect (string= (format nil "~C\\" #\Escape) (subseq seq (- (length seq) 2))))
      (let* ((payload (subseq seq (length prefix) (- (length seq) 2)))
             (decoded (lispterm.engine.compat:octets-to-string
                       (nerimux/terminal/parser::%base64-decode payload)
                       :encoding :utf-8)))
        (expect (string= text decoded)))))

  (it "osc52-inbound-passthrough-enqueues-on-the-screen"
    (with-screen (s 20 5)
      (nerimux/terminal/parser::%osc52-inbound-passthrough s "from pane")
      (expect (equal (list (nerimux/terminal/parser:osc52-clipboard-sequence
                            "from pane"))
                     (nerimux/terminal/types:screen-clipboard-queue s)))))

  (it "initialize-osc52-handler-restores-the-passthrough-function"
    (let ((nerimux/terminal/parser:*osc52-handler* nil))
      (nerimux/terminal/parser::initialize-osc52-handler)
      (expect (eq #'nerimux/terminal/parser::%osc52-inbound-passthrough
                  nerimux/terminal/parser:*osc52-handler*)))))

(defun osc52 (body)
  (esc "]52;~A~C\\" body #\Escape))

(defun reading-screen ()
  (profile-screen :default :allow-osc52-read t))

(describe "terminal-suite/osc52-selections"

  (it "a read reports what was written, in order with the other replies"
    (let ((s (reading-screen)))
      (feed s (concatenate 'string (osc52 "c;aGVsbG8=") (osc52 "p;d29ybGQ=")))
      (expect (equal (list (osc52 "c;aGVsbG8=") (esc "[?64;1;4;6;7;8;9;21;22;28c"))
                     (reply-to s (concatenate 'string (osc52 "c;?") (esc "[c")))))
      (expect (equal (list (osc52 "p;d29ybGQ=")) (reply-to s (osc52 "p;?"))))))

  (it "the default profile and every named one refuse reads"
    (dolist (profile (nerimux/terminal:terminal-profile-names))
      (let ((s (profile-screen profile)))
        (feed s (osc52 "c;aGVsbG8="))
        (expect (null (reply-to s (osc52 "c;?"))))
        (expect (equal '((:write :clipboard "hello"))
                       (nerimux/terminal:take-selection-requests s))))))

  (it "a refused write claims nothing"
    (let ((s (profile-screen :default :allow-osc52-write nil :allow-osc52-read t)))
      (feed s (osc52 "c;aGVsbG8="))
      (expect (null (nerimux/terminal:take-selection-requests s)))))

  (it "selector letters choose the selections, and none means primary"
    (dolist (case '(("c" :clipboard) ("p" :primary) ("s" :primary) ("" :primary)
                    ("pc" :primary :clipboard) ("q") ("7") ("x")))
      (let ((s (reading-screen)))
        (feed s (osc52 (format nil "~A;aGk=" (first case))))
        (expect (equal (loop for selection in (rest case) collect (list :write selection "hi"))
                       (nerimux/terminal:take-selection-requests s))))))

  (it "only the newest claim on a selection waits for the host"
    (let ((s (reading-screen)))
      (feed s (concatenate 'string (osc52 "c;YQ==") (osc52 "p;Yg==") (osc52 "c;Yw==")))
      (expect (equal '((:write :primary "b") (:write :clipboard "c"))
                     (nerimux/terminal:take-selection-requests s)))))

  (it "data that is not base64 clears the selection and missing padding is accepted"
    (let ((s (reading-screen)))
      (feed s (osc52 "c;aGk"))
      (expect (equal (list (osc52 "c;aGk=")) (reply-to s (osc52 "c;?"))))
      (feed s (osc52 "c;!"))
      (expect (equal (list (osc52 "c;")) (reply-to s (osc52 "c;?"))))))

  (it "a selection another client owns is read through the host"
    (let ((s (reading-screen)))
      (feed s (osc52 "c;aGk="))
      (nerimux/terminal:take-selection-requests s)
      (nerimux/terminal:release-selection s :clipboard)
      (expect (null (reply-to s (osc52 "c;?"))))
      (expect (equal '((:read :clipboard "c")) (nerimux/terminal:take-selection-requests s)))
      (nerimux/terminal:answer-selection-read s "c" "other")
      (nerimux/terminal:answer-selection-read s "c" nil)
      (expect (equal (list (osc52 "c;b3RoZXI=") (osc52 "c;")) (replies s)))))

  (it "reads waiting for a host are bounded and can be discarded"
    (let ((s (reading-screen)))
      (feed s (osc52 "p;aGk="))
      (dotimes (i 40) (feed s (osc52 "c;?")))
      (expect (= 17 (length (nerimux/terminal:screen-selection-requests s))))
      (nerimux/terminal:discard-selection-reads s)
      (expect (equal '((:write :primary "hi")) (nerimux/terminal:take-selection-requests s)))))

  (it "a write does not interrupt the parser, however it is terminated or split"
    (dolist (terminator (list (string (code-char 7)) (format nil "~C\\" #\Escape)))
      (let ((sequence (concatenate 'string (esc "]52;c;aGVsbG8=") terminator "after")))
        (dotimes (split (length sequence))
          (with-screen (s 20 5)
            (feed s (subseq sequence 0 split))
            (feed s (subseq sequence split))
            (expect (string= "after" (row-string s 0 :end 5)))))))))
