(in-package #:nerimux/test/terminal)

(defun apc (body)
  (format nil "~C_~A~C\\" #\Escape body #\Escape))

(defun repeated (string count)
  (with-output-to-string (out)
    (loop repeat count do (write-string string out))))

(defun solid-command (keys pixel width height)
  "A graphics command with KEYS and the RGB data of a WIDTH by HEIGHT picture whose
   every pixel is the four Base64 characters PIXEL."
  (apc (format nil "G~A,f=24,s=~D,v=~D;~A" keys width height
               (repeated pixel (* width height)))))

(defun graphics-replies (screen &rest bodies)
  "Send each of BODIES as an APC string; return the bodies of the APC replies."
  (feed screen (format nil "~{~A~}" (mapcar #'apc bodies)))
  (mapcar (lambda (reply)
            (expect (string= (esc "_") (subseq reply 0 2)))
            (expect (string= (esc "\\") (subseq reply (- (length reply) 2))))
            (subseq reply 2 (- (length reply) 2)))
          (replies screen)))

(defun prefixed-p (prefix string)
  (and (>= (length string) (length prefix))
       (string= prefix string :end2 (length prefix))))

(defun check-replies (screen bodies expected)
  "Check the replies to BODIES against EXPECTED, a trailing * standing for any text."
  (let ((replies (apply #'graphics-replies screen bodies)))
    (expect (= (length expected) (length replies)))
    (loop for pattern in expected
          for reply in replies
          for prefix-p = (char= #\* (char pattern (1- (length pattern))))
          do (expect (if prefix-p
                         (prefixed-p (string-right-trim "*" pattern) reply)
                         (string= pattern reply))))))

(defun stored-ids (screen)
  (mapcar #'nerimux/terminal/types:graphics-image-id
          (nerimux/terminal/types:graphics-store-images
           (nerimux/terminal/types:screen-graphics screen))))

(describe "terminal-suite/control-strings"
  (it "prints nothing of an APC, SOS or PM string and goes on after it"
    (dolist (introducer '("_" "X" "^"))
      (with-screen (s 20 3)
        (feed s (format nil "a~Ahidden [1m text~Ab" (esc introducer) (esc "\\")))
        (expect (string= "ab  " (row-string s 0 :end 4)))
        (check-cursor s 2 0)
        (expect (null (replies s))))))

  (it "keeps a control string open across an ESC that does not end it"
    (with-screen (s 20 3)
      (feed s (format nil "~Aa~Ab~A~Cc~Ad" (esc "_") (esc "[31m") (esc "") #\Escape (esc "\\")))
      (expect (string= "d " (row-string s 0 :end 2)))))

  (it "ignores an APC string that is not a graphics command"
    (with-screen (s 20 3)
      (check-replies s '("" "Xa=q,i=1,s=1,v=1,f=24;/wAA" "tmux") '())
      (expect (row-blank-p s 0))))

  (it "survives a string far longer than the payload cap"
    (with-screen (s 20 3)
      (feed s (format nil "~A~A~Aok" (esc "_Ga=t,i=1,f=24,s=1,v=1;")
                      (repeated "/wAA" 300000) (esc "\\")))
      (expect (string= "ok " (row-string s 0 :end 3)))
      (expect (prefixed-p (esc "_Gi=1;EINVAL:") (first (replies s)))))))

(describe "terminal-suite/kitty-graphics-ttest"
  (it "query-rgb-replies"
    (with-screen (s 80 24)
      (check-replies s '("Ga=d,d=I,i=41001,q=2" "Ga=q,t=d,f=24,s=1,v=1,i=41001,q=0;/wAA")
                     '("Gi=41001;OK"))))

  (it "conflicting-identifiers-error-prefix"
    (with-screen (s 80 24)
      (check-replies s '("Ga=d,d=I,i=41002,q=2"
                         "Ga=t,t=d,f=24,s=1,v=1,i=41002,q=0,I=42002;/wAA")
                     '("Gi=41002,I=42002;EINVAL:*"))
      (expect (null (stored-ids s)))))

  (it "query-does-not-store"
    (with-screen (s 80 24)
      (check-replies s '("Ga=d,d=I,i=41003,q=2" "Ga=q,t=d,f=24,s=1,v=1,i=41003,q=0;/wAA"
                         "Ga=p,i=41003,p=43003,q=0")
                     '("Gi=41003;OK" "Gi=41003,p=43003;ENOENT:*"))))

  (it "transmission-acknowledged"
    (with-screen (s 80 24)
      (check-replies s '("Ga=d,d=I,i=41004,q=2"
                         "Ga=t,t=d,f=24,s=2,v=2,i=41004,q=0;/wAA/wAA/wAA/wAA")
                     '("Gi=41004;OK"))))

  (it "placement-acknowledged"
    (with-screen (s 80 24)
      (check-replies s '("Ga=d,d=I,i=41005,q=2"
                         "Ga=t,t=d,f=24,s=2,v=2,i=41005,q=0;/wAA/wAA/wAA/wAA"
                         "Ga=p,i=41005,p=43005,q=0")
                     '("Gi=41005;OK" "Gi=41005,p=43005;OK"))))

  (it "missing-image-enoent"
    (with-screen (s 80 24)
      (check-replies s '("Ga=d,d=I,i=41006,q=2" "Ga=p,i=41006,p=43006,q=0")
                     '("Gi=41006,p=43006;ENOENT:*"))))

  (it "delete-frees-image"
    (with-screen (s 80 24)
      (check-replies s '("Ga=d,d=I,i=41007,q=2"
                         "Ga=t,t=d,f=24,s=2,v=2,i=41007,q=0;/wAA/wAA/wAA/wAA"
                         "Ga=d,d=I,i=41007,q=2" "Ga=p,i=41007,p=43007,q=0")
                     '("Gi=41007;OK" "Gi=41007,p=43007;ENOENT:*"))))

  (it "opaque-rgb-placement"
    (let ((s (lispterm.engine:make-screen :columns 80 :rows 24)))
      (flet ((blank-strip ()
               (format nil "~A~A~A~A" (csi "18;1" "H") (csi "0" "m")
                       (repeated " " 66) (csi "20;1" "H"))))
        (feed s (format nil "~{~A~}~A~A~A"
                        (mapcar #'apc '("Ga=d,d=I,i=41200,q=2" "Ga=d,d=I,i=41201,q=2"
                                        "Ga=d,d=I,i=41202,q=2"))
                        (csi "2" "J") (csi "?25" "l") (blank-strip)))
        (feed s (csi "12;10" "H"))
        (feed s (apc (format nil "Ga=T,t=d,f=24,s=16,v=16,i=41200,q=2,p=43200,C=1;~A"
                             (repeated "/wAA" 256))))
        (check-cursor s 9 11)
        (loop for (column image placement pixel) in '((20 41201 43201 "AP8A")
                                                      (30 41202 43202 "AAD/"))
              do (feed s (apc (format nil "Ga=t,t=d,f=24,s=16,v=16,i=~D,q=2;~A" image
                                      (repeated pixel 256))))
                 (feed s (csi (format nil "12;~D" column) "H"))
                 (feed s (apc (format nil "Ga=p,i=~D,p=~D,C=1,q=2" image placement)))
                 (check-cursor s (1- column) 11))
        (feed s (blank-strip))
        (check-cursor s 0 19))
      (expect (null (replies s)))
      (dotimes (row 24)
        (expect (row-blank-p s row))
        (dotimes (column 80)
          (multiple-value-bind (pixels width height x y below-text-p)
              (lispterm.engine:cell-image (lispterm.engine:cell-at s row column))
            (let ((colour (and (= row 11)
                               (case column
                                 ((9 10) '(255 0 0 255))
                                 ((19 20) '(0 255 0 255))
                                 ((29 30) '(0 0 255 255))))))
              (cond ((null colour) (expect (null pixels)))
                    (t (expect (equal '(16 16 0 nil) (list width height y below-text-p)))
                       (expect (= x (if (oddp column) 0 8)))
                       (expect (= (* 4 16 16) (length pixels)))
                       (expect (loop for index from 0 below (length pixels) by 4
                                     always (equal colour
                                                   (coerce (subseq pixels index (+ index 4))
                                                           'list)))))))))))))

(describe "terminal-suite/kitty-graphics-commands"
  (it "assembles an image from chunks and answers once, at the end"
    (with-screen (s 80 24)
      (check-replies s '("Ga=t,f=24,s=2,v=2,i=5,m=1;/wAA" "Gm=1;/wAA/wAA") '())
      (check-replies s '("Gm=0;AP8A") '("Gi=5;OK"))
      (expect (equalp #(0 255 0 255)
                      (subseq (nerimux/terminal/types:graphics-image-pixels
                               (first (nerimux/terminal/types:graphics-store-images
                                       (nerimux/terminal/types:screen-graphics s))))
                              12)))))

  (it "lets a later chunk ask for silence"
    (with-screen (s 80 24)
      (check-replies s '("Ga=t,f=24,s=2,v=1,i=5,m=1;/wAA" "Gm=0,q=1;/wAA") '())
      (expect (equal '(5) (stored-ids s)))))

  (it "reports what is wrong with a chunked image once, at its end"
    (with-screen (s 80 24)
      (check-replies s '("Ga=t,f=100,i=5,m=1;AAAA" "Gm=1;AAAA" "Gm=0;AAAA") '("Gi=5;EBADPNG:*"))
      (check-replies s '("Ga=t,f=24,s=2,v=2,i=5,m=1;/wAA" "Gm=0;/wAA") '("Gi=5;EINVAL:*"))
      (check-replies s '("Ga=t,f=24,s=2,v=1,i=5,m=1;/w!A" "Gm=0;/wAA") '("Gi=5;EINVAL:*"))
      (expect (null (stored-ids s)))))

  (it "abandons an unfinished image when another command arrives"
    (dolist (interruption '("Ga=d" "Ga=t,f=24,s=1,v=1;/wAA"))
      (with-screen (s 80 24)
        (check-replies s (list "Ga=t,f=24,s=2,v=1,i=5,m=1;/wAA" interruption "Gm=0;/wAA") '())
        (expect (null (stored-ids s))))))

  (it "checks the format, the size and the encoding of the data"
    (with-screen (s 80 24)
      (check-replies s '("Ga=q,i=1,s=1,v=1;/wAA/w==" "Ga=q,i=1,s=1,v=1;/wAA/w"
                         "Ga=q,i=1,s=1,v=1,f=32;/wAA/w==")
                     '("Gi=1;OK" "Gi=1;OK" "Gi=1;OK"))
      (dolist (body '("Ga=q,i=1,f=24,s=2,v=1;/wAA" "Ga=q,i=1,f=24,s=1,v=1;/wAA/wAA"
                      "Ga=q,i=1,f=24,s=1,v=1" "Ga=q,i=1,f=24;/wAA" "Ga=q,i=1,f=24,s=1,v=1;/wA*"
                      "Ga=q,i=1,f=24,s=1,v=1;/wAAA" "Ga=q,i=1,f=24,s=10001,v=1;/wAA"
                      "Ga=q,i=1,f=8,s=1,v=1;AA=="
                      "Ga=q,i=1,f=24,s=1,v=1,o=z;/wAA" "Ga=q,i=1,f=24,s=1,v=1,o=y;/wAA"
                      "Ga=q,i=1,f=24,s=1,v=1,t=s;/wAA"
                      "Ga=q,i=1,f=24,s=1,v=1,t=z;/wAA"))
        (check-replies s (list body) '("Gi=1;EINVAL:*")))
      (check-replies s '("Ga=q,i=1,f=100;iVBO") '("Gi=1;EBADPNG:*"))))

  (it "answers an error to what is not supported"
    (with-screen (s 80 24)
      (check-replies s '("Ga=t,f=24,s=1,v=1,i=1,q=1;/wAA" "Ga=p,i=1,U=1" "Ga=p,i=1,P=2,Q=3"
                         "Ga=T,f=24,s=1,v=1,i=2,U=1;/wAA" "Ga=f,i=1,s=1,v=1,f=24;/wAA"
                         "Ga=a,i=1,s=3" "Ga=c,i=1,r=1,c=2" "Ga=d,d=f,i=1" "Ga=f,i=1,q=2")
                     '("Gi=1;EINVAL:*" "Gi=1;EINVAL:*" "Gi=2;EINVAL:*" "Gi=1;EINVAL:*"
                       "Gi=1;EINVAL:*" "Gi=1;EINVAL:*" "Gi=1;EINVAL:*"))
      (expect (equal '(1) (stored-ids s)))))

  (it "ignores malformed commands and keys it does not know"
    (with-screen (s 80 24)
      (check-replies s '("Ga=q,i=1,s" "Ga=q,i=x" "Ga=q,i=4294967296" "Gaa=q,i=1" "Ga=,i=1") '())
      (check-replies s '("Ga=q,i=4294967295,f=24,s=1,v=1,k=what,;/wAA") '("Gi=4294967295;OK"))))

  (it "answers nothing to a command without an id or a number"
    (with-screen (s 80 24)
      (check-replies s '("Ga=q,f=24,s=1,v=1;/wAA" "Gf=24,s=1,v=1;/wAA" "Ga=T,f=24,s=1,v=1;/wAA"
                         "Ga=p" "Ga=q,f=24,s=9,v=9;/wAA")
                     '())))

  (it "suppresses OK with q=1 and every answer with q=2"
    (with-screen (s 80 24)
      (check-replies s '("Ga=q,i=1,f=24,s=1,v=1,q=1;/wAA" "Ga=p,i=1,q=1") '("Gi=1;ENOENT:*"))
      (check-replies s '("Ga=q,i=1,f=24,s=1,v=1,q=2;/wAA" "Ga=p,i=1,q=2"
                         "Ga=t,i=1,I=2,f=24,s=1,v=1,q=2;/wAA")
                     '())))

  (it "allocates an id for an image number and reports both"
    (with-screen (s 80 24)
      (check-replies s '("Ga=t,I=13,f=24,s=1,v=1;/wAA" "Ga=t,I=13,f=24,s=1,v=1;/wAA"
                         "Ga=p,I=13,p=4" "Ga=p,I=14" "Ga=d,d=N,I=13" "Ga=p,I=13"
                         "Ga=q,I=9,f=24,s=1,v=1;/wAA")
                     '("Gi=1073741824,I=13;OK" "Gi=1073741825,I=13;OK"
                       "Gi=1073741825,I=13,p=4;OK" "GI=14;ENOENT:*" "Gi=1073741824,I=13;OK"
                       "GI=9;OK"))))

  (it "sends its replies with C1 controls in 8-bit transmission"
    (let ((s (profile-screen :default :c1-transmission :8bit)))
      (feed s (apc "Ga=q,i=1,f=24,s=1,v=1;/wAA"))
      (expect (equal (list (format nil "~CGi=1;OK~C" (code-char #x9F) (code-char #x9C)))
                     (replies s)))))

  (it "consumes graphics commands silently where the profile has no graphics"
    (dolist (profile '(:xterm :vt100 :vt102 :vt220 :vt320 :vt420 :vt520 :vt525))
      (let ((s (profile-screen profile)))
        (check-replies s '("Ga=q,i=1,f=24,s=1,v=1;/wAA" "Ga=T,i=1,f=24,s=1,v=1;/wAA") '())
        (expect (row-blank-p s 0))
        (expect (null (stored-ids s))))))

  (it "forgets everything on a hard reset"
    (with-screen (s 80 24)
      (check-replies s '("Ga=t,i=1,f=24,s=1,v=1,q=2;/wAA" "Ga=t,i=2,f=24,s=2,v=1,m=1;/wAA") '())
      (feed s (esc "c"))
      (check-replies s '("Gm=0;/wAA" "Ga=p,i=1") '("Gi=1;ENOENT:*"))
      (expect (null (stored-ids s))))))

(defmacro with-graphics-file ((path name) &body body)
  "Run BODY with PATH bound to a file under a fresh temporary directory, holding one
   red RGB pixel after two other octets."
  (let ((directory (gensym "DIRECTORY")))
    `(let* ((,directory (sb-posix:mkdtemp "/tmp/common-term-XXXXXX"))
            (,path (format nil "~A/~A" ,directory ,name)))
       (unwind-protect
            (progn
              (with-open-file (out ,path :direction :output :element-type '(unsigned-byte 8))
                (write-sequence #(1 2 255 0 0) out))
              ,@body)
         (ignore-errors (sb-posix:unlink ,path))
         (sb-posix:rmdir ,directory)))))

(defun file-command (keys path)
  (format nil "Ga=t,f=24,s=1,v=1,~A;~A" keys
          (nerimux/terminal/parser::%base64-encode (octets path))))

(describe "terminal-suite/kitty-graphics-files"
  (it "refuses to read files unless the profile allows it"
    (with-graphics-file (path "tty-graphics-protocol")
      (with-screen (s 80 24)
        (dolist (medium '("f" "t" "s"))
          (check-replies s (list (file-command (format nil "i=1,O=2,t=~A" medium) path))
                         '("Gi=1;EINVAL:*")))
        (expect (probe-file path))
        (expect (null (stored-ids s))))))

  (it "reads part of a regular file when allowed"
    (with-graphics-file (path "picture")
      (let ((s (profile-screen :default :allow-graphics-file-transmission t)))
        (check-replies s (list (file-command "i=1,t=f,O=2,S=3" path)) '("Gi=1;OK"))
        (expect (equalp #(255 0 0 255)
                        (nerimux/terminal/types:graphics-image-pixels
                         (first (nerimux/terminal/types:graphics-store-images
                                 (nerimux/terminal/types:screen-graphics s))))))
        (expect (probe-file path)))))

  (it "deletes a temporary file only when its name marks it"
    (let ((s (profile-screen :default :allow-graphics-file-transmission t)))
      (with-graphics-file (path "a-tty-graphics-protocol-file")
        (check-replies s (list (file-command "i=1,t=t,O=2" path)) '("Gi=1;OK"))
        (expect (null (probe-file path))))
      (with-graphics-file (path "precious")
        (check-replies s (list (file-command "i=1,t=t,O=2" path)) '("Gi=1;OK"))
        (expect (probe-file path)))))

  (it "answers every failure to read a file alike"
    (let ((s (profile-screen :default :allow-graphics-file-transmission t)))
      (with-graphics-file (path "picture")
        (expect (= 1 (length (remove-duplicates
                              (append (graphics-replies s (file-command "i=1,t=f,O=3" path))
                                      (loop for name in (list "/nonexistent/file" "/tmp"
                                                              "/dev/zero" "/proc/self/status"
                                                              "relative" "")
                                            append (graphics-replies
                                                    s (file-command "i=1,t=f" name))))
                              :test #'string=)))))
      (expect (null (stored-ids s))))))
