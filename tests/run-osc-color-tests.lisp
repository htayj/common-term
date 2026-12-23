(load (merge-pathnames "../scripts/bootstrap.lisp" *load-truename*))
(asdf:load-system "lispterm")
(in-package #:cl-user)

(defun osc-color-cases (display &key palette (foreground #xaaaaaa) (background 0)
                                     (red #xaa0000))
  (let* ((screen (if palette
                     (nerimux/terminal/types::%make-screen-with-colors 8 2 :palette palette
                                                 :foreground foreground :background background)
                     (lispterm.engine:make-screen :rows 2 :columns 8)))
         (session (lispterm::make-session nil 2 8))
         (width (getf (ltd:display-metrics display) :cell-width)))
    (setf (lispterm::session-screen session) screen
          (lispterm::session-last-title session) "")
    (labels ((feed (text) (lispterm.engine:feed screen (babel:string-to-octets text)))
             (osc (body &optional bel)
               (feed (if bel (format nil "~C]~A~C" #\Esc body (code-char 7))
                         (format nil "~C]~A~C\\" #\Esc body #\Esc))))
             (replies (&rest expected)
               (assert (equal (mapcar (lambda (reply)
                                        (destructuring-bind (payload &optional bel)
                                            (if (listp reply) reply (list reply))
                                          (format nil "~C]~A~:[~C\\~;~C~]" #\Esc payload bel
                                                  (if bel (code-char 7) #\Esc))))
                                      expected)
                              (reverse (nerimux/terminal:screen-response-queue screen))))
               (setf (nerimux/terminal:screen-response-queue screen) nil))
             (pixels (&rest expected)
               (lispterm::render-session session display)
               (let ((fb (ltd:display-framebuffer display)))
                 (loop for rgb in expected for i from 0
                       do (assert (= (logior #xff000000 rgb) (aref fb (* i width))))))))
      ;; Paint with default background, default foreground via inverse, indexed
      ;; background and foreground via inverse, and a same-RGB truecolor cell.
      (feed (format nil "~C[?25l ~C[7m ~C[0;41m ~C[0;7;31m ~C[0;48;2;170;0;0m ~C[0;48;5;232m "
                    #\Esc #\Esc #\Esc #\Esc #\Esc #\Esc))
      (pixels background foreground red red #xaa0000 #x080808)
      (osc "4;1;?;232;?;256;?")
      (osc "10;?" t)
      (osc "11;?")
      (if palette
          (replies "4;1;rgb:1212/3434/5656" "4;232;rgb:0808/0808/0808"
                   '("10;rgb:2222/3333/4444" t) "11;rgb:1111/2222/3333")
          (replies "4;1;rgb:aaaa/0000/0000" "4;232;rgb:0808/0808/0808"
                   '("10;rgb:aaaa/aaaa/aaaa" t) "11;rgb:0000/0000/0000"))
      (osc "4;1;#-00001;1;rgb:-1/0/0")
      (osc "10;#-00001")
      (assert (not (lispterm.engine:dirty-p screen)))
      (osc "4;1;#000000;1;?;232;rgb:1/2/3;232;?")
      (osc "10;#f80")
      (osc "11;rgb:ffff/8080/1111")
      (osc "10;?")
      (osc "11;?")
      (replies "4;1;rgb:0000/0000/0000" "4;232;rgb:1111/2222/3333"
               "10;rgb:ffff/8888/0000" "11;rgb:ffff/8080/1111")
      (assert (lispterm.engine:dirty-p screen))
      (pixels #xff8011 #xff8800 0 0 #xaa0000 #x112233)
      (osc "104;1" t)
      (pixels #xff8011 #xff8800 red red #xaa0000 #x112233)
      (osc "4;1;#fff")
      (osc "104")
      (osc "110")
      (osc "111")
      (pixels background foreground red red #xaa0000 #x080808)
      (osc "4;1;?;232;?")
      (osc "10;?")
      (osc "11;?")
      (if palette
          (replies "4;1;rgb:1212/3434/5656" "4;232;rgb:0808/0808/0808"
                   "10;rgb:2222/3333/4444" "11;rgb:1111/2222/3333")
          (replies "4;1;rgb:aaaa/0000/0000" "4;232;rgb:0808/0808/0808"
                   "10;rgb:aaaa/aaaa/aaaa" "11;rgb:0000/0000/0000")))))

(let* ((mode (or (uiop:getenv "COMTERM_OSC_TEST_BACKEND") "offline"))
       (backend (cond ((string= mode "x11") :x11)
                      ((string= mode "wayland") :wayland)
                      ((string= mode "offline") nil)
                      (t (error "Unknown color test backend ~S" mode))))
       (renderer (cond ((equal (uiop:getenv "COMTERM_OSC_TEST_RENDERER") "gpu") :gpu)
                       (t :cpu))))
  ;; The caller must supply an owned display server explicitly for a native run.
  (loop for themed in '(nil t)
        for display = (if backend
                          (ltd:open-display :backend backend :renderer renderer
                           :display-name (or (uiop:getenv "COMTERM_OSC_TEST_DISPLAY")
                                             (error "Supply a private display name"))
                           :columns 8 :rows 2)
                          (let* ((font (ltd::load-font nil 16))
                                 (d (ltd::make-display :font font :owner sb-thread:*current-thread*)))
                            (ltd::resize-display d (* 8 (ltd::font-width font))
                                                   (* 2 (ltd::font-height font)))
                            d))
        do (unwind-protect
               (if themed
                   (osc-color-cases display :palette (let ((theme (copy-seq lispterm.engine::*stock-palette*)))
                                               (setf (aref theme 1) #x123456) theme) :red #x123456
                                    :foreground #x223344 :background #x112233)
                   (osc-color-cases display))
             (when backend (ltd:close-display display))))
  (format t "OSC COLOR PASS: ~A ~A~%" mode renderer))
