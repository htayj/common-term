;;;; Colours a user configures, one by one or as a named theme.
(in-package #:lispterm)

(defparameter *color-options*
  '(:foreground :background :cursor-color :selection-foreground :selection-background :palette)
  "The options of CONFIGURE, and of a theme, that are colours.")

(defun parse-color (color)
  "The 0xRRGGBB value of COLOR: that number, or text as \"#rrggbb\" or \"rgb:rr/gg/bb\"."
  (cond ((typep color '(unsigned-byte 24)) color)
        ((and (stringp color) (lispterm.engine:parse-color color)))
        (t (error "~S is not a colour; write it as \"#rrggbb\"" color))))

(defun color-text (color) (format nil "#~(~6,'0X~)" color))

(defun parse-color-option (name value)
  "VALUE as the colour option NAME keeps it. NIL leaves the colour to the theme."
  (flet ((color-or-nil (color) (and color (parse-color color))))
    (cond ((not (eq name :palette)) (color-or-nil value))
          ((and (typep value 'sequence) (not (stringp value)) (<= (length value) 256))
           (map 'list #'color-or-nil value))
          (t (error "A palette is a list of at most 256 colours, not ~S" value)))))

(defun parse-colors (colors)
  (loop for (name value) on colors by #'cddr
        unless (member name *color-options*)
          do (error "~S is not a colour option; they are ~{~S~^, ~}" name *color-options*)
        append (list name (parse-color-option name value))))

(defun theme-key (name) (string-downcase name))

(defun make-theme (name &rest colors) (cons (theme-key name) (parse-colors colors)))

(defparameter *built-in-themes*
  (let ((solarized '("#073642" "#dc322f" "#859900" "#b58900" "#268bd2" "#d33682" "#2aa198" "#eee8d5"
                     "#002b36" "#cb4b16" "#586e75" "#657b83" "#839496" "#6c71c4" "#93a1a1" "#fdf6e3")))
    (list
     (make-theme :default)
     (make-theme :solarized-dark :palette solarized
                 :foreground "#839496" :background "#002b36" :cursor-color "#93a1a1"
                 :selection-foreground "#93a1a1" :selection-background "#073642")
     (make-theme :solarized-light :palette solarized
                 :foreground "#657b83" :background "#fdf6e3" :cursor-color "#586e75"
                 :selection-foreground "#586e75" :selection-background "#eee8d5")
     (make-theme :gruvbox-dark
                 :foreground "#ebdbb2" :background "#282828" :cursor-color "#ebdbb2"
                 :selection-foreground "#ebdbb2" :selection-background "#504945"
                 :palette '("#282828" "#cc241d" "#98971a" "#d79921" "#458588" "#b16286" "#689d6a" "#a89984"
                            "#928374" "#fb4934" "#b8bb26" "#fabd2f" "#83a598" "#d3869b" "#8ec07c" "#ebdbb2"))
     (make-theme :gruvbox-light
                 :foreground "#3c3836" :background "#fbf1c7" :cursor-color "#3c3836"
                 :selection-foreground "#3c3836" :selection-background "#d5c4a1"
                 :palette '("#fbf1c7" "#cc241d" "#98971a" "#d79921" "#458588" "#b16286" "#689d6a" "#7c6f64"
                            "#928374" "#9d0006" "#79740e" "#b57614" "#076678" "#8f3f71" "#427b58" "#3c3836"))
     (make-theme :dracula
                 :foreground "#f8f8f2" :background "#282a36" :cursor-color "#f8f8f2"
                 :selection-foreground "#f8f8f2" :selection-background "#44475a"
                 :palette '("#21222c" "#ff5555" "#50fa7b" "#f1fa8c" "#bd93f9" "#ff79c6" "#8be9fd" "#f8f8f2"
                            "#6272a4" "#ff6e6e" "#69ff94" "#ffffa5" "#d6acff" "#ff92df" "#a4ffff" "#ffffff"))
     (make-theme :nord
                 :foreground "#d8dee9" :background "#2e3440" :cursor-color "#d8dee9"
                 :selection-foreground "#d8dee9" :selection-background "#4c566a"
                 :palette '("#3b4252" "#bf616a" "#a3be8c" "#ebcb8b" "#81a1c1" "#b48ead" "#88c0d0" "#e5e9f0"
                            "#4c566a" "#bf616a" "#a3be8c" "#ebcb8b" "#81a1c1" "#b48ead" "#8fbcbb" "#eceff4")))))

(defvar *user-themes* '() "The themes of the init files, the latest first.")

(defun add-theme (name &rest colors)
  (push (apply #'make-theme name colors) *user-themes*)
  name)

(defmacro define-theme (name &rest colors)
  "Name a theme for the :THEME option of CONFIGURE. COLORS are any of its options
:FOREGROUND, :BACKGROUND, :CURSOR-COLOR, :SELECTION-FOREGROUND, :SELECTION-BACKGROUND
and :PALETTE. A theme with the name of a built-in one hides it."
  `(add-theme ',name ,@colors))

(defun theme-names ()
  (sort (remove-duplicates (mapcar #'car (append *user-themes* *built-in-themes*))
                           :test #'string=)
        #'string<))

(defun theme-colors (name)
  "The colours of the theme NAME. One that does not exist is reported and has none."
  (let ((theme (assoc (theme-key name) (append *user-themes* *built-in-themes*) :test #'string=)))
    (unless theme
      (format *error-output* "common-term: no theme is named ~(~A~); there are ~{~A~^, ~}~%"
              name (theme-names)))
    (cdr theme)))

(defun merge-palettes (over under)
  (loop for index below (max (length over) (length under))
        collect (or (nth index over) (nth index under))))

(defun configured-colors (configuration)
  "The colours CONFIGURATION asks for, those it names itself over those of its theme."
  (let* ((name (getf configuration :theme)) (theme (and name (theme-colors name))))
    (loop for option in *color-options*
          for own = (getf configuration option)
          for color = (if (eq option :palette)
                          (merge-palettes own (getf theme option))
                          (or own (getf theme option)))
          when color append (list option color))))
