;;;; The renderer is an ordinary function, called afresh each frame.
(in-package #:lispterm)

(defun screen-cell-image (cell)
  (multiple-value-bind (pixels width height x y below-text) (lispterm.engine:cell-image cell)
    (when pixels
      (ltd:make-cell-image :pixels pixels :width width :height height :x x :y y
                           :below-text below-text))))

(defun shown-line (screen offset row)
  "The line in ROW of a view scrolled back by OFFSET, or NIL for the live row."
  (when (plusp offset)
    (lispterm.engine:text-line screen (+ (- (lispterm.engine:top-line screen) offset) row))))

(defstruct row-cache
  "The cells shown for the rows of SCREEN when it was last drawn, to be shown again for
the rows that have the same cells. STAMP is the screen's LOOK-STAMP then."
  screen stamp (columns 0) (rows (vector)) colors)

(defstruct cached-row
  "SHOWN are the cells drawn for a row that had the cells CELLS, in the vector SOURCE,
and the line size LINE-SIZE."
  source cells line-size shown)

(defvar *row-cache* nil
  "The ROW-CACHE that SCREEN-GRID may take rows from and keeps rows in, or NIL. The cells
of a grid made with it are shared with later grids and are not to be changed.")

(defun row-cache-for (cache screen columns)
  "CACHE, emptied unless what it holds was drawn for SCREEN as it looks now."
  (unless (and (eq screen (row-cache-screen cache))
               (eql (lispterm.engine:look-stamp screen) (row-cache-stamp cache))
               (= columns (row-cache-columns cache)))
    (setf (row-cache-screen cache) screen
          (row-cache-stamp cache) (lispterm.engine:look-stamp screen)
          (row-cache-columns cache) columns
          (row-cache-rows cache) (vector)))
  cache)

(defun cached-row-for (cache row source line-size)
  "The row kept in CACHE for the cells that SOURCE, the vector of ROW, has now. A row
that scrolling moved keeps its vector, so it is looked for by that."
  (declare (type simple-vector source))
  (let* ((rows (row-cache-rows cache))
         (entry (or (let ((entry (and (< row (length rows)) (svref rows row))))
                      (and entry (eq source (cached-row-source entry)) entry))
                    (find source rows :key (lambda (entry) (and entry (cached-row-source entry)))
                                      :test #'eq))))
    (when (and entry (eq line-size (cached-row-line-size entry)))
      (let ((cells (cached-row-cells entry)))
        (declare (type simple-vector cells))
        (and (= (length cells) (length source))
             (loop for index of-type fixnum below (length cells)
                   always (eq (svref cells index) (svref source index)))
             entry)))))

(defun screen-grid (screen &optional (offset 0) highlight-start highlight-end highlight-block-p)
  "The cells a view scrolled back by OFFSET shows, with the highlighted text inverted."
  (let* ((grid (make-array (list (lispterm.engine:rows screen)
                                 (lispterm.engine:columns screen))))
         (top (if highlight-start (- (lispterm.engine:top-line screen) offset) 0))
         (block-orders (and highlight-block-p (block-orders screen offset)))
         (cache (and *row-cache* (zerop offset) (null highlight-start)
                     (row-cache-for *row-cache* screen (array-dimension grid 1))))
         (kept (and cache (make-array (array-dimension grid 0) :initial-element nil))))
    (dotimes (row (array-dimension grid 0))
      (let* ((line (shown-line screen offset row))
             (line-size (if line (lispterm.engine:text-line-size line)
                            (lispterm.engine:line-size screen row)))
             (source (and cache (lispterm.engine:row-cells screen row)))
             (entry (and source (cached-row-for cache row source line-size))))
       (if entry
        (let ((shown (cached-row-shown entry)))
          (declare (type simple-vector shown))
          (dotimes (column (array-dimension grid 1))
            (setf (aref grid row column) (svref shown column)))
          (setf (svref kept row) entry))
        (multiple-value-bind (from to)
            (selected-columns screen (+ top row) highlight-start highlight-end
                              highlight-block-p)
          (dotimes (column (array-dimension grid 1))
            (let* ((cell (if line (lispterm.engine:text-line-cell line column)
                             (lispterm.engine:cell-at screen row column)))
                   (highlighted (and (< from to)
                                     (in-columns-p (and block-orders (aref block-orders row))
                                                   column from to)))
                   ;; Sized text has its lines once: over its first row, under its
                   ;; last, and the one through it drawn with the text.
                   (block (lispterm.engine:cell-text-block cell))
                   (first-row-p (or (null block) (zerop (ninth block))))
                   (last-row-p (or (null block) (= (ninth block) (1- (second block))))))
              (setf (aref grid row column)
                    (ltd:make-cell :char (if block #\Space (lispterm.engine:cell-character cell))
                      :combining (unless block (lispterm.engine:cell-combining cell))
                      :glyph (lispterm.engine:cell-glyph cell)
                      ;; A picture would hide the inversion, so highlighted cells show none.
                      :image (unless highlighted (screen-cell-image cell))
                      :width (if block 1 (lispterm.engine:cell-width cell))
                      :block (when block
                               (append block
                                       (list (and (lispterm.engine:cell-strikethrough-p cell) t))))
                      :fg (lispterm.engine:cell-foreground cell screen)
                      :bg (lispterm.engine:cell-background cell screen)
                      :fg-default-p (lispterm.engine:cell-default-foreground-p cell)
                      :bg-default-p (lispterm.engine:cell-default-background-p cell)
                      :bold (lispterm.engine:cell-bold-p cell)
                      :inverse (not (eq highlighted
                                        (and (lispterm.engine:cell-inverse-p cell) t)))
                      :underline (and last-row-p (lispterm.engine:cell-underline-style cell))
                      :underline-color (lispterm.engine:cell-underline-color cell screen)
                      :italic (lispterm.engine:cell-italic-p cell)
                      :faint (lispterm.engine:cell-faint-p cell)
                      :strike (and (null block) (lispterm.engine:cell-strikethrough-p cell))
                      :overline (and first-row-p (lispterm.engine:cell-overline-p cell))
                      :conceal (lispterm.engine:cell-concealed-p cell)
                      :blink (lispterm.engine:cell-blink-p cell)
                      :line-size line-size))))
          (when source
            (let ((shown (make-array (array-dimension grid 1))))
              (dotimes (column (length shown))
                (setf (svref shown column) (aref grid row column)))
              (setf (svref kept row)
                    (make-cached-row :source source :cells (copy-seq source)
                                     :line-size line-size :shown shown))))))))
    (when cache (setf (row-cache-rows cache) kept))
    grid))

(defun cell-blinks-p (cell)
  "Whether CELL has something for a blink to hide: a character or a line through it."
  (and (lispterm.engine:cell-blink-p cell)
       (plusp (lispterm.engine:cell-width cell))
       (not (lispterm.engine:cell-concealed-p cell))
       (or (lispterm.engine:cell-underline-style cell)
           (lispterm.engine:cell-strikethrough-p cell)
           (lispterm.engine:cell-overline-p cell)
           (not (eql #\Space (lispterm.engine:cell-character cell))))))

(defun screen-visible-blink-p (screen)
  "Only addressable glyphs or underlines require a blink timer."
  (loop for row below (lispterm.engine:rows screen)
        thereis (loop for col below (lispterm.engine:logical-columns screen row)
                      for cell = (lispterm.engine:cell-at screen row col)
                      thereis (cell-blinks-p cell))))

(defun line-blink-p (screen line)
  (loop for column to (lispterm.engine:text-line-last-column screen line)
        for cell = (lispterm.engine:text-line-cell line column)
        thereis (cell-blinks-p cell)))

(defun view-blink-p (screen offset)
  (if (plusp offset)
      (loop for row below (lispterm.engine:rows screen)
            thereis (line-blink-p screen (shown-line screen offset row)))
      (screen-visible-blink-p screen)))

(defstruct frame grid cursor reverse-screen blink appearance scrollbar)

(defun screen-cursor-state (screen &optional (offset 0))
  "Where and how to draw the cursor. Scrolling back by OFFSET moves it down, and off
the window in the end."
  (let ((row (+ offset (lispterm.engine:cursor-row screen))))
    (list row
          (shown-cursor-column screen)
          (and (< row (lispterm.engine:rows screen))
               (nerimux/terminal:screen-cursor-visible screen))
          (lispterm.engine:cursor-shape screen))))

(defun underline-link (grid view screen)
  "Underline the cells of GRID that show the link a click would open."
  (loop with first = (view-first-line view screen)
        for (number from to) in (nth-value 1 (view-link view screen))
        for row = (- number first)
        when (< -1 row (array-dimension grid 0))
          do (loop for column from from below (min to (array-dimension grid 1))
                   do (setf (ltd:cell-underline (aref grid row column)) t)))
  grid)

(defun color-highlight (session grid)
  "Give the highlighted cells of GRID the selection's colours, where it has any."
  (let* ((screen (session-screen session)) (view (session-view session))
         (colors (session-colors session))
         (foreground (getf colors :selection-foreground))
         (background (getf colors :selection-background))
         (reverse-p (and (lispterm.engine:reverse-screen-p screen) t)))
    (when (or foreground background)
      (multiple-value-bind (start end block-p) (view-highlight view screen)
        (when start
          (dotimes (row (array-dimension grid 0))
            (multiple-value-bind (from to)
                (selected-columns screen
                                  (+ row (- (lispterm.engine:top-line screen) (view-offset view screen)))
                                  start end block-p)
              (loop with order = (and (< from to)
                                      (block-order screen (+ row (view-first-line view screen))
                                                   block-p))
                    for column from (if order 0 (max 0 from))
                      below (if order (array-dimension grid 1) (min to (array-dimension grid 1)))
                    for cell = (aref grid row column)
                    for swapped-p = (eq reverse-p (and (ltd:cell-inverse cell) t))
                    for own-foreground = (if swapped-p (ltd:cell-bg cell) (ltd:cell-fg cell))
                    for own-background = (if swapped-p (ltd:cell-fg cell) (ltd:cell-bg cell))
                    when (in-columns-p order column from to)
                      do (setf (ltd:cell-fg cell) (or foreground own-foreground)
                               (ltd:cell-bg cell) (or background own-background)
                               (ltd:cell-inverse cell) reverse-p
                               (ltd:cell-fg-default-p cell) nil
                               (ltd:cell-bg-default-p cell) nil)))))))
    grid))

(defun session-row-cache-for-frame (session orders)
  "The cache of rows for a frame of SESSION, or NIL when the frame changes cells after
they are made: for a search, a link under the pointer or text that reads right to
left, whose ORDERS say so. A frame that is forced and new colours empty the cache."
  (let ((view (session-view session)) (screen (session-screen session))
        (cache (or (session-row-cache session)
                   (setf (session-row-cache session) (make-row-cache)))))
    (when (or (session-force-frame session)
              (not (eq (session-colors session) (row-cache-colors cache))))
      (setf (row-cache-rows cache) (vector)
            (row-cache-colors cache) (session-colors session)))
    (and (not (session-force-frame session))
         (not (view-search view))
         (notany #'identity orders)
         (null (nth-value 1 (view-link view screen)))
         cache)))

(defun view-grid (session)
  (let* ((view (session-view session)) (screen (session-screen session))
         (orders (lispterm.engine:line-orders screen (view-first-line view screen)
                                              (lispterm.engine:rows screen)))
         (*row-cache* (session-row-cache-for-frame session orders))
         (grid (color-highlight
                session
                (underline-link (multiple-value-call #'screen-grid screen (view-offset view screen)
                                  (view-highlight view screen))
                                view screen))))
    (reorder-grid (if (view-search view) (draw-search view screen grid) grid)
                  orders
                  (and (view-search view) (search-prompt-row view screen)))))

(defun view-cursor-state (session)
  (let ((view (session-view session)) (screen (session-screen session)))
    (if (view-search view)
        (search-cursor-state view screen)
        (screen-cursor-state screen (view-offset view screen)))))

(defun cursor-look (session cursor now)
  "Whether CURSOR is lit at NOW, and its colour. It stays lit while it moves."
  (let* ((screen (session-screen session))
         (interval (lispterm.engine:cursor-blink-interval screen)))
    (unless (equal cursor (session-last-cursor session))
      (setf (session-cursor-still-since session) now))
    (list (or (null interval)
              (evenp (floor (- now (session-cursor-still-since session)) interval)))
          (lispterm.engine:cursor-color screen))))

(defun margin-color (screen reverse-p)
  (if reverse-p
      (lispterm.engine:default-foreground screen)
      (lispterm.engine:default-background screen)))

(defun capture-frame (session)
  (let ((screen (session-screen session)) (view (session-view session)))
    (make-frame :grid (view-grid session) :cursor (view-cursor-state session)
                :reverse-screen (lispterm.engine:reverse-screen-p screen)
                :blink (view-blink-p screen (view-offset view screen))
                :appearance (view-appearance view screen)
                :scrollbar (and (view-scrollbar-p view) (view-scrollbar view screen)))))

(defparameter *synchronized-output-timeout* 1
  "Seconds a synchronized update may withhold frames before it is ended.")

(defun session-begin-hold (session screen)
  "Keep the frame a synchronized update is about to replace, if it is not drawn
yet. Call under SESSION-LOCK."
  (setf (session-hold-started session) nil)
  (setf (session-held-frame session)
        (when (or (lispterm.engine:dirty-p screen)
                  (not (equal (view-cursor-state session) (session-last-cursor session)))
                  (not (equal (view-appearance (session-view session) screen)
                              (session-last-appearance session))))
          (capture-frame session))))

(defun session-holding-p (session now)
  "Whether a synchronized update still withholds the live screen at NOW. End one
that has lasted too long, so that it cannot freeze the window."
  (let ((screen (session-screen session)))
    (cond ((not (lispterm.engine:synchronized-output-p screen)) nil)
          ((null (session-hold-started session)) (setf (session-hold-started session) now) t)
          ((< (- now (session-hold-started session)) *synchronized-output-timeout*) t)
          (t (lispterm.engine:end-synchronized-output screen) nil))))

(defparameter *flash-time* 1/10 "Seconds the visual bell inverts the window.")

(defun session-flashing-p (session now)
  "Whether the visual bell inverts the window at NOW. A flash starts when it is first
drawn, so that every one is seen."
  (when (shiftf (session-flash-wanted-p session) nil)
    (setf (session-flash-until session) (+ now *flash-time*)))
  (let ((until (session-flash-until session)))
    (and until (or (< now until) (setf (session-flash-until session) nil)))))

(defun window-name (text)
  "TEXT cut so that its UTF-8 form fits the 4096 octets of a Wayland message."
  (subseq text 0 (min 1000 (length text))))

(defun session-place-input-method (session display)
  "Have the input method show its windows at the cursor of the frame drawn last."
  (let ((frame (session-last-frame session)))
    (when frame
      (destructuring-bind (row column &rest look) (frame-cursor frame)
        (declare (ignore look))
        (let ((grid (frame-grid frame)))
          (when (and (< -1 row (array-dimension grid 0)) (< -1 column (array-dimension grid 1)))
            (when (and (plusp column) (zerop (ltd:cell-width (aref grid row column))))
              (decf column))
            (ltd:place-input-method display row column (aref grid row column))))))))

(defun render-session (session display &key
                       (now (/ (get-internal-real-time) internal-time-units-per-second)))
  "Coalesce damage into one frame per scheduler tick; NOW permits deterministic replay."
  (sb-thread:with-mutex ((session-lock session))
    (let* ((screen (session-screen session)) (view (session-view session))
           ;; A matching geometry reply may arrive after engine damage was
           ;; drawn, without a resize event. Submit its frame before closing.
           (request (ltd:display-geometry-request display))
           (geometry-ready (and request (ltd:geometry-current-p display request)
                                (eq :surface-ready (ltd::geometry-request-phase request))))
           ;; A new or resized window has nothing to keep showing, so draw it
           ;; from the live screen even during a synchronized update.
           (holding (and (session-holding-p session now)
                         (not (session-force-frame session)) (not geometry-ready)))
           ;; The text being composed changes without the application, so it is drawn
           ;; over the last frame when the live screen may not be shown.
           (preedit (view-preedit view))
           (preedit-changed (not (eq preedit (session-last-preedit session))))
           (held (and holding (or (session-held-frame session)
                                  (and preedit-changed (session-last-frame session)))))
           (cursor (cond (held (frame-cursor held))
                         (holding (session-last-cursor session))
                         (t (view-cursor-state session))))
           (appearance (cond (held (frame-appearance held))
                             (holding (session-last-appearance session))
                             (t (view-appearance view screen))))
           (dirty (if holding
                      held
                      (or (session-force-frame session) (lispterm.engine:dirty-p screen)
                          geometry-ready
                          (not (equal appearance (session-last-appearance session))))))
           (look (or (and holding (session-last-cursor-look session))
                     (cursor-look session cursor now)))
           (cursor-changed (not (and (equal cursor (session-last-cursor session))
                                     (equal look (session-last-cursor-look session)))))
           (title (nerimux/terminal:screen-title screen))
           (icon-label (lispterm.engine:icon-label screen))
           (phase (session-blink-phase session))
           (visible (session-blink-visible session))
           (next-blink (session-next-blink session))
           (reset nil) (toggled nil)
           (flashing (session-flashing-p session now)))
      (when dirty
        (setf visible (if held (frame-blink held)
                          (view-blink-p screen (view-offset view screen))))
        (unless (eql visible (session-blink-visible session))
          (setf phase t next-blink (and visible (+ now 1/2)) reset t)))
      (when (and visible next-blink (>= now next-blink) (or held (not holding)))
        (setf phase (not phase) next-blink (+ now 1/2) dirty t toggled t))
      (when (and (not (eq flashing (session-flash-shown-p session))) (or held (not holding)))
        (setf dirty t))
      (when (or preedit-changed (and preedit cursor-changed))
        (setf dirty (or held (not holding))))
      (when (and title (not (equal title (session-last-title session))))
        (ltd:set-title display (window-name title))
        (setf (session-last-title session) (copy-seq title)))
      (unless (equal icon-label (session-last-icon-label session))
        (ltd:set-icon-name display (window-name icon-label))
        (setf (session-last-icon-label session) (copy-seq icon-label)))
      (when (or dirty cursor-changed)
        (lispterm.trace:trace-event :render-start :dirty (and dirty t))
        (if dirty
            (let* ((frame (or held
                              (make-frame :grid (view-grid session) :cursor cursor
                                          :reverse-screen (lispterm.engine:reverse-screen-p screen)
                                          :blink visible :appearance appearance
                                          :scrollbar (and (view-scrollbar-p view)
                                                          (view-scrollbar view screen)))))
                   (reverse-p (not (eq flashing (and (frame-reverse-screen frame) t)))))
              (multiple-value-bind (grid cursor)
                  (draw-preedit screen (frame-grid frame) cursor preedit)
                ;; The hook sees the very grid that is drawn, under this lock hold.
                (lispterm.trace:trace-event :draw-start :kind :frame :grid grid)
                (unless held (ltd:paint-margins display (margin-color screen reverse-p)))
                ;; Nothing changes the cells of a grid once VIEW-GRID has made it.
                (let ((ltd:*kept-cells-p* t))
                  (ltd:draw-frame display grid
                    :cursor-row (first cursor) :cursor-col (second cursor)
                    :cursor-visible (and (third cursor) (or preedit (first look)) t)
                    :cursor-shape (fourth cursor)
                    :cursor-color (second look)
                    :reverse-screen reverse-p
                    :scrollbar (frame-scrollbar frame)
                    :blink-phase phase)))
              (setf (session-last-frame session) frame))
            (progn
              (lispterm.trace:trace-event :draw-start :kind :cursor)
              (ltd:set-cursor display (first cursor) (second cursor)
                              :visible (and (third cursor) (first look))
                              :shape (fourth cursor) :color (second look))
              (when (session-last-frame session)
                (setf (frame-cursor (session-last-frame session)) cursor))))
        (lispterm.trace:trace-event :draw-end)
        (ltd:present display)
        (session-place-input-method session display)
        (lispterm.trace:trace-event :present-return)
        (incf (session-frames session))
        ;; Publish the phase with its completed frame, never ahead of a failed draw.
        (setf (session-last-cursor session) cursor (session-last-cursor-look session) look
              (session-last-appearance session) appearance
              (session-last-preedit session) preedit
              (session-force-frame session) nil
              (session-held-frame session) nil
              (session-flash-shown-p session) (if dirty flashing (session-flash-shown-p session))
              (session-blink-phase session) phase (session-blink-visible session) visible
              (session-next-blink session) next-blink)
        (when reset
          (incf (session-blink-epoch session))
          (setf (session-blink-epoch-at session) now (session-blink-event-at session) now))
        (when toggled
          (incf (session-blink-toggles session))
          (setf (session-blink-previous-at session) (session-blink-event-at session)
                (session-blink-toggled-at session) now (session-blink-event-at session) now
                (session-blink-toggle-frame session) (session-frames session)))
        ;; The live screen has moved past a held frame, so it stays damaged.
        (unless held (lispterm.engine:clear-damage screen))))))
