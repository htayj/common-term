(defpackage #:lispterm.display
 (:use #:cl) (:nicknames #:ltd #:common-term.display)
 (:export #:open-display #:close-display #:reopen-display #:display-open-p #:poll-events #:wait-descriptors #:*kept-cells-p*
 #:draw-cells #:draw-frame #:scrollbar-thumb #:scrollbar-width #:set-cursor #:present #:set-title #:display-metrics
 #:make-cell #:cell #:cell-char #:cell-width #:cell-fg #:cell-bg #:cell-bold #:cell-inverse #:cell-underline #:cell-underline-color #:cell-italic #:cell-faint #:cell-strike #:cell-overline #:cell-conceal #:cell-combining #:cell-glyph #:cell-image #:cell-block #:cell-rtl #:cell-fg-default-p #:cell-bg-default-p
 #:make-cell-image #:cell-image-p #:cell-image-pixels #:cell-image-width #:cell-image-height #:cell-image-x #:cell-image-y #:cell-image-below-text
 #:palette-color #:paint-margins #:char-cell-width #:key-event #:make-key-event #:key-event-key #:key-event-text #:key-event-modifiers #:key-event-shifted-key #:key-event-base-key #:key-event-action #:key-event-bytes #:key-modifier
 #:preedit-event #:make-preedit-event #:preedit-event-p #:preedit-event-text #:preedit-event-caret #:preedit-event-start #:preedit-event-end
 #:text-event #:make-text-event #:text-event-text #:resize-event #:make-resize-event #:resize-event-columns #:resize-event-rows #:resize-event-width #:resize-event-height
 #:close-event #:make-close-event #:focus-event #:make-focus-event #:focus-event-focused-p #:mouse-event #:make-mouse-event #:mouse-event-p #:mouse-event-action #:mouse-event-button #:mouse-event-x #:mouse-event-y #:mouse-event-modifiers
 #:paste-event #:make-paste-event #:paste-event-text
 #:selection-event #:make-selection-event #:selection-event-token #:selection-event-text
 #:selection-lost-event #:make-selection-lost-event #:selection-lost-event-selection
 #:set-selection #:request-selection #:backend-set-selection #:backend-request-selection
 #:+selection-limit+
 #:backend-open #:backend-close #:backend-poll #:backend-blit #:backend-set-title #:backend-metrics
 #:set-urgent #:backend-set-urgent #:set-icon-name #:backend-set-icon-name #:display-iconified-p
  #:configure-authoritative-p
 #:display #:display-backend #:display-backend-state #:display-width #:display-height #:display-columns #:display-rows #:display-font #:base-font #:font-size #:change-font #:change-font-size #:display-framebuffer #:display-damage #:display-title #:display-name #:display-configuration
 #:display-window-class #:display-decorations #:display-input-method #:display-compose
 #:place-input-method #:reset-input-method #:backend-place-input-method #:backend-reset-input-method
 #:display-renderer-request #:display-renderer-kind #:display-renderer-fallback-reason
 #:synchronize-display-renderer #:renderer-unavailable
 #:cell-p #:key-event-p #:text-event-p #:resize-event-p #:close-event-p #:focus-event-p #:paste-event-p #:display-error-detail
 #:change-chrome #:window-size-for #:grid-layout #:padding-pixels #:backend-opacity-p #:backend-chrome-changed
 #:display-origin-x #:display-origin-y #:display-alpha #:display-resize-increments
 #:font-width #:font-height #:resize-display #:display-error #:display-open-failed #:display-connection-lost))
(defpackage #:lispterm.display.x11 (:use #:cl #:lispterm.display) (:nicknames #:common-term.display.x11))
