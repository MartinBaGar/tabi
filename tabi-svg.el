;;; tabi-svg.el --- Minimal aligned SVG location icons for Tabi -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'svg)
(require 'tabi)

(defgroup tabi-svg nil "SVG location icons in native Tabi captions." :group 'tabi)

(defcustom tabi-svg-width 20
  "SVG slot width in pixels; 0 disables SVG rendering."
  :type 'natnum :group 'tabi-svg)

(defcustom tabi-svg-height 20
  "SVG slot height in pixels; 0 disables SVG rendering."
  :type 'natnum :group 'tabi-svg)

(defcustom tabi-svg-icon-size 13
  "Glyph/artwork size in pixels, or nil to fit `tabi-svg-height'.
Values smaller than `tabi-svg-height' create vertical room for `tabi-svg-align'."
  :type '(choice (const :tag "Fit slot" nil) natnum) :group 'tabi-svg)

(defcustom tabi-svg-align 'center
  "Vertical alignment of the icon inside the SVG slot."
  :type '(choice (const top) (const center) (const bottom)) :group 'tabi-svg)

(defcustom tabi-svg-family nil
  "Override SVG font family, or nil to inherit from the icon or tab face."
  :type '(choice (const nil) string) :group 'tabi-svg)

(defvar tabi-svg--art nil)
(defvar tabi-svg--cache (make-hash-table :test #'equal))

(defun tabi-svg--usable-p (frame)
  (and frame (frame-live-p frame) (display-graphic-p frame)
       (not tab-bar-auto-width) (image-type-available-p 'svg)))

(defun tabi-svg-refresh (&rest _)
  "Clear cached SVG icons and redraw the tab bar."
  (interactive)
  (clrhash tabi-svg--cache)
  (force-mode-line-update t))

(defun tabi-svg-load-art (location file)
  "Use local SVG FILE for LOCATION (`home' or `remote')."
  (interactive
   (list (intern (completing-read "Location: " '("home" "remote") nil t))
         (read-file-name "Local SVG: " nil nil t)))
  (unless (memq location '(home remote))
    (user-error "Unknown location %S" location))
  (setf (alist-get location tabi-svg--art)
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally (expand-file-name file))
          (when (zerop (buffer-size)) (user-error "Empty SVG"))
          (buffer-string)))
  (tabi-svg-refresh))

(defun tabi-svg-clear-art (location)
  "Restore glyph rendering for LOCATION (`home' or `remote')."
  (interactive
   (list (intern (completing-read "Location: " '("home" "remote") nil t))))
  (setq tabi-svg--art (assq-delete-all location tabi-svg--art))
  (tabi-svg-refresh))

(defun tabi-svg-cycle-align ()
  "Cycle vertical alignment between center, bottom, and top."
  (interactive)
  (setq tabi-svg-align
        (pcase tabi-svg-align ('center 'bottom) ('bottom 'top) (_ 'center)))
  (force-mode-line-update t))

(defun tabi-svg--attr (spec attr frame)
  (cond ((null spec) nil)
        ((facep spec)
         (let ((v (face-attribute spec attr frame t)))
           (unless (memq v '(nil unspecified)) v)))
        ((keywordp (car-safe spec))
         (or (let ((v (plist-get spec attr)))
               (unless (memq v '(nil unspecified)) v))
             (tabi-svg--attr (plist-get spec :inherit) attr frame)))
        ((consp spec)
         (cl-some (lambda (f) (tabi-svg--attr f attr frame)) spec))))

(defun tabi-svg--hex (name frame)
  (when-let* ((rgb (and (stringp name)
                        (not (member name '("unspecified-fg" "unspecified-bg")))
                        (color-values name frame))))
    (apply #'format "#%02x%02x%02x" (mapcar (lambda (v) (round v 257)) rgb))))

(defun tabi-svg--xml-attr (s)
  (dolist (pair '(("&" . "&amp;") ("\"" . "&quot;") ("<" . "&lt;") (">" . "&gt;")))
    (setq s (replace-regexp-in-string (car pair) (cdr pair) s t t)))
  s)

(defun tabi-svg--align-y (align room)
  (pcase align ('top 0.0) ('bottom (float room)) (_ (/ room 2.0))))

(defun tabi-svg--draw (w h icon-size align art text family color scale weight slant opacity)
  (let* ((canvas (svg-create w h))
         (target (float (or icon-size (max 1 (min w (- h 2))))))
         ;; 80% ascent matches standard glyph proportions so the icon baseline
         ;; aligns with the label baseline while leaving 20% for descenders.
         (ascent 80))
    (if art
        (let* ((box (max 1.0 (min target w h)))
               (y (tabi-svg--align-y align (- h box))))
          (svg-embed canvas art "image/svg+xml" t
                     :x (/ (- w box) 2.0) :y y
                     :width box :height box :preserveAspectRatio "xMidYMid meet"
                     :opacity opacity))
      (let* ((size (max 1.0 (min (* target scale) h
                                 (/ (float w) (max 1 (length text))))))
             (asc (* 0.80 size))
             (desc (* 0.20 size))
             (room (max 0.0 (- h asc desc)))
             (baseline (+ asc (tabi-svg--align-y align room))))
        (svg-text canvas text
                  :font-family (tabi-svg--xml-attr family) :font-size size
                  :font-weight weight :font-style slant
                  :x (/ w 2.0) :y baseline
                  :text-anchor "middle" :fill-color color)))
    (svg-image canvas :ascent ascent :scale 1.0)))

(defun tabi-svg--render (text ctx)
  (let ((frame (plist-get ctx :frame))
        (w tabi-svg-width)
        (h tabi-svg-height))
    (when (and (tabi-svg--usable-p frame) (natnump w) (> w 0) (natnump h) (> h 0))
      (let* ((active (plist-get ctx :active))
             (face (if active 'tab-bar-tab 'tab-bar-tab-inactive))
             (loc (if (plist-get ctx :host) 'remote 'home))
             (art (alist-get loc tabi-svg--art))
             (spec (get-text-property 0 'face text))
             (plain (unless art (substring-no-properties text)))
             (family (unless art
                       (let ((v (or tabi-svg-family
                                    (tabi-svg--attr spec :family frame)
                                    (face-attribute face :family frame 'default))))
                         (if (stringp v) v "sans-serif"))))
             (color (unless art
                      (or (tabi-svg--hex (tabi-svg--attr spec :foreground frame) frame)
                          (tabi-svg--hex (face-foreground face frame 'default) frame)
                          "#808080")))
             (height (and (not art) (tabi-svg--attr spec :height frame)))
             (scale (if (and (floatp height) (> height 0)) height 1.0))
             (weight (if (memq (tabi-svg--attr spec :weight frame)
                               '(bold semi-bold ultra-bold extra-bold))
                         "bold" "normal"))
             (slant (if (memq (tabi-svg--attr spec :slant frame) '(italic oblique))
                        "italic" "normal"))
             (opacity (if (and art (not active) (numberp tabi-icon-dim))
                          (- 1.0 (max 0.0 (min 1.0 tabi-icon-dim)))
                        1.0))
             (key (list loc w h tabi-svg-icon-size tabi-svg-align
                        plain family color scale weight slant opacity))
             (img (or (gethash key tabi-svg--cache)
                      (let ((new (tabi-svg--draw w h tabi-svg-icon-size tabi-svg-align
                                                 art plain family color scale
                                                 weight slant opacity)))
                        (when (>= (hash-table-count tabi-svg--cache) 96)
                          (clrhash tabi-svg--cache))
                        (puthash key new tabi-svg--cache)))))
        (let ((copy (copy-sequence text)))
          (put-text-property 0 (length copy) 'display img copy)
          copy)))))

(defun tabi-svg--around-icon (original ctx)
  (let* ((segment (funcall original ctx))
         (text (plist-get segment :text)))
    (if-let* (((stringp text)) ((> (length text) 0))
              (svg (tabi-svg--render text ctx)))
        (plist-put (copy-sequence segment) :text svg)
      segment)))

;;;###autoload
(define-minor-mode tabi-svg-mode
  "Render Tabi's location icon in a vertically aligned SVG slot."
  :global t :group 'tabi-svg
  (if tabi-svg-mode
      (progn
        (unless (advice-member-p #'tabi-svg--around-icon 'tabi-segment-icon)
          (advice-add 'tabi-segment-icon :around #'tabi-svg--around-icon))
        (add-hook 'enable-theme-functions #'tabi-svg-refresh)
        (add-hook 'disable-theme-functions #'tabi-svg-refresh))
    (advice-remove 'tabi-segment-icon #'tabi-svg--around-icon)
    (remove-hook 'enable-theme-functions #'tabi-svg-refresh)
    (remove-hook 'disable-theme-functions #'tabi-svg-refresh))
  (tabi-svg-refresh))

(provide 'tabi-svg)
;;; tabi-svg.el ends here
