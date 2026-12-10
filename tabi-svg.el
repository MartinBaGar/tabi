;;; tabi-svg.el --- Minimal aligned SVG location icons for Tabi -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'svg)
(require 'tabi)

(defgroup tabi-svg nil "SVG location icons in native Tabi captions." :group 'tabi)

(defcustom tabi-svg-size 14
  "Icon glyph or artwork size in pixels; 0 disables SVG rendering."
  :type 'natnum :group 'tabi-svg)

(defcustom tabi-svg-width nil
  "SVG slot width in pixels, or nil to match `tabi-svg-size'."
  :type '(choice (const :tag "Match icon size" nil) natnum) :group 'tabi-svg)

(defcustom tabi-svg-height nil
  "SVG slot height in pixels, or nil for `(max 22 tabi-svg-size)'."
  :type '(choice (const :tag "Auto" nil) natnum) :group 'tabi-svg)

(defcustom tabi-svg-align 'center
  "Vertical alignment of the icon inside the SVG slot."
  :type '(choice (const top) (const center) (const bottom)) :group 'tabi-svg)

(defcustom tabi-svg-weight nil
  "Override SVG glyph weight, or nil to inherit from the icon face.
Accepts a preset symbol (`thin', `extra-light', `light', `semi-light',
`normal', `medium', `semi-bold', `bold', `extra-bold', `black') or a
numeric weight from 100 to 900 (400 is normal)."
  :type '(choice (const :tag "Inherit from face" nil)
                 (const :tag "Thin (100)" thin)
                 (const :tag "Extra-light (200)" extra-light)
                 (const :tag "Light (300)" light)
                 (const :tag "Semi-light (350)" semi-light)
                 (const :tag "Normal (400)" normal)
                 (const :tag "Medium (500)" medium)
                 (const :tag "Semi-bold (600)" semi-bold)
                 (const :tag "Bold (700)" bold)
                 (const :tag "Extra-bold (800)" extra-bold)
                 (const :tag "Black (900)" black)
                 (integer :tag "Numeric weight (100-900)"))
  :group 'tabi-svg)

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
  (force-mode-line-update t)
  (message "Tabi SVG align: %s" tabi-svg-align))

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

(defun tabi-svg--weight-number (weight)
  "Convert preset symbol or numeric WEIGHT to an integer in 100..900."
  (let ((n (pcase weight
             ((pred numberp) (round weight))
             ((or 'ultra-thin 'thin) 100)
             ((or 'ultra-light 'extra-light) 200)
             ('light 300)
             ((or 'semi-light 'book) 350)
             ((or 'normal 'regular 'nil 'unspecified) 400)
             ('medium 500)
             ((or 'semi-bold 'demibold) 600)
             ('bold 700)
             ((or 'ultra-bold 'extra-bold) 800)
             ((or 'black 'heavy 'ultra-heavy) 900)
             (_ 400))))
    (max 100 (min 900 n))))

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

(defun tabi-svg--draw (size w h align art text family color bg weight slant opacity)
  (let* ((canvas (svg-create w h))
         (s (float size))
         (above (min (max 1.0 (+ (/ h 2.0) 5.0)) (max 1.0 (1- h))))
         (ascent (round (* 100.0 above) h)))
    (if art
        (let ((y (tabi-svg--align-y align (max 0.0 (- h s)))))
          (svg-embed canvas art "image/svg+xml" t
                     :x (/ (- w s) 2.0) :y y
                     :width s :height s :preserveAspectRatio "xMidYMid meet"
                     :opacity opacity))
      (let* ((asc (* 0.68 s))
             (desc (* 0.14 s))
             (room (max 0.0 (- h asc desc)))
             (baseline (+ asc (tabi-svg--align-y align room)))
             (stroke-color "none")
             (stroke-width 0.0))
        (cond
         ((> weight 400)
          (setq stroke-color color
                stroke-width (* 0.09 s (/ (- weight 400.0) 300.0))))
         ((and (< weight 400) bg)
          (setq stroke-color bg
                stroke-width (* 0.045 s (/ (- 400.0 weight) 300.0)))))
        (svg-text canvas text
                  :font-family (tabi-svg--xml-attr family) :font-size s
                  :font-weight (number-to-string weight) :font-style slant
                  :stroke-color stroke-color
                  :stroke-width stroke-width
                  :stroke-linejoin "round"
                  :x (/ w 2.0) :y baseline
                  :text-anchor "middle" :fill-color color)))
    (svg-image canvas :ascent ascent :scale 1.0)))

(defun tabi-svg--render (text ctx)
  (let* ((frame (plist-get ctx :frame))
         (size tabi-svg-size)
         (w (or tabi-svg-width size))
         (h (or tabi-svg-height (max 22 size))))
    (when (and (tabi-svg--usable-p frame)
               (natnump size) (> size 0)
               (natnump w) (> w 0)
               (natnump h) (> h 0))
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
             (weight (if art 400
                       (tabi-svg--weight-number
                        (or tabi-svg-weight
                            (tabi-svg--attr spec :weight frame)))))
             (bg (when (and (not art) (< weight 400))
                   (tabi-svg--hex (face-background face frame 'default) frame)))
             (slant (if (memq (tabi-svg--attr spec :slant frame) '(italic oblique))
                        "italic" "normal"))
             (opacity (if (and art (not active) (numberp tabi-icon-dim))
                          (- 1.0 (max 0.0 (min 1.0 tabi-icon-dim)))
                        1.0))
             (key (list loc size w h tabi-svg-align
                        plain family color bg weight slant opacity))
             (img (or (gethash key tabi-svg--cache)
                      (let ((new (tabi-svg--draw size w h tabi-svg-align
                                                 art plain family color bg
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
