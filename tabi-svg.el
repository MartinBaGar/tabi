;;; tabi-svg.el --- Aligned SVG location icons for Tabi -*- lexical-binding: t; -*-

;;; Commentary:
;; `tabi-icon-function' chooses the source.  This optional mode renders
;; its location glyph as SVG, leaving the other caption segments alone.
;;
;; Example (keep your existing Tabi provider and tab-bar-auto-width nil):
;; (use-package tabi-svg
;;   :ensure nil :after tabi :demand t
;;   :custom
;;   (tabi-svg-width 20)
;;   (tabi-svg-height 20)
;;   (tabi-svg-align 'center)          ; one of: top, center, bottom
;;   (tabi-svg-text-bottom-inset 4)    ; room for the tail inside the image
;;   (tabi-svg-image-descent 4)        ; image pixels below the label baseline
;;   (tabi-svg-text-travel 4)          ; reserve space for alignment, not padding
;;   (tabi-svg-strip-padding 3)        ; optional low-underline workaround
;;   :config (tabi-svg-mode 1))
;;
;; At 20x20 with inset 4 and travel 4, a single normal-size glyph is
;; drawn at 12 px with baselines 12/14/16.  The image stays 20 px high.
;; Use travel 2 for a larger glyph and subtler movement.  Strip padding
;; affects the whole bar: try 2 instead of 3 only if the underline survives.
;; No frame internal border, native underline or separator is modified.
;;
;; For custom artwork: (tabi-svg-load-art 'home "~/Pictures/home.svg").
;; During an upgrade, disable the OLD mode before replacing this file;
;; then reload the package (or restart after rebuilding in Elpaca).

;;; Code:
(require 'cl-lib)
(require 'svg)
(require 'tabi)

(defgroup tabi-svg nil "SVG location icons in native Tabi captions." :group 'tabi)
(defcustom tabi-svg-width 20 "Slot width in pixels; zero keeps native text." :type 'natnum :group 'tabi-svg)
(defcustom tabi-svg-height 20 "Slot height in pixels; zero keeps native text." :type 'natnum :group 'tabi-svg)
(defcustom tabi-svg-align 'center "Position of the artwork inside the slot."
  :type '(choice (const top) (const center) (const bottom)) :group 'tabi-svg)
(defcustom tabi-svg-text-bottom-inset 0
  "Pixels reserved below the lowest text baseline; ignored for artwork."
  :type 'natnum :group 'tabi-svg)
(defcustom tabi-svg-image-descent 0
  "Pixels of a text-derived image below the label baseline, rounded to percentage ascent.
Imported artwork keeps its baseline anchor (100 percent ascent)."
  :type 'natnum :group 'tabi-svg)
(defcustom tabi-svg-text-travel 4
  "Minimum vertical travel to reserve when fitting text into the slot.
Reserving more travel can shrink the glyph.  Small glyphs may have more
travel than requested.  Zero requests the largest fitting glyph."
  :type 'natnum :group 'tabi-svg)
(defcustom tabi-svg-family nil "Override the SVG font family, or nil to use the provider or tab face."
  :type '(choice (const nil) string) :group 'tabi-svg)
(defvar tabi-svg-mode)
(defcustom tabi-svg-strip-padding nil
  "Optional width of a background-colored box on the native tab-bar face.
Nil or zero leaves the strip alone.  Applies only on graphical SVG frames
with auto-width disabled.  Reapply after a manual setq with `tabi-svg-refresh'."
  :type '(choice (const :tag "Leave native strip alone" nil) natnum)
  :set (lambda (symbol value)
         (set-default symbol value)
         (when (and (bound-and-true-p tabi-svg-mode) (fboundp 'tabi-svg-refresh))
           (tabi-svg-refresh)))
  :group 'tabi-svg)

(defvar tabi-svg--art nil "Preloaded local SVG bytes keyed by home or remote.")
(defvar tabi-svg--cache (make-hash-table :test #'equal))
(defvar tabi-svg--boxes (make-hash-table :test #'eq :weakness 'key)
  "Frame to (previous-box . installed-box).")

(defun tabi-svg--usable-p (frame)
  (and frame (frame-live-p frame) (display-graphic-p frame)
       (not tab-bar-auto-width) (image-type-available-p 'svg)))

(defun tabi-svg--restore-box (frame)
  (when-let* ((entry (gethash frame tabi-svg--boxes)))
    (remhash frame tabi-svg--boxes)
    (when (and (frame-live-p frame)
               (equal (face-attribute 'tab-bar :box frame nil) (cdr entry)))
      (set-face-attribute 'tab-bar frame :box (car entry)))))

(defun tabi-svg--sync-box (frame)
  (tabi-svg--restore-box frame)
  (when (and tabi-svg-mode (tabi-svg--usable-p frame)
             (natnump tabi-svg-strip-padding) (> tabi-svg-strip-padding 0))
    (when-let* ((color (face-background 'tab-bar frame 'default)))
      (let ((old (face-attribute 'tab-bar :box frame nil))
            (box (list :line-width tabi-svg-strip-padding :color color)))
        (set-face-attribute 'tab-bar frame :box box)
        (puthash frame (cons old box) tabi-svg--boxes)))))

(defun tabi-svg--refresh ()
  (clrhash tabi-svg--cache)
  (force-mode-line-update t))

(defun tabi-svg-refresh (&rest _)
  "Refresh images and apply the optional strip setting on existing frames."
  (interactive)
  (mapc #'tabi-svg--sync-box (frame-list))
  (tabi-svg--refresh))

(defun tabi-svg--read-location ()
  (intern (completing-read "Location: " '("home" "remote") nil t)))

;;;###autoload
(defun tabi-svg-load-art (location file)
  "Override LOCATION (home or remote) with trusted, self-contained local SVG FILE."
  (interactive (list (tabi-svg--read-location) (read-file-name "Local SVG: " nil nil t)))
  (unless (memq location '(home remote)) (user-error "Unknown location %S" location))
  (setq file (expand-file-name file))
  (when (file-remote-p file) (user-error "Choose a local SVG"))
  (setf (alist-get location tabi-svg--art)
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file)
          (when (zerop (buffer-size)) (user-error "Empty SVG"))
          (buffer-string)))
  (tabi-svg--refresh))

;;;###autoload
(defun tabi-svg-clear-art (location)
  "Return LOCATION to its configured glyph provider."
  (interactive (list (tabi-svg--read-location)))
  (unless (memq location '(home remote)) (user-error "Unknown location %S" location))
  (setq tabi-svg--art (assq-delete-all location tabi-svg--art))
  (tabi-svg--refresh))

;;;###autoload
(defun tabi-svg-cycle-align ()
  "Cycle center, bottom and top without changing the box or its ascent."
  (interactive)
  (setq tabi-svg-align (pcase tabi-svg-align ('center 'bottom) ('bottom 'top) (_ 'center)))
  (force-mode-line-update t)
  (message "Tabi SVG alignment: %s" tabi-svg-align))

(defun tabi-svg--specified (value)
  (unless (memq value '(nil unspecified)) value))

(defun tabi-svg--attr (spec attr frame)
  "Read ATTR from the provider's face or ordered list of faces."
  (cond ((null spec) nil)
        ((facep spec) (tabi-svg--specified (face-attribute spec attr frame t)))
        ((keywordp (car-safe spec))
         (or (tabi-svg--specified (plist-get spec attr))
             (tabi-svg--attr (plist-get spec :inherit) attr frame)))
        ((consp spec) (cl-some (lambda (f) (tabi-svg--attr f attr frame)) spec))))

(defun tabi-svg--hex (name frame)
  (when-let* ((rgb (and (stringp name)
                        (not (member name '("unspecified-fg" "unspecified-bg")))
                        (color-values name frame))))
    (apply #'format "#%02x%02x%02x" (mapcar (lambda (v) (round v 257)) rgb))))

(defun tabi-svg--xml-attr (s)
  (dolist (pair '(("&" . "&amp;") ("\"" . "&quot;") ("<" . "&lt;") (">" . "&gt;")))
    (setq s (replace-regexp-in-string (car pair) (cdr pair) s t t)))
  s)

(defun tabi-svg--offset (align room)
  (pcase align ('top 0) ('bottom room) (_ (/ room 2.0))))

(defun tabi-svg--draw (w h align art text family color scale weight slant opacity inset ascent travel)
  "Draw one icon.  INSET and TRAVEL constrain text only, before alignment."
  (let* ((canvas (svg-create w h))
         (base (max 1 (min 16 w (- h 4)))))
    (if art
        (svg-embed canvas art "image/svg+xml" t
                   :x (/ (- w base) 2.0) :y (tabi-svg--offset align (- h base))
                   :width base :height base :preserveAspectRatio "xMidYMid meet"
                   :opacity opacity)
      (let* ((usable (- h inset))
             (reserve (min travel (1- usable)))
             (size (max 1.0 (min (* base scale) (- usable reserve)
                                 (/ (float w) (max 1 (length text))))))
             (baseline (+ size (tabi-svg--offset align (- usable size)))))
        (svg-text canvas text :font-family (tabi-svg--xml-attr family)
                  :font-size size :font-weight weight :font-style slant
                  :x (/ w 2.0) :y baseline :text-anchor "middle" :fill-color color)))
    (svg-image canvas :ascent ascent :scale 1.0)))

(defun tabi-svg--render (text ctx)
  (let ((frame (plist-get ctx :frame)) (w tabi-svg-width) (h tabi-svg-height))
    (when (and (tabi-svg--usable-p frame) (natnump w) (> w 0) (natnump h) (> h 0))
      (let* ((active (plist-get ctx :active))
             (face (if active 'tab-bar-tab 'tab-bar-tab-inactive))
             (loc (if (plist-get ctx :host) 'remote 'home))
             (art (alist-get loc tabi-svg--art))
             (display (get-text-property 0 'display text)))
        (when (or art (null display) (eq (car-safe display) 'raise))
          (let* ((spec (get-text-property 0 'face text))
                 (plain (unless art (substring-no-properties text)))
                 (family (unless art
                           (let ((v (or tabi-svg-family (tabi-svg--attr spec :family frame)
                                        (face-attribute face :family frame 'default))))
                             (if (stringp v) v "sans-serif"))))
                 ;; Tabi core has already dimmed the glyph foreground, but
                 ;; imported artwork needs its own opacity to dim all colors.
                 (color (unless art (or (tabi-svg--hex (tabi-svg--attr spec :foreground frame) frame)
                                        (tabi-svg--hex (face-foreground face frame 'default) frame)
                                        "#808080")))
                 (height (and (not art) (tabi-svg--attr spec :height frame)))
                 (scale (if (and (floatp height) (> height 0)) height 1.0))
                 (weight (if (memq (tabi-svg--attr spec :weight frame)
                                   '(bold semi-bold ultra-bold extra-bold)) "bold" "normal"))
                 (slant (if (memq (tabi-svg--attr spec :slant frame) '(italic oblique))
                            "italic" "normal"))
                 (opacity (if (and art (not active) (numberp tabi-icon-dim))
                              (- 1.0 (max 0.0 (min 1.0 tabi-icon-dim))) 1.0))
                 (inset (if (and (not art) (natnump tabi-svg-text-bottom-inset))
                            (min tabi-svg-text-bottom-inset (1- h)) 0))
                 (descent (if (and (not art) (natnump tabi-svg-image-descent))
                              (min tabi-svg-image-descent h) 0))
                 (ascent (round (* 100 (- h descent)) h))
                 (travel (if (and (not art) (natnump tabi-svg-text-travel)) tabi-svg-text-travel 0))
                 (key (list loc w h tabi-svg-align plain family color scale weight slant
                            opacity inset ascent travel))
                 (img (or (gethash key tabi-svg--cache)
                          (when-let* ((new (tabi-svg--draw w h tabi-svg-align art plain family
                                                           color scale weight slant opacity
                                                           inset ascent travel)))
                            (when (>= (hash-table-count tabi-svg--cache) 96)
                              (clrhash tabi-svg--cache))
                            (puthash key new tabi-svg--cache)))))
            (when img
              (let ((copy (copy-sequence text)))
                (put-text-property 0 (length copy) 'display img copy)
                copy))))))))

(defun tabi-svg--around-icon (original ctx)
  (let* ((segment (funcall original ctx)) (text (plist-get segment :text)))
    (if-let* (((stringp text)) ((> (length text) 0)) (svg (tabi-svg--render text ctx)))
        (plist-put (copy-sequence segment) :text svg)
      segment)))

;;;###autoload
(define-minor-mode tabi-svg-mode
  "Render Tabi's current location glyph in an aligned SVG slot."
  :global t :group 'tabi-svg
  (if tabi-svg-mode
      (progn
        (unless (advice-member-p #'tabi-svg--around-icon 'tabi-segment-icon)
          (advice-add 'tabi-segment-icon :around #'tabi-svg--around-icon))
        (add-hook 'after-make-frame-functions #'tabi-svg--sync-box)
        (add-hook 'enable-theme-functions #'tabi-svg-refresh)
        (add-hook 'disable-theme-functions #'tabi-svg-refresh))
    (advice-remove 'tabi-segment-icon #'tabi-svg--around-icon)
    (remove-hook 'after-make-frame-functions #'tabi-svg--sync-box)
    (remove-hook 'enable-theme-functions #'tabi-svg-refresh)
    (remove-hook 'disable-theme-functions #'tabi-svg-refresh))
  (tabi-svg-refresh))

(provide 'tabi-svg)
;;; tabi-svg.el ends here
