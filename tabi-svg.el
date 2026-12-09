;;; tabi-svg.el --- Aligned SVG location icons for Tabi -*- lexical-binding: t; -*-

;;; Commentary:
;; Save this file beside tabi.el.  It provides one icon function, not a
;; second tab renderer.  Loading it does not change any faces, modes,
;; layout entries, mouse bindings, or tab-bar settings.
;;
;; USER CONFIGURATION — add this to your init, not to Tabi core:
;;
;;   ;; Keep your existing use-package tabi declaration, including its
;;   ;; load-path, tabi-format, naming, file icons, and dirty settings.
;;   ;; Remove its old (tabi-icon-function #'tabi-nerd-icons-location)
;;   ;; entry so that only one declaration chooses the location provider.
;;   ;; If the old SVG demo is running, run M-x tabi-svg-slot-stop once.
;;
;;   (use-package tabi-svg
;;     :ensure nil
;;     :after tabi
;;     :demand t
;;     :custom
;;     (tabi-svg-width 20)           ; total slot width, not the gap after it
;;     (tabi-svg-height 20)          ; total slot height, independent of width
;;     (tabi-svg-align 'center)      ; top, center, or bottom
;;     (tabi-svg-family "DejaVu Sans") ; omit to use the tab face family
;;     :config
;;     (setq tabi-icon-function #'tabi-svg-location)
;;     ;; Optional: preload your own trusted, self-contained Inkscape SVGs.
;;     ;; (tabi-svg-load-art 'home   "~/Pictures/tabi/home.svg")
;;     ;; (tabi-svg-load-art 'remote "~/Pictures/tabi/remote.svg")
;;     (force-mode-line-update t))
;;
;; Keep (tab-bar-auto-width nil) in your existing tab-bar configuration.
;; If auto-width is enabled, this provider deliberately returns plain text:
;; an image in the first position triggered a hang in a separate Emacs 31
;; tab-bar reproducer.  We do not change that global option on your behalf.
;; Keep your existing tabi-icon-dim (e.g. 0.5).  A tabi-format :gap is
;; AFTER the icon.  Spaces at the end of tab-bar-separator are BEFORE it.
;;
;; M-x tabi-svg-cycle-align     preview the three artwork positions
;; M-x tabi-svg-load-art        replace the home or remote icon from a file
;; M-x tabi-svg-clear-art       return that location to its text glyph
;; To disable: restore tabi-icon-function to #'tabi-icon-unicode or your
;; previous provider and call (force-mode-line-update t).

;;; Code:
(require 'tabi)
(require 'svg)

(defgroup tabi-svg nil
  "SVG location icons inside native Tabi captions."
  :group 'tabi)

(defcustom tabi-svg-width 20
  "Width in pixels of the transparent icon slot; must be positive.
A 16-pixel drawing centered in a 20-pixel slot leaves 2 pixels per side."
  :type 'integer :group 'tabi-svg)

(defcustom tabi-svg-height 20
  "Height in pixels of the icon slot; must be positive.
The slot sits above the baseline.  This does not set tab-bar height or
promise a particular underline position across themes."
  :type 'integer :group 'tabi-svg)

(defcustom tabi-svg-align 'center
  "Vertical placement of the artwork inside the fixed-size slot."
  :type '(choice (const top) (const center) (const bottom)) :group 'tabi-svg)

(defcustom tabi-svg-family nil
  "SVG text font family, or nil to follow the tab's font family.
For a private-use character, choose the font containing that glyph.
This setting has no effect on artwork loaded from a file."
  :type '(choice (const :tag "Use tab family" nil) string) :group 'tabi-svg)

(defcustom tabi-svg-home-glyph "⌂"
  "Glyph to draw for a local tab when no home artwork is loaded."
  :type 'string :group 'tabi-svg)

(defcustom tabi-svg-remote-glyph "⇄"
  "Glyph to draw for a remote tab when no remote artwork is loaded."
  :type 'string :group 'tabi-svg)

(defvar tabi-svg--art nil "Alist of location symbols and preloaded SVG bytes.")
(defvar tabi-svg--cache (make-hash-table :test #'equal))

(defun tabi-svg--art-changed ()
  ;; Changing either artwork invalidates old images without hashing file
  ;; contents during redisplay.  Files are never read from the provider.
  (clrhash tabi-svg--cache)
  (force-mode-line-update t))

(defun tabi-svg--read-location ()
  (intern (completing-read "Location: " '("home" "remote") nil t)))

;;;###autoload
(defun tabi-svg-load-art (location file)
  "Use trusted local SVG FILE as LOCATION's artwork (`home' or `remote').
Prefer a self-contained SVG with a viewBox; convert lettering to paths
if the result should not depend on installed fonts.  Reload after edits."
  (interactive (list (tabi-svg--read-location)
                     (read-file-name "Local SVG file: " nil nil t)))
  (unless (memq location '(home remote)) (user-error "Unknown location: %S" location))
  (setq file (expand-file-name file))
  (when (file-remote-p file) (user-error "Choose a local SVG file"))
  (let ((bytes (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally file)
                 (when (zerop (buffer-size)) (user-error "Empty SVG file"))
                 (buffer-string))))
    (setf (alist-get location tabi-svg--art) bytes)
    (tabi-svg--art-changed)))

;;;###autoload
(defun tabi-svg-clear-art (location)
  "Forget preloaded artwork for LOCATION; keep the other icon unchanged."
  (interactive (list (tabi-svg--read-location)))
  (unless (memq location '(home remote)) (user-error "Unknown location: %S" location))
  (setq tabi-svg--art (assq-delete-all location tabi-svg--art))
  (tabi-svg--art-changed))

;;;###autoload
(defun tabi-svg-cycle-align ()
  "Cycle center, bottom, top without changing the icon box or its ascent."
  (interactive)
  (setq tabi-svg-align (pcase tabi-svg-align ('center 'bottom) ('bottom 'top) (_ 'center)))
  (force-mode-line-update t)
  (message "Tabi SVG alignment: %s" tabi-svg-align))

(defun tabi-svg--color (face frame)
  "Return a CSS color for glyphs on FACE in FRAME."
  (let* ((name (or (face-foreground 'tabi-icon frame t)
                   (face-foreground face frame 'default)))
         (rgb (and (stringp name) (color-values name frame))))
    (if rgb (apply #'format "#%02x%02x%02x"
                   (mapcar (lambda (c) (round c 257)) rgb))
      "#808080")))

(defun tabi-svg--image (w h align art glyph family color opacity)
  "Build an image for a cache miss.  ART, if supplied, is binary data."
  (let* ((canvas (svg-create w h))
         (size (max 1 (min 16 w (- h 4))))
         (room (- h size))
         (y (pcase align ('top 0) ('bottom room) (_ (/ room 2.0)))))
    (if art
        (svg-embed canvas art "image/svg+xml" t
                   :x (/ (- w size) 2.0) :y y :width size :height size
                   :preserveAspectRatio "xMidYMid meet" :opacity opacity)
      ;; SVG text coordinates describe a baseline, not the top of the ink.
      ;; 0.82 is an optical approximation; outlines give exact bounds.
      (svg-text canvas glyph :font-family family :font-size size
                :x (/ w 2.0) :y (+ y (* 0.82 size)) :text-anchor "middle"
                :fill-color color :opacity opacity))
    ;; Keep internal artwork movement separate from Emacs line geometry.
    (svg-image canvas :ascent 100 :scale 1.0)))

;;;###autoload
(defun tabi-svg-location (ctx)
  "Return a passive SVG home/remote icon for Tabi context CTX.
Fall back to Tabi's native Unicode icon on TTYs, without SVG support,
or when tab-bar auto-width is enabled.  Never read artwork at redisplay."
  (let ((frame (plist-get ctx :frame)))
    (if (or tab-bar-auto-width (not frame) (not (frame-live-p frame))
            (not (display-graphic-p frame)) (not (image-type-available-p 'svg)))
        (tabi-icon-unicode ctx)
      (let* ((location (if (plist-get ctx :host) 'remote 'home))
             (active (plist-get ctx :active))
             (face (if active 'tab-bar-tab 'tab-bar-tab-inactive))
             (art (alist-get location tabi-svg--art))
             (glyph (unless art (if (eq location 'home) tabi-svg-home-glyph tabi-svg-remote-glyph)))
             (family (unless art
                       (or tabi-svg-family
                           (let ((f (face-attribute face :family frame 'default)))
                             (and (stringp f) f))
                           "sans-serif")))
             (color (unless art (tabi-svg--color face frame)))
             (opacity (if (or active (not (numberp tabi-icon-dim))) 1.0
                        (- 1.0 (max 0.0 (min 1.0 tabi-icon-dim)))))
             (w tabi-svg-width) (h tabi-svg-height)
             (key (list location w h tabi-svg-align glyph family color opacity)))
        (unless (and (integerp w) (> w 0) (integerp h) (> h 0))
          (error "Tabi SVG width and height must be positive integers"))
        (let ((image (or (gethash key tabi-svg--cache)
                         (when-let* ((img (tabi-svg--image w h tabi-svg-align art glyph
                                                           family color opacity)))
                           (when (>= (hash-table-count tabi-svg--cache) 96)
                             (clrhash tabi-svg--cache))
                           (puthash key img tabi-svg--cache)))))
          (if image (propertize (tabi-icon-unicode ctx) 'display image)
            (tabi-icon-unicode ctx)))))))

(provide 'tabi-svg)
;;; tabi-svg.el ends here
