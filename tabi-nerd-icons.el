;;; tabi-nerd-icons.el --- Optional location and file glyphs for tabi -*- lexical-binding: t; -*-

;;; Commentary:
;; Select `tabi-nerd-icons-location' as `tabi-icon-function' for a location
;; glyph, or put `tabi-nerd-icons-file-segment' in `tabi-format' for a file
;; glyph, or use both.  Loading this file does not change the layout.
;;
;; All extension faces are empty by default: Nerd Icons keeps its own
;; colors, font family, and sizing.  Set only the attributes you want to
;; change.  In particular, leave :family unspecified to retain the icon font.
;; Styling is local to Tabi; it does not change icons elsewhere in Emacs.
;;
;; Example init configuration (optional; no new mode to enable):
;;
;; (use-package tabi-nerd-icons
;;   :ensure nil
;;   :after tabi
;;   :demand t
;;   :custom
;;   (tabi-nerd-icons-local-icon  '(nerd-icons-mdicon . "nf-md-home"))
;;   (tabi-nerd-icons-remote-icon '(nerd-icons-codicon . "nf-cod-remote"))
;;   :custom-face
;;   (tabi-nerd-icons-location-face ((t (:height 1.10 :weight bold))))
;;   (tabi-nerd-icons-local-face    ((t (:foreground "#88c0d0"))))
;;   (tabi-nerd-icons-remote-face   ((t (:foreground "#ebcb8b"))))
;;   (tabi-nerd-icons-file-face     ((t (:height 0.90)))))
;;
;; The file example keeps per-file colors.  To use one color for all file
;; icons instead, add e.g. :foreground "#82aaff" to that face.  Keep the
;; existing `tabi-icon-dim' setting in your main `use-package tabi' block.

;;; Code:
(require 'tabi)
(require 'nerd-icons nil t)             ; Optional; never load during render.
(declare-function nerd-icons-mdicon "ext:nerd-icons" (icon-name &rest args))
(declare-function nerd-icons-codicon "ext:nerd-icons" (icon-name &rest args))
(declare-function nerd-icons-icon-for-file "ext:nerd-icons" (file &rest args))

(defcustom tabi-nerd-icons-local-icon '(nerd-icons-mdicon . "nf-md-home")
  "Icon specification for local tabs.
Value can be `(NERD-ICONS-FN . \"icon-name\")', a string, or a function
called with CTX."
  :type '(choice (cons function string) string function)
  :group 'tabi)

(defcustom tabi-nerd-icons-remote-icon '(nerd-icons-codicon . "nf-cod-remote")
  "Icon specification for remote tabs.
Value can be `(NERD-ICONS-FN . \"icon-name\")', a string, or a function
called with CTX."
  :type '(choice (cons function string) string function)
  :group 'tabi)

(defface tabi-nerd-icons-location-face '((t ()))
  "Base face for Nerd Icons home and remote glyphs in Tabi captions.
Unspecified attributes come from the provider.  The Unicode fallback
uses the ordinary Tabi icon styling instead."
  :group 'tabi)

(defface tabi-nerd-icons-local-face
  '((t (:inherit tabi-nerd-icons-location-face)))
  "Face for Nerd Icons local location glyphs in Tabi captions."
  :group 'tabi)

(defface tabi-nerd-icons-remote-face
  '((t (:inherit tabi-nerd-icons-location-face)))
  "Face for Nerd Icons remote location glyphs in Tabi captions."
  :group 'tabi)

(defface tabi-nerd-icons-file-face '((t ()))
  "Face for Nerd Icons file-type glyphs in Tabi captions.
Leave the foreground unspecified to retain each file type's color."
  :group 'tabi)

(defun tabi-nerd-icons--available-p (ctx)
  "Return non-nil when Nerd Icons is loaded and CTX is graphical."
  (and (featurep 'nerd-icons) (display-graphic-p (plist-get ctx :frame))))

(defun tabi-nerd-icons--styled-copy (icon face)
  "Return a private copy of ICON with FACE above the provider's faces.
Unlike a fallback face, this lets a user override an explicit provider
color.  Preserve other text properties, including display adjustments."
  (let ((text (copy-sequence icon)))
    (add-face-text-property 0 (length text) face nil text)
    text))

(defun tabi-nerd-icons--resolve (spec ctx)
  "Resolve icon SPEC for rendering context CTX."
  (cond
   ((stringp spec) spec)
   ((functionp spec) (funcall spec ctx))
   ((and (consp spec) (fboundp (car spec)) (stringp (cdr spec)))
    (funcall (car spec) (cdr spec)))))

;;;###autoload
(defun tabi-nerd-icons-location (ctx)
  "Return a home or remote icon for CTX, falling back to Unicode."
  (if (tabi-nerd-icons--available-p ctx)
      (let* ((remote (plist-get ctx :host))
             (icon (tabi-nerd-icons--resolve
                    (if remote
                        tabi-nerd-icons-remote-icon
                      tabi-nerd-icons-local-icon)
                    ctx))
             (face (if remote
                       'tabi-nerd-icons-remote-face
                     'tabi-nerd-icons-local-face)))
        (if (and (stringp icon) (not (string-empty-p icon)))
            (tabi-nerd-icons--styled-copy icon face)
          (tabi-icon-unicode ctx)))
    (tabi-icon-unicode ctx)))

;;;###autoload
(defun tabi-nerd-icons-file-segment (ctx)
  "Return a passive file glyph for CTX, respecting `tabi-icon-dim'."
  (when-let* (((tabi-nerd-icons--available-p ctx))
              (buf (tabi-main-buffer ctx))
              (file (buffer-file-name buf))
              (icon (nerd-icons-icon-for-file (file-name-nondirectory file)))
              ((stringp icon)) ((not (string-empty-p icon))))
    ;; Core dims location icons in `tabi-segment-icon'. File glyphs are a
    ;; separate segment, so dim their private, already-styled copy here.
    (list :text (tabi--dim-icon
                 (tabi-nerd-icons--styled-copy icon 'tabi-nerd-icons-file-face)
                 ctx)
          :gap 1)))

(provide 'tabi-nerd-icons)
;;; tabi-nerd-icons.el ends here
