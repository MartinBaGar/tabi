;;; tabi-nerd-icons.el --- Optional location and file glyphs for tabi -*- lexical-binding: t; -*-

;;; Commentary:
;; Two independent choices: use `tabi-nerd-icons-location' as the icon
;; provider, and/or put `tabi-nerd-icons-file-segment' in `tabi-format'.
;; Loading this extension does not edit the layout or install any hooks.

;;; Code:
(require 'tabi)
(require 'nerd-icons nil t)             ; Optional; never load during render.
(declare-function nerd-icons-mdicon "ext:nerd-icons" (icon-name &rest args))
(declare-function nerd-icons-codicon "ext:nerd-icons" (icon-name &rest args))
(declare-function nerd-icons-icon-for-file "ext:nerd-icons" (file &rest args))

(defun tabi-nerd-icons--available-p (ctx)
  "Whether to render Nerd Font glyphs in CTX."
  (and (featurep 'nerd-icons) (display-graphic-p (plist-get ctx :frame))))

;;;###autoload
(defun tabi-nerd-icons-location (ctx)
  "Return a home or remote icon for CTX, falling back to Unicode."
  (if (tabi-nerd-icons--available-p ctx)
      (if (plist-get ctx :host)
          (nerd-icons-codicon "nf-cod-remote")
        (nerd-icons-mdicon "nf-md-home"))
    (tabi-icon-unicode ctx)))

;;;###autoload
(defun tabi-nerd-icons-file-segment (ctx)
  "Return a passive file-type glyph for CTX's main file buffer, or nil."
  (when-let* (((tabi-nerd-icons--available-p ctx))
              (buf (tabi-main-buffer ctx))
              (file (buffer-file-name buf))
              (icon (nerd-icons-icon-for-file (file-name-nondirectory file)))
              ((stringp icon)) ((not (string-empty-p icon))))
    (list :text (copy-sequence icon) :gap 1)))

(provide 'tabi-nerd-icons)
;;; tabi-nerd-icons.el ends here
