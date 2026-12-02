;;; tabi.el --- File and host icons for the Emacs tab bar -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: convenience, frames

;;; Commentary:
;; Tabi (TAB Identity) decorates existing tab names. It does not create
;; tabs, rename them, enable tab-bar-mode, or change buffer membership.
;; Install nerd-icons and its font for native file and mode icons. Without
;; nerd-icons, Tabi uses plain text symbols.
;;
;; Personal configuration (put this in init.el or an Org Lisp block):
;;
;;   (add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))
;;   (require 'tabi)                ; save this file as lisp/tabi.el
;;   (setq tabi-preset 'hybrid      ; file, host, or hybrid
;;         tabi-local-color "#82AAFF"
;;         tabi-remote-color "#FAB387"
;;         tabi-host-colors '(("remote1" . "#A6E3A1")
;;                            ("remote2" . "#CBA6F7"))
;;         tabi-inactive-fade 0.5)
;;   (tabi-mode 1)
;;
;; In hybrid, local files keep their native colours; local-color is used
;; for the home icon in host mode. Try M-x tabi-select-preset to compare.
;; With stock tab-bar, buffer-following names already work. Keep your own
;; naming function if you prefer project names or remote:host:leaf names.
;; In your existing my/tab-format, turn OFF its own icon first:
;;   (setq my/tab-icon-function nil)
;; Tabi runs after ordinary content decorators and before the stock face
;; step. Keep tab-bar-tab-name-format-default as the outer formatter.

;;; Code:
(require 'tab-bar)
(require 'cl-lib)
(require 'color)
(require 'seq)
(declare-function nerd-icons-icon-for-buffer "nerd-icons" (&rest args))
(declare-function nerd-icons-mdicon "nerd-icons" (name &rest args))
(declare-function nerd-icons-codicon "nerd-icons" (name &rest args))

(defgroup tabi nil "File and host icons on the tab bar." :group 'tab-bar)

(defcustom tabi-preset 'hybrid
  "Which identity to display. File uses the buffer's file or major-mode
icon everywhere. Host uses a home or remote icon. Hybrid uses file
icons locally and host icons remotely."
  :type '(choice (const file) (const host) (const hybrid)) :group 'tabi)

(defcustom tabi-local-color 'link
  "Home icon colour: a colour string or the foreground of a face."
  :type '(choice color face) :group 'tabi)
(defcustom tabi-remote-color 'warning
  "Default remote icon colour for hosts not in `tabi-host-colors'."
  :type '(choice color face) :group 'tabi)
(defcustom tabi-host-colors nil
  "Exact host names and their icon colours. Host matching ignores case."
  :type '(alist :key-type string :value-type (choice color face)) :group 'tabi)
(defcustom tabi-inactive-fade 0.5
  "Fraction to blend inactive icon colours toward the tab background.
Zero keeps the original colour; one uses the background colour."
  :type 'number :group 'tabi)
(defcustom tabi-icon-gap " "
  "Text between the icon and tab name. Plain spaces are recommended."
  :type 'string :group 'tabi)

(defun tabi--buffer (tab)
  "Return TAB's live selected buffer, if known."
  (if (eq (car tab) 'current-tab)
      (window-buffer (or (minibuffer-selected-window)
                         (and (window-minibuffer-p) (get-mru-window))
                         (selected-window)))
    (let ((marker (alist-get 'wc-point tab)))
      (and (markerp marker) (marker-buffer marker)))))

(defun tabi--host (tab buffer)
  "Respect an encoded workspace host, else use BUFFER's directory."
  (let ((name (alist-get 'name tab)))
    (cond ((and (stringp name) (string-match "\\`remote:\\([^:]+\\):" name))
           (match-string 1 name))
          ((buffer-live-p buffer)
           (with-current-buffer buffer (file-remote-p default-directory 'host))))))

(defun tabi--foreground (spec)
  "Resolve an icon colour from a string, face, face plist or face list."
  (cond ((stringp spec) spec)
        ((null spec) nil)
        ((and (symbolp spec) (facep spec))
         (let ((c (face-attribute spec :foreground nil t)))
           (and (stringp c) c)))
        ((and (consp spec) (keywordp (car spec)))
         (let ((c (plist-get spec :foreground)))
           (if (stringp c) c (tabi--foreground (plist-get spec :inherit)))))
        ((consp spec) (seq-some #'tabi--foreground spec))))

(defun tabi--fade (fg bg)
  "Blend FG toward BG, preserving FG when a colour cannot be resolved."
  (let ((k (max 0.0 (min 1.0 tabi-inactive-fade))))
    (or (and (> k 0) (stringp fg) (stringp bg)
             (let ((a (color-name-to-rgb fg)) (b (color-name-to-rgb bg)))
               (when (and a b)
                 (apply #'color-rgb-to-hex
                        (append (cl-mapcar (lambda (x y) (+ (* (- 1 k) x) (* k y))) a b)
                                '(2))))))
        fg)))

(defun tabi--format (name tab _index)
  "Decorate NAME without modifying TAB or changing its stored name."
  (save-match-data
    (let* ((buf (tabi--buffer tab))
           (host (unless (eq tabi-preset 'file) (tabi--host tab buf)))
           (filep (or (eq tabi-preset 'file) (and (eq tabi-preset 'hybrid) (not host))))
           (raw (cond (filep (if (and (buffer-live-p buf) (fboundp 'nerd-icons-icon-for-buffer))
                                 (with-current-buffer buf (nerd-icons-icon-for-buffer)) "◇"))
                      (host (if (fboundp 'nerd-icons-codicon)
                                (nerd-icons-codicon "nf-cod-remote") "⇄"))
                      (t (if (fboundp 'nerd-icons-mdicon) (nerd-icons-mdicon "nf-md-home") "⌂")))))
      (if (not (and (stringp raw) (> (length raw) 0))) name
        (let* ((icon (copy-sequence raw))
               (face (funcall tab-bar-tab-face-function tab))
               (chosen (cond (filep (get-text-property 0 'face icon))
                             (host (or (cdr (assoc-string host tabi-host-colors t)) tabi-remote-color))
                             (t tabi-local-color)))
               (fg (or (tabi--foreground chosen) (tabi--foreground face)
                       (face-foreground 'default)))
               (bg (and (facep face) (face-background face nil t)))
               (color (if (eq (car tab) 'current-tab) fg
                        (tabi--fade fg (or bg (face-background 'default))))))
          ;; Do not mutate a string cached by nerd-icons. Keep its font
          ;; and colour information but do not shift its underline.
          (remove-text-properties 0 (length icon) '(display nil) icon)
          (when (stringp color)
            (add-face-text-property 0 (length icon) (list :foreground color) nil icon))
          (concat icon tabi-icon-gap name))))))

;;;###autoload
(defun tabi-select-preset (preset)
  "Choose PRESET for this session and refresh the bar."
  (interactive (list (intern (completing-read "Tab identity: " '("file" "host" "hybrid") nil t))))
  (setq tabi-preset preset)
  (force-mode-line-update t))

;;;###autoload
(define-minor-mode tabi-mode
  "Show file and host icons without taking ownership of tab-bar-mode."
  :global t :group 'tabi
  ;; Insert just before the stock hint/close/face steps where possible.
  ;; Do not replace the pipeline or overwrite later edits when disabling.
  (if tabi-mode
      (progn
        (require 'nerd-icons nil t)
        (unless (memq #'tabi--format tab-bar-tab-name-format-functions)
          (let* ((fs tab-bar-tab-name-format-functions)
                 (pos (or (cl-position-if
                           (lambda (f) (memq f '(tab-bar-tab-name-format-hints
                                                 tab-bar-tab-name-format-close-button
                                                 tab-bar-tab-name-format-face
                                                 tab-bar-tab-name-format-mouse-face))) fs)
                          (length fs))))
            (setq tab-bar-tab-name-format-functions
                  (append (seq-take fs pos) (list #'tabi--format) (nthcdr pos fs))))))
    (setq tab-bar-tab-name-format-functions
          (remq #'tabi--format tab-bar-tab-name-format-functions)))
  (force-mode-line-update t))

(provide 'tabi)
;;; tabi.el ends here
