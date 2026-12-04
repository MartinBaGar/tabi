;;; tabi-dirty.el --- Unsaved-file indicator segment for tabi -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: mabagar
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: frames, convenience, tab-bar
;; URL: https://github.com/mabagar/tabi

;;; Commentary:

;; `tabi-dirty' is an opt-in extension for `tabi' that displays an
;; unsaved-changes indicator in each tab, italicizes tab labels when
;; modified buffers are hidden, and supports click-to-jump (`mouse-1')
;; and save-all (`mouse-3') actions.
;;
;; Enable with `M-x tabi-dirty-mode' or `(tabi-dirty-mode 1)'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'tabi)

;;;; Customization

(defgroup tabi-dirty nil
  "Unsaved-file indicator segment for `tabi'."
  :group 'tabi
  :prefix "tabi-dirty-")

(defcustom tabi-dirty-string "●"
  "Unsaved-changes indicator string (supports propertized `nerd-icons' strings)."
  :type 'string
  :group 'tabi-dirty)

(defcustom tabi-dirty-edge 1.0
  "Spaces after the dirty indicator slot."
  :type 'number
  :group 'tabi-dirty)

(defcustom tabi-dirty-reserve nil
  "When non-nil, reserve the indicator's pixel width on clean tabs.
This prevents horizontal tab jitter when buffers are modified or saved."
  :type 'boolean
  :group 'tabi-dirty)

;;;; Faces

(defface tabi-dirty-label
  '((t :inherit warning :weight normal :slant italic))
  "Face applied to a tab label when all modified files in that tab are hidden."
  :group 'tabi-dirty)

(defface tabi-dirty
  '((t :inherit tabi-dirty-label :slant normal :height 0.8))
  "Face for the unsaved-changes indicator."
  :group 'tabi-dirty)

;;;; Internal Helpers

(defun tabi-dirty--buffers (ctx)
  "Return live, modified file-visiting buffers for tab CTX."
  (seq-filter (lambda (b)
                (and (buffer-live-p b)
                     (buffer-file-name b)
                     (buffer-modified-p b)))
              (tabi-buffers ctx)))

(defun tabi-dirty--shown-p (buf ctx)
  "Return non-nil if BUF is currently displayed in one of CTX's windows."
  (if (plist-get ctx :active)
      (get-buffer-window buf)
    (let ((shown (when-let* ((ws (alist-get 'ws (plist-get ctx :tab))))
                   (window-state-buffers ws))))
      (or (memq buf shown) (member (buffer-name buf) shown)))))

(defun tabi-dirty--label-face (ctx)
  "Return `tabi-dirty-label' when all modified buffers in CTX are hidden."
  (when-let* ((dirty (tabi-dirty--buffers ctx))
              ((not (seq-some (lambda (b) (tabi-dirty--shown-p b ctx)) dirty))))
    'tabi-dirty-label))

(defun tabi-dirty--indicator ()
  "Return a propertized copy of `tabi-dirty-string' preserving font families."
  (let ((dot (copy-sequence tabi-dirty-string)))
    (when (> (length dot) 0)
      (add-face-text-property 0 (length dot) 'tabi-dirty t dot))
    dot))

(defun tabi-dirty--jump (ctx)
  "Select CTX's tab and focus its first modified buffer."
  (when-let* ((buf (car (tabi-dirty--buffers ctx))))
    (tabi-select-tab ctx)
    (if-let* ((win (get-buffer-window buf)))
        (select-window win)
      (switch-to-buffer buf))))

(defun tabi-dirty--save-all (ctx)
  "Save all modified file-visiting buffers in CTX's tab."
  (let ((saved 0))
    (dolist (buf (tabi-dirty--buffers ctx))
      (with-current-buffer buf
        (save-buffer)
        (setq saved (1+ saved))))
    (when (> saved 0)
      (tabi-redraw)
      (message "Saved %d buffer%s in tab" saved (if (= saved 1) "" "s")))))

(defun tabi-dirty--on-change (&rest _)
  "Schedule a coalesced redraw when buffer modification or visibility changes."
  (tabi-schedule-redraw))

;;;; Public Segment

;;;###autoload
(defun tabi-dirty-segment (ctx)
  "Segment rendering an unsaved-file indicator for tab CTX."
  (when (and (stringp tabi-dirty-string) (> (length tabi-dirty-string) 0))
    (let ((dirty (tabi-dirty--buffers ctx))
          (dot (tabi-dirty--indicator)))
      (cond
       (dirty
        (list :text dot
              :gap tabi-dirty-edge
              :help (format "Modified: %s\nmouse-1: Jump to buffer\nmouse-3: Save all"
                            (mapconcat #'buffer-name dirty ", "))
              :on-click #'tabi-dirty--jump
              :mouse-3 #'tabi-dirty--save-all))
       (tabi-dirty-reserve
        (list :reserve dot
              :gap tabi-dirty-edge))
       (t nil)))))

;;;; Minor Mode

;;;###autoload
(define-minor-mode tabi-dirty-mode
  "Toggle the unsaved-file indicator segment in `tabi'."
  :global t
  :group 'tabi-dirty
  (if tabi-dirty-mode
      (progn
        (unless (memq #'tabi-dirty-segment tabi-format)
          (setq tabi-format (append tabi-format (list #'tabi-dirty-segment))))
        (add-hook 'tabi-label-face-functions #'tabi-dirty--label-face)
        (add-hook 'first-change-hook #'tabi-dirty--on-change)
        (add-hook 'after-save-hook #'tabi-dirty--on-change)
        (add-hook 'after-revert-hook #'tabi-dirty--on-change)
        (add-hook 'window-buffer-change-functions #'tabi-dirty--on-change)
        (tabi-redraw))
    (setq tabi-format (delq #'tabi-dirty-segment tabi-format))
    (remove-hook 'tabi-label-face-functions #'tabi-dirty--label-face)
    (remove-hook 'first-change-hook #'tabi-dirty--on-change)
    (remove-hook 'after-save-hook #'tabi-dirty--on-change)
    (remove-hook 'after-revert-hook #'tabi-dirty--on-change)
    (remove-hook 'window-buffer-change-functions #'tabi-dirty--on-change)
    (tabi-redraw)))

(when (bound-and-true-p tabi-dirty-mode)
  (tabi-dirty-mode -1)
  (tabi-dirty-mode 1))

(provide 'tabi-dirty)
;;; tabi-dirty.el ends here
