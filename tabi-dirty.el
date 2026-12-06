;;; Commentary:  -*- lexical-binding: t; -*-
;; Put `tabi-dirty-segment' in `tabi-format' where the dot should appear,
;; then enable `tabi-dirty-mode'.  Neither enabling nor disabling changes
;; the user's segment order.  A file displayed in two tabs marks both.

;;; Code:
(require 'seq)
(require 'tabi)

;;;###autoload
(define-minor-mode tabi-dirty-mode
  "Show the configured dirty segment when rendering tabi captions."
  :global t :group 'tabi
  (when tabi-mode (force-mode-line-update t)))

;;;###autoload
(defun tabi-dirty--modified-file-p (buf)
  "Return non-nil for a live, modified, file-visiting BUF."
  (and (buffer-live-p buf) (buffer-file-name buf) (buffer-modified-p buf)))

(defun tabi-dirty--jump (ctx)
  "Focus the first currently displayed dirty file in CTX."
  (when (and tabi-mode
             tabi-dirty-mode
             (eq (selected-frame) (plist-get ctx :frame)))
    (when-let* ((buf (seq-find #'tabi-dirty--modified-file-p
                               (tabi-visible-buffers ctx))))
      (unless (plist-get ctx :active)
        (tab-bar-select-tab (plist-get ctx :index)))
      (when-let* (((tabi-dirty--modified-file-p buf))
                  (win (get-buffer-window buf (plist-get ctx :frame))))
        (select-window win)))))

;;;###autoload
(defun tabi-dirty-segment (ctx)
  "Return a dirty indicator with an optional focus action for CTX."
  (when tabi-dirty-mode
    (when-let* ((dirty
                 (seq-filter #'tabi-dirty--modified-file-p
                             (tabi-visible-buffers ctx))))
      (list :text (propertize "●" 'face 'warning)
            :gap 1
            :help (concat
                   "Modified: "
                   (mapconcat #'buffer-name dirty ", ")
                   "\nClick: focus first modified file")
            :mouse-face 'highlight
            :on-click #'tabi-dirty--jump))))

(provide 'tabi-dirty)
;;; tabi-dirty.el ends here
