;;; tabi-dirty.el --- Report modified files in a tabi workspace -*- lexical-binding: t; -*-

;;; Commentary:
;; Replace tabi-dirty.el with this file. Keep tabi-dirty-segment in
;; tabi-format and enable tabi-dirty-mode as before. No ui.org change needed.
;; With tabspaces enabled, hidden workspace members count too. Without it,
;; only displayed files count: a global buffer list is not a workspace.

;;; Code:
(require 'seq)
(require 'tabi)

(declare-function tabspaces--buffer-list "ext:tabspaces" (&optional frame tabnum))

(defcustom tabi-dirty-glyph "●"
  "Text shown when a tab contains a modified file according to the dirty policy.
Use a single glyph or a short string such as \"MOD\".  A propertized
string keeps its own face attributes.  An empty string hides the
indicator and its gap.  Changing this option does not change which
buffers count as dirty or what clicking the indicator does."
  :type 'string
  :group 'tabi)

(defface tabi-dirty-indicator '((t (:inherit warning)))
  "Fallback face for the dirty indicator body, excluding its gap."
  :group 'tabi)

(defcustom tabi-dirty-scope 'workspace
  "Which files can mark a tab dirty.
`workspace' includes hidden tabspaces members when available, in addition
 to displayed files. `visible' only counts files displayed in the layout."
  :type '(choice (const workspace) (const visible))
  :group 'tabi)

;;;###autoload
(define-minor-mode tabi-dirty-mode
  "Show modified files using `tabi-dirty-segment'."
  :global t :group 'tabi
  (when tabi-mode (force-mode-line-update t)))

(defun tabi-dirty--modified-file-p (buf)
  "Return non-nil if BUF is a live modified file-visiting buffer."
  (and (buffer-live-p buf) (buffer-file-name buf) (buffer-modified-p buf)))

(defun tabi-dirty--files (ctx)
  "Return distinct dirty files for CTX, visible files first."
  (let* ((frame (plist-get ctx :frame))
         (index (plist-get ctx :index))
         (visible (tabi-visible-buffers ctx))
         ;; Keep the optional, private tabspaces API isolated here. Its
         ;; current-tab query needs no index; saved tabs use zero-based indices.
         (members (when (and (eq tabi-dirty-scope 'workspace)
                             (bound-and-true-p tabspaces-mode)
                             (fboundp 'tabspaces--buffer-list)
                             (frame-live-p frame))
                    (cond ((plist-get ctx :active)
                           (tabspaces--buffer-list frame))
                          ((and (integerp index) (> index 0))
                           (tabspaces--buffer-list frame (1- index)))))))
    ;; Filter first; deduplicate only the private result, never membership lists.
    (delete-dups (seq-filter #'tabi-dirty--modified-file-p
                             (append visible members)))))

(defun tabi-dirty--jump (ctx)
  "Focus a dirty file in CTX, displaying a hidden member if necessary."
  (let ((frame (plist-get ctx :frame)))
    (when (and tabi-mode tabi-dirty-mode (eq frame (selected-frame)))
      ;; Resolve at release time, not render time. If everything was saved
      ;; or detached meanwhile, do not switch tabs.
      (when-let* ((buf (car (tabi-dirty--files ctx))))
        (unless (plist-get ctx :active)
          (tab-bar-select-tab (plist-get ctx :index)))
        (when (tabi-dirty--modified-file-p buf)
          (let ((win (get-buffer-window buf frame)))
            (if win (select-window win)
              (switch-to-buffer buf))))))))

;;;###autoload
(defun tabi-dirty-segment (ctx)
  "Return a dirty indicator and focus action for CTX, or nil."
  (when tabi-dirty-mode
    (when-let* ((dirty (tabi-dirty--files ctx)))
      (list :text (tabi-style-glyph tabi-dirty-glyph 'tabi-dirty-indicator)
            :gap 1
            :help (concat "Modified: " (mapconcat #'buffer-name dirty ", ")
                          "\nClick: focus first modified file")
            :mouse-face 'highlight
            :on-click #'tabi-dirty--jump))))

(provide 'tabi-dirty)
;;; tabi-dirty.el ends here
