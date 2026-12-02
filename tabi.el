;;; tabi.el --- Clean, opinionated UI for tab-bar-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: User
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: frames, convenience, tab-bar
;; URL: https://github.com/example/tabi

;;; Commentary:

;; `tabi' provides a clean, customizable visual layer for Emacs's built-in
;; `tab-bar-mode':
;;
;; - Rule-based or buffer-derived icons (with optional `nerd-icons' support
;;   and automatic inactive tab dimming).
;; - Remote TRAMP host badges extracted from `remote:HOST:LABEL' tab names,
;;   preserving host metadata across `tab-rename'.
;; - Fixed-width unsaved-buffer indicators (preventing tab jitter) and
;;   italicized labels when modified buffers in a tab are hidden.
;; - Continuous active-tab underline synchronized with your active theme.
;;
;; Enable with `M-x tabi-mode' or `(tabi-mode 1)'.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'seq)
(require 'subr-x)
(require 'tab-bar)

(declare-function nerd-icons-mdicon "ext:nerd-icons")
(declare-function nerd-icons-codicon "ext:nerd-icons")
(declare-function nerd-icons-icon-for-buffer "ext:nerd-icons")

;;;; Customization

(defgroup tabi nil
  "Clean visual appearance for `tab-bar-mode'."
  :group 'tab-bar
  :prefix "tabi-")

(defcustom tabi-icon-function #'tabi-icon-from-rules
  "Function of TAB and HOST returning an icon, or nil to hide icons.
The return value may be a string or a cons cell (ICON . COLOR)."
  :type '(choice (const :tag "Host rules" tabi-icon-from-rules)
                 (const :tag "Buffer's file/mode icon" tabi-icon-from-buffer)
                 (const :tag "No icons" nil)
                 function)
  :group 'tabi)

(defcustom tabi-icons
  '((local  . (tabi-icon-home . nil))
    (remote . (tabi-icon-remote . nil)))
  "Icon rules alist.
Keys are `local', `remote' (fallback), or host regexps.  The first
matching regexp wins.  Values are (ICON . COLOR): ICON is a string
or a function of TAB; COLOR is a hex colour, face, or nil to keep
the icon's native colour."
  :type '(alist :key-type (choice (const local) (const remote) regexp)
                :value-type (cons (choice string function)
                                  (choice (const nil) string face)))
  :group 'tabi)

(defcustom tabi-icon-dim 0.5
  "Fraction to fade inactive icon colours toward the background (0 to 1)."
  :type '(choice (const :tag "No fade" nil) number)
  :group 'tabi)

(defcustom tabi-underline-color "#D333AD"
  "Active underline colour, a face, or nil for the active label colour."
  :type '(choice (const nil) string face)
  :group 'tabi)

(defcustom tabi-padding-left 0
  "Spaces before tab content (floats allowed)."
  :type 'number
  :group 'tabi)

(defcustom tabi-padding-right 2
  "Spaces after the label (floats allowed)."
  :type 'number
  :group 'tabi)

(defcustom tabi-icon-gap 2.25
  "Spaces after the icon; fractional parts use shrunk spaces."
  :type 'number
  :group 'tabi)

(defcustom tabi-badge-gap 2.0
  "Spaces after the remote host badge."
  :type 'number
  :group 'tabi)

(defcustom tabi-dirty-string "●"
  "Unsaved-changes indicator string, or nil to hide its slot."
  :type '(choice (const nil) string)
  :group 'tabi)

(defcustom tabi-dirty-edge 1.0
  "Spaces after the dirty indicator slot."
  :type 'number
  :group 'tabi)

(defcustom tabi-tab-buffers-function #'tabi-default-tab-buffers
  "Function called with (TAB INDEX) returning buffers belonging to TAB.
INDEX is 1-based.  Used to detect unsaved file buffers per tab."
  :type 'function
  :group 'tabi)

(defcustom tabi-style-stock-faces t
  "When non-nil, strip boxes and overlines from stock `tab-bar' faces."
  :type 'boolean
  :group 'tabi)

;;;; Faces

(defface tabi-active
  '((t :inherit tab-bar-tab :box nil :overline nil :underline (:position t)
       :foreground "#D333AD" :weight semi-bold))
  "Face for the active tab."
  :group 'tabi)

(defface tabi-inactive
  '((t :inherit tab-bar-tab-inactive :box nil :overline nil :underline nil
       :weight semi-bold))
  "Face for inactive tabs."
  :group 'tabi)

(defface tabi-hover
  '((t :inherit highlight :box nil :overline nil))
  "Face for a tab under the mouse pointer."
  :group 'tabi)

(defface tabi-icon
  '((t :height 1.0))
  "Base face for tab icons."
  :group 'tabi)

(defface tabi-badge
  '((t :height 0.6))
  "Face for remote host badges."
  :group 'tabi)

(defface tabi-dirty-label
  '((t :inherit warning :weight normal :slant italic))
  "Face for a tab label when all modified files in that tab are hidden."
  :group 'tabi)

(defface tabi-dirty
  '((t :inherit tabi-dirty-label :slant normal :height 0.8))
  "Face for the unsaved-changes indicator."
  :group 'tabi)

;;;; Constants & Internal Helpers

(defconst tabi--remote-name-re "\\`remote:\\([^:]*\\):\\(.*\\)\\'"
  "Regexp matching encoded remote tab names `remote:HOST:LABEL'.")

(defvar tabi--saved-settings nil
  "Saved `tab-bar' settings restored when `tabi-mode' is disabled.")

(defun tabi--main-buffer (tab)
  "Return the selected window's buffer for TAB, when still available."
  (if (eq (car tab) 'current-tab)
      (window-buffer (or (minibuffer-selected-window)
                         (and (window-minibuffer-p) (get-mru-window))
                         (selected-window)))
    (let ((marker (alist-get 'wc-point tab)))
      (and (markerp marker) (marker-buffer marker)))))

(defun tabi-default-tab-buffers (tab _i)
  "Default buffer collector for TAB: visible window buffers on `current-tab'."
  (when (eq (car tab) 'current-tab)
    (mapcar #'window-buffer (window-list))))

(defun tabi--buffers (tab i)
  "Return buffers associated with TAB (1-based index I)."
  (funcall tabi-tab-buffers-function tab i))

(defun tabi--dirty-buffers (tab i)
  "Return live, modified file-visiting buffers in TAB (1-based index I)."
  (seq-filter (lambda (b)
                (and (buffer-live-p b)
                     (buffer-file-name b)
                     (buffer-modified-p b)))
              (tabi--buffers tab i)))

(defun tabi--shown-p (buf tab)
  "Return non-nil if BUF is currently displayed in one of TAB's windows."
  (if (eq (car tab) 'current-tab)
      (get-buffer-window buf)
    (let ((shown (when-let* ((ws (alist-get 'ws tab)))
                   (window-state-buffers ws))))
      (or (memq buf shown) (member (buffer-name buf) shown)))))

;;;; Public Tab Naming Helpers

;;;###autoload
(defun tabi-name-from-buffer ()
  "Name the tab after its selected buffer, encoding remote TRAMP hosts."
  (with-current-buffer (tabi--main-buffer '(current-tab))
    (if-let* ((host (file-remote-p default-directory 'host)))
        (format "remote:%s:%s" host (buffer-name))
      (buffer-name))))

;;;###autoload
(defun tabi-dynamic-name ()
  "Name the tab after its local project/directory or remote host and directory."
  (let* ((dir default-directory)
         (host (file-remote-p dir 'host))
         (project (unless host (project-current nil dir)))
         (root (cond (host (file-remote-p dir 'localname))
                     (project (project-root project))
                     (t dir)))
         (leaf (file-name-nondirectory (directory-file-name root)))
         (label (if (string-empty-p leaf) "~" leaf)))
    (if host (format "remote:%s:%s" host label) label)))

(defun tabi--preserve-remote-tag (orig name &optional number)
  "Preserve a tab's `remote:HOST:' prefix across `tab-bar-rename-tab'."
  (let* ((tabs (funcall tab-bar-tabs-function))
         (target (if (and (integerp number) (> number 0))
                     (nth (1- (min number (length tabs))) tabs)
                   (assq 'current-tab tabs)))
         (old (alist-get 'name target))
         (host (and old (save-match-data
                          (when (string-match tabi--remote-name-re old)
                            (match-string 1 old))))))
    (funcall orig
             (if (and host
                      (not (string-empty-p name))
                      (not (string-prefix-p "remote:" name)))
                 (format "remote:%s:%s" host name)
               name)
             number)))

;;;; Public Icon Providers

;;;###autoload
(defun tabi-icon-home (_tab)
  "Return a local home icon string."
  (if (fboundp 'nerd-icons-mdicon)
      (nerd-icons-mdicon "nf-md-home")
    "⌂"))

;;;###autoload
(defun tabi-icon-remote (_tab)
  "Return a remote connection icon string."
  (if (fboundp 'nerd-icons-codicon)
      (nerd-icons-codicon "nf-cod-remote")
    "⇄"))

;;;###autoload
(defun tabi-icon-from-buffer (tab &optional _host)
  "Return the `nerd-icons' icon for TAB's main buffer."
  (when-let* (((fboundp 'nerd-icons-icon-for-buffer))
              (buf (tabi--main-buffer tab)))
    (with-current-buffer buf
      (let ((icon (nerd-icons-icon-for-buffer)))
        (and (stringp icon) icon)))))

;;;###autoload
(defun tabi-icon-from-rules (tab host)
  "Select an icon (and optional colour) for TAB and HOST from `tabi-icons'."
  (let* ((entry (if host
                    (or (seq-find (lambda (item)
                                    (and (stringp (car item))
                                         (string-match-p (car item) host)))
                                  tabi-icons)
                        (assq 'remote tabi-icons))
                  (assq 'local tabi-icons)))
         (rule (cdr entry))
         (source (car rule))
         (icon (if (functionp source) (funcall source tab) source)))
    (when (and (stringp icon) (not (string-empty-p icon)))
      (if (cdr rule) (cons icon (cdr rule)) icon))))

;;;; Colours, Faces & Spacing

(defun tabi--default-spec (face spec)
  "Set FACE's default spec to SPEC and recalculate it."
  (put face 'face-defface-spec spec)
  (custom-theme-recalc-face face))

(defun tabi--apply-stock-face-defaults ()
  "Remove boxes and overlines from stock `tab-bar' faces."
  (tabi--default-spec 'tab-bar
                      '((t :inherit (variable-pitch mode-line-inactive)
                           :box nil :overline nil :underline nil)))
  (tabi--default-spec 'tab-bar-tab
                      '((t :inherit (variable-pitch default) :box nil :overline nil)))
  (tabi--default-spec 'tab-bar-tab-inactive
                      '((t :inherit (shadow tab-bar) :box nil :overline nil :underline nil)))
  (tabi--default-spec 'tab-bar-tab-highlight
                      '((t :inherit highlight :box nil :overline nil))))

(defun tabi--face-color (face attribute)
  "Return string colour for ATTRIBUTE on FACE, or nil."
  (let ((value (face-attribute face attribute nil t)))
    (and (stringp value) value)))

;;;###autoload
(defun tabi-refresh-faces (&rest _)
  "Resolve the shared active underline colour after a theme change."
  (interactive)
  (let* ((source (or tabi-underline-color 'tabi-active))
         (color (if (stringp source) source (tabi--face-color source :foreground))))
    (set-face-attribute 'tabi-active nil :underline
                        (if color `(:color ,color :position t) '(:position t)))))

(defun tabi--underline-face (tab)
  "Return anonymous underline face plist if TAB is active, else nil."
  (when (eq (car tab) 'current-tab)
    (let ((ul (face-attribute 'tabi-active :underline nil t)))
      (and ul (not (eq ul 'unspecified)) (list :underline ul)))))

(defun tabi--rgb (color)
  "Return normalized (R G B) list in [0.0, 1.0] for COLOR."
  (when-let* ((values (and color (or (color-values-from-color-spec color)
                                     (color-values color)))))
    (mapcar (lambda (n) (/ n 65535.0)) values)))

(defun tabi--blend (fg bg amount)
  "Blend FG toward BG by AMOUNT (0.0 to 1.0) and return a hex colour."
  (when-let* ((a (tabi--rgb fg)) (b (tabi--rgb bg)))
    (let ((k (max 0 (min 1 amount))))
      (apply #'color-rgb-to-hex
             (append (cl-mapcar (lambda (x y) (+ (* x (- 1 k)) (* y k))) a b)
                     '(2))))))

(defun tabi--spec-color (spec)
  "Extract a foreground colour string from face SPEC."
  (cond ((null spec) nil)
        ((stringp spec) spec)
        ((symbolp spec) (and (facep spec) (tabi--face-color spec :foreground)))
        ((keywordp (car-safe spec))
         (let ((fg (plist-get spec :foreground)))
           (if (stringp fg) fg (tabi--spec-color (plist-get spec :inherit)))))
        ((consp spec) (seq-some #'tabi--spec-color spec))))

(defun tabi--icon (icon tab)
  "Propertize ICON for TAB with colour, optional inactive dimming, and underline."
  (let ((raw (if (consp icon) (car icon) icon)))
    (when (and (stringp raw) (> (length raw) 0))
      (let* ((str (copy-sequence raw))
             (len (length str))
             (fg (or (and (consp icon) (tabi--spec-color (cdr icon)))
                     (tabi--spec-color (get-text-property 0 'face str))
                     (tabi--face-color 'tabi-icon :foreground)))
             (bg (or (tabi--face-color 'tabi-inactive :background)
                     (tabi--face-color 'default :background)))
             (color (if (and fg tabi-icon-dim (not (eq (car tab) 'current-tab)))
                        (or (tabi--blend fg bg tabi-icon-dim) fg)
                      fg))
             (ul (tabi--underline-face tab)))
        (add-face-text-property 0 len 'tabi-icon nil str)
        (when color (add-face-text-property 0 len (list :foreground color) nil str))
        (when ul (add-face-text-property 0 len ul nil str))
        str))))

(defun tabi--space (width)
  "Return WIDTH character widths of space, using a scaled space for fractions."
  (let* ((width (max 0 width))
         (whole (floor width))
         (frac (- width whole)))
    (concat (make-string whole ?\s)
            (when (> frac 0.01)
              (propertize " " 'face `(:height ,frac))))))

;;;; Rendering & Tooltips

(defun tabi-tab-face (tab)
  "Return `tabi-active' or `tabi-inactive' for TAB."
  (if (eq (car tab) 'current-tab) 'tabi-active 'tabi-inactive))

(defun tabi--dirty-slot (on tab)
  "Return the dirty indicator when ON, else pixel-matched whitespace."
  (let ((dot (propertize tabi-dirty-string 'face
                         (delq nil (list (tabi--underline-face tab)
                                         'tabi-dirty
                                         (tabi-tab-face tab))))))
    (if on
        dot
      (tabi--space (/ (float (string-pixel-width dot))
                      (max 1 (string-pixel-width
                              (propertize " " 'face (tabi-tab-face tab)))))))))

(defun tabi-help-text (tab i)
  "Tooltip text for TAB (1-based index I), listing modified buffers."
  (let ((names (mapcar #'buffer-name (tabi--dirty-buffers tab i))))
    (concat (alist-get 'name tab)
            (when names (concat "\nModified: " (string-join names ", "))))))

(defun tabi-redraw ()
  "Force an immediate `tab-bar' redraw."
  (interactive)
  (force-mode-line-update t))

(defun tabi-format-tab (name tab i)
  "Format tab NAME for TAB (1-based index I) with icon, badge, and dirty slot."
  (let* ((parts (save-match-data
                  (when (string-match tabi--remote-name-re name)
                    (cons (match-string 1 name) (match-string 2 name)))))
         (host (car parts))
         (label (or (cdr parts) name))
         (icon (and tabi-icon-function
                    (tabi--icon (funcall tabi-icon-function tab host) tab)))
         (dirty (tabi--dirty-buffers tab i))
         (hidden (and dirty (not (seq-some (lambda (b) (tabi--shown-p b tab)) dirty)))))
    (propertize
     (concat (tabi--space tabi-padding-left)
             (when icon (concat icon (tabi--space tabi-icon-gap)))
             (when host (concat (propertize host 'face 'tabi-badge)
                                (tabi--space tabi-badge-gap)))
             (if hidden
                 (propertize label 'face (delq nil (list (tabi--underline-face tab)
                                                         'tabi-dirty-label)))
               label)
             (tabi--space tabi-padding-right)
             (when tabi-dirty-string
               (concat (tabi--dirty-slot dirty tab)
                       (tabi--space tabi-dirty-edge))))
     'mouse-face 'tabi-hover)))

;;;; Minor Mode

;;;###autoload
(define-minor-mode tabi-mode
  "Toggle clean icon, badge, and dirty-indicator rendering for `tab-bar-mode'."
  :global t
  :group 'tabi
  (if tabi-mode
      (progn
        (setq tabi--saved-settings
              (list (cons 'tab-bar-tab-face-function tab-bar-tab-face-function)
                    (cons 'tab-bar-tab-name-format-function tab-bar-tab-name-format-function)
                    (cons 'tab-bar-tab-name-format-functions (copy-sequence tab-bar-tab-name-format-functions))
                    (cons 'tab-bar-format-tab-help-text-function tab-bar-format-tab-help-text-function)
                    (cons 'tab-bar-auto-width tab-bar-auto-width)))
        (when tabi-style-stock-faces
          (tabi--apply-stock-face-defaults))
        (setq tab-bar-tab-face-function #'tabi-tab-face
              tab-bar-tab-name-format-function #'tab-bar-tab-name-format-default
              tab-bar-tab-name-format-functions
              '(tabi-format-tab
                tab-bar-tab-name-format-hints
                tab-bar-tab-name-format-close-button
                tab-bar-tab-name-format-face)
              tab-bar-format-tab-help-text-function #'tabi-help-text
              tab-bar-auto-width nil)
        (advice-add 'tab-bar-rename-tab :around #'tabi--preserve-remote-tag)
        (add-hook 'enable-theme-functions #'tabi-refresh-faces)
        (add-hook 'first-change-hook #'tabi-redraw)
        (add-hook 'after-save-hook #'tabi-redraw)
        (tabi-refresh-faces)
        (tabi-redraw))
    (advice-remove 'tab-bar-rename-tab #'tabi--preserve-remote-tag)
    (remove-hook 'enable-theme-functions #'tabi-refresh-faces)
    (remove-hook 'first-change-hook #'tabi-redraw)
    (remove-hook 'after-save-hook #'tabi-redraw)
    (dolist (entry tabi--saved-settings)
      (set (car entry) (cdr entry)))
    (setq tabi--saved-settings nil)
    (tabi-redraw)))

(provide 'tabi)
;;; tabi.el ends here
