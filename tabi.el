;;; tabi.el --- Composable, interactive UI for tab-bar-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: mabagar
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: frames, convenience, tab-bar
;; URL: https://github.com/mabagar/tabi

;;; Commentary:

;; `tabi' provides a clean, composable visual and interactive layer for
;; Emacs's built-in `tab-bar-mode':
;;
;; - Ordered segment pipeline (`tabi-format') driven by plain Elisp functions.
;; - Rule-based or buffer-derived icons with automatic inactive dimming.
;; - Remote TRAMP host badges extracted from `remote:HOST:LABEL' tab names,
;;   preserving host metadata across `tab-rename'.
;; - Per-segment hover tooltips (`:help'), hover highlights (`:mouse-face'),
;;   and click/wheel actions (`:on-click', `:mouse-2', `:mouse-3',
;;   `:wheel-up', `:wheel-down'), while preserving native `tab-bar' actions
;;   on non-interactive tab regions.
;; - Jitter-free width reservation (`:reserve') for toggleable indicators.
;; - Continuous active-tab underline synchronized with your active theme.
;;
;; Enable with `M-x tabi-mode' or `(tabi-mode 1)'.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'seq)
(require 'subr-x)
(require 'tab-bar)

(declare-function project-root "project" (project))
(declare-function nerd-icons-mdicon "ext:nerd-icons")
(declare-function nerd-icons-codicon "ext:nerd-icons")
(declare-function nerd-icons-icon-for-buffer "ext:nerd-icons")

;;;; Customization

(defgroup tabi nil
  "Clean, composable visual appearance for `tab-bar-mode'."
  :group 'tab-bar
  :prefix "tabi-")

(defcustom tabi-format
  '(tabi-segment-icon
    tabi-segment-badge
    tabi-segment-label)
  "Ordered list of segment functions or literal spacers rendered in each tab.
Each function is called with a context plist CTX and may return nil,
a string, or a segment plist."
  :type '(repeat (choice function string number))
  :group 'tabi)

(defcustom tabi-label-face-functions nil
  "Abnormal hook of functions called with (CTX) by `tabi-segment-label'.
Each function may return a face symbol, face plist, or list of faces
to merge onto the tab label, or nil."
  :type 'hook
  :group 'tabi)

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
  "Fraction to fade dimmed inactive segments toward the background (0 to 1)."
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
  "Spaces after tab content (floats allowed)."
  :type 'number
  :group 'tabi)

(defcustom tabi-icon-gap 2.25
  "Spaces after the icon when followed by another segment."
  :type 'number
  :group 'tabi)

(defcustom tabi-badge-gap 2.0
  "Spaces after the remote host badge when followed by another segment."
  :type 'number
  :group 'tabi)

(defcustom tabi-label-gap 1.5
  "Spaces after the tab label when followed by another segment."
  :type 'number
  :group 'tabi)

(defcustom tabi-tab-buffers-function #'tabi-default-tab-buffers
  "Function called with (TAB INDEX) returning buffers belonging to TAB.
INDEX is 1-based.  Used by `tabi-buffers' for extensions."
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
  "Face for a non-interactive tab region under the mouse pointer."
  :group 'tabi)

(defface tabi-segment-hover
  '((t :inherit highlight :box nil :overline nil))
  "Default hover face for interactive segments with click or wheel actions."
  :group 'tabi)

(defface tabi-icon
  '((t :height 1.0))
  "Base face for tab icons."
  :group 'tabi)

(defface tabi-badge
  '((t :height 0.6))
  "Face for remote host badges."
  :group 'tabi)

;;;; Constants & Internal State

(defconst tabi--remote-name-re "\\`remote:\\([^:]*\\):\\(.*\\)\\'"
  "Regexp matching encoded remote tab names `remote:HOST:LABEL'.")

(defconst tabi--stock-faces
  '(tab-bar tab-bar-tab tab-bar-tab-inactive tab-bar-tab-highlight)
  "Stock `tab-bar' faces styled when `tabi-style-stock-faces' is non-nil.")

(defvar tabi--saved-settings nil
  "Saved `tab-bar' settings restored when `tabi-mode' is disabled.")

(defvar tabi--hit-table (make-hash-table :test 'eq)
  "Map from `tab-bar-map' item key symbol to `(:ctx CTX :actions ACTIONS)'.")

(defvar tabi--press nil
  "Active pointer press plist `(:button N :key KEY :tab TAB-NUM)'.")

(defvar tabi--redraw-timer nil
  "Pending timer for `tabi-schedule-redraw'.")

;;;; Public Context & Extension API

(defun tabi-default-tab-buffers (tab _i)
  "Default buffer collector for TAB: buffers displayed in TAB's windows."
  (if (eq (car tab) 'current-tab)
      (mapcar #'window-buffer (window-list))
    (when-let* ((ws (alist-get 'ws tab)))
      (delq nil
            (mapcar (lambda (b) (if (bufferp b) b (get-buffer b)))
                    (window-state-buffers ws))))))

;;;###autoload
(defun tabi-buffers (ctx)
  "Return buffers belonging to the tab described by CTX."
  (funcall tabi-tab-buffers-function
           (plist-get ctx :tab)
           (plist-get ctx :index)))

;;;###autoload
(defun tabi-select-tab (ctx)
  "Switch focus to the tab described by CTX."
  (when-let* ((idx (plist-get ctx :index)))
    (tab-bar-select-tab idx)))

;;;###autoload
(defun tabi-redraw ()
  "Force an immediate `tab-bar' redraw."
  (interactive)
  (when (fboundp 'tab-bar--update-tab-bar-lines)
    (tab-bar--update-tab-bar-lines))
  (force-mode-line-update t))

;;;###autoload
(defun tabi-schedule-redraw (&optional delay)
  "Schedule a coalesced `tab-bar' redraw after DELAY seconds (default 0.05)."
  (when (timerp tabi--redraw-timer)
    (cancel-timer tabi--redraw-timer))
  (setq tabi--redraw-timer
        (run-with-timer (or delay 0.05) nil
                        (lambda ()
                          (setq tabi--redraw-timer nil)
                          (tabi-redraw)))))

;;;; Internal Tab Helpers

(defun tabi--main-buffer (tab)
  "Return the selected window's buffer for TAB, when still available."
  (if (eq (car tab) 'current-tab)
      (window-buffer (or (minibuffer-selected-window)
                         (and (window-minibuffer-p) (get-mru-window))
                         (selected-window)))
    (let ((marker (alist-get 'wc-point tab)))
      (and (markerp marker) (marker-buffer marker)))))

(defun tabi--make-context (name tab i)
  "Construct a read-only segment context plist from NAME, TAB, and 1-based I."
  (let ((parts (save-match-data
                 (when (string-match tabi--remote-name-re name)
                   (cons (match-string 1 name) (match-string 2 name))))))
    (list :tab tab
          :index i
          :active (eq (car tab) 'current-tab)
          :host (car parts)
          :label (or (cdr parts) name)
          :name name)))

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

(defun tabi--underline-face (active)
  "Return anonymous underline face plist if ACTIVE is non-nil, else nil."
  (when active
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

(defun tabi--space (width &optional active)
  "Return WIDTH character widths of space, styled with ACTIVE underline if any."
  (let* ((width (max 0 width))
         (whole (floor width))
         (frac (- width whole))
         (ul (tabi--underline-face active))
         (str (concat (make-string whole ?\s)
                      (when (> frac 0.01)
                        (propertize " " 'face `(:height ,frac))))))
    (when (and ul (> (length str) 0))
      (add-face-text-property 0 (length str) ul t str))
    str))

(defun tabi--reserve-space (sample tab active)
  "Return pixel-matched whitespace equal to SAMPLE's rendered width."
  (let* ((probe (copy-sequence sample))
         (base-face (tabi-tab-face tab)))
    (when (> (length probe) 0)
      (add-face-text-property 0 (length probe) base-face t probe))
    (let ((w (string-pixel-width probe))
          (s (max 1 (string-pixel-width (propertize " " 'face base-face)))))
      (tabi--space (/ (float w) s) active))))

;;;; Built-in Segments

(defun tabi-segment-icon (ctx)
  "Built-in segment rendering the tab's icon from `tabi-icon-function'."
  (when tabi-icon-function
    (let* ((tab (plist-get ctx :tab))
           (host (plist-get ctx :host))
           (res (funcall tabi-icon-function tab host))
           (raw (if (consp res) (car res) res))
           (fg (and (consp res) (tabi--spec-color (cdr res)))))
      (when (and (stringp raw) (> (length raw) 0))
        (let ((str (copy-sequence raw)))
          (add-face-text-property 0 (length str) 'tabi-icon t str)
          (when fg
            (add-face-text-property 0 (length str) (list :foreground fg) nil str))
          (list :text str
                :gap tabi-icon-gap
                :dim t))))))

(defun tabi-segment-badge (ctx)
  "Built-in segment rendering the remote TRAMP host badge."
  (when-let* ((host (plist-get ctx :host))
              ((not (string-empty-p host))))
    (list :text (propertize host 'face 'tabi-badge)
          :gap tabi-badge-gap)))

(defun tabi-segment-label (ctx)
  "Built-in segment rendering the tab label and `tabi-label-face-functions'."
  (let* ((label (copy-sequence (plist-get ctx :label)))
         (faces (delq nil
                      (mapcar (lambda (fn) (funcall fn ctx))
                              tabi-label-face-functions))))
    (when (and faces (> (length label) 0))
      (add-face-text-property 0 (length label) faces nil label))
    (list :text label
          :gap tabi-label-gap)))

;;;; Segment Engine & Tab Formatting

(defun tabi-tab-face (tab)
  "Return `tabi-active' or `tabi-inactive' for TAB."
  (if (eq (car tab) 'current-tab) 'tabi-active 'tabi-inactive))

(defun tabi-help-text (tab _i)
  "Default fallback tooltip text for TAB."
  (alist-get 'name tab))

(defun tabi--normalize-segment (entry ctx)
  "Evaluate segment ENTRY with CTX and return a normalized plist, or nil."
  (let ((raw (cond ((stringp entry) (list :text entry))
                   ((numberp entry) (list :text (tabi--space entry)))
                   ((functionp entry)
                    (let ((res (funcall entry ctx)))
                      (cond ((null res) nil)
                            ((stringp res) (list :text res))
                            ((consp res) res))))
                   (t nil))))
    (when raw
      (let ((text (plist-get raw :text))
            (reserve (plist-get raw :reserve)))
        (when (or (and (stringp text) (> (length text) 0))
                  (and (stringp reserve) (> (length reserve) 0)))
          raw)))))

(defun tabi--render-segment (spec ctx &optional has-next)
  "Render normalized segment SPEC for CTX.
When HAS-NEXT is non-nil, append SPEC's `:gap' spacing.
Return a cons `(TEXT . HIT-PLIST-OR-NIL)'."
  (let* ((tab (plist-get ctx :tab))
         (active (plist-get ctx :active))
         (ul (tabi--underline-face active))
         (reserve (plist-get spec :reserve))
         (body (if reserve
                   (tabi--reserve-space reserve tab active)
                 (copy-sequence (plist-get spec :text))))
         (len (length body))
         (actions (unless reserve
                    (list :on-click (plist-get spec :on-click)
                          :mouse-2 (plist-get spec :mouse-2)
                          :mouse-3 (plist-get spec :mouse-3)
                          :wheel-up (plist-get spec :wheel-up)
                          :wheel-down (plist-get spec :wheel-down))))
         (help (unless reserve (plist-get spec :help)))
         (interactive-p (or help (seq-some #'identity actions))))
    (when (and (not reserve) (> len 0))
      (when (and (plist-get spec :dim) tabi-icon-dim (not active))
        (let* ((fg (or (tabi--spec-color (get-text-property 0 'face body))
                       (tabi--face-color 'tabi-icon :foreground)
                       (tabi--face-color 'tabi-inactive :foreground)))
               (bg (or (tabi--face-color 'tabi-inactive :background)
                       (tabi--face-color 'default :background)))
               (dimmed (and fg bg (tabi--blend fg bg tabi-icon-dim))))
          (when dimmed
            (add-face-text-property 0 len (list :foreground dimmed) nil body))))
      (when ul
        (add-face-text-property 0 len ul t body))
      (when interactive-p
        (put-text-property 0 len 'mouse-face
                           (or (plist-get spec :mouse-face) 'tabi-segment-hover)
                           body)))
    (let* ((gap (plist-get spec :gap))
           (full (if (and has-next (numberp gap) (> gap 0))
                     (concat body (tabi--space gap active))
                   body)))
      (cons full
            (when interactive-p
              (list :ctx ctx
                    :help help
                    :actions actions))))))

(defun tabi--finalize-label (str tab)
  "Apply tab-level face and default hover highlight to STR for TAB."
  (when (> (length str) 0)
    (add-face-text-property 0 (length str) (tabi-tab-face tab) 'append str)
    (unless (get-text-property 0 'mouse-face str)
      (put-text-property 0 (length str) 'mouse-face 'tabi-hover str)))
  str)

(defun tabi--make-menu-item (key label tab i &optional help interactive-p)
  "Build a `tab-bar-map' menu-item entry for KEY, LABEL, TAB, and 1-based I."
  (let ((resolved-help
         (cond ((functionp help) (funcall help tab))
               ((stringp help) help)
               ((functionp tab-bar-format-tab-help-text-function)
                (funcall tab-bar-format-tab-help-text-function tab i))
               (t (alist-get 'name tab)))))
    `(,key menu-item ,(tabi--finalize-label label tab)
           ,(if interactive-p
                #'tabi--segment-command
              `(lambda () (interactive) (tab-bar-select-tab ,i)))
           :help ,resolved-help)))

(defun tabi-format-tab (name tab i)
  "Format tab NAME for TAB (1-based index I) as a single string."
  (let* ((ctx (tabi--make-context name tab i))
         (active (plist-get ctx :active))
         (specs (delq nil
                      (mapcar (lambda (entry)
                                (tabi--normalize-segment entry ctx))
                              tabi-format)))
         (parts (cl-loop for (spec . rest) on specs
                         collect (car (tabi--render-segment spec ctx rest)))))
    (tabi--finalize-label
     (concat (tabi--space tabi-padding-left active)
             (apply #'concat parts)
             (tabi--space tabi-padding-right active))
     tab)))

(defun tabi--format-tab-items (tab i)
  "Build `tab-bar-map' menu-item entries for TAB (1-based index I)."
  (let* ((raw-name (alist-get 'name tab))
         (ctx (tabi--make-context raw-name tab i))
         (active (plist-get ctx :active))
         (base-key (if active 'current-tab (intern (format "tab-%d" i))))
         (specs (delq nil
                      (mapcar (lambda (entry)
                                (tabi--normalize-segment entry ctx))
                              tabi-format)))
         (items nil)
         (acc (tabi--space tabi-padding-left active))
         (seg-idx 0)
         (has-primary nil))
    (cl-loop for (spec . rest) on specs do
             (let* ((rendered (tabi--render-segment spec ctx rest))
                    (text (car rendered))
                    (hit (cdr rendered)))
               (if (not hit)
                   (setq acc (concat acc text))
                 (when (> (length acc) 0)
                   (let ((k (if has-primary
                                (intern (format "tab-%d-seg-%d" i seg-idx))
                              base-key)))
                     (setq has-primary t
                           seg-idx (1+ seg-idx))
                     (push (tabi--make-menu-item k acc tab i nil nil) items)
                     (setq acc "")))
                 (let ((k (if has-primary
                              (intern (format "tab-%d-seg-%d" i seg-idx))
                            base-key)))
                   (setq has-primary t
                         seg-idx (1+ seg-idx))
                   (puthash k hit tabi--hit-table)
                   (push (tabi--make-menu-item k text tab i (plist-get hit :help) t) items)))))
    (setq acc (concat acc (tabi--space tabi-padding-right active)))
    (when (or (> (length acc) 0) (not has-primary))
      (let ((k (if has-primary
                   (intern (format "tab-%d-seg-%d" i seg-idx))
                 base-key)))
        (push (tabi--make-menu-item k acc tab i nil nil) items)))
    (let ((sep (when (> i 1)
                 (let ((s (or tab-bar-separator " ")))
                   (when (and (stringp s) (> (length s) 0))
                     `((,(intern (format "sep-%d" i)) menu-item ,s ignore)))))))
      (append sep (nreverse items)))))

(defun tabi-format-tabs ()
  "Produce interactive segment `menu-item's for all tabs in `tab-bar-format'."
  (clrhash tabi--hit-table)
  (let ((i 0))
    (mapcan (lambda (tab)
              (setq i (1+ i))
              (tabi--format-tab-items tab i))
            (funcall tab-bar-tabs-function))))

;;;; Pointer Hit-Testing & Dispatch

(defun tabi--segment-command ()
  "Placeholder command for interactive `tabi' `menu-item' segments."
  (interactive))

(defun tabi--key-at (position)
  "Return the `tab-bar-map' item key symbol at event POSITION, or nil."
  (when-let* ((item (tab-bar--event-to-item position)))
    (car item)))

(defun tabi--strip-segment-suffix (orig key)
  "Allow `tab-bar--key-to-number' to recognize `tab-N-seg-M' keys."
  (if (and (symbolp key)
           (string-match "\\`\\(tab-[0-9]+\\)-seg-[0-9]+\\'" (symbol-name key)))
      (funcall orig (intern (match-string 1 (symbol-name key))))
    (funcall orig key)))

(defun tabi--around-mouse-down-1 (orig event)
  "Record pressed segment or tab on `down-mouse-1' for button-release dispatch."
  (let* ((key (tabi--key-at (event-start event)))
         (hit (and key (gethash key tabi--hit-table)))
         (fn (plist-get (plist-get hit :actions) :on-click))
         (tab-num (and key (tab-bar--key-to-number key))))
    (cond
     (fn
      (setq tabi--press (list :button 1 :key key :tab tab-num)))
     ((integerp tab-num)
      (setq tabi--press (list :button 1 :tab tab-num)))
     (t
      (setq tabi--press nil)
      (funcall orig event)))))

(defun tabi--around-mouse-1 (orig event)
  "Dispatch `:on-click' or select pressed tab on button release."
  (if (eql (plist-get tabi--press :button) 1)
      (let* ((press tabi--press)
             (pending-key (plist-get press :key))
             (pending-tab (plist-get press :tab))
             (rel-key (or (tabi--key-at (event-end event))
                          (tabi--key-at (event-start event))))
             (rel-tab (and rel-key (tab-bar--key-to-number rel-key))))
        (setq tabi--press nil)
        (cond
         (pending-key
          (when (eq rel-key pending-key)
            (when-let* ((hit (gethash pending-key tabi--hit-table))
                        (fn (plist-get (plist-get hit :actions) :on-click)))
              (funcall fn (plist-get hit :ctx)))))
         ((or (null rel-tab) (eql rel-tab pending-tab))
          (tab-bar-select-tab pending-tab))
         (t
          (funcall orig event))))
    (funcall orig event)))

(defun tabi--around-mouse-2 (orig event)
  "Dispatch `:mouse-2' on interactive segments, else call ORIG."
  (let* ((key (tabi--key-at (event-start event)))
         (hit (and key (gethash key tabi--hit-table)))
         (fn (plist-get (plist-get hit :actions) :mouse-2)))
    (if fn
        (funcall fn (plist-get hit :ctx))
      (funcall orig event))))

(defun tabi--around-mouse-down-3 (orig event)
  "Defer `:mouse-3' until button release when pressing an interactive segment."
  (let* ((key (tabi--key-at (event-start event)))
         (hit (and key (gethash key tabi--hit-table)))
         (fn (plist-get (plist-get hit :actions) :mouse-3)))
    (if fn
        (setq tabi--press (list :button 3 :key key))
      (setq tabi--press nil)
      (funcall orig event))))

(defun tabi--mouse-3 (event)
  "Trigger `:mouse-3' on release if released on the pressed segment."
  (interactive "e")
  (if (eql (plist-get tabi--press :button) 3)
      (let* ((pending-key (plist-get tabi--press :key))
             (rel-key (or (tabi--key-at (event-end event))
                          (tabi--key-at (event-start event)))))
        (setq tabi--press nil)
        (when (eq rel-key pending-key)
          (when-let* ((hit (gethash pending-key tabi--hit-table))
                      (fn (plist-get (plist-get hit :actions) :mouse-3)))
            (funcall fn (plist-get hit :ctx)))))
    (let ((fallback (alist-get 'mouse-3-binding tabi--saved-settings)))
      (when (commandp fallback)
        (call-interactively fallback)))))

(defun tabi--mouse-wheel-up (event)
  "Dispatch `:wheel-up' on interactive segments, else delegate to prior binding."
  (interactive "e")
  (let* ((key (tabi--key-at (event-start event)))
         (hit (and key (gethash key tabi--hit-table)))
         (fn (plist-get (plist-get hit :actions) :wheel-up))
         (fallback (alist-get 'wheel-up-binding tabi--saved-settings)))
    (cond (fn (funcall fn (plist-get hit :ctx)))
          ((commandp fallback) (call-interactively fallback)))))

(defun tabi--mouse-wheel-down (event)
  "Dispatch `:wheel-down' on interactive segments, else delegate to prior binding."
  (interactive "e")
  (let* ((key (tabi--key-at (event-start event)))
         (hit (and key (gethash key tabi--hit-table)))
         (fn (plist-get (plist-get hit :actions) :wheel-down))
         (fallback (alist-get 'wheel-down-binding tabi--saved-settings)))
    (cond (fn (funcall fn (plist-get hit :ctx)))
          ((commandp fallback) (call-interactively fallback)))))

;;;; Minor Mode

;;;###autoload
(define-minor-mode tabi-mode
  "Toggle composable, interactive `tab-bar-mode' rendering."
  :global t
  :group 'tabi
  (if tabi-mode
      (progn
        (setq tabi--saved-settings
              (append
               (list (cons 'tab-bar-format (copy-sequence tab-bar-format))
                     (cons 'tab-bar-tab-face-function tab-bar-tab-face-function)
                     (cons 'tab-bar-tab-name-format-function tab-bar-tab-name-format-function)
                     (cons 'tab-bar-tab-name-format-functions (copy-sequence tab-bar-tab-name-format-functions))
                     (cons 'tab-bar-format-tab-help-text-function tab-bar-format-tab-help-text-function)
                     (cons 'tab-bar-auto-width tab-bar-auto-width)
                     (cons 'mouse-3-binding (lookup-key tab-bar-map [mouse-3]))
                     (cons 'drag-mouse-3-binding (lookup-key tab-bar-map [drag-mouse-3]))
                     (cons 'wheel-up-binding (lookup-key tab-bar-map [wheel-up]))
                     (cons 'wheel-down-binding (lookup-key tab-bar-map [wheel-down])))
               (mapcar (lambda (face)
                         (cons (intern (format "face-spec-%s" face))
                               (get face 'face-defface-spec)))
                       tabi--stock-faces)))
        (when tabi-style-stock-faces
          (tabi--apply-stock-face-defaults))
        (setq tab-bar-format
              (mapcar (lambda (item)
                        (if (memq item '(tab-bar-format-tabs tab-bar-format-tabs-groups))
                            #'tabi-format-tabs
                          item))
                      tab-bar-format)
              tab-bar-tab-face-function #'tabi-tab-face
              tab-bar-tab-name-format-function #'tab-bar-tab-name-format-default
              tab-bar-tab-name-format-functions
              '(tabi-format-tab
                tab-bar-tab-name-format-hints
                tab-bar-tab-name-format-close-button
                tab-bar-tab-name-format-face)
              tab-bar-format-tab-help-text-function #'tabi-help-text
              tab-bar-auto-width nil)
        (define-key tab-bar-map [mouse-3] #'tabi--mouse-3)
        (define-key tab-bar-map [drag-mouse-3] #'tabi--mouse-3)
        (define-key tab-bar-map [wheel-up] #'tabi--mouse-wheel-up)
        (define-key tab-bar-map [wheel-down] #'tabi--mouse-wheel-down)
        (advice-add 'tab-bar-rename-tab :around #'tabi--preserve-remote-tag)
        (advice-add 'tab-bar--key-to-number :around #'tabi--strip-segment-suffix)
        (advice-add 'tab-bar-mouse-down-1 :around #'tabi--around-mouse-down-1)
        (advice-add 'tab-bar-mouse-1 :around #'tabi--around-mouse-1)
        (advice-add 'tab-bar-mouse-move-tab :around #'tabi--around-mouse-1)
        (advice-add 'tab-bar-mouse-close-tab :around #'tabi--around-mouse-2)
        (advice-add 'tab-bar-mouse-context-menu :around #'tabi--around-mouse-down-3)
        (add-hook 'enable-theme-functions #'tabi-refresh-faces)
        (tabi-refresh-faces)
        (tabi-redraw))
    (when (timerp tabi--redraw-timer)
      (cancel-timer tabi--redraw-timer)
      (setq tabi--redraw-timer nil))
    (setq tabi--press nil)
    (clrhash tabi--hit-table)
    (advice-remove 'tab-bar-rename-tab #'tabi--preserve-remote-tag)
    (advice-remove 'tab-bar--key-to-number #'tabi--strip-segment-suffix)
    (advice-remove 'tab-bar-mouse-down-1 #'tabi--around-mouse-down-1)
    (advice-remove 'tab-bar-mouse-1 #'tabi--around-mouse-1)
    (advice-remove 'tab-bar-mouse-move-tab #'tabi--around-mouse-1)
    (advice-remove 'tab-bar-mouse-close-tab #'tabi--around-mouse-2)
    (advice-remove 'tab-bar-mouse-context-menu #'tabi--around-mouse-down-3)
    (remove-hook 'enable-theme-functions #'tabi-refresh-faces)
    (define-key tab-bar-map [mouse-3]
                (alist-get 'mouse-3-binding tabi--saved-settings))
    (define-key tab-bar-map [drag-mouse-3]
                (alist-get 'drag-mouse-3-binding tabi--saved-settings))
    (define-key tab-bar-map [wheel-up]
                (alist-get 'wheel-up-binding tabi--saved-settings))
    (define-key tab-bar-map [wheel-down]
                (alist-get 'wheel-down-binding tabi--saved-settings))
    (dolist (face tabi--stock-faces)
      (when-let* ((spec (alist-get (intern (format "face-spec-%s" face))
                                   tabi--saved-settings)))
        (tabi--default-spec face spec)))
    (dolist (entry tabi--saved-settings)
      (unless (or (memq (car entry) '(mouse-3-binding drag-mouse-3-binding wheel-up-binding wheel-down-binding))
                  (string-prefix-p "face-spec-" (symbol-name (car entry))))
        (set (car entry) (cdr entry))))
    (setq tabi--saved-settings nil)
    (tabi-redraw)))

(when (bound-and-true-p tabi-mode)
  (tabi-mode -1)
  (tabi-mode 1))

(provide 'tabi)
;;; tabi.el ends here
