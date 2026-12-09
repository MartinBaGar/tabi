;;; tabi.el --- Passive, composable tab-bar captions -*- lexical-binding: t; -*-
;; Author: mabagar
;; Version: 0.3.0pre
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:
;; `tabi-mode' decorates native tab captions without changing stored names
;; or enabling the tab bar.  Configure caption segments with `tabi-format'.
;; Automatic naming is opt-in via `tab-bar-tab-name-function'; the separate
;; `tabi-remote-names-mode' preserves an encoded host during explicit renames.
;; Pointer actions, dirty indicators and Nerd Icons are optional extensions.

;;; Code:
(require 'tab-bar)

(defgroup tabi nil "Composable captions for the native tab bar." :group 'tab-bar)

(defcustom tabi-format '(tabi-segment-icon tabi-segment-badge tabi-segment-label)
  "Ordered segment providers for a tab caption.
Each entry is a function or (FUNCTION :gap GAP).  GAP is either a
nonnegative integer or (:local L :remote R), with both widths required.
A tab is remote when its context has a non-nil :host, even if its badge
is hidden.  An explicit gap overrides the provider's gap, even if zero.
A bare function keeps its own spacing.

Each function receives a temporary context plist with :frame, :index,
:active, :tab, :name, :host and :label.  Return nil, a string, or a :text
plist with optional integer :gap and pointer metadata.  Do not retain or
mutate the context or perform remote I/O.  Gaps are passive spaces after
visible bodies and are emitted only when another visible segment follows."
  :type '(repeat
          (choice
           (list :tag "Segment with custom spacing"
                 (function :tag "Provider") (const :gap)
                 (choice (natnum :tag "Same gap on all tabs")
                         (list :tag "Different local and remote gaps"
                               (const :local) (natnum :tag "Local spaces")
                               (const :remote) (natnum :tag "Remote spaces"))))
           (function :tag "Segment with default spacing")))
  :group 'tabi)

(defface tabi-icon '((t ()))
  "Fallback face for tab icons.  By default, keep the caption's appearance."
  :group 'tabi)

(defface tabi-label '((t ()))
  "Fallback face for the tab label, excluding the icon, badge and gaps."
  :group 'tabi)

(defface tabi-label-active '((t (:inherit tabi-label)))
  "Face for the text of the selected tab's label."
  :group 'tabi)

(defface tabi-label-inactive '((t (:inherit tabi-label)))
  "Face for the text of an unselected tab's label, before optional fading."
  :group 'tabi)

(defcustom tabi-label-dim nil
  "Fraction to fade the inactive label foreground toward the tab background.
Nil or zero disables fading.  One fades completely into the background.
Fading applies to graphical frames only.  It never changes font or size."
  :type '(choice (const :tag "Do not fade" nil) number)
  :group 'tabi)

(defface tabi-badge '((t ()))
  "Face for a location badge, excluding the gap after it."
  :group 'tabi)

(defcustom tabi-underline-color nil
  "Color for the active caption's underline.
Nil uses the native active tab foreground.  A string specifies a color;
a face symbol uses its foreground on the caption's frame.  This changes
only the underline; it never modifies a stock face."
  :type '(choice (const :tag "Follow active tab" nil)
                 (color :tag "Explicit color")
                 (face :tag "Follow face foreground"))
  :group 'tabi)

(defun tabi-icon-unicode (ctx)
  "Return a Unicode tab icon for rendering context CTX."
  (if (plist-get ctx :host) "⇄" "⌂"))

(defcustom tabi-icon-function #'tabi-icon-unicode
  "Function called with CTX to obtain the icon, or nil to disable icons.
Return a string (possibly propertized), or nil to omit this tab's icon.
An empty string also omits its gap.  The provider's face attributes
have priority over `tabi-icon'.  Do not perform I/O in this function."
  :type '(choice (const :tag "Hide icons" nil) function)
  :group 'tabi)

(defun tabi--faced-copy (text face)
  "Return a copy of TEXT with FACE added below its existing faces."
  (let ((copy (copy-sequence text)))
    (add-face-text-property 0 (length copy) face t copy)
    copy))

(defun tabi-style-glyph (text face)
  "Return a copy of TEXT with FACE as a fallback face.
TEXT is a string and may contain several characters.  Keep its text
properties and give its existing face attributes precedence over FACE.
Do not change TEXT.  This helper adds no gap, tooltip or action."
  (tabi--faced-copy text face))

(defcustom tabi-icon-dim 0.4
  "Fraction to fade inactive icon foregrounds toward the inactive tab background.
Zero or nil preserves the original icon.  One blends completely into the
background.  Dimming is skipped on text terminals."
  :type '(choice (const :tag "No dimming" nil) number)
  :group 'tabi)

(defun tabi--icon-foreground (spec frame)
  "Find a foreground in face SPEC on FRAME, respecting face-list order."
  (cond
   ((null spec) nil)
   ((facep spec) (face-foreground spec frame t))
   ((keywordp (car-safe spec))
    (let ((fg (plist-get spec :foreground)))
      (if (stringp fg) fg
        (tabi--icon-foreground (plist-get spec :inherit) frame))))
   ((consp spec)
    (catch 'found
      (dolist (face spec)
        (when-let* ((fg (tabi--icon-foreground face frame)))
          (throw 'found fg)))
      nil))))

(defun tabi--icon-blend (fg bg amount frame)
  "Return FG blended toward BG by AMOUNT on FRAME, or nil if unresolved."
  (when-let* ((a (and fg (color-values fg frame)))
              (b (and bg (color-values bg frame))))
    (apply #'format "#%02x%02x%02x"
           (mapcar (lambda (i)
                     (round (/ (+ (* (- 1 amount) (nth i a))
                                  (* amount (nth i b)))
                               257.0)))
                   '(0 1 2)))))

(defun tabi--dim-icon (text ctx)
  "Dim the private icon copy TEXT for an inactive graphical tab in CTX."
  (let ((frame (plist-get ctx :frame)))
    (when (and (not (plist-get ctx :active))
               (numberp tabi-icon-dim) (> tabi-icon-dim 0)
               frame (frame-live-p frame) (display-graphic-p frame))
      (let ((bg (face-background 'tab-bar-tab-inactive frame 'default))
            (fallback (face-foreground 'tab-bar-tab-inactive frame 'default))
            (amount (min 1.0 tabi-icon-dim))
            (start 0))
        ;; Preserve multicolor providers: blend each face run independently.
        (while (< start (length text))
          (let* ((end (next-single-property-change start 'face text (length text)))
                 (fg (or (tabi--icon-foreground
                          (get-text-property start 'face text) frame)
                         fallback))
                 (mixed (tabi--icon-blend fg bg amount frame)))
            (when mixed
              (add-face-text-property start end `(:foreground ,mixed) nil text))
            (setq start end))))))
  text)

(defcustom tabi-icon-gap '(1 . 1)
  "Spaces after the location icon, as (LOCAL . REMOTE).
A `:gap' override in `tabi-format' takes precedence."
  :type '(cons (natnum :tag "Local gap")
               (natnum :tag "Remote gap"))
  :group 'tabi)

(defun tabi-segment-icon (ctx)
  "Render the icon provided by `tabi-icon-function' for CTX."
  (when-let* ((provider tabi-icon-function)
              (icon (funcall provider ctx)))
    (unless (stringp icon)
      (error "Icon provider must return a string or nil, got %S" icon))
    (unless (string-empty-p icon)
      (list :text (tabi--dim-icon (tabi--faced-copy icon 'tabi-icon) ctx)
            :gap (if (plist-get ctx :host)
                     (cdr tabi-icon-gap)
                   (car tabi-icon-gap))))))

(defcustom tabi-badge-overrides nil
  "Badge text overrides by exact host name, or `local' for local tabs.
A missing entry displays the remote host name, or no badge on local tabs.
An empty string hides the badge.  Strings may carry face properties.
These overrides affect display only, never the stored tab name."
  :type '(alist :key-type (choice (const :tag "Local tabs" local)
                                  (string :tag "Exact remote host"))
                :value-type string)
  :group 'tabi)

(defun tabi-segment-badge (ctx)
  "Render the badge for CTX without changing its host identity."
  (let* ((host (plist-get ctx :host))
         (entry (assoc (or host 'local) tabi-badge-overrides))
         (text (if entry (cdr entry) host)))
    (when (and (stringp text) (not (string-empty-p text)))
      (list :text (tabi--faced-copy text 'tabi-badge) :gap 1))))

(defun tabi-segment-label (ctx)
  "Return CTX's styled label, optionally fading inactive text."
  (let* ((frame (plist-get ctx :frame))
         (active (plist-get ctx :active))
         (face (if active 'tabi-label-active 'tabi-label-inactive))
         (text (tabi--faced-copy (concat (plist-get ctx :label) "  ") face))
         (len (length text))
         (fallback (face-foreground 'default frame))
         (fade (and (not active) (numberp tabi-label-dim)
                    (> tabi-label-dim 0) (display-graphic-p frame)))
         (bg (and fade (face-background 'tab-bar-tab-inactive frame 'default))))
    ;; Use the default foreground only below the provider and label faces.
    (when (and (> len 0)
               (stringp fallback)
               (not (member fallback '("unspecified-fg" "unspecified-bg"))))
      (add-face-text-property 0 len (list :foreground fallback) t text))
    (when bg
      (let ((i 0))
        (while (< i len)
          (let* ((end (next-single-property-change i 'face text len))
                 (fg (tabi--icon-foreground (get-text-property i 'face text) frame))
                 (mixed (tabi--icon-blend fg bg (min 1.0 tabi-label-dim) frame)))
            (when mixed
              (add-face-text-property i end (list :foreground mixed) nil text))
            (setq i end)))))
    text))

(defun tabi--encode-name (host label)
  "Encode HOST and LABEL as a stored tab name without external state."
  (unless (and (stringp host) (> (length host) 0) (stringp label))
    (error "Expected a nonempty host and a string label"))
  (if (not (string-search ":" host))
      (concat "remote:" host ":" label)
    ;; Legacy hosts containing literal percent signs must remain literal.
    (let* ((escaped (replace-regexp-in-string "%" "%25" host t t))
           (escaped (replace-regexp-in-string ":" "%3A" escaped t t)))
      (concat "remote@1:" escaped ":" label))))

(defun tabi--decode-name (name)
  "Return (HOST . LABEL) for a stored remote NAME, otherwise nil.
Both wire prefixes are reserved.  A local name exactly equal to a valid
encoded name cannot be distinguished from it without additional state."
  (when (stringp name)
    (let* ((escaped (string-prefix-p "remote@1:" name))
           (start (cond (escaped (length "remote@1:"))
                        ((string-prefix-p "remote:" name) (length "remote:"))))
           (end (and start (string-search ":" name start))))
      (when (and end (> end start))
        (let ((host (substring name start end)) (label (substring name (1+ end))))
          (if (not escaped) (cons host label)
            (let* ((case-fold-search nil)
                   (decoded (replace-regexp-in-string "%3A" ":" host t t))
                   (decoded (replace-regexp-in-string "%25" "%" decoded t t)))
              (when (equal name (tabi--encode-name decoded label))
                (cons decoded label)))))))))

(defun tabi--context (tab index)
  "Build a rendering context for TAB at one-based INDEX."
  (let* ((name (alist-get 'name tab)) (parts (tabi--decode-name name)))
    (list :frame (selected-frame) :index index :active (eq (car tab) 'current-tab)
          :tab tab :name name :host (car parts) :label (or (cdr parts) name))))

(defun tabi--rename-target (number)
  "Find the target of an Emacs 31 rename with optional NUMBER."
  (let ((tabs (funcall tab-bar-tabs-function)))
    (if (integerp number)
        (nth (1- (max 1 (min number (length tabs)))) tabs)
      (assq 'current-tab tabs))))

(defun tabi--rename-arguments ()
  "Read a label, not a stored name.  Empty input requests automatic naming."
  (let* ((number (and current-prefix-arg (prefix-numeric-value current-prefix-arg)))
         (name (alist-get 'name (tabi--rename-target number)))
         (label (or (cdr (tabi--decode-name name)) name)))
    (list (read-string (format "Tab label [%s] (empty = automatic): " label)) number)))

(defun tabi--rename-preserving-host (original label &optional number)
  "Preserve the target tab's host; delegate storage and reset to ORIGINAL."
  (interactive (tabi--rename-arguments))
  (let ((host (and (not (equal label ""))
                   (car (tabi--decode-name (alist-get 'name (tabi--rename-target number)))))))
    (funcall original (if host (tabi--encode-name host label) label) number)))

(defvar tabi--warned (make-hash-table :test #'eq)
  "Layout entries for which a rendering error has already been reported.")

(defvar tabi--entry-origins nil
  "Render-local alist mapping temporary layout wrappers to original entries.
Used only when reporting an error; never retain mapped wrappers in `tabi--warned'.")

(defun tabi-main-buffer (ctx)
  "Return the live buffer of the tab's selected window, or nil.
For an inactive tab use its saved point marker when available.  Never
select a tab, open a file, or infer a buffer from the display label."
  (let ((frame (plist-get ctx :frame)))
    (when (frame-live-p frame)
      (if (plist-get ctx :active)
          (let* ((win (frame-selected-window frame))
                 (origin (and (window-minibuffer-p win)
                              (minibuffer-selected-window))))
            (when (window-minibuffer-p win)
              (setq win (and (window-live-p origin)
                             (eq frame (window-frame origin)) origin)))
            (when (window-live-p win) (window-buffer win)))
        (let ((marker (alist-get 'wc-point (plist-get ctx :tab))))
          (and (markerp marker) (marker-buffer marker)))))))

(defun tabi-visible-buffers (ctx)
  "Return distinct live buffers displayed in the tab described by CTX.
For the active tab, consult the context frame's non-minibuffer windows.
For an inactive tab, use its last saved window layout.  Saved names
that no longer identify a live buffer are ignored.  This is not a
workspace membership query; it never visits a file or selects a tab."
  (let* ((frame (plist-get ctx :frame))
         (refs (if (plist-get ctx :active)
                   (when (frame-live-p frame)
                     (mapcar #'window-buffer (window-list frame 'nomini)))
                 (when-let* ((state (alist-get 'ws (plist-get ctx :tab))))
                   (window-state-buffers state))))
         buffers)
    (dolist (ref refs (nreverse buffers))
      (let ((buf (if (stringp ref) (get-buffer ref) ref)))
        (when (and (buffer-live-p buf) (not (memq buf buffers)))
          (push buf buffers))))))

(defun tabi--resolve-entry-gap (gap ctx)
  "Return the integer width for layout override GAP in CTX."
  (cond
   ((natnump gap) gap)
   ((and (eql (proper-list-p gap) 4)
         (plist-member gap :local) (plist-member gap :remote)
         (natnump (plist-get gap :local)) (natnump (plist-get gap :remote)))
    (plist-get gap (if (plist-get ctx :host) :remote :local)))
   (t (error "Invalid tabi layout gap %S: use N or (:local L :remote R) with nonnegative integers" gap))))

(defun tabi--entry-value (entry ctx)
  "Call ENTRY's provider once for CTX, applying any layout gap override."
  (cond
   ((functionp entry) (funcall entry ctx))
   ((and (consp entry) (eql (proper-list-p entry) 3)
         (functionp (car entry)) (eq (nth 1 entry) :gap))
    (let* ((gap (tabi--resolve-entry-gap (nth 2 entry) ctx))
           (value (funcall (car entry) ctx)))
      (cond ((null value) nil)
            ((stringp value) (list :text value :gap gap))
            ((and (proper-list-p value) (plist-member value :text))
             (plist-put (copy-sequence value) :gap gap))
            (t (error "Expected nil, string, or :text plist")))))
   (t (error "Invalid tabi-format entry: %S" entry))))

(defun tabi--piece (fn ctx)
  "Render layout entry FN for CTX as (TEXT . GAP), or nil."
  (condition-case err
      (let* ((value (tabi--entry-value fn ctx))
             (text (cond
                    ((null value) nil)
                    ((stringp value) value)
                    ((and (proper-list-p value) (plist-member value :text))
                     (plist-get value :text))
                    (t (error "Expected nil, string, or :text plist"))))
             (gap (if (and (consp value) (plist-member value :gap))
                      (plist-get value :gap)
                    0)))
        (unless (or (null text) (stringp text))
          (error "Invalid :text"))
        (unless (natnump gap)
          (error "Invalid :gap"))
        (when (and text (> (length text) 0))
          (cons text gap)))
    (error
     (let ((key (or (cdr (assq fn tabi--entry-origins)) fn)))
       (unless (gethash key tabi--warned)
         (puthash key t tabi--warned)
         (message "tabi: skipping segment %S: %s" key (error-message-string err))))
     nil)))

(defun tabi--caption (ctx)
  "Compose the visible segments of a caption for CTX."
  (let (chunks previous-gap)
    (dolist (fn tabi-format)
      (when-let* ((piece (tabi--piece fn ctx)))
        (when (and previous-gap (> previous-gap 0))
          (push (make-string previous-gap ?\s) chunks))
        (push (car piece) chunks)
        (setq previous-gap (cdr piece))))
    (if chunks (apply #'concat (nreverse chunks))
      (copy-sequence (plist-get ctx :label)))))

(defun tabi--style-caption (caption ctx)
  "Underline active CAPTION for CTX without recoloring its text."
  (if (or (not (plist-get ctx :active)) (zerop (length caption)))
      caption
    (let* ((text (copy-sequence caption))
           (frame (plist-get ctx :frame))
           (source tabi-underline-color)
           (color (or (and (stringp source) source)
                      (and source (symbolp source) (facep source)
                           (face-foreground source frame t))
                      (face-foreground 'tab-bar-tab frame 'default)))
           (padded (and (display-graphic-p frame)
                        (natnump tabi-underline-padding)
                        (> tabi-underline-padding 0)))
           (line (if padded
                     (list :color (or color 'foreground-color) :position t)
                   (or color t))))
      (add-face-text-property 0 (length text) (list :underline line) nil text)
      text)))

(defcustom tabi-underline-padding 3
  "Vertical padding in pixels separating tab segments from the active underline.
Applies a background-colored top/bottom box `(0 . N)' to `tab-bar' on
graphical frames so `:position t' underlines sit cleanly below the icon,
badge, and label without PGTK clipping.  Nil or zero leaves faces untouched."
  :type '(choice (const :tag "Leave native faces untouched" nil) natnum)
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'tabi--refresh-padding)
           (tabi--refresh-padding)))
  :group 'tabi)

(defun tabi--sync-padding (frame)
  "Apply or clear vertical `tab-bar' padding on FRAME."
  (when (frame-live-p frame)
    (let ((pad (and (bound-and-true-p tabi-mode)
                    (display-graphic-p frame)
                    (natnump tabi-underline-padding)
                    (> tabi-underline-padding 0)
                    tabi-underline-padding)))
      (if pad
          (when-let* ((bg (face-background 'tab-bar frame 'default)))
            (set-face-attribute 'tab-bar frame :box
                                (list :line-width (cons 1 pad) :color bg))
            (set-frame-parameter frame 'tabi--padded t))
        (when (frame-parameter frame 'tabi--padded)
          (set-face-attribute 'tab-bar frame :box 'unspecified)
          (set-frame-parameter frame 'tabi--padded nil))))))

(defun tabi--refresh-padding (&rest _)
  "Sync `tab-bar' padding across all live frames and redraw."
  (mapc #'tabi--sync-padding (frame-list))
  (force-mode-line-update t))

(defun tabi--format-around (next tab index)
  "Let NEXT format a display-only copy of TAB at INDEX."
  (let* ((ctx (tabi--context tab index))
         (caption (tabi--style-caption (tabi--caption ctx) ctx))
         ;; Replace the name pair without altering the tab on the frame.
         (display-tab (cons (car tab) (cons (cons 'name caption)
                                            (assq-delete-all 'name
                                                             (copy-sequence (cdr tab)))))))
    (funcall next display-tab index)))

;;;###autoload
(define-minor-mode tabi-mode
  "Decorate native tab captions without enabling or disabling the tab bar."
  :global t :group 'tabi
  (if tabi-mode
      (progn
        (add-function :around (default-value 'tab-bar-tab-name-format-function)
                      #'tabi--format-around)
        (add-hook 'after-make-frame-functions #'tabi--sync-padding)
        (add-hook 'enable-theme-functions #'tabi--refresh-padding)
        (add-hook 'disable-theme-functions #'tabi--refresh-padding))
    (remove-function (default-value 'tab-bar-tab-name-format-function)
                     #'tabi--format-around)
    (remove-hook 'after-make-frame-functions #'tabi--sync-padding)
    (remove-hook 'enable-theme-functions #'tabi--refresh-padding)
    (remove-hook 'disable-theme-functions #'tabi--refresh-padding)
    (clrhash tabi--warned))
  (tabi--refresh-padding))

(declare-function project-current "project" (&optional maybe-prompt directory))
(declare-function project-name "project" (project))

;;;###autoload
(defun tabi-name-local-project ()
  "Name the tab for its selected buffer's local project, or its buffer.
Suitable for `tab-bar-tab-name-function'.  Never request project
information for a remote directory.  Explicit tab names are left to
Emacs.  This provider does not change any tab-bar settings."
  (let* ((fallback (tab-bar-tab-name-current))
         (buffer (get-buffer fallback)))
    (or (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (and default-directory (not (file-remote-p default-directory)))
              (require 'project)
              (when-let* ((project (project-current nil default-directory)))
                (project-name project)))))
        fallback)))

;;;###autoload
(define-minor-mode tabi-remote-names-mode
  "Preserve encoded host identity when renaming tabs.
Nonempty input on a remote tab is a label, including any colons.  Empty
input restores native automatic naming.  Disabling removes the rename
policy; it does not undo names explicitly saved while enabled.  This mode
does not discover TRAMP hosts or install a tab name provider."
  :global t :group 'tabi
  (if tabi-remote-names-mode
      (unless (advice-member-p #'tabi--rename-preserving-host 'tab-bar-rename-tab)
        (advice-add 'tab-bar-rename-tab :around #'tabi--rename-preserving-host))
    (advice-remove 'tab-bar-rename-tab #'tabi--rename-preserving-host)))

(defcustom tabi-name-style 'project-or-file
  "Automatic naming policy used by `tabi-name-project-or-remote'.
File means the selected window's buffer name, including for non-file buffers.
Leaf means the last directory component, or / for a filesystem root.
Project lookup is local only.  On remote tabs the host is encoded separately
from the chosen label.  Explicit tab names are not recomputed by this option."
  :type '(choice (const project-or-file) (const project-or-leaf)
                 (const file) (const leaf))
  :group 'tabi)

;;;###autoload
(defun tabi-name-project-or-remote ()
  "Return an automatic tab name according to `tabi-name-style'."
  (let* ((name (tab-bar-tab-name-current))
         (buf (get-buffer name)))
    (if (not (buffer-live-p buf)) name
      (with-current-buffer buf
        (let* ((dir default-directory)
               (remote (and dir (file-remote-p dir)))
               (host (and remote (file-remote-p dir 'host)))
               (project-label
                (and (memq tabi-name-style '(project-or-file project-or-leaf))
                     dir (not remote)
                     (progn (require 'project)
                            (when-let* ((proj (project-current nil dir)))
                              (project-name proj)))))
               (label
                (or project-label
                    (and (memq tabi-name-style '(leaf project-or-leaf)) dir
                         (let* ((path (if remote (file-remote-p dir 'localname) dir))
                                (leaf (and path (file-name-nondirectory
                                                 (directory-file-name path)))))
                           (if (and leaf (not (string-empty-p leaf))) leaf "/")))
                    name)))
          (if (and host (not (string-empty-p host)))
              (tabi--encode-name host label)
            label))))))

(provide 'tabi)
;;; tabi.el ends here
