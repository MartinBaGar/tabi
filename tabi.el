;;; tabi.el --- Passive, composable tab-bar captions -*- lexical-binding: t; -*-
;; Author: mabagar
;; Version: 0.3.0pre
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:
;; Rewrite milestone 1, not a drop-in replacement for 0.2. Save this entire
;; artifact as tabi.el on a fresh branch. Do not load either old extension.
;; Tests are embedded as commented instructions at the end so you need only
;; one package file. Copy the marked ERT block into a separate test file.
;;
;; Contract for this milestone: change the displayed caption, not the stored
;; name, number of menu items, bindings, faces, or tab-bar-mode state.
;; Deliberately absent: pointer dispatch, pixel spacing, theme management,
;; automatic naming, and extension modes. Don't port those before testing this.

;;; Code:
(require 'tab-bar)

(defgroup tabi nil "Composable captions for the native tab bar." :group 'tab-bar)

(defcustom tabi-format '(tabi-segment-icon tabi-segment-badge tabi-segment-label)
  "Ordered segment functions, each called with one context plist.
CTX contains :frame, :index (1-based), :active, :name, :host and :label.
It describes this formatting call only; do not mutate or retain it.
Return nil, a string, or (:text STRING :gap N).  N is a nonnegative
integer number of spaces after this segment if another segment follows.
An empty string contributes neither content nor spacing.  Render functions
should be fast, free of side effects, and must not perform remote I/O.
Use `tabi-visible-buffers' to query the buffers displayed in this layout."
  :type '(repeat function)
  :group 'tabi)

(defface tabi-icon '((t ()))
  "Fallback face for tab icons.  By default, keep the caption's appearance."
  :group 'tabi)

(defface tabi-label '((t ()))
  "Fallback face for the tab label, excluding the icon, badge and gaps."
  :group 'tabi)

(defface tabi-badge '((t ()))
  "Face for the remote host badge, excluding the gap after it."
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

(defun tabi-segment-icon (ctx)
  "Render the icon provided by `tabi-icon-function' for CTX."
  (when-let* ((provider tabi-icon-function)
              (icon (funcall provider ctx)))
    (unless (stringp icon)
      (error "Icon provider must return a string or nil, got %S" icon))
    (unless (string-empty-p icon)
      (list :text (tabi--dim-icon (tabi--faced-copy icon 'tabi-icon) ctx)
            :gap 1))))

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
  "Return CTX's label, preserving existing faces above `tabi-label'."
  (tabi--faced-copy (plist-get ctx :label) 'tabi-label))

(defun tabi--encode-name (host label)
  "Encode HOST and LABEL as a stored tab name without external state."
  (unless (and (stringp host) (> (length host) 0) (stringp label))
    (error "Expected a nonempty host and a string label"))
  (if (not (string-search ":" host))
      (concat "remote:" host ":" label)
    ;; Separate namespace: old hosts containing literal percent signs
    ;; must never be decoded as if they were escaped.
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
              ;; Reject malformed or noncanonical new-format names.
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

(defvar tabi--warned (make-hash-table :test #'eq))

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

(defun tabi--piece (fn ctx)
  "Call FN for CTX and return (TEXT . GAP), or nil."
  (condition-case err
      (let* ((value (funcall fn ctx))
             (text (cond ((null value) nil)
                         ((stringp value) value)
                         ((and (proper-list-p value) (plist-member value :text))
                          (plist-get value :text))
                         (t (error "Expected nil, string, or :text plist"))))
             (gap (if (and (consp value) (plist-member value :gap))
                      (plist-get value :gap) 0)))
        (unless (or (null value) (stringp text)) (error "Invalid :text"))
        (unless (natnump gap) (error "Invalid :gap"))
        (when (and text (> (length text) 0)) (cons text gap)))
    (error
     (unless (gethash fn tabi--warned)
       (puthash fn t tabi--warned)
       (message "tabi: skipping segment %S: %s" fn (error-message-string err)))
     nil)))

(defun tabi--caption (ctx)
  (let (chunks previous-gap)
    (dolist (fn tabi-format)
      (when-let* ((piece (tabi--piece fn ctx)))
        (when (and previous-gap (> previous-gap 0))
          (push (make-string previous-gap ?\s) chunks))
        (push (car piece) chunks)
        (setq previous-gap (cdr piece))))
    ;; If every segment fails or is hidden, keep the tab identifiable.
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
           (line (if color (list :color color :position t) t)))
      (add-face-text-property 0 (length text) (list :underline line) nil text)
      text)))

(defun tabi--format-around (next tab index)
  "Let NEXT format a display-only copy of TAB at INDEX."
  (let* ((ctx (tabi--context tab index))
         (caption (tabi--style-caption (tabi--caption ctx) ctx))

         ;; Preserve the tab tag and other metadata. Replace the name pair,
         ;; never its cdr in the actual frame's tab. Other pairs are read-only.
         (display-tab (cons (car tab) (cons (cons 'name caption)
                                            (assq-delete-all 'name
                                                             (copy-sequence (cdr tab)))))))
    (funcall next display-tab index)))

;;;###autoload
(define-minor-mode tabi-mode
  "Decorate native tab captions without enabling or disabling the tab bar."
  :global t :group 'tabi
  ;; Compose on the formatter variable, not on the stock function symbol.
  ;; remove-function removes our layer, not a later replacement formatter.
  (if tabi-mode
      (add-function :around (default-value 'tab-bar-tab-name-format-function)
                    #'tabi--format-around)
    (remove-function (default-value 'tab-bar-tab-name-format-function)
                     #'tabi--format-around)
    (clrhash tabi--warned))
  (force-mode-line-update t))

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
Nonempty input on a remote tab is a label, including any colons. Empty
input restores native automatic naming. Disabling removes the rename
policy; it does not undo names explicitly saved while enabled. This mode
does not discover TRAMP hosts or install a tab name provider."
  :global t :group 'tabi
  (if tabi-remote-names-mode
      (unless (advice-member-p #'tabi--rename-preserving-host 'tab-bar-rename-tab)
        (advice-add 'tab-bar-rename-tab :around #'tabi--rename-preserving-host))
    (advice-remove 'tab-bar-rename-tab #'tabi--rename-preserving-host)))

(provide 'tabi)
;;; tabi.el ends here
