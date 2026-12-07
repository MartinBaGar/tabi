;;; tabi-pointer.el --- Optional interactive tabi segments -*- lexical-binding: t; -*-

;;; Commentary:
;; Emacs 31 graphical adapter for interactive tabi segments.
;; Interactive segments may occur anywhere in `tabi-format', including on the
;; active tab. Passive text remains delegated to native tab-bar items.
;;
;; This adapter intentionally supports only :text, :gap, :help,
;; :mouse-face, and :on-click. Help alone does not claim a mouse button.

;;; Code:

(require 'cl-lib)
(require 'tabi)
(require 'tab-bar)

(defvar tabi-pointer-mode)
(defvar tabi-pointer--press nil
  "Pending (FRAME KEY COMMAND), or nil.")
(defvar tabi-pointer--releasing nil
  "Dynamically non-nil while dispatching a validated release.")

(defun tabi-pointer--tab-key-prefix (active index)
  "Return the native key prefix for ACTIVE tab at INDEX."
  (if active "current-tab" (format "tab-%d" index)))

(defun tabi-pointer--fragment-key (active index kind ordinal)
  "Return a fragment key for KIND and ORDINAL in tab INDEX."
  (intern (format "%s-tabi-%s-%d"
                  (tabi-pointer--tab-key-prefix active index)
                  kind ordinal)))

(defun tabi-pointer--digits-p (string)
  "Return non-nil when STRING contains one or more ASCII digits."
  (and (stringp string)
       (> (length string) 0)
       (cl-every (lambda (char)
                   (and (>= char ?0) (<= char ?9)))
                 (string-to-list string))))

(defun tabi-pointer--fragment-key-p (key &optional action-only)
  "Recognize pointer fragment keys.
When ACTION-ONLY is non-nil, recognize only action fragments."
  (when (symbolp key)
    (let* ((parts (split-string (symbol-name key) "-"))
           (prefix-ok
            (or (and (= (length parts) 5)
                     (equal (nth 0 parts) "tab")
                     (tabi-pointer--digits-p (nth 1 parts)))
                (and (= (length parts) 5)
                     (equal (nth 0 parts) "current")
                     (equal (nth 1 parts) "tab"))))
           (kind (nth 3 parts))
           (ordinal (nth 4 parts)))
      (and prefix-ok
           (equal (nth 2 parts) "tabi")
           (or (equal kind "act")
               (and (not action-only) (equal kind "part")))
           (tabi-pointer--digits-p ordinal)))))

(defun tabi-pointer--same-live-tab-p (frame tab index)
  "Return non-nil when TAB is still the rendered tab in FRAME.
INDEX is the render-time 1-based position."
  (when (and (frame-live-p frame) (eq frame (selected-frame)))
    (let ((tabs (funcall tab-bar-tabs-function frame)))
      (if (eq (car-safe tab) 'current-tab)
          (eq tab (assq 'current-tab tabs))
        (eq tab (nth (1- index) tabs))))))

(defun tabi-pointer--action (frame tab index fn)
  "Return a command validating FRAME, TAB, and INDEX before calling FN."
  (lambda ()
    (interactive)
    (when (and tabi-pointer--releasing
               tabi-pointer-mode
               tabi-mode
               (tabi-pointer--same-live-tab-p frame tab index))
      (funcall fn (tabi--context tab index)))))

(defun tabi-pointer--clickable-p (spec)
  "Return non-nil when SPEC declares a left-click action."
  (and (consp spec)
       (proper-list-p spec)
       (stringp (plist-get spec :text))
       (> (length (plist-get spec :text)) 0)
       (natnump (or (plist-get spec :gap) 0))
       (or (null (plist-get spec :help))
           (stringp (plist-get spec :help)))
       (functionp (plist-get spec :on-click))))

(defun tabi-pointer--wrapped-provider (provider slot)
  "Return PROVIDER marking its visible body with pointer metadata at SLOT."
  (lambda (ctx)
    (let ((spec (tabi--entry-value provider ctx)))
      (if (not (and (consp spec) (proper-list-p spec)
                    (stringp (plist-get spec :text))
                    (> (length (plist-get spec :text)) 0)
                    (or (tabi-pointer--clickable-p spec)
                        (stringp (plist-get spec :help))
                        (plist-get spec :mouse-face))))
          spec
        (let ((body (copy-sequence (plist-get spec :text))))
          (put-text-property 0 (length body) 'tabi-pointer--part
                             (cons slot spec) body)
          (plist-put (copy-sequence spec) :text body))))))

(defun tabi-pointer--runs (caption)
  "Partition CAPTION into ordered (PART . STRING) runs without changing it."
  (let ((i 0) runs)
    (while (< i (length caption))
      (let* ((part (get-text-property i 'tabi-pointer--part caption))
             (end (next-single-property-change
                   i 'tabi-pointer--part caption (length caption)))
             (text (substring caption i end)))
        (remove-text-properties
         0 (length text) '(tabi-pointer--part nil) text)
        (push (cons part text) runs)
        (setq i end)))
    (nreverse runs)))

(defun tabi-pointer--split-item (item tab index frame)
  "Split ITEM into native fragments while preserving its caption."
  (let* ((caption (nth 2 item))
         (active (eq (car-safe tab) 'current-tab)))
    (if (not (and (stringp caption)
                  (text-property-not-all 0 (length caption)
                                         'tabi-pointer--part nil caption)))
        (list item)
      (let ((runs (tabi-pointer--runs caption))
            (anchor nil)
            (best -1)
            (ordinal 0)
            result)
        ;; Keep the longest passive run under the native tab key. This gives
        ;; the ordinary caption the native tab behavior and width policy.
        (dolist (run runs)
          (when (and (null (car run))
                     (> (length (cdr run)) best))
            (setq anchor run
                  best (length (cdr run)))))
        (dolist (run runs (nreverse result))
          (let* ((part (car run))
                 (spec (cdr part))
                 (body (cdr run))
                 (action (and part
                              (tabi-pointer--clickable-p spec)
                              (plist-get spec :on-click)))
                 (help (plist-get spec :help))
                 (key (cond
                       ((eq run anchor) (car item))
                       (action
                        (tabi-pointer--fragment-key
                         active index "act" ordinal))
                       (t
                        (tabi-pointer--fragment-key
                         active index "part" ordinal))))
                 (props (copy-sequence (nthcdr 4 item))))
            (setq ordinal (1+ ordinal))
            (when (stringp help)
              (put-text-property 0 (length body) 'help-echo help body)
              (setq props (plist-put props :help help)))
            (when (or action (plist-get spec :mouse-face))
              (put-text-property 0 (length body) 'mouse-face
                                 (or (plist-get spec :mouse-face)
                                     'highlight)
                                 body))
            (push (append
                   (list key 'menu-item body
                         (if action
                             (tabi-pointer--action
                              frame tab index action)
                           (nth 3 item)))
                   props)
                  result)))))))

(defun tabi-pointer--format (original tab index)
  "Decorate TAB at INDEX with interactive segments at any position."
  (if (not (and tabi-mode
                tabi-pointer-mode
                (display-graphic-p (selected-frame))
                (memq (car-safe tab) '(tab current-tab))
                tabi-format))
      (funcall original tab index)
    (let* ((frame (selected-frame))
           (slot 0)
           (tabi--entry-origins nil)
           (tabi-format
            (mapcar (lambda (entry)
                      (let ((wrapper (tabi-pointer--wrapped-provider entry slot)))
                        (push (cons wrapper entry) tabi--entry-origins)
                        (setq slot (1+ slot))
                        wrapper))
                    tabi-format))
           (items (funcall original tab index))
           (key (if (eq (car-safe tab) 'current-tab)
                    'current-tab
                  (intern (format "tab-%d" index))))
           result)
      (dolist (item items (nreverse result))
        (if (and (eq (car-safe item) key)
                 (eq (nth 1 item) 'menu-item))
            (dolist (fragment
                     (tabi-pointer--split-item item tab index frame))
              (push fragment result))
          (push item result))))))

(defun tabi-pointer--frame (pos)
  "Return the frame owning POS, or nil."
  (let ((owner (posn-window pos)))
    (cond ((framep owner) owner)
          ((windowp owner) (window-frame owner)))))

(defun tabi-pointer--item (pos)
  "Return menu metadata at POS without changing drag state."
  (let ((s (car-safe (posn-string pos))))
    (when (and (stringp s) (> (length s) 0))
      (get-text-property 0 'menu-item s))))

(defun tabi-pointer--down (original event)
  "Arm an interactive fragment without running its command on press."
  (setq tabi-pointer--press nil)
  (let* ((pos (event-start event))
         (frame (tabi-pointer--frame pos))
         (item (tabi-pointer--item pos))
         (key (car-safe item))
         (command (nth 1 item)))
    (if (not (and tabi-pointer-mode
                  tabi-mode
                  (frame-live-p frame)
                  (display-graphic-p frame)
                  (tabi-pointer--fragment-key-p key t)
                  (commandp command)))
        (funcall original event)
      (setq tab-bar--dragging-in-progress t
            tabi-pointer--press (list frame key command)))))

(defun tabi-pointer--up (original event)
  "Run a pending fragment command only on a matching release."
  (let ((press tabi-pointer--press))
    (setq tabi-pointer--press nil)
    (if (not press)
        (funcall original event)
      (setq tab-bar--dragging-in-progress nil)
      (let* ((pos (event-end event))
             (item (tabi-pointer--item pos)))
        (when (and tabi-pointer-mode
                   tabi-mode
                   (eq (car press) (tabi-pointer--frame pos))
                   (eq (nth 1 press) (car-safe item))
                   (eq (nth 2 press) (nth 1 item)))
          (let ((tabi-pointer--releasing t))
            (call-interactively (nth 2 press))))))))

(defun tabi-pointer--cancel (&rest _)
  "Cancel a pending interactive fragment press."
  (when tabi-pointer--press
    (setq tabi-pointer--press nil
          tab-bar--dragging-in-progress nil)))

(defun tabi-pointer--before-command ()
  "Cancel a pending press before unrelated commands."
  (unless (eq this-command 'tab-bar-mouse-1)
    (tabi-pointer--cancel)))

(defun tabi-pointer--auto-width-p (original item)
  "Do not resize pointer fragments as whole tabs."
  (unless (tabi-pointer--fragment-key-p (car-safe item))
    (funcall original item)))

(defun tabi-pointer--key-to-number (original key)
  "Map active pointer fragments to the native current-tab key."
  (if (and (symbolp key)
           (string-prefix-p "current-tab-tabi-" (symbol-name key))
           (tabi-pointer--fragment-key-p key))
      (funcall original 'current-tab)
    (funcall original key)))

(defconst tabi-pointer--advice
  '((tab-bar--format-tab :around tabi-pointer--format)
    (tab-bar-mouse-down-1 :around tabi-pointer--down)
    (tab-bar-mouse-1 :around tabi-pointer--up)
    (tab-bar-mouse-move-tab :before tabi-pointer--cancel)
    (tab-bar-auto-width-predicate-default :around tabi-pointer--auto-width-p)
    (tab-bar--key-to-number :around tabi-pointer--key-to-number)))

(defun tabi-pointer--uninstall ()
  "Remove pointer advice and clear pending state."
  (tabi-pointer--cancel)
  (remove-hook 'pre-command-hook #'tabi-pointer--before-command)
  (dolist (row tabi-pointer--advice)
    (advice-remove (car row) (nth 2 row))))

;;;###autoload
(define-minor-mode tabi-pointer-mode
  "Enable interactive tabi segments on active and inactive tabs."
  :global t
  :group 'tabi
  (if (not tabi-pointer-mode)
      (tabi-pointer--uninstall)
    (condition-case err
        (progn
          (unless (and (boundp 'tab-bar--dragging-in-progress)
                       (fboundp 'tab-bar--key-to-number)
                       (eql (tab-bar--key-to-number 'tab-2-tabi-act-0) 2))
            (user-error "Unsupported tab-bar key or drag protocol"))
          (dolist (row tabi-pointer--advice)
            (unless (fboundp (car row))
              (user-error "Missing %s" (car row)))
            (unless (advice-member-p (nth 2 row) (car row))
              (advice-add (car row) (nth 1 row) (nth 2 row))))
          (add-hook 'pre-command-hook #'tabi-pointer--before-command))
      (error
       (setq tabi-pointer-mode nil)
       (tabi-pointer--uninstall)
       (signal (car err) (cdr err)))))
  (force-mode-line-update t))

(provide 'tabi-pointer)
;;; tabi-pointer.el ends here
