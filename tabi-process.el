;;; tabi-process.el --- Running-process indicator segment for tabi -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: mabagar
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: frames, convenience, tab-bar
;; URL: https://github.com/mabagar/tabi

;;; Commentary:

;; `tabi-process' is an opt-in extension for `tabi' that displays an
;; indicator when any buffer in a tab has an active subprocess, with
;; hover details, click-to-jump (`mouse-1'), and interrupt (`mouse-3').
;;
;; Enable with `M-x tabi-process-mode' or `(tabi-process-mode 1)'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'tabi)

;;;; Customization

(defgroup tabi-process nil
  "Running-process indicator segment for `tabi'."
  :group 'tabi
  :prefix "tabi-process-")

(defcustom tabi-process-string "⚙"
  "Indicator string shown when a tab has running processes.
Supports propertized `nerd-icons' strings."
  :type 'string
  :group 'tabi-process)

(defcustom tabi-process-edge 1.0
  "Spaces after the process indicator slot."
  :type 'number
  :group 'tabi-process)

(defcustom tabi-process-reserve nil
  "When non-nil, reserve the indicator's pixel width on idle tabs."
  :type 'boolean
  :group 'tabi-process)

(defcustom tabi-process-dim t
  "When non-nil, fade the process indicator on inactive tabs."
  :type 'boolean
  :group 'tabi-process)

(defcustom tabi-process-statuses '(run open listen)
  "List of process statuses considered active."
  :type '(repeat symbol)
  :group 'tabi-process)

(defcustom tabi-process-ignore-regexp nil
  "Optional regexp of process names to ignore."
  :type '(choice (const nil) regexp)
  :group 'tabi-process)

(defcustom tabi-process-poll-interval 1.0
  "Seconds between lightweight status checks for active processes.
Set to nil to disable periodic status polling."
  :type '(choice (const nil) number)
  :group 'tabi-process)

;;;; Faces

(defface tabi-process
  '((t :inherit font-lock-constant-face :height 0.9))
  "Face for the running-process indicator."
  :group 'tabi-process)

;;;; Internal State & Helpers

(defvar tabi-process--poll-timer nil
  "Periodic timer checking if any running process has exited.")

(defvar tabi-process--last-snapshot nil
  "Snapshot of active process states from the last poll cycle.")

(defun tabi-process--active-p (proc)
  "Return non-nil if PROC is an active, non-ignored process."
  (and (processp proc)
       (process-live-p proc)
       (memq (process-status proc) tabi-process-statuses)
       (not (and tabi-process-ignore-regexp
                 (string-match-p tabi-process-ignore-regexp
                                 (process-name proc))))))

(defun tabi-process--tab-processes (ctx)
  "Return active processes attached to buffers in tab CTX."
  (let (procs)
    (dolist (buf (tabi-buffers ctx))
      (when (buffer-live-p buf)
        (dolist (proc (process-list))
          (when (and (eq (process-buffer proc) buf)
                     (tabi-process--active-p proc)
                     (not (memq proc procs)))
            (push proc procs)))))
    (nreverse procs)))

(defun tabi-process--indicator ()
  "Return a propertized copy of `tabi-process-string' preserving font families."
  (let ((icon (copy-sequence tabi-process-string)))
    (when (> (length icon) 0)
      (add-face-text-property 0 (length icon) 'tabi-process t icon))
    icon))

(defun tabi-process--format-proc (proc)
  "Format PROC name and command for hover tooltips."
  (let ((cmd (process-command proc)))
    (if (consp cmd)
        (format "%s (%s)" (process-name proc) (string-join cmd " "))
      (process-name proc))))

(defun tabi-process--jump (ctx)
  "Select CTX's tab and focus its first active process buffer."
  (when-let* ((proc (car (tabi-process--tab-processes ctx)))
              (buf (process-buffer proc))
              ((buffer-live-p buf)))
    (tabi-select-tab ctx)
    (if-let* ((win (get-buffer-window buf)))
        (select-window win)
      (switch-to-buffer buf))))

(defun tabi-process--interrupt (ctx)
  "Prompt to interrupt the active process in CTX's tab."
  (when-let* ((procs (tabi-process--tab-processes ctx))
              (proc (car procs)))
    (when (y-or-n-p (format "Interrupt process `%s'? " (process-name proc)))
      (interrupt-process proc)
      (tabi-schedule-redraw 0.1))))

(defun tabi-process--on-event (&rest _)
  "Schedule a coalesced redraw when process or buffer state changes."
  (tabi-schedule-redraw))

(defun tabi-process--poll ()
  "Redraw the tab bar if the set of active processes changed."
  (let ((snap (delq nil
                    (mapcar (lambda (p)
                              (when (tabi-process--active-p p)
                                (cons p (process-status p))))
                            (process-list)))))
    (unless (equal snap tabi-process--last-snapshot)
      (setq tabi-process--last-snapshot snap)
      (tabi-redraw))))

;;;; Public Segment

;;;###autoload
(defun tabi-process-segment (ctx)
  "Segment rendering a running-process indicator for tab CTX."
  (when (and (stringp tabi-process-string) (> (length tabi-process-string) 0))
    (let ((procs (tabi-process--tab-processes ctx))
          (icon (tabi-process--indicator)))
      (cond
       (procs
        (list :text icon
              :gap tabi-process-edge
              :dim tabi-process-dim
              :help (format "Running:\n  %s\nmouse-1: Jump to buffer\nmouse-3: Interrupt process"
                            (mapconcat #'tabi-process--format-proc procs "\n  "))
              :on-click #'tabi-process--jump
              :mouse-3 #'tabi-process--interrupt))
       (tabi-process-reserve
        (list :reserve icon
              :gap tabi-process-edge))
       (t nil)))))

;;;; Minor Mode

;;;###autoload
(define-minor-mode tabi-process-mode
  "Toggle the running-process indicator segment in `tabi'."
  :global t
  :group 'tabi-process
  (if tabi-process-mode
      (progn
        (unless (memq #'tabi-process-segment tabi-format)
          (setq tabi-format (append tabi-format (list #'tabi-process-segment))))
        (advice-add 'make-process :after #'tabi-process--on-event)
        (add-hook 'compilation-finish-functions #'tabi-process--on-event)
        (add-hook 'window-buffer-change-functions #'tabi-process--on-event)
        (when (and (numberp tabi-process-poll-interval)
                   (> tabi-process-poll-interval 0))
          (setq tabi-process--poll-timer
                (run-with-timer tabi-process-poll-interval
                                tabi-process-poll-interval
                                #'tabi-process--poll)))
        (tabi-redraw))
    (setq tabi-format (delq #'tabi-process-segment tabi-format))
    (advice-remove 'make-process #'tabi-process--on-event)
    (remove-hook 'compilation-finish-functions #'tabi-process--on-event)
    (remove-hook 'window-buffer-change-functions #'tabi-process--on-event)
    (when (timerp tabi-process--poll-timer)
      (cancel-timer tabi-process--poll-timer)
      (setq tabi-process--poll-timer nil))
    (setq tabi-process--last-snapshot nil)
    (tabi-redraw)))

(when (bound-and-true-p tabi-process-mode)
  (tabi-process-mode -1)
  (tabi-process-mode 1))

(provide 'tabi-process)
;;; tabi-process.el ends here
