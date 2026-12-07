;;; tabi-pointer-tests.el --- ERT tests for tabi-pointer -*- lexical-binding: t; -*-

;;; Commentary:
;; Run with:
;;
;;   emacs -Q -L . \
;;     -l ./tabi.el \
;;     -l ./tabi-dirty.el \
;;     -l ./tabi-pointer.el \
;;     -l ./tabi-pointer-tests.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; These tests cover key recognition, ordered fragment splitting, passive
;; gaps, release-only dispatch, active-tab keys, and stale dirty actions.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'tabi)
(require 'tabi-pointer)
(require 'tabi-dirty)

;;;; Key recognition

(ert-deftest tabi-pointer-test-fragment-key-recognition ()
  "Recognize active and inactive action/passive fragment keys."
  (dolist (key '(tab-2-tabi-act-0
                 tab-2-tabi-part-1
                 current-tab-tabi-act-0
                 current-tab-tabi-part-1))
    (should (tabi-pointer--fragment-key-p key)))
  (dolist (key '(tab-2-tabi-act-0
                 current-tab-tabi-act-0))
    (should (tabi-pointer--fragment-key-p key t)))
  (dolist (key '(tab-2-tabi-part-1
                 current-tab-tabi-part-1))
    (should-not (tabi-pointer--fragment-key-p key t)))
  (dolist (key '(tab-2
                 current-tab
                 tabi-leading-2
                 tab-2-tabi-action-0
                 tab-2-tabi-act))
    (should-not (tabi-pointer--fragment-key-p key))))

;;;; Fragment splitting

(ert-deftest tabi-pointer-test-release-matches-command-not-slot ()
  "Release dispatch requires the same key and command."
  (let* ((tabi-mode t)
         (tabi-pointer-mode t)
         (frame (selected-frame))
         (key 'tab-2-tabi-act-0)
         (count 0)
         (cmd (lambda () (interactive) (cl-incf count)))
         (other (lambda () (interactive) (ert-fail "Ran replacement command")))
         (tab-bar--dragging-in-progress nil)
         item
         tabi-pointer--press)
    (cl-letf (((symbol-function 'tabi-pointer--frame)
               (lambda (_) frame))
              ((symbol-function 'tabi-pointer--item)
               (lambda (_) item)))
      (dolist (released
               (list (list 'tab-2 'ignore)
                     (list key other)
                     (list key cmd)))
        (setq tabi-pointer--press (list frame key cmd)
              item released)
        (tabi-pointer--up #'ignore '(mouse-1 (nil tab-bar (0 . 0) 0)))
        (should-not tabi-pointer--press)
        (should (= count (if (eq (nth 1 released) cmd) 1 0)))))))

(ert-deftest tabi-pointer-test-order-and-passive-gaps ()
  "An action fragment is isolated while passive text stays native."
  (let* ((fn (lambda (_) '(:text "●" :gap 1 :on-click ignore)))
         (calls 0)
         (provider
          (tabi-pointer--wrapped-provider
           (lambda (ctx)
             (setq calls (1+ calls))
             (funcall fn ctx))
           0)))
    (dolist (sides '(("" " label")
                     ("icon " " label")
                     ("label " "")))
      (let* ((dot (plist-get (funcall provider nil) :text))
             (caption (concat (car sides) dot (cadr sides)))
             (items
              (tabi-pointer--split-item
               (list 'tab-2 'menu-item caption 'ignore :help "native")
               '(tab (name . "A"))
               2
               (selected-frame)))
             (actions
              (seq-filter
               (lambda (item)
                 (tabi-pointer--fragment-key-p (car item) t))
               items)))
        (should (equal (mapconcat (lambda (item) (nth 2 item)) items "")
                       caption))
        (should (= (length actions) 1))
        (should (equal (nth 2 (car actions)) "●"))
        (should (assq 'tab-2 items))))
    (should (= calls 3))))

(ert-deftest tabi-pointer-test-active-fragment-keys ()
  "Active fragments use current-tab-prefixed keys."
  (let* ((provider
          (tabi-pointer--wrapped-provider
           (lambda (_) '(:text "●" :gap 1 :on-click ignore))
           0))
         (caption (plist-get (funcall provider nil) :text))
         (items
          (tabi-pointer--split-item
           (list 'current-tab 'menu-item caption 'ignore :help "native")
           '(current-tab (name . "A"))
           1
           (selected-frame)))
         (actions
          (seq-filter
           (lambda (item)
             (tabi-pointer--fragment-key-p (car item) t))
           items)))
    (should (= (length actions) 1))
    (should (eq (car (car actions)) 'current-tab-tabi-act-0))
    (should (equal (nth 2 (car actions)) "●"))))

(ert-deftest tabi-pointer-test-two-actions-and-help-only ()
  "Multiple actions remain distinct and help-only text stays passive."
  (let* ((a (tabi-pointer--wrapped-provider
             (lambda (_) '(:text "●" :on-click ignore))
             0))
         (b (tabi-pointer--wrapped-provider
             (lambda (_) '(:text "⚙" :on-click ignore))
             1))
         (h (tabi-pointer--wrapped-provider
             (lambda (_) '(:text "?" :help "Details"))
             2))
         (caption
          (mapconcat
           (lambda (provider)
             (plist-get (funcall provider nil) :text))
           (list a h b)
           " "))
         (items
          (tabi-pointer--split-item
           (list 'tab-2 'menu-item caption 'ignore :help "native")
           '(tab (name . "A"))
           2
           (selected-frame)))
         (actions
          (seq-filter
           (lambda (item)
             (tabi-pointer--fragment-key-p (car item) t))
           items))
         (help (seq-find (lambda (item)
                           (equal (nth 2 item) "?"))
                         items)))
    (should (equal (mapcar (lambda (item) (nth 2 item)) actions)
                   '("●" "⚙")))
    (should-not (eq (caar actions) (car (cadr actions))))
    (should (eq (nth 3 help) 'ignore))
    (should (equal (plist-get (nthcdr 4 help) :help) "Details"))
    (should-not (tabi-pointer--fragment-key-p (car help) t))))

;;;; Stale dirty actions

(ert-deftest tabi-pointer-test-clean-before-release-does-not-switch ()
  "A dirty action must not act after the buffer becomes clean."
  (with-temp-buffer
    (let ((buf (current-buffer))
          (tabi-mode t)
          (tabi-pointer-mode t)
          (tabi-dirty-mode t)
          (ctx (list :index 2
                     :frame (selected-frame)
                     :active nil)))
      (setq-local buffer-file-name "/tabi-test-never-written")
      (insert "changed")
      (cl-letf (((symbol-function 'tabi-visible-buffers)
                 (lambda (_) (list buf)))
                ((symbol-function 'tab-bar-select-tab)
                 (lambda (&rest _)
                   (ert-fail "Selected a now-clean tab"))))
        (let ((fn (plist-get (tabi-dirty-segment ctx) :on-click)))
          (should (functionp fn))
          (set-buffer-modified-p nil)
          (should-not (tabi-dirty-segment ctx))
          (funcall fn ctx))))))

(ert-deftest tabi-dirty-test-active-segment-declares-action ()
  "The dirty segment declares an action on an active tab too."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let ((buf (current-buffer))
            (tabi-mode t)
            (tabi-dirty-mode t)
            (ctx (tabi--context '(current-tab (name . "A")) 1)))
        (setq-local buffer-file-name "/tabi-test-active")
        (insert "changed")
        (set-window-buffer (selected-window) buf)
        (let ((spec (tabi-dirty-segment ctx)))
          (should (functionp (plist-get spec :on-click)))
          (should (equal (plist-get spec :text) "●"))
          (should (stringp (plist-get spec :help))))))))

(ert-deftest tabi-pointer-test-active-key-belongs-to-current-tab ()
  (cl-letf (((symbol-function 'tab-bar--key-to-number)
             (lambda (key)
               (cond
                ;; Native current-tab key.
                ((eq key 'current-tab) nil)

                ;; Native indexed tab and its pointer fragments.
                ((or (eq key 'tab-2)
                     (eq key 'tab-2-tabi-act-0)
                     (eq key 'tab-2-tabi-part-1))
                 2)

                ;; Unknown keys.
                (t t)))))
    ;; Active fragments must be normalized to current-tab.
    (should
     (null
      (tabi-pointer--key-to-number
       #'tab-bar--key-to-number
       'current-tab-tabi-act-0)))

    (should
     (null
      (tabi-pointer--key-to-number
       #'tab-bar--key-to-number
       'current-tab-tabi-part-1)))

    ;; Inactive fragments must be delegated unchanged.
    (should
     (= 2
        (tabi-pointer--key-to-number
         #'tab-bar--key-to-number
         'tab-2-tabi-act-0)))

    (should
     (= 2
        (tabi-pointer--key-to-number
         #'tab-bar--key-to-number
         'tab-2-tabi-part-1)))

    ;; Unknown keys remain unknown.
    (should
     (eq t
         (tabi-pointer--key-to-number
          #'tab-bar--key-to-number
          'not-a-tab-key)))))

(ert-deftest tabi-pointer-test-mode-lifecycle ()
  "Repeated toggles install one copy of each adapter and remove only ours."
  (should-not tabi-pointer-mode)
  (let* ((unrelated (lambda (&rest _) nil))
         (target 'tab-bar-mouse-down-1)
         (format-before (copy-sequence tabi-format))
         (core-before tabi-mode)
         (global-hook-before (copy-sequence (default-value 'pre-command-hook))))
    (unwind-protect
        (progn
          ;; Simulate a package that already observes the native command.
          (advice-add target :before unrelated)
          (dotimes (_ 2) (tabi-pointer-mode 1))
          (dolist (row tabi-pointer--advice)
            (let ((count 0))
              (advice-mapc (lambda (fn _props)
                             (when (eq fn (nth 2 row)) (setq count (1+ count))))
                           (car row))
              (should (= count 1))))
          (should (= 1 (cl-count #'tabi-pointer--before-command
                                 (default-value 'pre-command-hook))))
          (dotimes (_ 2) (tabi-pointer-mode -1))
          (dolist (row tabi-pointer--advice)
            (should-not (advice-member-p (nth 2 row) (car row))))
          (should (advice-member-p unrelated target))
          (should (equal (default-value 'pre-command-hook) global-hook-before))
          (should (equal tabi-format format-before))
          (should (eq tabi-mode core-before)))
      (unwind-protect (tabi-pointer-mode -1)
        (advice-remove target unrelated)))))

(ert-deftest tabi-pointer-test-new-tab-preserves-inactive-dirty-caption ()
  "Opening B must leave A's caption and its actionable dirty dot intact."
  (let ((old-tabs (frame-parameter nil 'tabs))
        (old-core tabi-mode)
        (old-pointer tabi-pointer-mode)
        (tabi-dirty-mode t)
        (tabi-format '(tabi-dirty-segment tabi-segment-label))
        (tab-bar-close-button-show nil)
        (tab-bar-tab-hints nil)
        (tab-bar-show nil)
        (tab-bar-new-tab-choice nil)
        (tab-bar-separator " ")
        (dirty (generate-new-buffer "tabi-test-dirty"))
        (clean (generate-new-buffer "tabi-test-clean")))
    (unwind-protect
        (save-window-excursion
          ;; Use a fresh frame tab list; don't rename the user's real tab A.
          (set-frame-parameter nil 'tabs nil)
          (delete-other-windows)
          (unless old-core (tabi-mode 1))
          (unless old-pointer (tabi-pointer-mode 1))
          (switch-to-buffer dirty)
          (setq-local buffer-file-name "/tabi-test-not-read-or-written.org")
          (insert "unsaved")
          (tab-bar-rename-tab "A")
          (tab-bar-new-tab-to 2)
          (switch-to-buffer clean)
          (tab-bar-rename-tab "B")
          ;; Force only the formatting pass through the graphical branch in
          ;; batch. The tabs, saved layout, providers and formatter are real.
          (let* ((items (cl-letf (((symbol-function 'display-graphic-p)
                                   (lambda (&optional _display) t)))
                          (tab-bar-format-tabs)))
                 (a (assq 'tab-1 items))
                 (b (assq 'current-tab items))
                 (actions (seq-filter
                           (lambda (item)
                             (tabi-pointer--fragment-key-p (car-safe item) t))
                           items)))
            (should a)
            (should b)
            (should (string-match-p "A" (nth 2 a)))
            (should (string-match-p "B" (nth 2 b)))
            ;; This also fails if the adapter silently takes its passive path.
            (should (= (length actions) 1))
            (should (string-prefix-p "tab-1-" (symbol-name (caar actions))))
            (should (equal (nth 2 (car actions)) "●"))
            (should (commandp (nth 3 (car actions))))))
      (unless old-pointer (tabi-pointer-mode -1))
      (unless old-core (tabi-mode -1))
      (set-frame-parameter nil 'tabs old-tabs)
      (with-current-buffer dirty (set-buffer-modified-p nil))
      (kill-buffer dirty)
      (kill-buffer clean))))

(ert-deftest tabi-pointer-test-entry-gap-outside-action ()
  (let* ((calls 0)
         (entry (list (lambda (_)
                        (setq calls (1+ calls))
                        '(:text "X" :on-click ignore :help "Action" :gap 1))
                      :gap 3))
         (tabi-format (list (tabi-pointer--wrapped-provider entry 0)
                            #'tabi-segment-label))
         (caption (tabi--caption '(:label "L")))
         (items (tabi-pointer--split-item
                 (list 'tab-2 'menu-item caption #'ignore)
                 '(tab (name . "L")) 2 (selected-frame))))
    (should (= calls 1))
    (should (equal (mapcar (lambda (item) (nth 2 item)) items) '("X" "   L")))
    (should (tabi-pointer--fragment-key-p (caar items) t))
    (should (equal (plist-get (nthcdr 4 (car items)) :help) "Action"))
    (should (eq (car (cadr items)) 'tab-2))))

(provide 'tabi-pointer-tests)
;;; tabi-pointer-tests.el ends here
