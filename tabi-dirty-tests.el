;;; Commentary:  -*- lexical-binding: t; -*-
(require 'ert)
(require 'tabi-dirty)

(ert-deftest tabi-dirty-test-active-file-transitions ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let ((buf (current-buffer))
            (tabi-dirty-mode t)
            (ctx (tabi--context '(current-tab (name . "A")) 1)))
        (set-window-buffer (selected-window) buf)
        (should (equal (tabi-visible-buffers ctx) (list buf)))
        (insert "changed")
        (should-not (tabi-dirty-segment ctx)) ; Modified, but not a file.
        (setq-local buffer-file-name "/tabi-test-not-read-or-written")
        (should (equal (plist-get (tabi-dirty-segment ctx) :text) "●"))
        (let ((tabi-dirty-mode nil)) (should-not (tabi-dirty-segment ctx)))
        (set-buffer-modified-p nil)
        (should-not (tabi-dirty-segment ctx))))))

(ert-deftest tabi-dirty-test-inactive-saved-layout ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let ((buf (current-buffer)) (tabi-dirty-mode t))
        (setq-local buffer-file-name "/tabi-test-not-read-or-written")
        (insert "changed")
        (set-window-buffer (selected-window) buf)
        (should (eq (window-buffer (selected-window)) buf))
        (let* ((state (window-state-get (frame-root-window) 'writable))
               (ctx (tabi--context `(tab (name . "B") (ws . ,state)) 2)))
          (set-window-buffer (selected-window) (get-buffer-create "*scratch*"))
          (should (member (buffer-name buf) (window-state-buffers state)))
          (should (eq (alist-get 'ws (plist-get ctx :tab)) state))
          (should (equal (tabi-visible-buffers ctx) (list buf)))
          (should (tabi-dirty-segment ctx))
          (should-not (tabi-visible-buffers (tabi--context '(tab (name . "C")) 3))))))))
