;;; nowis-org-sm-test.el --- Review and editing boundaries -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-sm)
(require 'breadcrumb)
(require 'meow)
(require 'nowis-org-sm)

(ert-deftest nowis-org-sm-test-review-keeps-editing-and-breadcrumb ()
  (let ((org-sm-cloze-mask-functions '(nowis-org-sm-mask-breadcrumb)))
    (save-window-excursion
      (with-temp-buffer
        ;; Window history deliberately skips buffers with a leading space.
        (rename-buffer "sm-review-source.org" t)
        (switch-to-buffer (current-buffer))
        (org-mode)
        (insert "* Answer\n:PROPERTIES:\n:SRS_TYPE: cloze\n:END:\n{{Answer}}\n")
        (goto-char (point-min))
        (setq-local header-line-format '("user header"))
        (breadcrumb-local-mode 1)
        (meow-mode 1)
        (let ((source (current-buffer)) (header (copy-tree header-line-format))
              ;; Exercise a competing emulation binding, not just minor modes.
              (emulation-mode-map-alists
               (append emulation-mode-map-alists
                       (list (list (cons 'meow-normal-mode
                                         (define-keymap "r" #'meow-replace)))))))
          (unwind-protect
              (progn
                (org-sm--review-markers (list (point-marker)))
                (should (eq (current-buffer) source))
                (should-not breadcrumb-local-mode)
                (should (equal header-line-format '("user header")))
                (should (eq (key-binding "r") #'meow-replace))
                (meow-insert-mode 1)
                (dolist (key '("r" "w" "d" "?"))
                  (should (memq (key-binding key) '(self-insert-command org-self-insert-command))))
                (meow-normal-mode 1)
                (should (eq (key-binding "r") #'meow-replace))
                (org-sm)
                (org-sm-review-confirm)
                (should breadcrumb-local-mode)
                (org-sm-review-abort)
                (should (eq (current-buffer) source))
                (should breadcrumb-local-mode)
                (should (equal header-line-format header))
                (should (eq (key-binding "r") #'meow-replace)))
            (when (org-sm-review-active-p) (org-sm-review-abort))))))))

(provide 'nowis-org-sm-test)
;;; nowis-org-sm-test.el ends here
