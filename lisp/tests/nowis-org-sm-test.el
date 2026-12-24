;;; nowis-org-sm-test.el --- Review and editing boundaries -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-sm)
(require 'breadcrumb)
(require 'meow)
(require 'nowis-org-sm)

(ert-deftest nowis-org-sm-test-review-keeps-editing-and-restores-breadcrumb ()
  (let ((org-sm-cloze-mask-functions '(nowis-org-sm-mask-breadcrumb))
        (org-sm--current-buffer nil) (org-sm--current-card-marker nil)
        (org-sm--queue nil))
    (save-window-excursion
      (with-temp-buffer
        (org-mode)
        (insert "* Answer\n:PROPERTIES:\n:SRS_TYPE: cloze\n:END:\n{{Answer}}\n")
        (goto-char (point-min))
        (setq-local header-line-format '("user header"))
        (breadcrumb-local-mode 1)
        (meow-mode 1)
        (let ((header (copy-tree header-line-format))
              ;; Exercise a competing emulation binding, not just minor modes.
              (emulation-mode-map-alists
               (append emulation-mode-map-alists
                       (list (list (cons 'meow-normal-mode
                                         (define-keymap "r" #'meow-replace)))))))
          (unwind-protect
              (progn
                (org-sm--review-markers (list (point-marker)))
                (should-not breadcrumb-local-mode)
                (should (equal header-line-format '("user header")))
                (should (eq (key-binding "r") #'meow-replace))
                (meow-insert-mode 1)
                (dolist (key '("r" "w" "d" "?"))
                  (should (memq (key-binding key) '(self-insert-command org-self-insert-command))))
                (meow-normal-mode 1)
                (should (eq (key-binding "r") #'meow-replace))
                (org-sm-review-confirm)
                (should breadcrumb-local-mode)
                (should (equal header-line-format header))
                (org-sm-review-abort)
                (should (eq (key-binding "r") #'meow-replace))
                (breadcrumb-local-mode -1)
                (org-sm--review-markers (list (point-marker)))
                (org-sm-review-abort)
                (should-not breadcrumb-local-mode))
            (org-sm--cleanup-buffer)))))))

(provide 'nowis-org-sm-test)
;;; nowis-org-sm-test.el ends here
