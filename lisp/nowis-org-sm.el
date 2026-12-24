;;; nowis-org-sm.el --- Keep cloze answers out of breadcrumbs -*- lexical-binding: t; -*-

;;; Code:

(declare-function breadcrumb-local-mode "breadcrumb" (&optional arg))

(defvar-local nowis-org-sm--restore-breadcrumb nil
  "Non-nil only when the current cloze suspended an active breadcrumb.")

;;;###autoload
(defun nowis-org-sm-mask-breadcrumb (hidden)
  "Suspend heading breadcrumbs while HIDDEN to avoid showing cloze answers."
  (cond
   ((and hidden (bound-and-true-p breadcrumb-local-mode))
    (breadcrumb-local-mode -1)
    (setq nowis-org-sm--restore-breadcrumb t))
   ((and (not hidden) nowis-org-sm--restore-breadcrumb)
    (setq nowis-org-sm--restore-breadcrumb nil)
    (breadcrumb-local-mode 1))))

(provide 'nowis-org-sm)
;;; nowis-org-sm.el ends here
