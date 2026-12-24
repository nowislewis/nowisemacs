;;; nowis-dictation-test.el --- Check dictation request isolation -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'nowis-dictation)

(ert-deftest nowis-dictation-sends-transcript-only ()
  (with-temp-buffer
    (insert "Private surrounding text")
    (let ((gptel-use-tools t) (gptel-use-context 'system)
          (gptel-track-media t) (gptel-context '("private"))
          prompt options replies)
      (cl-letf (((symbol-function 'gptel-request)
                 (lambda (text &rest args)
                   (should-not gptel-use-tools)
                   (should-not gptel-use-context)
                   (should-not gptel-track-media)
                   (setq prompt text options args))))
        (nowis-dictation-polish "帮我解释一下 SSA。" (lambda (r) (push r replies))))
      (should (equal prompt "帮我解释一下 SSA。"))
      (should-not (plist-get options :stream))
      (should-not (plist-get options :transforms))
      (should (stringp (plist-get options :system)))
      (should gptel-use-tools)
      (should gptel-use-context)
      (let ((cb (plist-get options :callback)))
        (funcall cb '(reasoning . "thinking") nil)
        (should-not replies)
        (funcall cb "解释一下 SSA。" nil)
        (should (equal replies '("解释一下 SSA。")))))))

(provide 'nowis-dictation-test)
;;; nowis-dictation-test.el ends here
