;;; nowis-buffer-scroll-test.el --- Buffer navigation tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'popper)
(require 'nowis-buffer-scroll)

(defun nowis-buffer-scroll-test--press (command)
  "Run COMMAND across the command boundary that ends a preview."
  (let ((this-command command))
    (run-hooks 'pre-command-hook)
    (call-interactively command)))

(defmacro nowis-buffer-scroll-test--with-buffers (&rest body)
  "Create A, B, C and D in known MRU order, with A selected."
  (declare (indent 0))
  `(save-window-excursion
     (delete-other-windows)
     (let ((a (generate-new-buffer "scroll-a"))
           (b (generate-new-buffer "scroll-b"))
           (c (generate-new-buffer "scroll-c"))
           (d (generate-new-buffer "scroll-d")))
       (unwind-protect
           (progn
             (mapc #'switch-to-buffer (list d c b a))
             ,@body)
         (nowis-buffer-scroll-test--press #'ignore)
         (mapc #'kill-buffer (list a b c d))))))

(ert-deftest nowis-buffer-scroll-round-trip-preserves-history-and-point ()
  (nowis-buffer-scroll-test--with-buffers
    (insert "one\ntwo\nthree\n")
    (goto-char 6)
    (let ((before (buffer-list))
          (history (copy-tree (window-prev-buffers))))
      (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-next)
      (should (eq (current-buffer) b))
      (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-next)
      (should (eq (current-buffer) c))
      (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-previous)
      (should (eq (current-buffer) b))
      (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-previous)
      (nowis-buffer-scroll-test--press #'ignore)
      (should (eq (current-buffer) a))
      (should (= (point) 6))
      (should (equal (buffer-list) before))
      (should (equal (window-prev-buffers) history)))))

(ert-deftest nowis-buffer-scroll-commits-only-final-buffer-and-restarts ()
  (nowis-buffer-scroll-test--with-buffers
    (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-next)
    (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-next)
    (nowis-buffer-scroll-test--press #'ignore)
    (should (equal (seq-take (buffer-list) 4) (list c a b d)))
    (should (equal (mapcar #'car (seq-take (window-prev-buffers) 3))
                   (list a b d)))
    (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-next)
    (should (eq (current-buffer) a))))

(ert-deftest nowis-buffer-scroll-tab-bar-keeps-tabs-in-place-and-restores-workspaces ()
  (nowis-buffer-scroll-test--with-buffers
    (let ((focus (selected-window))
          (other (split-window-right))
          (tab-bar-format '(tab-bar-format-tabs)))
      (set-window-buffer other b)
      (set-window-parameter other 'tab-line-format 'none)
      (cl-letf (((symbol-function 'frame-parameter)
                 (lambda (_frame _parameter) 1)))
        (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-other-next)
        (let ((first (funcall (car tab-bar-format))))
          (let* ((pattern (concat (regexp-quote (buffer-name b)) " │ "
                                  (regexp-quote (buffer-name c))))
                 (pos (string-match pattern first)))
            (should pos)
            (should (memq 'shadow (get-text-property
                                   (+ pos (length (buffer-name b)) 1) 'face first))))
          (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-other-next)
          (let ((second (funcall (car tab-bar-format))))
            (dolist (buf (list b c d))
              (let* ((name (regexp-quote (buffer-name buf)))
                     (pos (string-match name first)))
                (should pos)
                (should (= pos (string-match name second)))
                (should (eq (plist-get (get-text-property pos 'face second)
                                       :inverse-video)
                            (and (eq buf d) t))))))))
      (should (eq (selected-window) focus))
      (should (eq (window-parameter other 'tab-line-format) 'none))
      (nowis-buffer-scroll-test--press #'ignore)
      (should (equal tab-bar-format '(tab-bar-format-tabs))))))

(ert-deftest nowis-buffer-scroll-tab-bar-shifts-at-the-edge ()
  (nowis-buffer-scroll-test--with-buffers
    (let ((tab-bar-format '(tab-bar-format-tabs)))
      (cl-letf (((symbol-function 'frame-parameter) (lambda (&rest _) 1))
                ((symbol-function 'frame-inner-width) (lambda (&optional _) 58)))
        (unwind-protect
            (progn
              (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-next)
              (let ((first (funcall (car tab-bar-format))))
                (should (string-search (buffer-name a) first))
                (should (string-search (buffer-name c) first))
                (should-not (string-search (buffer-name d) first)))
              (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-next)
              (should (string-search (buffer-name a) (funcall (car tab-bar-format))))
              (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-next)
              (let ((shifted (funcall (car tab-bar-format))))
                (should-not (string-search (buffer-name a) shifted))
                (should (string-search (buffer-name b) shifted))
                (should (string-search (buffer-name d) shifted)))
              (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-previous)
              (should (string-search (buffer-name b) (funcall (car tab-bar-format)))))
          (nowis-buffer-scroll-test--press #'ignore))))))

(ert-deftest nowis-buffer-scroll-echo-highlights-preview-without-a-tab-bar ()
  (nowis-buffer-scroll-test--with-buffers
    (set-window-buffer (split-window-right) b)
    (cl-letf (((symbol-function 'frame-parameter) (lambda (&rest _) 0)))
      (let ((echo (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-other-next)))
        (dolist (buf (list b c d))
          (let* ((pos (string-match (regexp-quote (buffer-name buf)) echo))
                 (face (get-text-property pos 'face echo)))
            (if (eq buf c)
                (should (plist-get face :inverse-video))
              (should-not face))))))))

(ert-deftest nowis-buffer-scroll-neighbor-keeps-focus-and-skips-visible ()
  (nowis-buffer-scroll-test--with-buffers
    (let ((focus (selected-window))
          (other (split-window-right)))
      (set-window-buffer other b)
      (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-other-next)
      (should (eq (window-buffer other) c))
      (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-other-next)
      (should (eq (window-buffer other) d))
      (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-other-previous)
      (nowis-buffer-scroll-test--press #'ignore)
      (should (eq (window-buffer other) c))
      (should (eq (selected-window) focus))
      (should (eq (current-buffer) a))
      (should (equal (seq-take (buffer-list) 4) (list a c b d)))
      (should (eq (caar (window-prev-buffers other)) b)))))

(ert-deftest nowis-buffer-scroll-cycles-all-normal-buffers-in-both-directions ()
  (nowis-buffer-scroll-test--with-buffers
    (let* ((extra (cl-loop repeat 15 collect (generate-new-buffer "scroll-extra")))
           (popup (generate-new-buffer "*scroll-popup*"))
           (hidden (generate-new-buffer " scroll-hidden"))
           (expected (cons a (remove a (seq-filter
                                         (lambda (buf)
                                           (not (string-prefix-p " " (buffer-name buf))))
                                         (buffer-list)))))
           seen)
      (unwind-protect
          (progn
            (with-current-buffer popup (setq-local popper-popup-status 'user-popup))
            (setq expected (delq popup expected))
            (dotimes (_ (length expected))
              (push (current-buffer) seen)
              (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-next))
            (should (equal (nreverse seen) expected))
            (should (eq (current-buffer) a))
            (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-previous)
            (should (eq (current-buffer) (car (last expected)))))
        (mapc #'kill-buffer (append extra (list popup hidden)))))))

(ert-deftest nowis-buffer-scroll-skips-dead-candidates-without-adding-new-ones ()
  (nowis-buffer-scroll-test--with-buffers
    (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-next)
    (kill-buffer c)
    (let ((new (generate-new-buffer "scroll-new")))
      (unwind-protect
          (progn
            (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-next)
            (should (eq (current-buffer) d))
            (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-previous)
            (should (eq (current-buffer) b)))
        (kill-buffer new)))))

(ert-deftest nowis-buffer-scroll-never-replaces-a-dedicated-neighbor ()
  (nowis-buffer-scroll-test--with-buffers
    (should-error (nowis-buffer-scroll-other-next) :type 'user-error)
    (let ((other (split-window-right)))
      (set-window-buffer other b)
      (set-window-dedicated-p other t)
      (should-error (nowis-buffer-scroll-other-next) :type 'user-error)
      (should (eq (window-buffer other) b)))))

(provide 'nowis-buffer-scroll-test)
;;; nowis-buffer-scroll-test.el ends here
