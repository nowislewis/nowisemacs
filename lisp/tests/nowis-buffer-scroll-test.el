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

(ert-deftest nowis-buffer-scroll-echo-highlights-only-the-preview ()
  (nowis-buffer-scroll-test--with-buffers
    (set-window-buffer (split-window-right) b)
    (let ((echo (nowis-buffer-scroll-test--press #'nowis-buffer-scroll-other-next)))
      (dolist (buf (list b c d))
        (let* ((pos (string-match (regexp-quote (buffer-name buf)) echo))
               (face (get-text-property pos 'face echo)))
          (if (eq buf c)
              (should (plist-get face :inverse-video))
            (should-not face)))))))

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
