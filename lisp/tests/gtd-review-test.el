;;; gtd-review-test.el --- Archive-aware review tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'org)
(require 'org-clock)
(require 'org-agenda)
(load-file (expand-file-name "lisp/nowis-gtd.el" user-emacs-directory))

(ert-deftest gtd-today-agenda-hides-done-without-obsolete-skip-if ()
  (let* ((file (make-temp-file "gtd-today-" nil ".org"))
         (date (format-time-string "%Y-%m-%d %a"))
         (org-todo-keywords '((sequence "TODO" "|" "DONE")))
         (org-agenda-files (list file))
         ;; Read only the Agenda declaration from the canonical configuration.
         (org-agenda-custom-commands
          (with-temp-buffer
            (insert-file-contents
             (expand-file-name "init.org" user-emacs-directory))
            (goto-char (point-min))
            (re-search-forward "^(setq org-agenda-custom-commands")
            (goto-char (match-beginning 0))
            (eval (read (current-buffer)) t))))
    ;; The test starts from a minimal Org load.  Emacs normally loads the full
    ;; agenda implementation before a custom skip runs; ensure that explicitly.
    (load (locate-library "org-agenda") nil nil t)
    (unwind-protect
        (save-window-excursion
          (with-temp-file file
            (insert (format "* TODO Pending\nSCHEDULED: <%s>\n* DONE Finished\nSCHEDULED: <%s>\n" date date)))
          (org-agenda nil "g")
          (with-current-buffer org-agenda-buffer
            (should (string-match-p "Pending" (buffer-string)))
            (should-not (string-match-p "Finished" (buffer-string)))))
      (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
      (when (get-buffer "*Org Agenda*") (kill-buffer "*Org Agenda*"))
      (delete-file file))))

(ert-deftest gtd-log-time-creates-missing-done-heading ()
  (let* ((file (make-temp-file "gtd-log-time-" nil ".org"))
         (nowis/gtd-log-time-target (cons file "Done from capture")))
    (unwind-protect
        (save-window-excursion
          (save-excursion
            (nowis/gtd-log-time "25 A completed task"))
          (with-temp-buffer
            (insert-file-contents file)
            (should (string-match-p
                     (regexp-quote "* Done from capture\n** DONE A completed task\n")
                     (buffer-string)))))
      (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
      (delete-file file))))

(ert-deftest gtd-review-includes-archives-and-clips-cross-day-clocks ()
  (let* ((dir (make-temp-file "gtd-review-test-" t))
         (active (expand-file-name "action.org" dir))
         (archive (expand-file-name "gtd_archive" dir))
         (org-todo-keywords '((sequence "TODO" "STARTED" "|" "DONE")))
         ;; Tests deliberately replace fixture files behind their buffers.
         (find-file-suppress-same-file-warnings t)
         (revert-without-query (list ".*"))
         (date (format-time-string "%Y-%m-%d"))
         (yesterday (format-time-string "%Y-%m-%d" (org-time-from-absolute (1- (org-today)))))
         (files (list active archive)))
    (unwind-protect
        (save-window-excursion
          (with-temp-file active
            (insert (format "* DONE Completed\nCLOSED: [%s 10:30]\n:LOGBOOK:\nCLOCK: [%s 10:00]--[%s 10:30] => 0:30\n:END:\n* STARTED Ongoing\n:LOGBOOK:\nCLOCK: [%s 11:00]--[%s 11:20] => 0:20\n:END:\n" date date date date date)))
          (with-temp-file archive
            (insert (format "* DONE Archived\nCLOSED: [%s 00:15]\n:PROPERTIES:\n:ARCHIVE_OLPATH: Project A\n:END:\n:LOGBOOK:\nCLOCK: [%s 23:45]--[%s 00:15] => 0:30\n:END:\n" date yesterday date)))
          (let ((org-agenda-files (list active))
                (org-archive-location (concat archive "::datetree/"))
                (nowis/gtd-extra-archive-files nil))
            (nowis/review-done-by-project 1)
            (set-buffer "*Review by Project*")
            (let ((text (buffer-string)))
              (should (string-match-p "Time Spent" text))
              (should (string-match-p "Ongoing" text))
              (should (string-match-p "Archived" text))
              (should (string-match-p "1:05" text))
              (should (string-match-p "\\*\\* Project A" text))
              (should (= nowis/review-days 1))
              (nowis/review-refresh)
              (set-buffer "*Review by Project*")
              (should (string-match-p "1:05" (buffer-string))))
            ;; Move the completed task into the archive: totals stay the same.
            (with-temp-file active
              (insert (format "* STARTED Ongoing\n:LOGBOOK:\nCLOCK: [%s 11:00]--[%s 11:20] => 0:20\n:END:\n" date date)))
            (with-temp-buffer
              (insert-file-contents archive)
              (goto-char (point-max))
              (insert (format "* DONE Completed\nCLOSED: [%s 10:30]\n:LOGBOOK:\nCLOCK: [%s 10:00]--[%s 10:30] => 0:30\n:END:\n" date date date))
              (write-region (point-min) (point-max) archive nil 'silent))
            (dolist (file files)
              (with-current-buffer (find-file-noselect file)
                (revert-buffer :ignore-auto :noconfirm)))
            (set-buffer "*Review by Project*")
            (nowis/review-refresh)
            (set-buffer "*Review by Project*")
            (should (string-match-p "1:05" (buffer-string)))))
      (dolist (file files) (when (get-file-buffer file) (kill-buffer (get-file-buffer file))))
      (when (get-buffer "*Review by Project*") (kill-buffer "*Review by Project*"))
      (delete-directory dir t))))

(ert-deftest gtd-review-escapes-brackets-in-task-links ()
  (with-temp-buffer
    (org-mode)
    (setq buffer-file-name "/tmp/review [test].org")
    (insert "* DONE [inbox] 拆出主线的验证策略\nCLOSED: [2026-10-04 Sun 15:01]\n")
    (goto-char (point-min))
    (let ((line (cdr (nowis/review--entry))))
      (erase-buffer)
      (insert line)
      (goto-char (point-min))
      (search-forward "[[")
      (backward-char 2)
      (let ((link (org-element-context)))
        (should (eq (org-element-type link) 'link))
        (should (equal (org-element-property :type link) "file"))
        (should (equal (org-element-property :search-option link)
                       "*[inbox] 拆出主线的验证策略"))
        (should (equal (buffer-substring-no-properties
                        (org-element-property :contents-begin link)
                        (org-element-property :contents-end link))
                       "[inbox] 拆出主线的验证策略"))))))

(ert-deftest gtd-review-all-history-includes-undated-done ()
  (let* ((file (make-temp-file "review-all-" nil ".org"))
         (org-agenda-files (list file))
         (org-archive-location "missing-archive::")
         (nowis/gtd-extra-archive-files nil))
    (unwind-protect
        (save-window-excursion
          (with-temp-file file
            (insert "* DONE Old\nCLOSED: [2000-01-01 Sat 12:00]\n:LOGBOOK:\nCLOCK: [2000-01-01 Sat 11:30]--[2000-01-01 Sat 12:00] => 0:30\n:END:\n* DONE Undated task\n* TODO Pending\n"))
          (nowis/review-done-by-project 'all)
          (with-current-buffer "*Review by Project*"
            (should (eq nowis/review-days 'all))
            (should (string-match-p "Undated task" (buffer-string)))
            (should (string-match-p "0:30" (buffer-string)))
            (should-not (string-match-p ":tstart" (buffer-string)))
            (nowis/review-refresh)
            (should (string-match-p "Undated task" (buffer-string)))))
      (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
      (when (get-buffer "*Review by Project*") (kill-buffer "*Review by Project*"))
      (delete-file file))))

(ert-deftest gtd-active-focus-hides-blocked-parents-and-resumes-leaf ()
  (let* ((file (make-temp-file "gtd-active-tree-" nil ".org"))
         (org-todo-keywords '((sequence "TODO(t)" "NEXT(n)" "STARTED(s)" "WAIT(w)" "|" "AXED(a)" "DONE(d)")))
         (org-enforce-todo-dependencies t)
         (org-agenda-dim-blocked-tasks 'invisible)
         (org-agenda-files (list file))
         (org-agenda-custom-commands
          '(("g" "Task Agenda"
             ((todo "STARTED|NEXT"
                    ((org-agenda-overriding-header "Active Focus")
                     (org-agenda-sorting-strategy
                      '(category-keep todo-state-down priority-down)))))))))
    (unwind-protect
        (save-window-excursion
          (with-temp-file file
            (insert (concat
                     "* Projects\n"
                     "** x9 npu\n"
                     "*** llm 支持\n"
                     ":PROPERTIES:\n:CATEGORY: llm 支持\n:END:\n"
                     "**** STARTED iree 开发\n"
                     "***** STARTED 理清楚架构定义 IR\n"
                     "***** WAIT @dv 周四反馈结果\n")))
          (with-current-buffer (find-file-noselect file)
            (org-mode))
          (org-agenda nil "g")
          (with-current-buffer org-agenda-buffer
            (goto-char (point-min))
            (re-search-forward "iree 开发")
            (should (eq (get-text-property (line-beginning-position) 'invisible)
                        'org-filtered))
            (goto-char (point-min))
            (re-search-forward "理清楚架构定义 IR")
            (should-not (get-text-property (line-beginning-position) 'invisible))
            (beginning-of-line)
            (nowis/agenda-goto-project)
            (should (equal (org-get-heading t t t t) "llm 支持")))
          (nowis/gtd-resume-task)
          (should (equal (org-get-heading t t t t) "理清楚架构定义 IR")))
      (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
      (when (get-buffer "*Org Agenda*") (kill-buffer "*Org Agenda*"))
      (delete-file file))))

