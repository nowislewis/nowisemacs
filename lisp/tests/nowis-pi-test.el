;;; nowis-pi-test.el --- Fleet display regression tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'nowis-pi)

(ert-deftest nowis-pi-fleet-open-binds-ret-and-the-other-window-prefix ()
  (with-temp-buffer
    (let ((session '(:name "test" :cwd "/tmp/"))
          calls)
      (insert (propertize "test" 'nowis-pi-session session))
      (goto-char (point-min))
      (cl-letf (((symbol-function 'nowis-pi--open-session)
                 (lambda (&rest args) (push args calls))))
        (call-interactively #'nowis-pi-fleet-open-at-point))
      (should (equal calls '(("test" "/tmp/" switch))))
      (should (eq (keymap-lookup nowis-pi-fleet-mode-map "RET")
                  #'nowis-pi-fleet-open-at-point))
      (should (eq (keymap-lookup nowis-pi-fleet-mode-map "4")
                  #'nowis-pi-fleet-other-window-next)))))

(defmacro nowis-pi-test--with-fleet-layout (&rest body)
  "Run BODY with Fleet beside a code window and a live session stub.
Binds `fleet', `code', `terminal' and `code-window'; display actions are
reset so assertions see stock `display-buffer' behavior."
  (declare (indent 0))
  `(let ((fleet (generate-new-buffer " *Fleet layout test*"))
         (code (generate-new-buffer " *Code layout test*"))
         (terminal (generate-new-buffer " *Pi layout test*")))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (switch-to-buffer fleet)
           (let ((code-window (split-window-right))
                 (display-buffer-alist nil)
                 (display-buffer-base-action nil)
                 ;; Stock value is (nil); `display-buffer-override-next-command'
                 ;; pushes into its car.
                 (display-buffer-overriding-action '(nil))
                 (pop-up-windows t))
             (set-window-buffer code-window code)
             (with-current-buffer terminal (setq major-mode 'ghostel-mode))
             (cl-letf (((symbol-function 'nowis-pi--find-task-buffer)
                        (lambda (&rest _) terminal))
                       ((symbol-function 'nowis-pi--buffer-attached-p)
                        (lambda (_) t))
                       ((symbol-function 'nowis-pi--cache-put) #'ignore)
                       ((symbol-function 'nowis-pi--read-meta) #'ignore)
                       ((symbol-function 'ghostel-exec)
                        (lambda (&rest _) (ert-fail "Do not respawn a live session"))))
               ,@body)))
       (kill-buffer terminal)
       (kill-buffer code)
       (kill-buffer fleet))))

(ert-deftest nowis-pi-fleet-opens-in-the-current-window ()
  "`nowis-pi-fleet' replaces the current window, never splits or steals."
  (save-window-excursion
    (delete-other-windows)
    (let ((orig (get-buffer-create " *Fleet origin test*")))
      (unwind-protect
          (progn
            (switch-to-buffer orig)
            (let ((side (split-window-right)))
              (select-window side)
              (nowis-pi-fleet)
              (should (= (length (window-list)) 2))
              (should (eq (window-buffer side) (get-buffer "*Pi Fleet*")))
              (should (eq (window-buffer (frame-first-window)) orig))))
        (kill-buffer orig)))))

(ert-deftest nowis-pi-open-switch-replaces-fleet-in-place ()
  "RET replaces the Fleet window itself; neighbor windows stay untouched."
  (require 'ghostel)
  (nowis-pi-test--with-fleet-layout
    (nowis-pi--open-session "test" "/tmp/" 'switch)
    (should (= (length (window-list)) 2))
    (should (eq (window-buffer (selected-window)) terminal))
    (should (eq (window-buffer code-window) code))
    (should-not (get-buffer-window fleet))))

(ert-deftest nowis-pi-fleet-other-window-next-reuses-showing-window ()
  "The `4' prefix reuses a window already showing the session."
  (require 'ghostel)
  (nowis-pi-test--with-fleet-layout
    (set-window-buffer code-window terminal)
    (call-interactively #'nowis-pi-fleet-other-window-next)
    (should (eq (nowis-pi--open-session "test" "/tmp/" 'switch) terminal))
    (should (= (length (window-list)) 2))
    (should (eq (window-buffer code-window) terminal))
    (should (eq (selected-window) code-window))
    (should (eq (window-buffer (get-buffer-window fleet)) fleet))
    ;; A second prefixed open reuses the same window, never a third one.
    (select-window (get-buffer-window fleet))
    (call-interactively #'nowis-pi-fleet-other-window-next)
    (nowis-pi--open-session "test" "/tmp/" 'switch)
    (should (= (length (window-list)) 2))))

(ert-deftest nowis-pi-fleet-other-window-next-splits-for-next-command ()
  "The `4' prefix splits for an unshown session, never hijacking code."
  (require 'ghostel)
  (nowis-pi-test--with-fleet-layout
    (call-interactively #'nowis-pi-fleet-other-window-next)
    (nowis-pi--open-session "test" "/tmp/" 'switch)
    (should (= (length (window-list)) 3))
    (should (get-buffer-window code))
    (should (get-buffer-window fleet))
    (should (eq (window-buffer (selected-window)) terminal))
    ;; The override is one-shot: a later open replaces in place again.
    (select-window (get-buffer-window fleet))
    (nowis-pi--open-session "test" "/tmp/" 'switch)
    (should (eq (window-buffer (selected-window)) terminal))
    (should-not (get-buffer-window fleet))))

(ert-deftest nowis-pi-side-opens-in-the-current-window ()
  "Side-chat replaces the Fleet window and leaves its neighbors untouched."
  (nowis-pi-test--with-fleet-layout
    (let ((fleet-window (selected-window))
          (session '(:name "work" :remote nil :cwd "/tmp/proj/"))
          side)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'nowis-pi--read-meta)
                       (lambda (&rest _) '(:argv-sock "/tmp/work.sock"))))
              (setq side (nowis-pi-side session)))
            (should (= (length (window-list)) 2))
            (should (eq (window-buffer fleet-window) side))
            (should (eq (selected-window) fleet-window))
            (should (eq (window-buffer code-window) code)))
        (when (buffer-live-p side) (kill-buffer side))))))

(ert-deftest nowis-pi-side-other-window-prefix-splits-for-unshown-side-chat ()
  "The Fleet `4' prefix splits for side-chat without replacing neighbors."
  (nowis-pi-test--with-fleet-layout
    (let ((session '(:name "work" :remote nil :cwd "/tmp/proj/"))
          side)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'nowis-pi--read-meta)
                       (lambda (&rest _) '(:argv-sock "/tmp/work.sock"))))
              (call-interactively #'nowis-pi-fleet-other-window-next)
              (setq side (nowis-pi-side session)))
            (should (= (length (window-list)) 3))
            (should (get-buffer-window fleet))
            (should (get-buffer-window code))
            (should (eq (window-buffer (selected-window)) side)))
        (when (buffer-live-p side) (kill-buffer side))))))

(ert-deftest nowis-pi-side-other-window-prefix-reuses-visible-side-chat ()
  "The Fleet `4' prefix reuses a window already showing side-chat."
  (nowis-pi-test--with-fleet-layout
    (let* ((session '(:name "work" :remote nil :cwd "/tmp/proj/"))
           (side (generate-new-buffer "*pi-side:work*")))
      (unwind-protect
          (progn
            (with-current-buffer side
              (setq major-mode 'ghostel-mode
                    ghostel-identity
                    (nowis-pi--side-identity nil "/tmp/work.sock")))
            (set-window-buffer code-window side)
            (cl-letf (((symbol-function 'nowis-pi--read-meta)
                       (lambda (&rest _) '(:argv-sock "/tmp/work.sock"))))
              (call-interactively #'nowis-pi-fleet-other-window-next)
              (should (eq (nowis-pi-side session) side)))
            (should (= (length (window-list)) 2))
            (should (eq (window-buffer code-window) side))
            (should (eq (selected-window) code-window))
            (should (eq (window-buffer (get-buffer-window fleet)) fleet)))
        (when (buffer-live-p side) (kill-buffer side))))))

(defmacro nowis-pi-test--with-socket-dir (dir &rest body)
  "Run BODY with an empty cache and a temporary socket directory DIR."
  (declare (indent 1))
  `(let* ((,dir (file-name-as-directory (make-temp-file "nowis-pi-test" t)))
          (nowis-pi-socket-directory ,dir)
          (nowis-pi--disk-cache (make-hash-table :test #'equal)))
     (unwind-protect (progn ,@body)
       (delete-directory ,dir t))))

(defun nowis-pi-test--write-manifest (dir name cwd)
  "Write a manifest for session NAME in DIR recording CWD."
  (with-temp-file (expand-file-name (concat name ".cwd") dir)
    (insert cwd "\n" dir name ".sock\n\nbash\n")))

(ert-deftest nowis-pi-read-meta-keeps-cwd-on-the-sessions-own-host ()
  "A manifest's directory belongs to the session's host, not the caller's."
  (nowis-pi-test--with-socket-dir dir
    (nowis-pi-test--write-manifest dir "agent" "/home/someone/proj")
    ;; Reading a local session from a remote buffer must not borrow the
    ;; TRAMP prefix of `default-directory'.
    (let ((default-directory "/ssh:nohost-nowis-pi:/tmp/"))
      (should (equal (plist-get (nowis-pi--read-meta nil "agent") :cwd)
                     "/home/someone/proj/")))))

(ert-deftest nowis-pi-session-host-comes-from-the-identity ()
  "OSC 7 may move `default-directory' to another host; the session stays."
  (nowis-pi-test--with-socket-dir dir
    (let ((buf (generate-new-buffer " *pi host test*")))
      (unwind-protect
          (progn
            (nowis-pi--cache-put nil "agent" "/tmp/proj/")
            (with-current-buffer buf
              (setq major-mode 'ghostel-mode
                    ;; What Ghostel records after `ssh' to another machine.
                    default-directory "/ssh:nohost-nowis-pi:/srv/")
              (setq-local ghostel-identity
                          (nowis-pi--task-identity nil "agent" "bash")))
            (let ((sessions (nowis-pi--all-known-sessions nil)))
              (should (= (length sessions) 1))
              (should (equal (plist-get (car sessions) :host) "local"))
              (should (equal (plist-get (car sessions) :cwd) "/tmp/proj/")))
            ;; A local `cd' still follows the shell.
            (with-current-buffer buf
              (setq default-directory "/tmp/proj/sub/"))
            (should (equal (plist-get (car (nowis-pi--all-known-sessions nil))
                                      :cwd)
                           "/tmp/proj/sub/")))
        (kill-buffer buf)))))

(ert-deftest nowis-pi-nil-scan-mode-reads-no-disk ()
  "An empty cache means scanned and empty, not unscanned."
  (nowis-pi-test--with-socket-dir dir
    (cl-letf (((symbol-function 'nowis-pi--scan-host-disk)
               (lambda (&rest _) (ert-fail "nil scan mode touched the disk"))))
      (should-not (nowis-pi--all-known-sessions nil)))))

(ert-deftest nowis-pi-consult-scans-buffers-once-for-detached-sessions ()
  "Adding disk-only sessions must not trigger a buffer scan per candidate."
  (nowis-pi-test--with-socket-dir dir
    (dolist (name '("one" "two" "three"))
      (nowis-pi-test--write-manifest dir name "/tmp"))
    (let ((nowis-pi-hosts '(nil))
          (list-buffers (symbol-function 'buffer-list))
          (scans 0))
      (cl-letf (((symbol-function 'buffer-list)
                 (lambda (&optional frame)
                   (cl-incf scans)
                   (funcall list-buffers frame))))
        (let ((items (funcall (plist-get nowis-pi-consult-source :items))))
          (should (= (length items) 3))
          (should (seq-every-p (lambda (item) (string-search "detached" item)) items))
          (should (= scans 1)))))))

(ert-deftest nowis-pi-new-names-check-the-manifest-on-disk ()
  "The cache alone would let a new session reuse a forgotten name."
  (nowis-pi-test--with-socket-dir dir
    (nowis-pi-test--write-manifest dir "taken" "/tmp")
    (should (nowis-pi--name-taken-p nil "taken"))
    (should (equal (nowis-pi--next-free-name nil "taken") "taken-2"))
    (should (equal (nowis-pi--next-free-name nil "free") "free"))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "taken")))
      (should-error (nowis-pi--read-new-spec nil "free") :type 'user-error))))

(ert-deftest nowis-pi-status-change-redraws-only-for-pi-sessions ()
  "A plain shell terminal must not schedule a Fleet redraw."
  (let (scheduled)
    (cl-letf (((symbol-function 'nowis-pi--schedule-fleet-refresh)
               (lambda () (setq scheduled t))))
      (with-temp-buffer
        (setq major-mode 'ghostel-mode)
        (setq-local ghostel-identity '((kind . shell)))
        (nowis-pi--on-status-change "working" nil nil)
        (should-not scheduled))
      (with-temp-buffer
        (setq major-mode 'ghostel-mode)
        (setq-local ghostel-identity (nowis-pi--task-identity nil "agent"))
        (nowis-pi--on-status-change "working" nil nil)
        (should scheduled)))))

(ert-deftest nowis-pi-fleet-empty-hint-follows-the-keymap ()
  "The empty Fleet repeats whatever key the keymap binds, not a literal."
  (nowis-pi-test--with-socket-dir dir
    (let ((nowis-pi-hosts '(nil)))
      (with-temp-buffer
        (let ((text (nowis-pi-fleet--render-content nil)))
          (should (string-match-p "No active Pi agents" text))
          (should (string-match-p
                   (regexp-quote (key-description
                                  (where-is-internal #'nowis-pi-new
                                                     nowis-pi-fleet-mode-map t)))
                   text))
          ;; Rebinding the command must change the hint.
          (keymap-set nowis-pi-fleet-mode-map "c" nil)
          (keymap-set nowis-pi-fleet-mode-map "N" #'nowis-pi-new)
          (unwind-protect
              (let ((rebound (nowis-pi-fleet--render-content nil)))
                (should (string-match-p "N starts one" rebound)))
            (keymap-set nowis-pi-fleet-mode-map "N" nil)
            (keymap-set nowis-pi-fleet-mode-map "c" #'nowis-pi-new)))))))

(defun nowis-pi-test--set-phase (buf phase)
  "Make Pi buffer BUF report PHASE, a `pi-activity' title such as \"done|5s\"."
  (with-current-buffer buf
    (setq-local ghostel-program-status
                (list (list "pi-activity" :state 'idle :title phase :msg phase)))))

(defun nowis-pi-test--make-session (name phase)
  "Return a Pi buffer for session NAME reporting PHASE."
  (let ((buf (generate-new-buffer (format " *pi %s*" name))))
    (with-current-buffer buf
      (setq major-mode 'ghostel-mode)
      (setq-local ghostel-identity (nowis-pi--task-identity nil name)))
    (nowis-pi-test--set-phase buf phase)
    buf))

(defmacro nowis-pi-test--with-sessions (specs &rest body)
  "Run BODY with `bufs', one attached Pi buffer per (NAME PHASE) in SPECS."
  (declare (indent 1))
  `(nowis-pi-test--with-socket-dir _dir
     (let ((bufs (mapcar (lambda (spec)
                           (apply #'nowis-pi-test--make-session spec))
                         ,specs)))
       (unwind-protect
           (cl-letf (((symbol-function 'nowis-pi--buffer-attached-p)
                      (lambda (buf) (and (memq buf bufs) t))))
             ,@body)
         (mapc #'kill-buffer bufs)))))

(defun nowis-pi-test--session-at-point ()
  "Return the name of the Fleet session at point."
  (plist-get (get-text-property (point) 'nowis-pi-session) :name))

(ert-deftest nowis-pi-fleet-lists-active-sessions-first ()
  "Most urgent first under \"Active\"; the rest of the inventory recedes."
  (nowis-pi-test--with-sessions '(("busy" "working|3s")
                                  ("finished" "done|5s")
                                  ("quiet" "idle"))
    (let* ((text (nowis-pi-fleet--render-content nil))
           (inventory (string-search "[local]" text))
           (top (substring text 0 inventory)))
      (should (string-prefix-p "Active\n" top))
      (should (< (string-search "finished" top) (string-search "busy" top)))
      (should-not (string-search "quiet" top))
      (should (memq 'shadow (ensure-list
                             (get-text-property (string-search "quiet" text)
                                                'face text))))
      (should-not (memq 'shadow (ensure-list
                                 (get-text-property
                                  (string-search "busy" text inventory)
                                  'face text)))))))

(ert-deftest nowis-pi-fleet-columns-line-up-past-a-long-name ()
  "A long name displays truncated and keeps its text; columns start at stops."
  (let ((long "refactor-the-fleet-renderer-alignment")
        (longest (nowis-pi--slugify (make-string 40 ?a))))
    (nowis-pi-test--with-sessions `((,long "working|3s") ("short" "idle")
                                    (,longest "idle"))
      (let* ((text (nowis-pi-fleet--render-content nil))
             (inventory (string-search "[local]" text))
             (pos (string-search long text inventory)))
        ;; The text stays whole, so completion and isearch still match it.
        (should pos)
        (should (equal (get-text-property pos 'display text)
                       "refactor-the-fleet-renderer-ali…"))
        (should (equal (get-text-property pos 'help-echo text) long))
        ;; Any name a session gets from Emacs shows whole.
        (dolist (name (list "short" longest))
          (should-not (get-text-property (string-search name text inventory)
                                         'display text)))
        ;; All rows start their badge column at the same stop.
        (dolist (name (list long "short" longest))
          (let ((end (+ (string-search name text inventory) (length name))))
            (should (equal (get-text-property end 'display text)
                           '(space :align-to 36)))))))))

(ert-deftest nowis-pi-fleet-name-column-narrows-to-the-longest-name ()
  "Short names keep the badge column close, in both sections alike."
  (nowis-pi-test--with-sessions '(("short" "working|3s") ("tiny" "idle"))
    (let ((text (nowis-pi-fleet--render-content nil)))
      ;; `short' has a row in "Active" and one in the inventory; `tiny' one.
      (pcase-dolist (`(,name . ,rows) '(("short" . 2) ("tiny" . 1)))
        (let ((stops (cl-loop for pos = (string-search name text 0)
                              then (string-search name text (1+ pos))
                              while pos
                              collect (get-text-property (+ pos (length name))
                                                         'display text))))
          (should (equal stops (make-list rows '(space :align-to 9)))))))))

(ert-deftest nowis-pi-detach-closes-the-terminal-and-keeps-the-session ()
  "After a detach the Fleet still lists the session, now as detached."
  (nowis-pi-test--with-sessions '(("busy" "working|3s"))
    (nowis-pi--cache-put nil "busy" "/tmp/")
    (nowis-pi-detach (car (nowis-pi--all-known-sessions nil)))
    (should-not (buffer-live-p (car bufs)))
    (let ((text (nowis-pi-fleet--render-content nil)))
      (should (string-match-p "busy +⚡ detached" text)))))

(ert-deftest nowis-pi-fleet-leaves-detached-sessions-out-of-active ()
  "A detached session's last phase, `done' here, is stale once its client left."
  (nowis-pi-test--with-sessions '(("away" "done|9s"))
    (nowis-pi--cache-put nil "away" "/tmp/")
    (cl-letf (((symbol-function 'nowis-pi--buffer-attached-p) #'ignore))
      (let ((text (nowis-pi-fleet--render-content nil)))
        (should-not (string-prefix-p "Active" text))
        (should (string-search "⚡ detached" text))))))

(ert-deftest nowis-pi-finished-subagents-leave-the-session-state-alone ()
  "A failed subagent shows on its own line; the session row keeps working."
  (nowis-pi-test--with-sessions '(("busy" "working|3s"))
    (with-current-buffer (car bufs)
      (push '("subagents/abc" :state error :title "worker" :msg "Failed")
            ghostel-program-status))
    (nowis-pi--cache-put nil "busy" "/tmp/")
    (let ((text (nowis-pi-fleet--render-content nil)))
      (should (string-match-p "busy +⚙ working" text))
      (should-not (string-match-p "busy +✖ error" text))
      (should (string-match-p "└─ worker +✖ error — Failed" text)))))

(ert-deftest nowis-pi-blocked-subagent-raises-an-idle-session ()
  "A subagent waiting on the user still puts its idle session under Active."
  (nowis-pi-test--with-sessions '(("quiet" "idle"))
    (with-current-buffer (car bufs)
      (push '("subagents/abc" :state blocked :kind question :title "worker")
            ghostel-program-status))
    (nowis-pi--cache-put nil "quiet" "/tmp/")
    (let ((text (nowis-pi-fleet--render-content nil)))
      (should (string-prefix-p "Active\n" text))
      (should (string-match-p "quiet +❓ question" text)))))

(defmacro nowis-pi-test--in-utc (&rest body)
  "Run BODY with the local time zone set to UTC."
  (declare (indent 0))
  `(let ((old (getenv "TZ")))
     (unwind-protect (progn (setenv "TZ" "UTC0") ,@body)
       (setenv "TZ" old))))

(defun nowis-pi-test--set-activity (buf title msg)
  "Make Pi buffer BUF report a `pi-activity' record with TITLE and MSG."
  (with-current-buffer buf
    (setq-local ghostel-program-status
                (list (list "pi-activity" :state 'idle :title title :msg msg)))))

(defun nowis-pi-test--row-stops (text name)
  "Return the `:align-to' stops on NAME's first row in Fleet TEXT."
  (let* ((start (string-search (concat name " ") text))
         (end (string-search "\n" text start)))
    (cl-loop for pos from start below end
             for display = (get-text-property pos 'display text)
             when (eq (car-safe display) 'space)
             collect (plist-get (cdr display) :align-to))))

(ert-deftest nowis-pi-fleet-dates-an-older-activity-change ()
  "An activity change from another day shows its date beside the badge."
  (nowis-pi-test--with-sessions '(("busy" "idle"))
    (nowis-pi-test--set-activity (car bufs) "working|21m4s (71)|1795786446"
                                 "✓ bash: sleep 600")
    (nowis-pi-test--in-utc
      (should (string-search "busy ⚙ working 21m4s (71) 11-27 "
                             (nowis-pi-fleet--render-content nil))))))

(ert-deftest nowis-pi-fleet-times-a-change-from-today ()
  "An activity change from today shows its clock time beside the badge."
  (nowis-pi-test--with-sessions '(("busy" "idle"))
    (nowis-pi-test--set-activity
     (car bufs) (format "working|3s|%d" (truncate (float-time))) "▶ bash: ls")
    (should (string-match-p "busy ⚙ working 3s [0-9][0-9]:[0-9][0-9] "
                            (nowis-pi-fleet--render-content nil)))))

(ert-deftest nowis-pi-fleet-reads-an-empty-tag-in-its-place ()
  "An idle record with no turn tag still yields its time, not a bogus tag."
  (nowis-pi-test--with-sessions '(("quiet" "idle"))
    (nowis-pi-test--set-activity (car bufs) "idle||1795786446" "Interrupted")
    (nowis-pi-test--in-utc
      (let ((text (nowis-pi-fleet--render-content nil)))
        (should (string-search "quiet ● idle 11-27 " text))
        (should-not (string-search "1795786446" text))))))

(ert-deftest nowis-pi-fleet-paths-line-up-with-and-without-a-time ()
  "A Pi on the older extension sends no time; its path keeps the column."
  (nowis-pi-test--with-sessions '(("dated" "idle") ("nodat" "idle"))
    (nowis-pi-test--set-activity (nth 0 bufs) "working|3s|1795786446" "▶ ls")
    (nowis-pi-test--set-activity (nth 1 bufs) "working|3s" "▶ ls")
    (let ((text (nowis-pi-fleet--render-content nil)))
      (should (string-search "nodat ⚙ working 3s  " text))
      ;; Names are 5 wide: badge at 9, time at 35, path at 42.
      (should (equal (nowis-pi-test--row-stops text "dated") '(9 35 42)))
      (should (equal (nowis-pi-test--row-stops text "nodat") '(9 35 42))))))

(ert-deftest nowis-pi-fleet-refresh-keeps-point-on-its-session ()
  "A shrinking \"Active\" section must not slide point onto another session."
  (nowis-pi-test--with-sessions '(("busy" "working|3s") ("quiet" "idle"))
    (with-temp-buffer
      (nowis-pi-fleet--refresh-in-place nil)
      (goto-char (point-min))
      (search-forward "[local]")
      (search-forward "quiet")
      (nowis-pi-test--set-phase (car bufs) "idle")
      (nowis-pi-fleet--refresh-in-place nil)
      (should (equal (nowis-pi-test--session-at-point) "quiet")))))

(ert-deftest nowis-pi-fleet-refresh-follows-a-session-leaving-active ()
  "Point on an \"Active\" line follows that session into the inventory."
  ;; `a-quiet' sorts first, so a line number would land on it instead.
  (nowis-pi-test--with-sessions '(("busy" "working|3s") ("a-quiet" "idle"))
    (with-temp-buffer
      (nowis-pi-fleet--refresh-in-place nil)
      (goto-char (point-min))
      (search-forward "busy")
      (nowis-pi-test--set-phase (car bufs) "idle")
      (nowis-pi-fleet--refresh-in-place nil)
      (should (equal (nowis-pi-test--session-at-point) "busy")))))

(ert-deftest nowis-pi-rows-outside-their-host-group-name-the-host ()
  "\"Active\" mixes hosts, so a remote row names its host there.
In its own host group the header already names it."
  (nowis-pi-test--with-sessions '(("deploy" "done|5s"))
    (with-current-buffer (car bufs)
      (setq-local ghostel-identity
                  (nowis-pi--task-identity "/ssh:cloud:" "deploy")))
    (let* ((text (nowis-pi-fleet--render-content nil))
           (group (string-search "[ssh:cloud]\n" text)))
      (should (string-match-p "^  deploy +✓ done 5s +\\[ssh:cloud\\] ~/  "
                              (substring text 0 group)))
      (should (string-match-p "^▼ deploy +✓ done 5s +~/$"
                              (substring text group))))))

(defmacro nowis-pi-test--with-terminal (dir &rest body)
  "Run BODY in a fresh Pi terminal buffer `term' whose directory is DIR.
`run-at-time' runs at once; `ghostel-exec' and `display-buffer' are fakes
recording into `exec-calls' (name program args directory) and `displays'."
  (declare (indent 1))
  `(let ((term (generate-new-buffer " *Pi inspector test*"))
         (exec-calls nil)
         (displays nil))
     (unwind-protect
         (with-current-buffer term
           (setq major-mode 'ghostel-mode
                 ghostel-identity (nowis-pi--task-identity nil "test" "pi")
                 default-directory ,dir)
           (cl-letf (((symbol-function 'run-at-time)
                      (lambda (_secs _repeat function) (funcall function)))
                     ((symbol-function 'nowis-pi--buffer-attached-p)
                      (lambda (_) nil))
                     ((symbol-function 'ghostel-exec)
                      (lambda (buf program args &rest _)
                        (push (list (buffer-name buf) program args
                                    (buffer-local-value 'default-directory buf))
                              exec-calls)))
                     ((symbol-function 'display-buffer)
                      (lambda (buf &optional action)
                        (push (cons buf action) displays)
                        nil)))
             ,@body))
       (kill-buffer term))))

(defconst nowis-pi-test--runner
  "/home/u/.pi/agent/npm/node_modules/pi-subagents/inspector-runner.mjs")

(ert-deftest nowis-pi-inspector-runs-the-runner-and-shows-its-buffer ()
  "The runner starts as given, and `display-buffer' alone decides placement."
  (nowis-pi-test--with-terminal "/tmp/"
    (nowis-pi-open-inspector "01a1ca0b" "false" "/usr/bin/node" nowis-pi-test--runner
                             "--run-id" "01a1ca0b-54d4" "--allow-steer" "true")
    (should (equal exec-calls
                   `(("*pi-inspect:01a1ca0b*" "/usr/bin/node"
                      (,nowis-pi-test--runner "--run-id" "01a1ca0b-54d4"
                                              "--allow-steer" "true")
                      "/tmp/"))))
    (should (equal (mapcar (lambda (d) (buffer-name (car d))) displays)
                   '("*pi-inspect:01a1ca0b*")))
    (should-not (cdr (car displays)))))

(ert-deftest nowis-pi-inspector-selects-its-window-only-when-asked ()
  (dolist (case '(("true" . t) ("false" . nil)))
    (nowis-pi-test--with-terminal "/tmp/"
      (let (selected)
        (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) 'pane))
                  ((symbol-function 'select-window) (lambda (w) (setq selected w))))
          (nowis-pi-open-inspector "k" (car case) "node" nowis-pi-test--runner))
        (should (eq (and selected t) (cdr case)))))))

(ert-deftest nowis-pi-inspector-reuses-a-live-runner ()
  "Showing again must not spawn a second runner for the same key."
  (nowis-pi-test--with-terminal "/tmp/"
    (cl-letf (((symbol-function 'nowis-pi--buffer-attached-p) (lambda (_) t)))
      (nowis-pi-open-inspector "k" "false" "node" nowis-pi-test--runner))
    (should-not exec-calls)
    (should (= (length displays) 1))))

(ert-deftest nowis-pi-inspector-spawns-on-the-terminals-host ()
  "A TRAMP terminal's inspector buffer inherits its remote directory."
  (nowis-pi-test--with-terminal "/ssh:tmp:/home/u/project/"
    (nowis-pi-open-inspector "01a1ca0b.0" "true" "node" nowis-pi-test--runner)
    (should (equal (nth 3 (car exec-calls)) "/ssh:tmp:/home/u/project/"))))

(ert-deftest nowis-pi-inspector-refuses-anything-but-the-packaged-runner ()
  "Terminal output can be forged, so it never picks the program to run."
  (nowis-pi-test--with-terminal "/tmp/"
    (nowis-pi-open-inspector "k" "true" "/bin/sh" nowis-pi-test--runner)
    (nowis-pi-open-inspector "k" "true" "node" "/tmp/evil.mjs")
    (nowis-pi-open-inspector "k" "true" "node" "/tmp/pi-subagents/inspector-runner.mjs.evil")
    (should-not exec-calls))
  (let ((plain (generate-new-buffer " *not a Pi terminal*")))
    (unwind-protect
        (with-current-buffer plain
          (cl-letf (((symbol-function 'ghostel-exec)
                     (lambda (&rest _) (ert-fail "Not a Pi terminal")))
                    ((symbol-function 'run-at-time)
                     (lambda (_s _r function) (funcall function))))
            (nowis-pi-open-inspector "k" "true" "node" nowis-pi-test--runner)))
      (kill-buffer plain))))

(ert-deftest nowis-pi-side-displays-before-exec-uses-allowlist-and-stays-out-of-fleet ()
  "Side-chat displays first, runs read-only allowlist, and is never a Fleet task."
  (nowis-pi-test--with-socket-dir dir
    (nowis-pi-test--write-manifest dir "work" "/tmp/proj")
    (let* ((events nil)
           (exec-args nil)
           (exec-id nil)
           (session (list :name "work" :remote nil :cwd "/tmp/proj/"
                          :sock (expand-file-name "work.sock" dir)))
           (buf nil))
      (unwind-protect
          (cl-letf (((symbol-function 'executable-find) (lambda (_) "/usr/bin/dtach"))
                    ((symbol-function 'ghostel-mode) (lambda () (setq major-mode 'ghostel-mode)))
                    ((symbol-function 'nowis-pi--buffer-attached-p) (lambda (_) nil))
                    ((symbol-function 'pop-to-buffer-same-window)
                     (lambda (b &rest _) (push (cons 'display (buffer-name b)) events) nil))
                    ((symbol-function 'ghostel-exec)
                     (lambda (b _prog args &optional id)
                       (push (cons 'exec (buffer-name b)) events)
                       (setq exec-args args
                             exec-id id))))
            (setq buf (nowis-pi-side session))
            (should (equal (nreverse events)
                           '((display . "*pi-side:work*")
                             (exec . "*pi-side:work*"))))
            (should-not (nowis-pi--task-buffer-p buf))
            (should (nowis-pi--side-buffer-p buf))
            (should (eq (alist-get 'kind exec-id) 'pi-side))
            (should (member "--tools" exec-args))
            (should (member nowis-pi-side-tools exec-args))
            (let ((allowed (split-string nowis-pi-side-tools "," t)))
              (should (member "session_peek" allowed))
              (should (member "session_send" allowed))
              (should (member "session_target" allowed))
              (should-not (member "side_send" allowed))
              (should-not (member "side_targets" allowed))
              (should (member "wiki_write" allowed))
              (should-not (member "bash" allowed))
              (should-not (member "edit" allowed))
              (should-not (member "write" allowed))
              (should-not (member "subagent" allowed)))
            (should (member "--no-mcp" exec-args))
            (should-not (member "--exclude-tools" exec-args))
            ;; Live reconnects rely on `dtach -A'; respawn after /quit starts fresh
            ;; (with history preserved in `--session-dir' for `/resume').
            (should (string-match-p "--session-dir" nowis-pi--side-inner-script))
            (should-not (string-match-p "--continue" nowis-pi--side-inner-script))
            (should (equal (alist-get 'main-sock exec-id)
                           (concat dir "work.sock"))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest nowis-pi-side-survives-main-session-rename-without-splitting ()
  "Renaming the main session keeps reusing the same side buffer by spawn-sock."
  (nowis-pi-test--with-socket-dir dir
    ;; Simulate a session originally spawned as `old' and renamed to `new':
    ;; `new.cwd' line 2 still records `old.sock'.
    (with-temp-file (expand-file-name "new.cwd" dir)
      (insert "/tmp/proj\n" dir "old.sock\n\nbash\n"))
    (let* ((spawn-sock (concat dir "old.sock"))
           (existing (generate-new-buffer "*pi-side:old*"))
           (exec-called nil)
           (session (list :name "new" :remote nil :cwd "/tmp/proj/"
                          :sock (expand-file-name "new.sock" dir))))
      (unwind-protect
          (progn
            (with-current-buffer existing
              (setq major-mode 'ghostel-mode
                    ghostel-identity (nowis-pi--side-identity nil spawn-sock)))
            (cl-letf (((symbol-function 'nowis-pi--buffer-attached-p)
                       (lambda (b) (eq b existing)))
                      ((symbol-function 'pop-to-buffer-same-window) (lambda (&rest _) nil))
                      ((symbol-function 'ghostel-exec)
                       (lambda (&rest _) (setq exec-called t))))
              (let ((got (nowis-pi-side session)))
                (should (eq got existing))
                (should-not exec-called)
                (should (equal (buffer-name existing) "*pi-side:new*")))))
        (when (buffer-live-p existing) (kill-buffer existing))))))

(ert-deftest nowis-pi-side-spawns-on-tramp-host-and-binds-fleet-keys ()
  "A TRAMP session spawns its side-chat on the same remote host."
  (let* ((exec-dir nil)
         (exec-args nil)
         (session (list :name "cloud-job"
                        :remote "/ssh:cloud:"
                        :cwd "/ssh:cloud:/home/u/repo/"
                        :sock "/ssh:cloud:/home/u/.local/share/nowis-pi/sockets/cloud-job.sock"))
         (buf nil))
    (unwind-protect
        (cl-letf (((symbol-function 'nowis-pi--read-meta)
                   (lambda (_r _n)
                     '(:cwd "/ssh:cloud:/home/u/repo/"
                            :argv-sock "/home/u/.local/share/nowis-pi/sockets/cloud-job.sock")))
                  ((symbol-function 'ghostel-mode) (lambda () (setq major-mode 'ghostel-mode)))
                  ((symbol-function 'nowis-pi--buffer-attached-p) (lambda (_) nil))
                  ((symbol-function 'pop-to-buffer-same-window) (lambda (&rest _) nil))
                  ((symbol-function 'ghostel-exec)
                   (lambda (b _prog args &rest _)
                     (setq exec-dir (buffer-local-value 'default-directory b)
                           exec-args args))))
          (setq buf (nowis-pi-side session))
          (should (equal exec-dir "/ssh:cloud:/home/u/repo/"))
          (should (member "/home/u/repo/" exec-args))
          (should (member "/home/u/.local/share/nowis-pi/sockets/cloud-job.sock" exec-args))
          (should (eq (keymap-lookup nowis-pi-fleet-mode-map "s") #'nowis-pi-side))
          (should (eq (keymap-lookup nowis-pi-fleet-mode-map "S") #'nowis-pi-restart))
          (should-not (keymap-lookup nowis-pi-fleet-mode-map "b")))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest nowis-pi-side-inside-side-buffer-stays-put ()
  "Calling `nowis-pi-side' inside a side-chat stays there without prompting."
  (let ((side-buf (generate-new-buffer "*pi-side:stay*")))
    (unwind-protect
        (with-current-buffer side-buf
          (setq major-mode 'ghostel-mode
                ghostel-identity (nowis-pi--side-identity nil "/tmp/work.sock"))
          (cl-letf (((symbol-function 'nowis-pi--current-session)
                     (lambda () (ert-fail "Must not re-resolve session from cwd"))))
            (should (eq (nowis-pi-side) side-buf))))
      (when (buffer-live-p side-buf) (kill-buffer side-buf)))))

(ert-deftest nowis-pi-side-kill-covers-side-buffer-context-and-scan-branches ()
  "All three branches of `nowis-pi-side-kill' work and declined prompts stop."
  (let* ((main-key "/home/u/.local/share/nowis-pi/sockets/work.sock")
         (hash (nowis-pi--side-key-hash main-key))
         (sock-base (concat hash ".sock"))
         (side-buf (generate-new-buffer "*pi-side:work*"))
         (killed nil))
    (unwind-protect
        (progn
          ;; Branch 1: inside a side-chat buffer.
          (with-current-buffer side-buf
            (setq major-mode 'ghostel-mode
                  ghostel-identity (nowis-pi--side-identity nil main-key))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                      ((symbol-function 'nowis-pi--terminate-side-sock)
                       (lambda (r s) (push (cons r s) killed))))
              (nowis-pi-side-kill)))
          (should (equal killed `((nil . ,sock-base))))

          ;; Branch 2: session at Fleet point — answering "no" must NOT fall through to scan.
          (setq killed nil)
          (let ((session (list :name "work" :remote nil :cwd "/tmp/proj/"
                               :sock main-key)))
            (with-temp-buffer
              (insert (propertize "work" 'nowis-pi-session session))
              (goto-char (point-min))
              (cl-letf (((symbol-function 'nowis-pi--read-meta)
                         (lambda (_r _n) `(:argv-sock ,main-key)))
                        ((symbol-function 'yes-or-no-p) (lambda (_) nil))
                        ((symbol-function 'completing-read)
                         (lambda (&rest _) (ert-fail "Must not fall through to socket scan")))
                        ((symbol-function 'nowis-pi--terminate-side-sock)
                         (lambda (r s) (push (cons r s) killed))))
                (nowis-pi-side-kill)))
            (should-not killed))

          ;; Branch 3: fallback socket directory scan outside any session.
          (let* ((scan-dir (file-name-as-directory (make-temp-file "side-scan" t)))
                 (nowis-pi--side-dtach-directory (directory-file-name scan-dir)))
            (unwind-protect
                (progn
                  (with-temp-file (expand-file-name "abcdef123456.sock" scan-dir) (insert ""))
                  (with-temp-buffer
                    (setq default-directory "/tmp/")
                    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "abcdef123456.sock"))
                              ((symbol-function 'yes-or-no-p) (lambda (_) t))
                              ((symbol-function 'nowis-pi--terminate-side-sock)
                               (lambda (r s) (push (cons r s) killed))))
                      (nowis-pi-side-kill)))
                  (should (equal killed '((nil . "abcdef123456.sock")))))
              (delete-directory scan-dir t))))
      (when (buffer-live-p side-buf) (kill-buffer side-buf)))))

(ert-deftest nowis-pi-terminate-side-sock-uses-stable-pattern-and-kills-buffer ()
  "Terminating a side socket kills its matching buffer and avoids `$PWD'."
  (let* ((main-key "/home/u/.local/share/nowis-pi/sockets/work.sock")
         (hash (nowis-pi--side-key-hash main-key))
         (sock-base (concat hash ".sock"))
         (side-buf (generate-new-buffer "*pi-side:work*"))
         (cmd-ran nil))
    (unwind-protect
        (progn
          (with-current-buffer side-buf
            (setq major-mode 'ghostel-mode
                  ghostel-identity (nowis-pi--side-identity nil main-key)))
          (cl-letf (((symbol-function 'nowis-pi--buffer-process) (lambda (_) nil))
                    ((symbol-function 'process-file)
                     (lambda (_prog _in _buf _disp &rest args)
                       (setq cmd-ran (cadr args))
                       0)))
            (nowis-pi--terminate-side-sock nil sock-base)
            (should-not (buffer-live-p side-buf))
            (should (string-match-p
                     (regexp-quote
                      (shell-quote-argument (concat "[p]i-companion/dtach/" sock-base)))
                     cmd-ran))
            (should-not (string-match-p "\\$PWD" cmd-ran))))
      (when (buffer-live-p side-buf) (kill-buffer side-buf)))))

(provide 'nowis-pi-test)
;;; nowis-pi-test.el ends here
