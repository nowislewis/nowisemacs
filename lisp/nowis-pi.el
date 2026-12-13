;;; nowis-pi.el --- Minimal Pi process fleet manager for Ghostel -*- lexical-binding: t; -*-

;; Author: Lewis Liu
;; Keywords: convenience, processes, tools

;;; Commentary:
;;
;; Minimalist, zero-worktree process fleet manager pairing `ghostel', `dtach',
;; and `magit' for Pi (`SPC a p' -> `nowis-pi-fleet').
;;
;; Architecture & Non-Obvious Invariants:
;; 1. Filesystem Manifest Truth (`~/.local/share/nowis-pi/sockets/'):
;;    Every session is a persistent shell inside `dtach' (`<name>.sock',
;;    detach `C-]'); Pi is just a command run in it.  `<name>.cwd' is the
;;    manifest that this file, `nowis-pi--inner-script' and Pi's
;;    `ghostel-inspector' share:
;;      line 1  working directory on the session's host
;;      line 2  socket path at spawn time; the `dtach' argv keeps it after
;;              `nowis-pi-rename', so it names the session's processes and
;;              finds its renamed manifest
;;      line 3  resume command, owned by the program in the shell through
;;              `$NOWIS_PI_META' (Pi writes `pi --session <uuid>' and clears
;;              it on a deliberate quit); a fresh session seeds it with the
;;              first word of its command
;;      line 4  shell command the session falls back to
;;    Interrupted sessions (power loss, reboot) are detected (`! dtach -p') and
;;    respawned as `<resume>; exec <shell>', so the script knows no program.
;; 2. Interactive Shell Bootstrap (`nowis-pi--outer-script'):
;;    Spawns via `zsh -ic' (or `ZSH_VERSION=1 bash -ic') on the execution host
;;    so user shell rc exports (`*_KEY', `VIRTUAL_ENV', `PATH') are loaded both
;;    locally and over TRAMP before `dtach' starts `pi'.  `ZSH_VERSION=1'
;;    keeps a `~/.bashrc' that runs `exec zsh' in interactive shells from
;;    discarding the `-c' script.
;; 3. OSC 7501 Telemetry & OSC 133;A Immunity (`ghostel-inspector/index.ts'):
;;    Pi's `TuiMainScreen' emits `\e]133;A\e\\' on every user message, which
;;    triggers Ghostel's `ghostel-status--drop-running' (wiping `:state working'
;;    records).  The companion Pi extension therefore publishes `pi-activity'
;;    and `pi-telemetry' with OSC `state=idle' (encoding the true phase in
;;    `:title'), and hooks `process.on("SIGWINCH")' to nudge `stdout.columns'
;;    so `dtach -r winch' reattach deterministically replays full history.

;;; Code:

(require 'cl-lib)
(require 'ghostel)
(require 'project)
(require 'seq)
(require 'subr-x)

(declare-function magit-status-setup-buffer "magit-status" (&optional directory))

(defvar consult-buffer-sources)

(defgroup nowis-pi nil
  "Pi process fleet manager for Ghostel."
  :group 'tools)

(defcustom nowis-pi-command '("pi")
  "Command and default arguments used to launch Pi."
  :type '(repeat string)
  :group 'nowis-pi)

(defcustom nowis-pi-socket-directory "~/.local/share/nowis-pi/sockets"
  "Per-host directory storing `<name>.sock' and `<name>.cwd' for active agents."
  :type 'string
  :group 'nowis-pi)

(defcustom nowis-pi-side-tools
  "read,grep,find,ls,wiki_recall,wiki_write,web_search,fetch_content,get_search_content,source_check,session_peek,session_send,session_target"
  "Comma-separated tool allowlist passed to companion side-chat Pi."
  :type 'string
  :group 'nowis-pi)

(defconst nowis-pi--side-dtach-directory "~/.local/state/pi-companion/dtach"
  "Per-host directory storing `dtach' sockets for companion side-chat Pi.")

(defconst nowis-pi--side-session-directory "~/.pi/agent/companion-sessions"
  "Per-host base directory storing persistent companion side-chat sessions.")

(defvar nowis-pi-hosts '(nil)
  "List of hosts watched by `*Pi Fleet*'.
nil is the local machine; remote hosts are TRAMP prefixes such as
\"/rpc:cloud:\" or \"/ssh:dev:\".  Fleet commands add and remove hosts at
run time, so this is a plain variable.  `init.org' registers it with
`savehist-additional-variables'.")


;;;; Socket & Session Discovery (Zero Subprocesses)

(defconst nowis-pi--name-width 32
  "Longest name `nowis-pi--slugify' gives a session; rows show it whole.")

(defun nowis-pi--slugify (text)
  "Convert TEXT into a clean session name."
  (let* ((lower (downcase (string-trim text)))
         (clean (replace-regexp-in-string "[^a-z0-9._-]+" "-" lower))
         (trimmed (replace-regexp-in-string "\\`[-.]+\\|[-.]+\\'" "" clean)))
    (if (string-empty-p trimmed)
        (format-time-string "pi-%H%M")
      (truncate-string-to-width trimmed nowis-pi--name-width nil nil ""))))

(defun nowis-pi--normalize-remote (host)
  "Normalize HOST into a TRAMP prefix (defaulting bare hosts to `/rpc:HOST:')."
  (let ((trimmed (string-trim (or host ""))))
    (cond
     ((string-empty-p trimmed) nil)
     ((file-remote-p trimmed) trimmed)
     (t (format "/rpc:%s:" (string-remove-suffix ":" trimmed))))))

(defun nowis-pi--host-key (remote)
  "Return the host key for REMOTE: its TRAMP prefix, or \"local\" for nil."
  (or remote "local"))

(defun nowis-pi--host-label (host)
  "Return the display name of HOST, a host key or TRAMP prefix.
Every view names a host this way, e.g. \"rpc:cloud\" for \"/rpc:cloud:\"."
  (string-trim host "/" ":"))

(defun nowis-pi--identity-remote (identity)
  "Return the TRAMP prefix recorded in Ghostel IDENTITY, or nil for local."
  (let ((host (alist-get 'host identity)))
    (unless (equal host "local") host)))

(defun nowis-pi--session-key (host name)
  "Return the key `HOST::NAME' that names session NAME across hosts."
  (concat host "::" name))

(defun nowis-pi--session-key-of (s)
  "Return the `HOST::NAME' key of session plist S."
  (nowis-pi--session-key (plist-get s :host) (plist-get s :name)))

(defun nowis-pi--host-connected-p (host)
  "Return non-nil if HOST (nil for local, or TRAMP prefix) is connected."
  (or (null host)
      (let ((non-essential t))
        (ignore-errors (file-remote-p host nil t)))))

(defun nowis-pi--host-socket-dir (&optional remote-prefix)
  "Return the socket directory path on REMOTE-PREFIX (nil for local).
Never initiates a TRAMP connection when REMOTE-PREFIX is offline."
  (let ((raw (concat (or remote-prefix "") nowis-pi-socket-directory)))
    (file-name-as-directory
     (if (and remote-prefix (not (nowis-pi--host-connected-p remote-prefix)))
         raw
       (let ((non-essential t)
             (default-directory (or remote-prefix "~")))
         (or (ignore-errors (expand-file-name raw)) raw))))))

(defun nowis-pi--socket-file (remote-prefix name)
  "Return the `.sock' path for session NAME on REMOTE-PREFIX."
  (concat (nowis-pi--host-socket-dir remote-prefix) name ".sock"))

(defun nowis-pi--cwd-file (remote-prefix name)
  "Return the `.cwd' metadata file path for session NAME on REMOTE-PREFIX."
  (concat (nowis-pi--host-socket-dir remote-prefix) name ".cwd"))

(defun nowis-pi--read-meta (remote-prefix name)
  "Read the `.cwd' manifest of session NAME on REMOTE-PREFIX.
Return `(:cwd CWD :argv-sock SOCK :resume CMD :cmd SHELL)'; the
Commentary describes the line layout."
  (let ((file (nowis-pi--cwd-file remote-prefix name))
        (fallback-cwd (concat (or remote-prefix "") "~/"))
        (fallback-sock (file-local-name (nowis-pi--socket-file remote-prefix name)))
        (lines nil))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file nil 0 1024)
        (setq lines (split-string (buffer-string) "\n" nil "[ \t\r]+"))))
    (let ((raw-cwd (car lines))
          (raw-sock (cadr lines))
          (raw-sid (nth 2 lines))
          (raw-cmd (nth 3 lines)))
      (list :cwd (if (or (null raw-cwd) (string-empty-p raw-cwd))
                     fallback-cwd
                   ;; Line 1 is host-local: add the session's own prefix and
                   ;; never the caller's `default-directory' one.
                   (file-name-as-directory (concat remote-prefix raw-cwd)))
            :argv-sock (if (or (null raw-sock) (string-empty-p raw-sock))
                           fallback-sock
                         raw-sock)
            :resume (and raw-sid (not (string-empty-p raw-sid)) raw-sid)
            :cmd (and raw-cmd (not (string-empty-p raw-cmd)) raw-cmd)))))

(defvar nowis-pi--disk-cache (make-hash-table :test #'equal)
  "Cached disk session plists per host key (`\"local\"' or TRAMP prefix).")

(defun nowis-pi--cached (remote name)
  "Return the cached session plist for NAME on REMOTE (nil for local)."
  (seq-find (lambda (s) (equal (plist-get s :name) name))
            (gethash (nowis-pi--host-key remote) nowis-pi--disk-cache)))

(defun nowis-pi--cache-remove (remote name)
  "Remove session NAME from `nowis-pi--disk-cache' for REMOTE (nil for local)."
  (let ((host (nowis-pi--host-key remote)))
    (puthash host
             (cl-remove-if (lambda (s) (equal (plist-get s :name) name))
                           (gethash host nowis-pi--disk-cache))
             nowis-pi--disk-cache)))

(defun nowis-pi--cache-put (remote name cwd &optional sock cmd)
  "Record session NAME in `nowis-pi--disk-cache' for REMOTE (nil for local).
CWD and SOCK fill the entry; a nil CMD keeps the cached command."
  (let* ((host (nowis-pi--host-key remote))
         (entry (list :name name
                      :cwd (file-name-as-directory cwd)
                      :remote remote
                      :host host
                      :sock (or sock (nowis-pi--socket-file remote name))
                      :cmd (or cmd (plist-get (nowis-pi--cached remote name) :cmd))
                      :sock-exists t)))
    (nowis-pi--cache-remove remote name)
    (puthash host (cons entry (gethash host nowis-pi--disk-cache))
             nowis-pi--disk-cache)))

(defun nowis-pi--scan-host-disk (remote)
  "Scan the socket directory on REMOTE (nil for local) and cache its sessions.
Bind `non-essential' so scanning never triggers a TRAMP reconnect.  Return
the new entries, or the previous ones when the scan fails."
  (when (nowis-pi--host-connected-p remote)
    (let* ((non-essential t)
           (dir (nowis-pi--host-socket-dir remote))
           (host (nowis-pi--host-key remote))
           (prev (gethash host nowis-pi--disk-cache)))
      (condition-case nil
          (let ((entries
                 (mapcar
                  (lambda (file)
                    (let* ((name (file-name-base file))
                           (known (or (nowis-pi--cached remote name)
                                      (nowis-pi--read-meta remote name))))
                      (list :name name
                            :cwd (plist-get known :cwd)
                            :remote remote
                            :host host
                            :sock (concat (file-name-sans-extension file) ".sock")
                            :cmd (plist-get known :cmd)
                            :sock-exists t)))
                  (and (file-directory-p dir)
                       (directory-files dir t "\\.cwd\\'")))))
            (puthash host entries nowis-pi--disk-cache)
            entries)
        (error prev)))))

(defun nowis-pi--all-known-sessions (&optional scan-mode)
  "Return all active Pi session plists across `nowis-pi-hosts' and live buffers.
SCAN-MODE controls filesystem/network probing:
- nil: use `nowis-pi--disk-cache' only (no disk or TRAMP I/O)
- `local': rescan local socket directory, use cache for remote hosts
- t: rescan both local and connected remote hosts."
  (let ((seen (make-hash-table :test #'equal))
        (sessions nil))
    (when (memq scan-mode '(local t))
      (nowis-pi--scan-host-disk nil))
    (when (eq scan-mode t)
      (dolist (remote nowis-pi-hosts)
        (when (and remote (nowis-pi--host-connected-p remote))
          (nowis-pi--scan-host-disk remote))))
    (dolist (buf (nowis-pi--all-task-buffers))
      (with-current-buffer buf
        ;; Take the host from the identity: Ghostel rewrites
        ;; `default-directory' from OSC 7, so a `cd' or `ssh' in the
        ;; session's shell must not move the session to another host.
        (let* ((name (alist-get 'task ghostel-identity))
               (cmd (alist-get 'cmd ghostel-identity))
               (remote (nowis-pi--identity-remote ghostel-identity))
               (host (nowis-pi--host-key remote))
               (key (nowis-pi--session-key host name))
               (sock (nowis-pi--socket-file remote name))
               (cached (nowis-pi--cached remote name))
               (cwd (if (equal (file-remote-p default-directory) remote)
                        (file-name-as-directory default-directory)
                      (or (plist-get cached :cwd) (concat remote "~/"))))
               (sock-exists
                (cond
                 ((nowis-pi--buffer-attached-p buf) t)
                 ((assoc "pi-exit" ghostel-program-status) nil)
                 (t (and cached t)))))
          (puthash key t seen)
          (push (list :name name
                      :cwd cwd
                      :remote remote
                      :host host
                      :sock sock
                      :cmd (or cmd (plist-get cached :cmd))
                      :sock-exists sock-exists
                      :buffer buf)
                sessions))))
    (dolist (remote nowis-pi-hosts)
      (when (nowis-pi--host-connected-p remote)
        (let ((host (nowis-pi--host-key remote)))
          (dolist (entry (gethash host nowis-pi--disk-cache))
            (let* ((name (plist-get entry :name))
                   (key (nowis-pi--session-key host name)))
              (unless (gethash key seen)
                (puthash key t seen)
                (push (append entry
                              (list :buffer (nowis-pi--find-task-buffer remote name)))
                      sessions)))))))
    (sort (nreverse sessions)
          (lambda (a b)
            (string< (concat (plist-get a :host) "::"
                             (plist-get a :cwd) "::"
                             (plist-get a :name))
                     (concat (plist-get b :host) "::"
                             (plist-get b :cwd) "::"
                             (plist-get b :name)))))))


;;;; Ghostel Buffer Identity & OSC 7501 Telemetry Layer

(defun nowis-pi--task-identity (remote-prefix name &optional cmd)
  "Build the canonical `ghostel-identity' alist for session NAME on REMOTE-PREFIX."
  `((kind . pi-task)
    (host . ,(nowis-pi--host-key remote-prefix))
    (task . ,name)
    ,@(and cmd `((cmd . ,cmd)))))

(defun nowis-pi--task-buffer-p (buf)
  "Return non-nil if BUF is a live Ghostel buffer running a Pi session."
  (and (buffer-live-p buf)
       (eq (alist-get 'kind (buffer-local-value 'ghostel-identity buf)) 'pi-task)
       (with-current-buffer buf (derived-mode-p 'ghostel-mode))))

(defun nowis-pi--all-task-buffers ()
  "Return all live Ghostel buffers running a Pi session."
  (seq-filter #'nowis-pi--task-buffer-p (buffer-list)))

(defun nowis-pi--find-task-buffer (remote-prefix name)
  "Find the live Ghostel buffer for session NAME on REMOTE-PREFIX, if any."
  (let ((pattern (nowis-pi--task-identity remote-prefix name)))
    (seq-find (lambda (buf)
                (ghostel-identity-match-p
                 pattern (buffer-local-value 'ghostel-identity buf)))
              (nowis-pi--all-task-buffers))))

(defun nowis-pi--buffer-process (buf)
  "Return the Ghostel process of BUF, or nil.
This is the only reader of Ghostel's private `ghostel--process'."
  (and (buffer-live-p buf) (buffer-local-value 'ghostel--process buf)))

(defun nowis-pi--buffer-attached-p (buf)
  "Return non-nil if BUF is a live Ghostel buffer with a running process."
  (process-live-p (nowis-pi--buffer-process buf)))

(defun nowis-pi--decode-activity (act)
  "Convert an immune `pi-activity' record ACT into a canonical status plist.
Its title reads PHASE|TAG|EPOCH; TAG may be empty, and a Pi running an
older extension sends no EPOCH, so `:changed-at' is then nil."
  (when act
    (let* ((raw-title (or (plist-get act :title) ""))
           ;; Keep empty fields: an idle title is "idle||EPOCH".
           (parts (split-string raw-title "|"))
           (phase (intern-soft (car parts)))
           (tag (nth 1 parts))
           (epoch (nth 2 parts))
           (msg (plist-get act :msg)))
      (when (memq phase '(working blocked done idle))
        (list :state phase
              :app "pi"
              :tag (and tag (not (string-empty-p tag)) tag)
              :changed-at (and epoch (string-match-p "\\`[0-9]+\\'" epoch)
                               (string-to-number epoch))
              :kind (and (eq phase 'blocked) 'question)
              :msg (and (not (member msg '("Idle" "idle" "working" "done"
                                           "Finished" "Interrupted")))
                        msg))))))

(defun nowis-pi--buffer-records (buf)
  "Return status and telemetry plist for live Ghostel buffer BUF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let* ((act (nowis-pi--decode-activity
                   (cdr (assoc "pi-activity" ghostel-program-status))))
             (telem (cdr (assoc "pi-telemetry" ghostel-program-status)))
             (sess (cdr (assoc "pi-session" ghostel-program-status)))
             (osc-root (cdr (assoc "" ghostel-program-status)))
             (root (cond
                    ((and osc-root (eq (plist-get osc-root :state) 'error))
                     osc-root)
                    (act act)
                    (osc-root osc-root)
                    ((nowis-pi--buffer-attached-p buf)
                     '(:state idle :app "pi"))
                    (t nil)))
             (subs (cl-loop for (id . rec) in ghostel-program-status
                            when (string-prefix-p "subagents/" id)
                            collect (cons id rec))))
        (list :root root
              :subagents (nreverse subs)
              :session-id (plist-get sess :title)
              :prompt (plist-get telem :title)
              :stats (plist-get telem :msg))))))

(defconst nowis-pi--live-states '(working blocked)
  "States of work still in progress, which a restart would interrupt.
A subagent record in any other state is a finished run that pi-subagents
keeps as history, so only these states lift a session's own state.")

(defconst nowis-pi--active-states '(blocked error done working)
  "States of the sessions `*Pi Fleet*' lists under \"Active\"; the rest dim.")

(defun nowis-pi--state-priority (state)
  "Return numeric urgency priority for OSC 7501 STATE symbol."
  (pcase state
    ('blocked 6)
    ('error 5)
    ('done 4)
    ('working 3)
    ('detached 2)
    ('idle 1)
    (_ 0)))

(defun nowis-pi--effective-status (buf &optional sock-exists)
  "Return the highest-priority status plist for BUF (or SOCK-EXISTS on disk).
The root record competes only with subagents in `nowis-pi--live-states':
a finished subagent's `done' or `error' shows on its own Fleet line."
  (cond
   ((not (buffer-live-p buf))
    (if sock-exists '(:state detached) '(:state stopped)))
   ((not (nowis-pi--buffer-attached-p buf))
    (if sock-exists '(:state detached) '(:state exited)))
   (t
    (let* ((recs (nowis-pi--buffer-records buf))
           (root (plist-get recs :root))
           (subs (seq-filter (lambda (rec)
                               (memq (plist-get rec :state) nowis-pi--live-states))
                             (mapcar #'cdr (plist-get recs :subagents))))
           (all (if root (cons root subs) subs))
           (best (car (sort (copy-sequence all)
                            (lambda (a b)
                              (> (nowis-pi--state-priority (plist-get a :state))
                                 (nowis-pi--state-priority (plist-get b :state))))))))
      (or best '(:state idle))))))

(defun nowis-pi--state-badge (state &optional kind tag)
  "Format a colored badge string for STATE, optional KIND, and turn TAG."
  (let ((base (pcase state
                ('blocked  (propertize (format "❓ %s" (or kind "blocked")) 'face 'warning))
                ('error    (propertize "✖ error" 'face 'error))
                ('done     (propertize "✓ done" 'face 'success))
                ('working  (propertize "⚙ working" 'face 'font-lock-constant-face))
                ('detached (propertize "⚡ detached" 'face 'font-lock-type-face))
                ('exited   (propertize "○ exited" 'face 'shadow))
                ('stopped  (propertize "○ stopped" 'face 'shadow))
                (_         (propertize "● idle" 'face 'default)))))
    (if (and tag (not (string-empty-p tag)))
        (concat base " " (propertize tag 'face (get-text-property 0 'face base)))
      base)))

(defvar nowis-pi--refresh-timer nil
  "Debounce timer coalescing bursty OSC 7501 updates for `*Pi Fleet*'.")

(defun nowis-pi--schedule-fleet-refresh ()
  "Coalesce a burst of updates into one redraw of a visible `*Pi Fleet*'."
  (when-let* ((fleet-buf (get-buffer "*Pi Fleet*"))
              ((get-buffer-window fleet-buf t))
              ((not (timerp nowis-pi--refresh-timer))))
    (setq nowis-pi--refresh-timer
          (run-with-timer
           0.1 nil
           (lambda ()
             (unwind-protect
                 (when-let* ((buf (get-buffer "*Pi Fleet*"))
                             ((get-buffer-window buf t)))
                   (with-current-buffer buf
                     (nowis-pi-fleet--refresh-in-place nil)))
               (setq nowis-pi--refresh-timer nil)))))))

(defun nowis-pi--on-status-change (id _old _new)
  "Drop an exited session from the cache, then coalesce a Fleet redraw.
Runs from `ghostel-program-status-functions'.  ID is \"pi-exit\" when the
session's inner script reported a clean end."
  (when (nowis-pi--task-buffer-p (current-buffer))
    (when (equal id "pi-exit")
      (nowis-pi--cache-remove (nowis-pi--identity-remote ghostel-identity)
                              (alist-get 'task ghostel-identity)))
    (nowis-pi--schedule-fleet-refresh)))


;;;; Inspector Panes for Async Subagent Runs

(defconst nowis-pi--inspector-runner-regexp "/pi-subagents/inspector-runner\\.mjs\\'"
  "Shape of the one script `nowis-pi-open-inspector' agrees to run.")

(defun nowis-pi-open-inspector (key focus program runner &rest args)
  "Show the read-only inspector for async run KEY, placed by `display-buffer'.
Called from a Pi terminal through `ghostel-eval-cmds' (`pi-inspect'), so
every argument is a string: FOCUS is \"true\" to select the pane, and
PROGRAM RUNNER ARGS... is the command pi-subagents gave the extension.
The bytes come from terminal output, which a prompt-injected file can
forge, so only `node' running pi-subagents' own runner is accepted.
`ghostel-exec' spawns on the terminal's host, so a TRAMP session's runner
runs on its own machine.

Hiding the pane keeps the runner alive for the next call; `kill-buffer'
releases it.  The runner has no quit key: a typed line is sent to the
running subagent as steering, so `q' RET does not quit."
  (when (and (nowis-pi--task-buffer-p (current-buffer))
             (equal (file-name-nondirectory program) "node")
             (string-match-p nowis-pi--inspector-runner-regexp runner))
    (let ((dir default-directory)
          (argv (cons runner args)))
      ;; Spawning from here would nest one terminal's VT parser inside another's.
      (run-at-time
       0 nil
       (lambda ()
         (let ((buf (get-buffer-create (format "*pi-inspect:%s*" key))))
           (unless (nowis-pi--buffer-attached-p buf)
             (with-current-buffer buf
               (erase-buffer)
               (setq default-directory dir)
               (ghostel-exec buf program argv)))
           (when-let* ((window (display-buffer buf))
                       ((equal focus "true")))
             (select-window window))))))))


;;;; Spawning, Reattaching & Exit Cleanup

(defconst nowis-pi--outer-script
  (concat
   "s=\"$1\";shift;[ -f ~/.profile ]&&. ~/.profile >/dev/null 2>&1;"
   "if command -v zsh >/dev/null 2>&1;then exec zsh -ic \"$s\" zsh \"$@\";"
   "elif command -v bash >/dev/null 2>&1;then ZSH_VERSION=1 exec bash -ic \"$s\" bash \"$@\";"
   "else exec sh -c \"$s\" sh \"$@\";fi")
  "Outer `sh -c' wrapper that loads login/interactive shell environment.")

(defconst nowis-pi--inner-script
  (concat
   ;; Emacs passes `~/' paths unexpanded when the host was not connected yet.
   "s=\"${1#\\~/}\";[ \"$s\" != \"$1\" ]&&s=\"$HOME/$s\";"
   "d=\"${2#\\~/}\";[ \"$d\" != \"$2\" ]&&d=\"$HOME/$d\";"
   "c=\"$3\";shift 3;cd \"$d\"||exit 1;"
   "m=\"${s%.sock}.cwd\";mkdir -p \"${s%/*}\";"
   "export PI_PROGRAM_STATUS=1 INSIDE_EMACS=ghostel NOWIS_PI_META=\"$m\";"
   "if [ -f \"$m\" ];then "
   ;; Existing session: SIGKILL its stale attach clients under the current
   ;; or spawn-time (line 2) socket name.  A client's stdin is a terminal;
   ;; the master's is /dev/null, so the master survives.  Linux-only: /proc.
   "a=$(sed -n 2p \"$m\" 2>/dev/null);"
   "for p in $(pgrep -f \"dtach -A [/]${s#/}\" 2>/dev/null) "
   "$([ -n \"$a\" ]&&[ \"$a\" != \"$s\" ]&&pgrep -f \"dtach -A [/]${a#/}\" 2>/dev/null);do "
   "[ -d \"/proc/$p\" ]&&! [ \"/proc/$p/fd/0\" -ef /dev/null ]&&kill -KILL \"$p\" 2>/dev/null;"
   "done;"
   ;; A dead master leaves its socket behind (`dtach -p' fails): respawn
   ;; from line 3, then the shell.  A live master ignores the command.
   "u=$(sed -n 3p \"$m\" 2>/dev/null);"
   "if ! dtach -p \"$s\"</dev/null >/dev/null 2>&1;then "
   "rm -f \"$s\";printf '%s\\n%s\\n%s\\n%s\\n' \"$d\" \"$s\" \"$u\" \"$c\">\"$m\";fi;"
   "set -- sh -c \"${u:+$u;}exec $c\";"
   ;; Fresh session: write the manifest, run FIRST-ARGV, then the shell.
   "else rm -f \"$s\";printf '%s\\n%s\\n%s\\n%s\\n' \"$d\" \"$s\" \"${1:-}\" \"$c\">\"$m\";"
   "if [ $# -gt 0 ];then set -- sh -c '\"$@\";exec '\"$c\" sh \"$@\";"
   "else set -- sh -c \"exec $c\";fi;fi;"
   "dtach -A \"$s\" -e \"$(printf '\\035')\" -r winch \"$@\";r=$?;"
   ;; A clean exit with a dead socket is an end, not a detach: remove the
   ;; manifest, including renamed ones matched by line 2, and report it.
   "if [ \"$r\" -eq 0 ]&&! dtach -p \"$s\"</dev/null >/dev/null 2>&1;then "
   "rm -f \"$s\" \"$m\";"
   "for f in \"${s%/*}\"/*.cwd;do "
   "[ -f \"$f\" ]&&[ \"$(sed -n 2p \"$f\")\" = \"$s\" ]&&rm -f \"$f\" \"${f%.cwd}.sock\";"
   "done;"
   "printf '\\033]7501;state=idle:id=pi-exit:app=pi\\033\\\\';"
   "fi;exit $r")
  "Inner script that `cd's into CWD and runs shell CMD under `dtach'.
Args: SOCK CWD CMD [FIRST-ARGV...].  A fresh session runs FIRST-ARGV (if any)
before CMD; an existing session attaches to SOCK or respawns the resume
command in `.cwd' line 3 before CMD.  Programs own line 3 via
`$NOWIS_PI_META'; the Commentary describes the manifest.")

(defun nowis-pi--on-buffer-exit (buf _event)
  "Refresh `*Pi Fleet*' when the Pi session in BUF exits."
  (when (nowis-pi--task-buffer-p buf)
    (nowis-pi--schedule-fleet-refresh)))

(defun nowis-pi--on-kill-buffer ()
  "Refresh `*Pi Fleet*' when a Pi session buffer is killed.
Ghostel's exit hook skips dead buffers, so a kill would otherwise leave
the session's state stale.  The debounced redraw runs after the kill."
  (when (nowis-pi--task-buffer-p (current-buffer))
    (nowis-pi--schedule-fleet-refresh)))

(defun nowis-pi--pi-argv (name &optional args prompt)
  "Return the Pi argv for session NAME with extra ARGS and initial PROMPT."
  (append nowis-pi-command (list "--name" name) args
          (and prompt (not (string-blank-p prompt)) (list prompt))))

(defun nowis-pi--open-session (name cwd &optional display-mode cmd first-argv)
  "Open or spawn Ghostel session NAME in directory CWD.
The session runs shell CMD (default: the recorded one, else
`nowis-pi--default-shell') inside `dtach'.  When a fresh session is
spawned and FIRST-ARGV is non-nil, run it first and fall back to CMD
when it exits.  DISPLAY-MODE is `switch' (default: replace the current
window, dired-style) or `background'; the Fleet's other-window prefix
(`nowis-pi-fleet-other-window-next') redirects `switch' to another window."
  (let* ((mode (or display-mode 'switch))
         (full-cwd (file-name-as-directory (expand-file-name cwd)))
         (remote (file-remote-p full-cwd))
         (existing (nowis-pi--find-task-buffer remote name))
         (live-p (nowis-pi--buffer-attached-p existing))
         (resolved-cmd (or cmd
                           (and existing
                                (alist-get 'cmd (buffer-local-value
                                                 'ghostel-identity existing)))
                           (plist-get (nowis-pi--cached remote name) :cmd)
                           (and (not remote)
                                (plist-get (nowis-pi--read-meta nil name) :cmd))
                           (nowis-pi--default-shell)))
         (buf nil))
    (unless (or live-p remote)
      (unless (executable-find "dtach")
        (user-error "`dtach' is not installed on local host")))
    (setq buf (or existing (get-buffer-create (format "*pi:%s*" name))))
    (when remote
      (cl-pushnew remote nowis-pi-hosts :test #'equal))
    (nowis-pi--cache-put remote name full-cwd nil resolved-cmd)
    ;; `ghostel-exec' spawns, locally or through TRAMP, in the buffer's
    ;; `default-directory'; neither it nor `ghostel-mode' resets it.
    (with-current-buffer buf
      (setq-local default-directory full-cwd))
    (when (eq mode 'switch)
      (with-current-buffer buf
        (unless (derived-mode-p 'ghostel-mode)
          (ghostel-mode)))
      ;; Same-window (not bare `pop-to-buffer'): deterministic in-place
      ;; replace, and it obeys `display-buffer-overriding-action' so the
      ;; Fleet's other-window prefix can redirect it.
      (pop-to-buffer-same-window buf))
    (unless live-p
      (let* ((identity (nowis-pi--task-identity remote name resolved-cmd))
             (sock (nowis-pi--socket-file remote name))
             (local-sock (file-local-name sock))
             (local-cwd (file-local-name full-cwd))
             (args (append (list "-c"
                                 nowis-pi--outer-script
                                 "sh"
                                 nowis-pi--inner-script
                                 local-sock
                                 local-cwd
                                 resolved-cmd)
                           first-argv)))
        (ghostel-exec buf "sh" args identity)))
    buf))


;;;; Contextual Session Resolution & Lifecycle Commands

(defun nowis-pi--dir-in-session-p (dir session)
  "Return non-nil if DIR is inside SESSION's `:cwd' without remote TRAMP I/O."
  (let ((remote (file-remote-p dir))
        (sess-remote (plist-get session :remote))
        (sess-cwd (plist-get session :cwd)))
    (and (equal remote sess-remote)
         (if remote
             (let ((non-essential t))
               (string-prefix-p (file-name-as-directory sess-cwd)
                                (file-name-as-directory dir)))
           (file-in-directory-p dir sess-cwd)))))

(defun nowis-pi--current-session ()
  "Resolve the session plist at point in `*Pi Fleet*', or for current buffer."
  (or (get-text-property (point) 'nowis-pi-session)
      (let* ((sessions (nowis-pi--all-known-sessions 'local))
             (exact-buf
              (and (nowis-pi--task-buffer-p (current-buffer))
                   (let ((name (alist-get 'task ghostel-identity))
                         (host (alist-get 'host ghostel-identity)))
                     (seq-find (lambda (s)
                                 (and (equal (plist-get s :name) name)
                                      (equal (plist-get s :host) host)))
                               sessions))))
             (dir-matches
              (unless exact-buf
                (cl-remove-if-not
                 (lambda (s)
                   (nowis-pi--dir-in-session-p default-directory s))
                 sessions))))
        (cond
         (exact-buf exact-buf)
         ((= (length dir-matches) 1) (car dir-matches))
         ((> (length dir-matches) 1)
          (let* ((names (mapcar (lambda (s) (cons (plist-get s :name) s)) dir-matches))
                 (choice (completing-read "Pi agent in this directory: " names nil t)))
            (alist-get choice names nil nil #'equal)))
         (t (user-error "No Pi session on this line or directory"))))))

(defun nowis-pi--initial-prompt-default ()
  "Extract a default prompt from the active region if present."
  (when (use-region-p)
    (let ((text (string-trim (buffer-substring-no-properties
                              (region-beginning) (region-end)))))
      (if buffer-file-name
          (format "In `%s` (lines %d-%d):\n```\n%s\n```\n"
                  (file-name-nondirectory buffer-file-name)
                  (line-number-at-pos (region-beginning))
                  (line-number-at-pos (region-end))
                  text)
        text))))

(defun nowis-pi--name-taken-p (remote name)
  "Return non-nil if session NAME exists on REMOTE (nil for local).
Check the manifest on disk too: the remote cache can be stale, and a reused
name would attach to the old session and drop the new command."
  (or (nowis-pi--find-task-buffer remote name)
      (nowis-pi--cached remote name)
      (file-exists-p (nowis-pi--cwd-file remote name))))

(defun nowis-pi--next-free-name (remote base-slug)
  "Return BASE-SLUG if unused on REMOTE, else `BASE-SLUG-2', `BASE-SLUG-3', etc."
  (let ((candidate base-slug)
        (n 2))
    (while (nowis-pi--name-taken-p remote candidate)
      (setq candidate (format "%s-%d" base-slug n)
            n (1+ n)))
    candidate))

(defun nowis-pi--ssh-host-candidates ()
  "Return TRAMP prefix candidates from `~/.ssh/config'.
`tramp-parse-sconfig' already skips wildcard `Host' patterns."
  (let ((config (expand-file-name "~/.ssh/config")))
    (when (file-readable-p config)
      (cl-loop for host in (delete-dups
                            (delq nil (mapcar #'cadr (tramp-parse-sconfig config))))
               append (list (format "/rpc:%s:" host)
                            (format "/ssh:%s:" host))))))

(defun nowis-pi--default-shell ()
  "Return the default shell command for command sessions."
  "bash")

(defun nowis-pi--parse-new-input (raw-input default-name)
  "Parse RAW-INPUT into `(:name NAME :args ARGS :cmd CMD)' with DEFAULT-NAME.
Leading `-flag' tokens keep DEFAULT-NAME and treat all tokens as ARGS; a `!'
delimiter (`[name] ! [cmd]') treats the remainder as a shell/CLI command
\(defaulting empty `cmd' to `nowis-pi--default-shell')."
  (let ((trimmed (string-trim (or raw-input ""))))
    (if (string-match
         "\\`\\(?:\\([^ \t!-][^ \t]*\\)[ \t]+\\)?![ \t]*\\(.*\\)\\'"
         trimmed)
        (let ((raw-name (match-string 1 trimmed))
              (raw-cmd (string-trim (match-string 2 trimmed))))
          (list :name (nowis-pi--slugify (or raw-name default-name))
                :args nil
                :cmd (if (string-empty-p raw-cmd)
                         (nowis-pi--default-shell)
                       raw-cmd)))
      (let* ((tokens (ignore-errors (split-string-shell-command trimmed)))
             (flags-only (and tokens (string-prefix-p "-" (car tokens))))
             (name (nowis-pi--slugify (if (or (null tokens) flags-only)
                                          default-name
                                        (car tokens))))
             (extra-args (if flags-only tokens (cdr tokens))))
        (list :name name :args extra-args :cmd nil)))))

(defun nowis-pi--read-new-spec (remote default-name &optional initial-input)
  "Read `[name] [-args | ! cmd]' for a new session on REMOTE, with preview.
DEFAULT-NAME fills an empty name; INITIAL-INPUT pre-fills the prompt.
Signal `user-error' if the name is taken on REMOTE."
  (let ((raw
         (minibuffer-with-setup-hook
             (lambda ()
               (let* ((pos (- (minibuffer-prompt-end) 2))
                      (ov (make-overlay pos pos))
                      (update
                       (lambda (&rest _)
                         (let* ((spec (nowis-pi--parse-new-input
                                       (minibuffer-contents-no-properties)
                                       default-name))
                                (name (plist-get spec :name))
                                (args (plist-get spec :args))
                                (cmd (plist-get spec :cmd)))
                           (overlay-put
                            ov 'before-string
                            (cond
                             (cmd (format " (name: %s, cmd: %s)" name cmd))
                             (args (format " (name: %s, args: %s)"
                                           name (string-join args " ")))
                             (t (format " (name: %s)" name))))))))
                 (funcall update)
                 (add-hook 'after-change-functions update nil t)))
           (read-string "Session [name] [-args | ! cmd]: "
                        initial-input nil default-name))))
    (let ((spec (nowis-pi--parse-new-input raw default-name)))
      ;; The inner script would attach to the old session and drop the new
      ;; command, so a taken name is an error rather than a reopen.
      (when (nowis-pi--name-taken-p remote (plist-get spec :name))
        (user-error "Pi session `%s' already exists" (plist-get spec :name)))
      spec)))

(defun nowis-pi--prompt-target-dir (remote-host prompt)
  "Read target directory with PROMPT, honoring REMOTE-HOST prefix or point."
  (let* ((at-pt (get-text-property (point) 'nowis-pi-session))
         (host-at-pt (get-text-property (point) 'nowis-pi-host))
         (host-prefix (cond
                       (remote-host
                        (nowis-pi--normalize-remote
                         (completing-read "Remote TRAMP host: "
                                          (nowis-pi--ssh-host-candidates) nil nil)))
                       ((and (null at-pt) host-at-pt)
                        host-at-pt)))
         (base-dir (cond
                    (host-prefix (concat host-prefix "~/"))
                    (at-pt (plist-get at-pt :cwd))
                    (t (if-let* ((proj (project-current nil default-directory)))
                           (project-root proj)
                         default-directory)))))
    (read-directory-name prompt base-dir nil t)))

;;;###autoload
(defun nowis-pi-new (&optional remote-host initial-input)
  "Prompt for a directory and spec, then launch a `dtach' Pi or command session.
With prefix argument REMOTE-HOST, first pick a remote TRAMP host from
`~/.ssh/config'; when invoked on a session row in `*Pi Fleet*', default to
that session's directory.  Prefix input with `! [cmd]' to run a shell or
arbitrary command instead of Pi (or use `\\[nowis-pi-run]').  INITIAL-INPUT
pre-fills the spec prompt."
  (interactive "P")
  (let* ((dir (nowis-pi--prompt-target-dir remote-host "Run in directory: "))
         (remote (file-remote-p dir))
         (base-slug (nowis-pi--slugify
                     (string-remove-prefix
                      "." (file-name-nondirectory (directory-file-name dir)))))
         (default-name (nowis-pi--next-free-name remote base-slug))
         (spec (nowis-pi--read-new-spec remote default-name initial-input))
         (prompt (nowis-pi--initial-prompt-default))
         (new-cmd (plist-get spec :cmd))
         (new-name (plist-get spec :name)))
    (nowis-pi--open-session new-name dir 'switch new-cmd
                            (unless new-cmd
                              (nowis-pi--pi-argv new-name (plist-get spec :args)
                                                 prompt)))))

;;;###autoload
(defun nowis-pi-run (&optional remote-host)
  "Launch a shell or an arbitrary CLI command in a `dtach' session.
With prefix argument REMOTE-HOST, first pick a remote TRAMP host."
  (interactive "P")
  (nowis-pi-new remote-host nil))

(defun nowis-pi--session-id (s)
  "Return the Pi conversation UUID live in session S, or nil.
Prefer the live `pi-session' OSC record, else the `--session' argument of
the recorded resume command."
  (let* ((remote (plist-get s :remote))
         (name (plist-get s :name))
         (buf (nowis-pi--find-task-buffer remote name)))
    (or (and buf (plist-get (nowis-pi--buffer-records buf) :session-id))
        (when-let* ((resume (plist-get (nowis-pi--read-meta remote name) :resume))
                    ((string-match "--session[ =]\\([^ ]+\\)" resume)))
          (match-string 1 resume)))))

;;;###autoload
(defun nowis-pi-fork (&optional session)
  "Fork SESSION's Pi conversation into a new shell session."
  (interactive)
  (let* ((s (or session (nowis-pi--current-session)))
         (parent-name (plist-get s :name))
         (remote (plist-get s :remote))
         (cwd (plist-get s :cwd))
         (session-id (nowis-pi--session-id s)))
    (unless session-id
      (user-error "Agent `%s' has no saved conversation to fork yet" parent-name))
    (let* ((default-name (nowis-pi--next-free-name remote (concat parent-name "-fork")))
           (spec (nowis-pi--read-new-spec remote default-name))
           (name (plist-get spec :name))
           (prompt (nowis-pi--initial-prompt-default)))
      (nowis-pi--open-session name cwd 'switch nil
                              (nowis-pi--pi-argv
                               name
                               (append (list "--fork" session-id)
                                       (plist-get spec :args))
                               prompt)))))


;;;; Read-Only Companion Side-Chat (`pi-companion')

(defconst nowis-pi--side-inner-script
  (concat
   "s=\"${1#\\~/}\";[ \"$s\" != \"$1\" ]&&s=\"$HOME/$s\";"
   "d=\"${2#\\~/}\";[ \"$d\" != \"$2\" ]&&d=\"$HOME/$d\";"
   "sd=\"${3#\\~/}\";[ \"$sd\" != \"$3\" ]&&sd=\"$HOME/$sd\";"
   "tk=\"${4#\\~/}\";[ \"$tk\" != \"$4\" ]&&tk=\"$HOME/$tk\";"
   "shift 4;cd \"$d\"||exit 1;"
   "mkdir -p -m 700 \"${s%/*}\" \"$sd\";"
   "for p in $(pgrep -f \"dtach -A [/]${s#/}\" 2>/dev/null);do "
   "[ -d \"/proc/$p\" ]&&! [ \"/proc/$p/fd/0\" -ef /dev/null ]&&kill -KILL \"$p\" 2>/dev/null;"
   "done;"
   "if ! dtach -p \"$s\"</dev/null >/dev/null 2>&1;then rm -f \"$s\";fi;"
   "unset NOWIS_PI_META;"
   "export INSIDE_EMACS=ghostel PI_COMPANION_MODE=side PI_COMPANION_TARGET=\"$tk\";"
   "dtach -A \"$s\" -e \"$(printf '\\035')\" -r winch \"$@\" --session-dir \"$sd\";r=$?;"
   "if [ \"$r\" -eq 0 ]&&! dtach -p \"$s\"</dev/null >/dev/null 2>&1;then rm -f \"$s\";fi;"
   "exit $r")
  "Inner script for companion side-chat sessions under `dtach'.
Args: SOCK CWD SESSION-DIR TARGET-KEY PI-ARGV...
Keeps side sessions out of `*Pi Fleet*' by unsetting `NOWIS_PI_META' and
placing `dtach' sockets in `nowis-pi--side-dtach-directory'.")

(defun nowis-pi--side-identity (remote main-key)
  "Return the Ghostel identity alist for side-chat MAIN-KEY on REMOTE."
  `((kind . pi-side)
    (host . ,(nowis-pi--host-key remote))
    (main-sock . ,main-key)))

(defun nowis-pi--side-buffer-p (buf)
  "Return non-nil if BUF is a companion side-chat buffer."
  (and (buffer-live-p buf)
       (eq (alist-get 'kind (buffer-local-value 'ghostel-identity buf)) 'pi-side)))

(defun nowis-pi--find-side-buffer (remote main-key)
  "Find the companion side-chat buffer for MAIN-KEY on REMOTE, or nil."
  (let ((host (nowis-pi--host-key remote)))
    (seq-find
     (lambda (buf)
       (and (nowis-pi--side-buffer-p buf)
            (let ((id (buffer-local-value 'ghostel-identity buf)))
              (and (equal (alist-get 'host id) host)
                   (equal (alist-get 'main-sock id) main-key)))))
     (buffer-list))))

(defun nowis-pi--side-target-key (s)
  "Return the rename-stable spawn-time socket path for main session S.
Reads `:argv-sock' from `.cwd' line 2 (which `nowis-pi--read-meta' falls
back to the expected socket path when no manifest exists yet)."
  (let* ((remote (plist-get s :remote))
         (name (plist-get s :name)))
    (plist-get (nowis-pi--read-meta remote name) :argv-sock)))

(defun nowis-pi--side-key-hash (main-key)
  "Return a 12-char hex digest of MAIN-KEY for short socket and session paths."
  (substring (secure-hash 'sha256 main-key) 0 12))

(defun nowis-pi--side-dtach-sock (hash)
  "Return the host-local `dtach' socket path for side-chat HASH."
  (concat (file-name-as-directory nowis-pi--side-dtach-directory) hash ".sock"))

(defun nowis-pi--side-session-dir (hash)
  "Return the host-local Pi `--session-dir' path for side-chat HASH."
  (concat (file-name-as-directory nowis-pi--side-session-directory) hash))

;;;###autoload
(defun nowis-pi-side (&optional session kill)
  "Open or reuse the read-only companion side-chat for SESSION.
With prefix argument KILL, stop the companion side-chat instead (calling
`nowis-pi-side-kill').  Displays `*pi-side:<name>*' in the current window;
the Fleet's `4' prefix redirects it to another window, reusing an existing
one or splitting a new one.  Keeps the side Pi alive under its own `dtach'
socket outside `*Pi Fleet*'.  Keyed by spawn-time `:argv-sock' so renaming
the main session never splits its side-chat."
  (interactive (list nil current-prefix-arg))
  (cond
   (kill
    (nowis-pi-side-kill nil session))
   ((and (null session) (nowis-pi--side-buffer-p (current-buffer)))
    (message "Already in companion side-chat `%s'" (buffer-name))
    (current-buffer))
   (t
    (let* ((s (or session (nowis-pi--current-session)))
           (name (plist-get s :name))
           (remote (plist-get s :remote))
           (cwd (file-name-as-directory (expand-file-name (plist-get s :cwd))))
           (main-key (nowis-pi--side-target-key s))
           (hash (nowis-pi--side-key-hash main-key))
           (existing (nowis-pi--find-side-buffer remote main-key))
           (live-p (nowis-pi--buffer-attached-p existing))
           (desired-name (format "*pi-side:%s*" name))
           (buf (or existing (generate-new-buffer desired-name))))
      (unless (or live-p remote)
        (unless (executable-find "dtach")
          (user-error "`dtach' is not installed on local host")))
      (with-current-buffer buf
        (setq-local default-directory cwd)
        (unless (derived-mode-p 'ghostel-mode)
          (ghostel-mode))
        (setq ghostel-identity (nowis-pi--side-identity remote main-key))
        (when (and existing (not (equal (buffer-name buf) desired-name)))
          (rename-buffer desired-name t)))
      ;; Display before spawning so Ghostel starts at real window geometry.
      ;; Match ordinary session opening while honoring Fleet's `4' prefix.
      (pop-to-buffer-same-window buf)
      (unless live-p
        (let* ((local-cwd (file-local-name cwd))
               (side-sock (nowis-pi--side-dtach-sock hash))
               (side-sdir (nowis-pi--side-session-dir hash))
               (pi-argv (append nowis-pi-command
                                (list "--tools" nowis-pi-side-tools "--no-mcp")))
               (args (append (list "-c"
                                   nowis-pi--outer-script
                                   "sh"
                                   nowis-pi--side-inner-script
                                   side-sock
                                   local-cwd
                                   side-sdir
                                   main-key)
                             pi-argv)))
          (ghostel-exec buf "sh" args (nowis-pi--side-identity remote main-key))))
      buf))))

(defun nowis-pi--terminate-side-sock (remote sock-base)
  "Kill the companion `dtach' master for SOCK-BASE (`<hash>.sock') on REMOTE."
  (let* ((default-directory (concat (or remote "") nowis-pi--side-dtach-directory "/"))
         (hash (file-name-sans-extension sock-base))
         ;; Match on the unique `pi-companion/dtach/<hash>.sock' suffix (with
         ;; `[p]' anti-self-match) instead of `$PWD', which can diverge from
         ;; `$HOME' on symlinked homes or TRAMP shells.
         (pattern (shell-quote-argument (concat "[p]i-companion/dtach/" sock-base))))
    (dolist (buf (buffer-list))
      (when (nowis-pi--side-buffer-p buf)
        (let* ((id (buffer-local-value 'ghostel-identity buf))
               (b-host (alist-get 'host id))
               (b-key (alist-get 'main-sock id)))
          (when (and (equal b-host (nowis-pi--host-key remote))
                     (stringp b-key)
                     (equal (nowis-pi--side-key-hash b-key) hash))
            (let ((kill-buffer-query-functions nil))
              (ignore-errors (delete-process (nowis-pi--buffer-process buf)))
              (kill-buffer buf))))))
    (ignore-errors
      (process-file
       "sh" nil nil nil "-c"
       (format "pkill -KILL -f %s; rm -f %s"
               pattern
               (shell-quote-argument sock-base))))))

(defun nowis-pi--session-at-context ()
  "Return the Pi session at Fleet point or in the current task buffer, or nil."
  (or (get-text-property (point) 'nowis-pi-session)
      (and (nowis-pi--task-buffer-p (current-buffer))
           (ignore-errors (nowis-pi--current-session)))))

;;;###autoload
(defun nowis-pi-side-kill (&optional remote-host session)
  "Stop a background companion side-chat `dtach' process.
When invoked inside a companion side-chat buffer without REMOTE-HOST,
terminate that side-chat.  When SESSION (or a main Pi session at point or
current buffer) has a live side-chat, target it directly; otherwise scan
`nowis-pi--side-dtach-directory' on local (or chosen remote) host."
  (interactive "P")
  (cond
   ((and (null remote-host) (nowis-pi--side-buffer-p (current-buffer)))
    (let* ((id ghostel-identity)
           (remote (nowis-pi--identity-remote id))
           (main-key (alist-get 'main-sock id))
           (sock-base (concat (nowis-pi--side-key-hash main-key) ".sock")))
      (when (yes-or-no-p (format "Kill companion side-chat `%s'? " (buffer-name)))
        (nowis-pi--terminate-side-sock remote sock-base)
        (message "Killed companion side-chat `%s'" (buffer-name)))))
   ((and (null remote-host)
         (let* ((s (or session (nowis-pi--session-at-context)))
                (remote (and s (plist-get s :remote)))
                (main-key (and s (nowis-pi--side-target-key s)))
                (hash (and main-key (nowis-pi--side-key-hash main-key)))
                (sock-base (and hash (concat hash ".sock")))
                (sock-file (and sock-base
                                (concat (or remote "")
                                        nowis-pi--side-dtach-directory "/"
                                        sock-base))))
           (when (and s (or (nowis-pi--find-side-buffer remote main-key)
                            (and sock-file (file-exists-p sock-file))))
             (when (yes-or-no-p
                    (format "Kill companion side-chat for `%s'? " (plist-get s :name)))
               (nowis-pi--terminate-side-sock remote sock-base)
               (message "Killed companion side-chat for `%s'" (plist-get s :name)))
             t))))
   (t
    (let* ((remote (cond
                    (remote-host
                     (nowis-pi--normalize-remote
                      (completing-read "Remote TRAMP host for side-chats: "
                                       (nowis-pi--ssh-host-candidates) nil nil)))
                    ((get-text-property (point) 'nowis-pi-session)
                     (plist-get (get-text-property (point) 'nowis-pi-session) :remote))
                    ((get-text-property (point) 'nowis-pi-host)
                     (get-text-property (point) 'nowis-pi-host))
                    (t (file-remote-p default-directory))))
           (dir (concat (or remote "") nowis-pi--side-dtach-directory "/"))
           (socks (and (file-directory-p dir)
                       (directory-files dir nil "\\.sock\\'"))))
      (unless socks
        (user-error "No companion side-chat sockets on %s"
                    (nowis-pi--host-label (nowis-pi--host-key remote))))
      (let ((picked (completing-read
                     (format "Kill side-chat socket on %s: "
                             (nowis-pi--host-label (nowis-pi--host-key remote)))
                     (cons "ALL" socks) nil t)))
        (when (yes-or-no-p (format "Kill companion side-chat `%s'? " picked))
          (dolist (s (if (equal picked "ALL") socks (list picked)))
            (nowis-pi--terminate-side-sock remote s))
          (message "Killed companion side-chat(s): %s" picked)))))))

;;;###autoload
(defun nowis-pi-rename (&optional session new-name)
  "Rename SESSION to NEW-NAME across its socket and Ghostel buffer."
  (interactive)
  (let* ((s (or session (nowis-pi--current-session)))
         (old-name (plist-get s :name))
         (remote (plist-get s :remote))
         (cwd (plist-get s :cwd))
         (cmd (plist-get s :cmd))
         (raw-new (or new-name
                      (read-string (format "Rename `%s' to: " old-name) old-name)))
         (clean-new (nowis-pi--slugify raw-new)))
    (when (or (string-empty-p clean-new) (equal clean-new old-name))
      (user-error "Name unchanged"))
    (let ((old-sock (nowis-pi--socket-file remote old-name))
          (new-sock (nowis-pi--socket-file remote clean-new))
          (old-cwd  (nowis-pi--cwd-file remote old-name))
          (new-cwd  (nowis-pi--cwd-file remote clean-new))
          (buf      (nowis-pi--find-task-buffer remote old-name)))
      (when (or (file-exists-p new-cwd) (file-exists-p new-sock))
        (user-error "An agent named `%s' already exists" clean-new))
      (when (file-exists-p old-sock)
        (rename-file old-sock new-sock))
      (when (file-exists-p old-cwd)
        (rename-file old-cwd new-cwd))
      (nowis-pi--cache-remove remote old-name)
      (nowis-pi--cache-put remote clean-new cwd new-sock cmd)
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (setq ghostel-identity (nowis-pi--task-identity remote clean-new cmd))
          (rename-buffer (format "*pi:%s*" clean-new) t)
          (force-mode-line-update t)))
      (nowis-pi--schedule-fleet-refresh)
      (message "Renamed agent `%s' -> `%s'" old-name clean-new))))

(defun nowis-pi--session-detail (s root)
  "Return the human-readable activity or command summary for session S and ROOT."
  (let ((r-msg (and root (plist-get root :msg)))
        (cmd (plist-get s :cmd))
        (name (plist-get s :name)))
    (cond
     ((and r-msg (not (equal r-msg name))) r-msg)
     ((and cmd (not (equal cmd (nowis-pi--default-shell))))
      (format "$ %s" cmd))
     (t nil))))

(defun nowis-pi--fit-column (text width)
  "Return TEXT shown at most WIDTH columns wide, its characters kept whole.
Overlong TEXT still matches in completion and isearch, but displays
truncated with an ellipsis; its `help-echo' shows it whole."
  (if (<= (string-width text) width)
      text
    (propertize text
                'display (truncate-string-to-width text width nil nil "…")
                'help-echo (substring-no-properties text))))

(defun nowis-pi--name-column-width (sessions)
  "Return the name column width for a view listing SESSIONS.
The widest name sets it, so a view of short names keeps its paths in sight;
names change only when sessions come, go or get renamed, so status updates
never move the columns.  `nowis-pi--name-width' caps it."
  (min nowis-pi--name-width
       (apply #'max 0 (mapcar (lambda (s) (string-width (plist-get s :name)))
                              sessions))))

(defun nowis-pi--session-headline (s name-width &optional show-detail host-shown)
  "Format the single-line summary for session S, its name NAME-WIDTH wide.
Include detail if SHOW-DETAIL is non-nil.  A remote session's row names
its host, as the session key does, unless HOST-SHOWN says the view around
it already does, as a host group in `*Pi Fleet*' does.  Beside the badge
stands when Pi last changed its activity: the clock time if today, else
the date, since a state may be long stale."
  (let* ((name (plist-get s :name))
         (remote (plist-get s :remote))
         (raw-cwd (plist-get s :cwd))
         (abbr-cwd (if (and remote (not (nowis-pi--host-connected-p remote)))
                       raw-cwd
                     (let ((non-essential t))
                       (or (ignore-errors (abbreviate-file-name raw-cwd)) raw-cwd))))
         (host-tag (and remote (not host-shown)
                        (concat (propertize
                                 (format "[%s]" (nowis-pi--host-label remote))
                                 'face 'font-lock-keyword-face)
                                " ")))
         (buf (plist-get s :buffer))
         (eff (nowis-pi--effective-status buf (plist-get s :sock-exists)))
         (records (nowis-pi--buffer-records buf))
         (root (plist-get records :root))
         (badge (nowis-pi--state-badge (plist-get eff :state)
                                       (plist-get eff :kind)
                                       (and root (plist-get root :tag))))
         (changed-at (and root (plist-get root :changed-at)))
         (stamp (if changed-at
                    (format-time-string
                     (if (equal (format-time-string "%F" changed-at)
                                (format-time-string "%F"))
                         "%H:%M"
                       "%m-%d")
                     changed-at)
                  ""))
         (detail (nowis-pi--session-detail s root))
         (badge-col (+ 2 name-width 2))
         (stamp-col (+ badge-col 26)))
    ;; `:align-to' counts from the window's left edge, so every row of a view
    ;; lines up whatever its prefix (`▼ ' in the Fleet) and whatever pixel
    ;; width the font gives a badge's symbol.  Fields fit before the next stop
    ;; from a prefix of up to 2 columns.  The badge column stays fixed: its
    ;; timer changes on every update and would shake the paths.  A row with
    ;; no time keeps the time column, blank, so its path still lines up.
    (concat (nowis-pi--fit-column (propertize name 'face 'bold) name-width)
            (propertize " " 'display `(space :align-to ,badge-col))
            (nowis-pi--fit-column badge 24)
            (propertize " " 'display `(space :align-to ,stamp-col))
            (propertize stamp 'face 'shadow)
            (propertize " " 'display `(space :align-to ,(+ stamp-col 7)))
            (or host-tag "")
            (file-local-name abbr-cwd)
            (if (and show-detail detail)
                (propertize (concat "  — " detail) 'face 'font-lock-doc-face)
              ""))))

(defvar nowis-pi-consult-source
  `(:name     "Pi Agent"
    :narrow   ?p
    :category nowis-pi-session
    :face     font-lock-keyword-face
    :action   ,(lambda (cand)
                 (when-let* ((s (get-text-property 0 'nowis-pi-session cand)))
                   (nowis-pi--open-session (plist-get s :name)
                                           (plist-get s :cwd))))
    :items    ,(lambda ()
                 (let* ((sessions (nowis-pi--all-known-sessions 'local))
                        (width (nowis-pi--name-column-width sessions)))
                   (mapcar (lambda (s)
                             (propertize (nowis-pi--session-headline s width t)
                                         'nowis-pi-session s))
                           sessions))))
  "`consult-buffer' source for active and detached Pi agent sessions.")

;;;###autoload
(defun nowis-pi-detach (&optional session)
  "Close SESSION's terminal in Emacs while its program keeps running.
Killing the buffer ends only the `dtach' client, so `*Pi Fleet*' then lists
the session as detached and `nowis-pi-fleet-attach-at-point' reattaches it."
  (interactive)
  (let* ((s (or session (nowis-pi--current-session)))
         (name (plist-get s :name))
         (buf (nowis-pi--find-task-buffer (plist-get s :remote) name)))
    (if (not (buffer-live-p buf))
        (message "Pi agent `%s' is already detached" name)
      (let ((attached (nowis-pi--buffer-attached-p buf))
            (kill-buffer-query-functions nil))
        (kill-buffer buf)
        (message (if attached
                     "Detached Pi agent `%s'; it keeps running"
                   "Closed the terminal of Pi agent `%s'")
                 name)))))

;;;###autoload
(defun nowis-pi-review (&optional session)
  "Open Magit status in SESSION's directory."
  (interactive)
  (let ((s (or session (nowis-pi--current-session))))
    (magit-status-setup-buffer (plist-get s :cwd))))

;;;###autoload
(defun nowis-pi-dired (&optional session)
  "Open Dired in SESSION's working directory."
  (interactive)
  (let ((s (or session (nowis-pi--current-session))))
    (dired (plist-get s :cwd))))

(defun nowis-pi--terminate-session (s &optional keep-meta)
  "Kill session S's buffer, dtach/Pi processes and `.sock' file.
Unless KEEP-META is non-nil, also delete its `.cwd' manifest and cache entry."
  (let* ((name (plist-get s :name))
         (remote (plist-get s :remote))
         (argv-sock (plist-get (nowis-pi--read-meta remote name) :argv-sock))
         (local-sock (file-local-name (plist-get s :sock)))
         ;; `[/]...' still matches the path but not this `sh -c' command
         ;; line itself, so `pkill -f' cannot kill its own cleanup shell.
         (pattern (lambda (path)
                    (shell-quote-argument (concat "[/]" (substring path 1)))))
         (buf (nowis-pi--find-task-buffer remote name)))
    (when (buffer-live-p buf)
      (let ((kill-buffer-query-functions nil))
        (ignore-errors (delete-process (nowis-pi--buffer-process buf)))
        (kill-buffer buf)))
    ;; KILL (not TERM) skips dtach's atexit socket unlink, so the dying
    ;; master can never delete a respawned session's socket of the same name;
    ;; Pi still exits via SIGHUP when the master's pty closes.
    (let ((default-directory (nowis-pi--host-socket-dir remote)))
      (ignore-errors
        (process-file
         "sh" nil nil nil "-c"
         (format "pkill -KILL -f %s; pkill -KILL -f %s; rm -f %s%s"
                 (funcall pattern argv-sock) (funcall pattern local-sock)
                 (shell-quote-argument (concat name ".sock"))
                 (if keep-meta
                     ""
                   (concat " " (shell-quote-argument (concat name ".cwd"))))))))
    (unless keep-meta
      (nowis-pi--cache-remove remote name))))

;;;###autoload
(defun nowis-pi-restart (&optional session)
  "Restart SESSION in place, e.g. to pick up an updated Pi.
Kill its `dtach' process while keeping `.cwd', then reopen so the inner
script respawns from `.cwd' line 3 through the standard recovery path.
Ask first when SESSION is working or blocked: the restart interrupts it."
  (interactive)
  (let* ((s (or session (nowis-pi--current-session)))
         (name (plist-get s :name))
         (remote (plist-get s :remote))
         (buf (nowis-pi--find-task-buffer remote name))
         (win (and buf (get-buffer-window buf t)))
         (state (plist-get (nowis-pi--effective-status buf) :state)))
    (when (and (memq state nowis-pi--live-states)
               (not (y-or-n-p (format "Pi session `%s' is %s; restart it? "
                                      name state))))
      (user-error "Restart cancelled"))
    (nowis-pi--terminate-session s t)
    (let ((buf (nowis-pi--open-session
                name (plist-get s :cwd) 'background (plist-get s :cmd))))
      (if (window-live-p win)
          (progn (set-window-buffer win buf) (select-window win))
        (pop-to-buffer buf)))))

(defun nowis-pi--offline-hosts ()
  "Return the remote hosts in `nowis-pi-hosts' that are not connected."
  (seq-remove #'nowis-pi--host-connected-p (remq nil nowis-pi-hosts)))

(defun nowis-pi--untrack-host (host)
  "Stop watching HOST and forget its cached sessions."
  (setq nowis-pi-hosts (delete host nowis-pi-hosts))
  (remhash host nowis-pi--disk-cache)
  (when (derived-mode-p 'nowis-pi-fleet-mode)
    (nowis-pi-fleet--refresh-in-place)))

;;;###autoload
(defun nowis-pi-kill (&optional session)
  "Terminate SESSION's Pi process (or remove remote host at point in `*Pi Fleet*')."
  (interactive)
  (if-let* ((host (and (null session)
                       (null (get-text-property (point) 'nowis-pi-session))
                       (get-text-property (point) 'nowis-pi-host))))
      (when (yes-or-no-p (format "Remove remote host `%s' from Pi Fleet? " host))
        (nowis-pi--untrack-host host)
        (message "Removed remote host `%s'" host))
    (let* ((s (or session (nowis-pi--current-session)))
           (name (plist-get s :name)))
      (when (yes-or-no-p (format "Kill Pi agent session `%s'? " name))
        (nowis-pi--terminate-session s)
        (when (derived-mode-p 'nowis-pi-fleet-mode)
          (nowis-pi-fleet--refresh-in-place))
        (message "Killed Pi agent `%s'" name)))))


;;;; Fleet Dashboard (`*Pi Fleet*')

(defvar-local nowis-pi-fleet--collapsed nil
  "List of session keys (`host::name') currently folded in `*Pi Fleet*'.")
(put 'nowis-pi-fleet--collapsed 'permanent-local t)

;; Note: Avoid `h/H', `j/J', `k/K', `l/L', `y', `.', `!', `@', and `SPC',
;; which are bound in `meow-motion-state-keymap'.
(defvar-keymap nowis-pi-fleet-mode-map
  :doc "Keymap for `nowis-pi-fleet-mode'."
  :parent special-mode-map
  "RET" #'nowis-pi-fleet-open-at-point
  "4"   #'nowis-pi-fleet-other-window-next
  "TAB" #'nowis-pi-fleet-toggle-section
  "n"   #'nowis-pi-fleet-next-item
  "p"   #'nowis-pi-fleet-prev-item
  "a"   #'nowis-pi-fleet-attach-at-point
  "A"   #'nowis-pi-fleet-attach-all
  "z"   #'nowis-pi-detach
  "c"   #'nowis-pi-new
  "x"   #'nowis-pi-run
  "M-!" #'nowis-pi-run
  "f"   #'nowis-pi-fork
  "s"   #'nowis-pi-side
  "S"   #'nowis-pi-restart
  "r"   #'nowis-pi-rename
  "R"   #'nowis-pi-fleet-remote
  "d"   #'nowis-pi-dired
  "G"   #'nowis-pi-review
  "D"   #'nowis-pi-kill
  "g"   #'revert-buffer)

(define-derived-mode nowis-pi-fleet-mode special-mode "Pi-Fleet"
  "Major mode for monitoring Pi agent processes."
  :group 'nowis-pi
  (setq-local revert-buffer-function #'nowis-pi-fleet--revert
              truncate-lines t
              header-line-format
              (substitute-command-keys
               (concat
                "\\<nowis-pi-fleet-mode-map> Pi Fleet: "
                "\\[nowis-pi-fleet-open-at-point] open  "
                "\\[nowis-pi-fleet-other-window-next]+\\[nowis-pi-fleet-open-at-point] open in other window  "
                "\\[nowis-pi-fleet-next-item]/\\[nowis-pi-fleet-prev-item] move  "
                "\\[nowis-pi-fleet-toggle-section] fold  "
                "\\[nowis-pi-fleet-attach-at-point]/\\[nowis-pi-fleet-attach-all] attach/all  "
                "\\[nowis-pi-detach] detach  "
                "\\[nowis-pi-new] new  \\[nowis-pi-run] run  \\[nowis-pi-fork] fork  "
                "\\[nowis-pi-side] side  "
                "\\[nowis-pi-restart] restart  \\[nowis-pi-rename] rename  "
                "\\[nowis-pi-fleet-remote] remote  \\[nowis-pi-dired] dired  "
                "\\[nowis-pi-review] magit  \\[nowis-pi-kill] delete  "
                "\\[revert-buffer] refresh"))))

(defun nowis-pi-fleet--session-at-point ()
  "Return the session plist on the current dashboard line, or signal an error."
  (or (get-text-property (point) 'nowis-pi-session)
      (user-error "No Pi session on this line")))

(defun nowis-pi-fleet-next-item ()
  "Move to the next session row in `*Pi Fleet*'."
  (interactive)
  (let ((pos (point)))
    (forward-line 1)
    (while (and (not (eobp))
                (not (get-text-property (point) 'nowis-pi-item)))
      (forward-line 1))
    (if (get-text-property (point) 'nowis-pi-item)
        (beginning-of-line)
      (goto-char pos))))

(defun nowis-pi-fleet-prev-item ()
  "Move to the previous session row in `*Pi Fleet*'."
  (interactive)
  (let ((pos (point)))
    (forward-line -1)
    (while (and (not (bobp))
                (not (get-text-property (point) 'nowis-pi-item)))
      (forward-line -1))
    (if (get-text-property (point) 'nowis-pi-item)
        (beginning-of-line)
      (goto-char pos))))

(defun nowis-pi-fleet-toggle-section ()
  "Fold or unfold the session at point in `*Pi Fleet*'."
  (interactive)
  (let* ((s (nowis-pi-fleet--session-at-point))
         (key (nowis-pi--session-key-of s)))
    (if (member key nowis-pi-fleet--collapsed)
        (setq nowis-pi-fleet--collapsed (delete key nowis-pi-fleet--collapsed))
      (push key nowis-pi-fleet--collapsed))
    (nowis-pi-fleet--refresh-in-place)))

(defun nowis-pi-fleet--render-content (&optional scan-mode)
  "Render the `*Pi Fleet*' dashboard content into a propertized string.
SCAN-MODE is passed to `nowis-pi--all-known-sessions'."
  (let ((collapsed-set nowis-pi-fleet--collapsed))
    (with-temp-buffer
      (let* ((sessions (nowis-pi--all-known-sessions scan-mode))
             (disconnected (nowis-pi--offline-hosts))
             ;; One width for both sections, so their columns line up.
             (name-width (nowis-pi--name-column-width sessions))
             ;; Judged once per redraw: the "Active" section lists these and
             ;; the inventory keeps them bright.
             (active (cl-loop
                      for s in sessions
                      for state = (plist-get (nowis-pi--effective-status
                                              (plist-get s :buffer)
                                              (plist-get s :sock-exists))
                                             :state)
                      when (memq state nowis-pi--active-states)
                      collect (cons s (nowis-pi--state-priority state)))))
        (when disconnected
          (dolist (h disconnected)
            (let ((start (point)))
              (insert (propertize
                       (format "☁ [%s] offline\n" (nowis-pi--host-label h))
                       'face 'shadow))
              (put-text-property start (point) 'nowis-pi-item 'host)
              (put-text-property start (point) 'nowis-pi-host h)))
          (insert "\n"))
        (if (null sessions)
            (insert (propertize
                     (substitute-command-keys
                      (concat "\\<nowis-pi-fleet-mode-map>  No active Pi agents."
                              "  \\[nowis-pi-new] starts one,"
                              " \\[nowis-pi-fleet-remote] connects a"
                              " remote host.\n"))
                     'face 'shadow))
          (when active
            (insert (propertize "Active\n" 'face 'font-lock-keyword-face))
            (pcase-dolist (`(,s . ,_)
                           (sort (copy-sequence active)
                                 (lambda (a b) (> (cdr a) (cdr b)))))
              (let ((start (point)))
                (insert "  " (nowis-pi--session-headline s name-width t) "\n")
                (add-text-properties start (point)
                                     (list 'nowis-pi-session s
                                           'nowis-pi-item 'session
                                           'nowis-pi-zone 'active))))
            (insert "\n"))
          (dolist (group (seq-group-by (lambda (s) (plist-get s :host)) sessions))
            (pcase-let ((`(,host . ,host-sessions) group))
              (let ((h-start (point)))
                (insert (propertize (format "[%s]\n" (nowis-pi--host-label host))
                                    'face 'font-lock-keyword-face))
                (unless (equal host "local")
                  (put-text-property h-start (point) 'nowis-pi-host host)))
              (dolist (s host-sessions)
                (let* ((name (plist-get s :name))
                       (collapsed (member (nowis-pi--session-key host name)
                                          collapsed-set))
                       (buf (plist-get s :buffer))
                       (eff (nowis-pi--effective-status buf (plist-get s :sock-exists)))
                       (records (nowis-pi--buffer-records buf))
                       (root (plist-get records :root))
                       (subs (plist-get records :subagents))
                       (prompt (plist-get records :prompt))
                       (stats (plist-get records :stats))
                       (detail (nowis-pi--session-detail s root))
                       (start (point))
                       (head-end nil))
                  (insert (format "%s %s\n"
                                  (if collapsed "▶" "▼")
                                  (nowis-pi--session-headline
                                   s name-width collapsed t)))
                  (setq head-end (point))
                  (put-text-property start head-end 'nowis-pi-item 'session)
                  (unless collapsed
                    (when (and prompt (not (string-empty-p prompt)))
                      (insert (propertize (format "  │ 👤 %s\n"
                                                  (truncate-string-to-width prompt 84 nil nil "…"))
                                          'face 'font-lock-doc-face)))
                    (when detail
                      (insert (propertize (format "  │ %s %s\n"
                                                  (if (eq (plist-get eff :state) 'done) "🤖" "🔧")
                                                  (truncate-string-to-width detail 84 nil nil "…"))
                                          'face 'font-lock-string-face)))
                    (when stats
                      (insert (propertize (format "  │ %s\n" stats) 'face 'shadow)))
                    (cl-loop for (sub . rest) on subs
                             for prefix = (if rest "  ├─ " "  └─ ")
                             for id = (car sub)
                             for rec = (cdr sub)
                             do (insert (format "%s%-15s %s — %s\n"
                                                prefix
                                                (propertize (or (plist-get rec :title) id)
                                                            'face 'font-lock-variable-name-face)
                                                (nowis-pi--state-badge (plist-get rec :state)
                                                                       (plist-get rec :kind))
                                                (or (plist-get rec :msg) "")))))
                  (put-text-property start (point) 'nowis-pi-session s)
                  ;; Only active sessions keep full contrast.
                  (unless (assq s active)
                    (add-face-text-property start (point) 'shadow))))
              (insert "\n")))))
      (buffer-string))))

(defun nowis-pi-fleet--anchor ()
  "Return where point sits as (ZONE KEY LINE), or nil off a session.
ZONE is `active' under \"Active\", else nil; KEY names the session;
LINE counts lines from the start of the session's block."
  (when-let* ((s (get-text-property (point) 'nowis-pi-session)))
    (list (get-text-property (point) 'nowis-pi-zone)
          (nowis-pi--session-key-of s)
          (count-lines (or (previous-single-property-change
                            (1+ (point)) 'nowis-pi-session)
                           (point-min))
                       (line-beginning-position)))))

(defun nowis-pi-fleet--goto-anchor (anchor)
  "Move to ANCHOR from `nowis-pi-fleet--anchor'; return nil if it is gone.
Prefer the session's block in the same zone, else its other block, so
point follows a session that leaves \"Active\"."
  (pcase-let ((`(,zone ,key ,line) anchor))
    (let ((pos (point-min)) same other)
      (while (and pos (not same))
        (when-let* ((s (get-text-property pos 'nowis-pi-session))
                    ((equal key (nowis-pi--session-key-of s))))
          (if (eq zone (get-text-property pos 'nowis-pi-zone))
              (setq same pos)
            (setq other (or other pos))))
        (setq pos (next-single-property-change pos 'nowis-pi-session)))
      (when-let* ((found (or same other)))
        (goto-char found)
        (forward-line (if same line 0))
        t))))

(defun nowis-pi-fleet--refresh-in-place (&optional scan-mode)
  "Redraw `*Pi Fleet*' only when content changed, keeping point on its session.
The \"Active\" section grows and shrinks, so a line number would land on
another session.  SCAN-MODE is passed to `nowis-pi--all-known-sessions'."
  (let ((new-content (nowis-pi-fleet--render-content scan-mode)))
    (unless (equal-including-properties new-content (buffer-string))
      (let* ((inhibit-read-only t)
             (anchor (nowis-pi-fleet--anchor))
             (line (line-number-at-pos))
             (col (current-column)))
        (erase-buffer)
        (insert new-content)
        (unless (nowis-pi-fleet--goto-anchor anchor)
          (goto-char (point-min))
          (forward-line (1- line)))
        (move-to-column col)
        (let ((new-pt (point)))
          (dolist (win (get-buffer-window-list (current-buffer) nil t))
            (set-window-point win new-pt)))))))

(defun nowis-pi-fleet--revert (_ignore-auto _noconfirm)
  "Revert handler for `nowis-pi-fleet-mode'."
  (nowis-pi-fleet--refresh-in-place t))

;;;###autoload
(defun nowis-pi-fleet ()
  "Open the `*Pi Fleet*' process dashboard without blocking on remote hosts."
  (interactive)
  (let ((buf (get-buffer-create "*Pi Fleet*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'nowis-pi-fleet-mode)
        (nowis-pi-fleet-mode))
      (nowis-pi-fleet--refresh-in-place 'local))
    ;; In-place (not bare `pop-to-buffer'): the dashboard replaces the
    ;; current window deterministically, like RET opens a session.
    (pop-to-buffer-same-window buf)))

(defun nowis-pi-fleet-open-at-point ()
  "Open the Pi terminal (or connect remote host) at point."
  (interactive)
  (if-let* ((host (and (null (get-text-property (point) 'nowis-pi-session))
                       (get-text-property (point) 'nowis-pi-host))))
      (nowis-pi-fleet-remote host)
    (let ((s (nowis-pi-fleet--session-at-point)))
      (nowis-pi--open-session (plist-get s :name)
                              (plist-get s :cwd)
                              'switch))))

;;;###autoload
(defun nowis-pi-fleet-other-window-next ()
  "Display the next Fleet command's session buffer in another window.
A one-command prefix for RET, `c', `x', `f', ...: reuse a window already
showing the session, else split a new one; never replace the Fleet
window.  Reuse comes first because a terminal shown in two windows
fights over SIGWINCH between the two sizes."
  (interactive)
  (display-buffer-override-next-command
   (lambda (buffer alist)
     (let* ((alist (append '((inhibit-same-window . t)) alist))
            ;; Zero height threshold: always split rather than let the
            ;; fallback steal a neighbor window (`split-window-sensibly'
            ;; otherwise gives up below its width/height thresholds).
            (split-height-threshold 0)
            (reuse (display-buffer-reuse-window buffer alist))
            (window (or reuse (display-buffer-pop-up-window buffer alist)
                        ;; Only reachable on a frame too small to split.
                        (display-buffer-use-some-window buffer alist))))
       (cons window (if reuse 'reuse 'window))))
   nil "[other-window]")
  (message "Next Fleet command opens its session in another window"))

(defun nowis-pi-fleet-attach-at-point ()
  "Attach the `⚡ detached' session at point in the background."
  (interactive)
  (let* ((s (nowis-pi-fleet--session-at-point))
         (name (plist-get s :name))
         (buf (plist-get s :buffer)))
    (if (nowis-pi--buffer-attached-p buf)
        (message "Agent `%s' is already attached" name)
      (nowis-pi--open-session name (plist-get s :cwd) 'background)
      (nowis-pi-fleet--refresh-in-place)
      (message "Attached Pi agent `%s'" name))))

(defun nowis-pi-fleet-attach-all ()
  "Reattach all `⚡ detached' sessions so their live telemetry & status resume."
  (interactive)
  (let ((sessions (nowis-pi--all-known-sessions 'local))
        (count 0))
    (dolist (s sessions)
      (let ((buf (plist-get s :buffer)))
        (when (and (plist-get s :sock-exists)
                   (nowis-pi--host-connected-p (plist-get s :remote))
                   (not (nowis-pi--buffer-attached-p buf)))
          (nowis-pi--open-session (plist-get s :name)
                                  (plist-get s :cwd)
                                  'background)
          (cl-incf count))))
    (nowis-pi-fleet--refresh-in-place)
    (message "Reattached %d background Pi agent(s)" count)))

(defun nowis-pi-fleet-remote (tramp-prefix &optional remove)
  "Connect or add remote TRAMP-PREFIX (from `~/.ssh/config') and scan it.
\\<nowis-pi-fleet-mode-map>With prefix argument REMOVE (\\[universal-argument] \\[nowis-pi-fleet-remote]),
drop a tracked remote host instead."
  (interactive
   (if current-prefix-arg
       (let ((remotes (remq nil nowis-pi-hosts)))
         (unless remotes
           (user-error "No remote hosts in `nowis-pi-hosts'"))
         (list (completing-read "Remove remote TRAMP host: " remotes nil t
                                nil nil (get-text-property (point) 'nowis-pi-host))
               t))
     (let* ((offline (nowis-pi--offline-hosts))
            (at-pt (get-text-property (point) 'nowis-pi-host))
            (def (or at-pt (car offline)))
            (candidates (delete-dups (append offline (nowis-pi--ssh-host-candidates)))))
       (list (completing-read
              (if def
                  (format "Connect remote TRAMP host (default %s): " def)
                "Connect remote TRAMP host (e.g. /ssh:cloud:): ")
              candidates nil nil nil nil def)
             nil))))
  (if remove
      (progn
        (nowis-pi--untrack-host tramp-prefix)
        (message "Removed remote host %s" tramp-prefix))
    (let ((clean (nowis-pi--normalize-remote tramp-prefix)))
      (unless clean
        (user-error "Invalid TRAMP prefix: %s (expected e.g. /ssh:host:)" tramp-prefix))
      (message "Connecting to %s..." clean)
      (unless (file-directory-p (concat clean "~/"))
        (user-error "Failed to connect to %s" clean))
      (cl-pushnew clean nowis-pi-hosts :test #'equal)
      (nowis-pi-fleet--refresh-in-place t)
      (message "Connected %s" clean))))

(defun nowis-pi-setup ()
  "Hook Pi sessions into Ghostel status updates and `consult-buffer'.
`init.org' calls this once `nowis-pi' is loaded."
  (add-hook 'ghostel-program-status-functions #'nowis-pi--on-status-change)
  (setf (alist-get "pi-inspect" ghostel-eval-cmds nil nil #'equal)
        '(nowis-pi-open-inspector))
  (add-hook 'ghostel-exit-functions #'nowis-pi--on-buffer-exit)
  (add-hook 'kill-buffer-hook #'nowis-pi--on-kill-buffer)
  ;; Wait for the defcustom: adding first would drop its default sources.
  (with-eval-after-load 'consult
    (cl-pushnew 'nowis-pi-consult-source consult-buffer-sources)))

(provide 'nowis-pi)
;;; nowis-pi.el ends here
