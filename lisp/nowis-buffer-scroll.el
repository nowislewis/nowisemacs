;;; nowis-buffer-scroll.el --- Browse a frozen buffer MRU -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'seq)

(declare-function popper-display-control-p "popper" (buffer &optional act))

;; The first buffer is the starting point, not necessarily the MRU head.
(cl-defstruct nowis-buffer-scroll--snapshot window buffers current history forward)
(defvar nowis-buffer-scroll--active nil)

(defun nowis-buffer-scroll--ordinary-window-p (window)
  "Return non-nil if WINDOW can safely display arbitrary buffers."
  (not (or (window-minibuffer-p window) (window-dedicated-p window)
           (window-parameter window 'window-side))))

(defun nowis-buffer-scroll--start (window)
  "Freeze MRU and WINDOW's history so previews remain reversible."
  (let* ((origin (window-buffer window))
         (visible (mapcar #'window-buffer (window-list nil 'no-mini)))
         (buffers (seq-remove
                   (lambda (buf)
                     (or (memq buf visible)
                         (string-prefix-p " " (buffer-name buf))
                         (and (fboundp 'popper-display-control-p)
                              (popper-display-control-p buf))))
                   (buffer-list))))
    (unless buffers (user-error "No other buffer to browse"))
    (make-nowis-buffer-scroll--snapshot
     :window window :buffers (cons origin buffers) :current origin
     :history (cons (with-current-buffer origin
                      (list origin (copy-marker (window-start window))
                            (copy-marker (window-point window)
                                         window-point-insertion-type)))
                    (copy-sequence (window-prev-buffers window)))
     :forward (copy-sequence (window-next-buffers window)))))

(defun nowis-buffer-scroll--finish ()
  "Promote only the final choice, keeping the focused buffer most recent."
  (remove-hook 'pre-command-hook #'nowis-buffer-scroll--before-command)
  (when-let* ((state nowis-buffer-scroll--active)
              (window (nowis-buffer-scroll--snapshot-window state))
              (focus (selected-window)))
    (setq nowis-buffer-scroll--active nil)
    (when (and (window-live-p window)
               (eq (window-frame window) (selected-frame))
               (eq (window-buffer window) (nowis-buffer-scroll--snapshot-current state))
               (not (eq (window-buffer window)
                        (car (nowis-buffer-scroll--snapshot-buffers state)))))
      ;; `select-window' records an actual visit in both global and frame MRU.
      (unwind-protect
          (select-window window)
        (unless (eq focus window) (select-window focus))))))

(defun nowis-buffer-scroll--before-command ()
  "End browsing on the first unrelated command, never on an idle timeout."
  (unless (memq this-command '(nowis-buffer-scroll-next nowis-buffer-scroll-previous
                               nowis-buffer-scroll-other-next
                               nowis-buffer-scroll-other-previous))
    (nowis-buffer-scroll--finish)))

(defun nowis-buffer-scroll--step (delta other)
  "Move DELTA places in the selected window or its OTHER ordinary neighbor."
  (let* ((window (if other
                     (seq-find #'nowis-buffer-scroll--ordinary-window-p
                               (cdr (window-list nil 'no-mini)))
                   (selected-window)))
         (state nowis-buffer-scroll--active))
    (when (and state
               (not (and (eq window (nowis-buffer-scroll--snapshot-window state))
                         (eq (window-buffer window)
                             (nowis-buffer-scroll--snapshot-current state)))))
      (nowis-buffer-scroll--finish))
    (unless (and window (nowis-buffer-scroll--ordinary-window-p window))
      (user-error "No regular %swindow to browse" (if other "other " "")))
    (unless nowis-buffer-scroll--active
      (setq nowis-buffer-scroll--active (nowis-buffer-scroll--start window))
      (add-hook 'pre-command-hook #'nowis-buffer-scroll--before-command))
    (setq state nowis-buffer-scroll--active)
    (let* ((visible (mapcar #'window-buffer (delq window (window-list nil 'no-mini))))
           (buffers (seq-filter (lambda (buf)
                                  (and (buffer-live-p buf)
                                       (or (eq buf (window-buffer window))
                                           (not (memq buf visible)))))
                                (nowis-buffer-scroll--snapshot-buffers state)))
           (count (length buffers))
           (index (mod (+ (cl-position (window-buffer window) buffers) delta) count))
           (buffer (nth index buffers))
           (history (nowis-buffer-scroll--snapshot-history state))
           (position (assq buffer history)))
      ;; Even non-recording switches rewrite the window's back/forward stacks.
      ;; Rebuild what a single direct visit from the origin would have left.
      (set-window-buffer-start-and-point window buffer (nth 1 position) (nth 2 position))
      (set-window-prev-buffers
       window (seq-remove (lambda (entry)
                            (or (eq (car entry) buffer) (not (buffer-live-p (car entry)))))
                          history))
      (when (eq buffer (caar history))
        (set-window-next-buffers
         window (seq-filter #'buffer-live-p (nowis-buffer-scroll--snapshot-forward state))))
      (setf (nowis-buffer-scroll--snapshot-current state) buffer)
      (message "[%d/%d]  ← %s  %s  %s →" (1+ index) count
               (buffer-name (nth (mod (1- index) count) buffers))
               (propertize (concat " " (buffer-name buffer) " ")
                           'face '(:inverse-video t :weight bold))
               (buffer-name (nth (mod (1+ index) count) buffers))))))

;;;###autoload
(defun nowis-buffer-scroll-next ()
  "Browse forward through buffers in recent-use order."
  (interactive)
  (nowis-buffer-scroll--step 1 nil))

;;;###autoload
(defun nowis-buffer-scroll-previous ()
  "Browse backward through the same frozen buffer order."
  (interactive)
  (nowis-buffer-scroll--step -1 nil))

;;;###autoload
(defun nowis-buffer-scroll-other-next ()
  "Browse forward in the next regular window without moving focus."
  (interactive)
  (nowis-buffer-scroll--step 1 t))

;;;###autoload
(defun nowis-buffer-scroll-other-previous ()
  "Browse backward in the next regular window without moving focus."
  (interactive)
  (nowis-buffer-scroll--step -1 t))

(provide 'nowis-buffer-scroll)
;;; nowis-buffer-scroll.el ends here
