;;; nowis-board.el --- Excalidraw + Denote/Org companion board -*- lexical-binding: t; -*-

;;; Commentary:
;; Lightweight external-browser Excalidraw board integrated with Denote and
;; Org mode.  Cards are standard Excalidraw rectangles whose `link' field
;; holds a native `denote:<ID>' or `denote:<ID>::#<CUSTOM_ID>' URI.
;;
;; The board is a workbench, not storage: `nowis-board-to-outline' drafts a
;; Denote structure note from the spatial layout, and
;; `nowis-board-boards-referencing' finds boards from a note, because
;; Denote's backlink index does not read `.excalidraw' JSON.
;;
;; The browser page is the only writer of a board's scene.  Emacs reaches it
;; through Server-Sent Events, queueing events until the page connects.
;;
;; The local server accepts only requests whose Host is the loopback origin
;; and, for `/api/', whose `token' matches a per-server random secret, so
;; other web pages cannot read notes or write files through it.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'org-id)
(require 'ox)
(require 'ox-html)
(require 'pulse)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'xref)

(defvar denote-get-identifier-function)
(declare-function denote "denote" (&optional title keywords file-type directory date template signature identifier))
(declare-function denote-directories "denote" ())
(declare-function denote-directory-files "denote" (&optional files-matching-regexp omit-current text-only exclude-regexp has-identifier))
(declare-function denote-file-is-in-denote-directory-p "denote" (file))
(declare-function denote-file-prompt "denote" (&optional files-matching-regexp prompt-text no-require-match has-identifier))
(declare-function denote-format-file-name "denote" (dir-path id keywords title extension signature))
(declare-function denote-get-path-by-id "denote" (id))
(declare-function denote-link-ol-get-id "denote" ())
(declare-function denote-retrieve-filename-identifier "denote" (file))
(declare-function denote-retrieve-filename-title "denote" (file))
(declare-function denote-retrieve-title-or-filename "denote" (file type))

(defgroup nowis-board nil
  "External-browser Excalidraw board backed by Denote and Org."
  :group 'org
  :prefix "nowis-board-")

(defcustom nowis-board-sync-delay 0.35
  "Idle seconds before Org edits push updated card HTML to the browser."
  :type 'number)

(defcustom nowis-board-export-svg t
  "When non-nil, write a companion `.svg' file alongside `.excalidraw' saves."
  :type 'boolean)

(defcustom nowis-board-browser-function #'browse-url
  "Function used to open the board URL in an external browser."
  :type 'function)

(defconst nowis-board--web-dir
  (expand-file-name
   "nowis-board"
   (file-name-directory (or load-file-name buffer-file-name
                            (locate-library "nowis-board"))))
  "Directory containing static web assets for `nowis-board'.")

(defconst nowis-board--row-band 60
  "Pixel height of one reading-order row when outlining a board.
Cards whose top edges fall in the same band are ordered left to right.")

(define-error 'nowis-board-forbidden "Forbidden nowis-board request")

(defvar nowis-board--server-process nil)
(defvar nowis-board--server-port nil)
(defvar nowis-board--server-token nil
  "Random secret that every `/api/' request must carry as `token'.")
(defvar nowis-board--sse-clients nil
  "Alist of (PROC . BOARD-FILE) for active Server-Sent Events connections.")
(defvar nowis-board--active-file nil
  "Most recently opened or interacted `.excalidraw' board file.")
(defvar nowis-board--selected-ids (make-hash-table :test #'equal)
  "Map from board file path to list of currently selected element IDs.")
(defvar nowis-board--sync-timer nil)
(defvar nowis-board--dirty-files nil)
(defvar nowis-board--pending-events nil
  "List of (BOARD-FILE EVENT DATA), newest first, awaiting a browser.")

;;; JSON Primitives

;; Keep null and false distinct from nil so scenes round-trip unchanged.
(defun nowis-board--json-read (string)
  "Parse JSON STRING into alists and vectors."
  (json-parse-string string :object-type 'alist :array-type 'array
                     :null-object :null :false-object :false))

;; `json-serialize' returns UTF-8 bytes; decode so Lisp code handles text
;; and the socket layer encodes exactly once.
(defun nowis-board--json (object)
  "Serialize OBJECT to a JSON text string."
  (decode-coding-string (json-serialize object) 'utf-8))

;;; Denote & Org Resolution Primitives

;; Parse `denote:ID[::target]' into (:id ID :file FILE :target TARGET) so
;; whole notes and heading subtrees share a single lookup contract.
(defun nowis-board--resolve-denote-link (link)
  "Resolve a `denote:' LINK into a plist of `:id', `:file', and `:target'."
  (require 'denote)
  (when (and (stringp link) (string-prefix-p "denote:" link))
    (let* ((parts (split-string (substring link (length "denote:")) "::" t))
           (id (car parts))
           (target (cadr parts))
           (file (and id (denote-get-path-by-id id))))
      (when (and file (file-exists-p file))
        (list :id id :file (expand-file-name file) :target target)))))

(defun nowis-board--goto-org-target (target &optional stealth)
  "Move point to Org TARGET (`#custom-id' or `*heading').
Return non-nil on success.  A nil or blank TARGET means the whole note,
so point moves to the start.  STEALTH leaves folding untouched."
  (widen)
  (goto-char (point-min))
  (or (not (org-string-nw-p target))
      ;; Exact matching stops `org-link-search' from offering to create
      ;; a missing heading.
      (let ((org-link-search-must-match-exact-headline t))
        (condition-case nil
            (progn (org-link-search target nil stealth) t)
          (error nil)))))

;; Convert Org markup into an HTML fragment and preserve `denote:'/`id:'/`file:'
;; links as `data-emacs-link' attributes for in-card click navigation.
(defun nowis-board--org-to-html (org-text base-dir)
  "Render ORG-TEXT to an HTML fragment relative to BASE-DIR."
  (let* ((pre-processed
          (replace-regexp-in-string
           "\\[\\[\\(\\(?:denote\\|id\\|file\\):[^]\n]+\\)\\]\\(?:\\[\\([^]\n]+\\)\\]\\)?\\]"
           (lambda (m)
             (let ((uri (match-string 1 m))
                   (desc (or (match-string 2 m) (match-string 1 m))))
               (format "@@html:<a href=\"#\" data-emacs-link=\"%s\">%s</a>@@"
                       (org-html-encode-plain-text uri)
                       (org-html-encode-plain-text desc))))
           org-text t t))
         (default-directory (or base-dir default-directory))
         (org-export-with-toc nil)
         (org-export-with-section-numbers nil)
         (org-export-with-drawers nil)
         (org-export-with-planning nil)
         (org-export-with-sub-superscripts '{})
         (org-html-validation-link nil))
    (org-export-string-as pre-processed 'html t)))

;; Shared by card rendering and outline export: both need the title, but
;; only cards pay for HTML export of the body.
(defun nowis-board--card-source (link)
  "Return plist (:title :subtitle :body :dir) for `denote:' LINK, or nil."
  (when-let* ((resolved (nowis-board--resolve-denote-link link))
              (file (plist-get resolved :file))
              (buf (or (find-buffer-visiting file)
                       (let ((enable-local-variables :safe))
                         (find-file-noselect file)))))
    (with-current-buffer buf
      (save-excursion
        (save-restriction
          (let ((target (plist-get resolved :target)))
            (when (nowis-board--goto-org-target target t)
              (let* ((heading-p (and target (org-at-heading-p)))
                     (note-title (or (denote-retrieve-title-or-filename file 'org)
                                     (file-name-base file))))
                (list :title (if heading-p (org-get-heading t t t t) note-title)
                      :subtitle (if heading-p
                                    (format "%s · §" note-title)
                                  (plist-get resolved :id))
                      :body (if heading-p
                                (buffer-substring-no-properties
                                 (line-beginning-position 2)
                                 (save-excursion (org-end-of-subtree t t) (point)))
                              (buffer-substring-no-properties
                               (point-min) (point-max)))
                      :dir (file-name-directory file))))))))))

(defun nowis-board--card-payload (link)
  "Build the JSON-serializable card alist for `denote:' LINK."
  (if-let* ((source (nowis-board--card-source link)))
      (let ((html (string-trim
                   (nowis-board--org-to-html (plist-get source :body)
                                             (plist-get source :dir)))))
        `((link . ,link)
          (title . ,(plist-get source :title))
          (subtitle . ,(plist-get source :subtitle))
          (html . ,(if (string-empty-p html) "<p><em>(Empty)</em></p>" html))))
    `((link . ,link)
      (title . ,(format "Unresolved: %s" link))
      (subtitle . "missing")
      (html . "<p><em>Note or heading not found.</em></p>"))))

;;; Silent Companion Navigation (Browser -> Emacs without stealing focus)

;; Jump to LINK in an Emacs window, unfold, recenter, and pulse without
;; calling `select-frame-set-input-focus'.
(defun nowis-board--visit-link (link)
  "Display and highlight LINK (`denote:', `id:', or `file:') in Emacs."
  (let (buf pos)
    (cond
     ((string-prefix-p "denote:" link)
      (when-let* ((resolved (nowis-board--resolve-denote-link link))
                  (file (plist-get resolved :file)))
        (setq buf (find-file-noselect file))
        (with-current-buffer buf
          (nowis-board--goto-org-target (plist-get resolved :target) t)
          (setq pos (point)))))
     ((string-prefix-p "id:" link)
      (when-let* ((m (org-id-find (substring link 3) 'marker)))
        (setq buf (marker-buffer m)
              pos (marker-position m))
        (set-marker m nil)))
     ((string-prefix-p "file:" link)
      (let ((path (expand-file-name (substring link 5))))
        (when (file-exists-p path)
          (setq buf (find-file-noselect path)
                pos 1)))))
    (when (and buf (buffer-live-p buf))
      (let ((win (display-buffer
                  buf '((display-buffer-reuse-window
                         display-buffer-use-some-window)))))
        (with-current-buffer buf
          (when pos (goto-char pos))
          (when (derived-mode-p 'org-mode)
            (org-fold-show-context 'link-search)
            (when (org-at-heading-p)
              (org-fold-show-entry)
              (org-fold-show-children))))
        (when (window-live-p win)
          (with-selected-window win
            (when pos (goto-char pos))
            (recenter)
            (pulse-momentary-highlight-one-line (point))))))))

;;; Scene Files

(defun nowis-board--board-file-p (file)
  "Return non-nil if FILE names an `.excalidraw' board in `denote-directory'."
  (require 'denote)
  (and (stringp file)
       (string-suffix-p ".excalidraw" file)
       (denote-file-is-in-denote-directory-p file)))

(defun nowis-board--default-scene ()
  "Return a minimal empty `.excalidraw' scene alist."
  `((type . "excalidraw")
    (version . 2)
    (source . "nowis-board")
    (elements . [])
    (appState . ((gridSize . :null)
                 (viewBackgroundColor . "#f8fafc")))
    (files . ,(make-hash-table :test #'equal))))

(defun nowis-board--read-scene (file)
  "Read `.excalidraw' FILE as an alist, or return a fresh scene."
  (if (and file (file-exists-p file)
           (> (file-attribute-size (file-attributes file)) 0))
      (with-temp-buffer
        (insert-file-contents file)
        (nowis-board--json-read (buffer-string)))
    (nowis-board--default-scene)))

(defun nowis-board--write-scene (file scene-or-json &optional svg)
  "Write SCENE-OR-JSON to FILE and optional companion SVG."
  (make-directory (file-name-directory file) t)
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (insert (if (stringp scene-or-json)
                  scene-or-json
                (nowis-board--json scene-or-json))
              "\n"))
    (when (and nowis-board-export-svg (stringp svg) (not (string-empty-p svg)))
      (with-temp-file (concat file ".svg")
        (insert svg)))))

(defun nowis-board--live-elements (scene)
  "Return the non-deleted elements of SCENE as a list."
  (seq-remove (lambda (el) (eq (alist-get 'isDeleted el) t))
              (append (alist-get 'elements scene) nil)))

(defun nowis-board--denote-link (element)
  "Return ELEMENT's `denote:' link, or nil."
  (let ((link (alist-get 'link element)))
    (and (stringp link) (string-prefix-p "denote:" link) link)))

(defun nowis-board--scene-cards (scene)
  "Return a hash table of link to card payload for SCENE's `denote:' cards."
  (let ((cards (make-hash-table :test #'equal)))
    (dolist (el (nowis-board--live-elements scene))
      (when-let* ((link (nowis-board--denote-link el)))
        (unless (gethash link cards)
          (puthash link (nowis-board--card-payload link) cards))))
    cards))

;;; Emacs -> Browser Events (SSE)

(defun nowis-board--live-client-p (board-file)
  "Return non-nil if BOARD-FILE has an active browser SSE connection."
  (seq-some (lambda (cell)
              (and (process-live-p (car cell))
                   (equal (cdr cell) board-file)))
            nowis-board--sse-clients))

(defun nowis-board--sse-broadcast (event data &optional board-file)
  "Send SSE EVENT with DATA to clients, or only those of BOARD-FILE."
  (setq nowis-board--sse-clients
        (seq-filter (lambda (cell) (process-live-p (car cell)))
                    nowis-board--sse-clients))
  (let ((payload (encode-coding-string
                  (format "event: %s\ndata: %s\n\n" event (nowis-board--json data))
                  'utf-8)))
    (pcase-dolist (`(,proc . ,file) nowis-board--sse-clients)
      (when (or (null board-file) (equal file board-file))
        (condition-case nil
            (process-send-string proc payload)
          (error (setq nowis-board--sse-clients
                       (assq-delete-all proc nowis-board--sse-clients))))))))

(defun nowis-board--deliver (board-file event data)
  "Send SSE EVENT with DATA to BOARD-FILE's page, opening it if needed.
Queued events flush when the page's event stream connects, which keeps
the browser the only writer of the scene file."
  (if (nowis-board--live-client-p board-file)
      (nowis-board--sse-broadcast event data board-file)
    (push (list board-file event data) nowis-board--pending-events)
    (nowis-board-open board-file)))

(defun nowis-board--flush-pending-events (board-file)
  "Send and forget queued events for BOARD-FILE, oldest first."
  (let (mine rest)
    (dolist (entry nowis-board--pending-events)
      (if (equal (car entry) board-file) (push entry mine) (push entry rest)))
    (setq nowis-board--pending-events (nreverse rest))
    (pcase-dolist (`(,_ ,event ,data) mine)
      (nowis-board--sse-broadcast event data board-file))))

;; Re-render all cards on active boards that reference any modified Denote file.
(defun nowis-board--flush-dirty-files ()
  "Push updated card HTML for `nowis-board--dirty-files' over SSE."
  (setq nowis-board--sync-timer nil)
  (let ((files (delete-dups nowis-board--dirty-files)))
    (setq nowis-board--dirty-files nil)
    (when (and files nowis-board--sse-clients)
      (let ((ids (delq nil (mapcar #'denote-retrieve-filename-identifier files)))
            (updates (make-hash-table :test #'equal)))
        (dolist (bfile (delete-dups (mapcar #'cdr nowis-board--sse-clients)))
          (when (file-exists-p bfile)
            (dolist (el (nowis-board--live-elements (nowis-board--read-scene bfile)))
              (when-let* ((link (nowis-board--denote-link el)))
                (when (and (not (gethash link updates))
                           (seq-some (lambda (id)
                                       (string-prefix-p (concat "denote:" id) link))
                                     ids))
                  (puthash link (nowis-board--card-payload link) updates))))))
        (unless (hash-table-empty-p updates)
          (nowis-board--sse-broadcast "cards" updates))))))

(defun nowis-board--schedule-buffer-sync (&rest _)
  "Queue current Denote Org buffer for debounced SSE card refresh."
  (when (and nowis-board--sse-clients
             buffer-file-name
             (derived-mode-p 'org-mode)
             (denote-retrieve-filename-identifier buffer-file-name))
    (cl-pushnew (expand-file-name buffer-file-name)
                nowis-board--dirty-files :test #'equal)
    (when (timerp nowis-board--sync-timer)
      (cancel-timer nowis-board--sync-timer))
    (setq nowis-board--sync-timer
          (run-with-idle-timer nowis-board-sync-delay nil
                               #'nowis-board--flush-dirty-files))))

(defun nowis-board--org-mode-setup ()
  "Attach buffer-local change listener inside Org buffers."
  (add-hook 'after-change-functions #'nowis-board--schedule-buffer-sync nil t)
  (add-hook 'after-save-hook #'nowis-board--schedule-buffer-sync nil t))

(defun nowis-board--attach-org-hooks ()
  "Enable live change tracking in existing and future Org buffers."
  (add-hook 'org-mode-hook #'nowis-board--org-mode-setup)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'org-mode)
        (nowis-board--org-mode-setup)))))

;;; Embedded HTTP + SSE Server

(defun nowis-board--query-param (query key)
  "Return URL-decoded parameter KEY from QUERY string."
  (cadr (assoc key (url-parse-query-string (or query "")))))

(defun nowis-board--board-param (query)
  "Return the board file named by QUERY's `file', or signal forbidden."
  (let ((file (nowis-board--query-param query "file")))
    (unless (nowis-board--board-file-p file)
      (signal 'nowis-board-forbidden (list file)))
    (expand-file-name file)))

(defun nowis-board--authorized-p (headers path query)
  "Return non-nil if a request with HEADERS, PATH and QUERY may proceed.
Host must be the loopback origin, which defeats DNS rebinding; `/api/'
also needs the server token, which cross-origin pages cannot read."
  (and (string-match "^[Hh]ost:[ \t]*\\([^\r\n]*\\)" headers)
       (member (string-trim (match-string 1 headers))
               (list (format "127.0.0.1:%d" nowis-board--server-port)
                     (format "localhost:%d" nowis-board--server-port)))
       (or (not (string-prefix-p "/api/" path))
           (equal (nowis-board--query-param query "token")
                  nowis-board--server-token))))

(defun nowis-board--http-respond (proc status content-type body)
  "Send an HTTP response with STATUS, CONTENT-TYPE, and text BODY to PROC."
  (when (process-live-p proc)
    (let* ((encoded (encode-coding-string (or body "") 'utf-8))
           (headers (format (concat "HTTP/1.1 %s\r\n"
                                    "Content-Type: %s\r\n"
                                    "Content-Length: %d\r\n"
                                    "Cache-Control: no-store\r\n"
                                    "Connection: close\r\n\r\n")
                            status content-type (string-bytes encoded))))
      (process-send-string
       proc (concat (encode-coding-string headers 'utf-8) encoded))
      (delete-process proc))))

(defun nowis-board--respond-json (proc object)
  "Send OBJECT to PROC as a 200 JSON response."
  (nowis-board--http-respond proc "200 OK" "application/json; charset=utf-8"
                             (nowis-board--json object)))

(defun nowis-board--handle-request (proc method path query body)
  "Route an authorized HTTP request from PROC.
METHOD and PATH come from the request line, QUERY is the raw query
string, and BODY is the decoded request body."
  (pcase (list method path)
    ((or '("GET" "/") '("GET" "/index.html"))
     (with-temp-buffer
       (insert-file-contents (expand-file-name "index.html" nowis-board--web-dir))
       (nowis-board--http-respond
        proc "200 OK" "text/html; charset=utf-8" (buffer-string))))

    ('("GET" "/api/board")
     (let* ((file (nowis-board--board-param query))
            (scene-json (when (and (file-exists-p file)
                                   (> (file-attribute-size (file-attributes file)) 0))
                          (with-temp-buffer
                            (insert-file-contents file)
                            (buffer-string)))))
       (setq nowis-board--active-file file)
       (nowis-board--respond-json
        proc `((file . ,file)
               (title . ,(file-name-base file))
               (sceneJson . ,(or scene-json :null))
               (cards . ,(nowis-board--scene-cards
                          (nowis-board--read-scene file)))))))

    ('("GET" "/api/card")
     (nowis-board--respond-json
      proc (nowis-board--card-payload (nowis-board--query-param query "link"))))

    ('("GET" "/api/visit")
     (when-let* ((link (nowis-board--query-param query "link")))
       (nowis-board--visit-link link))
     (nowis-board--respond-json proc '((ok . t))))

    ('("POST" "/api/save")
     (let* ((file (nowis-board--board-param query))
            (payload (nowis-board--json-read body))
            (scene-json (alist-get 'sceneJson payload)))
       (puthash file (append (alist-get 'selectedIds payload) nil)
                nowis-board--selected-ids)
       (when (stringp scene-json)
         (nowis-board--write-scene file scene-json (alist-get 'svg payload)))
       (nowis-board--respond-json proc '((ok . t)))))

    ('("GET" "/api/events")
     (let ((file (nowis-board--board-param query)))
       (process-send-string
        proc
        (concat "HTTP/1.1 200 OK\r\n"
                "Content-Type: text/event-stream\r\n"
                "Cache-Control: no-cache\r\n"
                "Connection: keep-alive\r\n\r\n"
                ": connected\n\n"))
       (push (cons proc file) nowis-board--sse-clients)
       (nowis-board--flush-pending-events file)))

    (_
     (nowis-board--http-respond
      proc "404 Not Found" "text/plain; charset=utf-8" "Not Found"))))

;; Accumulate unibyte TCP chunks until full HTTP headers and `Content-Length'
;; byte body arrive.
(defun nowis-board--server-filter (proc chunk)
  "Accumulate bytes from PROC, given as CHUNK, and dispatch requests."
  (let ((buf (concat (or (process-get proc :raw-buffer) (unibyte-string))
                     (encode-coding-string chunk 'raw-text))))
    (process-put proc :raw-buffer buf)
    (when-let* ((header-end (string-match "\r\n\r\n" buf)))
      (let* ((header-str (substring buf 0 header-end))
             (body-start (+ header-end 4))
             (content-length
              (if (string-match "^[Cc]ontent-[Ll]ength:[ \t]*\\([0-9]+\\)" header-str)
                  (string-to-number (match-string 1 header-str))
                0)))
        (when (>= (length buf) (+ body-start content-length))
          (let* ((body-bytes (substring buf body-start (+ body-start content-length)))
                 (body (decode-coding-string body-bytes 'utf-8))
                 (first-line (car (split-string header-str "\r\n")))
                 (tokens (split-string first-line " "))
                 (method (car tokens))
                 (q-split (split-string (or (cadr tokens) "/") "\\?"))
                 (path (car q-split))
                 (query (cadr q-split)))
            (process-put proc :raw-buffer nil)
            (condition-case err
                (if (nowis-board--authorized-p header-str path query)
                    (nowis-board--handle-request proc method path query body)
                  (signal 'nowis-board-forbidden (list path)))
              (nowis-board-forbidden
               (nowis-board--http-respond
                proc "403 Forbidden" "text/plain; charset=utf-8" "Forbidden"))
              (error
               (nowis-board--http-respond
                proc "500 Internal Server Error" "text/plain; charset=utf-8"
                (error-message-string err))))))))))

(defun nowis-board--ensure-server ()
  "Start the local HTTP/SSE server if not already running and return its port."
  (unless (and nowis-board--server-process
               (process-live-p nowis-board--server-process))
    (let ((proc (make-network-process
                 :name "nowis-board-server"
                 :server t
                 :host "127.0.0.1"
                 :service t
                 :coding 'binary
                 :noquery t
                 :filter #'nowis-board--server-filter)))
      (setq nowis-board--server-process proc
            nowis-board--server-port (process-contact proc :service)
            nowis-board--server-token
            (secure-hash 'sha256 (format "%S" (list (random t) (current-time)
                                                    (emacs-pid) (random)))))
      (nowis-board--attach-org-hooks)))
  nowis-board--server-port)

(defun nowis-board--board-url (board-file)
  "Return the authenticated browser URL for BOARD-FILE."
  (format "http://127.0.0.1:%d/?file=%s&token=%s"
          (nowis-board--ensure-server)
          (url-hexify-string board-file)
          nowis-board--server-token))

;;; Board File Discovery & Creation

(defun nowis-board--read-board-file ()
  "Prompt for an existing `.excalidraw' board in `denote-directory' or create one."
  (require 'denote)
  (let* ((dir (car (denote-directories)))
         (rel-alist (mapcar (lambda (f) (cons (file-relative-name f dir) f))
                            (denote-directory-files "\\.excalidraw\\'")))
         (choices (cons '("[New Denote board...]" . :new) rel-alist))
         (default (and nowis-board--active-file
                       (file-exists-p nowis-board--active-file)
                       (file-relative-name nowis-board--active-file dir)))
         (sel (completing-read "Board: " choices nil t nil nil
                               (or default "[New Denote board...]")))
         (picked (alist-get sel choices nil nil #'equal)))
    (if (eq picked :new)
        (let ((file (denote-format-file-name
                     dir (funcall denote-get-identifier-function nil (current-time))
                     '("board") (read-string "New board title: ")
                     ".excalidraw" "")))
          (nowis-board--write-scene file (nowis-board--default-scene))
          file)
      picked)))

(defun nowis-board--current-board ()
  "Return the active board file if it still exists, else prompt for one."
  (if (and nowis-board--active-file (file-exists-p nowis-board--active-file))
      nowis-board--active-file
    (nowis-board--read-board-file)))

;;; Interactive Commands

;;;###autoload
(defun nowis-board-open (&optional file)
  "Open or create an `.excalidraw' board FILE in the external browser."
  (interactive)
  (let ((target (expand-file-name (or file (nowis-board--read-board-file)))))
    (unless (nowis-board--board-file-p target)
      (user-error "Boards must be `.excalidraw' files in `denote-directory'"))
    (unless (file-exists-p target)
      (nowis-board--write-scene target (nowis-board--default-scene)))
    (setq nowis-board--active-file target)
    (funcall nowis-board-browser-function (nowis-board--board-url target))
    (message "Opened board: %s" (file-name-nondirectory target))))

;;;###autoload
(defun nowis-board-add-here (&optional whole-note)
  "Send current Org heading to the board, or the note with WHOLE-NOTE."
  (interactive "P")
  (require 'denote)
  (unless (and buffer-file-name (derived-mode-p 'org-mode))
    (user-error "Run this command inside a file-backed Org buffer"))
  (let ((file-id (or (denote-retrieve-filename-identifier buffer-file-name)
                     (user-error "Current buffer is not a Denote file"))))
    (let* ((on-heading (and (not whole-note) (not (org-before-first-heading-p))))
           (link (if on-heading
                     (save-excursion
                       (org-back-to-heading t)
                       (format "denote:%s::#%s" file-id (denote-link-ol-get-id)))
                   (format "denote:%s" file-id)))
           (board-file (expand-file-name (nowis-board--current-board))))
      (setq nowis-board--active-file board-file)
      (nowis-board--deliver board-file "insert-card"
                            `((link . ,link)
                              (card . ,(nowis-board--card-payload link))))
      (message "Added %s to %s" link (file-name-nondirectory board-file)))))

;; Extract plain text from a draft shape (either a `text' element or a shape
;; with a bound `text' element) so it can be promoted into Denote/Org.
(defun nowis-board--draft-candidates (scene)
  "Return an alist of (LABEL . (ELEMENT-ID . TEXT)) for unlinked shapes in SCENE."
  (let* ((elements (nowis-board--live-elements scene))
         (by-container (make-hash-table :test #'equal))
         candidates)
    (dolist (el elements)
      (when (and (equal (alist-get 'type el) "text")
                 (stringp (alist-get 'containerId el)))
        (puthash (alist-get 'containerId el) (nowis-board--element-text el)
                 by-container)))
    (dolist (el elements)
      (let* ((id (alist-get 'id el))
             (type (alist-get 'type el))
             (link (alist-get 'link el))
             (text (cond
                    ((equal type "text")
                     (and (not (stringp (alist-get 'containerId el)))
                          (nowis-board--element-text el)))
                    ((member type '("rectangle" "diamond" "ellipse"))
                     (or (gethash id by-container)
                         (nowis-board--element-text el))))))
        (when (and (not (org-string-nw-p link))
                   (org-string-nw-p text))
          (let* ((clean (string-trim text))
                 (first-line (car (split-string clean "\n" t)))
                 (label (format "%s  [%s]"
                                (truncate-string-to-width first-line 60 nil nil "…")
                                id)))
            (push (cons label (cons id clean)) candidates)))))
    (nreverse candidates)))

(defun nowis-board--element-text (element)
  "Return ELEMENT's source text, or the empty string."
  (let ((text (alist-get 'originalText element)))
    (if (stringp text) text
      (let ((shown (alist-get 'text element)))
        (if (stringp shown) shown "")))))

(defun nowis-board--new-note (title body)
  "Create a Denote Org note titled TITLE with BODY; return its file.
Uses the public `denote' command so creation hooks run, but keeps the
window layout so the board workflow is not interrupted."
  (let ((file (save-window-excursion (denote title nil 'org))))
    (unless (string-empty-p body)
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-max))
        (insert body "\n")
        (save-buffer)))
    file))

;;;###autoload
(defun nowis-board-promote ()
  "Promote a draft shape on the active board into a Denote note or Org heading."
  (interactive)
  (require 'denote)
  (let* ((board-file (nowis-board--current-board))
         (scene (nowis-board--read-scene board-file))
         (candidates (nowis-board--draft-candidates scene)))
    (unless candidates
      (user-error "No unlinked draft text/shapes found on %s"
                  (file-name-nondirectory board-file)))
    (let* ((selected-ids (gethash board-file nowis-board--selected-ids))
           (default-cand (seq-find (lambda (c) (member (cadr c) selected-ids))
                                   candidates))
           (choice (if (= (length candidates) 1)
                       (cdar candidates)
                     (cdr (assoc (completing-read
                                  "Promote draft element: " candidates nil t
                                  nil nil (car default-cand))
                                 candidates))))
           (lines (split-string (cdr choice) "\n"))
           (title (string-trim (replace-regexp-in-string "^\\*+[ \t]*" "" (car lines))))
           (body (string-trim (string-join (cdr lines) "\n")))
           (target-kind (completing-read
                         "Promote as: "
                         '("1. Heading in current Org buffer"
                           "2. Heading in existing Denote Org file"
                           "3. New standalone Denote Org note")
                         nil t))
           (link
            (if (string-prefix-p "3." target-kind)
                (format "denote:%s" (denote-retrieve-filename-identifier
                                     (nowis-board--new-note title body)))
              (let* ((org-file (if (string-prefix-p "1." target-kind)
                                   (or (and (derived-mode-p 'org-mode) buffer-file-name)
                                       (user-error "Current buffer is not a file-backed Org buffer"))
                                 (denote-file-prompt "\\.org\\'" "Target Denote Org file")))
                     (file-id (or (denote-retrieve-filename-identifier org-file)
                                  (user-error "File is not a Denote note: %s" org-file))))
                (with-current-buffer (find-file-noselect org-file)
                  (save-excursion
                    (widen)
                    (goto-char (point-max))
                    (unless (bolp) (insert "\n"))
                    (insert (format "\n* %s\n" title))
                    (forward-line -1)
                    (let ((heading-id (denote-link-ol-get-id)))
                      (goto-char (point-max))
                      (unless (string-empty-p body)
                        (insert body "\n"))
                      (save-buffer)
                      (format "denote:%s::#%s" file-id heading-id))))))))
      (nowis-board--deliver board-file "promote-selected"
                            `((elementId . ,(car choice))
                              (link . ,link)
                              (card . ,(nowis-board--card-payload link))))
      (message "Promoted draft to %s" link))))

;;;###autoload
(defun nowis-board-boards-referencing ()
  "Open a board that references the current Denote note.
Denote's backlink index skips `.excalidraw' JSON, so search boards directly."
  (interactive)
  (require 'denote)
  (let* ((id (or (and buffer-file-name
                      (denote-retrieve-filename-identifier buffer-file-name))
                 (user-error "Current buffer is not a Denote file")))
         (candidates (denote-directory-files "\\.excalidraw\\'"))
         (boards (and candidates
                      (delete-dups
                       (mapcar (lambda (item)
                                 (xref-location-group (xref-item-location item)))
                               (xref-matches-in-files
                                (regexp-quote (format "\"denote:%s" id))
                                candidates)))))
         (dir (car (denote-directories))))
    (pcase boards
      ('nil (message "No board references %s" id))
      (`(,only) (nowis-board-open only))
      (_ (let ((choices (mapcar (lambda (f) (cons (file-relative-name f dir) f))
                                boards)))
           (nowis-board-open
            (alist-get (completing-read "Board: " choices nil t)
                       choices nil nil #'equal)))))))

;;; Board -> Structure Note

(defun nowis-board--reading-order-p (a b)
  "Return non-nil if element A comes before B in row-major reading order."
  (let ((row-a (floor (alist-get 'y a) nowis-board--row-band))
        (row-b (floor (alist-get 'y b) nowis-board--row-band)))
    (or (< row-a row-b)
        (and (= row-a row-b) (< (alist-get 'x a) (alist-get 'x b))))))

(defun nowis-board--scene-outline (scene title-function)
  "Return Org text outlining SCENE's cards, frames and arrows.
TITLE-FUNCTION maps a `denote:' link to its description.  Unframed cards
come first, each frame becomes a heading, and arrows between cards
become description items whose explanation is left for the user."
  (let* ((elements (nowis-board--live-elements scene))
         (cards (seq-filter #'nowis-board--denote-link elements))
         (frames (sort (seq-filter (lambda (el) (equal (alist-get 'type el) "frame"))
                               elements)
                       #'nowis-board--reading-order-p))
         (frame-ids (mapcar (lambda (f) (alist-get 'id f)) frames))
         (card-by-id (make-hash-table :test #'equal))
         (arrow-labels (make-hash-table :test #'equal))
         (bound-card (lambda (binding)
                       (and (consp binding)
                            (gethash (alist-get 'elementId binding) card-by-id))))
         (org-link (lambda (el)
                     (let ((link (nowis-board--denote-link el)))
                       (format "[[%s][%s]]" link (funcall title-function link)))))
         (card-items (lambda (frame-id)
                       (mapconcat
                        (lambda (el) (concat "- " (funcall org-link el) "\n"))
                        (sort (seq-filter
                               (lambda (el)
                                 (let ((fid (alist-get 'frameId el)))
                                   (if frame-id
                                       (equal fid frame-id)
                                     (not (member fid frame-ids)))))
                               cards)
                              #'nowis-board--reading-order-p))))
         relations)
    (dolist (el cards) (puthash (alist-get 'id el) el card-by-id))
    (dolist (el elements)
      (when (and (equal (alist-get 'type el) "text")
                 (stringp (alist-get 'containerId el)))
        (puthash (alist-get 'containerId el) (nowis-board--element-text el)
                 arrow-labels)))
    (dolist (el elements)
      (when-let* (((equal (alist-get 'type el) "arrow"))
                  (from (funcall bound-card (alist-get 'startBinding el)))
                  (to (funcall bound-card (alist-get 'endBinding el))))
        (push (format "- %s → %s :: %s\n"
                      (funcall org-link from) (funcall org-link to)
                      (string-trim (gethash (alist-get 'id el) arrow-labels "")))
              relations)))
    (concat (funcall card-items nil)
            (mapconcat (lambda (frame)
                         (let ((name (alist-get 'name frame)))
                           (format "\n* %s\n%s"
                                   (if (org-string-nw-p name) name "Untitled frame")
                                   (funcall card-items (alist-get 'id frame)))))
                       frames)
            (when relations
              (concat "\n* Relations\n" (apply #'concat (nreverse relations)))))))

;;;###autoload
(defun nowis-board-to-outline (&optional board-file)
  "Draft a new Denote structure note from BOARD-FILE's spatial layout.
Frames become headings, cards become links in reading order, and arrows
between cards become relations for you to explain.  The draft is written
once and never synced back, so the board stays a disposable workbench."
  (interactive)
  (require 'denote)
  (let* ((board (or board-file (nowis-board--current-board)))
         (scene (nowis-board--read-scene board)))
    (unless (seq-some #'nowis-board--denote-link (nowis-board--live-elements scene))
      (user-error "Board %s has no Denote cards" (file-name-nondirectory board)))
    (let ((file (nowis-board--new-note
                 (format "%s outline" (or (org-string-nw-p
                                           (denote-retrieve-filename-title board))
                                          "Board"))
                 (nowis-board--scene-outline
                  scene (lambda (link)
                          (or (plist-get (nowis-board--card-source link) :title)
                              link))))))
      (find-file file)
      (message "Explain each Relations item after `::'; the board is unchanged"))))

(provide 'nowis-board)
;;; nowis-board.el ends here
