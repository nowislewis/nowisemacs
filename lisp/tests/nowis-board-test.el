;;; nowis-board-test.el --- ERT tests for nowis-board -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests drive the public surface: the local HTTP API (as the browser page
;; sees it) and the interactive commands, inside a throwaway Denote tree.

;;; Code:

(require 'ert)
(require 'denote)
(require 'nowis-board)

(defvar nowis-board-test--opened nil
  "URLs the board would have opened in a browser during a test.")

(defmacro nowis-board-test--with-notes (&rest body)
  "Run BODY with a fresh `denote-directory' and a captured browser."
  (declare (indent 0))
  `(let* ((tmp (file-name-as-directory (make-temp-file "nowis-board-test-" t)))
          (denote-directory tmp)
          (denote-prompts nil)
          (denote-save-buffers t)
          (nowis-board-test--opened nil)
          (nowis-board-browser-function
           (lambda (url) (push url nowis-board-test--opened)))
          (nowis-board--active-file nil)
          (nowis-board--pending-events nil))
     (unwind-protect (progn ,@body)
       (dolist (buf (buffer-list))
         (when (and (buffer-file-name buf)
                    (string-prefix-p tmp (buffer-file-name buf)))
           (with-current-buffer buf (set-buffer-modified-p nil))
           (kill-buffer buf)))
       (delete-directory tmp t))))

(defun nowis-board-test--write (dir name content)
  "Write CONTENT to file NAME under DIR and return its path."
  (let ((file (expand-file-name name dir)))
    (with-temp-file file (insert content))
    file))

(defun nowis-board-test--note (dir)
  "Create the sample Denote note with one heading in DIR."
  (nowis-board-test--write
   dir "20261019T120000--test-note__tag.org"
   (concat "#+title:      Test Note\n"
           "#+identifier: 20261019T120000\n\n"
           "Intro with [[denote:20261019T120000][self link]].\n\n"
           "* First Section\n"
           ":PROPERTIES:\n:CUSTOM_ID: h:sec-1\n:END:\n"
           "Section body with *bold* text.\n")))

(defun nowis-board-test--request (method target &rest plist)
  "Send METHOD TARGET to the board server and return (STATUS . BODY).
PLIST may give `:host' to forge the Host header and `:body' to post."
  (let* ((port (nowis-board--ensure-server))
         (host (or (plist-get plist :host) (format "127.0.0.1:%d" port)))
         (body (encode-coding-string (or (plist-get plist :body) "") 'utf-8))
         (buf (generate-new-buffer " *nowis-board-test-http*"))
         (proc (make-network-process :name "nowis-board-test-client"
                                     :host "127.0.0.1" :service port
                                     :buffer buf :coding 'binary
                                     :sentinel #'ignore)))
    (unwind-protect
        (progn
          (process-send-string
           proc (format "%s %s HTTP/1.1\r\nHost: %s\r\nContent-Length: %d\r\n\r\n%s"
                        method target host (length body) body))
          (with-timeout (5 (error "No response for %s" target))
            (while (process-live-p proc) (accept-process-output proc 0.05)))
          (with-current-buffer buf
            (goto-char (point-min))
            (re-search-forward "\\`HTTP/1.1 \\([0-9]+\\)")
            (let ((status (string-to-number (match-string 1))))
              (search-forward "\r\n\r\n")
              (cons status (decode-coding-string
                            (buffer-substring (point) (point-max)) 'utf-8)))))
      (delete-process proc)
      (kill-buffer buf))))

(defun nowis-board-test--api (path &rest query)
  "Return PATH with the server token and alist QUERY encoded."
  (concat path "?" (url-build-query-string
                    (cons (list "token" nowis-board--server-token)
                          (mapcar (lambda (kv) (list (car kv) (cdr kv))) query)))))

(ert-deftest nowis-board-card-api-renders-note-and-heading ()
  "The card API renders whole notes and heading subtrees as HTML."
  (nowis-board-test--with-notes
    (nowis-board-test--note tmp)
    (nowis-board--ensure-server)
    (let ((whole (nowis-board--json-read
                  (cdr (nowis-board-test--request
                        "GET" (nowis-board-test--api
                               "/api/card" '("link" . "denote:20261019T120000"))))))
          (sub (nowis-board--json-read
                (cdr (nowis-board-test--request
                      "GET" (nowis-board-test--api
                             "/api/card"
                             '("link" . "denote:20261019T120000::#h:sec-1")))))))
      (should (equal (alist-get 'title whole) "Test Note"))
      (should (string-match-p "data-emacs-link=\"denote:20261019T120000\""
                              (alist-get 'html whole)))
      (should (equal (alist-get 'title sub) "First Section"))
      (should (string-match-p "<b>bold</b>" (alist-get 'html sub)))
      (should-not (string-match-p "CUSTOM_ID" (alist-get 'html sub))))))

(ert-deftest nowis-board-server-rejects-untrusted-requests ()
  "Requests without the token, with a foreign Host, or outside Denote fail."
  (nowis-board-test--with-notes
    (nowis-board-test--note tmp)
    (nowis-board--ensure-server)
    (let ((outside (make-temp-file "nowis-board-outside-" nil ".excalidraw")))
      (unwind-protect
          (progn
            (should (= 403 (car (nowis-board-test--request
                                 "GET" "/api/card?link=denote:20261019T120000"))))
            (should (= 403 (car (nowis-board-test--request
                                 "GET" (nowis-board-test--api
                                        "/api/card"
                                        '("link" . "denote:20261019T120000"))
                                 :host "evil.example:80"))))
            (should (= 403 (car (nowis-board-test--request
                                 "POST" (nowis-board-test--api
                                         "/api/save" (cons "file" outside))
                                 :body "{\"sceneJson\":\"pwned\"}"))))
            (should (equal "" (with-temp-buffer
                                (insert-file-contents outside)
                                (buffer-string)))))
        (delete-file outside)))))

(ert-deftest nowis-board-save-and-load-roundtrip ()
  "Saving a scene writes JSON and SVG that the board API serves back."
  (nowis-board-test--with-notes
    (let ((board (expand-file-name "20261019T120500--arch__board.excalidraw" tmp))
          (scene "{\"type\":\"excalidraw\",\"elements\":[{\"id\":\"r1\",\"type\":\"rectangle\",\"link\":\"denote:20261019T120000\"}]}"))
      (nowis-board-test--note tmp)
      (nowis-board--ensure-server)
      (should (= 200 (car (nowis-board-test--request
                           "POST" (nowis-board-test--api "/api/save" (cons "file" board))
                           :body (nowis-board--json
                                  `((sceneJson . ,scene)
                                    (selectedIds . ["r1"])
                                    (svg . "<svg/>")))))))
      (should (file-exists-p (concat board ".svg")))
      (let ((loaded (nowis-board--json-read
                     (cdr (nowis-board-test--request
                           "GET" (nowis-board-test--api
                                  "/api/board" (cons "file" board)))))))
        (should (equal (string-trim (alist-get 'sceneJson loaded)) scene))
        (should (equal (alist-get 'title (alist-get (intern "denote:20261019T120000")
                                                    (alist-get 'cards loaded)))
                       "Test Note"))))))

(ert-deftest nowis-board-promote-creates-denote-note ()
  "Promoting a draft as a new note uses Denote and opens the board."
  (nowis-board-test--with-notes
    (let ((board (nowis-board-test--write
                  tmp "20261019T120500--arch__board.excalidraw"
                  "{\"elements\":[{\"id\":\"t1\",\"type\":\"text\",\"text\":\"Big idea\\nWhy it matters\"}]}")))
      (setq nowis-board--active-file board)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "3. New standalone Denote Org note")))
        (nowis-board-promote))
      (let ((note (car (directory-files tmp t "--big-idea\\.org\\'"))))
        (should note)
        (with-temp-buffer
          (insert-file-contents note)
          (should (re-search-forward "^#\\+title: +Big idea$" nil t))
          (should (search-forward "Why it matters" nil t))))
      (should (= 1 (length nowis-board-test--opened))))))

(ert-deftest nowis-board-boards-referencing-finds-board ()
  "A note finds the board that holds its card."
  (nowis-board-test--with-notes
    (let ((note (nowis-board-test--note tmp))
          (board (nowis-board-test--write
                  tmp "20261019T120500--arch__board.excalidraw"
                  "{\"elements\":[{\"id\":\"r1\",\"link\":\"denote:20261019T120000::#h:sec-1\"}]}")))
      (nowis-board-test--write tmp "20261019T120600--other__board.excalidraw"
                               "{\"elements\":[]}")
      (with-current-buffer (find-file-noselect note)
        (nowis-board-boards-referencing))
      (should (= 1 (length nowis-board-test--opened)))
      (should (string-match-p (regexp-quote (url-hexify-string board))
                              (car nowis-board-test--opened))))))

(ert-deftest nowis-board-to-outline-drafts-structure-note ()
  "Frames become headings, cards links in reading order, arrows relations."
  (nowis-board-test--with-notes
    (nowis-board-test--note tmp)
    (nowis-board-test--write tmp "20261019T130000--second__tag.org"
                             "#+title: Second\n#+identifier: 20261019T130000\n")
    (let ((board (nowis-board-test--write
                  tmp "20261019T120500--arch__board.excalidraw"
                  (concat
                   "{\"elements\":["
                   "{\"id\":\"f1\",\"type\":\"frame\",\"name\":\"Core\",\"x\":0,\"y\":0},"
                   "{\"id\":\"b\",\"type\":\"rectangle\",\"frameId\":\"f1\",\"x\":400,\"y\":10,"
                   "\"link\":\"denote:20261019T130000\"},"
                   "{\"id\":\"a\",\"type\":\"rectangle\",\"frameId\":\"f1\",\"x\":0,\"y\":20,"
                   "\"link\":\"denote:20261019T120000::#h:sec-1\"},"
                   "{\"id\":\"loose\",\"type\":\"rectangle\",\"frameId\":null,\"x\":0,\"y\":900,"
                   "\"link\":\"denote:20261019T120000\"},"
                   "{\"id\":\"ar\",\"type\":\"arrow\",\"x\":0,\"y\":0,"
                   "\"startBinding\":{\"elementId\":\"a\"},\"endBinding\":{\"elementId\":\"b\"}},"
                   "{\"id\":\"lbl\",\"type\":\"text\",\"containerId\":\"ar\",\"text\":\"enables\"},"
                   "{\"id\":\"gone\",\"type\":\"arrow\",\"startBinding\":null,\"endBinding\":null}"
                   "]}"))))
      (nowis-board-to-outline board)
      (should (string-match-p "--arch-outline\\.org\\'" buffer-file-name))
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p
                 (concat
                  (regexp-quote "- [[denote:20261019T120000][Test Note]]\n")
                  "\n\\* Core\n"
                  (regexp-quote "- [[denote:20261019T120000::#h:sec-1][First Section]]\n- [[denote:20261019T130000][Second]]\n")
                  "\n\\* Relations\n"
                  (regexp-quote "- [[denote:20261019T120000::#h:sec-1][First Section]] → [[denote:20261019T130000][Second]] :: enables\n"))
                 text))))))

(provide 'nowis-board-test)
;;; nowis-board-test.el ends here
