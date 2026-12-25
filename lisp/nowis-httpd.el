;;; nowis-httpd.el --- Serve local and remote files over HTTP -*- lexical-binding: t; -*-

;; Author: Lewis Liu
;; Keywords: comm

;;; Commentary:
;;
;; simple-httpd has exactly one `httpd-port' and one `httpd-root', shared by
;; every feature that speaks HTTP.  Rather than letting each feature fight over
;; those globals, this module claims a path prefix of its own -- `/files/' --
;; and leaves `httpd-root' to whatever else needs it.  That is what lets the
;; review UI (`/app'), browser capture (`/capture') and a file server coexist.
;;
;; Files may live on a remote host.  A TRAMP path such as
;; "/ssh:box:/srv/site/page.html" is served by reading it through TRAMP, which
;; keeps the browser pointed at localhost: no remote port has to be exposed and
;; the connection reuses TRAMP's own authentication.
;;
;; Serving is NOT done with `httpd-serve-root'.  Its path cleaning deletes ".."
;; literally instead of resolving it, and URL decoding happens first, so
;; `/files/%2e%2e/secret' escapes the root.  `nowis-httpd--within-p' therefore
;; compares resolved names against the share root instead.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'simple-httpd)

(defgroup nowis-httpd nil
  "Serve local and remote files over the Emacs web server."
  :group 'comm
  :prefix "nowis-httpd-")

(defcustom nowis-httpd-files-path "/files"
  "Path prefix under which files are served."
  :type 'string)

(defcustom nowis-httpd-share-roots nil
  "Directories that `/files/...' may read, local or TRAMP.
An empty list disables file serving entirely, which is the safe default: a
wrong root would expose more than intended over the LAN."
  :type '(repeat directory))

(defun nowis-httpd--within-p (file directory)
  "Return non-nil when FILE resolves inside DIRECTORY.
Both sides are expanded before comparison so `..' cannot step outside, and a
symlink is resolved too -- but only locally, because `file-truename' on a
remote path would open a TRAMP connection on every request."
  (let* ((remote (file-remote-p directory))
         (dir (file-name-as-directory (expand-file-name directory)))
         (target (expand-file-name file dir))
         (dir* (if remote dir (file-truename dir)))
         (target* (if remote target (file-truename target))))
    (string-prefix-p dir* target*)))

(defun nowis-httpd--resolve (uri-path)
  "Return the file URI-PATH names, or nil when absent or out of bounds.
URI-PATH arrives already URL-decoded, so a `..' inside it is a real parent
reference; `nowis-httpd--within-p' rejects those that leave the share root.
A TRAMP host that cannot be reached signals `remote-file-error'; that is
caught here so an unreachable remote reads as a plain 404 instead of a 500."
  (let* ((prefix (file-name-as-directory nowis-httpd-files-path))
         (rel (cond ((equal uri-path nowis-httpd-files-path) "")
                    ((string-prefix-p prefix uri-path)
                     (substring uri-path (length prefix)))
                    (t nil))))
    (when rel
      (ignore-errors
        (cl-loop
         for root in nowis-httpd-share-roots
         for file = (expand-file-name rel (file-name-as-directory root))
         when (and (file-exists-p file) (nowis-httpd--within-p file root))
         return file)))))

(defun nowis-httpd--serve (uri-path request)
  "Send the file URI-PATH names to the current client, honouring REQUEST.
Reading a remote file can fail mid-transfer (dropped SSH, permissions); that
must degrade to an HTTP status rather than a 500 with a Lisp backtrace."
  (condition-case err
      (if-let* ((file (nowis-httpd--resolve uri-path)))
          (if (file-directory-p file)
              (let ((index (expand-file-name "index.html" file)))
                (if (file-regular-p index)
                    (httpd-send-file t index request)
                  (httpd-error t 403)))     ; no directory listings over a network
            (httpd-send-file t file request))
        (httpd-error t 404))
    (remote-file-error
     (httpd-log `(nowis-httpd remote-unreachable ,uri-path
                              ,(error-message-string err)))
     (httpd-error t 502))
    (error
     (httpd-log `(nowis-httpd failed ,uri-path ,(error-message-string err)))
     (httpd-error t 500))))

;; `httpd-servlet' injects the process itself, so the argument list starts at
;; URI-PATH; naming the process here would shift every parameter by one.
;; `httpd-get-servlet' looks up bound handlers even when another app started it.
;;;###autoload (autoload 'httpd/files "nowis-httpd")
(httpd-servlet files nil (uri-path _query request)
  (nowis-httpd--serve uri-path request))

;;;###autoload
(defun nowis-httpd-ensure (&optional directory)
  "Start the web server if stopped, and return its port.
A server already running is left exactly as it is: restarting it would
silently discard whichever feature configured it first.  DIRECTORY, when
non-nil, is added to `nowis-httpd-share-roots' so `/files/' can serve it."
  (when directory
    (cl-pushnew (file-name-as-directory (expand-file-name directory))
                nowis-httpd-share-roots :test #'equal))
  (unless (httpd-running-p)
    (httpd-start))
  httpd-port)

(defun nowis-httpd--href (file root)
  "Return the `/files/' URL path for FILE relative to ROOT.
Remote paths keep their TRAMP prefix out of the URL: the browser only ever
talks to localhost, and the share root tells the servlet where to read."
  (let* ((local (file-local-name file))
         (rel (file-relative-name local (file-local-name root))))
    (mapconcat #'url-hexify-string (split-string rel "/" t) "/")))

;;;###autoload
(defun nowis-httpd-browse (file)
  "Serve FILE through the `/files/' prefix and open it in the browser.
FILE may be local or remote; a TRAMP file is read through TRAMP, so the
browser still connects to localhost and no remote port is exposed.  The
file's own directory becomes the share root, keeping sibling assets
available without exposing more of the filesystem than needed."
  (interactive "fServe file: ")
  (let* ((target (expand-file-name file))
         (root (file-name-directory target))
         (port (nowis-httpd-ensure root))
         (url (format "http://localhost:%d%s/%s"
                      port nowis-httpd-files-path
                      (nowis-httpd--href target root))))
    (browse-url url)))

(provide 'nowis-httpd)
;;; nowis-httpd.el ends here
