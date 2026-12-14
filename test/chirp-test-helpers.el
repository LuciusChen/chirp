;;; chirp-test-helpers.el --- Shared sandbox isolation for Chirp tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Isolate every Chirp ERT test from the user's real credentials, spam-rule
;; files, global caches, and timers.

;;; Code:

(require 'auth-source)
(require 'cl-lib)
(require 'ert)
(require 'transient)
(require 'url-http)
(require 'chirp)

(declare-function sqlite-open "sqlite.c")
(declare-function sqlite-execute "sqlite.c")
(declare-function sqlite-close "sqlite.c")

(defvar chirp-test--temp-counter 0
  "Monotonic counter for per-test isolated directories.")

(defun chirp-test--clean-environment ()
  "Return a copy of `process-environment' without Chirp X credential variables."
  (cl-remove-if (lambda (entry)
                  (string-match-p
                   "\\`\\(?:TWITTER_AUTH_TOKEN\\|TWITTER_CT0\\|CHIRP_X_BEARER_TOKEN\\)="
                   entry))
                (copy-sequence process-environment)))

(defun chirp-test--owned-buffer-p (buf)
  "Return non-nil when BUF was created by Chirp or a Chirp test."
  (let ((name (buffer-name buf)))
    (or (string-match-p "chirp" (downcase name))
        (string-prefix-p " *http" name)
        (string-prefix-p " *url-http-temp*" name)
        (with-current-buffer buf
          (derived-mode-p 'chirp-view-mode 'chirp-compose-mode
                          'chirp-media-view-mode 'chirp-media-image-mode
                          'chirp-spam-rules--mode)))))

(defun chirp-test--owned-process-p (proc)
  "Return non-nil when PROC was started by Chirp or a Chirp test."
  (let ((name (process-name proc))
        (buf (process-buffer proc)))
    (or (string-match-p "chirp" (downcase name))
        (and (buffer-live-p buf) (chirp-test--owned-buffer-p buf)))))

(defun chirp-test--cleanup-leaked-resources (initial-buffers initial-processes test-root)
  "Clean up Chirp buffers, processes, and TEST-ROOT created during one test.
INITIAL-BUFFERS and INITIAL-PROCESSES record pre-test snapshots."
  (dolist (proc (process-list))
    (when (and (not (memq proc initial-processes))
               (process-live-p proc)
               (chirp-test--owned-process-p proc))
      (ignore-errors (delete-process proc))))
  (dolist (buf (buffer-list))
    (when (and (not (memq buf initial-buffers))
               (buffer-live-p buf)
               (chirp-test--owned-buffer-p buf))
      (with-current-buffer buf
        (set-buffer-modified-p nil))
      (ignore-errors (kill-buffer buf))))
  (when (and test-root (file-directory-p test-root))
    (ignore-errors (delete-directory test-root t))))

(defun chirp-test--run-isolated (orig-fn test)
  "Run ORIG-FN on TEST inside an isolated Chirp environment."
  (if (not (and (fboundp 'ert-test-name)
                (string-prefix-p "chirp-" (symbol-name (ert-test-name test)))))
      (funcall orig-fn test)
    (let* ((timer-list nil)
           (timer-idle-list nil)
           (initial-buffers (buffer-list))
           (initial-processes (process-list))
           (test-root
            (expand-file-name
             (format "chirp-test-%d-%d" (emacs-pid)
                     (setq chirp-test--temp-counter (1+ chirp-test--temp-counter)))
             temporary-file-directory))
           (process-environment (chirp-test--clean-environment))
           (current-prefix-arg nil)
           (auth-sources nil)
           (vc-handled-backends nil)
           (make-backup-files nil)
           (create-lockfiles nil)
           (auto-save-default nil)
           (chirp-cache-directory (expand-file-name "cache" test-root))
           (chirp-media-download-directory test-root)
           (chirp-compose-temporary-directory (expand-file-name "compose" test-root))
           (chirp-x-auth-file (expand-file-name "missing-auth.json" test-root))
           (chirp-x--auth-file-cache nil)
           (chirp-x--auth-source-cache nil)
           (chirp-x-query-id-overrides nil)
           (chirp-x-feature-overrides nil)
           (chirp-x-field-toggle-overrides nil)
           (chirp-x-cookies--last-issues nil)
           (chirp-thread-spam-rules-file nil)
           (chirp-spam-rules--cache nil)
           (chirp-backend--viewer-identity nil)
           (chirp-backend--read-cache (make-hash-table :test #'equal))
           (chirp-backend--pending-read-requests (make-hash-table :test #'equal))
           (chirp-backend--read-session nil)
           (chirp-backend--read-session-generation 0)
           (chirp-x-transaction--cache nil)
           (chirp-x-transaction--pending nil)
           (chirp-tweet-state-overrides (make-hash-table :test #'equal))
           (chirp-pending-tweet-states (make-hash-table :test #'equal))
           (chirp-quoted-tweet-cache (make-hash-table :test #'equal))
           (chirp-deleted-posts (make-hash-table :test #'equal))
           (chirp--cache-queues (make-hash-table :test #'eq :weakness 'key))
           (chirp--reset-view-hook (copy-sequence chirp--reset-view-hook))
           (chirp--reset-content-hook (copy-sequence chirp--reset-content-hook))
           (chirp--after-render-hook (copy-sequence chirp--after-render-hook))
           (chirp--session-generation 0)
           (chirp-response-session nil)
           (chirp-search-history nil)
           (chirp--url-origin nil)
           (chirp-actions--relationship-states (make-hash-table :test #'equal))
           (chirp-actions--last-sent nil)
           (chirp-timeline--pin-request nil)
           (chirp--login-attempt nil)
           (chirp-media-cache-max-bytes (* 256 1024 1024))
           (chirp-media--prefetch-queue nil)
           (chirp-media--prefetch-active 0)
           (chirp-media--curl-capability nil)
           (chirp-media--prefetch-pending (make-hash-table :test #'equal))
           (chirp-media--image-size-cache (make-hash-table :test #'equal))
           (chirp-media--avatar-cache (make-hash-table :test #'equal))
           (chirp-media--thumbnail-cache (make-hash-table :test #'equal))
           (chirp-media--svg-ui-cache (make-hash-table :test #'equal))
           (chirp-media--pruned-cache-dir nil)
           (chirp-media-missing-files :ignore)
           (chirp-show-entry-separators t)
           (chirp-render--icon-cache (make-hash-table :test #'equal))
           (chirp-render--fit-range nil)
           (chirp-notifications-mode nil)
           (chirp-notifications-interval 60)
           (global-mode-string (copy-sequence global-mode-string))
           (chirp-notifications--unread 0)
           (chirp-notifications--timer nil)
           (chirp-notifications--checking nil)
           (chirp-notifications--session nil)
           (chirp-notifications--seen-ids nil))
      (unwind-protect
          (funcall orig-fn test)
        (chirp-test--cleanup-leaked-resources
         initial-buffers initial-processes test-root)))))

(unless (advice-member-p #'chirp-test--run-isolated 'ert-run-test)
  (advice-add 'ert-run-test :around #'chirp-test--run-isolated))

(defmacro chirp-test-with-temp-dir (var prefix &rest body)
  "Bind VAR to a fresh temporary directory with PREFIX while running BODY."
  (declare (indent 2) (debug (symbolp form body)))
  `(let ((,var (make-temp-file ,prefix t)))
     (unwind-protect
         (progn ,@body)
       (when (file-directory-p ,var)
         (delete-directory ,var t)))))

(defun chirp-test-transient-suffix-plist (prefix key)
  "Return the property plist for KEY in transient PREFIX."
  (let ((suffix (transient-get-suffix prefix key)))
    (if (integerp (car suffix)) (nth 2 suffix) (cdr suffix))))

(defconst chirp-test-gif
  (base64-decode-string "R0lGODlhAQABAIAAAAAAAP///ywAAAAAAQABAAACAUwAOw==")
  "A complete one-pixel GIF for media fixtures.")

(defun chirp-test--http-server-filter (files proc chunk)
  "Serve HTTP GET requests for FILES on loopback client PROC with CHUNK."
  (let ((buf (concat (or (process-get proc 'chirp-req) "") chunk)))
    (while (string-match "\r\n\r\n" buf)
      (let* ((header (substring buf 0 (match-beginning 0)))
             (rest (substring buf (match-end 0)))
             (path (and (string-match "\\`GET /\\([^ ?\r\n]*\\) HTTP/" header)
                        (match-string 1 header)))
             (body (cdr (assoc path files)))
             (result (if (functionp body) (funcall body) body))
             (data (if (stringp result) result ""))
             (status (if (stringp result) "200 OK" (format "%d Error" (or result 404))))
             (response (format "HTTP/1.1 %s\r\nContent-Length: %d\r\n\r\n%s"
                               status (string-bytes data) data)))
        (setq buf rest)
        (when (process-live-p proc)
          (ignore-errors (process-send-string proc response)))))
    (process-put proc 'chirp-req buf)))

(defun chirp-test-with-media-server (files fn)
  "Run FN with a loopback URL serving FILES to Chirp's curl downloader."
  (let ((chirp-media-prefetch-command (executable-find "curl"))
        (process-environment (append '("NO_PROXY=127.0.0.1" "no_proxy=127.0.0.1") process-environment))
        server clients port)
    (unless chirp-media-prefetch-command (ert-skip "curl unavailable"))
    (unwind-protect
        (progn
          (condition-case err
              (progn
                (setq server (make-network-process
                              :name "chirp-test-http" :server t :host "127.0.0.1" :service 0
                              :family 'ipv4 :coding 'binary :noquery t
                              :log (lambda (_ client _) (push client clients))
                              :filter (apply-partially #'chirp-test--http-server-filter files))
                      port (process-contact server :service))
                (delete-process (make-network-process :name "chirp-test-probe" :host "127.0.0.1"
                                                      :service port :family 'ipv4 :noquery t)))
            (file-error (ert-skip (error-message-string err))))
          (cl-letf (((symbol-function 'display-images-p) #'always))
            (funcall fn (format "http://127.0.0.1:%d" port))))
      (dolist (proc (cons server clients))
        (when (and proc (process-live-p proc)) (delete-process proc))))))

(defmacro chirp-test-wait-for (condition)
  "Process asynchronous events until CONDITION holds, failing on timeout."
  `(with-timeout (6 (ert-fail '(timeout ,condition)))
     (while (not ,condition) (accept-process-output nil 0.02))))

(defun chirp-test-make-tweet (&rest props)
  "Return a normalized tweet plist with defaults overridden by PROPS."
  (let ((tweet (list :kind 'tweet
                     :id "1"
                     :author-name "Alice"
                     :author-handle "alice"
                     :text "Hello")))
    (while props
      (setq tweet (plist-put tweet (car props) (cadr props))
            props (cddr props)))
    tweet))

(defun chirp-test-make-http-buffer (status body &optional headers)
  "Return a live retrieval buffer with HTTP STATUS, BODY, and HEADERS.
HEADERS is an optional list of \"Name: Value\" lines."
  (let ((buffer (generate-new-buffer " *chirp-test-http*")))
    (with-current-buffer buffer
      (set-buffer-multibyte nil)
      (insert (format "HTTP/1.1 %d\r\n" (or status 200)))
      (dolist (header headers)
        (insert header "\r\n"))
      (insert "\r\n")
      (setq-local url-http-response-status status)
      (setq-local url-http-end-of-headers (point-marker))
      (when body
        (insert (if (multibyte-string-p body)
                    (encode-coding-string body 'utf-8)
                  body))))
    buffer))

(defun chirp-test-write-sqlite-db (file statements)
  "Create SQLite database FILE and execute STATEMENTS in one fast transaction.
Each element of STATEMENTS is either a SQL string or (SQL . VALUES)."
  (make-directory (file-name-directory file) t)
  (let ((db (sqlite-open file)))
    (unwind-protect
        (progn
          (sqlite-execute db "PRAGMA synchronous = OFF")
          (sqlite-execute db "PRAGMA journal_mode = MEMORY")
          (sqlite-execute db "BEGIN")
          (dolist (stmt statements)
            (if (consp stmt)
                (sqlite-execute db (car stmt) (cdr stmt))
              (sqlite-execute db stmt)))
          (sqlite-execute db "COMMIT"))
      (sqlite-close db))))

(provide 'chirp-test-helpers)

;;; chirp-test-helpers.el ends here
