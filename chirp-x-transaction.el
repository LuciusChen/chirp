;;; chirp-x-transaction.el --- X client transaction tokens -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Pure Emacs Lisp implementation of X's web client transaction protocol,
;; adapted from emacs-apps/chirp.  Retrieves verification and animation
;; metadata through `url.el' with a cookie-scoped in-memory cache so X API
;; requests include valid `X-Client-Transaction-Id' headers without external
;; dependencies.

;;; Code:

(require 'cl-lib)
(require 'chirp-core)
(require 'dom)
(require 'subr-x)
(require 'url)
(require 'url-http)

(defconst chirp-x-transaction--epoch 1682924400
  "Epoch offset used by X's client transaction timestamp.")

(defconst chirp-x-transaction--timeout 30
  "Maximum seconds for each transaction metadata GET.")

(defconst chirp-x-transaction--body-limit (* 2 1024 1024)
  "Maximum bytes accepted for each transaction metadata GET.")

(defconst chirp-x-transaction--cache-lifetime 3600
  "Seconds for which cached transaction material remains fresh.")

(defvar chirp-x-transaction--cache nil
  "In-memory (COOKIE-HASH EXPIRES-AT MATERIAL) for the current cookie pair.")

(defvar chirp-x-transaction--pending nil
  "In-flight preparation entry (COOKIE-HASH . LISTENERS), or nil.")

(defun chirp-x-transaction-clear-cache ()
  "Clear cached and in-flight transaction material."
  (setq chirp-x-transaction--cache nil
        chirp-x-transaction--pending nil))

(defun chirp-x-transaction--fail (message)
  "Signal a readable transaction preparation error with MESSAGE."
  (error "X transaction: %s" message))

(defun chirp-x-transaction--node-text (node)
  "Return concatenated text inside DOM NODE without inserting spaces."
  (mapconcat (lambda (child)
               (cond
                ((stringp child) child)
                ((consp child) (chirp-x-transaction--node-text child))
                (t "")))
             (dom-children node)
             ""))

(defun chirp-x-transaction--xweb-url (url &optional spec)
  "Validate trusted x-web URL, or resolve relative SPEC against URL."
  (let ((target (if spec
                    (when (and (stringp url) (stringp spec) (string-prefix-p "./" spec))
                      (concat (replace-regexp-in-string "[^/]+\\'" "" url)
                              (substring spec 2)))
                  url)))
    (when (and (stringp target)
               (not (string-search ".." target))
               (string-match-p
                "\\`https://abs\\.twimg\\.com/x-web/[A-Za-z0-9._/-]+\\.js\\'"
                target))
      target)))

(defun chirp-x-transaction--import-map (scripts)
  "Extract trusted x-web URL remappings from importmap SCRIPTS."
  (let ((map (make-hash-table :test #'equal)))
    (dolist (script scripts)
      (when-let* ((parsed (ignore-errors
                            (json-parse-string script :object-type 'hash-table)))
                  ((hash-table-p parsed))
                  (imports (gethash "imports" parsed))
                  ((hash-table-p imports)))
        (maphash
         (lambda (from to)
           (when (and (not (gethash from map))
                      (chirp-x-transaction--xweb-url from)
                      (chirp-x-transaction--xweb-url to))
             (puthash from to map)))
         imports)))
    (unless (zerop (hash-table-count map)) map)))

(defun chirp-x-transaction--script-url (scripts)
  "Derive the trusted transaction chunk URL from runtime SCRIPTS."
  (let ((case-fold-search nil) urls)
    (dolist (script scripts)
      (when (string-match
             "\\.u=[[:alnum:]_$]+=>((\\({[^{}]+}\\))\\[[[:alnum:]_$]+\\]||[[:alnum:]_$]+)[+]\"\\.\"[+](\\({[^{}]+}\\))\\[[[:alnum:]_$]+\\][+]\"\\([a-f]*\\)\\.js\""
             script)
        (when (save-match-data
                (string-match "\\.u=[[:alnum:]_$]+=>" script (match-end 0)))
          (chirp-x-transaction--fail "ambiguous transaction runtime"))
        (let ((names (match-string 1 script))
              (hashes (match-string 2 script))
              (suffix (match-string 3 script)))
          (unless (string-match-p
                   "\\.p=\"https://abs\\.twimg\\.com/responsive-web/client-web/\""
                   script)
            (chirp-x-transaction--fail "untrusted runtime asset base"))
          (when (string-match
                 "\\(?:{\\|,\\)\\([0-9]+\\):\"ondemand\\.s\"\\(?:,\\|}\\)"
                 names)
            (let ((chunk (match-string 1 names)))
              (unless (string-match
                       (concat "\\(?:{\\|,\\)" chunk
                               ":\"\\([0-9a-f]\\{8,64\\}\\)\"\\(?:,\\|}\\)")
                       hashes)
                (chirp-x-transaction--fail "missing transaction chunk hash"))
              (push (concat "https://abs.twimg.com/responsive-web/client-web/ondemand.s."
                            (match-string 1 hashes) suffix ".js")
                    urls))))))
    (unless urls
      (dolist (script scripts)
        (let ((pos 0))
          (while (string-match
                  "entryHref=[\"'`]\\(https://abs\\.twimg\\.com/x-web/[A-Za-z0-9._/-]+\\.js\\)[\"'`]"
                  script pos)
            (when-let* ((url (chirp-x-transaction--xweb-url (match-string 1 script))))
              (push url urls))
            (setq pos (match-end 0)))))
      (setq urls (delete-dups (nreverse urls))))
    (unless (= (length urls) 1)
      (chirp-x-transaction--fail "missing or ambiguous transaction runtime"))
    (car urls)))

(defun chirp-x-transaction--next-module-url (url script)
  "Return the next trusted x-web module URL referenced by SCRIPT at URL, or nil."
  (when (chirp-x-transaction--xweb-url url)
    (let ((case-fold-search nil))
      (or
       (when (string-search "x-client-transaction-id" script)
         (let ((pos 0) chunks)
           (while (string-match
                   "import([\"'`]\\(\\./[A-Za-z0-9._/-]+\\.js\\)[\"'`])\\.then((?\\([[:alnum:]_$]+\\))?=>\\2\\.default())"
                   script pos)
             (let* ((start (match-beginning 0))
                    (tx-pos (string-search "x-client-transaction-id" script
                                           (max 0 (- start 2000)))))
               (when (and tx-pos (<= tx-pos (+ start 2000)))
                 (push (match-string 1 script) chunks)))
             (setq pos (match-end 0)))
           (setq chunks (delete-dups chunks))
           (when (= (length chunks) 1)
             (chirp-x-transaction--xweb-url url (car chunks)))))
       (when (string-match
              "getClientTransactionId:[ \t\n]*\\(?:([^)]*)[ \t\n]*=>[ \t\n]*\\)?\\([[:alnum:]_$]+\\)"
              script)
         (let ((fn (regexp-quote (match-string 1 script))) (pos 0) matches)
           (while (string-match
                   "import[ \t\n]*{\\([^}]+\\)}[ \t\n]*from[ \t\n]*[\"'`]\\(\\./[A-Za-z0-9._/-]+\\.js\\)[\"'`]"
                   script pos)
             (when (string-match-p
                    (concat "\\(?:\\`\\|,\\)[ \t\n]*\\(?:[[:alnum:]_$]+[ \t\n]+as[ \t\n]+\\)?"
                            fn "[ \t\n]*\\(?:,\\|\\'\\)")
                    (match-string 1 script))
               (push (match-string 2 script) matches))
             (setq pos (match-end 0)))
           (setq matches (delete-dups matches))
           (when (= (length matches) 1)
             (chirp-x-transaction--xweb-url url (car matches)))))))))

(defun chirp-x-transaction--rows (path)
  "Parse and validate sixteen animation rows in SVG PATH."
  (unless (and (stringp path) (string-prefix-p "M 10,30 C" path))
    (chirp-x-transaction--fail "malformed animation path"))
  (let ((rows (split-string (substring path 9) "C")))
    (unless (= (length rows) 16)
      (chirp-x-transaction--fail "animation must have sixteen rows"))
    (vconcat
     (mapcar
      (lambda (row)
        (unless (string-match-p
                 "\\` *[0-9]+,[0-9]+ [0-9]+,[0-9]+ [0-9]+,[0-9]+ h [0-9]+ s [0-9]+,[0-9]+ [0-9]+,[0-9]+ *\\'"
                 row)
          (chirp-x-transaction--fail "malformed animation row"))
        (let ((values (mapcar #'string-to-number
                              (split-string row "[^0-9]+" t))))
          (unless (and (= (length values) 11)
                       (cl-every (lambda (value) (<= 0 value 255)) values))
            (chirp-x-transaction--fail "animation byte out of bounds"))
          (vconcat values)))
      rows))))

(defun chirp-x-transaction-bootstrap (html)
  "Parse public transaction metadata from HTML.

Return a plist with `:key' (48 unibyte verification bytes), `:frames' (four
parsed SVG row vectors), `:script-url' (a trusted static asset URL), and
`:import-map' (a hash table of trusted x-web URL remappings, or nil)."
  (unless (fboundp 'libxml-parse-html-region)
    (chirp-x-transaction--fail "Emacs needs built-in libxml HTML support"))
  (let* ((case-fold-search nil)
         (dom (with-temp-buffer
                (insert html)
                (libxml-parse-html-region (point-min) (point-max))))
         (metas (cl-remove-if-not
                 (lambda (node)
                   (equal (dom-attr node 'name) "twitter-site-verification"))
                 (dom-by-tag dom 'meta)))
         (frames (make-vector 4 nil))
         key)
    (unless (= (length metas) 1)
      (chirp-x-transaction--fail "missing or ambiguous verification key"))
    (let ((encoded (dom-attr (car metas) 'content)))
      (unless (and (stringp encoded)
                   (string-match-p "\\`[A-Za-z0-9+/]\\{64\\}\\'" encoded))
        (chirp-x-transaction--fail "malformed verification key"))
      (setq key (base64-decode-string encoded)))
    (dolist (svg (dom-by-tag dom 'svg))
      (let ((id (dom-attr svg 'id)))
        (when (and (stringp id)
                   (string-match "\\`loading-x-anim-\\([0-3]\\)\\'" id))
          (let* ((index (string-to-number (match-string 1 id)))
                 (group (car (dom-by-tag svg 'g)))
                 (paths (dom-by-tag group 'path)))
            (when (or (aref frames index) (/= (length paths) 2))
              (chirp-x-transaction--fail "ambiguous animation frame"))
            (aset frames index
                  (chirp-x-transaction--rows (dom-attr (cadr paths) 'd)))))))
    (unless (cl-every #'identity frames)
      (chirp-x-transaction--fail "missing animation frame"))
    (let (scripts import-maps)
      (dolist (node (dom-by-tag dom 'script))
        (let ((text (chirp-x-transaction--node-text node)))
          (if (equal (downcase (string-trim (or (dom-attr node 'type) ""))) "importmap")
              (push text import-maps)
            (push text scripts))))
      (list :key key
            :frames frames
            :script-url (chirp-x-transaction--script-url (nreverse scripts))
            :import-map (chirp-x-transaction--import-map (nreverse import-maps))))))

(defun chirp-x-transaction--indices (script)
  "Extract the row index and three time indices from static SCRIPT."
  (let ((case-fold-search nil) (position 0) indices variable)
    (while (string-match
            "\\([[:alpha:]_$][[:alnum:]_$]*\\)\\[\\([0-9]+\\)\\],[ \t\n]*16\\(?:[^0-9]\\|\\'\\)"
            script position)
      (let ((name (match-string 1 script))
            (index (string-to-number (match-string 2 script))))
        (when (or (>= index 48) (and variable (not (equal name variable))))
          (chirp-x-transaction--fail "invalid dynamic key indices"))
        (setq variable name)
        (push index indices))
      (setq position (match-end 0)))
    (unless (= (length indices) 4)
      (chirp-x-transaction--fail "missing or ambiguous dynamic key indices"))
    (nreverse indices)))

(defun chirp-x-transaction--fixed-two (value)
  "Return VALUE rounded to two decimal places with JS binary tie rounding."
  (let* ((parts (frexp (abs (float value))))
         (mantissa (round (* (car parts) (expt 2 53))))
         (exponent (- (cdr parts) 53))
         (numerator (* mantissa 100))
         (denominator 1))
    (if (>= exponent 0)
        (setq numerator (ash numerator exponent))
      (setq denominator (ash 1 (- exponent))))
    (let* ((rounded (/ (+ (* numerator 2) denominator) (* denominator 2)))
           (decimal (format "%s%d.%02d" (if (< value 0) "-" "")
                            (/ rounded 100) (% rounded 100))))
      (string-to-number decimal))))

(defun chirp-x-transaction--hex (value)
  "Format the magnitude of finite VALUE as a radix-16 number."
  (let* ((magnitude (abs (float value)))
         (whole (floor magnitude))
         (fraction (- magnitude whole))
         (result (format "%x" whole))
         (count 0))
    (when (> fraction 0)
      (setq result (concat result "."))
      (while (and (> fraction 0) (< count 16))
        (setq fraction (* fraction 16))
        (let ((digit (floor fraction)))
          (setq result (concat result (format "%x" digit))
                fraction (- fraction digit)
                count (1+ count))))
      (unless (= fraction 0)
        (chirp-x-transaction--fail "nonterminating animation number")))
    result))

(defun chirp-x-transaction--cubic-coordinate (a b parameter)
  "Evaluate one cubic coordinate with controls A and B at PARAMETER."
  (let ((inverse (- 1.0 parameter)))
    (+ (* 3.0 a inverse inverse parameter)
       (* 3.0 b inverse parameter parameter)
       (* parameter parameter parameter))))

(defun chirp-x-transaction--bezier (controls time)
  "Evaluate CSS cubic-bezier CONTROLS at progress TIME."
  (let ((x1 (aref controls 0)) (y1 (aref controls 1))
        (x2 (aref controls 2)) (y2 (aref controls 3)))
    (cond
     ((<= time 0) 0.0)
     ((>= time 1) 1.0)
     (t
      (let ((low 0.0) (high 1.0) (parameter 0.5))
        (dotimes (_ 52)
          (setq parameter (/ (+ low high) 2.0))
          (if (< (chirp-x-transaction--cubic-coordinate x1 x2 parameter) time)
              (setq low parameter)
            (setq high parameter)))
        (chirp-x-transaction--cubic-coordinate y1 y2 parameter))))))

(defun chirp-x-transaction--animation (row time)
  "Compute the browser animation fingerprint from ROW at TIME milliseconds."
  (let* ((controls (make-vector 4 nil))
         (progress (/ (* 10 (floor (+ (/ time 10.0) 0.5))) 4096.0)))
    (dotimes (index 4)
      (aset controls index
            (chirp-x-transaction--fixed-two
             (+ (* (aref row (+ 7 index))
                   (/ (if (cl-oddp index) 2.0 1.0) 255))
                (if (cl-oddp index) -1 0)))))
    (let* ((eased (chirp-x-transaction--bezier controls progress))
           (angle (* (floor (+ 60 (/ (* (aref row 6) 300.0) 255))) eased))
           (radians (* angle (/ float-pi 180)))
           (cosine (cos radians))
           (sine (sin radians))
           values)
      (dotimes (index 3)
        (push (floor (+ 0.5 (max 0 (min 255
                                        (+ (aref row index)
                                           (* eased (- (aref row (+ index 3))
                                                       (aref row index))))))))
              values))
      (setq values
            (append (nreverse values)
                    (mapcar (lambda (value)
                              (chirp-x-transaction--fixed-two
                               (string-to-number (format "%.6g" value))))
                            (list cosine sine (- sine) cosine))
                    '(0 0)))
      (string-replace "." ""
                      (mapconcat #'chirp-x-transaction--hex values "")))))

(defun chirp-x-transaction-material (bootstrap script)
  "Compute `:key' and `:animation' material from BOOTSTRAP and static SCRIPT."
  (let* ((key (plist-get bootstrap :key))
         (frames (plist-get bootstrap :frames))
         (indices (chirp-x-transaction--indices script))
         (frame (aref frames (% (aref key 5) 4)))
         (row (aref frame (% (aref key (car indices)) 16)))
         (time (cl-reduce #'* (cdr indices)
                          :key (lambda (index) (% (aref key index) 16)))))
    (list :key key :animation (chirp-x-transaction--animation row time))))

(defun chirp-x-transaction-id (material method path &optional unix-time random-byte)
  "Return an unpadded ASCII base64 transaction ID for METHOD and PATH.

MATERIAL comes from `chirp-x-transaction-material'.  METHOD must be uppercase
and PATH is the GraphQL pathname without a query string.  Optional UNIX-TIME
and RANDOM-BYTE override current time and the random mask byte for tests."
  (let* ((key (plist-get material :key))
         (animation (plist-get material :animation))
         (seconds (- (floor (or unix-time (float-time))) chirp-x-transaction--epoch))
         (mask (if (null random-byte) (random 256) random-byte))
         (digest (secure-hash
                  'sha256
                  (encode-coding-string
                   (format "%s!%s!%dobfiowerehiring%s" method path seconds animation)
                   'utf-8 t)
                  nil nil t))
         (bytes (concat (unibyte-string mask) key
                        (apply #'unibyte-string
                               (mapcar (lambda (shift) (logand (ash seconds (- shift)) 255))
                                       '(0 8 16 24)))
                        (substring digest 0 16) (unibyte-string 3))))
    (cl-loop for index from 1 below (length bytes)
             do (aset bytes index (logxor mask (aref bytes index))))
    (string-trim-right (base64-encode-string bytes t) "=+")))

(defun chirp-x-transaction--extract-body (stage request-status)
  "Extract bounded UTF-8 response body for STAGE given REQUEST-STATUS."
  (let* ((http-status (chirp-http-response-status request-status))
         (cached-header-end
          (when (and (eq http-status 304) (equal stage "script"))
            ;; url.el restores the cached response, but the status and header
            ;; marker still refer to the 304. Find the cached header boundary.
            (save-excursion
              (goto-char (point-min))
              (when (and (looking-at "HTTP/[0-9.]+ 200[ \t\r\n]")
                         (re-search-forward "\r?\n\r?\n" nil t)
                         (not (eobp)))
                (1- (point)))))))
    (unless (or (eq http-status 200) cached-header-end)
      (error "X transaction %s retrieval failed%s"
             stage
             (cond
              (http-status (format " (HTTP %d)" http-status))
              ((plist-get request-status :error)
               (format ": %s" (error-message-string (plist-get request-status :error))))
              (t ""))))
    (let* ((start (chirp-http-response-body-start
                   chirp-x-transaction--body-limit
                   (format "X transaction %s response" stage)
                   cached-header-end))
           (raw (buffer-substring-no-properties start (point-max))))
      (if (multibyte-string-p raw)
          raw
        (decode-coding-string raw 'utf-8)))))

(defun chirp-x-transaction--fetch (stage url headers user-agent accept on-success on-error)
  "Fetch STAGE URL with HEADERS, USER-AGENT, and ACCEPT.

Call ON-SUCCESS with the decoded response body or ON-ERROR with a message."
  (chirp-http-request
   url
   :method "GET"
   :headers headers
   :user-agent user-agent
   :accept (or accept "*/*")
   :timeout chirp-x-transaction--timeout
   :keepalive t
   :allow-cache (equal stage "script")
   :on-response
   (lambda (status)
     (let ((result
            (condition-case err
                (list :ok (chirp-x-transaction--extract-body stage status))
              (error (list :err (error-message-string err))))))
       (lambda ()
         (if (eq (car result) :ok)
             (funcall on-success (cadr result))
           (funcall on-error (cadr result))))))
   :on-timeout
   (lambda ()
     (funcall on-error
              (format "X transaction %s retrieval timed out" stage)))))

(defun chirp-x-transaction-prepare (credentials user-agent callback errback)
  "Prepare transaction material for CREDENTIALS using USER-AGENT.

CALLBACK receives the parsed material plist and ERRBACK receives a readable
error string.  Fresh cookie-scoped cache hits invoke CALLBACK synchronously."
  (let* ((auth-token (plist-get credentials :auth-token))
         (ct0 (plist-get credentials :ct0))
         (cookie-hash (secure-hash 'sha256 (concat auth-token "\0" ct0)))
         (cache chirp-x-transaction--cache))
    (cond
     ((and (equal cookie-hash (car cache))
           (< (float-time) (cadr cache)))
      (funcall callback (caddr cache)))
     ((and chirp-x-transaction--pending
           (equal cookie-hash (car chirp-x-transaction--pending)))
      (setcdr chirp-x-transaction--pending
              (append (cdr chirp-x-transaction--pending)
                      (list (cons callback errback)))))
     (t
      (let ((entry (cons cookie-hash (list (cons callback errback)))))
        (setq chirp-x-transaction--pending entry)
        (cl-labels
            ((settle (ok value)
               (let ((listeners (cdr entry)))
                 (when (eq chirp-x-transaction--pending entry)
                   (setq chirp-x-transaction--pending nil))
                 (dolist (listener listeners)
                   (condition-case err
                       (funcall (if ok (car listener) (cdr listener)) value)
                     (error
                      (display-warning
                       'chirp-x-transaction
                       (format "Transaction listener failed: %s"
                               (error-message-string err))
                       :warning))))))
             (fail (message)
               (settle nil (chirp-redact-http-error message "X transaction request")))
             (fetch-script (bootstrap url depth)
               (let* ((map (plist-get bootstrap :import-map))
                      (url (or (and map (gethash url map)) url)))
                 ;; Static CDN script requests must never carry session cookies.
                 (chirp-x-transaction--fetch
                  "script" url nil user-agent "*/*"
                  (apply-partially #'handle-script bootstrap url depth)
                  #'fail)))
             (handle-script (bootstrap url depth script-body)
               (condition-case err
                   (if-let* ((next (and (< depth 2)
                                        (chirp-x-transaction--next-module-url url script-body))))
                       (fetch-script bootstrap next (1+ depth))
                     (let ((material (chirp-x-transaction-material bootstrap script-body)))
                       (when (eq chirp-x-transaction--pending entry)
                         (setq chirp-x-transaction--cache
                               (list cookie-hash
                                     (+ (float-time) chirp-x-transaction--cache-lifetime)
                                     material)))
                       (settle t material)))
                 (error (fail (error-message-string err)))))
             (handle-home (html)
               (condition-case err
                   (let ((bootstrap (chirp-x-transaction-bootstrap html)))
                     (fetch-script bootstrap (plist-get bootstrap :script-url) 0))
                 (error (fail (error-message-string err))))))
          (condition-case err
              (chirp-x-transaction--fetch
               "bootstrap"
               "https://x.com/home"
               `(("Cookie" . ,(encode-coding-string
                               (format "auth_token=%s; ct0=%s" auth-token ct0)
                               'us-ascii)))
               user-agent
               "text/html"
               #'handle-home
               #'fail)
            (error (fail (error-message-string err))))))))))

(provide 'chirp-x-transaction)

;;; chirp-x-transaction.el ends here
