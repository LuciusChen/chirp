;;; chirp-core.el --- Shared state and utilities for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Shared customization, normalized tweet data, buffer state, and navigation
;; utilities used by Chirp's view modules.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'browse-url)
(require 'url)
(require 'url-http)
(require 'face-remap)

(autoload 'chirp-x-session-key "chirp-x")
(autoload 'chirp-dispatch "chirp-actions" nil t)

(declare-function chirp-open-url "chirp" (url &optional new-window))
(declare-function chirp-backend-whoami "chirp-backend" (callback &optional errback))
(declare-function chirp-backend-envelope-next-cursor "chirp-backend" (envelope))
(declare-function chirp-backend-tweet "chirp-backend" (tweet-id callback &optional errback))
(declare-function chirp-profile-open "chirp-profile" (handle &optional buffer mode))
(declare-function chirp-profile-followers "chirp" (handle))
(declare-function chirp-profile-following-users "chirp" (handle))
(declare-function chirp-thread-open "chirp-thread" (tweet-or-url &optional focus-id buffer))
(declare-function chirp--dispatch-mouse-action "chirp-actions" (event))
(declare-function chirp-compose-post "chirp-actions" ())
(declare-function chirp-reply-at-point "chirp-actions" ())
(declare-function chirp-quote-at-point "chirp-actions" ())
(declare-function chirp-toggle-retweet-at-point "chirp-actions" ())
(declare-function chirp-toggle-like-at-point "chirp-actions" ())
(declare-function chirp-toggle-bookmark-at-point "chirp-actions" ())
(declare-function chirp-translate-at-point "chirp-actions" ())
(declare-function chirp-copy-url-at-point "chirp-actions" ())
(declare-function chirp-toggle-follow-user-at-point "chirp-actions" ())
(declare-function chirp-notifications "chirp" ())
(declare-function chirp-media-playback-url "chirp-media" (media))
(declare-function chirp-search "chirp" (query))
(declare-function chirp-render-refresh-entries "chirp-render" (keys))
(declare-function chirp-media-at-point "chirp-media" ())
(declare-function chirp-media-open "chirp-media" (media-list index &optional title buffer))
(declare-function chirp-media-open-at-point "chirp-media" ())
(declare-function chirp-media-download-at-point "chirp-media" ())
(declare-function chirp-media-prefetch-tweet "chirp-media" (tweet buffer))
(declare-function chirp-media-prefetch-article-body "chirp-media" (tweet buffer))

(defgroup chirp nil
  "Browse X/Twitter from Emacs."
  :group 'applications)

(defcustom chirp-translation-language "zh"
  "Target language code for manual and automatic tweet translations."
  :type 'string
  :group 'chirp)

(defcustom chirp-auto-translate-except nil
  "Languages to leave in the original when automatically translating posts.
A nonempty list enables translation into `chirp-translation-language'.
A code such as \"en\" also matches regional variants such as \"en-GB\".
The target language and posts without an identified language are skipped.
Nil leaves translation manual."
  :type '(repeat string)
  :group 'chirp)

(defcustom chirp-buffer-name "*chirp*"
  "Base buffer name used for newly created Chirp views."
  :type 'string
  :group 'chirp)

(defcustom chirp-default-max-results 20
  "Default number of posts requested for list views."
  :type 'integer
  :group 'chirp)

(defcustom chirp-timeline-refresh-max-results 10
  "Number of head posts requested when refreshing a timeline with `g'.

Refreshing only needs a recent head window to detect and merge newer posts, so
this can stay smaller than `chirp-default-max-results' for better latency.
Set it to nil to refresh using the current timeline size instead."
  :type '(choice (const :tag "Use current timeline size" nil)
                 integer)
  :group 'chirp)

(defcustom chirp-rerender-idle-delay 0.2
  "Seconds Chirp waits for Emacs to go idle before background rerenders.

This applies to lightweight redraws triggered by async media and
quoted-tweet enrichment.  Using an idle timer keeps cursor and mouse movement
smoother while background data arrives."
  :type 'number
  :group 'chirp)

(defcustom chirp-timeline-load-more-step 20
  "Number of additional posts fetched when loading more timeline items."
  :type 'integer
  :group 'chirp)

(defcustom chirp-auto-load-distance 160
  "Load older entries within this many characters of the visible bottom.
The distance is measured from the end of the window to the end of the
buffer.  Set this to zero to wait for the bottom or nil for manual paging."
  :type '(choice (const :tag "Manual paging only" nil) natnum)
  :group 'chirp)

(defcustom chirp-profile-post-limit 15
  "Number of posts fetched per profile page."
  :type 'integer
  :group 'chirp)

(defcustom chirp-thread-max-results 20
  "Number of tweets to request when opening a thread."
  :type 'integer
  :group 'chirp)

(defcustom chirp-hide-promoted-posts t
  "When non-nil, hide tweets explicitly marked as promoted by X."
  :type 'boolean
  :group 'chirp)

(defcustom chirp-highlight-current-entry t
  "When non-nil, subtly highlight the header line of the entry at point."
  :type 'boolean
  :group 'chirp)

(defface chirp-current-entry
  '((t :inherit hl-line :extend t))
  "Face used to highlight the active entry header line in Chirp views."
  :group 'chirp)

(defvar chirp-search-history nil
  "Minibuffer history for Chirp search queries.")

(defcustom chirp-show-avatars t
  "When non-nil, show avatar images in Chirp views."
  :type 'boolean
  :group 'chirp)

(defcustom chirp-show-premium-badges t
  "When non-nil, show X Premium blue checkmarks beside account names."
  :type 'boolean
  :group 'chirp)

(defcustom chirp-show-tweet-media t
  "When non-nil, show tweet media thumbnails in list and thread views.

When nil, Chirp keeps compact text entries for media so RET and download
commands still work, and displays alt text when X provides it."
  :type 'boolean
  :group 'chirp)

(defvar-local chirp--refresh-function nil
  "Function used to refresh the current Chirp buffer.")

(defvar-local chirp--view-title nil
  "Human-readable title for the current Chirp buffer.")

(defvar-local chirp--request-token nil
  "Latest async request token for the current Chirp buffer.")

(defvar-local chirp--timeline-kind nil
  "Timeline kind shown in the current Chirp buffer.")

(defvar-local chirp--timeline-limit nil
  "Current max post count for the active timeline buffer.")

(defvar-local chirp--timeline-next-cursor nil
  "Pagination cursor used to fetch older posts for the active timeline buffer.")

(defvar-local chirp--timeline-load-more-function nil
  "Function used to fetch older posts for the current timeline.")

(defvar-local chirp--timeline-exhausted-p nil
  "Non-nil when the active timeline has no more older posts to fetch.")

(defvar-local chirp-view-session nil
  "Login session that supplied the current view.")
(put 'chirp-view-session 'permanent-local t)

(defvar-local chirp--auto-page-attempt nil
  "Cursor and buffer end at the last automatic page request.")
(put 'chirp--auto-page-attempt 'permanent-local t)

(defvar-local chirp--rerender-function nil
  "Function used to redraw the current Chirp view without refetching data.")

(defvar-local chirp--expanded-tweet-ids nil
  "Hash table of tweet ids expanded inline in the current Chirp buffer.")

(defvar-local chirp--rerender-timer nil
  "Pending timer used to coalesce lightweight Chirp rerenders.")

(defvar-local chirp--pending-redraw nil
  "Post IDs or media paths awaiting redraw, or t when the whole view has changed.")

(defvar-local chirp--scroll-timer nil
  "Coalesced timer checking whether scrolled windows reached the load zone.")

(defvar-local chirp--scroll-windows nil
  "Pending `(CURSOR . WINDOWS)' awaiting a deferred scroll load check.")

(defvar-local chirp--entry-wrap-navigation t
  "When non-nil, entry navigation wraps around at buffer boundaries.")

(defvar-local chirp--profile-handle nil
  "Profile handle represented by the current profile buffer, or nil.")

(defvar-local chirp--profile-view-mode nil
  "Current profile subview mode for the active profile buffer.")

(defvar-local chirp--profile-switch-mode-function nil
  "Function used to switch the current profile buffer to another subview.")

(defvar-local chirp--cycle-subview-function nil
  "Zero-argument function that cycles subview tabs for the current buffer.")

(defvar-local chirp--toggle-hidden-replies-function nil
  "Function used to toggle filtered replies in the current thread buffer.")

(defvar-local chirp--status-text nil
  "Persistent status text shown for the current Chirp buffer.")

(defvar-local chirp--status-kind nil
  "Kind of status currently shown for the current Chirp buffer.")

(defvar-local chirp--status-start-time nil
  "Timestamp when the current Chirp status started.")

(defvar-local chirp--status-timer nil
  "Timer used to refresh Chirp's persistent status display.")

(defvar-local chirp--current-entry-overlay nil
  "Overlay highlighting the active entry header line.")

(put 'chirp--request-token 'permanent-local t)
(put 'chirp--expanded-tweet-ids 'permanent-local t)
(put 'chirp--status-text 'permanent-local t)
(put 'chirp--status-kind 'permanent-local t)
(put 'chirp--status-start-time 'permanent-local t)
(put 'chirp--status-timer 'permanent-local t)

(defvar chirp-response-session nil
  "Account that requested the X response currently being decoded.")

(defvar chirp-tweet-state-overrides (make-hash-table :test #'equal)
  "Map (SESSION . TWEET-ID) to confirmed overrides such as likes and bookmarks.")

(defvar chirp-pending-tweet-states (make-hash-table :test #'equal)
  "Map (view session, tweet ID, state key) to the requested symbol `on' or `off'.")

(defvar chirp-deleted-posts (make-hash-table :test #'equal)
  "IDs of posts whose deletion X confirmed during this Emacs session.")

(defvar chirp--session-generation 0
  "Monotonic counter incremented whenever the active Chirp session resets.")

(defvar chirp--before-render-hook nil
  "Hook run inside `chirp-render-into-buffer' right before redrawing content.")

(defvar chirp--after-render-hook nil
  "Hook run inside `chirp-render-into-buffer' after redrawing content.")

(defun chirp-post-deleted-p (tweet)
  "Return non-nil if X confirmed deletion of TWEET."
  (gethash (plist-get tweet :id) chirp-deleted-posts))

(defun chirp-post-action-available-p (tweet action)
  "Return non-nil when TWEET can accept ACTION based on known restrictions."
  (pcase action
    ('reply (not (plist-get tweet :reply-limited-p)))
    ('retweet (or (plist-get tweet :retweeted-p) (not (plist-get tweet :author-protected-p))))
    ('quote (not (plist-get tweet :author-protected-p)))
    (_ t)))

(defvar chirp-quoted-tweet-cache (make-hash-table :test #'equal)
  "Map (SESSION . TWEET-ID) to enriched quoted posts.")

(defun chirp--cached-response-post (id table)
  "Look up post ID in TABLE for the account that requested the response."
  (when (and id (> (hash-table-count table) 0))
    (gethash (cons (or chirp-response-session (chirp-x-session-key)) id) table)))

(defconst chirp--quoted-tweet-fetch-failed (make-symbol "chirp-quoted-tweet-fetch-failed")
  "Sentinel value used when quoted tweet enrichment fails.")

(defconst chirp--cache-missing (make-symbol "chirp-cache-missing")
  "Sentinel distinguishing absent keys from stored nil values in caches.")

(cl-defstruct (chirp--cache-queue (:constructor chirp--make-cache-queue))
  "FIFO eviction queue for a bounded hash table."
  head tail (len 0) (seq 0) epochs)

(defvar chirp--cache-queues (make-hash-table :test #'eq :weakness 'key)
  "Map bounded cache hash tables to `chirp--cache-queue' structs.")

(defun chirp--cache-new-queue (table)
  "Return a fresh FIFO queue for hash table TABLE."
  (chirp--make-cache-queue
   :epochs (make-hash-table :test (hash-table-test table))))

(defun chirp--cache-compact-queue (table state)
  "Drop stale queue entries from STATE for TABLE in place."
  (let* ((epochs (chirp--cache-queue-epochs state))
         (new-head nil)
         (new-tail nil)
         (new-len 0))
    (dolist (entry (chirp--cache-queue-head state))
      (let ((key (car entry))
            (stamp (cdr entry)))
        (when (and (not (eq (gethash key table chirp--cache-missing)
                            chirp--cache-missing))
                   (eql stamp (gethash key epochs)))
          (let ((cell (list entry)))
            (if new-tail
                (setcdr new-tail cell)
              (setq new-head cell))
            (setq new-tail cell
                  new-len (1+ new-len))))))
    (setf (chirp--cache-queue-head state) new-head
          (chirp--cache-queue-tail state) new-tail
          (chirp--cache-queue-len state) new-len)
    (when (> (hash-table-count epochs) new-len)
      (let (dead)
        (maphash (lambda (k _)
                   (when (eq (gethash k table chirp--cache-missing)
                             chirp--cache-missing)
                     (push k dead)))
                 epochs)
        (dolist (k dead)
          (remhash k epochs))))))

(defun chirp-cache-clear (table)
  "Remove all entries from bounded cache TABLE and release its queue."
  (clrhash table)
  (remhash table chirp--cache-queues))

(defun chirp-cache-put (key value table &optional limit)
  "Store KEY and VALUE in TABLE, evicting the oldest entry past LIMIT.
LIMIT defaults to 512.  Supports storing nil values and external `clrhash'."
  (let* ((cap (max 1 (or limit 512)))
         (empty (zerop (hash-table-count table)))
         (state (if empty
                    (puthash table (chirp--cache-new-queue table) chirp--cache-queues)
                  (or (gethash table chirp--cache-queues)
                      (puthash table (chirp--cache-new-queue table) chirp--cache-queues))))
         (epochs (chirp--cache-queue-epochs state))
         (present (and (not empty)
                       (not (eq (gethash key table chirp--cache-missing)
                                chirp--cache-missing)))))
    (unless present
      (while (>= (hash-table-count table) cap)
        (let ((evicted nil))
          (while (and (not evicted) (chirp--cache-queue-head state))
            (let* ((entry (pop (chirp--cache-queue-head state)))
                   (old (car entry))
                   (stamp (cdr entry)))
              (setf (chirp--cache-queue-len state)
                    (max 0 (1- (chirp--cache-queue-len state))))
              (unless (chirp--cache-queue-head state)
                (setf (chirp--cache-queue-tail state) nil))
              (when (and (not (eq (gethash old table chirp--cache-missing)
                                  chirp--cache-missing))
                         (eql stamp (gethash old epochs)))
                (remhash old table)
                (remhash old epochs)
                (setq evicted t))))
          (unless evicted
            ;; Fallback if entries were inserted without `chirp-cache-put'.
            (catch 'done
              (maphash (lambda (old _)
                         (remhash old table)
                         (remhash old epochs)
                         (throw 'done t))
                       table)))))
      (let* ((stamp (cl-incf (chirp--cache-queue-seq state)))
             (cell (list (cons key stamp))))
        (puthash key stamp epochs)
        (if (chirp--cache-queue-tail state)
            (setcdr (chirp--cache-queue-tail state) cell)
          (setf (chirp--cache-queue-head state) cell))
        (setf (chirp--cache-queue-tail state) cell)
        (cl-incf (chirp--cache-queue-len state))))
    (let ((result (puthash key value table)))
      (when (and (not present) (> (chirp--cache-queue-len state) (* 2 (max cap 8))))
        (chirp--cache-compact-queue table state))
      result)))

(defun chirp-cache-sweep (table predicate)
  "Remove all entries from TABLE for which PREDICATE(KEY VALUE) is non-nil."
  (let (stale)
    (maphash (lambda (k v)
               (when (funcall predicate k v)
                 (push k stale)))
             table)
    (when stale
      (let* ((state (gethash table chirp--cache-queues))
             (epochs (and state (chirp--cache-queue-epochs state))))
        (dolist (k stale)
          (remhash k table)
          (when epochs (remhash k epochs)))
        (when state
          (if (zerop (hash-table-count table))
              (remhash table chirp--cache-queues)
            (when (> (chirp--cache-queue-len state) (* 2 (max 8 (hash-table-count table))))
              (chirp--cache-compact-queue table state))))))
    (length stale)))

(defun chirp-same-handle-p (left right)
  "Return non-nil when handles LEFT and RIGHT match, ignoring `@' and case."
  (and (stringp left) (stringp right)
       (string-equal-ignore-case (string-remove-prefix "@" left)
                                 (string-remove-prefix "@" right))))

(defconst chirp--mime-extensions
  '(("image/jpeg" . ".jpg")
    ("image/jpeg" . ".jpeg")
    ("image/jpg" . ".jpg")
    ("image/png" . ".png")
    ("image/gif" . ".gif")
    ("image/webp" . ".webp")
    ("image/svg+xml" . ".svg"))
  "Canonical mapping between supported image MIME types and file extensions.")

(defun chirp-mime-extension (mime-type)
  "Return a canonical file extension for MIME-TYPE, or nil."
  (when (stringp mime-type)
    (cdr (assoc (downcase mime-type) chirp--mime-extensions))))

(defun chirp-extension-mime (ext)
  "Return a canonical MIME type for file extension EXT, or nil."
  (when (stringp ext)
    (let ((dot-ext (concat "." (downcase (string-remove-prefix "." ext)))))
      (car (cl-find dot-ext chirp--mime-extensions
                    :key #'cdr :test #'equal)))))

(defun chirp-next-page-cursor (current next)
  "Return NEXT pagination cursor only when it advances beyond CURRENT."
  (unless (equal current next) next))

(defun chirp-prune-append-tail (tweets append-after state-key buffer)
  "Filter deleted/removed posts from TWEETS and revalidate APPEND-AFTER.
STATE-KEY identifies a Likes/Bookmarks collection for BUFFER's session.
Return `(VISIBLE . VALID-APPEND-AFTER)'."
  (let ((visible (chirp-remaining-posts
                  tweets state-key
                  (buffer-local-value 'chirp-view-session buffer))))
    (when (and append-after (not (eq visible tweets)))
      (setq append-after (memq (car append-after) visible)))
    (cons visible append-after)))

(defun chirp-subview-tab-p ()
  "Return non-nil when the current view supports cycling subview tabs."
  (or (functionp chirp--cycle-subview-function)
      (functionp chirp--profile-switch-mode-function)))

(defun chirp-cycle-subview ()
  "Cycle subview tabs in Profile, Notifications, or Search views."
  (interactive)
  (cond
   ((functionp chirp--cycle-subview-function)
    (funcall chirp--cycle-subview-function))
   ((functionp chirp--profile-switch-mode-function)
    (funcall chirp--profile-switch-mode-function :next))
   (t
    (user-error "Current view has no subview tabs"))))

(defun chirp-http-response-status (request-status)
  "Return HTTP status integer from REQUEST-STATUS or the retrieval buffer."
  (or (and (boundp 'url-http-response-status)
           (integerp url-http-response-status)
           url-http-response-status)
      (let ((error-data (plist-get request-status :error)))
        (and (listp error-data)
             (eq (nth 1 error-data) 'http)
             (integerp (nth 2 error-data))
             (nth 2 error-data)))))

(defun chirp-http-response-body-start (limit &optional label)
  "Return HTTP body start position in the current buffer if within LIMIT bytes.
Optional LABEL describes the response in size-limit error messages."
  (let* ((header-end (and (boundp 'url-http-end-of-headers)
                          url-http-end-of-headers))
         (raw-pos
          (cond
           ((markerp header-end) (marker-position header-end))
           ((integerp header-end) header-end)))
         (header-pos
          (min (point-max) (max (point-min) (or raw-pos (point-min)))))
         ;; url.el leaves `url-http-end-of-headers' on the LF terminating the
         ;; blank header line rather than on the first response-body byte.
         (start
          (if (and (< header-pos (point-max))
                   (eq (char-after header-pos) ?\n))
              (1+ header-pos)
            header-pos))
         (bytes (- (position-bytes (point-max)) (position-bytes start))))
    (when (> bytes limit)
      (error "%s exceeds %d bytes" (or label "HTTP response body") limit))
    start))

(cl-defun chirp-http-request
    (url &key (method "GET") headers data user-agent (accept "*/*")
         (timeout 65) keepalive on-response on-timeout)
  "Issue an async cookie-free HTTP request to URL without redirects.
METHOD, HEADERS, DATA, USER-AGENT, ACCEPT, and KEEPALIVE configure `url.el'.
ON-RESPONSE is called inside the response buffer with `status' before cleanup;
if it returns a function, that thunk is called after the buffer is killed.
ON-TIMEOUT is called if the request exceeds TIMEOUT seconds."
  (let* ((url-request-method method)
         (url-user-agent (and (stringp user-agent)
                              (if (multibyte-string-p user-agent)
                                  (encode-coding-string user-agent 'us-ascii)
                                user-agent)))
         (url-privacy-level nil)
         (url-mime-accept-string
          (if (multibyte-string-p accept)
              (encode-coding-string accept 'us-ascii)
            accept))
         (url-mime-charset-string nil)
         (url-mime-language-string nil)
         (url-extensions-header nil)
         (url-request-extra-headers headers)
         (url-request-data data)
         (url-max-redirections 0)
         (url-http-attempt-keepalives (and keepalive url-http-attempt-keepalives))
         timer
         finished
         (buffer
          (url-retrieve
           url
           (lambda (status)
             (let ((response (current-buffer)))
               (unless finished
                 (setq finished t)
                 (when timer (cancel-timer timer))
                 (let ((callback-fn
                        (unwind-protect
                            (funcall on-response status)
                          (when (buffer-live-p response)
                            (kill-buffer response)))))
                   (when (functionp callback-fn)
                     (funcall callback-fn))))))
           nil t t)))
    (when (and (not finished) (buffer-live-p buffer))
      (with-current-buffer buffer
        (setq-local url-max-redirections 0))
      (setq timer
            (run-at-time
             timeout nil
             (lambda ()
               (unless finished
                 (setq finished t)
                 (when (buffer-live-p buffer)
                   (when-let* ((proc (get-buffer-process buffer)))
                     (delete-process proc))
                   (kill-buffer buffer))
                 (when (functionp on-timeout)
                   (funcall on-timeout)))))))
    buffer))

(defun chirp-core-reset-session ()
  "Clear core per-session caches and advance `chirp--session-generation'."
  (cl-incf chirp--session-generation)
  (chirp-cache-clear chirp-quoted-tweet-cache)
  (chirp-cache-clear chirp-tweet-state-overrides)
  (chirp-cache-clear chirp-deleted-posts)
  (clrhash chirp-pending-tweet-states))

(defun chirp-map-session-views (session fn &optional extra-buffer)
  "Call FN in every live `chirp-view-mode' buffer matching SESSION.
With EXTRA-BUFFER, include it even when its `chirp-view-session' is nil."
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (derived-mode-p 'chirp-view-mode)
                   (or (equal chirp-view-session session)
                       (and extra-buffer (eq buffer extra-buffer)
                            (null chirp-view-session))))
          (funcall fn buffer))))))

(cl-defun chirp-defer-in-view
    (fn &key (window (selected-window)) (buffer (window-buffer window))
        (session (chirp-x-session-key)) check on-inactive)
  "Run FN on the next event loop if WINDOW, BUFFER, and SESSION stay active.
Optional CHECK is an additional zero-arg predicate run in BUFFER.
When the view is no longer active or a minibuffer is open, call ON-INACTIVE."
  (run-at-time
   0 nil
   (lambda ()
     (if (and (window-live-p window)
              (buffer-live-p buffer)
              (eq window (selected-window))
              (eq buffer (window-buffer window))
              (not (active-minibuffer-window))
              (equal session (chirp-x-session-key))
              (or (null check)
                  (with-current-buffer buffer (funcall check))))
         (condition-case err
             (let ((inhibit-quit nil))
               (set-buffer buffer)
               (funcall fn))
           (quit nil)
           (user-error (message "%s" (error-message-string err))))
       (when on-inactive
         (funcall on-inactive))))))

(defvar chirp-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'chirp--dispatch-mouse-action)
    (define-key map (kbd "/") #'chirp-search)
    (define-key map (kbd "g") #'chirp-refresh)
    (define-key map (kbd "TAB") #'chirp-toggle-expand-at-point)
    (define-key map (kbd "<backtab>") #'chirp-cycle-subview)
    (define-key map (kbd "n") #'chirp-next-entry)
    (define-key map (kbd "p") #'chirp-previous-entry)
    (define-key map (kbd "N") #'chirp-load-more)
    (define-key map (kbd "RET") #'chirp-open-at-point)
    (define-key map (kbd "c") #'chirp-compose-post)
    (define-key map (kbd "r") #'chirp-reply-at-point)
    (define-key map (kbd "Q") #'chirp-quote-at-point)
    (define-key map (kbd "R") #'chirp-toggle-retweet-at-point)
    (define-key map (kbd "l") #'chirp-toggle-like-at-point)
    (define-key map (kbd "B") #'chirp-toggle-bookmark-at-point)
    (define-key map (kbd "t") #'chirp-translate-at-point)
    (define-key map (kbd "a") #'chirp-open-author-at-point)
    (define-key map (kbd "f") #'chirp-toggle-follow-user-at-point)
    (define-key map (kbd "y") #'chirp-copy-url-at-point)
    (define-key map (kbd "i") #'chirp-notifications)
    (define-key map (kbd "m") #'chirp-open-primary-media)
    (define-key map (kbd "D") #'chirp-media-download-at-point)
    (define-key map (kbd "x") #'chirp-dispatch)
    (define-key map (kbd "?") #'chirp-dispatch)
    (define-key map (kbd "o") #'chirp-browse-at-point)
    (define-key map (kbd "q") #'chirp-quit-current-buffer)
    map)
  "Keymap for `chirp-view-mode'.")

(defun chirp--update-current-entry-overlay ()
  "Highlight the header line of the Chirp entry at point."
  (if-let* ((chirp-highlight-current-entry)
            ((chirp-entry-at-point))
            (start (chirp--current-entry-start))
            (bounds (save-excursion
                      (goto-char start)
                      (cons (line-beginning-position)
                            (min (point-max) (1+ (line-end-position)))))))
      (if (overlayp chirp--current-entry-overlay)
          (unless (and (eq (overlay-buffer chirp--current-entry-overlay) (current-buffer))
                       (= (overlay-start chirp--current-entry-overlay) (car bounds))
                       (= (overlay-end chirp--current-entry-overlay) (cdr bounds)))
            (move-overlay chirp--current-entry-overlay (car bounds) (cdr bounds)))
        (setq chirp--current-entry-overlay
              (make-overlay (car bounds) (cdr bounds)))
        (overlay-put chirp--current-entry-overlay 'face 'chirp-current-entry)
        (overlay-put chirp--current-entry-overlay 'evaporate t)
        (overlay-put chirp--current-entry-overlay 'priority -50))
    (when (overlayp chirp--current-entry-overlay)
      (delete-overlay chirp--current-entry-overlay))))

(define-derived-mode chirp-view-mode special-mode "Chirp"
  "Major mode for Chirp buffers."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  ;; Positive line spacing opens visible seams between thumbnail slices.
  (setq-local line-spacing 0)
  (setq-local mode-line-process
              '((:eval (chirp--mode-line-status-string))))
  (add-hook 'post-command-hook #'chirp--update-current-entry-overlay nil t)
  (add-hook 'window-scroll-functions #'chirp--observe-scroll nil t)
  (visual-line-mode 1))

(defun chirp--mode-line-status-string ()
  "Return the mode-line string for the current Chirp status."
  (when (and chirp--status-text
             (not (string-empty-p chirp--status-text)))
    (let* ((elapsed (if chirp--status-start-time
                        (max 0.0 (- (float-time) chirp--status-start-time))
                      0.0))
           (text (if (eq chirp--status-kind 'loading)
                     (format " · %s %.1fs" chirp--status-text elapsed)
                   (concat " · " chirp--status-text))))
      (propertize text 'face (if (eq chirp--status-kind 'error)
                                 'error
                               'mode-line-emphasis)))))

(defun chirp--ensure-status-timer (buffer)
  "Ensure BUFFER has a status refresh timer."
  (with-current-buffer buffer
    (unless (timerp chirp--status-timer)
      (let (timer)
        (setq timer
              (run-with-timer
               0.0 0.5
               (lambda ()
                 (if (not (buffer-live-p buffer))
                     (cancel-timer timer)
                   (with-current-buffer buffer
                     (if chirp--status-text
                         (when (get-buffer-window buffer t) (force-mode-line-update))
                       (cancel-timer timer)
                       (setq-local chirp--status-timer nil)))))))
        (setq-local chirp--status-timer timer)))))

(defun chirp-set-status (buffer text &optional kind)
  "Set BUFFER's persistent status TEXT and KIND."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq-local chirp--status-text (replace-regexp-in-string "[\r\n]+" " " text))
      (setq-local chirp--status-kind (or kind 'loading))
      (if (eq chirp--status-kind 'loading)
          (progn
            (setq-local chirp--status-start-time (float-time))
            (chirp--ensure-status-timer buffer))
        (when (timerp chirp--status-timer)
          (cancel-timer chirp--status-timer))
        (setq-local chirp--status-timer nil)
        (setq-local chirp--status-start-time nil))
      (force-mode-line-update))))

(defun chirp-clear-status (&optional buffer)
  "Clear persistent status in BUFFER."
  (let ((target (or buffer (current-buffer))))
    (when (buffer-live-p target)
      (with-current-buffer target
        (when (timerp chirp--status-timer)
          (cancel-timer chirp--status-timer))
        (setq-local chirp--status-text nil)
        (setq-local chirp--status-kind nil)
        (setq-local chirp--status-start-time nil)
        (setq-local chirp--status-timer nil)
        (force-mode-line-update)))))

(defun chirp--apply-buffer-name (buffer &optional title)
  "Rename BUFFER to match TITLE and return BUFFER."
  (let* ((stem (if (string-match "\\`\\*\\(.*?\\)\\*\\'" chirp-buffer-name)
                   (match-string 1 chirp-buffer-name)
                 chirp-buffer-name))
         (new-name (if (and (stringp title) (not (string-empty-p title)))
                       (format "*%s: %s*" stem title)
                     chirp-buffer-name)))
    (with-current-buffer buffer
      (unless (string= (buffer-name buffer) new-name)
        (rename-buffer new-name t))))
  buffer)

(defvar chirp--url-origin nil
  "Source (WINDOW . BUFFER) to preserve while opening an external URL.")

(defvar-local chirp--pending-url-origin nil
  "Source (WINDOW . BUFFER) saved until an external URL is displayed.")
(put 'chirp--pending-url-origin 'permanent-local t)

(defun chirp-buffer ()
  "Create and return a fresh Chirp buffer."
  (with-current-buffer (generate-new-buffer chirp-buffer-name)
    (setq chirp--pending-url-origin chirp--url-origin)
    (current-buffer)))

(defvar-local chirp--menu-view nil
  "Menu destination retained by this buffer across redraws.")
(put 'chirp--menu-view 'permanent-local t)

(defun chirp-visit-view (key open)
  "Switch to the current account's view for KEY, loading it with OPEN once.
OPEN receives the new buffer.  Explicit refreshes use the view's own command."
  (let* ((session (chirp-x-session-key))
         (existing (seq-find (lambda (buf)
                               (and (equal key (buffer-local-value 'chirp--menu-view buf))
                                    (equal session (buffer-local-value 'chirp-view-session buf))))
                             (buffer-list)))
         (buffer (or existing (chirp-buffer))))
    (unless existing
      (with-current-buffer buffer
        (chirp-view-mode)
        (setq chirp--menu-view key chirp-view-session session
              chirp--refresh-function (lambda () (funcall open buffer)))))
    (chirp-display-buffer buffer)
    (unless existing (funcall open buffer))))

(defun chirp-open-own-profile-view (buffer open)
  "Resolve the current account and call OPEN with its handle and BUFFER."
  (let* ((title (if (eq (buffer-local-value 'chirp--menu-view buffer) 'me) "Me" "Liked"))
         (retry (lambda () (chirp-open-own-profile-view buffer open)))
         (token (chirp-begin-background-request buffer title)))
    (cl-flet ((fail (reason)
                (when (chirp-request-current-p buffer token)
                  (chirp-show-error buffer title retry reason))))
      (chirp-backend-whoami
       (lambda (user _)
         (when (chirp-request-current-p buffer token)
           (if-let* ((handle (plist-get user :handle))) (funcall open handle buffer)
             (fail "X returned no account handle"))))
       #'fail))))

(defun chirp-display-buffer (buffer &optional loaded)
  "Display BUFFER, preserving the source window of an external link.
When LOADED is non-nil, a menu buffer has already been presented."
  (unless (and loaded (buffer-local-value 'chirp--menu-view buffer))
    (let ((origin (or chirp--url-origin
                      (buffer-local-value 'chirp--pending-url-origin buffer))))
      (cond
       (origin
        (with-current-buffer buffer (setq chirp--pending-url-origin nil))
        (when (window-live-p (car origin))
          (let* ((focus (and (eq (car origin) (selected-window))
                             (eq (cdr origin) (window-buffer))))
                 (split-height-threshold 0)
                 (split-width-threshold 0)
                 (window (with-selected-window (car origin)
                           (display-buffer
                            buffer '((display-buffer-reuse-window display-buffer-pop-up-window
                                      display-buffer-no-window)
                                     (inhibit-same-window . t) (inhibit-switch-frame . t)
                                     (allow-no-window . t))))))
            (if window
                (when focus (select-window window))
              (message "No room for another window. See %s" (buffer-name buffer))))))
       ((not (eq (window-buffer) buffer))
        (switch-to-buffer buffer))))))

(defun chirp--persistent-timeline-buffer-p (&optional buffer)
  "Return non-nil when BUFFER is a main timeline Chirp buffer.

For You and Following stay alive when the user quits the window so they can be
revisited later."
  (when (buffer-live-p (or buffer (current-buffer)))
    (with-current-buffer (or buffer (current-buffer))
      (memq chirp--timeline-kind '(home following)))))

(defun chirp-quit-current-buffer ()
  "Close the current Chirp buffer."
  (interactive)
  (quit-window (not (or chirp--menu-view (chirp--persistent-timeline-buffer-p)))))

(defun chirp-begin-background-request (buffer title)
  "Start an async request for BUFFER titled TITLE without displaying it yet."
  (with-current-buffer buffer
    (let ((session (chirp-x-session-key)))
      (when (and (derived-mode-p 'chirp-view-mode) (not (equal chirp-view-session session)))
        (setq chirp--menu-view nil)
        (chirp-render-into-buffer buffer title chirp--refresh-function #'ignore))
      (when chirp--menu-view (chirp--apply-buffer-name buffer title))
      (setq chirp--auto-page-attempt nil
            chirp-view-session session)))
  (chirp-set-status buffer (format "Loading %s..." title))
  (chirp-begin-request buffer))

(defun chirp-begin-request (buffer)
  "Return a new request token for BUFFER."
  (let ((token (gensym "chirp-request-")))
    (with-current-buffer buffer
      (setq-local chirp--request-token token))
    token))

(defun chirp-request-current-p (buffer token)
  "Return non-nil when TOKEN still matches BUFFER's active request."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (eq chirp--request-token token))))

(defun chirp-buffer-text-scale ()
  "Return the current buffer's active text scale, or zero at normal size."
  (if text-scale-mode text-scale-mode-amount 0))

(defun chirp--reset-view-state ()
  "Reset per-view buffer-local slots before a full render in `chirp-view-mode'."
  (when (timerp chirp--rerender-timer)
    (cancel-timer chirp--rerender-timer))
  (when (timerp chirp--scroll-timer)
    (cancel-timer chirp--scroll-timer))
  (when (overlayp chirp--current-entry-overlay)
    (delete-overlay chirp--current-entry-overlay))
  (setq-local chirp--rerender-timer nil
              chirp--pending-redraw nil
              chirp--scroll-timer nil
              chirp--scroll-windows nil
              chirp--current-entry-overlay nil
              chirp--timeline-kind nil
              chirp--timeline-limit nil
              chirp--timeline-next-cursor nil
              chirp--timeline-load-more-function nil
              chirp--timeline-exhausted-p nil
              chirp--rerender-function nil
              chirp--entry-wrap-navigation t
              chirp--profile-handle nil
              chirp--profile-view-mode nil
              chirp--profile-switch-mode-function nil
              chirp--cycle-subview-function nil
              chirp--toggle-hidden-replies-function nil))

(defun chirp-render-into-buffer (buffer title refresh render-fn)
  "Render BUFFER with TITLE using REFRESH and RENDER-FN."
  (with-current-buffer buffer
    (if (derived-mode-p 'chirp-view-mode)
        (chirp--reset-view-state)
      (chirp-view-mode))
    (run-hooks 'chirp--before-render-hook)
    (setq-local chirp--view-title title)
    (setq-local chirp--refresh-function refresh)
    (setq-local header-line-format nil)
    (chirp--apply-buffer-name buffer title)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (funcall render-fn)
      (goto-char (point-min)))
    (chirp--update-current-entry-overlay)
    (run-hooks 'chirp--after-render-hook)))

(defun chirp-open-paged-list
    (buffer title refresh fetch key insert-row empty &optional prefetch kind cycle-subview)
  "Open BUFFER with TITLE and REFRESH for a cursor-paginated list.
FETCH accepts success and error callbacks and a cursor.  KEY identifies
each item, INSERT-ROW renders it, and EMPTY describes an empty list.
Optional PREFETCH loads media for each new item in BUFFER.
KIND identifies the view.  Optional CYCLE-SUBVIEW cycles subview tabs."
  (let ((token (chirp-begin-background-request buffer title))
        (seen (make-hash-table :test #'equal))
        rows cursor loading)
    (cl-labels
        ((redraw ()
           (let ((inhibit-read-only t))
             (erase-buffer)
             (mapc insert-row rows)
             (when (bobp) (insert empty "\n"))))
         (receive (items envelope)
           (when (chirp-request-current-p buffer token)
             (let* ((new (cl-loop for item in items for id = (funcall key item)
                                  unless (gethash id seen)
                                  collect item and do (puthash id t seen)))
                    (page cursor)
                    (next (chirp-backend-envelope-next-cursor envelope)))
               (setq rows (nconc rows new) loading nil)
               (with-current-buffer buffer
                 (cond
                  ((not page)
                   (chirp-render-into-buffer buffer title refresh #'redraw)
                   (chirp-display-buffer buffer t))
                  ((chirp--entry-position-forward (point-min))
                   (let ((inhibit-read-only t))
                     (save-excursion (goto-char (point-max)) (mapc insert-row new))))
                  (t (redraw) (goto-char (point-min))))
                 (setq cursor (chirp-next-page-cursor cursor next)
                       chirp--timeline-kind kind
                       chirp--entry-wrap-navigation nil
                       chirp--timeline-next-cursor cursor
                       chirp--timeline-exhausted-p (null cursor)
                       chirp--timeline-load-more-function (and cursor #'load-page)
                       chirp--cycle-subview-function cycle-subview
                       chirp--rerender-function (and prefetch #'redraw)))
               (cond ((and page (null cursor)) (chirp-set-status buffer "End of list" 'info))
                     ((and page (null new))
                      (chirp-set-status buffer "No new entries on this page · N continues" 'info))
                     (t (chirp-clear-status buffer)))
               (when prefetch (dolist (item new) (funcall prefetch item buffer))))))
         (fail (reason)
           (when (chirp-request-current-p buffer token)
             (setq loading nil)
             (if cursor (chirp-set-status buffer (concat reason " · N retry") 'error)
               (chirp-show-error buffer title refresh reason))))
         (load-page (&optional _anchor)
           (unless loading
             (setq loading t)
             (when cursor (chirp-set-status buffer "Loading more…"))
             (funcall fetch #'receive #'fail cursor))))
      (load-page))))

(defun chirp--run-pending-redraw (buffer &optional idle-wait)
  "Apply queued redraw work to BUFFER once idle.
When IDLE-WAIT is non-nil and the user is no longer idle, defer to an
idle timer of IDLE-WAIT seconds instead of redrawing during active input."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((pending chirp--pending-redraw)
            (idle (and idle-wait (current-idle-time))))
        (if (and pending idle-wait
                 (or (null idle) (< (float-time idle) (min idle-wait 0.05))))
            (setq chirp--rerender-timer
                  (run-with-idle-timer idle-wait nil
                                       #'chirp--run-pending-redraw buffer))
          (setq chirp--rerender-timer nil chirp--pending-redraw nil)
          (when pending
            (unless (and (listp pending)
                         (chirp-render-refresh-entries pending))
              (when chirp--rerender-function
                (let* ((states (mapcar #'chirp-capture-window-state
                                       (get-buffer-window-list buffer nil t)))
                       (anchor (unless states (chirp-capture-point-anchor))))
                  (funcall chirp--rerender-function)
                  (if anchor
                      (chirp-restore-point-anchor anchor)
                    (mapc #'chirp-restore-window-state states)))))))))))

(defun chirp-request-rerender (&optional buffer delay change)
  "Schedule a cached redraw of BUFFER after DELAY seconds.
DELAY defaults to `chirp-rerender-idle-delay'.  Zero queues an immediate redraw.
With CHANGE, redraw only entries showing that post ID or waiting for that file."
  (let ((target (or buffer (current-buffer)))
        (wait (or delay chirp-rerender-idle-delay)))
    (when (buffer-live-p target)
      (with-current-buffer target
        (if (null change)
            (setq chirp--pending-redraw t)
          (unless (eq chirp--pending-redraw t)
            (cl-pushnew change chirp--pending-redraw :test #'equal)))
        (if (zerop wait)
            (progn
              (when (timerp chirp--rerender-timer)
                (cancel-timer chirp--rerender-timer))
              (setq chirp--rerender-timer
                    (run-at-time 0 nil #'chirp--run-pending-redraw target)))
          ;; When Emacs is already near or past WAIT seconds idle, an idle timer
          ;; fires almost immediately with no batching.  Wait a brief window and
          ;; re-check idle state before redrawing so active input is not hit.
          (unless (timerp chirp--rerender-timer)
            (let* ((idle (current-idle-time))
                   (idle-secs (and idle (float-time idle)))
                   (batch (min wait 0.1)))
              (setq chirp--rerender-timer
                    (if (and idle-secs (> idle-secs (max 0.0 (- wait batch))))
                        (run-at-time batch nil
                                     #'chirp--run-pending-redraw target wait)
                      (run-with-idle-timer wait nil
                                           #'chirp--run-pending-redraw target))))))))))

(defun chirp--text-property-at-point (property)
  "Return PROPERTY at point or before it within the line or at buffer end."
  (or (get-text-property (point) property)
      (and (not (bobp)) (or (eobp) (not (bolp)))
           (get-text-property (1- (point)) property))))

(defun chirp-author-handle-at-point ()
  "Return the author handle stored at point, or nil."
  (chirp--text-property-at-point 'chirp-author-handle))

(defun chirp-reply-parent-id-at-point ()
  "Return the inline reply parent id stored at point, or nil."
  (chirp--text-property-at-point 'chirp-reply-parent-id))

(defun chirp-open-reply-parent-at-point ()
  "Jump to the visible parent tweet referenced at point."
  (interactive)
  (if-let* ((parent-id (chirp-reply-parent-id-at-point)))
      (or (chirp-goto-entry-id parent-id)
          (let ((entry (chirp-entry-at-point)))
            (when (eq (plist-get entry :kind) 'tweet)
              (chirp-thread-open entry parent-id)
              t))
          (user-error "No parent tweet available at point"))
    (user-error "No reply parent available at point")))

(defun chirp-show-error (buffer title refresh message)
  "Display MESSAGE in BUFFER for TITLE using REFRESH for the view."
  (if (with-current-buffer buffer
        (and (equal title chirp--view-title)
             (chirp--entry-position-forward (point-min))))
      (progn
        (with-current-buffer buffer (setq-local chirp--refresh-function refresh))
        (chirp-set-status buffer (format "%s · g retry" message) 'error))
    (chirp-set-status buffer "Load failed" 'error)
    (chirp-render-into-buffer
     buffer title refresh
     (lambda ()
       (insert "Unable to load data.\n\n" message "\n\ng retry · x actions\n")))
    (chirp-display-buffer buffer t)))

(defun chirp-refresh ()
  "Refresh the current Chirp buffer."
  (interactive)
  (if chirp--refresh-function
      (funcall chirp--refresh-function)
    (user-error "No refresh function for this buffer")))

(defun chirp--entry-position-forward (start)
  "Return the next entry start at or after START."
  (or (and (< start (point-max))
           (eq (get-text-property start 'chirp-entry-start) t)
           start)
      (text-property-any start (point-max) 'chirp-entry-start t)))

(defun chirp--entry-position-backward (start)
  "Return the previous entry start before START."
  (when (> start (point-min))
    (if (get-text-property (1- start) 'chirp-entry-start)
        (1- start)
      (when-let* ((end (previous-single-property-change start 'chirp-entry-start)))
        (1- end)))))

(defun chirp--current-entry-start ()
  "Return the top-level entry start containing point, or nil."
  (let ((search-end (min (point-max) (1+ (point)))))
    (when (> search-end (point-min))
      (chirp--entry-position-backward search-end))))

(defun chirp-collection-state-key (kind &optional profile-mode)
  "Return the membership flag for timeline KIND or PROFILE-MODE."
  (cond ((or (eq (car-safe kind) 'likes) (eq profile-mode 'likes)) :liked-p)
        ((eq kind 'bookmarks) :bookmarked-p)))

(defun chirp--neighbor-after-removal (start key)
  "Return the nearest retained post ID after START, or before it, for KEY."
  (cl-loop for forward in '(t nil)
           thereis (cl-loop with pos = start
                            while (setq pos (if forward (chirp--entry-position-forward (1+ pos))
                                              (chirp--entry-position-backward pos)))
                            for post = (get-text-property pos 'chirp-entry-item)
                            when (and (eq (plist-get post :kind) 'tweet)
                                      (not (chirp--post-removed-p post key chirp-view-session)))
                            return (plist-get post :id))))

(defun chirp-capture-point-anchor ()
  "Return a stable anchor describing the current point location."
  (if (get-text-property (point) 'chirp-replies-heading)
      'chirp-replies-heading
    (if-let* ((entry-start (chirp--current-entry-start))
              (entry (get-text-property entry-start 'chirp-entry-item)))
        (let ((key (chirp-collection-state-key chirp--timeline-kind chirp--profile-view-mode)))
          (if (and key (chirp--post-removed-p entry key chirp-view-session))
              (chirp--neighbor-after-removal entry-start key)
            (list :entry-id (plist-get entry :id) :offset (- (point) entry-start))))
      (list :position (point)))))

(defun chirp-point-position-from-anchor (anchor)
  "Return a buffer position for ANCHOR, or nil when it cannot be restored."
  (cond
   ((null anchor) nil)
   ((eq anchor 'chirp-replies-heading)
    (text-property-any (point-min) (point-max) 'chirp-replies-heading t))
   ((and (listp anchor)
         (plist-member anchor :position))
    (max (point-min)
         (min (point-max)
              (plist-get anchor :position))))
   ((listp anchor)
    (when-let* ((entry-id (plist-get anchor :entry-id))
                (entry-pos (chirp-entry-position-by-id entry-id)))
      (let* ((offset (max 0 (or (plist-get anchor :offset) 0)))
             (next-start (chirp--entry-position-forward (min (point-max) (1+ entry-pos))))
             (entry-end (or next-start (point-max))))
        (max entry-pos
             (min (+ entry-pos offset)
                  (max entry-pos (1- entry-end)))))))
   ((stringp anchor)
    (chirp-entry-position-by-id anchor))
   (t nil)))

(defun chirp-restore-point-anchor (anchor)
  "Restore point from ANCHOR, returning non-nil on success."
  (when-let* ((pos (chirp-point-position-from-anchor anchor)))
    (goto-char pos)
    (chirp--update-current-entry-overlay)
    t))

(defun chirp-buffer-window (&optional buffer)
  "Return the interactive window showing BUFFER, or nil."
  (let ((target (or buffer (current-buffer))))
    (or (and (eq (window-buffer (selected-window)) target)
             (selected-window))
        (get-buffer-window target t))))

(defun chirp-capture-window-state (&optional buffer-or-window)
  "Capture the state of BUFFER-OR-WINDOW, defaulting to the current buffer."
  (when-let* ((window (if (windowp buffer-or-window) buffer-or-window
                        (chirp-buffer-window buffer-or-window))))
    (with-current-buffer (window-buffer window)
      (list :window window
            :point-anchor (save-excursion
                            (goto-char (window-point window))
                            (chirp-capture-point-anchor))
            :start-anchor (save-excursion
                            (goto-char (window-start window))
                            (chirp-capture-point-anchor))
            :hscroll (window-hscroll window)
            :vscroll (window-vscroll window t)))))

(defun chirp-restore-window-state (state)
  "Restore window STATE captured by `chirp-capture-window-state'."
  (when-let* ((window (plist-get state :window))
              ((window-live-p window)))
    (with-current-buffer (window-buffer window)
      (when-let* ((start (chirp-point-position-from-anchor
                          (plist-get state :start-anchor))))
        (set-window-start window start t))
      (set-window-hscroll window (or (plist-get state :hscroll) 0))
      (set-window-vscroll window (or (plist-get state :vscroll) 0) t)
      (when-let* ((pos (chirp-point-position-from-anchor
                        (plist-get state :point-anchor))))
        (set-window-point window pos)))))

(defun chirp-load-more (&optional anchor-id)
  "Load the next page in this view and preserve point at ANCHOR-ID."
  (interactive)
  (cond
   (chirp--timeline-load-more-function
    (if (equal chirp-view-session (chirp-x-session-key))
        (progn
          (when (eq anchor-id :scroll)
            (setq chirp--auto-page-attempt (cons chirp--timeline-next-cursor (point-max))))
          (funcall chirp--timeline-load-more-function
                   (or anchor-id (chirp-capture-point-anchor))))
      (unless (eq anchor-id :scroll)
        (user-error "Account changed; refresh this view first"))))
   (chirp--timeline-exhausted-p (message "No older posts."))
   (t (user-error "Current view does not support loading more posts"))))

(defun chirp--observe-scroll (window _start)
  "Check WINDOW for older entries after redisplay computes its visible end."
  (when (and chirp-auto-load-distance chirp--timeline-load-more-function
             chirp--timeline-next-cursor
             (not (equal chirp--timeline-next-cursor (car chirp--auto-page-attempt))))
    (let ((cursor chirp--timeline-next-cursor))
      (if (and (timerp chirp--scroll-timer)
               (equal cursor (car chirp--scroll-windows)))
          (cl-pushnew window (cdr chirp--scroll-windows) :test #'eq)
        (when (timerp chirp--scroll-timer)
          (cancel-timer chirp--scroll-timer))
        (setq chirp--scroll-windows (list cursor window)
              chirp--scroll-timer
              (run-at-time 0 nil #'chirp--load-visible-page nil (current-buffer)
                           cursor))))))

(defun chirp--load-visible-page (window buffer cursor)
  "Load CURSOR if WINDOW or any coalesced scrolled window in BUFFER is near end."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((windows (if window
                         (list window)
                       (and (equal cursor (car chirp--scroll-windows))
                            (cdr chirp--scroll-windows)))))
        (unless window
          (setq chirp--scroll-timer nil
                chirp--scroll-windows nil))
        (when (and chirp-auto-load-distance chirp--timeline-load-more-function
                   (equal cursor chirp--timeline-next-cursor)
                   (not chirp--timeline-exhausted-p)
                   (not (memq chirp--status-kind '(loading error)))
                   (not (equal cursor (car chirp--auto-page-attempt)))
                   (not (eq (point-max) (cdr chirp--auto-page-attempt)))
                   (cl-some
                    (lambda (candidate)
                      (and (window-live-p candidate)
                           (eq (window-buffer candidate) buffer)
                           (when-let* ((end (window-end candidate t)))
                             (<= (- (point-max) end) chirp-auto-load-distance))))
                    windows))
          (chirp-load-more :scroll))))))

(defun chirp-page-anchor (buffer anchor)
  "Resolve ANCHOR for a page about to be rendered in BUFFER.
Automatic scrolling follows the reader's current position during the request."
  (if (eq anchor :scroll)
      (with-current-buffer buffer (chirp-capture-point-anchor))
    anchor))

(defun chirp--goto-entry (pos)
  "Move to the entry at POS, landing on a notification's reply context."
  (goto-char pos)
  (when (and (eq (car-safe chirp--timeline-kind) 'notifications)
             (eq (plist-get (get-text-property pos 'chirp-entry-item) :kind) 'tweet)
             (get-text-property pos 'chirp-author-handle))
    (forward-line 1))
  (point))

(defun chirp-next-entry ()
  "Move to the next entry."
  (interactive)
  (let* ((current-start (chirp--current-entry-start))
         (pos (if current-start
                  (chirp--entry-position-forward
                   (min (point-max) (1+ current-start)))
                (chirp--entry-position-forward (point-min)))))
    (cond
     (pos (chirp--goto-entry pos))
     ((and chirp--timeline-load-more-function
           (chirp-entry-at-point))
      (chirp-load-more (chirp-entry-id-at-point)))
     ((not chirp--entry-wrap-navigation)
      (user-error "Already at last entry"))
     ((setq pos (chirp--entry-position-forward (point-min)))
      (chirp--goto-entry pos))
     (t
      (user-error "No entries in this buffer")))))

(defun chirp-previous-entry ()
  "Move to the previous entry."
  (interactive)
  (let* ((current-start (chirp--current-entry-start))
         (pos (and current-start
                   (chirp--entry-position-backward current-start))))
    (when (and (not pos)
               (not chirp--entry-wrap-navigation))
      (user-error "Already at first entry"))
    (unless pos
      (setq pos (chirp--entry-position-backward (point-max))))
    (if pos
        (chirp--goto-entry pos)
      (user-error "No entries in this buffer"))))

(defun chirp-entry-at-point ()
  "Return the Chirp entry stored at point, or nil."
  (or (chirp--text-property-at-point 'chirp-subentry-item)
      (chirp--text-property-at-point 'chirp-entry-item)))

(defun chirp-entry-id-at-point ()
  "Return the current Chirp entry id, or nil."
  (plist-get (chirp-entry-at-point) :id))

(defun chirp-entry-position-by-id (id)
  "Return the start position of the entry whose id equals ID."
  (when id
    (let ((pos (chirp--entry-position-forward (point-min)))
          found)
      (while (and pos (not found))
        (when (equal (plist-get (get-text-property pos 'chirp-entry-item) :id) id)
          (setq found pos))
        (unless found
          (setq pos (chirp--entry-position-forward (min (point-max) (1+ pos))))))
      found)))

(defun chirp-goto-entry-id (id)
  "Move point to the entry whose id equals ID."
  (when-let* ((pos (chirp-entry-position-by-id id)))
    (chirp--goto-entry pos)
    t))

(defun chirp-entry-url-at-point ()
  "Return the hidden URL stored on the current Chirp entry, or nil."
  (or (chirp--text-property-at-point 'chirp-link-url)
      (plist-get (chirp--text-property-at-point 'chirp-subentry-item) :url)
      (chirp--text-property-at-point 'chirp-entry-url)))

(defun chirp--tweet-expanded-p (tweet)
  "Return non-nil when TWEET is expanded in the current buffer."
  (and (hash-table-p chirp--expanded-tweet-ids)
       (gethash (plist-get tweet :id) chirp--expanded-tweet-ids)))

(defun chirp--expand-tweet (tweet-id &optional tweet)
  "Expand TWEET-ID inline and rerender the current view.
When TWEET is supplied, prefetch its article body media."
  (unless (hash-table-p chirp--expanded-tweet-ids)
    (setq-local chirp--expanded-tweet-ids (make-hash-table :test #'equal)))
  (chirp-media-prefetch-article-body (or tweet (chirp-entry-at-point)) (current-buffer))
  (puthash tweet-id t chirp--expanded-tweet-ids)
  (chirp-render-refresh-entries (list tweet-id)))

(defun chirp--collapse-tweet (tweet-id)
  "Collapse TWEET-ID inline and rerender the current view."
  (when (hash-table-p chirp--expanded-tweet-ids)
    (remhash tweet-id chirp--expanded-tweet-ids)
    (chirp-render-refresh-entries (list tweet-id))))

(defun chirp--entry-expand-ids ()
  "Return distinct `chirp-expand-tweet-id' values inside the entry at point."
  (when-let* ((start (chirp--current-entry-start)))
    (let ((end (or (chirp--entry-position-forward (min (point-max) (1+ start)))
                   (point-max)))
          (pos start)
          ids)
      (while (< pos end)
        (when-let* ((id (get-text-property pos 'chirp-expand-tweet-id)))
          (unless (member id ids)
            (push id ids)))
        (setq pos (or (next-single-property-change pos 'chirp-expand-tweet-id nil end)
                      end)))
      (nreverse ids))))

(defun chirp--expand-target-at-point ()
  "Return `(ID . TWEET)' to toggle inline expansion at point, or nil."
  (let* ((entry (chirp-entry-at-point))
         (entry-id (plist-get entry :id))
         (quoted (and (not (chirp--text-property-at-point 'chirp-subentry-item))
                      (plist-get entry :quoted-tweet)))
         (quoted-id (plist-get quoted :id))
         (direct-id (chirp--text-property-at-point 'chirp-expand-tweet-id))
         (foldable-ids (chirp--entry-expand-ids)))
    (cond
     (direct-id
      (cons direct-id (if (equal direct-id quoted-id) quoted entry)))
     ((and entry-id (or (chirp--tweet-expanded-p entry)
                        (member entry-id foldable-ids)))
      (cons entry-id entry))
     ((and quoted-id (or (chirp--tweet-expanded-p quoted)
                         (member quoted-id foldable-ids)))
      (cons quoted-id quoted)))))

(defun chirp-toggle-expand-at-point ()
  "Toggle inline expansion of the post, quote, article, or replies at point.

When nothing at point is expandable in a Profile, Notifications, or Search
view, cycle that view's subview tab instead."
  (interactive)
  (cond
   ((and (chirp--text-property-at-point 'chirp-replies-heading)
         (functionp chirp--toggle-hidden-replies-function))
    (funcall chirp--toggle-hidden-replies-function))
   ((when-let* ((target (chirp--expand-target-at-point)))
      (let ((id (car target))
            (tweet (cdr target)))
        (if (and (hash-table-p chirp--expanded-tweet-ids)
                 (gethash id chirp--expanded-tweet-ids))
            (chirp--collapse-tweet id)
          (chirp--expand-tweet id tweet))
        t)))
   ((chirp-subview-tab-p)
    (chirp-cycle-subview))
   (t
    (message "Nothing to expand at point"))))

(defun chirp-open-at-point ()
  "Open the entry at point."
  (interactive)
  (let* ((entry (chirp-entry-at-point))
         (tag (chirp--text-property-at-point 'chirp-hashtag))
         (url (chirp--text-property-at-point 'chirp-link-url))
         (expand-tweet-id
          (chirp--text-property-at-point 'chirp-expand-tweet-id))
         (profile-view-mode
          (chirp--text-property-at-point 'chirp-profile-view-mode))
         (profile-action
          (chirp--text-property-at-point 'chirp-profile-action))
         (author-handle (chirp-author-handle-at-point))
         (profile-list-kind
          (chirp--text-property-at-point 'chirp-profile-list-kind))
         (profile-list-handle
          (chirp--text-property-at-point 'chirp-profile-list-handle)))
    (cond
     ((chirp--text-property-at-point 'chirp-mention)
      (chirp-profile-open (chirp--text-property-at-point 'chirp-mention)))
     (tag (chirp-search tag))
     (url (browse-url url))
     (expand-tweet-id
      (chirp--expand-tweet expand-tweet-id))
     ((and profile-view-mode
           (functionp chirp--profile-switch-mode-function))
      (funcall chirp--profile-switch-mode-function profile-view-mode))
     ((and (chirp--text-property-at-point 'chirp-replies-heading)
           (functionp chirp--toggle-hidden-replies-function))
      (funcall chirp--toggle-hidden-replies-function))
     (profile-action
      (pcase profile-action
        ('toggle-follow (chirp-toggle-follow-user-at-point))
        (_ (user-error "Unknown profile action at point"))))
     (author-handle
      (let ((clean-author (string-remove-prefix "@" author-handle))
            (clean-profile (and chirp--profile-handle
                                (string-remove-prefix "@" chirp--profile-handle))))
        (if (and (eq (plist-get entry :kind) 'tweet)
                 clean-profile
                 (equal clean-author clean-profile))
            (chirp-thread-open entry (plist-get entry :id))
          (chirp-profile-open author-handle))))
     ((and profile-list-kind profile-list-handle)
      (pcase profile-list-kind
        ('followers (chirp-profile-followers profile-list-handle))
        ('following (chirp-profile-following-users profile-list-handle))
        (_ (user-error "Unknown profile list at point"))))
     ((chirp-reply-parent-id-at-point)
      (chirp-open-reply-parent-at-point))
     ((chirp-media-at-point)
      (chirp-media-open-at-point))
     ((eq (plist-get entry :kind) 'tweet)
      (chirp-thread-open entry (plist-get entry :id)))
     ((eq (plist-get entry :kind) 'activity)
      (if-let* ((id (plist-get entry :tweet-id)))
          (chirp-thread-open id)
        (message "This notification has no linked post")))
     ((eq (plist-get entry :kind) 'user)
      (chirp-profile-open (plist-get entry :handle)))
     (t
      (user-error "No entry at point")))))

(defun chirp-media-target-at-point ()
  "Return the media list at point, or the enclosing entry's media list."
  (if-let* ((media (chirp-media-at-point)))
      (list media)
    (let ((entry (chirp-entry-at-point)))
      (or (plist-get entry :media)
          (chirp-tweet-article-images entry)))))

(defun chirp-open-primary-media ()
  "Open the media at point or the first media of the current entry."
  (interactive)
  (if (chirp-media-at-point)
      (chirp-media-open-at-point)
    (let* ((entry (chirp-entry-at-point))
           (media-list (or (plist-get entry :media)
                           (chirp-tweet-article-images entry))))
      (if media-list
          (chirp-media-open media-list
                            0
                            (or chirp--view-title "Chirp Media"))
        (user-error "No media available at point")))))

(defun chirp-open-author-at-point ()
  "Open the author profile for the current entry."
  (interactive)
  (let* ((entry (chirp-entry-at-point))
         (handle (or (plist-get entry :author-handle)
                     (plist-get entry :handle)
                     (chirp-author-handle-at-point))))
    (if handle
        (chirp-profile-open handle)
      (user-error "No profile available at point"))))

(defun chirp-browse-url-at-point ()
  "Return the external URL associated with the item at point, or nil."
  (let ((media (chirp-media-at-point))
        (entry (chirp-entry-at-point)))
    (or (and media (chirp-media-playback-url media))
        (chirp--text-property-at-point 'chirp-author-profile-url)
        (chirp-entry-url-at-point)
        (plist-get entry :url)
        (plist-get entry :profile-url))))

(defun chirp-browse-at-point ()
  "Open the current entry in a browser."
  (interactive)
  (if-let* ((url (chirp-browse-url-at-point)))
      (chirp-browse-externally url)
    (user-error "No URL available at point")))

(defun chirp-browse-externally (url)
  "Open URL with the user's browser configuration, skipping Chirp's handler."
  (let ((browse-url-handlers (cl-remove #'chirp-open-url browse-url-handlers :key #'cdr)))
    (browse-url url)))

(defun chirp-object-p (value)
  "Return non-nil when VALUE is an alist-style JSON object."
  (and (listp value)
       (or (null value)
           (let ((head (car value)))
             (and (consp head)
                  (or (stringp (car head))
                      (symbolp (car head))))))))

(defun chirp-get (object &rest keys)
  "Return the first matching value in OBJECT for KEYS."
  (when (chirp-object-p object)
    (cl-loop for key in keys
             for cell = (assoc-string key object t)
             when cell
             return (cdr cell))))

(defun chirp-get-in (object path)
  "Return the value at PATH inside OBJECT."
  (let ((value object))
    (catch 'missing
      (dolist (key path value)
        (setq value
              (cond
               ((chirp-object-p value)
                (let ((cell (assoc-string key value t)))
                  (if cell
                      (cdr cell)
                    (throw 'missing nil))))
               (t
                (throw 'missing nil))))))))

(defun chirp-coalesce (&rest values)
  "Return the first non-nil element in VALUES."
  (cl-loop for value in values
           when value
           return value))

(defun chirp-boolean-value (value)
  "Normalize VALUE into a Lisp boolean."
  (cond
   ((null value) nil)
   ((eq value t) t)
   ((numberp value) (not (zerop value)))
   ((stringp value)
    (not (null (member (downcase value) '("1" "true" "yes" "on")))))
   ((symbolp value)
    (not (eq value :json-false)))
   (t t)))

(defun chirp-first-nonblank (&rest values)
  "Return the first non-blank string in VALUES."
  (cl-loop for value in values
           when (and (stringp value)
                     (not (string-blank-p value)))
           return value))

(defun chirp-language-matches-p (source language)
  "Return non-nil if SOURCE matches LANGUAGE or one of its variants."
  (when (and (chirp-first-nonblank source) (chirp-first-nonblank language))
    (let ((tag (subst-char-in-string ?_ ?- (downcase (string-trim language))))
          (source (subst-char-in-string ?_ ?- (downcase (string-trim source)))))
      (or (equal tag source) (string-prefix-p (concat tag "-") source)))))

(defun chirp-auto-translate-language-p (source target)
  "Return non-nil when SOURCE is eligible for automatic translation to TARGET."
  (and chirp-auto-translate-except (chirp-first-nonblank source)
       (chirp-first-nonblank target)
       (not (seq-some (apply-partially #'chirp-language-matches-p source)
                      (append (list target "und" "zxx" "mul") chirp-auto-translate-except)))))

(defun chirp-decode-html-entities (text)
  "Decode common HTML entities in TEXT."
  (replace-regexp-in-string
   "&\\(amp\\|lt\\|gt\\|quot\\|nbsp\\|#[0-9]+\\|#[xX][[:xdigit:]]+\\);"
   (lambda (entity)
     (pcase entity
       ("&amp;" "&") ("&lt;" "<") ("&gt;" ">") ("&quot;" "\"") ("&nbsp;" " ")
       (_ (let* ((hex (memq (aref entity 2) '(?x ?X)))
                 (code (string-to-number (substring entity (if hex 3 2) -1)
                                         (if hex 16 10))))
            (if (and (<= 1 code #x10ffff) (not (<= #xd800 code #xdfff)))
                (string code)
              entity)))))
   text t t))

(defun chirp--message-error (text)
  "Display error TEXT safely in the echo area without format expansion."
  (message "%s" text))

(defun chirp-redact-http-error (message &optional request)
  "Redact credentials from an HTTP error MESSAGE.
REQUEST describes the operation in generic error messages."
  (if (not (stringp message))
      (concat (or request "X request") " failed")
    (let ((case-fold-search t))
      (if (string-match-p "Multibyte text in HTTP request:" message)
          (concat (or request "X request") " encoding error")
        (let ((redacted (replace-regexp-in-string
                         "^\\(Authorization\\|Cookie\\|X-Csrf-Token\\):[^\r\n]*"
                         "\\1: <redacted>"
                         message)))
          (setq redacted (replace-regexp-in-string
                          "\\b\\(auth_token\\|ct0\\)=[^[:space:];,\"']+"
                          "\\1=<redacted>"
                          redacted))
          (replace-regexp-in-string
           "\\bBearer[[:space:]]+[[:graph:]]+"
           "Bearer <redacted>"
           redacted))))))

(defun chirp-clean-text (value)
  "Normalize VALUE into a human-readable string."
  (cond
   ((stringp value)
    (string-trim
     (chirp-decode-html-entities
      (replace-regexp-in-string "\r" "" value))))
   ((null value) "")
   (t
    (string-trim (format "%s" value)))))

(defconst chirp--short-url-regexp "https?://t\\.co/[[:alnum:]]+"
  "Regexp that matches short X/Twitter URLs in tweet text.")

(defconst chirp--markdown-image-regexp "!\\[\\([^]\n]*\\)\\](\\([^)\n]+\\))"
  "Regexp that matches one Markdown image.")

(defun chirp-normalize-url-item (value)
  "Normalize one URL VALUE into an expanded string, or nil."
  (cond
   ((stringp value)
    (let ((text (string-trim value)))
      (unless (string-empty-p text)
        text)))
   ((chirp-object-p value)
    (chirp-first-nonblank
     (chirp-get value
                "expanded_url"
                "expandedUrl"
                "expanded"
                "url"
                "shortUrl")))
   (t nil)))

(defun chirp-tweet-candidate-urls (tweet)
  "Return likely canonical URLs for TWEET."
  (let ((id (plist-get tweet :id))
        (handle (plist-get tweet :author-handle))
        urls)
    (when-let* ((url (plist-get tweet :url)))
      (push url urls))
    (when id
      (push (format "https://x.com/i/status/%s" id) urls)
      (when handle
        (push (format "https://x.com/%s/status/%s" handle id) urls)))
    (delete-dups (delq nil urls))))

(defun chirp--tweet-permalink-p (url tweet)
  "Return non-nil when URL is a permalink for TWEET."
  (let ((id (plist-get tweet :id)))
    (or (member url (chirp-tweet-candidate-urls tweet))
        (and id
             (stringp url)
             (string-match
              "\\`https?://\\(?:www\\.\\)?\\(?:x\\.com\\|twitter\\.com\\)/\\(?:[^/?#]+/\\)*status/\\([0-9]+\\)"
              url)
             (equal (format "%s" id) (match-string 1 url))))))

(defun chirp--media-url-p (url media)
  "Return non-nil when URL represents one of the MEDIA items."
  (and (stringp url)
       (or (string-match-p
            "\\`https?://\\(?:pic\\.\\(?:x\\.com\\|twitter\\.com\\)\\|\\(?:pbs\\|video\\)\\.twimg\\.com\\)/"
            url)
           (and media
                (cl-loop
                 for item in media
                 thereis
                 (or (member url (list (plist-get item :url)
                                       (plist-get item :preview-url)))
                     (cl-loop for variant in (plist-get item :variants)
                              thereis (equal url
                                             (plist-get variant :url)))))))))

(defun chirp--filter-display-urls (urls context)
  "Return genuine external URLS described by CONTEXT.
CONTEXT is a plist containing the current tweet, quoted tweet, and media."
  (let* ((tweet (plist-get context :tweet))
         (quoted-tweet (plist-get context :quoted-tweet))
         (media (plist-get context :media))
         (tweets (delq nil (list quoted-tweet tweet))))
    (cl-remove-if
     (lambda (url)
       (or (chirp--media-url-p url media)
           (cl-some (lambda (candidate)
                      (chirp--tweet-permalink-p url candidate))
                    tweets)))
     urls)))

(defun chirp--flat-link-replacements (text loose replacements media)
  "Pair short URLs in TEXT with ordered LOOSE URLs from older payloads.
REPLACEMENTS contains known URL labels.  MEDIA indicates an attached file
whose short URL was omitted from the payload."
  (let ((pos 0) missing)
    (while (string-match chirp--short-url-regexp text pos)
      (setq pos (match-end 0))
      (let ((short (match-string 0 text)))
        (unless (assoc short replacements)
          (push short missing))))
    (when (and media (= (length missing) (1+ (length loose)))
               (string-suffix-p (car missing) text))
      (push (cons (pop missing) "") replacements))
    (when (= (length missing) (length loose))
      (cl-mapc (lambda (short url)
                 (push (cons short (cdr (assoc url replacements))) replacements))
               (nreverse missing) loose))
    replacements))

(defun chirp--tweet-link-text (text entities urls media-entities)
  "Expand links in TEXT using ENTITIES, visible URLS and MEDIA-ENTITIES."
  (let ((case-fold-search nil) replacements loose used media-shorts)
    (dolist (entity entities)
      (when-let* ((url (chirp-normalize-url-item entity)))
        (let* ((short (chirp-get entity "url" "shortUrl"))
               (display (chirp-first-nonblank (chirp-get entity "display_url" "displayUrl")))
               (label (if (member url urls)
                          (propertize (or display url) 'chirp-link-url url)
                        "")))
          (push (cons url label) replacements)
          (if short
              (push (cons short label) replacements)
            (cl-pushnew url loose :test #'equal)))))
    (dolist (item media-entities)
      (when-let* ((short (chirp-get item "url"))
                  ((string-match-p chirp--short-url-regexp short)))
        (push (cons short "") media-shorts)))
    (setq replacements (append media-shorts (nreverse replacements))
          loose (cl-remove-if (lambda (url) (string-search url text)) (nreverse loose)))
    (when (or loose (and media-entities (not media-shorts)))
      (setq replacements (chirp--flat-link-replacements
                          text loose replacements (and media-entities (not media-shorts)))))
    (let* ((pattern (if replacements
                        (concat chirp--short-url-regexp "\\|"
                                (regexp-opt (mapcar #'car replacements)))
                      chirp--short-url-regexp))
           (body (replace-regexp-in-string
                  pattern
                  (lambda (match)
                    (let ((label (or (cdr (assoc match replacements))
                                     (propertize match 'chirp-link-url match))))
                      (when (and loose (not (string-empty-p label)))
                        (push (get-text-property 0 'chirp-link-url label) used))
                      label))
                  text t t)))
      (string-join
       (delq nil (cons (chirp-first-nonblank (string-trim body))
                       (cl-loop for url in loose
                                when (and (member url urls) (not (member url used)))
                                collect (cdr (assoc url replacements)))))
       "\n"))))

(defun chirp--normalize-markdown-summary (text)
  "Flatten markdown-ish TEXT into a readable single paragraph."
  (let ((summary (or text "")))
    (setq summary (replace-regexp-in-string "!\\[[^]]*\\](\\([^)]*\\))" "" summary t))
    (setq summary (replace-regexp-in-string "\\[\\([^]]+\\)\\](\\([^)]*\\))" "\\1" summary t))
    (setq summary (replace-regexp-in-string "`\\([^`]+\\)`" "\\1" summary t))
    (setq summary (replace-regexp-in-string "^[#>*-]+[ \t]*" "" summary t))
    (setq summary (replace-regexp-in-string "[ \t\n\r]+" " " summary t))
    (string-trim summary)))

(defun chirp-tweet-article-body (tweet &optional complete)
  "Return the article body of TWEET, as blocks or text.
When COMPLETE is non-nil, exclude X's plain text, which omits embeds."
  (or (plist-get tweet :article-body)
      (unless (and complete
                   ;; Older cached native articles only recorded their URL.
                   (chirp-plist-override tweet :article-plain-p (plist-get tweet :article-url)))
        (plist-get tweet :article-text))))

(defun chirp-tweet-article-preview (tweet &optional max-length)
  "Return the X article excerpt for TWEET, limited to MAX-LENGTH characters.
When X omits its excerpt, use the first readable body paragraph."
  (let* ((limit (or max-length 240))
         (summary
          (or (plist-get tweet :article-preview)
              (cl-loop for block in (plist-get tweet :article-body)
                       when (memq (plist-get block :type) '(paragraph heading quote))
                       return (substring-no-properties (plist-get block :text)))
              (cl-loop for paragraph in (split-string (or (plist-get tweet :article-text) "")
                                                     "\n[ \t]*\n+" t)
                       for cleaned = (chirp--normalize-markdown-summary paragraph)
                       unless (or (string-empty-p cleaned) (string-prefix-p "```" cleaned))
                       return cleaned))))
    (when summary
      (if (<= (length summary) limit) summary
        (concat (string-trim-right (substring summary 0 (max 0 (1- limit)))) "…")))))

(defun chirp--markdown-image-media (text)
  "Return a photo plist when TEXT is exactly one Markdown image paragraph."
  (let ((paragraph (string-trim (or text ""))))
    (when (string-match (format "\\`%s\\'" chirp--markdown-image-regexp) paragraph)
      (let ((url (string-trim (match-string 2 paragraph)))
            (alt (string-trim (match-string 1 paragraph))))
        (when (and (not (string-empty-p url))
                   (string-match-p "\\`https?://" url))
          (list :type "photo"
                :url url
                :alt alt
                :article-image-p t))))))

(defun chirp-article-segments (body)
  "Return ordered text, image, and code segments for article BODY."
  (if (listp body) body
    (let (lines segments fence)
      (cl-labels ((flush ()
                    (when (or fence lines)
                      (let* ((text (string-join (nreverse lines) "\n"))
                             (media (unless fence (chirp--markdown-image-media text))))
                        (push (if media (list :type 'image :media media)
                                (list :type (if fence 'code 'text)
                                      :text text))
                              segments))
                      (setq lines nil))))
        (dolist (line (split-string body "\n"))
          (cond
           (fence
            (if (string-match-p fence line)
                (progn (flush) (setq fence nil))
              (push line lines)))
           ((string-match (rx line-start (repeat 0 3 " ")
                              (group (or (>= 3 "`") (>= 3 "~")))) line)
            (let ((run (match-string 1 line)))
              (flush)
              (setq fence (concat "^ \\{0,3\\}" run (substring run 0 1) "*[ \t]*$"))))
           ((string-blank-p line) (flush))
           (t (push line lines))))
        (flush))
      (nreverse segments))))

(defun chirp-tweet-article-images (tweet &optional max-count)
  "Return article images parsed from TWEET.

When MAX-COUNT is non-nil, return at most that many images."
  (let ((images
         (cl-loop for segment in (chirp-article-segments (chirp-tweet-article-body tweet))
                  when (eq (plist-get segment :type) 'image)
                  collect (plist-get segment :media))))
    (if (and (integerp max-count)
             (>= max-count 0))
        (cl-subseq images 0 (min max-count (length images)))
      images)))

(defun chirp-normalize-quoted-tweet (value)
  "Normalize VALUE into a quoted-tweet plist, or nil."
  (let* ((native (chirp-get-in value '("quoted_status_result" "result")))
         (node (or native
                   (chirp-get value "quotedTweet" "quoted_tweet")))
         (id (chirp-get (or (chirp-get node "tweet") node) "rest_id" "id_str" "id"))
         (cached (chirp--cached-response-post id chirp-quoted-tweet-cache)))
    (if (and cached (not (eq cached chirp--quoted-tweet-fetch-failed)))
        cached
      (when-let* ((tweet (and node (chirp-normalize-tweet node))))
        (when (and native (plist-get tweet :author-handle)
                   (or (chirp-first-nonblank (plist-get tweet :raw-text))
                       (plist-get tweet :media))
                   (or (not (plist-get tweet :article-title))
                       (plist-get tweet :article-preview) (chirp-tweet-article-body tweet)))
          (setq tweet (plist-put tweet :chirp-enriched-p t)))
        tweet))))

(defun chirp-quoted-tweet-enriched-p (tweet)
  "Return non-nil when quoted TWEET already carries full fetched detail."
  (plist-get tweet :chirp-enriched-p))

(defun chirp--request-quoted-tweet (tweet-id session callback)
  "Fetch quoted tweet TWEET-ID for SESSION and run CALLBACK with the result."
  (let* ((key (cons session tweet-id))
         (cached (gethash key chirp-quoted-tweet-cache)))
    (cond
     ((eq cached chirp--quoted-tweet-fetch-failed)
      nil)
     (cached
      (funcall callback cached))
     ((equal session (chirp-x-session-key))
      (chirp-backend-tweet
       tweet-id
       (lambda (tweet _envelope)
         (setq tweet (plist-put tweet :chirp-enriched-p t))
         (chirp-cache-put key tweet chirp-quoted-tweet-cache)
         (funcall callback tweet))
       (lambda (_message)
         (chirp-cache-put key chirp--quoted-tweet-fetch-failed
                          chirp-quoted-tweet-cache)))))))

(defun chirp-enrich-quoted-tweets (tweets buffer)
  "Asynchronously enrich quoted tweets inside TWEETS and rerender BUFFER."
  (let ((session (buffer-local-value 'chirp-view-session buffer)))
    (dolist (tweet tweets)
      (when-let* ((quoted (plist-get tweet :quoted-tweet))
                  (quoted-id (plist-get quoted :id))
                  ((not (chirp-quoted-tweet-enriched-p quoted))))
        (chirp--request-quoted-tweet
         quoted-id session
         (lambda (full-quoted)
           (when (and (buffer-live-p buffer)
                      (equal session (buffer-local-value 'chirp-view-session buffer)))
             (plist-put tweet :quoted-tweet full-quoted)
             (chirp-media-prefetch-tweet full-quoted buffer)
             (chirp-request-rerender buffer nil quoted-id))))))))

(defun chirp--count-value (&rest values)
  "Return the first scalar count in VALUES or their `count' members."
  (cl-loop for value in values
           for count = (if (chirp-object-p value)
                           (chirp-get value "count")
                         value)
           when (or (numberp count)
                    (and (stringp count)
                         (not (string-blank-p count))))
           return count))

(defun chirp-format-count (value)
  "Format numeric VALUE compactly, retaining the exact count on hover."
  (let* ((full (if value (format "%s" value) "-"))
         (n (string-to-number full))
         (unit (seq-find (lambda (pair)
                           (>= n (- (car pair) (/ (car pair) 20000))))
                         '((1000000000 . "B") (1000000 . "M") (1000 . "K")))))
    (if unit
        (propertize (concat (string-remove-suffix ".0" (format "%.1f" (/ (float n) (car unit))))
                            (cdr unit))
                    'help-echo full)
      full)))

(defun chirp-adjust-count (value delta)
  "Return VALUE adjusted by DELTA when numeric."
  (let ((number
         (cond
          ((numberp value) value)
          ((and (stringp value)
                (string-match-p "\\`[0-9]+\\'" value))
           (string-to-number value))
          (t nil))))
    (if number
        (max 0 (+ number delta))
      value)))

(defun chirp-tweet-key (tweet)
  "Return a stable merge key for normalized TWEET."
  (or (plist-get tweet :id)
      (plist-get tweet :url)
      (plist-get tweet :text)))

(defun chirp-thread-context (focus tweets)
  "Split TWEETS into (ANCESTORS . OTHERS) relative to FOCUS.
Follow available parent IDs and return the ancestors oldest first."
  (if-let* ((parent-id (plist-get focus :reply-to-id)))
      (let ((by-id (make-hash-table :test #'equal))
            (in-chain (make-hash-table :test #'eq))
            ancestors)
        (dolist (tweet tweets)
          (let ((id (plist-get tweet :id)))
            (unless (gethash id by-id)
              (puthash id tweet by-id))))
        (while-let ((parent (and parent-id (gethash parent-id by-id)))
                    ((not (gethash parent in-chain))))
          (push parent ancestors)
          (puthash parent t in-chain)
          (setq parent-id (plist-get parent :reply-to-id)))
        (cons ancestors (if ancestors
                            (cl-remove-if (lambda (post) (gethash post in-chain)) tweets)
                          tweets)))
    (cons nil tweets)))

(defun chirp-append-unique-tweets (current fetched)
  "Append unique FETCHED tweets to CURRENT and return the merged list."
  (let ((seen (make-hash-table :test #'equal))
        additions)
    (dolist (tweet current)
      (puthash (chirp-tweet-key tweet) t seen))
    (dolist (tweet fetched)
      (let ((key (chirp-tweet-key tweet)))
        (unless (gethash key seen)
          (puthash key t seen)
          (push tweet additions))))
    (append current (nreverse additions))))

(defun chirp-plist-override (plist prop fallback)
  "Return PROP from PLIST when present, otherwise FALLBACK."
  (if (plist-member plist prop)
      (plist-get plist prop)
    fallback))

(defun chirp--post-removed-p (tweet state-key session)
  "Return non-nil if TWEET was deleted or removed from STATE-KEY for SESSION."
  (or (chirp-post-deleted-p tweet)
      (and state-key
           (not (chirp-plist-override
                 (gethash (cons session (plist-get tweet :id)) chirp-tweet-state-overrides)
                 state-key t)))))

(defun chirp-remaining-posts (tweets &optional state-key session)
  "Return TWEETS after confirmed deletions and removals from saved collections.
STATE-KEY is the membership flag for the Likes or Bookmarks of SESSION."
  (if (and (null state-key) (zerop (hash-table-count chirp-deleted-posts))) tweets
    (seq-remove (lambda (tweet) (chirp--post-removed-p tweet state-key session)) tweets)))

(cl-defun chirp-set-tweet-state-override
    (tweet-id prop value &optional (session (chirp-x-session-key)))
  "Override TWEET-ID's PROP with VALUE for SESSION."
  (when tweet-id
    (let* ((key (cons session tweet-id))
           (state (copy-sequence (gethash key chirp-tweet-state-overrides))))
      (chirp-cache-put key (plist-put state prop value) chirp-tweet-state-overrides))))

(defun chirp-map-buffer-entries (buffer fn &optional kind)
  "Call FN for each distinct entry in BUFFER, optionally restricted to KIND."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((pos (chirp--entry-position-forward (point-min)))
            (seen (make-hash-table :test #'eq)))
        (while pos
          (let ((entry (get-text-property pos 'chirp-entry-item)))
            (when (and entry (or (null kind) (eq (plist-get entry :kind) kind))
                       (not (gethash entry seen)))
              (puthash entry t seen)
              (funcall fn entry)))
          (setq pos (chirp--entry-position-forward
                     (min (point-max) (1+ pos)))))))))

(defun chirp-remove-deleted-post (id)
  "Remove the post with confirmed deletion ID from loaded Chirp views."
  (chirp-cache-put id t chirp-deleted-posts)
  (let ((key (cons (chirp-x-session-key) id)))
    (remhash key chirp-tweet-state-overrides)
    (remhash key chirp-quoted-tweet-cache))
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and chirp--rerender-function
                 (catch 'found
                   (chirp-map-buffer-entries
                    buffer
                    (lambda (entry)
                      (when (or (equal id (plist-get entry :id))
                                (equal id (plist-get entry :tweet-id))
                                (equal id (plist-get (plist-get entry :quoted-tweet) :id)))
                        (throw 'found t))))))
        (chirp-request-rerender buffer)))))

(defun chirp-update-tweet-by-id (buffer tweet-id fn &optional rerender)
  "Apply FN to every tweet matching TWEET-ID in BUFFER.

When RERENDER is `full', schedule a full view redraw; any other non-nil value
schedules an incremental redraw for TWEET-ID."
  (let (updated)
    (chirp-map-buffer-entries
     buffer
     (lambda (tweet)
       (dolist (item (list tweet (plist-get tweet :quoted-tweet)))
         (when (and item (equal (plist-get item :id) tweet-id))
           (setq updated t)
           (funcall fn item))))
     'tweet)
    (when (and updated rerender)
      (if (eq rerender 'full)
          (chirp-request-rerender buffer)
        (chirp-request-rerender buffer nil tweet-id)))
    updated))

(defun chirp-user-like-p (object)
  "Return non-nil when OBJECT resembles a user payload."
  (and (chirp-object-p object)
       (or (chirp-first-nonblank
            (chirp-get object "screen_name")
            (chirp-get object "screenName")
            (chirp-get object "username")
            (chirp-get object "handle")
            (chirp-get-in object '("core" "screen_name"))
            (chirp-get-in object '("legacy" "screen_name")))
           (chirp-get object "id" "rest_id"))
       (or (chirp-first-nonblank
            (chirp-get object "name")
            (chirp-get object "display_name")
            (chirp-get object "description")
            (chirp-get object "bio")
            (chirp-get-in object '("core" "name"))
            (chirp-get-in object '("legacy" "name"))
            (chirp-get-in object '("legacy" "description")))
           (chirp-get object "followers_count" "friends_count" "statuses_count")
           (chirp-get object "followers" "following" "tweets")
           (chirp-get-in object '("legacy" "followers_count"))
           (chirp-get-in object '("legacy" "friends_count")))))

(defun chirp-tweet-like-p (object)
  "Return non-nil when OBJECT resembles a tweet payload."
  (let* ((object (or (chirp-get object "tweet") object))
         (legacy (chirp-get object "legacy"))
         (metrics (chirp-get object "metrics"))
         (id (chirp-first-nonblank
              (chirp-get object "id" "id_str" "rest_id")
              (chirp-get legacy "id_str")))
         (text (chirp-first-nonblank
                (chirp-get object "full_text" "text")
                (chirp-get legacy "full_text" "text")
                (chirp-get-in object '("note_tweet" "note_tweet_results" "result" "text"))
                (chirp-get-in object '("note_tweet" "text"))))
         (stats (chirp-coalesce
                 (chirp-get object "favorite_count" "retweet_count" "reply_count"
                            "quote_count" "bookmark_count" "view_count")
                 (and metrics
                      (chirp-get metrics "likes" "retweets" "replies"
                                 "quotes" "bookmarks" "views"))
                 (and legacy
                      (chirp-get legacy "favorite_count" "retweet_count"
                                 "reply_count" "quote_count")))))
    (and (chirp-object-p object)
         id
         (or text stats (chirp-get object "conversationId" "conversation_id"))
         (not (chirp-user-like-p object)))))

(defun chirp-find-first-object (value predicate)
  "Return the first object inside VALUE that satisfies PREDICATE."
  (let (result)
    (cl-labels ((walk (node)
                  (cond
                   (result nil)
                   ((chirp-object-p node)
                    (when (funcall predicate node)
                      (setq result node))
                    (unless result
                      (dolist (cell node)
                        (walk (cdr cell)))))
                   ((vectorp node)
                    (mapc #'walk (append node nil)))
                   ((listp node)
                    (mapc #'walk node)))))
      (walk value))
    result))

(defun chirp-extract-user-object (object)
  "Extract the most relevant user object from OBJECT."
  (let ((direct (or (chirp-get object "user" "author")
                    (chirp-get-in object '("core" "user_results" "result"))
                    (chirp-get-in object '("author_results" "result"))
                    (chirp-get-in object '("user_results" "result"))
                    (chirp-get-in object '("result")))))
    (cond
     ((chirp-user-like-p object) object)
     ((chirp-user-like-p direct) direct)
     (t (chirp-find-first-object object #'chirp-user-like-p)))))

(defun chirp--user-relationship (user field viewer-key &optional missing)
  "Read boolean FIELD from USER or its flattened VIEWER-KEY, defaulting to MISSING."
  (if-let* ((cell (or (assoc-string viewer-key user)
                      (assoc-string (concat "viewer_" field) user)
                      (assoc-string field (chirp-get user "relationship_perspectives"))
                      (assoc-string field (chirp-get user "legacy")))))
      (chirp-boolean-value (cdr cell))
    ;; A flattened profile may use the same name for a numeric friend count.
    (if-let* ((flat (assoc-string field user))) (eq (cdr flat) t) missing)))

(defun chirp-normalize-user (object)
  "Normalize OBJECT into a user plist."
  (let* ((user (chirp-extract-user-object object))
         (legacy (chirp-get user "legacy"))
         (handle (chirp-first-nonblank
                  (chirp-get user "screen_name")
                  (chirp-get user "screenName")
                  (chirp-get user "username")
                  (chirp-get user "handle")
                  (chirp-get-in user '("core" "screen_name"))
                  (chirp-get legacy "screen_name")))
         (name (chirp-first-nonblank
                (chirp-get user "name")
                (chirp-get user "display_name")
                (chirp-get-in user '("core" "name"))
                (chirp-get legacy "name")
                handle))
         (id (chirp-first-nonblank
              (chirp-get user "rest_id" "id_str" "id")
              (chirp-get legacy "id_str")))
         (bio (chirp-clean-text
               (chirp-first-nonblank
                (chirp-get user "description")
                (chirp-get user "bio")
                (chirp-get-in user '("profile_bio" "description"))
                (chirp-get legacy "description"))))
         (followers (chirp-coalesce
                     (chirp-get user "followers_count")
                     (chirp-get user "followers")
                     (chirp-get-in user '("relationship_counts" "followers"))
                     (chirp-get legacy "followers_count")))
         (following (chirp-coalesce
                     (chirp-get user "friends_count")
                     (chirp-get user "following_count")
                     (chirp--count-value (chirp-get user "following"))
                     (chirp-get-in user '("relationship_counts" "following"))
                     (chirp-get legacy "friends_count")))
         (posts (chirp-coalesce
                 (chirp-get user "statuses_count")
                 (chirp-get user "tweets_count")
                 (chirp-get user "tweets")
                 (chirp-get-in user '("tweet_counts" "tweets"))
                 (chirp-get legacy "statuses_count")))
         (joined (chirp-first-nonblank
                  (chirp-get user "createdAtLocal")
                  (chirp-get user "createdAtISO")
                  (chirp-get user "createdAt")
                  (chirp-get user "created_at")
                  (chirp-get-in user '("core" "created_at"))
                  (chirp-get legacy "created_at")))
         (blocking (chirp--user-relationship user "blocking" "viewerBlocking" :unknown))
         (avatar-url (chirp-first-nonblank
                      (chirp-get user "profileImageUrl")
                      (chirp-get user "profile_image_url_https")
                      (chirp-get user "profile_image_url")
                      (chirp-get-in user '("avatar" "image_url"))
                      (chirp-get legacy "profile_image_url_https" "profile_image_url"))))
    (when (or handle id name)
      (list :kind 'user
            :id id
            :name name
            :handle (and handle (string-remove-prefix "@" handle))
            :bio bio
            :avatar-url avatar-url
            :blue-verified-p
            (and (eq (chirp-get user "is_blue_verified") t)
                 (not (member (or (chirp-get-in user '("verification" "verified_type"))
                                  (chirp-get legacy "verified_type"))
                              '("Business" "Government"))))
            :followers followers
            :following following
            :protected-p (chirp-boolean-value
                          (or (chirp-get-in user '("privacy" "protected"))
                              (chirp-get legacy "protected") (chirp-get user "protected")))
            :follow-requested-p (chirp--user-relationship user "follow_request_sent" "followRequestSent")
            :viewer-following-p (chirp--user-relationship user "following" "viewerFollowing")
            :viewer-followed-by-p (chirp--user-relationship user "followed_by" "viewerFollowedBy")
            :viewer-blocking-p (eq blocking t)
            :block-state (pcase blocking ('t 'blocked) ('nil 'unblocked))
            :viewer-muting-p (chirp--user-relationship user "muting" "viewerMuting")
            :posts posts
            :joined joined
            :profile-url (and handle
                              (format "https://x.com/%s"
                                      (string-remove-prefix "@" handle)))))))

(defun chirp-normalize-media-variant (object)
  "Normalize media variant OBJECT into a plist."
  (let ((url (chirp-first-nonblank (chirp-get object "url")))
        (bitrate (chirp-get object "bitrate")))
    (when url
      (list :url url :content-type (chirp-get object "content_type" "contentType")
            :bitrate bitrate))))

(defun chirp-normalize-media-variants (value)
  "Normalize media variant VALUE into a list of plists."
  (if (listp value)
      (delq nil (mapcar #'chirp-normalize-media-variant value))
    nil))

(defun chirp--normalize-unified-card-media (object)
  "Normalize video media embedded in OBJECT's bounded unified card."
  (when-let* ((card (chirp-get object "card"))
              (legacy (or (chirp-get card "legacy") card))
              (bindings (chirp-get legacy "binding_values"))
              (encoded
               (cl-loop for binding in (if (vectorp bindings)
                                           (append bindings nil)
                                         bindings)
                        when (equal (chirp-get binding "key")
                                    "unified_card")
                        return (chirp-get-in
                                binding '("value" "string_value"))))
              ((stringp encoded))
              ((<= (string-bytes encoded) (* 256 1024))))
    (condition-case nil
        (let* ((parsed
                (json-parse-string
                 encoded :object-type 'alist :array-type 'list
                 :null-object nil :false-object nil))
               (entities (chirp-get parsed "media_entities")))
          (and (chirp-object-p entities)
               (cl-remove-if-not
                (lambda (media)
                  (member (plist-get media :type)
                          '("video" "animated_gif")))
                (chirp-normalize-media-list (mapcar #'cdr entities)))))
      (json-parse-error nil))))

(defun chirp--card-binding-map (card)
  "Return an alist mapping binding keys to value objects for CARD."
  (let* ((legacy (or (chirp-get card "legacy") card))
         (bindings (chirp-get legacy "binding_values")))
    (cl-loop for binding in (if (vectorp bindings)
                                (append bindings nil)
                              bindings)
             for key = (chirp-get binding "key")
             for value = (chirp-get binding "value")
             when (and (stringp key) (chirp-object-p value))
             collect (cons key value))))

(defun chirp--external-link-url-p (url)
  "Return non-nil when URL points to an external web page."
  (and (stringp url)
       (string-match-p "\\`https?://" url)
       (not (string-match-p
             "\\`https?://\\(?:x\\.com\\|twitter\\.com\\|t\\.co\\|pbs\\.twimg\\.com\\|video\\.twimg\\.com\\)/"
             (downcase url)))))

(defun chirp--expand-card-url (raw-url entities urls)
  "Resolve card RAW-URL from ENTITIES and the post's visible URLS."
  (or (and (chirp--external-link-url-p raw-url) raw-url)
      (cl-loop for entity in entities
               for url = (chirp-normalize-url-item entity)
               when (and raw-url (equal (chirp-get entity "url") raw-url)
                         (chirp--external-link-url-p url))
               return url)
      (and (length= urls 1) (chirp--external-link-url-p (car urls)) (car urls))
      (and (stringp raw-url) (string-match-p chirp--short-url-regexp raw-url) raw-url)))

(defun chirp--normalize-link-card (object entities urls)
  "Extract the website card from OBJECT using URL ENTITIES and visible URLS."
  (when-let* ((card (chirp-get object "card"))
              (card-legacy (or (chirp-get card "legacy") card))
              (name (downcase (or (chirp-get card-legacy "name") "")))
              ((not (string-match-p
                     "\\`\\(?:poll\\|broadcast\\|audiospace\\|live_event\\|moment\\)"
                     name)))
              (bindings (chirp--card-binding-map card)))
    (cl-flet ((str (key)
                (chirp-first-nonblank
                 (chirp-get (cdr (assoc key bindings)) "string_value")))
              (img (key)
                (let ((value (chirp-first-nonblank
                              (chirp-get-in (cdr (assoc key bindings))
                                            '("image_value" "url")))))
                  (and (stringp value)
                       (string-match-p "\\`https?://" value)
                       value))))
      (let* ((title (when-let* ((raw (str "title"))) (chirp-clean-text raw)))
             (description (when-let* ((raw (str "description"))) (chirp-clean-text raw)))
             (image-url (cl-some #'img
                                 '("summary_photo_image_large"
                                   "photo_image_full_size_large"
                                   "summary_photo_image"
                                   "photo_image_full_size"
                                   "summary_photo_image_original"
                                   "thumbnail_image_large"
                                   "thumbnail_image"
                                   "thumbnail_image_original"
                                   "player_image_large"
                                   "player_image")))
             (url (chirp--expand-card-url
                   (or (str "card_url")
                       (chirp-first-nonblank (chirp-get card-legacy "url")
                                             (chirp-get card "rest_id")))
                   entities urls)))
        (when (and url (or image-url title description))
          (list :url url
                :title title
                :description description
                :image-url image-url))))))

(defun chirp-normalize-media-item (object)
  "Normalize media OBJECT into a plist."
  (let ((type (chirp-first-nonblank (chirp-get object "type")))
        (url (chirp-first-nonblank
              (chirp-get object "media_url_https" "media_url" "url")))
        (preview-url (chirp-first-nonblank
                      (chirp-get object
                                 "preview_url" "previewUrl"
                                 "preview_image_url" "previewImageUrl"
                                 "thumbnail_url" "thumbnailUrl"
                                 "poster_url" "posterUrl"
                                 "media_url_https" "media_url")
                      (chirp-get-in object '("preview" "url"))
                      (chirp-get-in object '("thumbnail" "url"))
                      (chirp-get-in object '("poster" "url"))))
        (video-info (chirp-get object "video_info"))
        (width (chirp-coalesce
                (chirp-get object "width")
                (chirp-get-in object '("original_info" "width"))
                (chirp-get-in object '("sizes" "large" "w"))))
        (height (chirp-coalesce
                 (chirp-get object "height")
                 (chirp-get-in object '("original_info" "height"))
                 (chirp-get-in object '("sizes" "large" "h"))))
        (alt (chirp-first-nonblank
              (chirp-get object "altText" "alt_text" "ext_alt_text" "description"))))
    (when (and type url)
      (list :type type
            :url url
            :preview-url preview-url
            :variants (chirp-normalize-media-variants
                       (or (chirp-get object "variants") (chirp-get video-info "variants")))
            :duration-ms (and (equal type "video") (chirp-get video-info "duration_millis"))
            :width width
            :height height
            :alt alt))))

(defun chirp-normalize-media-list (value)
  "Normalize media VALUE into a list of plists."
  (if (listp value)
      (delq nil (mapcar #'chirp-normalize-media-item value))
    nil))

(defun chirp--article-find-string (value keys &optional predicate)
  "Find a string below VALUE under KEYS that satisfies PREDICATE."
  (cond
   ((chirp-object-p value)
    (or (let ((candidate (apply #'chirp-get value keys)))
          (and (stringp candidate)
               (not (string-blank-p candidate))
               (or (null predicate) (funcall predicate candidate))
               candidate))
        (cl-loop for (_key . nested) in value
                 thereis (chirp--article-find-string nested keys predicate))))
   ((vectorp value)
    (cl-loop for nested across value
             thereis (chirp--article-find-string nested keys predicate)))
   ((listp value)
    (cl-loop for nested in value
             thereis (chirp--article-find-string nested keys predicate)))))

(defun chirp--article-image-url (value)
  "Return the first image URL found below VALUE."
  (chirp--article-find-string
   value
   '("original_img_url" "originalImgUrl" "original_url" "originalUrl"
     "media_url_https" "mediaUrlHttps" "media_url" "mediaUrl" "url"
     "src" "uri")
   (lambda (candidate)
     (let ((url (downcase candidate)))
       (and (string-match-p "\\`https?://" url)
            (or (string-prefix-p "https://pbs.twimg.com/" url)
                (string-match-p
                 "\\.\\(?:jpe?g\\|png\\|gif\\|webp\\)\\(?:[?#].*\\)?\\'"
                 url)))))))

(defun chirp--article-entity-map (content-state)
  "Return CONTENT-STATE's Draft.js entity map as a string-keyed alist."
  (let ((value (chirp-get content-state "entityMap")))
    (cond
     ((chirp-object-p value)
      (mapcar (lambda (cell)
                (cons (format "%s" (car cell)) (cdr cell)))
              value))
     ((listp value)
      (cl-loop for item in value
               for key = (chirp-get item "key")
               for entity = (chirp-get item "value")
               when (and key entity)
               collect (cons (format "%s" key) entity))))))

(defun chirp--article-media-map (article)
  "Return media identifiers mapped to image URLs from ARTICLE."
  (cl-loop for media in (append
                         (when-let* ((cover (chirp-get article "cover_media")))
                           (list cover))
                         (chirp-get article "media_entities"))
           for url = (chirp--article-image-url media)
           when url
           append (cl-loop for key in '("media_id" "media_key" "id")
                           for identifier = (chirp-get media key)
                           when identifier
                           collect (cons (format "%s" identifier) url))))

(defun chirp--article-block-entity (range entity-map)
  "Return RANGE's Draft.js entity from ENTITY-MAP."
  (when-let* ((key (chirp-get range "key")))
    (cdr (assoc-string (format "%s" key) entity-map t))))

(defun chirp--article-block-text (block entity-map)
  "Return BLOCK text with its native styles and links from ENTITY-MAP."
  (when-let* ((raw (chirp-get block "text")) ((stringp raw)))
    (let ((text (copy-sequence raw)))
      (dolist (range (append (chirp-get block "inlineStyleRanges")
                             (chirp-get block "entityRanges")))
        (let ((start (chirp-get range "offset"))
              (size (chirp-get range "length")))
          (when (and (natnump start) (natnump size)
                     (<= (+ start size) (length text)))
            (if-let* ((style (chirp-get range "style")))
                (when-let* ((face (cdr (assoc-string style
                                                     '(("Bold" . bold) ("Italic" . italic)
                                                       ("Strikethrough" . (:strike-through t))
                                                       ("Underline" . underline)) t))))
                  (add-face-text-property start (+ start size) face nil text))
              (when-let* ((entity (chirp--article-block-entity range entity-map))
                          ((equal (upcase (or (chirp-get entity "type") "")) "LINK"))
                          (url (chirp-get-in entity '("data" "url")))
                          ((stringp url)) ((string-match-p "\\`https?://" url)))
                (put-text-property start (+ start size) 'chirp-link-url url text))))))
      text)))

(defun chirp--article-entity-images (entity media-map)
  "Return distinct (URL . CAPTION) images from ENTITY using MEDIA-MAP."
  (let ((default-caption
         (or (chirp--article-find-string
              entity '("caption" "alt" "alt_text" "altText" "title" "name"))
             ""))
        (seen (make-hash-table :test #'equal))
        images)
    (cl-labels ((add-image (url caption)
                  (when (and url (not (gethash url seen)))
                    (puthash url t seen)
                    (push (cons url (or caption default-caption)) images))))
      (add-image (chirp--article-image-url entity) default-caption)
      (dolist (media (chirp-get-in entity '("data" "mediaItems")))
        (let* ((media-id (chirp-get media "mediaId"))
               (url (or (chirp--article-image-url media)
                        (and media-id
                             (cdr (assoc-string (format "%s" media-id)
                                                media-map t)))))
               (caption (chirp--article-find-string
                         media '("caption" "alt" "alt_text" "altText"
                                 "title" "name"))))
          (add-image url caption))))
    (nreverse images)))

(defun chirp--article-atomic-parts (block entity-map media-map)
  "Normalize embedded content in BLOCK using ENTITY-MAP and MEDIA-MAP."
  (cl-loop for range in (chirp-get block "entityRanges")
           for entity = (chirp--article-block-entity range entity-map)
           append
           (if (equal (upcase (or (chirp-get entity "type") "")) "MARKDOWN")
               (when-let* ((text (chirp-first-nonblank
                                  (chirp-get-in entity '("data" "markdown")))))
                 (chirp-article-segments text))
             (cl-loop for (url . alt) in (chirp--article-entity-images entity media-map)
                      collect (list :type 'image
                                    :media (list :type "photo" :url url :alt alt
                                                 :article-image-p t))))))

(defun chirp--article-content-blocks (article)
  "Return normalized blocks from ARTICLE in reading order."
  (when-let* ((state (chirp-get article "content_state")))
    (let ((entities (chirp--article-entity-map state))
          (media (chirp--article-media-map article))
          (number 0))
      (cl-loop for block in (chirp-get state "blocks")
               for kind = (chirp-get block "type")
               do (unless (equal kind "ordered-list-item") (setq number 0))
               append
               (if (equal kind "atomic")
                   (chirp--article-atomic-parts block entities media)
                 (when-let* ((text (chirp-first-nonblank
                                    (chirp--article-block-text block entities))))
                   (list (pcase kind
                           ((or "header-one" "header-two" "header-three"
                                "header-four" "header-five" "header-six")
                            (list :type 'heading :text text))
                           ("blockquote" (list :type 'quote :text text))
                           ("code-block" (list :type 'code :text text))
                           ("unordered-list-item" (list :type 'paragraph :text (concat "• " text)))
                           ("ordered-list-item"
                            (list :type 'paragraph :text (format "%d. %s" (cl-incf number) text)))
                           (_ (list :type 'paragraph :text text))))))))))

(defun chirp-normalize-tweet (object)
  "Normalize OBJECT into a tweet plist."
  (let* ((raw-result object)
         (wrapper (or (chirp-get object "tweet") object))
         (wrapper-legacy (chirp-get wrapper "legacy"))
         (raw-retweet (chirp-get-in
                       wrapper-legacy '("retweeted_status_result" "result")))
         (retweet (and raw-retweet
                       (or (chirp-get raw-retweet "tweet") raw-retweet)))
         (retweeter (and retweet
                         (chirp-normalize-user
                          (chirp-extract-user-object wrapper))))
         (object (if (and retweet (chirp-tweet-like-p retweet))
                     retweet
                   wrapper))
         (legacy (chirp-get object "legacy"))
         (metrics (chirp-get object "metrics"))
         (author (chirp-extract-user-object object))
         (author-user (chirp-normalize-user author))
         (author-handle (plist-get author-user :handle))
         (id (chirp-first-nonblank
              (chirp-get object "rest_id" "id_str" "id")
              (chirp-get legacy "id_str")))
         (url (chirp-first-nonblank
               (chirp-get object "url")
               (chirp-get legacy "url")
               (and id author-handle
                    (format "https://x.com/%s/status/%s" author-handle id))
               (and id (format "https://x.com/i/status/%s" id))))
         (tweet-identity (list :id id :url url :author-handle author-handle))
         (note (or (chirp-get-in object '("note_tweet" "note_tweet_results" "result"))
                   (chirp-get object "note_tweet")))
         (full-text (chirp-get legacy "full_text"))
         (range (chirp-get legacy "display_text_range"))
         (start (car range))
         (text (chirp-clean-text
                (chirp-first-nonblank
                 (chirp-get note "text")
                 (chirp-get object "full_text" "text")
                 (if (and (stringp full-text) (integerp start) (<= 1 start (length full-text)))
                     (substring full-text start)
                   full-text)
                 (chirp-get legacy "text"))))
         (quoted-tweet (chirp-normalize-quoted-tweet object))
         (timeline-context
          (pcase (or (chirp-get wrapper "timelineContext" "timeline_context")
                     (chirp-get raw-result "timelineContext" "timeline_context")
                     (chirp-get object "timelineContext" "timeline_context"))
            ("related" 'related)
            (_ nil)))
         (entities (append (chirp-get-in note '("entity_set" "urls"))
                           (chirp-get-in legacy '("entities" "urls"))
                           (chirp-get-in object '("entities" "urls"))
                           (chirp-get object "urls")
                           (when-let* ((permalink (chirp-get legacy "quoted_status_permalink")))
                             (list permalink))))
         (media-entities (or (chirp-get object "media")
                             (chirp-get-in object '("extended_entities" "media"))
                             (chirp-get-in legacy '("extended_entities" "media"))
                             (chirp-get-in legacy '("entities" "media"))))
         (media (or (chirp-normalize-media-list media-entities)
                    (chirp--normalize-unified-card-media object)))
         (urls (chirp--filter-display-urls
                (delete-dups (delq nil (mapcar #'chirp-normalize-url-item entities)))
                (list :tweet tweet-identity :quoted-tweet quoted-tweet :media media)))
         (display-text (chirp--tweet-link-text text entities urls media-entities))
         (link-card (chirp--normalize-link-card object entities urls))
         (article-result
          (chirp-get-in object '("article" "article_results" "result")))
         (article-title (when-let* ((title (chirp-first-nonblank
                                            (chirp-get object "articleTitle" "article_title")
                                            (chirp-get article-result "title"))))
                          (chirp-clean-text title)))
         (article-body (chirp--article-content-blocks article-result))
         (legacy-article-text (chirp-first-nonblank (chirp-get object "articleText" "article_text")))
         (article-text (unless article-body
                         (chirp-first-nonblank legacy-article-text
                                               (chirp-get article-result "plain_text"))))
         (reply-to-handle (let ((handle (chirp-first-nonblank
                                         (chirp-get object "inReplyToScreenName"
                                                    "in_reply_to_screen_name")
                                         (chirp-get legacy "in_reply_to_screen_name"))))
                            (and handle
                                 (string-remove-prefix "@" handle))))
         (reply-to-id (chirp-first-nonblank
                       (chirp-get object "inReplyToStatusId"
                                  "in_reply_to_status_id_str"
                                  "in_reply_to_status_id")
                       (chirp-get legacy "in_reply_to_status_id_str"
                                  "in_reply_to_status_id")))
         (retweeted-by
          (let ((handle (chirp-first-nonblank
                         (chirp-get wrapper "retweetedBy" "retweeted_by")
                         (plist-get retweeter :handle))))
            (and handle (string-remove-prefix "@" handle))))
         (retweeted-p (chirp-boolean-value
                       (chirp-coalesce
                        (chirp-get object "retweeted" "isRetweeted")
                        (chirp-get-in object '("viewer" "retweeted"))
                        (chirp-get legacy "retweeted")
                        (chirp-get wrapper-legacy "retweeted"))))
         (liked-p (chirp-boolean-value
                   (chirp-coalesce
                    (chirp-get object "liked" "favorited" "isLiked" "isFavorited")
                    (chirp-get-in object '("viewer" "liked"))
                    (chirp-get-in object '("viewer" "favorited"))
                    (chirp-get legacy "liked" "favorited"))))
         (bookmarked-p (chirp-boolean-value
                        (chirp-coalesce
                         (chirp-get object "bookmarked" "isBookmarked")
                         (chirp-get-in object '("viewer" "bookmarked"))
                         (chirp-get legacy "bookmarked"))))
         (promoted-p (chirp-boolean-value
                      (chirp-coalesce
                       (chirp-get raw-result "isPromoted" "is_promoted" "promoted")
                       (chirp-get wrapper "isPromoted" "is_promoted" "promoted")
                       (chirp-get object "isPromoted" "is_promoted" "promoted")
                       (chirp-get-in wrapper '("itemContent" "promotedMetadata"))
                       (chirp-get wrapper "promotedMetadata"))))
         (state-overrides (chirp--cached-response-post id chirp-tweet-state-overrides)))
    (when (or id (not (string-empty-p text)))
      (list :kind 'tweet
            :id id
            :text display-text
            :preview-length
            (when-let* (((and note (stringp full-text)))
                        (end (cadr range))
                        ((and (integerp start) (integerp end) (<= 0 start end (length full-text))))
                        (excerpt (chirp--tweet-link-text
                                  (chirp-clean-text (substring full-text start end))
                                  entities urls media-entities))
                        (prefix (string-trim-right (string-remove-suffix "…" excerpt)))
                        ((< 0 (length prefix) (length display-text)))
                        ((string-prefix-p prefix display-text)))
              (length prefix))
            :raw-text text
            :language (chirp-first-nonblank (chirp-get legacy "lang") (chirp-get object "lang"))
            :created-at (chirp-first-nonblank
                         (chirp-get object "createdAtLocal" "createdAtISO" "createdAt" "created_at")
                         (chirp-get legacy "created_at"))
            :url url
            :urls urls
            :link-card link-card
            :conversation-id (chirp-first-nonblank
                              (chirp-get object "conversationId" "conversation_id")
                              (chirp-get legacy "conversation_id_str"))
            :timeline-context timeline-context
            :reply-to-id reply-to-id
            :reply-to-handle reply-to-handle
            :retweeted-by retweeted-by
            :author-name (plist-get author-user :name)
            :author-handle author-handle
            :author-blue-verified-p (plist-get author-user :blue-verified-p)
            :author-avatar-url (plist-get author-user :avatar-url)
            :author-bio (plist-get author-user :bio)
            :block-state (plist-get author-user :block-state)
            :author-following-p (plist-get author-user :viewer-following-p)
            :author-self-p (plist-get author-user :self-p)
            :author-protected-p (plist-get author-user :protected-p)
            :follow-requested-p (plist-get author-user :follow-requested-p)
            :reply-limited-p
            (let ((result (or raw-retweet raw-result)))
              (or (seq-some (lambda (item)
                              (equal (if (stringp item) item (chirp-get item "action")) "Reply"))
                            (chirp-get-in result '("limitedActionResults" "limited_actions")))
                  (equal (chirp-get legacy "limited_actions") "limited_replies")))
            :quoted-tweet quoted-tweet
            :article-title article-title
            :article-url (when-let* ((id (chirp-get article-result "rest_id")))
                           (concat "https://x.com/i/article/" id))
            :article-cover-url (chirp--article-image-url (chirp-get article-result "cover_media"))
            :article-preview (when-let* ((preview (chirp-first-nonblank
                                                   (chirp-get article-result "preview_text"))))
                               (chirp-clean-text preview))
            :article-body article-body
            :article-text (and article-text (chirp-clean-text article-text))
            :article-plain-p (and article-text (not legacy-article-text))
            :promoted-p promoted-p
            :media media
            :retweeted-p (chirp-plist-override state-overrides :retweeted-p retweeted-p)
            :liked-p (chirp-plist-override state-overrides :liked-p liked-p)
            :bookmarked-p (chirp-plist-override state-overrides :bookmarked-p bookmarked-p)
            :translation-auto-source (plist-get state-overrides :translation-auto-source)
            :translation (chirp-plist-override state-overrides :translation nil)
            :translation-language
            (chirp-plist-override state-overrides :translation-language nil)
            :reply-count (chirp--count-value
                          (chirp-get object "reply_count")
                          (chirp-get metrics "replies")
                          (chirp-get legacy "reply_count"))
            :retweet-count (chirp--count-value
                            (chirp-get object "retweet_count")
                            (chirp-get metrics "retweets")
                            (chirp-get legacy "retweet_count"))
            :like-count (chirp--count-value
                         (chirp-get object "favorite_count" "like_count")
                         (chirp-get metrics "likes")
                         (chirp-get legacy "favorite_count"))
            :quote-count (chirp--count-value
                          (chirp-get object "quote_count")
                          (chirp-get metrics "quotes")
                          (chirp-get legacy "quote_count"))
            :bookmark-count (chirp--count-value
                             (chirp-get object "bookmark_count")
                             (chirp-get metrics "bookmarks")
                             (chirp-get legacy "bookmark_count"))
            :view-count (chirp--count-value
                         (chirp-get object "view_count" "views")
                         (chirp-get metrics "views"))
            :wrapper-id (chirp-get wrapper "rest_id" "id_str" "id")))))

(defun chirp-tweet-visible-p (tweet)
  "Return non-nil when TWEET should be shown in Chirp."
  (and (not (chirp-post-deleted-p tweet))
       (or (not chirp-hide-promoted-posts) (not (plist-get tweet :promoted-p)))))

(defun chirp-collect-top-level-tweets (value)
  "Collect normalized tweets from the top level of VALUE."
  (cond
   ((chirp-tweet-like-p value)
    (let ((tweet (chirp-normalize-tweet value)))
      (if (and tweet
               (chirp-tweet-visible-p tweet))
          (list tweet)
        nil)))
   ((listp value)
    (delq nil
          (mapcar (lambda (item)
                    (when (chirp-tweet-like-p item)
                      (let ((tweet (chirp-normalize-tweet item)))
                        (when (and tweet
                                   (chirp-tweet-visible-p tweet))
                          tweet))))
                  value)))
   (t nil)))

(defun chirp-move-point-to-first-entry ()
  "Move point to the first entry in the current buffer."
  (when-let* ((pos (chirp--entry-position-forward (point-min))))
    (chirp--goto-entry pos)))

(provide 'chirp-core)

;;; chirp-core.el ends here
