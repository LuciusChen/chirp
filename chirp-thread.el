;;; chirp-thread.el --- Thread view for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Fetch, enrich, order, and render a focused tweet conversation.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'chirp-core)
(require 'chirp-backend)
(require 'chirp-media)
(require 'chirp-render)
(require 'chirp-spam-rules)

(defun chirp-thread--key (tweet)
  "Return a stable key for TWEET."
  (or (plist-get tweet :id)
      (plist-get tweet :url)))

(defun chirp-thread--reorder (tweets focus-id)
  "Move the tweet matching FOCUS-ID to the front of TWEETS."
  (if (not focus-id)
      tweets
    (let* ((focus (cl-find focus-id tweets
                           :key #'chirp-thread--key
                           :test #'equal))
           (rest (cl-remove focus-id tweets
                            :key #'chirp-thread--key
                            :test #'equal)))
      (if focus
          (cons focus rest)
        tweets))))

(defun chirp-thread--title (tweet-or-url)
  "Return a display title for TWEET-OR-URL."
  (if (and (stringp tweet-or-url)
           (string-match "/status/\\([0-9]+\\)" tweet-or-url))
      (format "Thread: %s" (match-string 1 tweet-or-url))
    (format "Thread: %s"
            (if (stringp tweet-or-url)
                tweet-or-url
              (or (plist-get tweet-or-url :id) "tweet")))))

(defun chirp-thread--seed-tweets (tweet-or-url focus-id)
  "Return a renderable list for TWEET-OR-URL matching FOCUS-ID, or nil."
  (when (and (listp tweet-or-url)
             (eq (plist-get tweet-or-url :kind) 'tweet)
             (or (null focus-id)
                 (equal (plist-get tweet-or-url :id) focus-id)))
    (list tweet-or-url)))

(defun chirp-thread--article-fetch-needed-p (tweet)
  "Return non-nil when TWEET needs its full article content."
  (and (plist-get tweet :id)
       (not (chirp-tweet-article-body tweet t))
       (or (plist-get tweet :article-text)
           (chirp-first-nonblank (plist-get tweet :article-title))
           (and (plist-get tweet :urls)
                (not (plist-get tweet :link-card))
                (string-blank-p
                 (replace-regexp-in-string
                  chirp--short-url-regexp ""
                  (or (plist-get tweet :raw-text) (plist-get tweet :text) "")))))))

(cl-defun chirp-thread--render-view
    (buffer title refresh ordered
            &key anchor-id display-p tail hidden-entries show-hidden-p ancestors)
  "Render ORDERED thread tweets into BUFFER.

TITLE and REFRESH are the usual buffer metadata.  When ANCHOR-ID is non-nil,
restore point to that entry.  DISPLAY-P shows the buffer.  When TAIL is
non-nil, append replies after its first entry.  HIDDEN-ENTRIES holds
`(TWEET . RULE)' pairs.  When SHOW-HIDDEN-P is non-nil,
append filtered replies with their matched rule labels.  ANCESTORS precede
the focus in conversation order."
  (let* ((original-focus (car ordered))
         (focus-id (plist-get original-focus :id)))
    (setq ordered (chirp-remaining-posts ordered)
          ancestors (chirp-remaining-posts ancestors)
          tail (and tail (not (chirp-post-deleted-p (car tail))) (chirp-remaining-posts tail)))
    (when (> (hash-table-count chirp-deleted-posts) 0)
      (setq hidden-entries (seq-remove (lambda (item) (chirp-post-deleted-p (car item))) hidden-entries)))
    (let ((focus-present (and ordered
                              (or (eq (car ordered) original-focus)
                                  (and focus-id
                                       (equal (plist-get (car ordered) :id) focus-id)))
                              (car ordered))))
      (cl-flet* ((related-p (tweet) (eq (plist-get tweet :timeline-context) 'related))
                 (insert-posts (posts previous)
                   (let* ((groups (seq-group-by #'related-p posts))
                          (replies (alist-get nil groups)))
                     (when (and focus-present (or replies hidden-entries)
                                (not (text-property-any (point-min) (point-max)
                                                        'chirp-replies-section-heading t)))
                       (chirp-render-insert-replies-heading))
                     (chirp-render-insert-tweet-list replies previous focus-id)
                     (when hidden-entries
                       (chirp-render-insert-filter-toggle (length hidden-entries) show-hidden-p)
                       (when show-hidden-p
                         (chirp-render-insert-tweet-list
                          (mapcar #'car hidden-entries) (or (car (last replies)) previous)
                          focus-id hidden-entries)))
                     (when-let* ((related (alist-get t groups)))
                       (chirp-render-insert-related-heading)
                       (chirp-render-insert-tweet-list related nil focus-id)))))
        (with-current-buffer buffer
          (let* ((heading (and tail (text-property-any (point-min) (point-max)
                                                       'chirp-related-heading t)))
                 (footer (and tail (text-property-any (point-min) (point-max)
                                                      'chirp-replies-heading t)))
                 (rendered-hidden (and footer (get-text-property footer 'chirp-replies-count)))
                 (inhibit-read-only t))
            (cond
             ((and heading
                   (eql (or rendered-hidden 0) (length hidden-entries))
                   (seq-every-p #'related-p (cdr tail))
                   (when-let* ((last-pos (chirp--entry-position-backward (point-max)))
                               ((> last-pos heading))
                               (last-related (get-text-property last-pos 'chirp-entry-item))
                               ((and (related-p last-related)
                                     (not (chirp-post-deleted-p last-related)))))
                     (goto-char (point-max))
                     (chirp-render-insert-tweet-list (cdr tail) last-related focus-id)
                     t)))
             ((and tail (not heading))
              (goto-char (point-max))
              (when footer
                (delete-region footer (point)))
              (insert-posts (cdr tail) (car tail)))
             (t
              (chirp-render-into-buffer
               buffer title refresh
               (lambda ()
                 (if (or ordered ancestors hidden-entries)
                     (let* ((focus focus-present)
                            (head (append ancestors (and focus (list focus))))
                            (body (if focus (cdr ordered) ordered))
                            (roles (append (mapcar (lambda (item) (cons item 'ancestor)) ancestors)
                                           (and focus (list (cons focus 'focus))))))
                       (chirp-render-insert-tweet-list head nil focus-id nil roles)
                       (insert-posts body (car (last head))))
                   (chirp-render-insert-empty "No thread data returned."))))))))))
    (with-current-buffer buffer
      (or (chirp-restore-point-anchor anchor-id)
          (and ancestors (chirp-restore-point-anchor focus-id))
          (chirp-move-point-to-first-entry)))
    (when display-p
      (chirp-display-buffer buffer))))

(defun chirp-thread-open (tweet-or-url &optional focus-id buffer)
  "Open a thread for TWEET-OR-URL focused on FOCUS-ID in BUFFER."
  (interactive "sTweet ID or URL: ")
  (let* ((request-target (cond
                          ((stringp tweet-or-url) tweet-or-url)
                          ((plist-get tweet-or-url :url))
                          ((plist-get tweet-or-url :id))
                          (t (user-error "Need a tweet id or URL"))))
         (title (chirp-thread--title request-target))
         (buffer (or buffer (chirp-buffer)))
         (refresh (lambda ()
                    (chirp-backend-invalidate-thread request-target)
                    (when focus-id (chirp-backend-invalidate-article focus-id))
                    (chirp-thread-open request-target focus-id buffer)))
         (saved-ordered nil)
         (ancestors nil)
         (hidden-entries nil)
         (show-hidden-p nil)
         (all-tweets nil)
         (shown nil)
         (next-cursor nil)
         (loading-more nil)
         (ready nil)
         (prefetched-article (and (listp tweet-or-url) (chirp-tweet-article-body tweet-or-url)
                                  tweet-or-url))
         (article-requested-p nil)
         (token nil))
    (cl-labels
        ((partition-current ()
           (pcase-let* ((focus (car all-tweets))
                        (`(,parents . ,replies) (chirp-thread-context focus (cdr all-tweets)))
                        (`(,visible . ,hidden)
                         (chirp-spam-rules-partition-replies (and focus (cons focus replies)))))
             (setq ancestors parents
                   saved-ordered visible
                   hidden-entries hidden)))
         (toggle-hidden ()
           (setq show-hidden-p (not show-hidden-p))
           (render-current 'chirp-replies-heading)
           (when show-hidden-p
             (let ((hidden-tweets (mapcar #'car hidden-entries)))
               (chirp-render-prepare-tweets hidden-tweets buffer))))
         (render-current (&optional anchor-id display-p tail)
           (chirp-thread--render-view
            buffer title refresh saved-ordered
            :anchor-id anchor-id :display-p (and display-p (not shown))
            :tail tail :hidden-entries hidden-entries :show-hidden-p show-hidden-p
            :ancestors ancestors)
           (when display-p (setq shown t))
           (with-current-buffer buffer
             (setq-local chirp--timeline-next-cursor next-cursor
                         chirp--timeline-exhausted-p (and ready (not next-cursor))
                         chirp--timeline-load-more-function
                         (and next-cursor #'load-more)
                         chirp--toggle-hidden-replies-function
                         (and hidden-entries #'toggle-hidden))
             (when ready
               (setq-local chirp-spam-rules-reapply-function
                           (lambda ()
                             (partition-current)
                             (apply-prefetched-article)
                             (present-current (chirp-capture-point-anchor)))))
             (setq-local chirp--rerender-function
                         (lambda ()
                           (render-current
                            (with-current-buffer buffer
                              (chirp-capture-point-anchor)))))))
         (load-more (anchor-id)
           (unless (or loading-more (null next-cursor))
             (setq loading-more t)
             (chirp-set-status buffer "Loading replies...")
             (chirp-backend-thread
              request-target
              (lambda (tweets envelope)
                (when (chirp-request-current-p buffer token)
                  (let* ((cursor (chirp-backend-envelope-next-cursor envelope))
                         (old-count (length saved-ordered))
                         (old-ancestors ancestors))
                    (setq next-cursor (chirp-next-page-cursor next-cursor cursor)
                          loading-more nil
                          all-tweets (chirp-append-unique-tweets all-tweets tweets))
                    (partition-current)
                    (apply-prefetched-article)
                    (let ((tail (and (equal old-ancestors ancestors) (not show-hidden-p)
                                     (> old-count 0)
                                     (nthcdr (1- old-count) saved-ordered))))
                      (render-current (chirp-page-anchor buffer anchor-id) nil tail)
                      (chirp-render-prepare-tweets
                       (if tail (cdr tail) (append ancestors saved-ordered)) buffer)))
                  (if next-cursor (chirp-clear-status buffer)
                    (chirp-set-status buffer "End of thread" 'info))))
              (lambda (reason)
                (when (chirp-request-current-p buffer token)
                  (setq loading-more nil)
                  (chirp-set-status buffer (concat reason " · N retry") 'error)))
              next-cursor)))
         (present-current (&optional anchor-id display-p)
           (render-current anchor-id display-p)
           (chirp-media-prefetch-article-body (car saved-ordered) buffer)
           (chirp-render-prepare-tweets (append ancestors saved-ordered) buffer))
         (apply-prefetched-article ()
           (let ((focus (car saved-ordered)))
             (when (and focus prefetched-article (not (eq focus prefetched-article))
                        (equal (plist-get focus :id) (plist-get prefetched-article :id))
                        (not (chirp-tweet-article-body focus t))
                        (or (chirp-tweet-article-body prefetched-article t)
                            (not (chirp-tweet-article-body focus))
                            (not ready)))
               ;; Keep the thread response's author, metrics and viewer state,
               ;; and keep `all-tweets' aligned so later repartitions preserve
               ;; in-place metric/translation updates on the focus post.
               (let ((original focus))
                 (setq focus (copy-sequence focus))
                 (dolist (key '(:article-title :article-url :article-cover-url :article-preview
                                :article-body :article-text))
                   (when-let* ((value (plist-get prefetched-article key))
                               ((or (not (eq prefetched-article tweet-or-url))
                                    (memq key '(:article-body :article-text))
                                    (not (plist-get focus key)))))
                     (setq focus (plist-put focus key value))))
                 (setq focus (plist-put focus :article-plain-p
                                        (not (chirp-tweet-article-body prefetched-article t))))
                 (setq saved-ordered (cons focus (cdr saved-ordered)))
                 (when (eq (car all-tweets) original)
                   (setq all-tweets (cons focus (cdr all-tweets))))))))
         (handle-article-success (article-tweet _envelope)
           (when (chirp-request-current-p buffer token)
             (setq prefetched-article article-tweet)
             (when (apply-prefetched-article)
               (present-current (with-current-buffer buffer (chirp-capture-point-anchor))))
             (chirp-clear-status buffer)))
         (maybe-request-article (tweet)
           (when (and (not article-requested-p)
                      (chirp-thread--article-fetch-needed-p tweet))
             (setq article-requested-p t)
             (chirp-set-status buffer "Thread ready · loading article...")
             (chirp-backend-article
              (plist-get tweet :id)
              #'handle-article-success
              (lambda (_message)
                (when (chirp-request-current-p buffer token)
                  (chirp-clear-status buffer)))))))
      (setq token (chirp-begin-background-request buffer title))
      (chirp-set-status buffer "Loading thread...")
      (when-let* ((seed (chirp-thread--seed-tweets tweet-or-url focus-id)))
        (setq saved-ordered seed)
        (present-current nil t))
      (when (and (listp tweet-or-url)
                 (plist-get tweet-or-url :id))
        (maybe-request-article tweet-or-url))
      (chirp-backend-thread
       request-target
       (lambda (tweets envelope)
         (when (chirp-request-current-p buffer token)
           (setq ready t
                 next-cursor (chirp-backend-envelope-next-cursor envelope)
                 all-tweets (chirp-thread--reorder tweets focus-id))
           (partition-current)
           (apply-prefetched-article)
           (present-current nil t)
           (if-let* ((focus (car saved-ordered)))
               (progn
                 (maybe-request-article focus)
                 (unless article-requested-p
                   (chirp-clear-status buffer)))
             (chirp-clear-status buffer))))
       (lambda (message)
         (when (chirp-request-current-p buffer token)
           (chirp-show-error buffer title refresh message)))))))

(provide 'chirp-thread)

;;; chirp-thread.el ends here
