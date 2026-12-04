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

(defconst chirp-thread--tabs '(replies quotes reposts))

(defvar-local chirp-thread--tab 'replies
  "Activity tab displayed in the current thread.")

(defun chirp-thread--insert-tabs (post tab)
  "Insert the activity tabs for POST and select TAB."
  (setq chirp-thread--tab tab)
  (chirp-render-insert-profile-view-strip tab chirp-thread--tabs)
  (setq-local chirp--profile-switch-mode-function
              (lambda (mode)
                (chirp-thread--select-tab
                 post (if (eq mode :next)
                          (or (cadr (memq tab chirp-thread--tabs)) 'replies)
                        mode)))))

(defun chirp-thread--select-tab (post tab &optional reload)
  "Show TAB for the thread focused on POST in the current buffer.
RELOAD requests fresh activity even when the saved count is zero."
  (let* ((buffer (current-buffer))
         (id (plist-get post :id))
         (users (eq tab 'reposts))
         (empty (format "No %s yet." tab))
         (refresh (lambda () (chirp-thread--select-tab post tab t))))
    (unless reload (chirp-restore-point-anchor (list :tab tab)))
    (if (eq tab 'replies)
        (chirp-thread-open post id buffer)
      (chirp-open-paged-list
       buffer (format "Thread: %s" id) refresh
       (cond
        ((and (not reload) (equal (plist-get post (if users :retweet-count :quote-count)) 0))
         (lambda (ok _fail _cursor) (funcall ok nil nil)))
        (users (apply-partially #'chirp-backend-retweeters id))
        (t (lambda (ok fail cursor)
             (chirp-backend-search (concat "quoted_tweet_id:" id) ok fail nil cursor "Latest"))))
       (lambda (item) (plist-get item :id))
       (if users (lambda (user) (chirp-render-insert-user-summary user 'compact))
         #'chirp-render-insert-tweet)
       empty (if users #'chirp-media-prefetch-user #'chirp-media-prefetch-tweet)
       (list 'thread post) nil
       (lambda ()
         (chirp-render-insert-tweet-list (list post) nil id nil (list (cons post 'focus)))
         (chirp-thread--insert-tabs post tab))))))

(defun chirp-thread--view-tab (tab)
  "Show TAB for the current thread's focus post."
  (pcase chirp--timeline-kind
    (`(thread ,post) (chirp-thread--select-tab post tab))
    (_ (user-error "Open a post first"))))

;;;###autoload
(defun chirp-view-replies ()
  "Show replies to the current thread's focus post."
  (interactive)
  (chirp-thread--view-tab 'replies))

;;;###autoload
(defun chirp-view-quotes ()
  "Show quotes of the current thread's focus post."
  (interactive)
  (chirp-thread--view-tab 'quotes))

;;;###autoload
(defun chirp-view-reposts ()
  "Show people who reposted the current thread's focus post."
  (interactive)
  (chirp-thread--view-tab 'reposts))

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
                       (when focus (chirp-thread--insert-tabs focus 'replies))
                       (insert-posts body (car (last head))))
                   (chirp-render-insert-empty "No thread data returned."))))))))))
    (with-current-buffer buffer
      (setq-local chirp--timeline-kind (and focus-id (not (chirp-post-deleted-p original-focus))
                                            (list 'thread original-focus)))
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
         (title (format "Thread: %s"
                        (if (and (stringp request-target)
                                 (string-match "/status/\\([0-9]+\\)" request-target))
                            (match-string 1 request-target)
                          (if (stringp request-target) request-target
                            (or (plist-get request-target :id) "tweet")))))
         (buffer (or buffer (chirp-buffer 'thread)))
         (refresh (lambda ()
                    (chirp-backend-invalidate-thread request-target)
                    (when focus-id (chirp-backend-invalidate-article focus-id))
                    (chirp-thread-open request-target focus-id buffer)))
         (prefetched-article (and (listp tweet-or-url) (chirp-tweet-article-body tweet-or-url)
                                  tweet-or-url))
         saved-ordered ancestors hidden-entries show-hidden-p all-tweets
         shown next-cursor loading-more ready article-requested-p token)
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
           (render-current (or anchor-id (with-current-buffer buffer
                                           (chirp--tab-anchor-at-point)))
                           display-p)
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
      (when (and (listp tweet-or-url)
                 (eq (plist-get tweet-or-url :kind) 'tweet)
                 (or (null focus-id) (equal (plist-get tweet-or-url :id) focus-id)))
        (setq saved-ordered (list tweet-or-url))
        (present-current nil t))
      (when (and (listp tweet-or-url) (plist-get tweet-or-url :id))
        (maybe-request-article tweet-or-url))
      (chirp-backend-thread
       request-target
       (lambda (tweets envelope)
         (when (chirp-request-current-p buffer token)
           (let* ((key (lambda (tw) (or (plist-get tw :id) (plist-get tw :url))))
                  (focus (and focus-id (cl-find focus-id tweets :key key :test #'equal))))
             (setq ready t
                   next-cursor (chirp-backend-envelope-next-cursor envelope)
                   all-tweets (if focus (cons focus (cl-remove focus-id tweets :key key :test #'equal))
                                tweets)))
           (partition-current)
           (apply-prefetched-article)
           (present-current nil t)
           (if-let* ((focus (car saved-ordered)))
               (progn
                 (maybe-request-article focus)
                 (unless article-requested-p (chirp-clear-status buffer)))
             (chirp-clear-status buffer))))
       (lambda (message)
         (when (chirp-request-current-p buffer token)
           (chirp-show-error buffer title refresh message)))))))

(provide 'chirp-thread)

;;; chirp-thread.el ends here
