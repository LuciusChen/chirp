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

(defvar-local chirp-thread--ancestors nil
  "Conversation above the current thread's focus.")

(defun chirp-thread--insert-head (post ancestors)
  "Insert ANCESTORS followed by the focused POST."
  (chirp-render-insert-tweet-list
   (append ancestors (and post (list post))) nil (plist-get post :id) nil
   (append (mapcar (lambda (item) (cons item 'ancestor)) ancestors)
           (and post (list (cons post 'focus))))))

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
         (lambda (tweet)
           (unless (chirp-post-deleted-p tweet)
             (chirp-render-insert-tweet tweet))))
       empty (if users #'chirp-media-prefetch-user #'chirp-media-prefetch-tweet)
       (list 'thread post) nil
       (lambda (from)
         (unless from (chirp-thread--insert-head post chirp-thread--ancestors))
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

(defun chirp-thread--insert-body (posts previous focus-id hidden expanded &optional retained)
  "Insert POSTS after PREVIOUS, showing HIDDEN replies when EXPANDED.
FOCUS-ID identifies direct replies.  RETAINED counts already displayed
posts in fetch order, before grouping replies and related posts.  Return
the earliest card whose layout can change at the section boundary."
  (let* ((related-p (lambda (tweet) (eq (plist-get tweet :timeline-context) 'related)))
         (groups (seq-group-by related-p posts))
         (replies (alist-get nil groups))
         (related (alist-get t groups))
         (old-related (cl-count-if related-p posts :end (or retained 0)))
         (old-replies (- (or retained 0) old-related))
         (heading (and retained (text-property-any (point-min) (point-max) 'chirp-related-heading t)))
         (footer (and retained (text-property-any (point-min) (point-max) 'chirp-replies-heading t)))
         (filter-state (and hidden (cons (length hidden) expanded)))
         (boundary (or footer heading (point-max)))
         (changed-from (or (chirp--entry-position-backward boundary) (point-min)))
         (inhibit-read-only t))
    (when (or (> (length replies) old-replies)
              (not (equal filter-state (and footer (get-text-property footer 'chirp-filter-state)))))
      (goto-char boundary)
      ;; A graphical related heading can take the place of the last card's
      ;; separator.  Include that card when reopening the replies section.
      (when (and heading (not footer) (> old-replies 0))
        (goto-char (chirp--entry-position-backward (point)))
        (cl-decf old-replies))
      (delete-region (point) (if heading (save-excursion (goto-char heading) (line-beginning-position 2))
                               (point-max)))
      (when (or expanded (< old-replies (length replies)))
        (chirp-render-insert-tweet-list replies previous focus-id nil nil old-replies))
      (when hidden
        (chirp-render-insert-filter-toggle (car filter-state) expanded)
        (when expanded
          (chirp-render-insert-tweet-list (mapcar #'car hidden) (or (car (last replies)) previous)
                                          focus-id hidden)))
      (when heading (chirp-render-insert-related-heading)))
    (goto-char (point-max))
    (when (> (length related) old-related)
      (unless heading (chirp-render-insert-related-heading))
      (chirp-render-insert-tweet-list related nil focus-id nil nil old-related))
    changed-from))

(defun chirp-thread--reading-y (window)
  "Return the height above the reading line in WINDOW's text area."
  (or (nth 2 (window-line-height nil window))
      (when-let* ((xy (pos-visible-in-window-p (window-point window) window t)))
        (- (cadr xy) (window-tab-line-height window) (window-header-line-height window)))))

(defun chirp-thread--restore-reading-y (window y)
  "Keep the reading line in WINDOW at its previous pixel offset Y."
  (unless (equal y (chirp-thread--reading-y window))
    (let* ((line (save-excursion (goto-char (window-point window))
                                 (vertical-motion 0 window) (point)))
           (size (window-text-pixel-size window (cons line (- (max 0 y))) line nil nil nil t)))
      (set-window-start window (nth 2 size) t)
      (set-window-vscroll window (max 0 (- (cadr size) y)) t))))

(cl-defun chirp-thread--render-view
    (buffer title refresh ordered
            &key anchor-id keep-head retained hidden-entries show-hidden-p ancestors)
  "Render ORDERED posts and ANCESTORS into BUFFER with TITLE and REFRESH.
ANCHOR-ID locates point.  KEEP-HEAD allows
reuse of the conversation header.  RETAINED is the existing replies prefix.
SHOW-HIDDEN-P expands the filtered posts in HIDDEN-ENTRIES.  Return the
earliest position whose layout may have changed."
  (let* ((original-focus (car ordered))
         (focus-id (plist-get original-focus :id))
         (focus (and original-focus (not (chirp-post-deleted-p original-focus)) original-focus))
         (posts (chirp-remaining-posts (cdr ordered)))
         (ancestors (chirp-remaining-posts ancestors)))
    (when (> (hash-table-count chirp-deleted-posts) 0)
      (setq hidden-entries (seq-remove (lambda (item) (chirp-post-deleted-p (car item))) hidden-entries)))
    (with-current-buffer buffer
      (let* ((from (and (or keep-head retained) focus
                        (equal chirp--timeline-kind (list 'thread focus))
                        (equal ancestors chirp-thread--ancestors)
                        (chirp--tabs-start)))
             (changed-from (or from (point-min))))
        (cl-flet ((body (count)
                    (chirp-thread--insert-body posts (or focus (car (last ancestors))) focus-id
                                               hidden-entries show-hidden-p count)))
          (if (and from retained (eq chirp-thread--tab 'replies)
                   (equal retained (seq-take ordered (length retained))))
              (setq changed-from (body (length (chirp-remaining-posts (cdr retained)))))
            (chirp-render-into-buffer
             buffer title refresh
             (lambda ()
               (if (or focus posts ancestors hidden-entries)
                   (progn
                     (unless from (chirp-thread--insert-head focus ancestors))
                     (when focus (chirp-thread--insert-tabs focus 'replies))
                     (body nil))
                 (chirp-render-insert-empty "No thread data returned.")))
             from)))
        (setq-local chirp-thread--ancestors ancestors
                    chirp--timeline-kind (and focus-id focus (list 'thread focus)))
        (or (chirp-restore-point-anchor anchor-id)
            (and ancestors (chirp-restore-point-anchor focus-id))
            (chirp-move-point-to-first-entry))
        changed-from))))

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
           (render-current 'chirp-replies-heading nil saved-ordered)
           (when show-hidden-p
             (let ((hidden-tweets (mapcar #'car hidden-entries)))
               (chirp-render-prepare-tweets hidden-tweets buffer))))
         (render-current (&optional anchor-id display-p retained)
           (prog1 (chirp-thread--render-view
                   buffer title refresh saved-ordered :anchor-id anchor-id :retained retained
                   :hidden-entries hidden-entries :show-hidden-p show-hidden-p
                   :ancestors ancestors :keep-head display-p)
             (when (and display-p (not shown))
               (setq shown t)
               (chirp-display-buffer buffer))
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
                                (chirp-capture-point-anchor))))))))
         (load-more (anchor-id)
           (unless (or loading-more (null next-cursor))
             (setq loading-more t)
             (chirp-set-status buffer "Loading replies...")
             (chirp-backend-thread
              request-target
              (lambda (tweets envelope)
                (when (chirp-request-current-p buffer token)
                  (let* ((cursor (chirp-backend-envelope-next-cursor envelope))
                         (previous saved-ordered)
                         (merged (chirp-append-unique-tweets all-tweets tweets))
                         (added (nthcdr (length all-tweets) merged)))
                    (setq next-cursor (chirp-next-page-cursor next-cursor cursor)
                          loading-more nil all-tweets merged)
                    (partition-current)
                    (apply-prefetched-article)
                    (let* ((window (chirp-buffer-window buffer))
                           (reader (and window (window-point window)))
                           (y (and reader (chirp-thread--reading-y window)))
                           (from (render-current (chirp-page-anchor buffer anchor-id) nil previous)))
                      (when (and y (>= reader from))
                        (with-current-buffer buffer (chirp-thread--restore-reading-y window y))))
                    (chirp-render-prepare-tweets
                     (chirp-remaining-posts (if show-hidden-p added
                                              (seq-difference added (mapcar #'car hidden-entries) #'eq)))
                     buffer))
                  (if next-cursor (chirp-clear-status buffer)
                    (chirp-set-status buffer "End of thread" 'info))))
              (lambda (reason)
                (when (chirp-request-current-p buffer token)
                  (setq loading-more nil)
                  (chirp-set-status buffer (concat reason " · N retry") 'error)))
              next-cursor)))
         (present-current (&optional anchor-id display-p)
           (when display-p
             (with-current-buffer buffer
               (when (and saved-ordered (equal chirp--timeline-kind (list 'thread (car saved-ordered))))
                 (setcar saved-ordered (cadr chirp--timeline-kind))
                 (when all-tweets (setcar all-tweets (car saved-ordered))))))
           (render-current (or anchor-id (with-current-buffer buffer
                                           (chirp--tab-anchor-at-point)))
                           display-p)
           (chirp-media-prefetch-article-body (car saved-ordered) buffer)
           (chirp-render-prepare-tweets (append ancestors saved-ordered) buffer))
         (apply-prefetched-article (&optional in-place)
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
                 (unless in-place (setq focus (copy-sequence focus)))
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
                   (setq all-tweets (cons focus (cdr all-tweets))))
                 focus))))
         (handle-article-success (article-tweet _envelope)
           (when (chirp-request-current-p buffer token)
             (setq prefetched-article article-tweet)
             (when-let* ((focus (apply-prefetched-article t)))
               (with-current-buffer buffer
                 (chirp-render-refresh-entries (list (plist-get focus :id))))
               (chirp-media-prefetch-article-body focus buffer)
               (chirp-render-prepare-tweets (list focus) buffer))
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
        (with-current-buffer buffer
          (when (equal chirp--timeline-kind (list 'thread tweet-or-url))
            (setq ancestors chirp-thread--ancestors shown (eq buffer (window-buffer)))))
        (setq saved-ordered (list (if (chirp-thread--article-fetch-needed-p tweet-or-url)
                                      (copy-sequence tweet-or-url)
                                    tweet-or-url)))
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
           (if shown (chirp-set-status buffer message 'error)
             (chirp-show-error buffer title refresh message))))))))

(provide 'chirp-thread)

;;; chirp-thread.el ends here
