;;; chirp-timeline.el --- Timeline views for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Fetch, merge, paginate, refresh, and render Chirp timeline views.

;;; Code:

(require 'cl-lib)
(require 'chirp-core)
(require 'chirp-backend)
(require 'chirp-render)
(require 'chirp-spam-rules)
(require 'chirp-x)

(declare-function chirp-notifications-open "chirp-notifications" (&optional buffer tab))

(defvar-local chirp-timeline--unfiltered nil
  "Loaded posts before local rules, including posts hidden on older pages.")

(defun chirp-timeline--set-kind (buffer kind)
  "Record timeline KIND in BUFFER."
  (with-current-buffer buffer
    (setq-local chirp--timeline-kind kind)))

(defun chirp-timeline--title (kind)
  "Return the buffer title for timeline KIND."
  (pcase kind
    ('home "For You")
    ('following "Following")
    ('bookmarks "Bookmarks")
    (`(search ,query) (format "Search: %s" query))
    (`(search ,query ,product)
     (if (equal product "Latest")
         (format "Search (Latest): %s" query)
       (format "Search: %s" query)))
    (`(likes ,handle) (format "Liked: @%s" handle))
    (`(list ,target ,name) (format "List: %s" (or name (chirp-backend-list-id target))))
    (_ "Timeline")))

(defun chirp-timeline--list-candidate (list-info)
  "Return a minibuffer display candidate for LIST-INFO."
  (let* ((name (or (chirp-get list-info "name")
                   (chirp-get list-info "fullName")
                   (chirp-get list-info "id")))
         (owner (chirp-get-in list-info '("owner" "screenName")))
         (mode (chirp-get list-info "mode"))
         (sources (chirp-get list-info "sources"))
         (list-id (chirp-get list-info "id"))
         (parts (delq nil
                      (list (and owner (format "@%s" owner))
                            (and mode (not (string-empty-p mode)) mode)
                            (and sources (string-join sources ", "))
                            list-id))))
    (if parts
        (format "%s (%s)" name (string-join parts " · "))
      name)))

(defun chirp-timeline--refresh-function (kind buffer)
  "Return a refresh function for timeline KIND in BUFFER."
  (lambda ()
    (chirp-timeline--open
     kind
     :limit (or chirp--timeline-limit chirp-default-max-results)
     :anchor-id (chirp-capture-point-anchor)
     :buffer buffer
     :refreshing (and (memq kind '(home following))
                      (equal chirp-view-session (chirp-x-session-key))))))

(defun chirp-timeline--buffer-tweets (buffer)
  "Return distinct tweets currently visible in BUFFER."
  (let (tweets)
    (chirp-map-buffer-entries
     buffer
     (lambda (tweet)
       (push tweet tweets)) 'tweet)
    (nreverse tweets)))

(defun chirp-timeline--merge-refreshed-tweets (kind current fetched)
  "Merge FETCHED posts into CURRENT for timeline KIND.
Return (ALL VISIBLE FRESH) in feed order.  Keep the reader's
existing order on For You when every recommendation is known or hidden."
  (let ((posts (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        additions)
    (dolist (tweet current)
      (puthash (chirp-tweet-key tweet) tweet posts))
    (dolist (tweet fetched)
      (let* ((key (chirp-tweet-key tweet)) (old (gethash key posts)))
        (unless (gethash key seen)
          (puthash key t seen)
          (unless old (push tweet additions))
          ;; Keep the object used by actions when the row is unchanged.
          (unless (equal old tweet) (puthash key tweet posts)))))
    (let ((visible (make-hash-table :test #'eq)))
      (dolist (post (chirp-timeline--filter-tweets kind (hash-table-values posts)))
        (puthash post t visible))
      (cl-flet ((visible-p (post) (gethash post visible)))
        (let* ((added (nreverse additions))
               (fresh (seq-filter #'visible-p added))
               (head (if (and (eq kind 'home) (null fresh)) added fetched))
               (all (cl-loop for tweet in (append head current)
                             for key = (chirp-tweet-key tweet)
                             for post = (gethash key posts)
                             when post collect post and do (remhash key posts))))
          (list all (seq-filter #'visible-p all) fresh))))))

(defun chirp-timeline--refresh-message (new-count)
  "Return a status message for NEW-COUNT refreshed tweets."
  (if (zerop new-count)
      "No new posts."
    (format "%d new post%s."
            new-count
            (if (= new-count 1) "" "s"))))

(cl-defun chirp-timeline--render
    (buffer title refresh tweets
            &key kind limit anchor-id exhausted-p display-p next-cursor append-after
            (unfiltered tweets))
  "Render TWEETS into BUFFER with TITLE and REFRESH metadata.

KIND and LIMIT describe the timeline.  ANCHOR-ID restores point.  EXHAUSTED-P,
DISPLAY-P, and NEXT-CURSOR control pagination and presentation.  APPEND-AFTER
is the tail of TWEETS starting with the last previously rendered tweet.
UNFILTERED includes loaded posts hidden by local rules."
  (let* ((collection (cond ((eq kind 'bookmarks) :bookmarked-p)
                           ((eq (car-safe kind) 'likes) :liked-p)))
         (visible (chirp-remaining-posts tweets collection)))
    (when (and append-after (not (eq visible tweets)))
      (setq append-after (memq (car append-after) visible)))
    (setq unfiltered (if (eq unfiltered tweets) visible (chirp-remaining-posts unfiltered))
          tweets visible))
  (if append-after
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (save-excursion
            (goto-char (point-max))
            (chirp-render-insert-tweet-list (cdr append-after) (car append-after)))))
    (chirp-render-into-buffer
     buffer title refresh
     (lambda ()
       (if tweets
           (chirp-render-insert-tweet-list tweets)
         (chirp-render-insert-empty
          (if (eq kind 'bookmarks) "No saved bookmarks.  x actions · g refresh"
            "No posts returned.  x actions · g refresh"))))))
  (with-current-buffer buffer
    (setq chirp--timeline-kind kind
          chirp--timeline-limit limit
          chirp--timeline-next-cursor next-cursor
          chirp--timeline-load-more-function (and kind #'chirp-timeline--load-more)
          chirp--timeline-exhausted-p exhausted-p)
    (cl-flet ((redraw (visible)
                (chirp-timeline--render
                 buffer title refresh visible :kind kind :limit limit
                 :unfiltered chirp-timeline--unfiltered
                 :anchor-id (chirp-capture-point-anchor)
                 :exhausted-p chirp--timeline-exhausted-p
                 :next-cursor chirp--timeline-next-cursor)))
      (setq-local chirp--rerender-function (lambda () (redraw tweets)))
      (when (chirp-timeline--filtered-kind-p kind)
        (setq-local chirp-timeline--unfiltered unfiltered
                    chirp-spam-rules-reapply-function
                    (lambda ()
                      (let ((visible (chirp-thread-filter-user-tweets chirp-timeline--unfiltered)))
                        (unless (equal visible tweets)
                          (redraw visible)
                          (chirp-render-prepare-tweets visible buffer)))))))
    (or (and anchor-id
             (chirp-restore-point-anchor anchor-id))
        (chirp-move-point-to-first-entry)))
  (when display-p
    (chirp-display-buffer buffer)))

(defun chirp-timeline--filtered-kind-p (kind)
  "Return non-nil when content mutes apply to timeline KIND."
  (or (memq kind '(home following)) (memq (car-safe kind) '(search list))))

(defun chirp-timeline--filter-tweets (kind tweets)
  "Apply persistent user mute rules to TWEETS for eligible timeline KIND."
  (if (chirp-timeline--filtered-kind-p kind)
      (chirp-thread-filter-user-tweets tweets)
    tweets))

(cl-defun chirp-timeline--handle-feed-success
    (buffer title refresh tweets
            &key kind limit anchor-id loading-more refreshing
            previous-tweets previous-next-cursor envelope background)
  "Handle a successful feed response for BUFFER with TITLE and REFRESH.

TWEETS, KIND, LIMIT, and ANCHOR-ID describe the new view.  LOADING-MORE and
REFRESHING select merge behavior.  PREVIOUS-TWEETS and PREVIOUS-NEXT-CURSOR
describe the old view.  ENVELOPE contains pagination metadata.  BACKGROUND
keeps the selected window."
  (with-current-buffer buffer
    (setq-local chirp--request-token nil)
    (when (and refreshing (eq kind 'home))
      (setq chirp--auto-page-attempt nil))
    ;; Rules may have changed while the request was in flight.
    (when (and (or loading-more refreshing) chirp-spam-rules-reapply-function)
      (setq previous-tweets (chirp-timeline--buffer-tweets buffer))))
  (let ((loaded (or (buffer-local-value 'chirp-timeline--unfiltered buffer) previous-tweets))
        (next-cursor (chirp-backend-envelope-next-cursor envelope))
        to-prepare)
    (when (and loading-more (equal next-cursor previous-next-cursor))
      (setq next-cursor nil))
    (cond
     (loading-more
      (let* ((current (or loaded (chirp-timeline--buffer-tweets buffer)))
             (all (chirp-append-unique-tweets current tweets))
             (additions (chirp-timeline--filter-tweets kind (nthcdr (length current) all)))
             (previous (or previous-tweets (chirp-timeline--buffer-tweets buffer)))
             (exhausted-p (not next-cursor)))
        (with-current-buffer buffer
          (when (chirp-timeline--filtered-kind-p kind)
            (setq-local chirp-timeline--unfiltered all))
          (setq-local chirp--timeline-exhausted-p exhausted-p
                      chirp--timeline-next-cursor next-cursor))
        (setq to-prepare additions)
        (if additions
            (chirp-timeline--render
             buffer title refresh (append previous additions)
             :kind kind :limit limit :unfiltered all
             :anchor-id (chirp-page-anchor buffer anchor-id)
             :exhausted-p exhausted-p
             :append-after (and previous (cons (car (last previous)) additions))
             :next-cursor next-cursor)
          (message (if exhausted-p "No older posts." "No new entries on this page · N continues")))
        (if exhausted-p
            (chirp-set-status buffer "End of timeline · g refresh" 'info)
          (chirp-clear-status buffer))))
     (refreshing
      (pcase-let* ((home (eq kind 'home))
                   (`(,page . ,next)
                    (if home (chirp-backend-refreshed-page tweets next-cursor previous-next-cursor)
                      (cons tweets (if loaded previous-next-cursor next-cursor))))
                   (`(,all ,visible ,fresh) (chirp-timeline--merge-refreshed-tweets kind loaded page)))
        (if (not (equal previous-tweets visible))
            (let ((states (and home (null fresh)
                               (mapcar #'chirp-capture-window-state
                                       (get-buffer-window-list buffer nil t))))
                  (first-new (and home (plist-get (car fresh) :id))))
              (setq to-prepare visible)
              (chirp-timeline--render
               buffer title refresh visible :unfiltered all :kind kind :limit limit
               :anchor-id (if fresh first-new anchor-id)
               :exhausted-p (null next) :next-cursor next)
              (mapc #'chirp-restore-window-state states)
              (when-let* (first-new (window (chirp-buffer-window buffer)))
                (let ((pos (with-current-buffer buffer (point))))
                  (set-window-point window pos)
                  (set-window-start window pos)
                  (set-window-vscroll window 0))))
          (with-current-buffer buffer
            (setq-local chirp-timeline--unfiltered all
                        chirp--timeline-exhausted-p (null next)
                        chirp--timeline-next-cursor next)))
        (chirp-clear-status buffer)
        (message "%s" (chirp-timeline--refresh-message (length fresh)))))
     (t
      (setq to-prepare (chirp-timeline--filter-tweets kind tweets))
      (chirp-timeline--render
       buffer title refresh to-prepare :unfiltered tweets
       :kind kind
       :limit limit
       :anchor-id anchor-id
       :exhausted-p (and kind
                         (not next-cursor))
       :display-p (not background)
       :next-cursor next-cursor)
      (chirp-clear-status buffer)))
    (when to-prepare
      (chirp-render-prepare-tweets to-prepare buffer))))

(cl-defun chirp-timeline--open
    (kind &key limit anchor-id buffer loading-more refreshing cursor)
  "Open timeline KIND with LIMIT posts.

When ANCHOR-ID is non-nil, restore point to that entry after rendering.
When BUFFER is non-nil, render into that existing buffer.
When LOADING-MORE is non-nil, keep the current buffer visible while fetching.
When REFRESHING is non-nil, merge newer tweets at the top on success.  CURSOR
requests a specific pagination page."
  (let* ((buffer (or buffer (chirp-buffer)))
         (title (chirp-timeline--title kind))
         (limit (or limit chirp-default-max-results))
         (refresh-count (and refreshing
                             (or (and chirp-timeline-refresh-max-results
                                      (max 1 chirp-timeline-refresh-max-results))
                                 limit)))
         (fetch-count (cond
                       (loading-more
                        (max 1 chirp-timeline-load-more-step))
                       (refreshing
                        (min limit refresh-count))
                       (t
                        limit)))
         (refresh (chirp-timeline--refresh-function kind buffer))
         (previous-tweets (and (or refreshing loading-more)
                               (chirp-timeline--buffer-tweets buffer)))
         (previous-keys (when loading-more
                          (let ((keys (make-hash-table :test #'equal)))
                            (dolist (tweet (or (buffer-local-value 'chirp-timeline--unfiltered buffer)
                                               previous-tweets) keys)
                              (puthash (chirp-tweet-key tweet) t keys)))))
         (previous-next-cursor (and (or loading-more refreshing)
                                    (with-current-buffer buffer
                                      chirp--timeline-next-cursor)))
         (same-view (with-current-buffer buffer
                      (and (equal chirp--timeline-kind kind) chirp--timeline-limit)))
         (token (if (or loading-more refreshing)
                    (chirp-begin-request buffer)
                  (chirp-begin-background-request buffer title))))
    (cond
     (loading-more
      (chirp-set-status buffer "Loading older posts...")
      (message "Loading older posts..."))
     (refreshing
      (chirp-set-status buffer "Refreshing timeline...")
      (message "Refreshing timeline...")))
    (chirp-timeline--set-kind buffer kind)
    (let (visited)
      (cl-labels
          ((fetch (page)
             (push page visited)
             (pcase kind
               ('bookmarks (chirp-backend-bookmarks #'success #'failure fetch-count page))
               ((or 'home 'following)
                (chirp-backend-feed #'success (eq kind 'following) #'failure fetch-count page))
               (`(search ,query)
                (chirp-backend-search query #'success #'failure fetch-count page))
               (`(search ,query ,product)
                (chirp-backend-search query #'success #'failure fetch-count page product))
               (_ (funcall (pcase (car kind)
                             ('list #'chirp-backend-list)
                             ('likes #'chirp-backend-likes))
                           (cadr kind) #'success #'failure fetch-count page))))
           (success (tweets envelope)
             (when (chirp-request-current-p buffer token)
               (let ((next (chirp-backend-envelope-next-cursor envelope)))
                 (if (and loading-more next (< (length visited) 3)
                          (not (member next visited))
                          (not (seq-some (lambda (tweet)
                                           (not (gethash (chirp-tweet-key tweet) previous-keys)))
                                         tweets)))
                     (fetch next)
                   (chirp-timeline--handle-feed-success
                    buffer title refresh tweets
                    :kind kind
                    :limit limit
                    :anchor-id anchor-id
                    :loading-more loading-more
                    :refreshing refreshing
                    :previous-tweets previous-tweets
                    :background same-view
                    :previous-next-cursor previous-next-cursor
                    :envelope (unless (member next visited) envelope))))))
           (failure (reason)
             (when (chirp-request-current-p buffer token)
               (with-current-buffer buffer
                 (setq-local chirp--request-token nil))
               (if (or loading-more refreshing same-view)
                   (progn
                     (chirp-set-status buffer
                                       (format "%s · %s · %s retry"
                                               (if loading-more "Load more failed" "Refresh failed")
                                               (string-trim reason)
                                               (if loading-more "N" "g"))
                                       'error)
                     (message "%s" (replace-regexp-in-string "[\r\n]+" "  " reason)))
                 (chirp-show-error buffer title refresh reason))
               (chirp-timeline--set-kind buffer kind))))
        (fetch cursor)))))

(defun chirp-timeline-reload-primary ()
  "Reload open Home and Following feeds after an account relationship changes."
  (let ((session (chirp-x-session-key)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (memq chirp--timeline-kind '(home following))
                   chirp--timeline-limit
                   (equal chirp-view-session session))
          (chirp-timeline--open chirp--timeline-kind :buffer buffer
                                :limit chirp--timeline-limit
                                :anchor-id (chirp-capture-point-anchor)))))))

(defun chirp-timeline--open-primary (kind)
  "Revisit the persistent timeline for KIND, or load it."
  (let* ((session (chirp-x-session-key))
         (buffer (seq-find (lambda (buf)
                             (with-current-buffer buf
                               (and (eq chirp--timeline-kind kind)
                                    (equal chirp-view-session session))))
                           (buffer-list))))
    (if (and buffer (with-current-buffer buffer (or chirp--timeline-limit chirp--request-token)))
        (chirp-display-buffer buffer)
      (setq buffer (or buffer (chirp-buffer)))
      (chirp-timeline--open kind :buffer buffer))))

(defun chirp-timeline-open-home ()
  "Open the home timeline."
  (chirp-timeline--open-primary 'home))

(defun chirp-timeline-open-following ()
  "Open the following timeline."
  (interactive)
  (chirp-timeline--open-primary 'following))

(defun chirp-timeline--load-more (&optional anchor-id)
  "Load older posts and restore point to ANCHOR-ID when supplied."
  (cond
   (chirp--request-token
    (message "Timeline request in progress…"))
   ((or chirp--timeline-exhausted-p (null chirp--timeline-next-cursor))
    (chirp-set-status (current-buffer) "End of timeline · g refresh" 'info)
    (message "No older posts."))
   (t
    (chirp-timeline--open
     chirp--timeline-kind
     :limit (or chirp--timeline-limit chirp-default-max-results)
     :anchor-id (or anchor-id (chirp-capture-point-anchor))
     :buffer (current-buffer)
     :loading-more t
     :cursor chirp--timeline-next-cursor))))

(defun chirp-timeline-open-bookmarks (&optional buffer)
  "Open bookmarks in BUFFER."
  (interactive)
  (chirp-timeline--open 'bookmarks :buffer buffer))

(defun chirp-timeline-open-likes (&optional handle buffer)
  "Open liked tweets for HANDLE in BUFFER.

When HANDLE is nil, resolve the currently authenticated account first."
  (interactive)
  (if handle
      (chirp-timeline--open (list 'likes (string-remove-prefix "@" handle)) :buffer buffer)
    (chirp-backend-whoami
     (lambda (user _)
       (if-let* ((name (plist-get user :handle)))
           (chirp-timeline-open-likes name buffer)
         (message "X returned no account handle"))))))

(defun chirp-timeline--choose-list (lists owned id)
  "Choose from LISTS, restricting to OWNED lists or to ID when specified."
  (when owned
    (setq lists (seq-filter (lambda (item) (member "owned" (chirp-get item "sources"))) lists)))
  (cond
   (id (or (seq-find (lambda (item) (equal id (chirp-get item "id"))) lists)
           (user-error "You can only edit a list you own")))
   ((null lists) (user-error (if owned "You have no editable lists"
                               "You have no created or followed lists")))
   (t (let* ((choices (mapcar (lambda (item) (cons (chirp-timeline--list-candidate item) item))
                              lists))
             (choice (completing-read (format "List (%d): " (length lists)) choices nil t)))
        (cdr (assoc choice choices))))))

(defun chirp-timeline-select-list (callback &optional owned id)
  "Call CALLBACK with a selected list, restricting to OWNED lists if non-nil.
When ID is given, select that list directly.  Quitting cancels the interaction."
  (let* ((window (selected-window)) (origin (window-buffer window))
         (session (chirp-x-session-key)))
    (message "Loading lists…")
    (chirp-backend-lists
     (lambda (lists _)
       ;; Finish the network callback before entering a recursive minibuffer.
       (run-at-time
        0 nil
        (lambda ()
          (if (or (not (eq window (selected-window))) (not (eq origin (window-buffer window)))
                  (active-minibuffer-window) (not (equal session (chirp-x-session-key))))
              (message "Run the list command again in the original view.")
            (with-current-buffer origin
              (condition-case err
                  (let ((inhibit-quit nil))
                    (when-let* ((item (chirp-timeline--choose-list lists owned id)))
                      (funcall callback item)))
                (quit nil)
                (user-error (message "%s" (error-message-string err))))))))))))

(defun chirp-timeline-open-list (&optional list-target buffer)
  "Open LIST-TARGET in BUFFER, or choose a list you own or follow."
  (interactive)
  (if list-target
      (if (and (stringp list-target) (string-blank-p list-target)) (user-error "Enter a list ID or URL")
        (chirp-timeline--open (list 'list list-target nil) :buffer buffer))
    (chirp-timeline-select-list
     (lambda (item)
       (chirp-timeline--open (list 'list (chirp-get item "id") (chirp-get item "name"))
                             :buffer buffer)))))

(defun chirp-timeline-update-list-name (id name)
  "Update open views for list ID after changing its NAME."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (eq (car-safe chirp--timeline-kind) 'list)
                 (equal (chirp-backend-list-id (cadr chirp--timeline-kind)) id)
                 (equal chirp-view-session (chirp-x-session-key))
                 (not (equal (nth 2 chirp--timeline-kind) name)))
        (setq chirp--timeline-kind (list 'list id name))
        (chirp-timeline--open chirp--timeline-kind :buffer buffer :limit chirp--timeline-limit
                              :anchor-id (chirp-capture-point-anchor))))))

(defun chirp-timeline-open-search (query &optional buffer product)
  "Open search results for QUERY in BUFFER using optional PRODUCT ordering."
  (interactive (list (read-string "Search X: " nil 'chirp-search-history)))
  (let ((trimmed (string-trim query)))
    (when (string-empty-p trimmed)
      (user-error "Enter a search query"))
    (chirp-timeline--open
     (if (equal product "Latest")
         (list 'search trimmed "Latest")
       (list 'search trimmed))
     :buffer buffer)))

(defun chirp-toggle-home-following ()
  "Toggle between primary Chirp subviews.

On Home/Following, switch between the two timelines.  In search buffers,
toggle between Top and Latest results.  Cycle profile tabs in a profile
buffer and All, Verified, and Mentions in Notifications."
  (interactive)
  (cond
   ((functionp chirp--profile-switch-mode-function)
    (funcall chirp--profile-switch-mode-function :next))
   (t
    (pcase chirp--timeline-kind
      (`(notifications ,tab)
       (chirp-notifications-open (current-buffer)
                                 (pcase tab ("All" "Verified") ("Verified" "Mentions") (_ "All"))))
      ('home
       (chirp-timeline--open
        'following
        :limit chirp-default-max-results
        :buffer (current-buffer)))
      ('following
       (chirp-timeline--open
        'home
        :limit chirp-default-max-results
        :buffer (current-buffer)))
      (`(search ,query)
       (chirp-timeline--open
        (list 'search query "Latest")
        :limit chirp-default-max-results
        :buffer (current-buffer)))
      (`(search ,query ,product)
       (chirp-timeline--open
        (if (equal product "Latest")
            (list 'search query)
          (list 'search query "Latest"))
        :limit chirp-default-max-results
        :buffer (current-buffer)))
      (_
       (user-error "Current view does not support TAB switching"))))))

(provide 'chirp-timeline)

;;; chirp-timeline.el ends here
