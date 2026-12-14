;;; chirp-timeline.el --- Timeline views for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Fetch, merge, paginate, refresh, and render Chirp timeline views.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'chirp-core)
(require 'chirp-backend)
(require 'chirp-render)
(require 'chirp-profile)
(require 'chirp-spam-rules)
(require 'chirp-x)

(defcustom chirp-timeline-prefetch-interval 180
  "Seconds between prefetches for the focused timeline, or nil to disable."
  :type '(choice (const :tag "Disabled" nil) (natnum :tag "Seconds"))
  :group 'chirp)

(cl-defstruct chirp-timeline--preview key page waiter)
(defvar-local chirp-timeline--preview nil)
(defvar-local chirp-timeline--prefetch-after 0)
(defvar chirp-timeline--idle-timer nil
  "Pending idle timer and its (WINDOW BUFFER SESSION) target.")

(defvar-local chirp-timeline--unfiltered nil
  "Loaded posts before local rules, including posts hidden on older pages.")

(defun chirp-timeline--reset-view-state ()
  "Clear `chirp-timeline--unfiltered' when replacing the current view."
  (setq-local chirp-timeline--unfiltered nil))

(add-hook 'chirp--reset-view-hook #'chirp-timeline--reset-view-state)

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
    (`(topic ,_ ,name) (format "Topic: %s" name))
    (`(community ,_ ,name) (format "Community: %s" name))
    (`(likes ,handle) (format "Liked: @%s" handle))
    (`(list ,item) (format "List: %s" (chirp-get item "name" "id")))
    (`(list ,id ,name) (format "List: %s" (or name id)))
    (_ "Timeline")))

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
Return (ALL VISIBLE FRESH) in feed order.  On For You, prepend additions
and preserve the order of previously loaded posts."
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
               (head (if (eq kind 'home) added fetched))
               (all (cl-loop for tweet in (append head current)
                             for key = (chirp-tweet-key tweet)
                             for post = (gethash key posts)
                             when post collect post and do (remhash key posts))))
          (list all (seq-filter #'visible-p all) fresh))))))

(declare-function chirp-edit-list "chirp-actions" (&optional id))

(defun chirp-timeline-list-action (action &optional item)
  "Open list ACTION for ITEM or the current list."
  (let* ((item (or item (cadr chirp--timeline-kind)))
         (id (chirp-get item "id")))
    (if (eq action 'edit)
        (chirp-edit-list id)
      (chirp-visit-view (list action id)
                        (lambda (buffer) (chirp-profile-open-user-list action id buffer item))))))

(defun chirp-timeline--insert-list-header (kind)
  "Insert the name and actions for list timeline KIND."
  (let ((start (point)) (item (cadr kind)))
    (insert (propertize (chirp-get item "name" "id") 'face 'bold))
    (when (equal (chirp-get item "mode") "private")
      (insert (propertize "  Private" 'face 'chirp-meta-face)))
    (insert "\n")
    (pcase-dolist (`(,action ,label ,field)
                   '((members "Members" "memberCount") (subscribers "Followers" "subscriberCount")
                     (edit "Edit list" nil)))
      (when (or field (member "owned" (chirp-get item "sources")))
        (unless (eq action 'members) (insert (propertize " · " 'face 'chirp-meta-face)))
        (insert (propertize (if-let* ((count (and field (chirp-get item field))))
                                (format "%s %s" count label) label)
                            'chirp-list-action action 'pointer 'hand 'mouse-face 'highlight))))
    (insert "\n\n")
    (put-text-property start (point) 'chirp-list-header t)))

(cl-defun chirp-timeline--render
    (buffer title refresh tweets
            &key kind limit anchor-id exhausted-p display-p next-cursor append-after
            (unfiltered tweets))
  "Render TWEETS into BUFFER with TITLE and REFRESH metadata.

KIND and LIMIT describe the timeline.  ANCHOR-ID restores point.  EXHAUSTED-P,
DISPLAY-P, and NEXT-CURSOR control pagination and presentation.  APPEND-AFTER
is the tail of TWEETS starting with the last previously rendered tweet.
UNFILTERED includes loaded posts hidden by local rules."
  (when (eq (car-safe kind) 'list) (setq title (chirp-timeline--title kind)))
  (pcase-let* ((collection (chirp-collection-state-key kind))
               (`(,visible . ,valid-append)
                (chirp-prune-append-tail tweets append-after collection buffer)))
    (setq append-after valid-append
          unfiltered (if (eq unfiltered tweets) visible (chirp-remaining-posts unfiltered))
          tweets visible))
  (let ((insert-posts (if (memq kind '(home following))
                          #'chirp-render-insert-feed
                        #'chirp-render-insert-tweet-list)))
    (if append-after
        (chirp-render-append-tweet-list buffer append-after insert-posts)
      (chirp-render-into-buffer
       buffer title refresh
       (lambda ()
         (when (eq (car-safe kind) 'list) (chirp-timeline--insert-list-header kind))
         (if tweets
             (funcall insert-posts tweets)
           (chirp-render-insert-empty
            (pcase kind
              ('bookmarks "No saved bookmarks.  x actions · g refresh")
              (_ "No posts returned.  x actions · g refresh"))))))))
  (with-current-buffer buffer
    (setq chirp--timeline-kind kind
          chirp--timeline-limit limit
          chirp--timeline-next-cursor next-cursor
          chirp--timeline-load-more-function (and kind #'chirp-timeline--load-more)
          chirp--timeline-exhausted-p exhausted-p
          chirp--cycle-subview-function
          (pcase kind
            (`(search ,query . ,order)
             (lambda ()
               (chirp-timeline-open-search
                query (unless (chirp--menu-view-p) (current-buffer))
                (unless (equal order '("Latest")) "Latest"))))))
    (when (and (chirp-timeline--feed-p kind)
               (not (memq #'chirp-timeline--schedule-prefetch post-command-hook)))
      (add-hook 'post-command-hook #'chirp-timeline--schedule-prefetch nil t)
      (add-hook 'window-selection-change-functions #'chirp-timeline--schedule-prefetch nil t)
      (add-hook 'window-buffer-change-functions #'chirp-timeline--schedule-prefetch nil t)
      (add-function :after after-focus-change-function #'chirp-timeline--schedule-prefetch))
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
    (chirp-display-buffer buffer t)))

(defun chirp-timeline--filtered-kind-p (kind)
  "Return non-nil when content mutes apply to timeline KIND."
  (or (memq kind '(home following)) (memq (car-safe kind) '(search list topic community))))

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
                   (`(,page . ,continuation)
                    (chirp-backend-refreshed-page tweets next-cursor (and home previous-next-cursor)))
                   (next (if (and loaded (not home)) previous-next-cursor continuation))
                   (`(,all ,visible ,fresh) (chirp-timeline--merge-refreshed-tweets kind loaded page)))
        (if (not (equal previous-tweets visible))
            (let ((states (and home (null fresh)
                               (mapcar #'chirp-capture-window-state
                                       (get-buffer-window-list buffer nil t))))
                  (first-new (and home fresh (list :entry-id (chirp-tweet-key (car fresh)))))
                  (by-key (make-hash-table :test #'equal :size (max 16 (length previous-tweets)))))
              (dolist (tweet previous-tweets)
                (when-let* ((key (chirp-tweet-key tweet))) (puthash key tweet by-key)))
              (setq to-prepare (cl-loop for tweet in visible for key = (chirp-tweet-key tweet)
                                        unless (and key (equal tweet (gethash key by-key)))
                                        collect tweet))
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
        (let ((n (length fresh)))
          (message "%s" (if (zerop n) "No new posts." (format "%d new post%s." n (if (= n 1) "" "s")))))))
     (t
      (setq to-prepare (chirp-timeline--filter-tweets kind tweets))
      (chirp-timeline--render
       buffer title refresh to-prepare :unfiltered tweets
       :kind kind :limit limit :anchor-id anchor-id
       :exhausted-p (and kind (not next-cursor))
       :display-p (not background) :next-cursor next-cursor)
      (chirp-clear-status buffer)))
    (when to-prepare
      (chirp-render-prepare-tweets to-prepare buffer))))

(defun chirp-timeline--fetch (kind fetch-count page success failure)
  "Fetch KIND with FETCH-COUNT and PAGE, calling SUCCESS or FAILURE."
  (pcase kind
    ('bookmarks (chirp-backend-bookmarks success failure fetch-count page))
    ((or 'home 'following)
     (chirp-backend-feed success (eq kind 'following) failure fetch-count page))
    (`(topic ,tag ,_)
     (chirp-backend-feed success nil failure fetch-count page tag))
    (`(search ,query)
     (chirp-backend-search query success failure fetch-count page))
    (`(search ,query ,product)
     (chirp-backend-search query success failure fetch-count page product))
    (`(list ,item) (chirp-backend-list (chirp-get item "id") success failure fetch-count page))
    (_ (funcall (pcase (car kind)
                  ('community #'chirp-backend-community)
                  ('likes #'chirp-backend-likes))
                (cadr kind) success failure fetch-count page))))

(defun chirp-timeline--feed-p (kind)
  "Return non-nil if KIND is a timeline eligible for prefetch."
  (or (memq kind '(home following)) (memq (car-safe kind) '(topic list community))))

(defun chirp-timeline--head-count (kind limit)
  "Return the manual refresh count for KIND with view LIMIT."
  (if (and (memq kind '(home following)) chirp-timeline-refresh-max-results)
      (min limit (max 1 chirp-timeline-refresh-max-results))
    limit))

(defun chirp-timeline--prefetch-due-p ()
  "Return non-nil if the current feed may prefetch a head page."
  (and chirp-timeline-prefetch-interval chirp--timeline-limit chirp-view-session
       (chirp-timeline--feed-p chirp--timeline-kind)
       (not chirp--request-token)
       (null chirp-timeline--preview)
       (>= (float-time) chirp-timeline--prefetch-after)))

(defun chirp-timeline--schedule-prefetch (&rest _)
  "Schedule one idle check for the selected timeline."
  (let* ((window (selected-window))
         (target (with-current-buffer (window-buffer window)
                   (when (and (eq t (frame-focus-state)) (chirp-timeline--prefetch-due-p))
                     (list window (current-buffer) chirp-view-session)))))
    (unless (equal target (cdr chirp-timeline--idle-timer))
      (when chirp-timeline--idle-timer (cancel-timer (car chirp-timeline--idle-timer)))
      (setq chirp-timeline--idle-timer
            (when target
              (cons (apply #'run-with-idle-timer (+ 2 (float-time (or (current-idle-time) 0)))
                           nil #'chirp-timeline--prefetch target)
                    target))))))

(defun chirp-timeline--prefetch (window buffer session)
  "Fetch the first page if WINDOW, BUFFER, and SESSION still match."
  (setq chirp-timeline--idle-timer nil)
  (when (and (eq window (selected-window)) (eq buffer (window-buffer window))
             (eq t (frame-focus-state)) (not (active-minibuffer-window)))
    (with-current-buffer buffer
      (when (and (chirp-timeline--prefetch-due-p) (equal session chirp-view-session)
                 (equal session (chirp-x-session-key)))
        (let* ((kind chirp--timeline-kind)
               (count (chirp-timeline--head-count kind chirp--timeline-limit))
               (preview (make-chirp-timeline--preview :key (list session kind count))))
          (setq chirp-timeline--preview preview)
          (chirp-timeline--fetch
           kind count nil
           (lambda (tweets envelope)
             (chirp-timeline--finish-prefetch buffer preview t (list tweets envelope)))
           (lambda (reason)
             (chirp-timeline--finish-prefetch buffer preview nil (list reason)))))))))

(defun chirp-timeline--finish-prefetch (buffer preview success args)
  "Finish BUFFER's PREVIEW with SUCCESS and backend callback ARGS."
  (when (and (buffer-live-p buffer)
             (eq preview (buffer-local-value 'chirp-timeline--preview buffer)))
    (with-current-buffer buffer
      (let ((waiter (chirp-timeline--preview-waiter preview)))
        (unless (equal (car (chirp-timeline--preview-key preview)) (chirp-x-session-key))
          (setq success nil args '("Account changed during refresh")))
        (setq chirp-timeline--prefetch-after
              (+ (float-time) (if success (or chirp-timeline-prefetch-interval 0) 900)))
        (if (and success (not waiter))
            (setf (chirp-timeline--preview-page preview) args)
          (setq chirp-timeline--preview nil)
          (when waiter (apply (if success (car waiter) (cdr waiter)) args)))))))

(cl-defun chirp-timeline--open
    (kind &key limit anchor-id buffer loading-more refreshing cursor manual)
  "Open timeline KIND with LIMIT posts.

When ANCHOR-ID is non-nil, restore point to that entry after rendering.
When BUFFER is non-nil, render into that existing buffer.
When LOADING-MORE is non-nil, keep the current buffer visible while fetching.
When REFRESHING is non-nil, merge newer tweets at the top on success.  CURSOR
requests a specific pagination page.  MANUAL allows reuse of a prefetched head."
  (let* ((buffer (or buffer (chirp-buffer)))
         (title (chirp-timeline--title kind))
         (limit (or limit chirp-default-max-results))
         (fetch-count (cond (loading-more (max 1 chirp-timeline-load-more-step))
                            (refreshing (chirp-timeline--head-count kind limit))
                            (t limit)))
         (refresh (lambda ()
                    (chirp-timeline--open
                     kind :limit (or chirp--timeline-limit chirp-default-max-results)
                     :anchor-id (chirp-capture-point-anchor) :buffer buffer :manual t
                     :refreshing (and chirp--timeline-limit (memq kind '(home following))
                                      (equal chirp-view-session (chirp-x-session-key))))))
         (previous-tweets (and (or refreshing loading-more)
                               (chirp-timeline--buffer-tweets buffer)))
         (previous-keys (when loading-more
                          (let ((keys (make-hash-table :test #'equal)))
                            (dolist (tweet (or (buffer-local-value 'chirp-timeline--unfiltered buffer)
                                               previous-tweets) keys)
                              (puthash (chirp-tweet-key tweet) t keys)))))
         (previous-next-cursor (and (or loading-more refreshing)
                                    (buffer-local-value 'chirp--timeline-next-cursor buffer)))
         (same-view (with-current-buffer buffer
                      (and (equal chirp--timeline-kind kind) chirp--timeline-limit)))
         (token (if (or loading-more refreshing)
                    (chirp-begin-request buffer)
                  (chirp-begin-background-request buffer title))))
    (when (and manual refreshing)
      (when-let* ((window (get-buffer-window buffer)))
        (chirp-media-map-visible-entries
         window
         (lambda (args keys)
           (when (and args (seq-some (lambda (key) (and (stringp key) (file-name-absolute-p key)))
                                     keys))
             (chirp-media-prefetch-tweet (car args) buffer))))))
    (cond
     (loading-more
      (chirp-set-status buffer "Loading older posts...")
      (message "Loading older posts..."))
     (refreshing
      (chirp-set-status buffer "Refreshing timeline...")
      (message "Refreshing timeline...")))
    (with-current-buffer buffer (setq-local chirp--timeline-kind kind))
    (let (visited)
      (cl-labels
          ((fetch (page)
             (push page visited)
             (chirp-timeline--fetch kind fetch-count page #'success #'failure))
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
                    :kind kind :limit limit :anchor-id anchor-id
                    :loading-more loading-more :refreshing refreshing
                    :previous-tweets previous-tweets :background same-view
                    :previous-next-cursor previous-next-cursor
                    :envelope (unless (member next visited) envelope))
                   (unless loading-more
                     (with-current-buffer buffer
                       (setq chirp-timeline--prefetch-after
                             (+ (float-time) (or chirp-timeline-prefetch-interval 0)))))))))
           (failure (reason)
             (when (chirp-request-current-p buffer token)
               (with-current-buffer buffer (setq-local chirp--request-token nil))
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
               (with-current-buffer buffer (setq-local chirp--timeline-kind kind)))))
        (with-current-buffer buffer
          (let ((preview chirp-timeline--preview))
            (if (and manual preview chirp-timeline-prefetch-interval
                     (equal (chirp-timeline--preview-key preview)
                            (list (chirp-x-session-key) kind fetch-count))
                     (or (not (chirp-timeline--preview-page preview))
                         (< (float-time) chirp-timeline--prefetch-after)))
                (if-let* ((page (chirp-timeline--preview-page preview)))
                    (progn (setq chirp-timeline--preview nil) (apply #'success page))
                  (setf (chirp-timeline--preview-waiter preview) (cons #'success #'failure)))
              (unless loading-more
                (setq chirp-timeline--preview nil
                      chirp-timeline--prefetch-after (+ (float-time) (or chirp-timeline-prefetch-interval 0))))
              (fetch cursor))))))))

(defun chirp-timeline-reload-primary ()
  "Reload open Home and Following feeds after a relationship update."
  (let ((session (chirp-x-session-key)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (memq chirp--timeline-kind '(home following))
                   chirp--timeline-limit
                   (equal chirp-view-session session))
          (chirp-timeline--open chirp--timeline-kind :buffer buffer
                                :limit chirp--timeline-limit
                                :anchor-id (chirp-capture-point-anchor)))))))

(defun chirp-timeline--visit (kind &optional buffer)
  "Visit timeline KIND, or explicitly reload it in BUFFER."
  (let* ((listp (eq (car-safe kind) 'list))
         (resolve (and listp (stringp (cadr kind))))
         (id (when listp (if resolve (chirp-backend-list-id (cadr kind)) (chirp-get (cadr kind) "id")))))
    (when resolve
      (setq kind (list 'list `(("id" . ,id) ("name" . ,(or (nth 2 kind) id))))))
    (cl-flet ((open (view)
                (chirp-timeline--open kind :buffer view)
                (when resolve
                  (let ((session (chirp-x-session-key)) (initial (copy-tree (cadr kind))))
                    (chirp-backend-list-info
                     id (lambda (info)
                          (when (and (buffer-live-p view) (equal session (chirp-x-session-key))
                                     (eq kind (buffer-local-value 'chirp--timeline-kind view)))
                            ;; A write may have completed while metadata was in flight.
                            (chirp-timeline-update-list id (append (seq-difference (cadr kind) initial) info))))
                     #'ignore)))))
      (if buffer (open buffer)
        (chirp-visit-view (cond (listp (list 'list id))
                               ((memq (car-safe kind) '(topic community)) (butlast kind))
                               (t kind))
                         #'open)))))

(defvar chirp-timeline--pin-request nil
  "Latest timeline picker token, or the symbol `saving' during an update.")

(defun chirp-timeline-reset-session ()
  "Clear per-session timeline picker state."
  (setq chirp-timeline--pin-request nil))

(defun chirp-timeline--choose (kinds adding)
  "Choose from ordered KINDS, prompting to add a timeline when ADDING."
  (let* ((names (mapcar (lambda (kind) (if (consp kind) (nth 2 kind)
                                         (chirp-timeline--title kind))) kinds))
         (choices (cl-mapcar (lambda (name kind)
                               (cons (if (and (consp kind) (> (cl-count name names :test #'equal) 1))
                                         (format "%s [%s %s]" name (car kind) (cadr kind))
                                       name)
                                     kind))
                             names kinds))
         (table (lambda (string pred action)
                  (if (eq action 'metadata)
                      `(metadata
                        (display-sort-function . identity)
                        (cycle-sort-function . identity)
                        (group-function
                         . ,(lambda (name transform)
                              (if transform name
                                (let ((kind (cdr (assoc name choices))))
                                  (if (consp kind)
                                      (capitalize (symbol-name (car kind)))
                                    "Home"))))))
                    (complete-with-action action choices string pred)))))
    (unless choices (user-error "No timelines available to add"))
    (cdr (assoc (completing-read (if adding "Add timeline: " "Switch timeline: ")
                                 table nil t) choices))))

(defun chirp-timeline--picker-callback (choose)
  "Defer CHOOSE to the next event loop if its window and session are still active."
  (let* ((window (selected-window))
         (origin (window-buffer window))
         (session (chirp-x-session-key)))
    (lambda (&rest args)
      (chirp-defer-in-view
       (lambda () (apply choose args))
       :window window :buffer origin :session session
       :on-inactive (lambda () (message "Run the command again in the original view."))))))

(defun chirp-timeline-pick (adding)
  "Switch to a timeline, or choose a timeline to pin when ADDING."
  (when (eq chirp-timeline--pin-request 'saving)
    (user-error "Timeline update in progress"))
  (let ((request (setq chirp-timeline--pin-request (gensym)))
        (session (chirp-x-session-key)))
    (chirp-backend-timeline-menu
     adding
     (chirp-timeline--picker-callback
      (lambda (pins available)
        (when (eq request chirp-timeline--pin-request)
          (let* ((choices (if adding
                              (seq-remove (lambda (kind) (cl-find (butlast kind) pins
                                                                  :key #'butlast :test #'equal))
                                          available)
                            (append '(home following) pins)))
                 (kind (chirp-timeline--choose choices adding)))
            (when (and kind (eq request chirp-timeline--pin-request)
                       (equal session (chirp-x-session-key)))
              (if (not adding)
                  (chirp-timeline--visit kind)
                (setq chirp-timeline--pin-request 'saving)
                (chirp-backend-save-pins
                 (append pins (list kind))
                 (lambda (confirmed)
                   (setq chirp-timeline--pin-request nil)
                   (message (if (cl-find (butlast kind) confirmed :key #'butlast :test #'equal)
                                "Added %s" "X did not add %s")
                            (chirp-timeline--title kind)))
                 (lambda (reason)
                   (setq chirp-timeline--pin-request nil)
                   (message "%s" reason))))))))))))

(defun chirp-timeline-open-home ()
  "Open the home timeline."
  (chirp-timeline--visit 'home))

(defun chirp-timeline-open-following ()
  "Open the following timeline."
  (interactive)
  (chirp-timeline--visit 'following))

(defun chirp-timeline--load-more (&optional anchor-id)
  "Load older posts and restore point to ANCHOR-ID when supplied."
  (cond
   (chirp--request-token (message "Timeline request in progress…"))
   ((or chirp--timeline-exhausted-p (null chirp--timeline-next-cursor))
    (chirp-set-status (current-buffer) "End of timeline · g refresh" 'info)
    (message "No older posts."))
   (t
    (chirp-timeline--open
     chirp--timeline-kind
     :limit (or chirp--timeline-limit chirp-default-max-results)
     :anchor-id (or anchor-id (chirp-capture-point-anchor))
     :buffer (current-buffer) :loading-more t :cursor chirp--timeline-next-cursor))))

(defun chirp-timeline-open-bookmarks (&optional buffer)
  "Open bookmarks in BUFFER."
  (interactive)
  (chirp-timeline--visit 'bookmarks buffer))

(defun chirp-timeline-open-likes (&optional handle buffer)
  "Open liked tweets for HANDLE in BUFFER.

When HANDLE is nil, resolve the currently authenticated account first."
  (interactive)
  (cond
   (handle (chirp-timeline--visit (list 'likes (string-remove-prefix "@" handle)) buffer))
   (buffer (chirp-open-own-profile-view buffer #'chirp-timeline-open-likes))
   (t (chirp-visit-view 'likes (lambda (view) (chirp-timeline-open-likes nil view))))))

(defun chirp-timeline-select-list (callback &optional owned id)
  "Call CALLBACK with a selected list, restricting to OWNED lists if non-nil.
When ID is given, select that list directly.  Quitting cancels the interaction."
  (message "Loading lists…")
  (chirp-backend-lists
   (chirp-timeline--picker-callback
    (lambda (lists _)
      (with-current-buffer (window-buffer (selected-window))
        (when owned
          (setq lists (seq-filter (lambda (item) (member "owned" (chirp-get item "sources"))) lists)))
        (when-let*
            ((item
              (cond
               (id (or (seq-find (lambda (i) (equal id (chirp-get i "id"))) lists)
                       (user-error "You can only edit a list you own")))
               ((null lists) (user-error (if owned "You have no editable lists"
                                           "You have no created or followed lists")))
               (t (let ((choices
                         (mapcar
                          (lambda (i)
                            (let* ((name (chirp-get i "name" "id"))
                                   (owner (chirp-get-in i '("owner" "screenName")))
                                   (mode (chirp-get i "mode"))
                                   (sources (chirp-get i "sources"))
                                   (parts (delq nil (list (and owner (format "@%s" owner))
                                                          (and mode (not (string-empty-p mode)) mode)
                                                          (and sources (string-join sources ", "))
                                                          (chirp-get i "id")))))
                              (cons (if parts (format "%s (%s)" name (string-join parts " · ")) name) i)))
                          lists)))
                    (cdr (assoc (completing-read (format "List (%d): " (length lists)) choices nil t)
                                choices)))))))
          (funcall callback item)))))))

(defun chirp-timeline-open-list (&optional list-target buffer)
  "Open LIST-TARGET in BUFFER, or choose a list you own or follow."
  (interactive)
  (if list-target
      (if (and (stringp list-target) (string-blank-p list-target)) (user-error "Enter a list ID or URL")
        (chirp-timeline--visit (list 'list list-target nil) buffer))
    (chirp-timeline-select-list
     (lambda (item)
       (chirp-timeline--visit (list 'list item) buffer)))))

(defun chirp-timeline-update-list (id data &optional membership)
  "Update open views for list ID from DATA.
MEMBERSHIP is the removed handle, or t when a member was added."
  (setq data (chirp-backend-list-fields data))
  (chirp-map-session-views
   (chirp-x-session-key)
   (lambda (buffer)
     (when-let* (((memq (car-safe chirp--timeline-kind) '(list members subscribers)))
                 (item (cadr chirp--timeline-kind))
                 ((equal (chirp-get item "id") id)))
       (dolist (field data)
         (if-let* ((cell (assoc (car field) item)))
             (setcdr cell (cdr field))
           (nconc item (list (copy-tree field)))))
       (setq chirp--view-title
             (if (eq (car chirp--timeline-kind) 'list)
                 (chirp-timeline--title chirp--timeline-kind)
               (chirp-profile-user-list-title (car chirp--timeline-kind) (chirp-get item "name" "id"))))
       (when (and membership chirp-timeline--preview)
         (let ((waiting (chirp-timeline--preview-waiter chirp-timeline--preview)))
           (setq chirp-timeline--preview nil)
           (when waiting (chirp-refresh))))
       (chirp--apply-buffer-name buffer chirp--view-title)
       (when (and membership (eq (car chirp--timeline-kind) 'members))
         (if (and (stringp membership) chirp--remove-row-function)
             (funcall chirp--remove-row-function (downcase membership))
           (chirp-refresh)))
       (when (get-text-property (point-min) 'chirp-list-header)
         (let ((inhibit-read-only t))
           (save-excursion
             (goto-char (point-min))
             (delete-region (point) (next-single-property-change (point) 'chirp-list-header nil (point-max)))
             (chirp-timeline--insert-list-header chirp--timeline-kind))))))))

(defun chirp-timeline-open-search (query &optional buffer product)
  "Open search results for QUERY in BUFFER using optional PRODUCT ordering."
  (interactive (list (read-string "Search X: " nil 'chirp-search-history)))
  (let ((trimmed (string-trim query)))
    (when (string-empty-p trimmed)
      (user-error "Enter a search query"))
    (chirp-timeline--visit
     (if (equal product "Latest")
         (list 'search trimmed "Latest")
       (list 'search trimmed))
     buffer)))

(provide 'chirp-timeline)

;;; chirp-timeline.el ends here
