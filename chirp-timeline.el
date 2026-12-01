;;; chirp-timeline.el --- Timeline views for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Fetch, merge, paginate, refresh, and render Chirp timeline views.

;;; Code:

(require 'cl-lib)
(require 'chirp-core)
(require 'chirp-backend)
(require 'chirp-render)
(require 'chirp-notifications)
(require 'chirp-spam-rules)
(require 'chirp-x)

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
    (`(topic ,_ ,name) (format "Topic: %s" name))
    (`(community ,_ ,name) (format "Community: %s" name))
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
     :refreshing (and chirp--timeline-limit (memq kind '(home following))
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
  (let* ((collection (chirp-collection-state-key kind))
         (visible (chirp-remaining-posts tweets collection
                                         (buffer-local-value 'chirp-view-session buffer))))
    (when (and append-after (not (eq visible tweets)))
      (setq append-after (memq (car append-after) visible)))
    (setq unfiltered (if (eq unfiltered tweets) visible (chirp-remaining-posts unfiltered))
          tweets visible))
  (if append-after
      (chirp-render-append-tweet-list buffer append-after)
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
               (`(topic ,tag ,_)
                (chirp-backend-feed #'success nil #'failure fetch-count page tag))
               (`(search ,query)
                (chirp-backend-search query #'success #'failure fetch-count page))
               (`(search ,query ,product)
                (chirp-backend-search query #'success #'failure fetch-count page product))
               (_ (funcall (pcase (car kind)
                             ('list #'chirp-backend-list)
                             ('community #'chirp-backend-community)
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

(defun chirp-timeline--visit (kind &optional buffer)
  "Visit timeline KIND, or explicitly reload it in BUFFER."
  (if buffer
      (chirp-timeline--open kind :buffer buffer)
    (chirp-visit-view (pcase (car-safe kind)
                        ('list (list 'list (chirp-backend-list-id (cadr kind))))
                        ((or 'topic 'community) (butlast kind))
                        (_ kind))
                      (lambda (view) (chirp-timeline--open kind :buffer view)))))

(defvar chirp-timeline--pin-request nil
  "Latest timeline picker token, or the symbol `saving' during an update.")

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

(defun chirp-timeline--add-pin (pins kind)
  "Append KIND to PINS and report whether X confirmed the addition."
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
     (message "%s" reason))))

(defun chirp-timeline--picker-callback (choose)
  "Defer CHOOSE to the next event loop if its window and session are still active."
  (let* ((window (selected-window)) (origin (window-buffer window))
         (session (chirp-x-session-key)))
    (lambda (&rest args)
      (run-at-time
       0 nil
       (lambda ()
         (if (and (eq window (selected-window)) (eq origin (window-buffer window))
                  (equal session (chirp-x-session-key)) (not (active-minibuffer-window)))
             (condition-case err
                 (let ((inhibit-quit nil)) (apply choose args))
               (quit nil)
               (user-error (message "%s" (error-message-string err))))
           (message "Run the command again in the original view.")))))))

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
              (if adding (chirp-timeline--add-pin pins kind)
                (chirp-timeline--visit kind))))))))))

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
  (chirp-timeline--visit 'bookmarks buffer))

(defun chirp-timeline-open-likes (&optional handle buffer)
  "Open liked tweets for HANDLE in BUFFER.

When HANDLE is nil, resolve the currently authenticated account first."
  (interactive)
  (cond
   (handle (chirp-timeline--visit (list 'likes (string-remove-prefix "@" handle)) buffer))
   (buffer (chirp-open-own-profile-view buffer #'chirp-timeline-open-likes))
   (t (chirp-visit-view 'likes (lambda (view) (chirp-timeline-open-likes nil view))))))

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
  (message "Loading lists…")
  (chirp-backend-lists
   (chirp-timeline--picker-callback
    (lambda (lists _)
      (with-current-buffer (window-buffer (selected-window))
        (when-let* ((item (chirp-timeline--choose-list lists owned id)))
          (funcall callback item)))))))

(defun chirp-timeline-open-list (&optional list-target buffer)
  "Open LIST-TARGET in BUFFER, or choose a list you own or follow."
  (interactive)
  (if list-target
      (if (and (stringp list-target) (string-blank-p list-target)) (user-error "Enter a list ID or URL")
        (chirp-timeline--visit (list 'list list-target nil) buffer))
    (chirp-timeline-select-list
     (lambda (item)
       (chirp-timeline--visit (list 'list (chirp-get item "id") (chirp-get item "name")) buffer)))))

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
    (chirp-timeline--visit
     (if (equal product "Latest")
         (list 'search trimmed "Latest")
       (list 'search trimmed))
     buffer)))

(defun chirp-subview-tab-p ()
  "Return non-nil when the current view supports cycling subview tabs."
  (or (functionp chirp--profile-switch-mode-function)
      (memq (car-safe chirp--timeline-kind) '(notifications search))))

(defun chirp-cycle-subview ()
  "Cycle tabs in Profile, Notifications, or Top/Latest Search views."
  (interactive)
  (cond
   ((functionp chirp--profile-switch-mode-function)
    (funcall chirp--profile-switch-mode-function :next))
   (t
    (pcase chirp--timeline-kind
      (`(notifications ,tab)
       (chirp-notifications-open (unless chirp--menu-view (current-buffer))
                                 (pcase tab ("All" "Verified") ("Verified" "Mentions") (_ "All"))))
      (`(search ,query . ,order)
       (chirp-timeline-open-search query (unless chirp--menu-view (current-buffer))
                                   (unless (equal order '("Latest")) "Latest")))
      (_
       (user-error "Current view has no subview tabs"))))))

(defun chirp-toggle-home-following ()
  "Toggle between primary Chirp subviews.

On home, list, community and topic feeds, choose a timeline.
In search buffers, toggle between Top and Latest results.
In profiles and Notifications, cycle through the available tabs."
  (interactive)
  (if (chirp-subview-tab-p)
      (chirp-cycle-subview)
    (pcase chirp--timeline-kind
      ((or 'home 'following `(,(or 'list 'topic 'community) . ,_))
       (chirp-timeline-pick nil))
      (_
       (user-error "Current view does not support TAB switching")))))

(provide 'chirp-timeline)

;;; chirp-timeline.el ends here
