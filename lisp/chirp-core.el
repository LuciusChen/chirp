;;; chirp-core.el --- Shared state and utilities for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Shared customization, normalized tweet data, buffer state, and navigation
;; utilities used by Chirp's view modules.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'browse-url)
(require 'warnings)

(declare-function chirp-backend-envelope-next-cursor "chirp-backend" (envelope))
(declare-function chirp-backend-tweet "chirp-backend" (tweet-id callback &optional errback))
(declare-function chirp-profile-open "chirp-profile" (handle &optional buffer mode))
(declare-function chirp-profile-followers "chirp" (handle))
(declare-function chirp-profile-following-users "chirp" (handle))
(declare-function chirp-thread-open "chirp-thread" (tweet-or-url &optional focus-id buffer))
(declare-function chirp-thread-add-spam-rule "chirp-thread" (&optional authorp))
(declare-function chirp-dispatch "chirp-actions" ())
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
(declare-function chirp-toggle-home-following "chirp-timeline" ())
(declare-function chirp-media-playback-url "chirp-media" (media))
(declare-function chirp-search "chirp" (query))
(declare-function chirp-media-at-point "chirp-media" ())
(declare-function chirp-media-open "chirp-media" (media-list index &optional title buffer))
(declare-function chirp-media-open-at-point "chirp-media" ())
(declare-function chirp-media-download-at-point "chirp-media" ())
(declare-function chirp-media-prefetch-tweet "chirp-media" (tweet buffer))

(defgroup chirp nil
  "Browse X/Twitter from Emacs."
  :group 'applications)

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

This applies to lightweight redraws triggered by async media, link-card, and
quoted-tweet enrichment.  Using an idle timer keeps cursor and mouse movement
smoother while background data arrives."
  :type 'number
  :group 'chirp)

(defcustom chirp-timeline-load-more-step 20
  "Number of additional posts fetched when loading more timeline items."
  :type 'integer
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

(defvar-local chirp--rerender-function nil
  "Function used to redraw the current Chirp view without refetching data.")

(defvar-local chirp--expanded-tweet-ids nil
  "Hash table of tweet ids expanded inline in the current Chirp buffer.")

(defvar-local chirp--rerender-timer nil
  "Pending timer used to coalesce lightweight Chirp rerenders.")

(defvar-local chirp--entry-wrap-navigation t
  "When non-nil, entry navigation wraps around at buffer boundaries.")

(defvar-local chirp--profile-handle nil
  "Profile handle represented by the current profile buffer, or nil.")

(defvar-local chirp--profile-view-mode nil
  "Current profile subview mode for the active profile buffer.")

(defvar-local chirp--profile-view-modes nil
  "Available profile subview modes for the active profile buffer.")

(defvar-local chirp--profile-switch-mode-function nil
  "Function used to switch the current profile buffer to another subview.")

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
(put 'chirp--timeline-kind 'permanent-local t)
(put 'chirp--timeline-limit 'permanent-local t)
(put 'chirp--timeline-next-cursor 'permanent-local t)
(put 'chirp--timeline-load-more-function 'permanent-local t)
(put 'chirp--timeline-exhausted-p 'permanent-local t)
(put 'chirp--rerender-function 'permanent-local t)
(put 'chirp--expanded-tweet-ids 'permanent-local t)
(put 'chirp--entry-wrap-navigation 'permanent-local t)
(put 'chirp--profile-handle 'permanent-local t)
(put 'chirp--profile-view-mode 'permanent-local t)
(put 'chirp--profile-view-modes 'permanent-local t)
(put 'chirp--profile-switch-mode-function 'permanent-local t)
(put 'chirp--toggle-hidden-replies-function 'permanent-local t)
(put 'chirp--status-text 'permanent-local t)
(put 'chirp--status-kind 'permanent-local t)
(put 'chirp--status-start-time 'permanent-local t)
(put 'chirp--status-timer 'permanent-local t)
(defvar chirp-tweet-state-overrides (make-hash-table :test #'equal)
  "Map tweet ids to local state overrides such as likes and bookmarks.")

(defvar chirp-pending-tweet-states (make-hash-table :test #'equal)
  "Map (tweet id . state key) to the requested symbol `on' or `off'.")

(defvar chirp-quoted-tweet-cache (make-hash-table :test #'equal)
  "Map quoted tweet ids to enriched Chirp tweet plists.")

(defvar chirp-quoted-tweet-pending (make-hash-table :test #'equal)
  "Map quoted tweet ids to pending enrichment callbacks.")

(defconst chirp--quoted-tweet-fetch-failed (make-symbol "chirp-quoted-tweet-fetch-failed")
  "Sentinel value used when quoted tweet enrichment fails.")

(defun chirp-cache-put (key value table)
  "Store KEY and VALUE in TABLE, evicting an entry when at capacity."
  (when (and (>= (hash-table-count table) 512) (not (gethash key table)))
    (catch 'evicted
      (maphash (lambda (old _) (remhash old table) (throw 'evicted t)) table)))
  (puthash key value table))

(defvar chirp-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'chirp--dispatch-mouse-action)
    (define-key map (kbd "/") #'chirp-search)
    (define-key map (kbd "g") #'chirp-refresh)
    (define-key map (kbd "TAB") #'chirp-toggle-home-following)
    (define-key map (kbd "n") #'chirp-next-entry)
    (define-key map (kbd "p") #'chirp-previous-entry)
    (define-key map (kbd "N") #'chirp-load-more)
    (define-key map (kbd "RET") #'chirp-open-at-point)
    (define-key map (kbd "t") #'chirp-open-at-point)
    (define-key map (kbd "c") #'chirp-compose-post)
    (define-key map (kbd "r") #'chirp-reply-at-point)
    (define-key map (kbd "Q") #'chirp-quote-at-point)
    (define-key map (kbd "R") #'chirp-toggle-retweet-at-point)
    (define-key map (kbd "l") #'chirp-toggle-like-at-point)
    (define-key map (kbd "B") #'chirp-toggle-bookmark-at-point)
    (define-key map (kbd "T") #'chirp-translate-at-point)
    (define-key map (kbd "y") #'chirp-copy-url-at-point)
    (define-key map (kbd "i") #'chirp-notifications)
    (define-key map (kbd "m") #'chirp-open-primary-media)
    (define-key map (kbd "D") #'chirp-media-download-at-point)
    (define-key map (kbd "A") #'chirp-open-author-at-point)
    (define-key map (kbd "S") #'chirp-thread-add-spam-rule)
    (define-key map (kbd "x") #'chirp-dispatch)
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
          (move-overlay chirp--current-entry-overlay (car bounds) (cdr bounds))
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

(defun chirp-buffer ()
  "Create and return a fresh Chirp buffer."
  (generate-new-buffer chirp-buffer-name))

(defun chirp-display-buffer (buffer)
  "Display BUFFER in the selected window."
  (unless (eq (window-buffer (selected-window)) buffer)
    (switch-to-buffer buffer)))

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
  (quit-window (not (chirp--persistent-timeline-buffer-p))))

(defun chirp-begin-background-request (buffer title)
  "Start an async request for BUFFER titled TITLE without displaying it yet."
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

(defun chirp-render-into-buffer (buffer title refresh render-fn)
  "Render BUFFER with TITLE using REFRESH and RENDER-FN."
  (with-current-buffer buffer
    (chirp-view-mode)
    (setq-local chirp--view-title title)
    (setq-local chirp--refresh-function refresh)
    (setq-local chirp--timeline-kind nil)
    (setq-local chirp--timeline-limit nil)
    (setq-local chirp--timeline-next-cursor nil)
    (setq-local chirp--timeline-load-more-function nil)
    (setq-local chirp--timeline-exhausted-p nil)
    (setq-local chirp--rerender-function nil)
    (setq-local chirp--entry-wrap-navigation t)
    (setq-local chirp--profile-handle nil)
    (setq-local chirp--profile-view-mode nil)
    (setq-local chirp--profile-view-modes nil)
    (setq-local chirp--profile-switch-mode-function nil)
    (when (timerp chirp--rerender-timer)
      (cancel-timer chirp--rerender-timer))
    (setq-local chirp--rerender-timer nil)
    (setq-local header-line-format nil)
    (chirp--apply-buffer-name buffer title)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (funcall render-fn)
      (goto-char (point-min)))
    (chirp--update-current-entry-overlay)))

(defun chirp-open-paged-list (buffer title refresh fetch key insert-row empty &optional prefetch)
  "Open BUFFER with TITLE and REFRESH for a cursor-paginated list.
FETCH accepts success and error callbacks and a cursor.  KEY identifies
each item, INSERT-ROW renders it, and EMPTY describes an empty list.
Optional PREFETCH loads media for each new item in BUFFER."
  (let ((token (chirp-begin-background-request buffer title))
        (seen (make-hash-table :test #'equal))
        rows cursor loading)
    (cl-labels
        ((redraw ()
           (let ((inhibit-read-only t))
             (erase-buffer)
             (if rows (mapc insert-row rows) (insert empty "\n"))))
         (receive (items envelope)
           (when (chirp-request-current-p buffer token)
             (let* ((had-rows rows)
                    (new (cl-loop for item in items for id = (funcall key item)
                                  unless (gethash id seen)
                                  collect item and do (puthash id t seen)))
                    (page cursor)
                    (next (chirp-backend-envelope-next-cursor envelope)))
               (setq rows (nconc rows new) loading nil)
               (with-current-buffer buffer
                 (cond
                  ((not page)
                   (chirp-render-into-buffer buffer title refresh #'redraw)
                   (chirp-display-buffer buffer))
                  (had-rows
                   (let ((inhibit-read-only t))
                     (save-excursion (goto-char (point-max)) (mapc insert-row new))))
                  (t (redraw) (goto-char (point-min))))
                 (setq cursor (unless (equal cursor next) next)
                       chirp--entry-wrap-navigation nil
                       chirp--timeline-next-cursor cursor
                       chirp--timeline-exhausted-p (null cursor)
                       chirp--timeline-load-more-function (and cursor #'load-page)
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

(defun chirp-request-rerender (&optional buffer delay)
  "Schedule a lightweight rerender of BUFFER after DELAY seconds."
  (let ((target (or buffer (current-buffer)))
        (wait (or delay chirp-rerender-idle-delay)))
    (when (buffer-live-p target)
      (with-current-buffer target
        (when (timerp chirp--rerender-timer)
          (cancel-timer chirp--rerender-timer))
        (setq-local
         chirp--rerender-timer
         (run-with-idle-timer
          wait nil
          (lambda (buf)
            (when (buffer-live-p buf)
              (with-current-buffer buf
                (setq-local chirp--rerender-timer nil)
                (when chirp--rerender-function
                  (let ((window-state (chirp-capture-window-state buf)))
                    (funcall chirp--rerender-function)
                    (chirp-restore-window-state window-state))))))
          target))))))

(defun chirp--text-property-at-point (property)
  "Return PROPERTY at point or immediately before point."
  (or (get-text-property (point) property)
      (and (> (point) (point-min))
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
    (chirp-display-buffer buffer)))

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
  (let ((search-end (max (point-min) start))
        (probe (text-property-any (point-min) (max (point-min) start)
                                  'chirp-entry-start t))
        last)
    (while probe
      (setq last probe
            probe (text-property-any (min (point-max) (1+ probe))
                                     search-end
                                     'chirp-entry-start t)))
    last))

(defun chirp--current-entry-start ()
  "Return the top-level entry start that contains point, or nil."
  (let ((search-end (min (point-max) (1+ (point)))))
    (when (> search-end (point-min))
      (chirp--entry-position-backward search-end))))

(defun chirp-capture-point-anchor ()
  "Return a stable anchor describing the current point location."
  (if-let* ((entry-start (chirp--current-entry-start))
            (entry (get-text-property entry-start 'chirp-entry-item)))
      (list :entry-id (plist-get entry :id)
            :offset (- (point) entry-start))
    (list :position (point))))

(defun chirp-point-position-from-anchor (anchor)
  "Return a buffer position for ANCHOR, or nil when it cannot be restored."
  (cond
   ((null anchor) nil)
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
    t))

(defun chirp-buffer-window (&optional buffer)
  "Return the interactive window showing BUFFER, or nil."
  (let ((target (or buffer (current-buffer))))
    (or (and (eq (window-buffer (selected-window)) target)
             (selected-window))
        (get-buffer-window target t))))

(defun chirp-capture-window-state (&optional buffer)
  "Return the current window state for BUFFER, or nil when not visible."
  (when-let* ((window (chirp-buffer-window buffer)))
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
    (funcall chirp--timeline-load-more-function
             (or anchor-id (chirp-capture-point-anchor))))
   (chirp--timeline-exhausted-p (message "No older posts."))
   (t (user-error "Current view does not support loading more posts"))))

(defun chirp-next-entry ()
  "Move to the next entry."
  (interactive)
  (let* ((current-start (chirp--current-entry-start))
         (pos (if current-start
                  (chirp--entry-position-forward
                   (min (point-max) (1+ current-start)))
                (chirp--entry-position-forward (point-min)))))
    (cond
     (pos
     (goto-char pos))
     ((and chirp--timeline-load-more-function
           (chirp-entry-at-point))
      (funcall chirp--timeline-load-more-function (chirp-entry-id-at-point)))
     ((not chirp--entry-wrap-navigation)
      (user-error "Already at last entry"))
     ((setq pos (chirp--entry-position-forward (point-min)))
      (goto-char pos))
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
        (goto-char pos)
      (user-error "No entries in this buffer"))))

(defun chirp-entry-at-point ()
  "Return the Chirp entry stored at point, or nil."
  (or (get-text-property (point) 'chirp-subentry-item)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'chirp-subentry-item))
      (get-text-property (point) 'chirp-entry-item)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'chirp-entry-item))))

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
    (goto-char pos)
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

(defun chirp--expand-tweet (tweet-id)
  "Expand TWEET-ID inline and rerender the current view."
  (unless (functionp chirp--rerender-function)
    (user-error "This Chirp view cannot expand tweet content"))
  (unless (hash-table-p chirp--expanded-tweet-ids)
    (setq-local chirp--expanded-tweet-ids (make-hash-table :test #'equal)))
  (puthash tweet-id t chirp--expanded-tweet-ids)
  (funcall chirp--rerender-function))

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
        (message "This activity has no linked post")))
     ((eq (plist-get entry :kind) 'user)
      (chirp-profile-open (plist-get entry :handle)))
     (t
      (user-error "No entry at point")))))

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
                     (plist-get entry :handle))))
    (if handle
        (chirp-profile-open handle)
      (user-error "No profile available at point"))))

(defun chirp-browse-at-point ()
  "Open the current entry in a browser."
  (interactive)
  (let* ((media (chirp-media-at-point))
         (entry (chirp-entry-at-point))
         (url (or (and media (chirp-media-playback-url media))
                  (chirp--text-property-at-point 'chirp-author-profile-url)
                  (chirp-entry-url-at-point)
                  (plist-get entry :url)
                  (plist-get entry :profile-url))))
    (if url
        (browse-url url)
      (user-error "No URL available at point"))))

(defun chirp-object-p (value)
  "Return non-nil when VALUE looks like an alist-style JSON object."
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
    (not (string= (symbol-name value) "chirp-json-false")))
   (t t)))

(defun chirp-first-nonblank (&rest values)
  "Return the first non-blank string in VALUES."
  (cl-loop for value in values
           when (and (stringp value)
                     (not (string-blank-p value)))
           return value))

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

(defun chirp-normalize-url-list (&rest values)
  "Normalize URL VALUES into a de-duplicated list of expanded strings."
  (let ((seen (make-hash-table :test #'equal))
        items)
    (dolist (value values (nreverse items))
      (when (listp value)
        (dolist (item value)
          (when-let* ((url (chirp-normalize-url-item item)))
            (unless (gethash url seen)
              (puthash url t seen)
              (push url items))))))))

(defun chirp-extract-tweet-urls (object &optional legacy)
  "Extract expanded URLs for tweet OBJECT and optional LEGACY payload."
  (chirp-normalize-url-list
   (chirp-get object "urls")
   (chirp-get-in object '("note_tweet" "note_tweet_results" "result" "entity_set" "urls"))
   (chirp-get-in object '("note_tweet" "entity_set" "urls"))
   (chirp-get-in object '("entities" "urls"))
   (and legacy
        (chirp-get-in legacy '("entities" "urls")))))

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

(defun chirp-tweet-preview-text (tweet &optional max-length)
  "Return a short one-paragraph preview for TWEET.

Limit the result to MAX-LENGTH characters when that argument is non-nil."
  (let* ((limit (or max-length 160))
         (text (or (plist-get tweet :text)
                   (chirp-tweet-article-preview tweet limit)
                   ""))
         (cleaned (replace-regexp-in-string "[ \t\n\r]+" " " (chirp-clean-text text) t)))
    (if (<= (length cleaned) limit)
        cleaned
      (concat (string-trim-right (substring cleaned 0 (max 0 (- limit 3))))
              "..."))))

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

(defun chirp-short-url-count (text)
  "Return how many `t.co` placeholders appear in TEXT."
  (let ((start 0)
        (count 0)
        (value (or text "")))
    (while (string-match chirp--short-url-regexp value start)
      (setq count (1+ count)
            start (match-end 0)))
    count))

(defun chirp-strip-short-urls (text)
  "Remove `t.co` placeholders from TEXT while keeping paragraph structure."
  (let ((cleaned (or text "")))
    (setq cleaned (replace-regexp-in-string chirp--short-url-regexp "" cleaned t t))
    (setq cleaned (replace-regexp-in-string "[ \t]+\\(\n\\)" "\\1" cleaned t))
    (setq cleaned (replace-regexp-in-string "\\(\n\\)[ \t]+" "\\1" cleaned t))
    (setq cleaned (replace-regexp-in-string "[ \t]\\{2,\\}" " " cleaned t))
    (setq cleaned (replace-regexp-in-string "\n\\{3,\\}" "\n\n" cleaned t))
    (string-trim cleaned)))

(defun chirp--normalize-markdown-summary (text)
  "Flatten markdown-ish TEXT into a readable single paragraph."
  (let ((summary (or text "")))
    (setq summary (replace-regexp-in-string "!\\[[^]]*\\](\\([^)]*\\))" "" summary t))
    (setq summary (replace-regexp-in-string "\\[\\([^]]+\\)\\](\\([^)]*\\))" "\\1" summary t))
    (setq summary (replace-regexp-in-string "`\\([^`]+\\)`" "\\1" summary t))
    (setq summary (replace-regexp-in-string "^[#>*-]+[ \t]*" "" summary t))
    (setq summary (replace-regexp-in-string "[ \t\n\r]+" " " summary t))
    (string-trim summary)))

(defun chirp-tweet-article-preview (tweet &optional max-length)
  "Return a short readable article preview for TWEET.

When MAX-LENGTH is non-nil, truncate the preview to that many characters."
  (let* ((limit (or max-length 240))
         (paragraphs (split-string (or (plist-get tweet :article-text) "")
                                   "\n[ \t]*\n+"
                                   t))
         (summary
          (cl-loop for paragraph in paragraphs
                   for cleaned = (chirp--normalize-markdown-summary paragraph)
                   unless (or (string-empty-p cleaned)
                              (string-prefix-p "```" cleaned))
                   return cleaned)))
    (when summary
      (if (<= (length summary) limit)
          summary
        (concat (string-trim-right (substring summary 0 (max 0 (- limit 3))))
                "...")))))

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

(defun chirp-article-segments (text)
  "Split article TEXT into renderable text and image segments."
  (let (segments)
    (dolist (paragraph (split-string (or text "")
                                     "\n[ \t]*\n+"
                                     t))
      (if-let* ((media (chirp--markdown-image-media paragraph)))
          (push (list :type 'image :media media) segments)
        (let ((cleaned (string-trim paragraph)))
          (unless (string-empty-p cleaned)
            (push (list :type 'text :text cleaned) segments)))))
    (nreverse segments)))

(defun chirp-tweet-article-images (tweet &optional max-count)
  "Return article images parsed from TWEET.

When MAX-COUNT is non-nil, return at most that many images."
  (let ((images
         (cl-loop for segment in (chirp-article-segments
                                  (plist-get tweet :article-text))
                  when (eq (plist-get segment :type) 'image)
                  collect (plist-get segment :media))))
    (if (and (integerp max-count)
             (>= max-count 0))
        (cl-subseq images 0 (min max-count (length images)))
      images)))

(defun chirp-normalize-quoted-tweet (value)
  "Normalize VALUE into a quoted-tweet plist, or nil."
  (let* ((native (chirp-get-in value '("quoted_status_result" "result")))
         (node (or (chirp-get native "tweet") native
                   (chirp-get value "quotedTweet" "quoted_tweet")))
         (id (chirp-get node "rest_id" "id_str" "id"))
         (cached (gethash id chirp-quoted-tweet-cache)))
    (if (and cached (not (eq cached chirp--quoted-tweet-fetch-failed)))
        cached
      (when-let* ((tweet (and node (chirp-normalize-tweet node))))
        (when (and native (plist-get tweet :author-handle)
                   (or (chirp-first-nonblank (plist-get tweet :raw-text))
                       (plist-get tweet :media))
                   (or (not (plist-get tweet :article-title))
                       (plist-get tweet :article-text)))
          (setq tweet (plist-put tweet :chirp-enriched-p t)))
        tweet))))

(defun chirp-quoted-tweet-enriched-p (tweet)
  "Return non-nil when quoted TWEET already carries full fetched detail."
  (plist-get tweet :chirp-enriched-p))

(defun chirp--dispatch-quoted-tweet-callbacks (tweet-id payload)
  "Run pending callbacks for TWEET-ID with PAYLOAD."
  (let ((callbacks (prog1 (gethash tweet-id chirp-quoted-tweet-pending)
                      (remhash tweet-id chirp-quoted-tweet-pending))))
    (dolist (callback callbacks)
      (when callback
        (condition-case err
            (funcall callback payload)
          (error
           (display-warning
            'chirp-core
            (format "Quoted-tweet callback failed for %s: %s"
                    tweet-id (error-message-string err))
            :warning)))))))

(defun chirp--request-quoted-tweet (tweet-id callback)
  "Fetch quoted tweet TWEET-ID and run CALLBACK with the result."
  (let ((cached (gethash tweet-id chirp-quoted-tweet-cache)))
    (cond
     ((eq cached chirp--quoted-tweet-fetch-failed)
      nil)
     (cached
      (funcall callback cached))
     ((gethash tweet-id chirp-quoted-tweet-pending)
      (puthash tweet-id
               (cons callback (gethash tweet-id chirp-quoted-tweet-pending))
               chirp-quoted-tweet-pending))
     (t
      (puthash tweet-id (list callback) chirp-quoted-tweet-pending)
      (chirp-backend-tweet
       tweet-id
       (lambda (tweet _envelope)
         (chirp-cache-put tweet-id tweet chirp-quoted-tweet-cache)
         (chirp--dispatch-quoted-tweet-callbacks tweet-id tweet))
       (lambda (_message)
         (chirp-cache-put tweet-id chirp--quoted-tweet-fetch-failed chirp-quoted-tweet-cache)
         (chirp--dispatch-quoted-tweet-callbacks tweet-id nil)))))))

(defun chirp-enrich-quoted-tweets (tweets buffer)
  "Asynchronously enrich quoted tweets inside TWEETS and rerender BUFFER."
  (dolist (tweet tweets)
    (when-let* ((quoted (plist-get tweet :quoted-tweet))
                (quoted-id (plist-get quoted :id))
                ((not (chirp-quoted-tweet-enriched-p quoted))))
      (chirp--request-quoted-tweet
       quoted-id
       (lambda (full-quoted)
         (when (and full-quoted
                    (buffer-live-p buffer))
           (plist-put full-quoted :chirp-enriched-p t)
           (plist-put tweet :quoted-tweet full-quoted)
           (chirp-media-prefetch-tweet full-quoted buffer)
           (chirp-request-rerender buffer)))))))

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
  "Return VALUE adjusted by DELTA when it looks numeric."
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

(defun chirp-set-tweet-state-override (tweet-id prop value)
  "Store VALUE as local PROP override for TWEET-ID."
  (when tweet-id
    (let ((state (copy-sequence (gethash tweet-id chirp-tweet-state-overrides))))
      (setq state (plist-put state prop value))
      (chirp-cache-put tweet-id state chirp-tweet-state-overrides))))

(defun chirp-clear-tweet-state-overrides (tweet-id)
  "Clear local state overrides for TWEET-ID."
  (when tweet-id
    (remhash tweet-id chirp-tweet-state-overrides)))

(defun chirp--map-buffer-tweets (buffer fn)
  "Call FN for each distinct tweet entry visible in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((pos (chirp--entry-position-forward (point-min)))
            (seen (make-hash-table :test #'eq)))
        (while pos
          (let ((entry (get-text-property pos 'chirp-entry-item)))
            (when (and (eq (plist-get entry :kind) 'tweet)
                       (not (gethash entry seen)))
              (puthash entry t seen)
              (funcall fn entry)))
          (setq pos (chirp--entry-position-forward
                     (min (point-max) (1+ pos)))))))))

(defun chirp-update-tweet-by-id (buffer tweet-id fn &optional rerender)
  "Apply FN to every tweet matching TWEET-ID in BUFFER.

When RERENDER is non-nil, request a lightweight rerender afterwards."
  (let (updated)
    (chirp--map-buffer-tweets
     buffer
     (lambda (tweet)
       (dolist (item (list tweet (plist-get tweet :quoted-tweet)))
         (when (and item (equal (plist-get item :id) tweet-id))
           (setq updated t)
           (funcall fn item)))))
    (when (and updated rerender)
      (chirp-request-rerender buffer))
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
  (let* ((legacy (chirp-get object "legacy"))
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

(defun chirp--user-relationship (user field viewer-key)
  "Read boolean FIELD from USER, including its flattened VIEWER-KEY."
  (if-let* ((cell (or (assoc-string viewer-key user)
                      (assoc-string (concat "viewer_" field) user)
                      (assoc-string field (chirp-get user "relationship_perspectives"))
                      (assoc-string field (chirp-get user "legacy")))))
      (chirp-boolean-value (cdr cell))
    ;; A flattened profile may use the same name for a numeric friend count.
    (eq (chirp-get user field) t)))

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
            :followers followers
            :following following
            :viewer-following-p (chirp--user-relationship user "following" "viewerFollowing")
            :viewer-followed-by-p (chirp--user-relationship user "followed_by" "viewerFollowedBy")
            :viewer-blocking-p (chirp--user-relationship user "blocking" "viewerBlocking")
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

(defun chirp--expand-card-url (raw-url legacy urls)
  "Resolve card RAW-URL using LEGACY URL entities and filtered URLS."
  (let* ((entities (chirp-get-in legacy '("entities" "urls")))
         (matched
          (and (stringp raw-url)
               (cl-loop for entry in (if (vectorp entities)
                                         (append entities nil)
                                       entities)
                        when (equal (chirp-get entry "url") raw-url)
                        return (chirp-first-nonblank
                                (chirp-get entry "expanded_url" "unwound_url"))))))
    (cond
     ((chirp--external-link-url-p matched) matched)
     ((chirp--external-link-url-p raw-url) raw-url)
     (t (seq-find #'chirp--external-link-url-p urls)))))

(defun chirp--normalize-link-card (object legacy urls)
  "Extract an external link card plist from OBJECT's native X card, or nil.

LEGACY supplies URL entity expansions and URLS lists filtered tweet URLs."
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
                   legacy urls)))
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
        (variants (chirp-normalize-media-variants
                   (chirp-coalesce
                    (chirp-get object "variants")
                    (chirp-get-in object '("video_info" "variants")))))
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
            :variants variants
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
       (or (string-prefix-p "https://pbs.twimg.com/" url)
           (string-match-p
            "\\.\\(?:jpe?g\\|png\\|gif\\|webp\\)\\(?:[?#].*\\)?\\'"
            url))))))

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

(defun chirp--article-render-text-block (block entity-map)
  "Render Draft.js text BLOCK using links from ENTITY-MAP."
  (let ((text (chirp-get block "text"))
        ranges)
    (when (stringp text)
      (dolist (range (chirp-get block "entityRanges"))
        (let* ((entity (chirp--article-block-entity range entity-map))
               (type (upcase (or (chirp-get entity "type") "")))
               (offset (chirp-get range "offset"))
               (length (chirp-get range "length"))
               (url (chirp-get-in entity '("data" "url"))))
          (when (and (equal type "LINK")
                     (integerp offset) (>= offset 0)
                     (integerp length) (> length 0)
                     (stringp url) (not (string-blank-p url)))
            (push (list offset length url) ranges))))
      (dolist (range (sort ranges (lambda (a b) (> (car a) (car b)))))
        (pcase-let ((`(,offset ,length ,url) range))
          (when (<= (+ offset length) (length text))
            (let ((label (substring text offset (+ offset length))))
              (setq text
                    (concat
                     (substring text 0 offset)
                     "[" (string-replace "]" "\\]"
                                         (string-replace "[" "\\[" (string-replace "\\" "\\\\" label)))
                     "](" (string-replace ")" "\\)" (string-replace "\\" "\\\\" url)) ")"
                     (substring text (+ offset length))))))))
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
  "Render atomic Draft.js BLOCK using ENTITY-MAP and MEDIA-MAP."
  (cl-loop for range in (chirp-get block "entityRanges")
           for entity = (chirp--article-block-entity range entity-map)
           for type = (upcase (or (chirp-get entity "type") ""))
           for markdown = (chirp-get-in entity '("data" "markdown"))
           append
           (cond
            ((and (equal type "MARKDOWN")
                  (stringp markdown) (not (string-blank-p markdown)))
             (list (string-trim markdown)))
            (t
             (mapcar
              (lambda (image)
                (format "![%s](%s)"
                        (cdr image)
                        (string-replace ")" "%29" (car image))))
              (chirp--article-entity-images entity media-map))))))

(defun chirp--article-content-text (article)
  "Render ARTICLE's Draft.js content as lightweight Markdown."
  (let* ((content-state (chirp-get article "content_state"))
         (entity-map (chirp--article-entity-map content-state))
         (media-map (chirp--article-media-map article))
         (ordered-counter 0)
         parts)
    (dolist (block (chirp-get content-state "blocks"))
      (let ((type (or (chirp-get block "type") "unstyled")))
        (if (equal type "atomic")
            (progn
              (setq ordered-counter 0)
              (dolist (part (chirp--article-atomic-parts
                             block entity-map media-map))
                (push part parts)))
          (unless (equal type "ordered-list-item")
            (setq ordered-counter 0))
          (when-let* ((text (chirp-first-nonblank
                             (chirp--article-render-text-block
                              block entity-map))))
            (push (pcase type
                    ("header-one" (concat "# " text))
                    ("header-two" (concat "## " text))
                    ("header-three" (concat "### " text))
                    ("blockquote" (concat "> " text))
                    ("unordered-list-item" (concat "- " text))
                    ("ordered-list-item"
                     (setq ordered-counter (1+ ordered-counter))
                     (format "%d. %s" ordered-counter text))
                    ("code-block" (format "```\n%s\n```" text))
                    (_ text))
                  parts)))))
    (and parts (string-join (nreverse parts) "\n\n"))))

(defun chirp-normalize-tweet (object)
  "Normalize OBJECT into a tweet plist."
  (let* ((wrapper (or (chirp-get object "tweet") object))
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
         (text (chirp-clean-text
                (chirp-first-nonblank
                 (chirp-get-in object '("note_tweet" "note_tweet_results" "result" "text"))
                 (chirp-get-in object '("note_tweet" "text"))
                 (chirp-get object "full_text" "text")
                 (chirp-get legacy "full_text" "text"))))
         (quoted-tweet (chirp-normalize-quoted-tweet object))
         (timeline-context
          (pcase (or (chirp-get wrapper "timelineContext" "timeline_context")
                     (chirp-get object "timelineContext" "timeline_context"))
            ("related" 'related)
            (_ nil)))
         (all-urls (chirp-extract-tweet-urls object legacy))
         (media
          (or (chirp-normalize-media-list
               (or (chirp-get object "media")
                   (chirp-get-in object '("extended_entities" "media"))
                   (chirp-get-in legacy '("extended_entities" "media"))
                   (chirp-get-in legacy '("entities" "media"))))
              (chirp--normalize-unified-card-media object)))
         (url-context (list :tweet tweet-identity
                            :quoted-tweet quoted-tweet
                            :media media))
         (media-url-covered-p
          (and media
               (cl-some (lambda (candidate)
                          (or (chirp--media-url-p candidate media)
                              (chirp--tweet-permalink-p candidate tweet-identity)))
                        all-urls)))
         (covered-short-url-count
          (+ (length all-urls)
             (if (and media (not media-url-covered-p)) 1 0)))
         (display-text (if (>= covered-short-url-count
                               (chirp-short-url-count text))
                           (chirp-strip-short-urls text)
                         text))
         (urls (chirp--filter-display-urls all-urls url-context))
         (link-card (chirp--normalize-link-card object legacy urls))
         (article-result
          (chirp-get-in object '("article" "article_results" "result")))
         (article-title (when-let* ((title (chirp-first-nonblank
                                            (chirp-get object "articleTitle" "article_title")
                                            (chirp-get article-result "title"))))
                          (chirp-clean-text title)))
         (article-text-raw
          (chirp-first-nonblank
           (chirp-get object "articleText" "article_text")
           (chirp--article-content-text article-result)
           (chirp-get article-result "plain_text")))
         (article-text (and article-text-raw
                            (chirp-clean-text article-text-raw)))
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
                       (chirp-get wrapper "isPromoted" "is_promoted" "promoted")
                       (chirp-get object "isPromoted" "is_promoted" "promoted")
                       (chirp-get-in wrapper '("itemContent" "promotedMetadata"))
                       (chirp-get wrapper "promotedMetadata"))))
         (state-overrides (and id (gethash id chirp-tweet-state-overrides))))
    (when (or id (not (string-empty-p text)))
      (list :kind 'tweet
            :id id
            :text display-text
            :raw-text text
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
            :author-avatar-url (plist-get author-user :avatar-url)
            :author-bio (plist-get author-user :bio)
            :author-following-p (plist-get author-user :viewer-following-p)
            :author-self-p (plist-get author-user :self-p)
            :quoted-tweet quoted-tweet
            :article-title article-title
            :article-text article-text
            :promoted-p promoted-p
            :media media
            :retweeted-p (chirp-plist-override state-overrides :retweeted-p retweeted-p)
            :liked-p (chirp-plist-override state-overrides :liked-p liked-p)
            :bookmarked-p (chirp-plist-override state-overrides :bookmarked-p bookmarked-p)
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
  (or (not chirp-hide-promoted-posts)
      (not (plist-get tweet :promoted-p))))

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

(defun chirp-collect-tweets (value)
  "Collect normalized tweets recursively from VALUE."
  (let ((seen (make-hash-table :test #'equal))
        tweets)
    (cl-labels ((walk (node)
                  (cond
                   ((chirp-tweet-like-p node)
                   (let* ((tweet (chirp-normalize-tweet node))
                           (id (plist-get tweet :id))
                           (key (or id (plist-get tweet :url))))
                      (when (and tweet
                                 (chirp-tweet-visible-p tweet)
                                 (or (not key)
                                     (not (gethash key seen))))
                        (when key
                          (puthash key t seen))
                        (push tweet tweets))))
                   ((chirp-object-p node)
                    (dolist (cell node)
                      (walk (cdr cell))))
                   ((vectorp node)
                    (mapc #'walk (append node nil)))
                   ((listp node)
                    (mapc #'walk node)))))
      (walk value))
    (nreverse tweets)))

(defun chirp-move-point-to-first-entry ()
  "Move point to the first entry in the current buffer."
  (when-let* ((pos (chirp--entry-position-forward (point-min))))
    (goto-char pos)))

(provide 'chirp-core)

;;; chirp-core.el ends here
