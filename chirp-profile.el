;;; chirp-profile.el --- Profile view for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Fetch and render profile summaries, timelines, and account lists.

;;; Code:

(require 'cl-lib)
(require 'chirp-core)
(require 'chirp-backend)
(require 'chirp-media)
(require 'chirp-render)

(defconst chirp-profile--base-modes '(posts replies highlights media)
  "Profile subviews shown for all profiles.")
(defvar-local chirp-profile--user nil
  "Buffer-local cached profile plist for the active profile view.")
(defvar-local chirp-profile--tweets nil
  "Buffer-local cached tweet list for the active profile view.")
(defvar-local chirp-profile--available-modes chirp-profile--base-modes
  "Buffer-local list of available profile subview modes.")

(defun chirp-profile--reset-render-state ()
  "Clear profile buffer-local cache slots before a full view render."
  (setq-local chirp-profile--user nil
              chirp-profile--tweets nil
              chirp-profile--available-modes chirp-profile--base-modes))

(add-hook 'chirp--before-render-hook #'chirp-profile--reset-render-state)

(defun chirp-profile--list-title (kind handle)
  "Return a title for KIND list belonging to HANDLE."
  (format "%s: @%s"
          (pcase kind
            ('followers "Followers")
            ('following "Following")
            (_ "Users"))
          (string-remove-prefix "@" handle)))

(defun chirp-profile--title (handle mode)
  "Return a title for HANDLE profile subview MODE."
  (let ((base (format "@%s" (string-remove-prefix "@" handle))))
    (if (eq mode 'posts)
        base
      (format "%s · %s" base (capitalize (symbol-name mode))))))

(defun chirp-profile--next-mode (current modes)
  "Return the mode following CURRENT inside MODES."
  (let* ((modes (or modes '(posts)))
         (index (or (cl-position current modes) 0)))
    (nth (mod (1+ index) (length modes)) modes)))

(defun chirp-profile--open-user-list (kind handle &optional buffer)
  "Open KIND user list for HANDLE in BUFFER."
  (let* ((clean-handle (string-remove-prefix "@" handle))
         (title (chirp-profile--list-title kind clean-handle))
         (buffer (or buffer (chirp-buffer)))
         (refresh (lambda ()
                    (chirp-backend-invalidate-user clean-handle)
                    (chirp-profile--open-user-list kind clean-handle buffer)))
         (fetch-fn (pcase kind
                     ('followers #'chirp-backend-followers)
                     ('following #'chirp-backend-following-users)
                     (_ (error "Unknown profile list kind: %S" kind)))))
    (chirp-open-paged-list
     buffer title refresh (apply-partially fetch-fn clean-handle)
     (lambda (user) (or (plist-get user :id) (plist-get user :handle)))
     #'chirp-render-insert-user-summary "No users returned." #'chirp-media-prefetch-user)))

(cl-defun chirp-profile--render
    (buffer title refresh user tweets current-mode modes
            &key anchor-id timeline-ready next-cursor paging-pending status-message append-after)
  "Render USER and TWEETS into BUFFER with TITLE and REFRESH metadata.

CURRENT-MODE selects one of MODES.  ANCHOR-ID restores point.
TIMELINE-READY controls the empty state.  NEXT-CURSOR and STATUS-MESSAGE
record pagination and loading status.  PAGING-PENDING holds automatic
paging until the initial requests finish.  APPEND-AFTER is the tail
starting with the last previously displayed tweet."
  (pcase-let ((`(,visible . ,valid-append)
               (chirp-prune-append-tail tweets append-after
                                        (chirp-collection-state-key nil current-mode) buffer)))
    (setq append-after valid-append
          tweets visible))
  (if append-after
      (chirp-render-append-tweet-list buffer append-after)
    (chirp-render-into-buffer
     buffer title refresh
     (lambda ()
       (chirp-render-insert-user-summary user)
       (chirp-render-insert-profile-view-strip current-mode modes)
       (cond
        (tweets
         (chirp-render-insert-tweet-list tweets))
        (status-message
         (insert (propertize status-message 'face 'shadow))
         (insert "\n"))
        (timeline-ready
         (chirp-render-insert-empty
          (format "No %s returned."
                  (symbol-name current-mode))))
        (t
         (insert (propertize
                  (format "Loading %s..."
                          (symbol-name current-mode))
                  'face 'shadow))
         (insert "\n"))))))
  (with-current-buffer buffer
    (setq-local chirp-profile--user user)
    (setq-local chirp-profile--tweets tweets)
    (setq-local chirp--profile-view-mode current-mode)
    (setq-local chirp-profile--available-modes modes)
    (setq-local chirp--profile-handle (plist-get user :handle))
    (setq-local chirp--profile-switch-mode-function
                (lambda (target)
                  (chirp-profile--switch-mode (plist-get user :handle) target buffer)))
    (setq-local chirp--cycle-subview-function
                (lambda ()
                  (chirp-profile--switch-mode (plist-get user :handle) :next buffer)))
    (setq-local chirp--timeline-next-cursor (unless paging-pending next-cursor))
    (setq-local chirp--timeline-load-more-function
                (and timeline-ready next-cursor #'chirp-profile--load-more))
    (setq-local chirp--timeline-exhausted-p (and timeline-ready (not next-cursor)))
    (setq-local chirp--rerender-function
                (lambda ()
                  (chirp-profile--render
                   buffer title refresh user tweets current-mode modes
                   :anchor-id (chirp-capture-point-anchor)
                   :timeline-ready timeline-ready :next-cursor next-cursor :paging-pending paging-pending
                   :status-message status-message)))
    (or (and anchor-id
             (chirp-restore-point-anchor anchor-id))
        (chirp-move-point-to-first-entry))))

(defun chirp-profile--load-more (anchor-id)
  "Fetch the next profile page and preserve ANCHOR-ID."
  (cond
   (chirp--request-token
    (message "Profile request in progress…"))
   ((or chirp--timeline-exhausted-p (not chirp--timeline-next-cursor))
    (message "No older posts."))
   (t
    (let* ((buffer (current-buffer))
           (title (or chirp--view-title (format "@%s" chirp--profile-handle)))
           (refresh chirp--refresh-function)
           (saved-user chirp-profile--user)
           (current chirp-profile--tweets)
           (saved-mode chirp--profile-view-mode)
           (saved-modes chirp-profile--available-modes)
           (mode-label (symbol-name saved-mode))
           (cursor chirp--timeline-next-cursor)
           (token (chirp-begin-request buffer))
           (anchor (or anchor-id (chirp-capture-point-anchor))))
      (chirp-set-status buffer (format "Loading older %s..." mode-label))
      (message "Loading older %s..." mode-label)
      (chirp-profile--fetch-content
       saved-mode
       chirp--profile-handle
       (lambda (tweets envelope)
         (when (chirp-request-current-p buffer token)
           (let* ((next-cursor (chirp-next-page-cursor
                                cursor (chirp-backend-envelope-next-cursor envelope)))
                  (merged (chirp-append-unique-tweets current tweets))
                  (tail (and current (nthcdr (1- (length current)) merged)))
                  (added (if tail (cdr tail) merged)))
             (with-current-buffer buffer
               (setq-local chirp--request-token nil))
             (chirp-profile--render
              buffer title refresh saved-user merged saved-mode saved-modes
              :anchor-id (chirp-page-anchor buffer anchor)
              :append-after tail
              :timeline-ready t
              :next-cursor next-cursor)
             (chirp-clear-status buffer)
             (chirp-render-prepare-tweets added buffer)
             (unless added
               (message "No older %s." mode-label)))))
       (lambda (message)
         (when (chirp-request-current-p buffer token)
           (with-current-buffer buffer
             (setq-local chirp--request-token nil))
           (let ((clean (replace-regexp-in-string "[\r\n]+" "  " message)))
             (chirp-set-status buffer (format "Load more failed · %s · N retry" clean) 'error)
             (message "%s" clean))))
       chirp-profile-post-limit
       cursor)))))

(defun chirp-profile--fetch-content (mode handle callback errback &optional max-results cursor)
  "Fetch profile MODE content for HANDLE and call CALLBACK.

Call ERRBACK on failure.  MAX-RESULTS limits the response, and CURSOR
continues pagination."
  (if-let* ((fetch (pcase mode
                     ('posts #'chirp-backend-user-posts)
                     ('replies #'chirp-backend-user-replies)
                     ('highlights #'chirp-backend-user-highlights)
                     ('media #'chirp-backend-user-media)
                     ('likes #'chirp-backend-likes))))
      (funcall fetch handle callback errback max-results cursor)
    (funcall (or errback (lambda (reason) (message "%s" reason)))
             (format "Unsupported profile mode: %S" mode))))

(defun chirp-profile--switch-mode (handle target &optional buffer)
  "Switch HANDLE profile BUFFER to TARGET mode.

When TARGET is `:next', cycle through the available profile modes."
  (let* ((buffer (or buffer (current-buffer)))
         (mode (with-current-buffer buffer
                 (if (eq target :next)
                     (chirp-profile--next-mode
                      chirp--profile-view-mode
                      chirp-profile--available-modes)
                   target))))
    (unless (eq mode (with-current-buffer buffer chirp--profile-view-mode))
      (chirp-profile-open handle buffer mode))))

(defun chirp-profile-open (handle &optional buffer mode)
  "Open HANDLE's profile in BUFFER.

MODE selects the active profile subview and defaults to `posts'."
  (interactive "sProfile handle: ")
  (let* ((clean-handle (string-remove-prefix "@" handle))
         (mode (or mode 'posts))
         (title (chirp-profile--title clean-handle mode))
         (buffer (or buffer (chirp-buffer)))
         (refresh (lambda ()
                    (chirp-backend-invalidate-user clean-handle)
                    (chirp-profile-open clean-handle buffer mode)))
         (token nil)
         (saved-user nil)
         (saved-tweets nil)
         (available-modes chirp-profile--base-modes)
         (timeline-next-cursor nil)
         (user-ready nil)
         (timeline-ready nil)
         (whoami-ready nil)
         (timeline-error-message nil)
         (content-prefetched nil)
         (displayed nil))
    (cl-labels
        ((fetch-content (requested)
           (chirp-profile--fetch-content
            requested
            clean-handle
            (lambda (tweets timeline-envelope)
              (when (and (eq mode requested) (chirp-request-current-p buffer token))
                (setq saved-tweets tweets
                      timeline-ready t
                      timeline-error-message nil
                      timeline-next-cursor (chirp-backend-envelope-next-cursor timeline-envelope))
                (update-status)
                (present-current)))
            (lambda (message)
              (when (and (eq mode requested) (chirp-request-current-p buffer token))
                (setq saved-tweets nil
                      timeline-ready t
                      timeline-next-cursor nil
                      timeline-error-message
                      (format "Unable to load %s.\n\n%s"
                              (symbol-name mode)
                              message))
                (update-status)
                (present-current)))
            chirp-profile-post-limit))
         (present-current ()
           (when (and user-ready timeline-ready whoami-ready)
             (with-current-buffer buffer (setq-local chirp--request-token nil)))
           (when user-ready
             (chirp-profile--render
              buffer
              title
              refresh
              saved-user
              saved-tweets
              mode
              available-modes
              :anchor-id (and displayed
                              (with-current-buffer buffer
                                (chirp-capture-point-anchor)))
              :timeline-ready timeline-ready
              :next-cursor timeline-next-cursor
              :paging-pending (not whoami-ready)
              :status-message (and timeline-ready timeline-error-message))
             (unless displayed
               (setq displayed t)
               (chirp-display-buffer buffer t)))
           (when (and user-ready
                      timeline-ready
                      (not content-prefetched))
             (setq content-prefetched t)
             (when saved-tweets
               (chirp-render-prepare-tweets saved-tweets buffer))))
         (update-status ()
           (cond
            (timeline-error-message
             (chirp-set-status
              buffer
              (format "%s failed" (capitalize (symbol-name mode)))
              'error))
            ((and user-ready timeline-ready)
             (chirp-clear-status buffer))
            (user-ready
             (chirp-set-status
              buffer
              (format "Profile ready · loading %s..."
                      (symbol-name mode))))
            (timeline-ready
             (chirp-set-status
              buffer
              (format "%s ready · loading profile..."
                      (capitalize (symbol-name mode))))))))
      (let ((known-handle (chirp-backend-viewer-handle)))
        (when known-handle
          (setq available-modes (if (chirp-same-handle-p known-handle clean-handle)
                                    (append chirp-profile--base-modes '(likes))
                                  chirp-profile--base-modes)
                whoami-ready t)
          (when (and (eq mode 'likes) (not (memq 'likes available-modes)))
            (setq mode 'posts
                  title (chirp-profile--title clean-handle mode))))
        (setq token (chirp-begin-background-request buffer title))
        (chirp-set-status buffer "Loading profile...")
        (with-current-buffer buffer
          (setq-local chirp--profile-switch-mode-function
                      (lambda (target)
                        (chirp-profile--switch-mode clean-handle target buffer))))
        (chirp-backend-user
         clean-handle
         (lambda (user _envelope)
           (when (chirp-request-current-p buffer token)
             (setq saved-user user
                   user-ready t)
             (plist-put saved-user :self-p (memq 'likes available-modes))
             (update-status)
             (present-current)
             (chirp-media-prefetch-user saved-user buffer)))
         (lambda (message)
           (when (chirp-request-current-p buffer token)
             (with-current-buffer buffer
               (setq-local chirp--request-token nil))
             (chirp-show-error buffer title refresh message))))
        (when (or known-handle (not (eq mode 'likes)))
          (fetch-content mode))
        (unless known-handle
          (chirp-backend-whoami
           (lambda (user _envelope)
             (when (chirp-request-current-p buffer token)
               (let* ((previous-modes available-modes)
                      (was-likes (eq mode 'likes))
                      (modes (if (chirp-same-handle-p (plist-get user :handle) clean-handle)
                                 (append chirp-profile--base-modes '(likes))
                               chirp-profile--base-modes)))
                 (setq available-modes modes
                       whoami-ready t)
                 (when saved-user
                   (plist-put saved-user :self-p (memq 'likes modes)))
                 (when was-likes
                   (unless (memq mode modes)
                     (setq mode 'posts title (chirp-profile--title clean-handle mode)))
                   (fetch-content mode))
                 (when user-ready
                   (update-status)
                   (if (and displayed (equal previous-modes modes) (not was-likes))
                       (with-current-buffer buffer
                         (when timeline-ready
                           (setq-local chirp--request-token nil))
                         (setq-local chirp--timeline-next-cursor timeline-next-cursor
                                     chirp--timeline-exhausted-p (and timeline-ready (not timeline-next-cursor))
                                     chirp--timeline-load-more-function
                                     (and timeline-ready timeline-next-cursor
                                          #'chirp-profile--load-more)
                                     chirp--rerender-function
                                     (lambda ()
                                       (chirp-profile--render
                                        buffer title refresh saved-user saved-tweets mode modes
                                        :anchor-id (chirp-capture-point-anchor)
                                        :timeline-ready timeline-ready
                                        :next-cursor timeline-next-cursor
                                        :paging-pending nil
                                        :status-message (and timeline-ready timeline-error-message)))))
                     (present-current))))))
           (lambda (_message)
             (when (chirp-request-current-p buffer token)
               (setq whoami-ready t)
               (when (eq mode 'likes)
                 (setq mode 'posts title (chirp-profile--title clean-handle mode))
                 (fetch-content mode))
               (present-current)))))))))

(defun chirp-profile-open-followers (handle &optional buffer)
  "Open followers for HANDLE in BUFFER."
  (interactive "sProfile handle: ")
  (chirp-profile--open-user-list 'followers handle buffer))

(defun chirp-profile-open-following-users (handle &optional buffer)
  "Open followed accounts for HANDLE in BUFFER."
  (interactive "sProfile handle: ")
  (chirp-profile--open-user-list 'following handle buffer))

(provide 'chirp-profile)

;;; chirp-profile.el ends here
