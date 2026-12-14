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

(defvar chirp-profile--preview-timer nil
  "Timer for the pending preview or mouse tracking.")

(defvar chirp-profile--preview-frame nil
  "Child frame displaying the current profile preview.")

(defun chirp-profile--dismiss-preview ()
  "Cancel the pending or visible author preview."
  (when chirp-profile--preview-timer (cancel-timer chirp-profile--preview-timer))
  (when (frame-live-p chirp-profile--preview-frame) (delete-frame chirp-profile--preview-frame))
  (setq chirp-profile--preview-timer nil chirp-profile--preview-frame nil)
  (remove-hook 'pre-command-hook #'chirp-profile--dismiss-preview))

(defun chirp-profile--preview-handle (&optional position)
  "Return the profile handle at POSITION or point."
  (get-text-property (or position (point)) 'chirp-preview-handle))

(defun chirp-profile--mouse-handle (window)
  "Return the handle beneath the mouse in WINDOW."
  (pcase (mouse-pixel-position)
    (`(,frame ,(and (pred integerp) x) . ,(and (pred integerp) y))
     (when (and (window-live-p window) (eq frame (window-frame window)))
       (when-let* ((pos (posn-at-x-y x y frame))
                   ((eq window (posn-window pos)))
                   (point (posn-point pos)) ((integerp point)))
         (with-current-buffer (window-buffer window)
           (chirp-profile--preview-handle point)))))))

(defun chirp-profile--hover (window object position)
  "Schedule the profile beneath the mouse at POSITION in OBJECT and WINDOW."
  (when (bufferp object)
    (with-current-buffer object
      (let ((handle (chirp-profile--preview-handle position)))
        (if (and handle (derived-mode-p 'chirp-view-mode)
                 (display-graphic-p (window-frame window))
                 (equal handle (chirp-profile--mouse-handle window)))
            (progn
              (chirp-profile--dismiss-preview)
              (setq chirp-profile--preview-timer
                    (run-at-time 0.7 nil #'chirp-profile--show-preview window object position handle t))
              (add-hook 'pre-command-hook #'chirp-profile--dismiss-preview)
              nil)
          (if (get-text-property position 'chirp-reply-parent-id) "Go to parent post"
            "RET: open profile  x +: add to list  o: open in browser"))))))

(defun chirp-profile--show-preview (window buffer position handle &optional mouse)
  "Preview HANDLE at POSITION in BUFFER and WINDOW, optionally tracking MOUSE."
  (let ((timer chirp-profile--preview-timer))
    (cl-labels ((current ()
                  (and (eq timer chirp-profile--preview-timer) (window-live-p window)
                       (eq buffer (window-buffer window)) (not (active-minibuffer-window))
                       (with-current-buffer buffer (equal handle (chirp-profile--preview-handle position)))
                       (if mouse (equal handle (chirp-profile--mouse-handle window))
                         (and (eq window (selected-window)) (= position (window-point window))))))
                (show (user &optional _envelope)
                  (when (current)
                    (chirp-profile--display-preview window position user)
                    (when mouse
                      (setq chirp-profile--preview-timer
                            (run-at-time 0.15 0.15
                                         (lambda ()
                                           (unless (equal handle (chirp-profile--mouse-handle window))
                                             (chirp-profile--dismiss-preview)))))))))
      (when (current)
        (with-current-buffer buffer
          (save-excursion
            (goto-char position)
            (let* ((entry (chirp-entry-at-point))
                   (user (or (get-text-property position 'chirp-preview-user)
                             (and (equal handle (plist-get entry :handle)) entry))))
              (cond
               (user (show user))
               ((equal handle (plist-get entry :author-handle))
                (show (list :handle handle :name (plist-get entry :author-name)
                            :avatar-url (plist-get entry :author-avatar-url)
                            :blue-verified-p (plist-get entry :author-blue-verified-p)
                            :viewer-following-p (plist-get entry :author-following-p)
                            :bio (plist-get entry :author-bio))))
               (t (chirp-backend-user handle #'show #'ignore))))))))))

(defun chirp-profile--display-preview (window position user)
  "Display USER beside POSITION in WINDOW."
  (when-let* ((pos (posn-at-point position window))
              (xy (posn-x-y pos)))
    (let ((card (get-buffer-create " *Chirp author preview*")) (parent (window-frame window)))
      (with-current-buffer card
        (erase-buffer)
        (setq-local mode-line-format nil cursor-type nil)
        (chirp-render-insert-user-summary user 'compact)
        (goto-char (point-min)))
      (let* ((frame (make-frame `((parent-frame . ,parent) (visibility . nil)
                                  (minibuffer . nil) (no-accept-focus . t)
                                  (undecorated . t) (no-other-frame . t)
                                  (child-frame-border-width . 10) (internal-border-width . 10) (width . 48) (height . 2)
                                  (menu-bar-lines . 0) (tool-bar-lines . 0)
                                  (vertical-scroll-bars . nil))))
             (edges (window-inside-pixel-edges window))
             (y (+ (nth 1 edges) (cdr xy))))
        (setq chirp-profile--preview-frame frame)
        (set-window-buffer (frame-root-window frame) card)
        (fit-frame-to-buffer frame 10 1 48 18)
        (set-frame-position frame
                            (max 8 (min (+ (car edges) (car xy))
                                        (- (frame-pixel-width parent) (frame-pixel-width frame) 8)))
                            (if (< (+ y (frame-char-height parent) (frame-pixel-height frame) 16)
                                   (frame-pixel-height parent))
                                (+ y (frame-char-height parent) 8)
                              (max 8 (- y (frame-pixel-height frame) 8))))
        (make-frame-visible frame)))))

(defun chirp-profile-preview-at-point ()
  "Show a profile preview for the handle at point."
  (interactive)
  (when-let* (((display-graphic-p))
              (handle (chirp-profile--preview-handle)))
    (chirp-profile--dismiss-preview)
    (setq chirp-profile--preview-timer
          (run-at-time 0 nil #'chirp-profile--show-preview
                       (selected-window) (current-buffer) (point) handle))
    (add-hook 'pre-command-hook #'chirp-profile--dismiss-preview)))

(defun chirp-profile--reset-view-state ()
  "Clear profile buffer-local cache slots when replacing the current view."
  (setq-local chirp-profile--user nil
              chirp-profile--tweets nil
              chirp-profile--available-modes chirp-profile--base-modes))

(add-hook 'chirp--reset-view-hook #'chirp-profile--reset-view-state)

(defun chirp-profile-bio-at-point ()
  "Return the active profile if point is on its card and it has a bio."
  (and (eq (chirp-entry-at-point) chirp-profile--user)
       (plist-get chirp-profile--user :id)
       (chirp-first-nonblank (plist-get chirp-profile--user :bio))
       chirp-profile--user))

(defun chirp-profile-translate-bio (user language)
  "Translate USER's bio into LANGUAGE in the current profile card."
  (let ((buffer (current-buffer))
        (session (chirp-x-session-key)))
    (chirp-backend-translate
     (plist-get user :id) language
     (lambda (data _envelope)
       (when (and (buffer-live-p buffer) (equal session (chirp-x-session-key)))
         (with-current-buffer buffer
           (when (and (eq user chirp-profile--user)
                      (equal language (string-trim chirp-translation-language)))
             (plist-put user :bio-translation (cons language (chirp-get data "translation")))
             (chirp-render-refresh-entries (list (cons 'user (downcase (plist-get user :handle)))))
             (message "Translated to %s." language)))))
     nil (plist-get user :bio))))

(defun chirp-profile--title (handle mode)
  "Return a title for HANDLE profile subview MODE."
  (let ((base (format "@%s" (string-remove-prefix "@" handle))))
    (if (eq mode 'posts) base
      (format "%s · %s" base (capitalize (symbol-name mode))))))

(defun chirp-profile-user-list-title (kind name)
  "Return the user list title for KIND and NAME."
  (format "%s: %s" (pcase kind ('following "Following") ('members "Members") (_ "Followers")) name))

(defun chirp-profile-open-user-list (kind target &optional buffer item)
  "Open users of KIND for TARGET in BUFFER.  ITEM describes an X list."
  (let* ((id (string-remove-prefix "@" target))
         (title (chirp-profile-user-list-title kind (or (chirp-get item "name" "id") (concat "@" id))))
         (buffer (or buffer (chirp-buffer)))
         (refresh (lambda ()
                    (unless item (chirp-backend-invalidate-user id))
                    (chirp-profile-open-user-list kind id buffer item)))
         (fetch (pcase kind
                  ('followers (apply-partially #'chirp-backend-followers id))
                  ('following (apply-partially #'chirp-backend-following-users id))
                  ((or 'members 'subscribers) (apply-partially #'chirp-backend-list-users kind id)))))
    (chirp-open-paged-list
     buffer title refresh fetch
     (lambda (user)
       (if-let* (((eq kind 'members)) (handle (plist-get user :handle))) (downcase handle)
         (or (plist-get user :id) (plist-get user :handle))))
     (lambda (user) (chirp-render-insert-user-summary user (and item 'member)))
     "No users returned." #'chirp-media-prefetch-user (and item (list kind item)))))

(cl-defun chirp-profile--render
    (buffer title refresh user tweets current-mode modes
            &key from anchor-id timeline-ready next-cursor paging-pending status-message append-after)
  "Render USER and TWEETS into BUFFER with TITLE and REFRESH metadata.

FROM preserves the profile above that position.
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
       (unless from (chirp-render-insert-user-summary user t))
       (chirp-render-insert-profile-view-strip current-mode modes)
       (cond
        (tweets (chirp-render-insert-tweet-list tweets))
        (status-message (insert (propertize status-message 'face 'shadow) "\n"))
        (timeline-ready (chirp-render-insert-empty (format "No %s returned." (symbol-name current-mode))))
        (t (insert (propertize (format "Loading %s..." (symbol-name current-mode)) 'face 'shadow) "\n"))))
     from))
  (with-current-buffer buffer
    (setq-local chirp-profile--user user
                chirp-profile--tweets tweets
                chirp--profile-view-mode current-mode
                chirp-profile--available-modes modes
                chirp--profile-handle (plist-get user :handle)
                chirp--profile-switch-mode-function
                (lambda (target) (chirp-profile--switch-mode (plist-get user :handle) target buffer))
                chirp--cycle-subview-function
                (lambda () (chirp-profile--switch-mode (plist-get user :handle) :next buffer))
                chirp--timeline-next-cursor (unless paging-pending next-cursor)
                chirp--timeline-load-more-function (and timeline-ready next-cursor #'chirp-profile--load-more)
                chirp--timeline-exhausted-p (and timeline-ready (not next-cursor))
                chirp--rerender-function
                (lambda ()
                  (chirp-profile--render
                   buffer title refresh user tweets current-mode modes
                   :anchor-id (chirp-capture-point-anchor)
                   :timeline-ready timeline-ready :next-cursor next-cursor
                   :paging-pending paging-pending :status-message status-message)))
    (or (and anchor-id (chirp-restore-point-anchor anchor-id))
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
                     (let ((modes (or chirp-profile--available-modes '(posts))))
                       (nth (mod (1+ (or (cl-position chirp--profile-view-mode modes) 0))
                                 (length modes))
                            modes))
                   target))))
    (unless (eq mode (buffer-local-value 'chirp--profile-view-mode buffer))
      (with-current-buffer buffer (chirp-restore-point-anchor (list :tab mode)))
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
         (available-modes chirp-profile--base-modes)
         token saved-user saved-tweets timeline-next-cursor
         timeline-ready whoami-ready timeline-error-message
         content-prefetched displayed)
    (cl-labels
        ((fetch-content (requested)
           (chirp-profile--fetch-content
            requested clean-handle
            (lambda (tweets timeline-envelope)
              (when (and (eq mode requested) (chirp-request-current-p buffer token))
                (setq saved-tweets tweets timeline-ready t timeline-error-message nil
                      timeline-next-cursor (chirp-backend-envelope-next-cursor timeline-envelope))
                (update-status)
                (present-current)))
            (lambda (message)
              (when (and (eq mode requested) (chirp-request-current-p buffer token))
                (setq saved-tweets nil timeline-ready t timeline-next-cursor nil
                      timeline-error-message (format "Unable to load %s.\n\n%s"
                                                     (symbol-name mode) message))
                (update-status)
                (present-current)))
            chirp-profile-post-limit))
         (present-current ()
           (when (and saved-user timeline-ready whoami-ready)
             (with-current-buffer buffer (setq-local chirp--request-token nil)))
           (when saved-user
             (chirp-profile--render
              buffer title refresh saved-user saved-tweets mode available-modes
              :from (with-current-buffer buffer
                      (and displayed (eq saved-user chirp-profile--user)
                           (equal available-modes chirp-profile--available-modes)
                           (chirp--tabs-start)))
              :anchor-id (with-current-buffer buffer
                           (if displayed (chirp-capture-point-anchor)
                             (chirp--tab-anchor-at-point)))
              :timeline-ready timeline-ready :next-cursor timeline-next-cursor
              :paging-pending (not whoami-ready)
              :status-message (and timeline-ready timeline-error-message))
             (unless displayed
               (setq displayed t)
               (chirp-display-buffer buffer t)))
           (when (and saved-user timeline-ready (not content-prefetched))
             (setq content-prefetched t)
             (when saved-tweets (chirp-render-prepare-tweets saved-tweets buffer))))
         (update-status ()
           (cond
            (timeline-error-message
             (chirp-set-status buffer (format "%s failed" (capitalize (symbol-name mode))) 'error))
            ((and saved-user timeline-ready) (chirp-clear-status buffer))
            (saved-user
             (chirp-set-status buffer (format "Profile ready · loading %s..." (symbol-name mode))))
            (timeline-ready
             (chirp-set-status buffer (format "%s ready · loading profile..."
                                              (capitalize (symbol-name mode))))))))
      (let ((known-handle (chirp-backend-viewer-handle)))
        (when known-handle
          (setq available-modes (if (chirp-same-handle-p known-handle clean-handle)
                                    (append chirp-profile--base-modes '(likes))
                                  chirp-profile--base-modes)
                whoami-ready t)
          (when (and (eq mode 'likes) (not (memq 'likes available-modes)))
            (setq mode 'posts title (chirp-profile--title clean-handle mode))))
        (setq token (chirp-begin-background-request buffer title))
        (chirp-set-status buffer "Loading profile...")
        (with-current-buffer buffer
          (setq-local chirp--profile-switch-mode-function
                      (lambda (target) (chirp-profile--switch-mode clean-handle target buffer)))
          (when (and (chirp--tab-anchor-at-point) (not (eq mode chirp--profile-view-mode))
                     (chirp-same-handle-p clean-handle chirp--profile-handle))
            (setq saved-user chirp-profile--user available-modes chirp-profile--available-modes
                  displayed t)
            (when (memq 'likes available-modes) (setq whoami-ready t))))
        (when (or whoami-ready (not (eq mode 'likes)))
          (fetch-content mode))
        (if saved-user
            (unless timeline-ready (update-status) (present-current))
          (chirp-backend-user
           clean-handle
           (lambda (user _envelope)
             (when (chirp-request-current-p buffer token)
               (setq saved-user user)
               (plist-put saved-user :self-p (memq 'likes available-modes))
               (update-status)
               (present-current)
               (chirp-media-prefetch-user saved-user buffer)))
           (lambda (message)
             (when (chirp-request-current-p buffer token)
               (with-current-buffer buffer (setq-local chirp--request-token nil))
               (chirp-show-error buffer title refresh message)))))
        (unless whoami-ready
          (chirp-backend-whoami
           (lambda (user _envelope)
             (when (chirp-request-current-p buffer token)
               (let* ((previous-modes available-modes)
                      (was-likes (eq mode 'likes))
                      (modes (if (chirp-same-handle-p (plist-get user :handle) clean-handle)
                                 (append chirp-profile--base-modes '(likes))
                               chirp-profile--base-modes)))
                 (setq available-modes modes whoami-ready t)
                 (when saved-user (plist-put saved-user :self-p (memq 'likes modes)))
                 (when was-likes
                   (unless (memq mode modes)
                     (setq mode 'posts title (chirp-profile--title clean-handle mode)))
                   (fetch-content mode))
                 (when saved-user
                   (update-status)
                   (if (and displayed (equal previous-modes modes) (not was-likes))
                       (with-current-buffer buffer
                         (when timeline-ready (setq-local chirp--request-token nil))
                         (setq-local chirp--timeline-next-cursor timeline-next-cursor
                                     chirp--timeline-exhausted-p (and timeline-ready (not timeline-next-cursor))
                                     chirp--timeline-load-more-function
                                     (and timeline-ready timeline-next-cursor #'chirp-profile--load-more)
                                     chirp--rerender-function
                                     (lambda ()
                                       (chirp-profile--render
                                        buffer title refresh saved-user saved-tweets mode modes
                                        :anchor-id (chirp-capture-point-anchor)
                                        :timeline-ready timeline-ready :next-cursor timeline-next-cursor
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
  (chirp-profile-open-user-list 'followers handle buffer))

(defun chirp-profile-open-following-users (handle &optional buffer)
  "Open followed accounts for HANDLE in BUFFER."
  (interactive "sProfile handle: ")
  (chirp-profile-open-user-list 'following handle buffer))

(provide 'chirp-profile)

;;; chirp-profile.el ends here
