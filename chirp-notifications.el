;;; chirp-notifications.el --- Desktop notifications for Chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Poll account activity and present new events as desktop notifications.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'chirp-render)
(require 'chirp-media)
(require 'chirp-x)
(require 'chirp-core)
(require 'chirp-backend)

(defvar chirp-notifications-mode)
(defvar chirp-notifications-interval)

(declare-function chirp-notifications "chirp" ())
(declare-function notifications-notify "notifications" (&rest params))

(defvar chirp-notifications--timer nil
  "Timer used by `chirp-notifications-mode'.")

(defun chirp-notifications--reschedule-timer ()
  "Restart `chirp-notifications--timer' when `chirp-notifications-mode' is active."
  (when (timerp chirp-notifications--timer)
    (cancel-timer chirp-notifications--timer))
  (setq chirp-notifications--timer
        (when (bound-and-true-p chirp-notifications-mode)
          (let ((interval (max 1 chirp-notifications-interval)))
            (run-at-time interval interval #'chirp-notifications-check)))))

(defcustom chirp-notifications-interval 60
  "Seconds between account activity checks."
  :type 'number
  :initialize #'custom-initialize-default
  :set (lambda (symbol value)
         (set-default symbol value)
         (chirp-notifications--reschedule-timer))
  :group 'chirp)

(defcustom chirp-notifications-max-results 20
  "Maximum number of recent activities checked each time."
  :type 'natnum
  :group 'chirp)

(defconst chirp-notifications--indent " "
  "Common left inset for notification entries.")

(defconst chirp-notifications--seen-limit 200
  "Maximum number of notification ids retained for deduplication.")

(defvar chirp-notifications--checking nil
  "Identity of the pending notification poll, or nil.")

(defvar chirp-notifications--session nil
  "Account owning the notification baseline and pending poll.")

(defvar chirp-notifications--seen-ids nil
  "Recently seen (ID . TIMESTAMP) pairs, newest first.")

(defvar chirp-notifications--unread 0
  "Latest notification badge count from X for the current account.")

(defconst chirp-notifications--mode-line-map
  (make-mode-line-mouse-map 'mouse-1 #'chirp-notifications))

(defconst chirp-notifications--mode-line
  '(:eval (when (> chirp-notifications--unread 0)
            (let ((bird (copy-sequence (chirp-render--icon 'nerd-icons-faicon "nf-fa-twitter" nil "Chirp")))
                  (count (propertize (number-to-string chirp-notifications--unread) 'face 'chirp-liked-metric-face)))
              (add-face-text-property 0 (length bird) '(:foreground "#1DA1F2") nil bird)
              (propertize (concat " " bird " " count)
                          'help-echo "mouse-1: Open Chirp notifications" 'mouse-face 'mode-line-highlight
                          'local-map chirp-notifications--mode-line-map)))))

(defun chirp-notifications--kind-style (notification)
  "Return the label and face for NOTIFICATION as a cons cell."
  (pcase (chirp-get notification "type")
    ("like" '("Like" . chirp-liked-metric-face))
    ("follow" '("Follow" . chirp-bookmarked-metric-face))
    ("retweet" '("Repost" . chirp-retweeted-metric-face))
    ("mention" '("Mention" . chirp-author-face))
    ("reply" '("Reply" . chirp-author-face))
    ("quote" '("Quote" . chirp-author-face))
    (_ '("Notification" . bold))))

(defun chirp-notifications--notify-macos (title body)
  "Display TITLE and BODY through AppleScript without source interpolation."
  (make-process
   :name "chirp-notification" :buffer nil :noquery t
   :sentinel (lambda (process _event)
               (when (and (memq (process-status process) '(exit signal))
                          (/= (process-exit-status process) 0))
                 (message "%s: %s" title body)))
   :command (list "/usr/bin/osascript"
                  "-e" "on run argv"
                  "-e" "display notification (item 2 of argv) with title (item 1 of argv)"
                  "-e" "end run" "--" title body)))

(defun chirp-notifications--notify (notification)
  "Display NOTIFICATION using the native platform backend."
  (let ((title (concat "Chirp · " (car (chirp-notifications--kind-style notification))))
        (body (substring-no-properties (or (chirp-get notification "message") ""))))
    (condition-case err
        (pcase system-type
          ('darwin (chirp-notifications--notify-macos title body))
          ('gnu/linux
           (if (require 'notifications nil t)
               (notifications-notify :app-name "Chirp" :title title :body body :timeout 5000)
             (message "%s: %s" title body)))
          (_ (message "%s: %s" title body)))
      (error
       (message "Chirp notification failed: %s" (error-message-string err))))))

(defun chirp-notifications-reset (&optional session)
  "Discard the pending poll and start a fresh baseline for SESSION."
  (setq chirp-notifications--session session
        chirp-notifications--checking nil
        chirp-notifications--seen-ids nil
        chirp-notifications--unread 0)
  (force-mode-line-update t))

(defun chirp-notifications--insert-row (item)
  "Insert notification ITEM as a tweet or a group activity."
  (if-let* ((tweet (chirp-get item "tweet")))
      (chirp-render-insert-tweet
       tweet (pcase (chirp-get item "type")
               ("quote" "quoted a post")
               ("mention" "mentioned you")
               (_ (if (chirp-get item "replyToViewer") "replied to you" "replied")))
       chirp-notifications--indent)
    (chirp-render-fit-entry #'chirp-notifications--insert-activity item)))

(defun chirp-notifications--insert-activity (item)
  "Insert a group activity entry for notification ITEM."
  (pcase-let* ((start (point))
               (id (chirp-get item "tweetId"))
               (post (chirp-get item "targetPost"))
               (actors (chirp-get item "actors"))
               (timestamp (when-let* ((ms (chirp-get item "timestampMs")))
                            (chirp-render-timestamp (cons ms 1000))))
               (`(,label . ,face) (chirp-notifications--kind-style item))
               (inset (chirp-render-insert-activity-icon
                       (chirp-get item "type") face chirp-notifications--indent))
               (prefix (or inset chirp-notifications--indent))
               (link (and id '(mouse-face highlight pointer hand help-echo "Open linked post"))))
    (if inset
        (progn
          (add-text-properties start (point) link)
          (chirp-render-insert-avatar-strip actors prefix t)
          (insert (if (and (display-images-p)
                           (or chirp-show-avatars (image-type-available-p 'svg)))
                      (propertize "\n" 'line-spacing chirp-render-media-line-spacing)
                    "\n")))
      (insert (apply #'propertize label 'face face link))
      (when timestamp (insert "  " timestamp))
      (insert "\n")
      (chirp-render-insert-avatar-strip actors prefix))
    (when-let* ((body (chirp-first-nonblank (chirp-get item "message"))))
      (let ((begin (point)))
        (insert body "\n")
        (when inset
          (when-let* ((name (plist-get (car actors) :name))
                      ((string-prefix-p name body)))
            (add-face-text-property begin (+ begin (length name)) 'bold))
          (when timestamp
            (save-excursion
              (goto-char begin)
              (end-of-line)
              (insert (propertize " · " 'face 'chirp-meta-face) timestamp))))))
    (when-let* ((text (chirp-first-nonblank (plist-get post :text))))
      (insert (propertize (truncate-string-to-width (string-clean-whitespace text) 80 nil nil "…")
                          'face 'chirp-meta-face) "\n"))
    (chirp-render-indent start (point) prefix)
    (put-text-property start (1+ start) 'line-prefix chirp-notifications--indent)
    (chirp-render-insert-notification-thumbnail (plist-get post :media) start)
    (chirp-render-mark-entry
     start (point) (list :kind 'activity :id (chirp-get item "id") :tweet-id id
                         :url (and id (format "https://x.com/i/status/%s" id))))
    (chirp-render-insert-entry-separator chirp-notifications--indent)))

(defun chirp-notifications-open (&optional buffer tab)
  "Show the X notifications TAB in BUFFER.  TAB defaults to All."
  (let* ((tab (or tab "All"))
         (kind (list 'notifications tab))
         (title (if (equal tab "All") "Notifications" (concat "Notifications · " tab))))
    (when (and (null buffer) (equal tab "All") (> chirp-notifications--unread 0))
      (setq buffer (chirp-buffer kind))
      (chirp-display-buffer buffer))
    (if buffer
        (chirp-open-paged-list
         buffer title (lambda () (chirp-notifications-open buffer tab))
         (lambda (ok fail cursor)
           (let ((token (buffer-local-value 'chirp--request-token buffer))
                 (session (chirp-x-session-key)))
             (chirp-backend-notifications
              (lambda (items envelope)
                (funcall ok items envelope)
                (when-let* ((top (chirp-get envelope "topCursor"))
                            ((and (equal tab "All") (not cursor)
                                  (> (or (chirp-get envelope "unreadCount") chirp-notifications--unread) 0)
                                  (chirp-request-current-p buffer token)
                                  (get-buffer-window buffer 'visible)
                                  (equal session (chirp-x-session-key)))))
                  (chirp-backend-read-notifications
                   top (lambda (_)
                         (when (and chirp-notifications-mode
                                    (equal session (chirp-x-session-key)))
                           (setq chirp-notifications--checking nil)
                           (chirp-notifications-check))))))
              fail (max 1 chirp-notifications-max-results) cursor tab)))
         (lambda (item) (chirp-get item "id"))
         #'chirp-notifications--insert-row "No recent notifications."
         (lambda (item buf)
           (if-let* ((tweet (chirp-get item "tweet")))
               (chirp-render-prepare-tweets (list tweet) buf)
             (dolist (actor (chirp-get item "actors")) (chirp-media-prefetch-user actor buf))
             (when-let* (chirp-show-tweet-media
                         (media (car (plist-get (chirp-get item "targetPost") :media))))
               (chirp-media-prefetch-media media buf))))
         kind
         (lambda ()
           (chirp-notifications-open
            (unless (chirp--menu-view-p) (current-buffer))
            (pcase tab ("All" "Verified") ("Verified" "Mentions") (_ "All"))))
         nil (lambda (item) (gethash (chirp-get item "tweetId") chirp-deleted-posts)))
      (chirp-visit-view kind (lambda (view) (chirp-notifications-open view tab))))))

(defun chirp-notifications--announce (items)
  "Record unread ITEMS and announce activity added since the previous check."
  (let (new ids)
    (dolist (item items)
      (when-let* (((chirp-get item "unread"))
                  (id (chirp-get item "id"))
                  (key (cons id (chirp-get item "timestampMs")))
                  ((not (member key ids))))
        (push key ids)
        (unless (member key chirp-notifications--seen-ids)
          (push item new))))
    (setq chirp-notifications--seen-ids
          (seq-take (delete-dups (append (nreverse ids) chirp-notifications--seen-ids))
                    chirp-notifications--seen-limit))
    (mapc #'chirp-notifications--notify new)))

(defun chirp-notifications-check ()
  "Check once for new account activity."
  (interactive)
  (when (and (not chirp-notifications-mode)
             (called-interactively-p 'interactive))
    (user-error "Enable chirp-notifications-mode first"))
  (when chirp-notifications-mode
    (let ((session (chirp-x-session-key)))
      (unless (equal session chirp-notifications--session)
        (chirp-notifications-reset session))
      (when (and session (not chirp-notifications--checking))
        (let ((poll (setq chirp-notifications--checking (gensym))))
          (cl-labels ((active () (and (eq poll chirp-notifications--checking)
                                      (equal session (chirp-x-session-key))))
                      (fail (reason)
                        (when (active)
                          (setq chirp-notifications--checking nil)
                          (message "Chirp notification check failed: %s" reason))))
            (chirp-backend-notification-count
             (lambda (count)
               (when (active)
                 (unless (= count chirp-notifications--unread)
                   (setq chirp-notifications--unread count)
                   (force-mode-line-update t))
                 (if (zerop count)
                     (setq chirp-notifications--checking nil)
                   (chirp-backend-notifications
                    (lambda (items _)
                      (when (active)
                        (setq chirp-notifications--checking nil)
                        (chirp-notifications--announce items)))
                    #'fail (max 1 chirp-notifications-max-results)))))
             #'fail)))))))

;;;###autoload
(define-minor-mode chirp-notifications-mode
  "Poll X account activity and display native desktop notifications."
  :global t
  :group 'chirp
  (chirp-notifications-reset)
  (if chirp-notifications-mode
      (progn
        (add-to-list 'global-mode-string chirp-notifications--mode-line t)
        (chirp-notifications-check))
    (setq global-mode-string (delete chirp-notifications--mode-line global-mode-string)))
  (chirp-notifications--reschedule-timer))

(provide 'chirp-notifications)

;;; chirp-notifications.el ends here
