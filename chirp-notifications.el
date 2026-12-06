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

(defcustom chirp-notifications-interval 300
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

(defvar chirp-notifications--initialized nil
  "Non-nil after the first notification response establishes a baseline.")

(defvar chirp-notifications--seen-ids nil
  "Recently seen notification ids, newest first.")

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
        chirp-notifications--initialized nil
        chirp-notifications--seen-ids nil))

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
    (if buffer
        (chirp-open-paged-list
         buffer title (lambda () (chirp-notifications-open buffer tab))
         (lambda (ok fail cursor)
           (chirp-backend-notifications
            ok fail (max 1 chirp-notifications-max-results) cursor tab))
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
          (cl-flet ((finish ()
                      (when (eq poll chirp-notifications--checking)
                        (setq chirp-notifications--checking nil)
                        (equal session (chirp-x-session-key)))))
            (chirp-backend-notifications
             (lambda (items _)
               (when (finish)
                 (let (new ids)
                   (dolist (item items)
                     (when-let* ((id (chirp-get item "id")) ((not (member id ids))))
                       (push id ids)
                       (when (and chirp-notifications--initialized
                                  (not (member id chirp-notifications--seen-ids)))
                         (push item new))))
                   (setq chirp-notifications--seen-ids
                         (seq-take (delete-dups (append (nreverse ids) chirp-notifications--seen-ids))
                                   chirp-notifications--seen-limit)
                         chirp-notifications--initialized t)
                   (mapc #'chirp-notifications--notify new))))
             (lambda (reason)
               (when (finish) (message "Chirp notification check failed: %s" reason)))
             (max 1 chirp-notifications-max-results))))))))

;;;###autoload
(define-minor-mode chirp-notifications-mode
  "Poll X account activity and display native desktop notifications."
  :global t
  :group 'chirp
  (chirp-notifications-reset)
  (when chirp-notifications-mode
    (chirp-notifications-check))
  (chirp-notifications--reschedule-timer))

(provide 'chirp-notifications)

;;; chirp-notifications.el ends here
