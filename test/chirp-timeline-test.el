;;; chirp-timeline-test.el --- Tests for timeline loading -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'chirp-core)
(require 'chirp-timeline)
(require 'chirp)

(ert-deftest chirp-opens-home-after-sign-in ()
  "Fetch a fresh Home buffer after switching sessions, and reuse within one."
  (save-window-excursion
    (let ((session "first") (requests 0) complete views)
      (unwind-protect
          (cl-letf (((symbol-function 'chirp-x-credentials)
                     (lambda () (and session '(:auth-token "a" :ct0 "c" :bearer-token "b"))))
                    ((symbol-function 'chirp-x-session-key) (lambda () session))
                    ((symbol-function 'chirp--sign-in)
                     (lambda (command args)
                       (setq complete (lambda () (apply command args)))))
                    ((symbol-function 'chirp-backend-feed)
                     (lambda (ok &rest _)
                       (cl-incf requests)
                       (funcall ok nil nil)
                       (push (current-buffer) views))))
            (chirp)
            (setq session nil)
            (call-interactively #'chirp)
            (should (= requests 1))
            (setq session "second")
            (funcall complete)
            (should (= requests 2))
            (should-not (eq (car views) (cadr views)))
            (chirp)
            (should (= requests 2))
            (should (eq (window-buffer) (car views))))
        (mapc #'kill-buffer views)))))

(ert-deftest chirp-timeline-reload-primary-drops-rows-no-longer-returned-by-x ()
  "A relationship change must replace both persistent feeds, including old rows."
  (let ((home (chirp-buffer))
        (following (chirp-buffer))
        (posts '((:kind tweet :id "old" :text "old post")))
        (chirp-thread-spam-rules-file nil))
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () 'account))
                    ((symbol-function 'chirp-backend-feed)
                     (lambda (ok &rest _) (funcall ok posts nil))))
            (chirp-timeline--open 'home :buffer home)
            (chirp-timeline--open 'following :buffer following)
            (setq posts '((:kind tweet :id "new" :text "new post")))
            (chirp-timeline-reload-primary)
            (should (eq (window-buffer) following))
            (dolist (buffer (list home following))
              (with-current-buffer buffer
                (should (chirp-entry-position-by-id "new"))
                (should-not (chirp-entry-position-by-id "old"))))))
      (kill-buffer home)
      (kill-buffer following))))

(ert-deftest chirp-buffer-creates-fresh-view-buffers ()
  "Each `chirp-buffer' call should return a fresh buffer."
  (let ((buffer-a (chirp-buffer))
        (buffer-b (chirp-buffer)))
    (unwind-protect
        (progn
          (should (buffer-live-p buffer-a))
          (should (buffer-live-p buffer-b))
          (should-not (eq buffer-a buffer-b))
          (chirp--apply-buffer-name buffer-a "For You")
          (should (string= (buffer-name buffer-a) "*chirp: For You*")))
      (dolist (buffer (list buffer-a buffer-b))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest chirp-quit-current-buffer-keeps-main-timeline-buffers ()
  "Quitting For You/Following should keep the timeline buffer alive."
  (let ((previous (generate-new-buffer "*chirp-prev*"))
        (timeline (generate-new-buffer " *chirp-home*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer previous)
          (switch-to-buffer timeline)
          (with-current-buffer timeline
            (chirp-view-mode)
            (setq-local chirp--timeline-kind 'home))
          (chirp-quit-current-buffer)
          (should (eq (window-buffer (selected-window)) previous))
          (should (buffer-live-p timeline)))
      (dolist (buffer (list previous timeline))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest chirp-quit-current-buffer-kills-secondary-chirp-views ()
  "Quitting secondary Chirp views should still kill the current buffer."
  (let ((previous (generate-new-buffer "*chirp-prev*"))
        (detail (generate-new-buffer " *chirp-detail*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer previous)
          (switch-to-buffer detail)
          (with-current-buffer detail
            (chirp-view-mode)
            (setq-local chirp--timeline-kind nil)
            (setq-local chirp--view-title "Thread"))
          (chirp-quit-current-buffer)
          (should (eq (window-buffer (selected-window)) previous))
          (should-not (buffer-live-p detail)))
      (dolist (buffer (list previous detail))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest chirp-collect-top-level-tweets-hides-promoted-posts ()
  "Promoted tweets should be dropped when filtering is enabled."
  (let ((chirp-hide-promoted-posts t))
    (should (equal (mapcar (lambda (tweet) (plist-get tweet :id))
                           (chirp-collect-top-level-tweets
                            (list '(("id" . "1")
                                    ("text" . "normal")
                                    ("author" . (("screenName" . "alice")
                                                 ("name" . "Alice"))))
                                  '(("id" . "2")
                                    ("text" . "ad")
                                    ("isPromoted" . t)
                                    ("author" . (("screenName" . "brand")
                                                 ("name" . "Brand")))))))
                   '("1")))))

(ert-deftest chirp-collect-top-level-tweets-can-keep-promoted-posts ()
  "Promoted tweets should remain visible when filtering is disabled."
  (let ((chirp-hide-promoted-posts nil))
    (should (equal (mapcar (lambda (tweet) (plist-get tweet :id))
                           (chirp-collect-top-level-tweets
                            (list '(("id" . "1")
                                    ("text" . "normal")
                                    ("author" . (("screenName" . "alice")
                                                 ("name" . "Alice"))))
                                  '(("id" . "2")
                                    ("text" . "ad")
                                    ("isPromoted" . t)
                                    ("author" . (("screenName" . "brand")
                                                 ("name" . "Brand")))))))
                   '("1" "2")))))

(ert-deftest chirp-browse-url-routes-supported-links-and-keeps-the-browser-command ()
  (let* (opened external
         (browse-url-handlers '((chirp-url-target . chirp-open-url)))
         (browse-url-browser-function (lambda (url &rest _) (setq external url))))
    (cl-letf (((symbol-function 'chirp--open)
               (lambda (&rest target) (setq opened target))))
      (dolist (case '(("https://fixupx.com/alice/status/42/photo/1?s=20" chirp-thread-open "42" "42")
                      ("https://x.com/i/web/status/42" chirp-thread-open "42" "42")
                      ("https://x.com?src=share" chirp-timeline-open-home)
                      ("https://x.com/search?q=a;b%2Bc" chirp-timeline-open-search "a;b+c" nil nil)
                      ("https://twitter.com/alice/followers" chirp-profile-open-followers "alice")
                      ("https://x.com/i/lists/12" chirp-timeline-open-list "12")
                      ("https://x.com/search?q=%E4%B8%AD+%2B&f=live" chirp-timeline-open-search "中 +" nil "Latest")))
        (browse-url (car case))
        (should (equal opened (cdr case))))
      (dolist (url '("https://x.com/settings" "https://x.com/settings/status/42"
                     "https://x.com.example.org/alice/status/42"))
        (browse-url url)
        (should (equal external url))
        (should-error (chirp-open-url url) :type 'user-error))
      (with-temp-buffer
        (chirp-view-mode)
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet
           '(:id "42" :kind tweet :text "Example" :url "https://x.com/alice/status/42")))
        (goto-char (point-min))
        (search-forward "Example")
        (call-interactively (key-binding (kbd "o")))
        (should (equal external "https://x.com/alice/status/42"))))))

(ert-deftest chirp-scroll-loads-older-bookmarks-once-and-keeps-the-read-position ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((chirp-auto-load-distance 0)
            (account "first-account")
            (first '(:id "1" :text "First" :kind tweet))
            (second '(:id "2" :text "Second" :kind tweet))
            (third '(:id "3" :text "Third" :kind tweet))
            (window (selected-window)) success failure visible-end requests)
        (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () account))
                  ((symbol-function 'chirp-backend-bookmarks)
                   (lambda (ok err _limit cursor)
                     (push cursor requests)
                     (setq success ok failure err)))
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                  ((symbol-function 'window-end) (lambda (&rest _) visible-end)))
          (cl-flet ((scroll ()
                      (let (deferred)
                        (cl-letf (((symbol-function 'run-at-time)
                                   (lambda (_time _repeat fn &rest args)
                                     (push (cons fn args) deferred))))
                          (run-hook-with-args 'window-scroll-functions window (window-start window)))
                        (dolist (call deferred) (apply (car call) (cdr call))))))
            (chirp-timeline-open-bookmarks (current-buffer))
            (funcall success (list first second) '(("pagination" ("nextCursor" . "page2"))))
            (setq visible-end (point-min))
            (scroll)
            (should (equal requests '(nil)))
            (setq visible-end (point-max) account "another-account")
            (scroll)
            (should-error (call-interactively (key-binding (kbd "N"))) :type 'user-error)
            (should (equal requests '(nil)))
            (setq account "first-account")
            (let ((chirp-auto-load-distance nil)) (scroll))
            (should (equal requests '(nil)))
            (scroll)
            (scroll)
            (should (equal requests '("page2" nil)))
            (search-forward "Second")
            (let ((position (point)))
              (funcall success (list third) '(("pagination" ("nextCursor" . "page3"))))
              (should (= (point) position))
              (should (equal (chirp-entry-id-at-point) "2"))
              (should (search-forward "Third")))
            (setq visible-end (point-max))
            (scroll)
            (funcall failure "Try again")
            (scroll)
            (should (equal requests '("page3" "page2" nil)))
            (call-interactively (key-binding (kbd "N")))
            (should (equal requests '("page3" "page3" "page2" nil)))))))))

(ert-deftest chirp-refresh-after-account-switch-drops-old-posts-even-if-the-request-fails ()
  (with-temp-buffer
    (let ((account "one") ok fail cursors)
      (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () account))
                ((symbol-function 'chirp-backend-feed)
                 (lambda (success _following error _limit cursor)
                   (push cursor cursors)
                   (setq ok success fail error)))
                ((symbol-function 'chirp-display-buffer) #'ignore)
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
        (chirp-timeline--open 'home :buffer (current-buffer))
        (funcall ok '((:kind tweet :id "1" :text "First account"))
                 '(("pagination" ("nextCursor" . "one-cursor"))))
        (setq account "two")
        (call-interactively (key-binding (kbd "g")))
        (funcall fail "Offline")
        (should-not (chirp-timeline--buffer-tweets (current-buffer)))
        (should-not chirp--timeline-next-cursor)
        (call-interactively (key-binding (kbd "g")))
        (funcall ok '((:kind tweet :id "2" :text "Second account")) nil)
        (should (equal cursors '(nil nil nil)))
        (should (equal (mapcar #'chirp-tweet-key (chirp-timeline--buffer-tweets (current-buffer)))
                       '("2")))))))

(ert-deftest chirp-bookmarks-loads-the-next-page ()
  "Continue bookmarks from the last row and append only new entries."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (one '(:id "1" :text "First" :kind tweet))
          (two '(:id "2" :text "Second" :kind tweet))
          calls)
      (cl-letf (((symbol-function 'chirp-backend-bookmarks)
                 (lambda (success _error _limit cursor)
                   (push cursor calls)
                   (if cursor
                       (funcall success (list one two) nil)
                     (funcall success (list one)
                              '(("pagination" . (("nextCursor" . "page2"))))))))
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                ((symbol-function 'chirp-display-buffer) #'ignore))
        (chirp-timeline-open-bookmarks buffer)
        (chirp-next-entry)
        (should (equal calls '("page2" nil)))
        (should (equal (mapcar #'chirp-tweet-key
                               (chirp-timeline--buffer-tweets buffer))
                       '("1" "2")))
        (chirp-load-more)
        (should (= (length calls) 2))))))

(ert-deftest chirp-load-more-stops-when-timeline-is-exhausted ()
  "Loading more should short-circuit once the timeline is exhausted."
  (with-temp-buffer
    (chirp-view-mode)
    (setq-local chirp--timeline-kind 'home
                chirp--timeline-load-more-function #'chirp-timeline--load-more)
    (setq-local chirp--timeline-limit 20)
    (setq-local chirp--timeline-exhausted-p t)
    (let ((open-called nil)
          (last-message nil))
      (cl-letf (((symbol-function 'chirp-x-session-key) #'ignore)
                ((symbol-function 'chirp-timeline--open)
                 (lambda (&rest _args)
                   (setq open-called t)))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq last-message (apply #'format format-string args)))))
        (chirp-load-more))
      (should-not open-called)
      (should (equal last-message "No older posts.")))))

(ert-deftest chirp-status-appears-in-mode-line ()
  "Persistent Chirp status should stay visible in the mode line."
  (with-temp-buffer
    (chirp-view-mode)
    (cl-letf (((symbol-function 'run-with-timer)
               (lambda (&rest _args)
                 'chirp-test-timer))
              ((symbol-function 'timerp)
               (lambda (value)
                 (eq value 'chirp-test-timer)))
              ((symbol-function 'cancel-timer) #'ignore)
              ((symbol-function 'float-time)
               (lambda (&optional _time)
                 100.0)))
      (chirp-set-status (current-buffer) "Loading thread...")
      (setq-local chirp--status-start-time 97.5)
      (let ((rendered (chirp--mode-line-status-string)))
        (should (string-match-p "Loading thread\\.\\.\\." rendered))
        (should (string-match-p "2\\.5s" rendered)))
      (chirp-clear-status (current-buffer))
      (should-not (chirp--mode-line-status-string)))))

(ert-deftest chirp-refresh-error-preserves-view-and-point ()
  (with-temp-buffer
    (chirp-view-mode)
    (setq-local chirp--view-title "Thread")
    (let ((inhibit-read-only t))
      (insert (propertize "existing post" 'chirp-entry-start t)))
    (goto-char 5)
    (chirp-set-status (current-buffer) "Loading thread")
    (chirp-show-error (current-buffer) "Thread" #'ignore "HTTP 503")
    (should (equal (buffer-string) "existing post"))
    (should (= (point) 5))
    (should-not chirp--status-timer)
    (should (equal (chirp--mode-line-status-string) " · HTTP 503 · g retry"))))

(ert-deftest chirp-timeline-prepares-media-on-fetch-and-preserves-status-on-redraw ()
  "Media arriving during pagination should only redraw the existing posts."
  (with-temp-buffer
    (let ((one '(:kind tweet :id "1")) (two '(:kind tweet :id "2"))
          success prepared)
      (cl-letf (((symbol-function 'chirp-backend-bookmarks)
                 (lambda (ok &rest _) (setq success ok)))
                ((symbol-function 'chirp-display-buffer) #'ignore)
                ((symbol-function 'chirp-render-prepare-tweets)
                 (lambda (tweets _buffer) (push tweets prepared))))
        (chirp-timeline-open-bookmarks (current-buffer))
        (funcall success (list one) '(("pagination" ("nextCursor" . "older"))))
        (should-not chirp--status-text)
        (chirp-load-more)
        (funcall chirp--rerender-function)
        (should (eq chirp--status-kind 'loading))
        (should (equal prepared (list (list one))))
        (funcall success (list one two) nil)
        (funcall chirp--rerender-function)
        (should (equal prepared (list (list two) (list one))))
        (should (eq chirp--status-kind 'info))))))

(ert-deftest chirp-timeline-pagination-only-renders-new-entries ()
  "Appending a page preserves existing text and cross-page reply context."
  (let* ((first '(:id "1" :kind tweet :text "Parent" :author-handle "alice"))
         (reply '(:id "2" :kind tweet :text "Reply" :reply-to-id "1"))
         (buffer (generate-new-buffer " *chirp-append*"))
         prefetched)
    (unwind-protect
        (with-current-buffer buffer
          (chirp-timeline--render buffer "Bookmarks" #'ignore (list first)
                                  :kind 'bookmarks :limit 1 :next-cursor "next")
          (let ((inhibit-read-only t))
            (put-text-property (point-min) (1+ (point-min)) 'old-page t))
          (cl-letf (((symbol-function 'chirp-display-buffer) #'ignore)
                    ((symbol-function 'chirp-media-prefetch-tweets)
                     (lambda (tweets _buffer) (setq prefetched tweets)))
                    ((symbol-function 'chirp-backend-bookmarks)
                     (lambda (ok _fail _limit cursor)
                       (should (equal cursor "next"))
                       (funcall ok (list first reply) nil))))
            (chirp-timeline--load-more))
          (should (get-text-property (point-min) 'old-page))
          (should (equal prefetched (list reply)))
          (should (equal (chirp-timeline--buffer-tweets buffer) (list first reply)))
          (let ((appended (buffer-substring-no-properties (point-min) (point-max))))
            (funcall chirp--rerender-function)
            (should (equal appended (buffer-substring-no-properties
                                     (point-min) (point-max))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest chirp-timeline-handle-feed-success-keeps-view-when-no-growth ()
  "Loading more should keep the current view when the response adds nothing."
  (let ((buffer (generate-new-buffer " *chirp-timeline-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (chirp-view-mode)
          (setq-local chirp--request-token 'token)
          (let ((render-called nil)
                (last-message nil))
            (cl-letf (((symbol-function 'chirp-timeline--render)
                       (lambda (&rest _args)
                         (setq render-called t)))
                      ((symbol-function 'message)
                       (lambda (format-string &rest args)
                         (setq last-message (apply #'format format-string args)))))
              (chirp-timeline--handle-feed-success
               buffer
               "For You"
               #'ignore
               (list (list :id "1") (list :id "2"))
               :kind 'home
               :limit 40
               :anchor-id "2"
               :loading-more t
               :refreshing nil
               :previous-tweets (list (list :id "1") (list :id "2"))
               :previous-next-cursor nil
               :envelope nil))
            (should-not render-called)
            (should chirp--timeline-exhausted-p)
            (should-not chirp--request-token)
            (should (equal last-message "No older posts."))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-timeline-refresh-merges-newer-posts-at-top ()
  "Refreshing should prepend newer tweets and keep older visible tweets."
  (let ((render-args nil)
        (last-message nil))
    (cl-letf (((symbol-function 'chirp-timeline--render)
               (lambda (&rest args)
                 (setq render-args args)))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (setq last-message (apply #'format format-string args)))))
      (chirp-timeline--handle-feed-success
       (current-buffer)
       "Following"
       #'ignore
       (list (list :id "3") (list :id "2"))
       :kind 'following
       :limit 20
       :anchor-id "2"
       :loading-more nil
       :refreshing t
       :previous-tweets (list (list :id "2") (list :id "1"))
       :previous-next-cursor nil
       :envelope nil))
    (should render-args)
    (should (equal (mapcar (lambda (tweet) (plist-get tweet :id))
                           (nth 3 render-args))
                   '("3" "2" "1")))
    (should-not (plist-get (nthcdr 4 render-args) :anchor-id))
    (should (eq (plist-get (nthcdr 4 render-args) :exhausted-p) t))
    (should (equal last-message "1 new post."))))

(ert-deftest chirp-timeline-refresh-of-empty-home-loads-older-posts ()
  (save-window-excursion
    (with-temp-buffer
      (let ((view (current-buffer)) requests success notice)
        (cl-letf (((symbol-function 'chirp-backend-feed)
                   (lambda (ok _following _err _count cursor)
                     (push cursor requests)
                     (setq success ok))))
          (chirp-timeline--open 'home :buffer view)
          (funcall success nil nil)
          (chirp-refresh)
          (cl-letf (((symbol-function 'message)
                     (lambda (format &rest args) (setq notice (apply #'format format args)))))
            (funcall success '((:kind tweet :id "12")) '((nextCursor . "older"))))
          (chirp-load-more)
          (should (equal requests '("older" nil nil)))
          (should (equal notice "1 new post."))
          (funcall success '((:kind tweet :id "11")) nil)
          (should (equal (mapcar #'chirp-tweet-key (chirp-timeline--buffer-tweets view))
                         '("12" "11"))))))))

(ert-deftest chirp-timeline-refresh-reports-no-new-posts ()
  "Refreshing should say when nothing new was added and avoid a rerender."
  (let ((buffer (generate-new-buffer " *chirp-refresh-no-change*")))
    (unwind-protect
        (with-current-buffer buffer
          (chirp-view-mode)
          (setq-local chirp--timeline-kind 'home)
          (setq-local chirp--timeline-limit 20)
          (setq-local chirp--timeline-next-cursor nil)
          (let ((render-called nil)
                (last-message nil))
            (cl-letf (((symbol-function 'chirp-timeline--render)
                       (lambda (&rest _args)
                         (setq render-called t)))
                      ((symbol-function 'message)
                       (lambda (format-string &rest args)
                         (setq last-message (apply #'format format-string args)))))
              (chirp-timeline--handle-feed-success
               buffer
               "For You"
               #'ignore
               (list (list :id "2") (list :id "1"))
               :kind 'home
               :limit 20
               :anchor-id "2"
               :loading-more nil
               :refreshing t
               :previous-tweets (list (list :id "2") (list :id "1"))
               :previous-next-cursor nil
               :envelope nil))
            (should-not render-called)
            (should (equal last-message "No new posts."))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-home-refresh-lands-on-first-new-post-and-continues-its-page ()
  (save-window-excursion
    (with-temp-buffer
      (let ((chirp-timeline-refresh-max-results 2)
            (chirp-thread-spam-keywords nil)
            (a '(:kind tweet :id "a")) (b '(:kind tweet :id "b"))
            (x '(:kind tweet :id "x")) (y '(:kind tweet :id "y"))
            page remote-cursor requests)
        (cl-letf (((symbol-function 'chirp-x-graphql-request)
                   (lambda (_op vars ok &rest _)
                     (push (cdr (assoc "cursor" vars)) requests)
                     (funcall ok (cons page remote-cursor))))
                  ((symbol-function 'chirp-backend--timeline-page)
                   (lambda (payload &rest _) payload))
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
          (setq page (list a b) remote-cursor "old-feed")
          (chirp-timeline--open 'home :buffer (current-buffer))
          ;; The complete ranked response precedes the old reading history.
          (setq page (list b x y) remote-cursor "after-x")
          (call-interactively (key-binding (kbd "g")))
          (should (equal (chirp-entry-id-at-point) "x"))
          (should (= (window-start) (point)))
          (should (equal (mapcar #'chirp-tweet-key (chirp-timeline--buffer-tweets (current-buffer)))
                         '("b" "x" "y" "a")))
          (should (equal requests '(nil nil)))
          (should (equal chirp--timeline-next-cursor "after-x"))
          ;; This head is all repeats; the same response already contains z.
          (setq page (list b x '(:kind tweet :id "z")) remote-cursor "after-z")
          (call-interactively (key-binding (kbd "g")))
          (should (equal (chirp-entry-id-at-point) "z"))
          (should (= (window-start) (point)))
          (setq page (list '(:kind tweet :id "last")) remote-cursor nil)
          (chirp-load-more)
          (should (equal requests '("after-z" nil nil nil)))
          (should (chirp-entry-position-by-id "last")))))))

(ert-deftest chirp-home-refresh-with-only-repeats-preserves-the-reading-window ()
  (save-window-excursion
    (with-temp-buffer
      (let ((chirp-thread-spam-keywords nil)
            (envelope '((nextCursor . "bottom")))
            success failure requests)
        (cl-letf (((symbol-function 'chirp-backend-feed)
                   (lambda (ok _following fail _count cursor)
                     (push cursor requests)
                     (setq success ok failure fail)))
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
          (chirp-timeline--open 'home :buffer (current-buffer))
          (funcall success '((:kind tweet :id "a") (:kind tweet :id "b")
                             (:kind tweet :id "c")) envelope)
          (chirp-load-more :scroll)
          (funcall failure "Offline")
          (call-interactively (key-binding (kbd "g")))
          ;; The reader can keep moving while the request is in flight.
          (set-window-start nil (chirp-entry-position-by-id "b"))
          (goto-char (1+ (chirp-entry-position-by-id "c")))
          (funcall success '((:kind tweet :id "c" :text "Updated")
                             (:kind tweet :id "a")) envelope)
          (should (equal (chirp-capture-point-anchor) '(:entry-id "c" :offset 1)))
          (should (= (window-start) (chirp-entry-position-by-id "b")))
          (should (equal (mapcar #'chirp-tweet-key (chirp-timeline--buffer-tweets (current-buffer)))
                         '("a" "b" "c")))
          (should (string-match-p "Updated" (buffer-string)))
          (cl-letf (((symbol-function 'window-end) (lambda (&rest _) (point-max))))
            (chirp--load-visible-page (selected-window) (current-buffer) "bottom"))
          (should (equal requests '("bottom" nil "bottom" nil))))))))

(ert-deftest chirp-timeline-refresh-skips-rerender-when-page-is-unchanged ()
  "Refreshing should avoid a full rerender when the visible page is unchanged."
  (let ((buffer (generate-new-buffer " *chirp-refresh-skip*")))
    (unwind-protect
        (with-current-buffer buffer
          (chirp-view-mode)
          (setq-local chirp--timeline-kind 'home)
          (setq-local chirp--timeline-limit 20)
          (setq-local chirp--timeline-next-cursor "cursor-next")
          (setq-local chirp--timeline-exhausted-p nil)
          (setq-local chirp--request-token 'token)
          (let ((render-called nil)
                (last-message nil))
            (cl-letf (((symbol-function 'chirp-timeline--render)
                       (lambda (&rest _args)
                         (setq render-called t)))
                      ((symbol-function 'message)
                       (lambda (format-string &rest args)
                         (setq last-message (apply #'format format-string args)))))
              (chirp-timeline--handle-feed-success
               buffer
               "For You"
               #'ignore
               (list (list :id "2") (list :id "1"))
               :kind 'home
               :limit 20
               :anchor-id "2"
               :loading-more nil
               :refreshing t
               :previous-tweets (list (list :id "2") (list :id "1"))
               :previous-next-cursor "cursor-next"
               :envelope nil))
            (should-not render-called)
            (should-not chirp--request-token)
            (should chirp--timeline-exhausted-p)
            (should-not chirp--timeline-next-cursor)
            (should (equal last-message "No new posts."))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-timeline-render-displays-buffer-when-ready ()
  "Rendering a fetched timeline should display the target buffer."
  (let ((buffer (generate-new-buffer " *chirp-display-test*"))
        displayed)
    (unwind-protect
        (cl-letf (((symbol-function 'chirp-render-into-buffer)
                   (lambda (target _title _refresh render-fn)
                     (with-current-buffer target
                       (chirp-view-mode)
                       (let ((inhibit-read-only t))
                         (erase-buffer)
                         (funcall render-fn)))))
                  ((symbol-function 'chirp-render-insert-tweet-list)
                   (lambda (_tweets)
                     (insert "tweet\n")))
                 ((symbol-function 'chirp-display-buffer)
                   (lambda (target)
                     (setq displayed target)))
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
          (chirp-timeline--render
           buffer "For You" #'ignore (list (list :id "1"))
           :kind 'home
           :limit 20
           :display-p t))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))
    (should (eq displayed buffer))))

(ert-deftest chirp-timeline-open-likes-resolves-current-user-before-fetching ()
  "Liked view should resolve the current handle before fetching likes."
  (let ((buffer (generate-new-buffer " *chirp-liked-test*"))
        whoami-called
        likes-handle
        render-args)
    (unwind-protect
        (cl-letf (((symbol-function 'chirp-begin-background-request)
                   (lambda (_buffer _title)
                     'token))
                  ((symbol-function 'chirp-request-current-p)
                   (lambda (_buffer _token)
                     t))
                  ((symbol-function 'chirp-backend-whoami)
                   (lambda (callback &optional _errback)
                     (setq whoami-called t)
                     (funcall callback '(:handle "alice") nil)))
                  ((symbol-function 'chirp-backend-likes)
                   (lambda (handle callback &optional _errback _limit _cursor)
                     (setq likes-handle handle)
                     (funcall callback (list (list :id "1")) nil)))
                  ((symbol-function 'chirp-timeline--render)
                   (lambda (&rest args)
                     (setq render-args args))))
          (chirp-timeline-open-likes nil buffer)
          (should whoami-called)
          (should (equal likes-handle "alice"))
          (should (equal (nth 1 render-args) "Liked: @alice"))
          (should (equal (nth 3 render-args) '((:id "1")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-timeline-open-list-prompts-from-accessible-lists ()
  "List selection should prompt with accessible lists and open the chosen id."
  (let ((buffer (generate-new-buffer " *chirp-list-picker-test*"))
        captured-target
        render-args
        seen-prompt
        seen-collection)
    (unwind-protect
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (_delay _repeat fn &rest args) (apply fn args)))
                  ((symbol-function 'chirp-backend-lists)
                   (lambda (callback &optional _errback)
                     (funcall callback
                     '((("id" . "1956792682412345678")
                        ("name" . "Emacs")
                        ("mode" . "private")
                        ("sources" . ("owned"))
                        ("owner" . (("screenName" . "lucius"))))) nil)))
                  ((symbol-function 'completing-read)
                   (lambda (prompt collection &rest _args)
                     (setq seen-prompt prompt
                           seen-collection collection)
                     (caar collection)))
                  ((symbol-function 'chirp-begin-background-request)
                   (lambda (_buffer _title)
                     'token))
                  ((symbol-function 'chirp-request-current-p)
                   (lambda (_buffer _token)
                     t))
                  ((symbol-function 'chirp-backend-list)
                   (lambda (list-target callback &optional _errback _limit _cursor)
                     (setq captured-target list-target)
                     (funcall callback (list (list :id "1")) nil)))
                  ((symbol-function 'chirp-timeline--render)
                   (lambda (&rest args)
                     (setq render-args args))))
          (chirp-timeline-open-list nil buffer)
          (should (equal seen-prompt "List (1): "))
          (should (string-match-p "@lucius" (caar seen-collection)))
          (should (string-match-p "owned" (caar seen-collection)))
          (should (equal captured-target "1956792682412345678"))
          (should (equal (nth 1 render-args) "List: Emacs"))
          (should (equal (nth 3 render-args) '((:id "1")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-timeline-open-list-uses-list-title-and-renderer ()
  "List view should fetch tweets and render under a list-specific title."
  (let ((buffer (generate-new-buffer " *chirp-list-test*"))
        captured-target
        render-args)
    (unwind-protect
        (cl-letf (((symbol-function 'chirp-begin-background-request)
                   (lambda (_buffer _title)
                     'token))
                  ((symbol-function 'chirp-request-current-p)
                   (lambda (_buffer _token)
                     t))
                  ((symbol-function 'chirp-backend-list)
                   (lambda (list-target callback &optional _errback _limit _cursor)
                     (setq captured-target list-target)
                     (funcall callback (list (list :id "1")) nil)))
                  ((symbol-function 'chirp-timeline--render)
                   (lambda (&rest args)
                     (setq render-args args))))
          (chirp-timeline-open-list "https://x.com/i/lists/1956792682412345678" buffer)
          (should (equal captured-target "https://x.com/i/lists/1956792682412345678"))
          (should (equal (nth 1 render-args) "List: 1956792682412345678"))
          (should (equal (nth 3 render-args) '((:id "1")))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-timeline-render-stores-next-cursor ()
  "Timeline render should retain the next pagination cursor."
  (let ((buffer (generate-new-buffer " *chirp-next-cursor*")))
    (unwind-protect
        (cl-letf (((symbol-function 'chirp-render-prepare-tweets) #'ignore))
          (chirp-timeline--render
           buffer
           "For You"
           #'ignore
           (list (list :id "1"))
           :kind 'home
           :limit 20
           :next-cursor "cursor-next")
          (with-current-buffer buffer
            (should (equal chirp--timeline-next-cursor "cursor-next"))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-timeline-rerender-does-not-steal-focus ()
  "Background timeline rerenders should not redisplay the buffer."
  (let ((buffer (generate-new-buffer " *chirp-rerender-test*"))
        displayed)
    (unwind-protect
        (cl-letf (((symbol-function 'chirp-render-into-buffer)
                   (lambda (target _title _refresh render-fn)
                     (with-current-buffer target
                       (chirp-view-mode)
                       (let ((inhibit-read-only t))
                         (erase-buffer)
                         (funcall render-fn)))))
                  ((symbol-function 'chirp-render-insert-tweet-list)
                   (lambda (_tweets)
                     (insert "tweet\n")))
                 ((symbol-function 'chirp-display-buffer)
                   (lambda (target)
                     (setq displayed target)))
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
          (chirp-timeline--render
           buffer "For You" #'ignore (list (list :id "1"))
           :kind 'home
           :limit 20)
          (should-not displayed))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-timeline-rerender-preserves-point-within-entry ()
  "Background rerenders should keep point inside the same tweet body."
  (let ((buffer (generate-new-buffer " *chirp-offset-test*"))
        (tweet-a '(:id "1" :text "Alpha line one\nAlpha line two"))
        (tweet-b '(:id "2" :text "Beta line one\nBeta line two")))
    (unwind-protect
        (with-current-buffer buffer
          (chirp-timeline--render
           buffer "For You" #'ignore (list tweet-a tweet-b)
           :kind 'home
           :limit 20)
          (search-forward "Beta line two")
          (let ((before (point)))
            (funcall chirp--rerender-function)
            (should (equal (plist-get (chirp-entry-at-point) :id) "2"))
            (should (> (point) (chirp--current-entry-start)))
            (should (equal before (point)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-load-more-uses-next-cursor-instead-of-growing-max ()
  "Loading more should request the next cursor without inflating the head page size."
  (with-temp-buffer
    (chirp-view-mode)
    (setq-local chirp--timeline-kind 'home
                chirp--timeline-load-more-function #'chirp-timeline--load-more)
    (setq-local chirp--timeline-limit 20)
    (setq-local chirp--timeline-next-cursor "cursor-next")
    (let ((buffer (current-buffer))
          captured)
      (cl-letf (((symbol-function 'chirp-x-session-key) #'ignore)
                ((symbol-function 'chirp-timeline--open)
                 (lambda (&rest args)
                   (setq captured args))))
        (chirp-load-more))
      (should (equal (nth 0 captured) 'home))
      (should (= (plist-get (cdr captured) :limit) 20))
      (should (equal (plist-get (cdr captured) :anchor-id) '(:position 1)))
      (should (eq (plist-get (cdr captured) :buffer) buffer))
      (should (eq (plist-get (cdr captured) :loading-more) t))
      (should-not (plist-get (cdr captured) :refreshing))
      (should (equal (plist-get (cdr captured) :cursor) "cursor-next")))))

(ert-deftest chirp-timeline-refresh-uses-smaller-head-window ()
  "Refreshing should fetch a smaller head page when configured."
  (with-temp-buffer
    (chirp-view-mode)
    (let ((chirp-timeline-refresh-max-results 10)
          captured)
      (cl-letf (((symbol-function 'chirp-backend-feed)
                 (lambda (_callback _following _errback max-results cursor)
                   (setq captured (list max-results cursor)))))
        (chirp-timeline--open
         'home
         :limit 20
         :buffer (current-buffer)
         :refreshing t))
      (should (equal captured '(10 nil))))))

(ert-deftest chirp-timeline-refresh-can-use-current-limit ()
  "Refreshing should keep the old fetch size when the head-window override is disabled."
  (with-temp-buffer
    (chirp-view-mode)
    (let ((chirp-timeline-refresh-max-results nil)
          captured)
      (cl-letf (((symbol-function 'chirp-backend-feed)
                 (lambda (_callback _following _errback max-results cursor)
                   (setq captured (list max-results cursor)))))
        (chirp-timeline--open
         'home
         :limit 20
         :buffer (current-buffer)
         :refreshing t))
      (should (equal captured '(20 nil))))))

(ert-deftest chirp-window-state-restore-preserves-point-and-scroll ()
  "Window-state helpers should preserve point and scroll position."
  (let ((buffer (generate-new-buffer " *chirp-window-state*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (chirp-view-mode)
            (let ((inhibit-read-only t))
              (dotimes (index 80)
                (insert (format "line %02d\n" index))))
            (goto-char (point-min))
            (forward-line 40)
            (set-window-start (selected-window) (line-beginning-position))
            (set-window-vscroll (selected-window) 8 t)
            (let ((state (chirp-capture-window-state buffer))
                  (point (point))
                  (window-start (window-start (selected-window)))
                  (vscroll (window-vscroll (selected-window) t)))
              (goto-char (point-min))
              (set-window-start (selected-window) (point-min))
              (set-window-vscroll (selected-window) 0 t)
              (chirp-restore-window-state state)
              (should (= (point) point))
              (should (= (window-start (selected-window)) window-start))
              (should (= (window-vscroll (selected-window) t) vscroll)))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))


(ert-deftest chirp-clean-text-decodes-html-entities ()
  "Tweet text should decode common HTML entities."
  (should (equal (chirp-clean-text "a &gt; b &amp; c &lt; d")
                 "a > b & c < d"))
  (should (equal (chirp-clean-text "say &quot;hi&quot; &#39;now&#39;")
                 "say \"hi\" 'now'"))
  (should (equal (chirp-clean-text "A&#10;B&#x21;")
                 "A\nB!")))

(ert-deftest chirp-search-load-more-skips-duplicate-page-without-changing-windows ()
  (save-window-excursion
    (let ((view (generate-new-buffer " *chirp-search-page*"))
          (other (current-buffer)) calls)
      (unwind-protect
          (cl-letf (((symbol-function 'chirp-backend-search)
                     (lambda (_query ok _err _limit cursor)
                       (push cursor calls)
                       (funcall ok (list (list :kind 'tweet :id (if (equal cursor "2") "b" "a")))
                                (pcase cursor
                                  ('nil '(("nextCursor" . "1")))
                                  ("1" '(("nextCursor" . "2"))))))))
            (chirp-timeline-open-search "emacs" view)
            (switch-to-buffer other)
            (with-current-buffer view (chirp-load-more))
            (should (eq other (window-buffer)))
            (should (equal (nreverse calls) '(nil "1" "2")))
            (should (equal (mapcar #'chirp-tweet-key (chirp-timeline--buffer-tweets view)) '("a" "b"))))
        (kill-buffer view)))))

(ert-deftest chirp-bookmarks-verifies-saves-and-resumes-after-login ()
  "Missing credentials should fail over across browser profiles, then clipboard/manual."
  (let* ((dir (make-temp-file "chirp-login-" t))
         (chirp-x-auth-file (expand-file-name "auth.json" dir))
         verified-creds opened tried)
    (unwind-protect
        (progn
          ;; First browser candidate fails verification; second candidate automatically succeeds.
          (cl-letf (((symbol-function 'getenv) (lambda (&rest _) nil))
                    ((symbol-function 'auth-source-pick-first-password) (lambda (&rest _) nil))
                    ((symbol-function 'chirp-x-cookies-make-iterator)
                     (lambda (&optional _browser _profile)
                       (let ((items '((:auth-token "stale-tok" :ct0 "stale-ct0" :browser "Dia (Old)")
                                      (:auth-token "br-tok" :ct0 "br-ct0" :browser "Dia (Work)"))))
                         (lambda () (pop items)))))
                    ((symbol-function 'read-passwd)
                     (lambda (&rest _) (ert-fail "Should not prompt when browser failover succeeds")))
                    ((symbol-function 'chirp-backend-verify-credentials)
                     (lambda (creds ok err)
                       (push (plist-get creds :auth-token) tried)
                       (if (equal (plist-get creds :auth-token) "stale-tok")
                           (funcall err "HTTP 401")
                         (setq verified-creds creds)
                         (funcall ok '(:kind user :handle "alice") nil))))
                    ((symbol-function 'chirp-timeline-open-bookmarks)
                     (lambda () (setq opened t))))
            (chirp-bookmarks)
            (should opened)
            (should (equal (nreverse tried) '("stale-tok" "br-tok")))
            (should (equal (plist-get verified-creds :auth-token) "br-tok"))
            (should (equal (plist-get (chirp-x-credentials) :ct0) "br-ct0"))
            (chirp-logout)
            (should-not (file-exists-p chirp-x-auth-file)))
          ;; When all candidate sessions are stale, clipboard cURL is offered before manual paste.
          (setq verified-creds nil opened nil)
          (cl-letf (((symbol-function 'getenv) (lambda (&rest _) nil))
                    ((symbol-function 'auth-source-pick-first-password) (lambda (&rest _) nil))
                    ((symbol-function 'chirp-x-cookies-make-iterator)
                     (lambda (&rest _)
                       (let ((items '((:auth-token "expired" :ct0 "old" :browser "Test"))))
                         (lambda () (pop items)))))
                    ((symbol-function 'chirp-x-cookies-last-diagnostic) (lambda () nil))
                    ((symbol-function 'chirp--clipboard-cookies)
                     (lambda () '("clip-tok" . "clip-ct0")))
                    ((symbol-function 'y-or-n-p) (lambda (_) t))
                    ((symbol-function 'read-passwd)
                     (lambda (&rest _) (ert-fail "Should not prompt when clipboard accepted")))
                    ((symbol-function 'chirp-backend-verify-credentials)
                     (lambda (creds ok fail)
                       (if (equal (plist-get creds :auth-token) "expired")
                           (funcall fail "HTTP 401")
                         (setq verified-creds creds)
                         (funcall ok '(:kind user :handle "alice") nil))))
                    ((symbol-function 'chirp-timeline-open-bookmarks)
                     (lambda () (setq opened t))))
            (chirp-bookmarks)
            (should opened)
            (should (equal (plist-get verified-creds :auth-token) "clip-tok"))
            (chirp-logout))
          ;; When neither browser nor clipboard has cookies, fall back to masked manual paste.
          (setq verified-creds nil opened nil)
          (cl-letf (((symbol-function 'getenv) (lambda (&rest _) nil))
                    ((symbol-function 'auth-source-pick-first-password) (lambda (&rest _) nil))
                    ((symbol-function 'chirp-x-cookies-make-iterator)
                     (lambda (&optional _browser _profile) (lambda () nil)))
                    ((symbol-function 'chirp-x-cookies-last-diagnostic) (lambda () nil))
                    ((symbol-function 'chirp--clipboard-cookies) (lambda () nil))
                    ((symbol-function 'read-passwd)
                     (lambda (_prompt) "Cookie: auth_token=tok-ok; ct0=ct0-ok"))
                    ((symbol-function 'chirp-backend-verify-credentials)
                     (lambda (creds ok _err)
                       (setq verified-creds creds)
                       (funcall ok '(:kind user :handle "alice") nil)))
                    ((symbol-function 'chirp-timeline-open-bookmarks)
                     (lambda () (setq opened t))))
            (chirp-bookmarks)
            (should opened)
            (should (equal (plist-get verified-creds :auth-token) "tok-ok"))
            (should (equal (plist-get (chirp-x-credentials) :ct0) "ct0-ok"))))
      (when (file-directory-p dir)
        (delete-directory dir t)))))

(ert-deftest chirp-login-verifies-the-environment-account-without-saving-it ()
  (let ((process-environment (copy-sequence process-environment))
        verified opened)
    (setenv "TWITTER_AUTH_TOKEN" "env-account")
    (setenv "TWITTER_CT0" "env-csrf")
    (cl-letf (((symbol-function 'chirp-x-cookies-make-iterator)
               (lambda () (ert-fail "Opened a browser source")))
              ((symbol-function 'chirp-x-save-credentials)
               (lambda (&rest _) (ert-fail "Persisted environment credentials")))
              ((symbol-function 'chirp-backend-verify-credentials)
               (lambda (creds ok _fail)
                 (setq verified creds)
                 (funcall ok '(:handle "env") nil)))
              ((symbol-function 'chirp-timeline-open-home) (lambda () (setq opened t))))
      (chirp-login)
      (should opened)
      (should (equal verified (chirp-x-credentials)))
      (should-error (chirp-login t) :type 'user-error))))

(ert-deftest chirp-login-discards-superseded-verifications ()
  (let* ((dir (make-temp-file "chirp-login-race-" t))
         (chirp-x-auth-file (expand-file-name "auth.json" dir))
         (opened 0) callbacks)
    (unwind-protect
        (cl-letf (((symbol-function 'getenv) (lambda (&rest _) nil))
                  ((symbol-function 'auth-source-pick-first-password) #'ignore)
                  ((symbol-function 'chirp--select-chosen-login-cookies)
                   (lambda () (list :auth-token (if callbacks "new" "old") :ct0 "test")))
                  ((symbol-function 'chirp-backend-verify-credentials)
                   (lambda (_creds ok fail) (push (cons ok fail) callbacks)))
                  ((symbol-function 'chirp-timeline-open-home) (lambda () (cl-incf opened))))
          (chirp-login t)
          (chirp-login t)
          (funcall (caar callbacks) nil nil)
          (funcall (car (cadr callbacks)) nil nil)
          (should (equal (plist-get (chirp-x-credentials) :auth-token) "new"))
          (chirp-login t)
          (chirp-logout)
          (funcall (caar callbacks) nil nil)
          (should-not (file-exists-p chirp-x-auth-file))
          (should (= opened 1)))
      (delete-directory dir t))))

(ert-deftest chirp-login-defers-fallback-prompt-when-minibuffer-is-active ()
  "Do not open a fallback minibuffer prompt if another minibuffer is active."
  (let (fail-cb notice)
    (cl-letf (((symbol-function 'chirp-x-environment-cookies) #'ignore)
              ((symbol-function 'chirp-x-cookies-make-iterator)
               (lambda (&rest _)
                 (let ((items '((:auth-token "expired" :ct0 "old" :browser "Test"))))
                   (lambda () (pop items)))))
              ((symbol-function 'chirp-backend-verify-credentials)
               (lambda (_creds _ok fail) (setq fail-cb fail)))
              ((symbol-function 'active-minibuffer-window) (lambda () (minibuffer-window)))
              ((symbol-function 'chirp--acquire-fallback-cookies)
               (lambda (&rest _) (ert-fail "Prompted while minibuffer was active")))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq notice (apply #'format fmt args)))))
      (chirp-login)
      (should fail-cb)
      (funcall fail-cb "HTTP 401")
      (should-not chirp--login-attempt)
      (should (string-match-p "Test: HTTP 401" notice))
      (should (string-match-p "chirp-login" notice)))))

(ert-deftest chirp-home-retries-in-the-same-view-after-first-load-fails ()
  (save-window-excursion
    (let ((view (generate-new-buffer " *chirp-retry*")) (requests 0))
      (unwind-protect
          (cl-letf (((symbol-function 'chirp-x-credentials)
                     (lambda () '(:auth-token "a" :ct0 "c" :bearer-token "b")))
                    ((symbol-function 'chirp-buffer) (lambda () view))
                    ((symbol-function 'chirp-backend-feed)
                     (lambda (ok _following fail &rest _)
                       (cl-incf requests)
                       (if (= requests 1) (funcall fail "Offline")
                         (funcall ok nil nil)))))
            (chirp)
            (should (eq (current-buffer) view))
            (should (string-match-p "Offline" (buffer-string)))
            (chirp)
            (should-not (string-match-p "Offline" (buffer-string)))
            (chirp)
            (should (= requests 2)))
        (kill-buffer view)))))

(ert-deftest chirp-list-picker-only-prompts-in-the-requesting-window-and-buffer ()
  (save-window-excursion
    (with-temp-buffer
      (let ((origin (current-buffer)) callback resume busy opened)
        (switch-to-buffer origin)
        (cl-letf (((symbol-function 'chirp-x-credentials)
                   (lambda () '(:auth-token "a" :ct0 "c" :bearer-token "b")))
                  ((symbol-function 'chirp-backend-lists) (lambda (ok &rest _) (setq callback ok)))
                  ((symbol-function 'run-at-time)
                   (lambda (_delay _repeat fn &rest args)
                     (setq resume (lambda () (apply fn args)))))
                  ((symbol-function 'active-minibuffer-window)
                   (lambda () (and busy (minibuffer-window))))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt choices &rest _)
                     (should-not busy)
                     (should (eq origin (window-buffer)))
                     (caar choices)))
                  ((symbol-function 'chirp-timeline--open) (lambda (kind &rest _) (setq opened kind))))
          (let ((lists '(((name . "Lisp") (id . "42")))))
            (chirp-list)
            (funcall callback lists nil)
            (setq busy t)
            (funcall resume)
            (should-not opened)
            (setq busy nil)
            (chirp-list)
            (funcall callback lists nil)
            (switch-to-buffer (other-buffer))
            (funcall resume)
            (should-not opened)
            (switch-to-buffer origin)
            (chirp-list)
            (funcall callback lists nil)
            (funcall resume)
            (should (equal opened '(list "42" "Lisp")))
            (should-error (chirp-list " ") :type 'user-error)))))))

(ert-deftest chirp-search-tab-toggles-between-top-and-latest ()
  "TAB in a search view should toggle between Top and Latest product ordering."
  (save-window-excursion
    (let ((view (generate-new-buffer " *chirp-search-toggle*"))
          products)
      (unwind-protect
          (cl-letf (((symbol-function 'chirp-backend-search)
                     (lambda (query ok _err _limit _cursor &optional product)
                       (push (cons query (or product "Top")) products)
                       (funcall ok (list (list :kind 'tweet :id "1" :text query)) nil))))
            (should-error (chirp-timeline-open-search "   " view) :type 'user-error)
            (chirp-timeline-open-search "emacs" view)
            (with-current-buffer view
              (should (equal chirp--view-title "Search: emacs"))
              (chirp-toggle-home-following)
              (should (equal chirp--view-title "Search (Latest): emacs"))
              (chirp-toggle-home-following)
              (should (equal chirp--view-title "Search: emacs")))
            (should (equal (nreverse products)
                           '(("emacs" . "Top")
                             ("emacs" . "Latest")
                             ("emacs" . "Top")))))
        (kill-buffer view)))))

(ert-deftest chirp-search-switch-waits-for-the-new-cursor ()
  (save-window-excursion
    (with-temp-buffer
      (let (requests respond)
        (cl-letf (((symbol-function 'chirp-backend-search)
                   (lambda (_query success _failure _limit cursor &optional product)
                     (push (list product cursor) requests)
                     (setq respond success))))
          (chirp-timeline-open-search "emacs" (current-buffer))
          (funcall respond '((:kind tweet :id "top")) '(("nextCursor" . "top-cursor")))
          (chirp-toggle-home-following)
          (chirp-load-more)
          (should (= (length requests) 2))
          (funcall respond '((:kind tweet :id "latest")) '(("nextCursor" . "latest-cursor")))
          (chirp-load-more)
          (should (equal (car requests) '("Latest" "latest-cursor")))
          (should (equal (mapcar #'chirp-tweet-key (chirp-timeline--buffer-tweets (current-buffer)))
                         '("latest"))))))))

(ert-deftest chirp-rules-save-restores-loaded-pages-without-refetch ()
  "Changing mutes should preserve loaded posts, pagination and pending edits."
  (let* ((file (make-temp-file "chirp-rules-"))
         (chirp-thread-spam-rules-file file)
         (chirp-thread-spam-keywords '("reply only"))
         (view (generate-new-buffer " *chirp-filter-test*")))
    (unwind-protect
        (save-window-excursion
          (with-temp-file file (insert "hide me\n"))
          (cl-letf (((symbol-function 'chirp-render-prepare-tweets) #'ignore))
            (with-current-buffer view
              (chirp-timeline--handle-feed-success
               view "Home" #'ignore '((:id "first" :text "first"))
               :kind 'home :limit 1 :background t)
              (chirp-timeline--handle-feed-success
               view "Home" #'ignore '((:id "old" :text "hide me"))
               :kind 'home :loading-more t :limit 1 :previous-tweets
               '((:id "first" :text "first")) :envelope '((nextCursor . "next")))
              (should-not (chirp-entry-position-by-id "old")))
            (chirp-thread-edit-spam-rules)
            (search-forward "hide me") (replace-match "different")
            (let ((editor (current-buffer)))
              (with-current-buffer view
                (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "extra")))
                  (chirp-thread-add-spam-rule))
                (should-not (chirp-entry-position-by-id "old")))
              (should (buffer-modified-p))
              (with-temp-buffer (insert-file-contents file) (should (equal (buffer-string) "hide me\n")))
              (save-buffer)
              (should (eq editor (window-buffer)))
              (with-current-buffer view
                (should (< (chirp-entry-position-by-id "first") (chirp-entry-position-by-id "old")))
                (should (equal chirp--timeline-next-cursor "next"))))))
      (when-let* ((buf (find-buffer-visiting file))) (kill-buffer buf))
      (kill-buffer view)
      (delete-file file))))

(provide 'chirp-timeline-test)

;;; chirp-timeline-test.el ends here
