;;; chirp-backend-test.el --- Tests for Chirp backend caching -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Exercise backend caching, direct request shaping, and response adaptation.

;;; Code:

(require 'ert)
(require 'hex-util)
(require 'cl-lib)
(require 'chirp-test-helpers
         (expand-file-name "chirp-test-helpers"
                           (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name))))
(require 'chirp-backend)
(require 'chirp-x-cookies)
(require 'chirp)

(defun chirp-backend-test--timeline-entry (tweet &optional promoted-p)
  "Return one HomeTimeline entry carrying raw TWEET.

When PROMOTED-P is non-nil, include the item-level promoted marker used by X."
  (let ((item `(("tweet_results" . (("result" . ,tweet))))))
    (when promoted-p
      (push '("promotedMetadata" . t) item))
    `(("entryId" . "tweet-1")
      ("content" . (("itemContent" . ,item))))))

(defun chirp-backend-test--module-entry (tweet)
  "Return one nested timeline module entry carrying TWEET."
  (let ((item-content `(("tweet_results" . (("result" . ,tweet))))))
    `(("entryId" . "conversation-thread-1")
      ("content" .
       (("items" .
         ((("item" . (("itemContent" . ,item-content)))))))))))

(defun chirp-backend-test--module-item (tweet)
  "Return one instruction-level module item carrying TWEET."
  `(("entryId" . "module-item-1")
    ("item" .
     (("itemContent" .
       (("tweet_results" . (("result" . ,tweet)))))))))

(defun chirp-backend-test--bottom-cursor (cursor)
  "Return an X timeline bottom cursor carrying CURSOR."
  `(("entryId" . "cursor-bottom")
    ("content" . (("cursorType" . "Bottom")
                  ("value" . ,cursor)))))

(defun chirp-backend-test--instructions (entries)
  "Return minimal X timeline instructions containing ENTRIES."
  `(("instructions" .
     ((("type" . "TimelineAddEntries")
       ("entries" . ,entries))))))

(defun chirp-backend-test--payload-at-path (path value)
  "Return a JSON-style payload containing VALUE at PATH."
  (dolist (key (reverse (copy-sequence path)) value)
    (setq value (list (cons key value)))))

(defun chirp-backend-test--timeline-payload (path entries)
  "Return a minimal timeline payload at PATH containing ENTRIES."
  (chirp-backend-test--payload-at-path
   path (chirp-backend-test--instructions entries)))

(defun chirp-backend-test--home-timeline-payload (entries)
  "Return a minimal HomeTimeline GraphQL payload containing ENTRIES."
  (chirp-backend-test--timeline-payload
   '("data" "home" "home_timeline_urt") entries))

(defun chirp-backend-test--user-payload (&optional handle user-id)
  "Return a minimal profile payload for HANDLE and USER-ID."
  `(("data" .
     (("user" .
       (("result" .
         (("rest_id" . ,(or user-id "42"))
          ("legacy" . (("screen_name" . ,(or handle "alice"))
                       ("name" . "Alice")))))))))))

(defun chirp-backend-test--viewer-payload (&optional handle user-id)
  "Return a minimal Viewer payload for HANDLE and USER-ID."
  `(("data" .
     (("viewer" .
       (("user_results" .
         (("result" .
           (("rest_id" . ,(or user-id "42"))
            ("core" . (("screen_name" . ,(or handle "alice"))
                       ("name" . "Alice")))))))))))))

(defun chirp-backend-test--user-timeline-payload (entries)
  "Return a minimal user timeline payload containing ENTRIES."
  (chirp-backend-test--timeline-payload
   '("data" "user" "result" "timeline" "timeline") entries))

(defun chirp-backend-test--thread-payload (entries)
  "Return a minimal TweetDetail payload containing ENTRIES."
  (chirp-backend-test--timeline-payload
   '("data" "threaded_conversation_with_injections_v2") entries))

(ert-deftest chirp-backend-thread-cache-reuses-fresh-results ()
  "Fresh cached thread results should avoid a second backend request."
  (let ((chirp-backend--read-cache (make-hash-table :test #'equal))
        (chirp-backend--pending-read-requests (make-hash-table :test #'equal))
        (chirp-backend-read-cache-ttl 15)
        (now 1000)
        (request-count 0)
        first second third)
    (cl-letf (((symbol-function 'float-time)
               (lambda (&rest _args)
                 now))
              ((symbol-function 'chirp-x-graphql-request)
               (lambda (_operation _variables callback &rest _options)
                 (setq request-count (1+ request-count))
                 (funcall
                  callback
                  (chirp-backend-test--thread-payload
                   (list
                    (chirp-backend-test--timeline-entry
                     '(("rest_id" . "123")
                       ("legacy" . (("full_text" . "hello")))))))))))
      (chirp-backend-thread "123"
                            (lambda (tweets _envelope)
                              (setq first tweets)))
      (chirp-backend-thread "123"
                            (lambda (tweets _envelope)
                              (setq second tweets)))
      (should (= request-count 1))
      (should (equal first second))
      (should-not (eq first second))
      (setf (plist-get (car first) :text) "changed")
      (chirp-backend-thread "123"
                            (lambda (tweets _envelope)
                              (setq third tweets)))
      (should (equal (plist-get (car third) :text) "hello"))
      (let ((chirp-thread-max-results (1+ chirp-thread-max-results)))
        (chirp-backend-thread "123" #'ignore)
        (should (= request-count 2))
        (chirp-backend-invalidate-thread "https://x.com/alice/status/123")
        (chirp-backend-thread "123" #'ignore))
      (chirp-backend-thread "123" #'ignore)
      (should (= request-count 4))
      (setq now 1016)
      (chirp-backend-thread "123" #'ignore)
      (should (= request-count 5)))))

(ert-deftest chirp-backend-user-cache-coalesces-inflight-requests ()
  "Concurrent profile requests for the same handle should share one backend call."
  (let ((chirp-backend--read-cache (make-hash-table :test #'equal))
        (chirp-backend--pending-read-requests (make-hash-table :test #'equal))
        (chirp-backend-read-cache-ttl 15)
        (request-count 0)
        success-callback
        results)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_operation _variables callback &rest _options)
                 (setq request-count (1+ request-count)
                       success-callback callback))))
      (chirp-backend-user "@Alice"
                          (lambda (user _envelope)
                            (push user results)))
      (chirp-backend-user "alice"
                          (lambda (user _envelope)
                            (push user results)))
      (should (= request-count 1))
      (should (functionp success-callback))
      (funcall success-callback
               (chirp-backend-test--user-payload "alice" "42"))
      (should (= (length results) 2))
      (should (equal (plist-get (car results) :handle) "alice"))
      (should (equal (plist-get (cadr results) :handle) "alice"))
      (should-not (eq (car results) (cadr results)))
      (chirp-backend-invalidate-user "alice")
      (chirp-backend-user "alice" #'ignore)
      (should (= request-count 2)))))

(ert-deftest chirp-backend-feed-uses-x-graphql-and-preserves-pagination ()
  "Home feeds should use direct X GraphQL with normalized pagination metadata."
  (let (operation variables next-cursor tweets)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (request-operation request-variables callback &rest _options)
                 (setq operation request-operation
                       variables request-variables)
                 (funcall
                  callback
                  (chirp-backend-test--home-timeline-payload
                   (list
                    (chirp-backend-test--timeline-entry
                     '(("rest_id" . "1")
                       ("core" . (("user_results" .
                                   (("result" .
                                     (("core" . (("screen_name" . "alice") ("name" . "Alice")))
                                      ("avatar" . (("image_url" . "https://pbs.twimg.com/avatar.jpg")))))))))
                       ("legacy" . (("full_text" . "hello")))))
                    (chirp-backend-test--bottom-cursor "cursor-next")))))))
      (chirp-backend-feed
       (lambda (items envelope)
         (setq tweets items
               next-cursor (chirp-backend-envelope-next-cursor envelope)))
       nil nil 20 "cursor-prev"))
    (should (equal (plist-get operation :name) "HomeTimeline"))
    (should (equal (alist-get "count" variables nil nil #'string=) 20))
    (should (equal (alist-get "cursor" variables nil nil #'string=)
                   "cursor-prev"))
    (should (equal (mapcar #'chirp-tweet-key tweets) '("1")))
    (should (equal (plist-get (car tweets) :author-handle) "alice"))
    (should (equal (plist-get (car tweets) :author-avatar-url) "https://pbs.twimg.com/avatar.jpg"))
    (should (equal next-cursor "cursor-next"))))

(ert-deftest chirp-backend-feed-selects-the-following-operation ()
  "Following feeds should use the chronological X timeline operation."
  (let (operation)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (request-operation _variables callback &rest _options)
                 (setq operation request-operation)
                 (funcall callback
                          (chirp-backend-test--home-timeline-payload nil)))))
      (chirp-backend-feed #'ignore t))
    (should (equal (plist-get operation :name) "HomeLatestTimeline"))))

(ert-deftest chirp-backend-feed-reports-an-invalid-x-timeline ()
  "Malformed direct timeline responses should not reach feed callbacks."
  (let (success failure)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_operation _variables callback &rest _options)
                 (funcall callback '(("data" . nil))))))
      (chirp-backend-feed
       (lambda (&rest _args)
         (setq success t))
       nil
       (lambda (message)
         (setq failure message))))
    (should-not success)
    (should (equal failure "X did not return a home timeline"))))

(ert-deftest chirp-backend-search-uses-post-and-normalizes-modules ()
  "Search should use direct POST and retain tweets nested in modules."
  (let (operation variables tweets)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (request-operation request-variables callback &rest _options)
                 (setq operation request-operation
                       variables request-variables)
                 (funcall
                  callback
                  (chirp-backend-test--timeline-payload
                   '("data" "search_by_raw_query" "search_timeline" "timeline")
                   (list
                    (chirp-backend-test--module-entry
                     '(("rest_id" . "2")
                       ("legacy" . (("full_text" . "nested")))))))))))
      (chirp-backend-search
       "emacs"
       (lambda (items _envelope)
         (setq tweets items))))
    (should (equal (plist-get operation :name) "SearchTimeline"))
    (should (eq (plist-get operation :method) 'post))
    (should (equal (alist-get "rawQuery" variables nil nil #'string=)
                   "emacs"))
    (should (equal (mapcar (lambda (tweet) (plist-get tweet :id)) tweets)
                   '("2")))))

(ert-deftest chirp-backend-timeline-keeps-module-items-and-pinned-entry ()
  "Shared timeline adaptation should retain instruction-level special entries."
  (let* ((module-item
          (chirp-backend-test--module-item
           '(("rest_id" . "1")
             ("legacy" . (("full_text" . "module"))))))
         (pinned-entry
          (chirp-backend-test--timeline-entry
           '(("rest_id" . "2")
             ("legacy" . (("full_text" . "pinned"))))))
         (instructions
          (list
           (list '("type" . "TimelineAddToModule")
                 (cons "moduleItems" (list module-item)))
           (list '("type" . "TimelinePinEntry")
                 (cons "entry" pinned-entry))))
         (payload
          (chirp-backend-test--payload-at-path
           '("data" "timeline")
           (list (cons "instructions" instructions))))
         (page (chirp-backend--timeline-page
                payload '(("data" "timeline")) "the test timeline")))
    (should (equal (mapcar (lambda (tweet) (plist-get tweet :id)) (car page))
                   '("1" "2")))))

(ert-deftest chirp-backend-simple-mutations-map-to-direct-x-operations ()
  "Simple state and delete actions should map directly to X mutations."
  (dolist (case '(("like" "FavoriteTweet" "tweet_id")
                  ("unlike" "UnfavoriteTweet" "tweet_id")
                  ("retweet" "CreateRetweet" "tweet_id")
                  ("unretweet" "DeleteRetweet" "source_tweet_id")
                  ("bookmark" "CreateBookmark" "tweet_id")
                  ("unbookmark" "DeleteBookmark" "tweet_id")
                  ("delete" "DeleteTweet" "tweet_id")))
    (let (operation variables success)
      (cl-letf (((symbol-function 'chirp-x-graphql-request)
                 (lambda (request-operation request-variables callback &rest _options)
                   (setq operation request-operation
                         variables request-variables)
                   (funcall callback '(("data" . nil))))))
        (chirp-backend-request
         (list (car case) "123")
         (lambda (_payload _envelope)
           (setq success t))))
      (should success)
      (should (equal (plist-get operation :name) (cadr case)))
      (should (equal (alist-get (nth 2 case) variables nil nil #'string=)
                     "123")))))

(ert-deftest chirp-backend-follow-mutations-resolve-user-and-use-rest ()
  "Follow state changes should use direct non-retried REST form requests."
  (dolist (case '(("follow" . "create") ("unfollow" . "destroy")))
    (let (path form success)
      (cl-letf (((symbol-function 'chirp-backend-user)
                 (lambda (handle callback &optional _errback)
                   (should (equal handle "Alice"))
                   (funcall callback '(:id "42") nil)))
                ((symbol-function 'chirp-x-api-request)
                 (lambda (service request-path callback &rest options)
                   (should (eq service 'web))
                   (should (eq (plist-get options :method) 'post))
                   (setq path request-path
                         form (plist-get options :form))
                   (funcall callback '(("id_str" . "42"))))))
        (chirp-backend-request
         (list (car case) "Alice")
         (lambda (_payload _envelope)
           (setq success t))))
      (should success)
      (should (equal path (format "1.1/friendships/%s.json" (cdr case))))
      (should (equal (alist-get "user_id" form nil nil #'string=) "42")))))

(ert-deftest chirp-follow-stops-if-account-changes-during-user-lookup ()
  (let ((session 'first) found failure)
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () session))
              ((symbol-function 'chirp-backend-user)
               (lambda (_handle ok _fail) (setq found ok)))
              ((symbol-function 'chirp-x-api-request)
               (lambda (&rest _) (ert-fail "Follow was sent for the new account"))))
      (chirp-backend-request '("follow" "Alice") #'ignore (lambda (reason) (setq failure reason)))
      (setq session 'second)
      (funcall found '(:id "42") nil)
      (should (equal failure "X account changed")))))

(ert-deftest chirp-backend-user-posts-passes-cursor-without-cache ()
  "Profile post pagination should forward the next X cursor directly."
  (let (operation variables tweets next-cursor)
    (cl-letf (((symbol-function 'chirp-backend-user)
               (lambda (_handle callback &optional _errback)
                 (funcall callback '(:id "42") nil)))
              ((symbol-function 'chirp-x-graphql-request)
               (lambda (request-operation request-variables callback &rest _options)
                 (setq operation request-operation
                       variables request-variables)
                 (funcall
                  callback
                  (chirp-backend-test--user-timeline-payload
                   (list
                    (chirp-backend-test--timeline-entry
                     '(("rest_id" . "1")
                       ("legacy" . (("full_text" . "hello")))))
                    (chirp-backend-test--bottom-cursor "cursor-next")))))))
      (chirp-backend-user-posts
       "@Alice"
       (lambda (items envelope)
         (setq tweets items
               next-cursor (chirp-backend-envelope-next-cursor envelope)))
       nil 15 "cursor-prev")
      (should (equal (chirp-get variables "cursor") "cursor-prev"))
      (should (equal next-cursor "cursor-next"))
      ;; A repeated remote cursor still delivers this page, then ends pagination.
      (chirp-backend-user-posts
       "@Alice" (lambda (items envelope)
                  (should (equal (mapcar #'chirp-tweet-key items) '("1")))
                  (should-not (chirp-backend-envelope-next-cursor envelope)))
       nil 15 next-cursor))
    (should (equal (plist-get operation :name) "UserTweets"))
    (should (equal (alist-get "userId" variables nil nil #'string=) "42"))
    (should (equal (alist-get "count" variables nil nil #'string=) 15))
    (should (equal (mapcar (lambda (tweet) (plist-get tweet :id)) tweets)
                   '("1")))))

(ert-deftest chirp-backend-lists-merge-direct-collections-and-use-cache ()
  "The catalog should contain only owned and followed lists, deduplicated by ID."
  (let ((chirp-backend--read-cache (make-hash-table :test #'equal))
        (chirp-backend--pending-read-requests (make-hash-table :test #'equal))
        (chirp-backend-read-cache-ttl 15)
        (now 1000)
        (request-count 0)
        first second)
    (cl-letf
        (((symbol-function 'float-time)
          (lambda (&rest _args)
            now))
         ((symbol-function 'chirp-backend-whoami)
          (lambda (callback &optional _errback)
            (funcall callback '(:id "42") nil)))
         ((symbol-function 'chirp-x-api-request)
          (lambda (_service path callback &rest _options)
            (setq request-count (1+ request-count))
            (funcall
             callback
             (cond
              ((string-match-p "ownerships" path)
               '(("lists" .
                  ((("id_str" . "1") ("name" . "Owned"))
                   (("id_str" . "2") ("name" . "Shared"))))
                 ("next_cursor_str" . "0")))
              ((string-match-p "subscriptions" path)
               '(("lists" .
                  ((("id_str" . "2") ("name" . "Shared"))
                   (("id_str" . "3") ("name" . "Subscribed"))))
                 ("next_cursor_str" . "0")))
              (t (ert-fail (format "Unexpected list endpoint: %s" path))))))))
      (chirp-backend-lists
       (lambda (lists _envelope)
         (setq first lists)))
      (chirp-backend-lists
       (lambda (lists _envelope)
         (setq second lists)))
      (should (= request-count 2))
      (should (equal first second))
      (should-not (eq first second))
      (should
       (equal (chirp-get
               (cl-find "2" first
                        :key (lambda (item) (chirp-get item "id"))
                        :test #'equal)
               "sources")
              '("owned" "subscribed")))
      (should (equal (mapcar (lambda (item) (chirp-get item "id")) first)
                     '("1" "2" "3")))
      (setq now 1016)
      (chirp-backend-lists #'ignore)
      (should (= request-count 4)))))

(ert-deftest chirp-backend-search-users-uses-direct-typeahead ()
  "User completion should normalize and deduplicate direct typeahead results."
  (let (service path query users)
    (cl-letf (((symbol-function 'chirp-x-api-request)
               (lambda (request-service request-path callback &rest options)
                 (setq service request-service
                       path request-path
                       query (plist-get options :query))
                 (funcall callback
                          '(("users" .
                             ((("id_str" . "1")
                               ("screen_name" . "emacs")
                               ("name" . "Emacs"))
                              (("id_str" . "1")
                               ("screen_name" . "duplicate")
                               ("name" . "Duplicate"))
                              (("id_str" . "2")
                               ("screen_name" . "emacslife")
                               ("name" . "Emacs Life"))
                              (("id_str" . "3") ("screen_name" . "extra")))))))))
      (chirp-backend-search-users
       "@em"
       (lambda (items _envelope)
         (setq users items))
       nil 2))
    (should (eq service 'web))
    (should (equal path "1.1/search/typeahead.json"))
    (should (equal (alist-get "q" query nil nil #'string=) "em"))
    (should (equal (mapcar (lambda (user) (plist-get user :handle)) users)
                   '("emacs" "emacslife")))))

(ert-deftest chirp-backend-translate-uses-direct-strato-response ()
  "Tweet translation should adapt the authenticated X Strato response."
  (let (service path result failure)
    (cl-letf (((symbol-function 'chirp-x-api-request)
               (lambda (request-service request-path callback &rest _options)
                 (setq service request-service
                       path request-path)
                 (funcall callback
                          '(("id_str" . "123")
                            ("translation" . "你好 &amp;amp; 欢迎\r")
                            ("destinationLanguage" . "zh")
                            ("translationState" . "Success"))))))
      (chirp-backend-translate
       "123" "zh"
       (lambda (data _envelope)
         (setq result data))
       (lambda (message)
         (setq failure message))))
    (should-not failure)
    (should (eq service 'web))
    (should (string-match-p
             (concat "tweetId=123,destinationLanguage=Some(zh),"
                     "translationSource=Some(Google)")
             path))
    (should (equal (chirp-get result "id") "123"))
    (should (equal (chirp-get result "translation") "你好 &amp; 欢迎"))
    (should (equal (chirp-get result "destinationLanguage") "zh"))))

(ert-deftest chirp-backend-whoami-cache-reuses-fresh-results ()
  "Fresh cached whoami results should avoid a second backend request."
  (let ((chirp-backend--read-cache (make-hash-table :test #'equal))
        (chirp-backend--pending-read-requests (make-hash-table :test #'equal))
        (chirp-backend-read-cache-ttl 15)
        (request-count 0)
        first second)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_operation _variables callback &rest _options)
                 (setq request-count (1+ request-count))
                 (funcall callback
                          (chirp-backend-test--viewer-payload
                           "alice" "42")))))
      (chirp-backend-whoami
       (lambda (user _envelope)
         (setq first user)))
      (chirp-backend-whoami
       (lambda (user _envelope)
         (setq second user)))
      (should (= request-count 1))
      (should (equal first second))
      (should-not (eq first second)))))

(ert-deftest chirp-backend-likes-resolves-user-id-and-marks-results ()
  "Likes should resolve the handle and mark every direct timeline result."
  (let (operation variables tweets)
    (cl-letf (((symbol-function 'chirp-backend-user)
               (lambda (handle callback &optional _errback)
                 (should (equal (string-remove-prefix "@" handle) "Alice"))
                 (funcall callback '(:id "42") nil)))
              ((symbol-function 'chirp-x-graphql-request)
               (lambda (request-operation request-variables callback &rest _options)
                 (setq operation request-operation
                       variables request-variables)
                 (funcall
                  callback
                  (chirp-backend-test--user-timeline-payload
                   (list
                    (chirp-backend-test--timeline-entry
                     '(("rest_id" . "1")
                       ("legacy" . (("full_text" . "one")))))
                    (chirp-backend-test--timeline-entry
                     '(("rest_id" . "2")
                       ("legacy" . (("full_text" . "two")))))))))))
      (chirp-backend-likes
       "@Alice"
       (lambda (items _envelope)
         (setq tweets items))))
    (should (equal (plist-get operation :name) "Likes"))
    (should (equal (alist-get "userId" variables nil nil #'string=) "42"))
    (should (equal (mapcar (lambda (tweet) (plist-get tweet :liked-p)) tweets)
                   '(t t)))))

(ert-deftest chirp-likes-unlikes-the-listed-post-from-its-quote ()
  (dolist (view '(timeline profile))
    (save-window-excursion
      (with-temp-buffer
        (let* ((chirp-tweet-state-overrides (make-hash-table :test #'equal))
               (chirp-pending-tweet-states (make-hash-table :test #'equal))
               (chirp-backend-read-cache-ttl 0)
               (tweet '((rest_id . "123") (legacy . ((full_text . "My liked post")))
                        (quotedTweet . ((id . "456") (text . "Quoted body")))))
               (payload (chirp-backend-test--user-timeline-payload
                         (list (chirp-backend-test--timeline-entry tweet))))
               write accept reject)
          (switch-to-buffer (current-buffer))
          (cl-letf (((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                    ((symbol-function 'chirp-media-prefetch-user) #'ignore)
                    ((symbol-function 'chirp-request-rerender)
                     (lambda (buf &rest _) (with-current-buffer buf (funcall chirp--rerender-function))))
                    ((symbol-function 'chirp-x-graphql-request)
                     (lambda (op vars ok &rest opts)
                       (pcase (plist-get op :name)
                         ("Viewer" (funcall ok (chirp-backend-test--viewer-payload)))
                         ("UserByScreenName" (funcall ok (chirp-backend-test--user-payload)))
                         ("Likes" (funcall ok payload))
                         (name (setq write (list name (chirp-get vars "tweet_id"))
                                     accept ok reject (plist-get opts :errback)))))))
            (if (eq view 'timeline)
                (chirp-timeline-open-likes nil (current-buffer))
              (chirp-profile-open "alice" (current-buffer) 'likes))
            (goto-char (point-min))
            (search-forward "Quoted body")
            (execute-kbd-macro (kbd "x l"))
            (should (equal write '("UnfavoriteTweet" "123")))
            (funcall reject "Rejected")
            (should (chirp-goto-entry-id "123"))
            (call-interactively (key-binding (kbd "l")))
            (should (equal write '("UnfavoriteTweet" "123")))
            (funcall accept nil)
            (should-not (chirp-entry-position-by-id "123"))
            (funcall chirp--refresh-function)
            (should-not (chirp-entry-position-by-id "123"))))))))

(ert-deftest chirp-backend-profile-pages-route-by-tab-and-cache-by-size ()
  (let ((chirp-backend--read-cache (make-hash-table :test #'equal))
        (chirp-backend-read-cache-ttl 60)
        requests)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (op vars ok &rest _)
                 (let ((name (plist-get op :name)))
                   (if (equal name "UserByScreenName")
                       (progn
                         (should (equal (chirp-get vars "screen_name") "Alice"))
                         (funcall ok (chirp-backend-test--user-payload)))
                     (push (list name (chirp-get vars "count") (chirp-get vars "cursor")
                                 (chirp-get vars "includePromotedContent")) requests)
                     (should (equal (chirp-get vars "userId") "42"))
                     (funcall ok (chirp-backend-test--user-timeline-payload nil)))))))
      (dolist (tab '((chirp-backend-user-replies "UserRepliesTimeline" :json-false)
                     (chirp-backend-user-highlights "UserHighlightsTweets" t)
                     (chirp-backend-user-media "UserMedia" :json-false)))
        (setq requests nil)
        (pcase-let ((`(,fetch ,operation ,promoted) tab))
          (dolist (size '(3 7 3))
            (funcall fetch "@Alice" #'ignore #'ert-fail size))
          (funcall fetch "@Alice" #'ignore #'ert-fail 7 "older")
          (chirp-backend-invalidate-user "@ALICE")
          (funcall fetch "@Alice" #'ignore #'ert-fail 3)
          (should (equal (nreverse requests)
                         `((,operation 3 nil ,promoted) (,operation 7 nil ,promoted)
                           (,operation 7 "older" ,promoted) (,operation 3 nil ,promoted)))))))))

(ert-deftest chirp-backend-profile-user-lists-refresh-all-pages ()
  (let ((chirp-backend--read-cache (make-hash-table :test #'equal))
        (chirp-backend-read-cache-ttl 60) requests users next)
    (cl-letf (((symbol-function 'chirp-backend-user)
               (lambda (_handle ok _) (funcall ok '(:id "42") nil)))
              ((symbol-function 'chirp-x-graphql-request)
               (lambda (operation vars ok &rest _)
                 (should (equal (chirp-get vars "userId") "42"))
                 (push (list (plist-get operation :name) (chirp-get vars "cursor")) requests)
                 (funcall ok (chirp-backend-test--user-timeline-payload
                              '(((content (itemContent (user_results
                                                        (result (rest_id . "1")
                                                                (core (screen_name . "alice") (name . "Alice")))))))
                                ((content (cursorType . "Bottom") (value . "next")))))))))
      (dolist (tab '((chirp-backend-followers "Followers")
                     (chirp-backend-following-users "Following")))
        (setq requests nil)
        (pcase-let ((`(,fetch ,path) tab))
          (funcall fetch "@Bob" (lambda (items envelope)
                                  (setq users items next (chirp-backend-envelope-next-cursor envelope))))
          (should (equal (plist-get (car users) :handle) "alice"))
          (should (equal next "next"))
          (funcall fetch "bob" #'ignore #'ert-fail next)
          (funcall fetch "@Bob" #'ignore #'ert-fail next)
          (chirp-backend-invalidate-user "@BOB")
          (funcall fetch "bob" #'ignore #'ert-fail next)
          (should (equal (nreverse requests) `((,path nil) (,path "next") (,path "next")))))))))

(ert-deftest chirp-backend-late-menu-read-after-pin-save ()
  (let ((chirp-backend--read-cache (make-hash-table :test #'equal))
        (chirp-backend--pending-read-requests (make-hash-table :test #'equal))
        (chirp-backend-read-cache-ttl 60)
        (pin '((__typename . "TagPinnedTimeline") (tag . "new")))
        old pending result)
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () "session"))
              ((symbol-function 'chirp-x-graphql-request)
               (lambda (op _vars ok &rest _)
                 (pcase (plist-get op :name)
                   ("UpdatePinnedTimelines"
                    (funcall ok `((data (update_pinned_timelines (pinned_timelines ,pin))))))
                   ("PinnedTimelines"
                    (if old (funcall ok `((data (pinned_timelines (pinned_timelines ,pin)))))
                      (setq old ok)))))))
      (chirp-backend-timeline-menu nil (lambda (pins _) (setq pending pins)))
      (chirp-backend-save-pins '((topic "new" "new")) #'ignore #'ert-fail)
      (funcall old '((data (pinned_timelines (pinned_timelines)))))
      (chirp-backend-timeline-menu nil (lambda (pins _) (setq result pins)))
      (should (equal result '((topic "new" "new"))))
      (should (equal pending result)))))

(ert-deftest chirp-backend-list-normalizes-list-urls ()
  "List requests should pass a URL's numeric id to direct X GraphQL."
  (let (operation variables)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (request-operation request-variables callback &rest _options)
                 (setq operation request-operation
                       variables request-variables)
                 (funcall
                  callback
                  (chirp-backend-test--timeline-payload
                   '("data" "list" "tweets_timeline" "timeline") nil)))))
      (chirp-backend-list "https://x.com/i/lists/1956792682412345678" #'ignore))
    (should (equal (plist-get operation :name) "ListLatestTweetsTimeline"))
    (should (equal (alist-get "listId" variables nil nil #'string=)
                   "1956792682412345678"))))

(ert-deftest chirp-backend-thread-passes-explicit-max-results ()
  "Thread requests should pass Chirp's explicit limit and focus id to X."
  (let ((chirp-thread-max-results 20)
        operation
        variables)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (request-operation request-variables callback &rest _options)
                 (setq operation request-operation
                       variables request-variables)
                 (funcall
                  callback
                  (chirp-backend-test--thread-payload
                   (list
                    (chirp-backend-test--timeline-entry
                     '(("rest_id" . "123")
                       ("legacy" . (("full_text" . "hello")))))))))))
      (chirp-backend-thread "123" #'ignore))
    (should (equal (plist-get operation :name) "TweetDetail"))
    (should (equal (alist-get "focalTweetId" variables nil nil #'string=)
                   "123"))
    (should (equal (alist-get "count" variables nil nil #'string=) 20))))

(ert-deftest chirp-backend-thread-accepts-a-retweet-wrapper-id ()
  "A retweet permalink should match its raw wrapper after normalization."
  (let ((chirp-backend-read-cache-ttl 0)
        result
        failure)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_operation _variables callback &rest _options)
                 (let* ((original
                         '(("rest_id" . "200")
                           ("legacy" . (("full_text" . "original")))))
                        (wrapper
                         `(("rest_id" . "100")
                           ("legacy" .
                            (("full_text" . "RT @user: original")
                             ("retweeted_status_result" .
                              (("result" . ,original))))))))
                   (funcall
                    callback
                    (chirp-backend-test--thread-payload
                     (list (chirp-backend-test--timeline-entry wrapper))))))))
      (chirp-backend-thread
       "100"
       (lambda (tweets _envelope)
         (setq result tweets))
       (lambda (message)
         (setq failure message))))
    (should-not failure)
    (should (equal (plist-get (car result) :id) "200"))))

(ert-deftest chirp-backend-article-uses-direct-rich-content-operation ()
  "Article enrichment should request and normalize direct X article data."
  (let ((chirp-backend-read-cache-ttl 0)
        operation variables result failure)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (request-operation request-variables callback &rest _options)
                 (setq operation request-operation
                       variables request-variables)
                 (funcall
                  callback
                  (chirp-backend-test--payload-at-path
                   '("data" "tweetResult" "result")
                   '(("rest_id" . "123")
                     ("legacy" . (("full_text" . "Article preview")))
                     ("article" .
                      (("article_results" .
                        (("result" .
                          (("title" . "Longform")
                           ("plain_text" . "Full article body.")))))))))))))
      (chirp-backend-article
       "123"
       (lambda (tweet _envelope)
         (setq result tweet))
       (lambda (message)
         (setq failure message))))
    (should-not failure)
    (should (equal (plist-get operation :name) "TweetResultByRestId"))
    (should (equal (alist-get "tweetId" variables nil nil #'string=) "123"))
    (should (equal (plist-get result :article-title) "Longform"))
    (should (equal (plist-get result :article-text) "Full article body."))))

(ert-deftest chirp-backend-tweet-weighted-length-handles-wide-text-emoji-and-urls ()
  "Create routing should follow X weighting for common text forms."
  (should (= (chirp-backend-tweet-weighted-length (make-string 280 ?x))
             280))
  (should (= (chirp-backend-tweet-weighted-length (make-string 141 ?你))
             282))
  (should (= (chirp-backend-tweet-weighted-length "👩‍👩‍👧‍👦") 2))
  (should (= (chirp-backend-tweet-weighted-length
              (apply #'concat (make-list 57 "←‍←")))
             285))
  (should (= (chirp-backend-tweet-weighted-length
              (concat "see https://example.com/" (make-string 400 ?x)))
             27)))

(ert-deftest chirp-backend-compose-creates-a-short-direct-post ()
  "Short drafts should use CreateTweet and return the created tweet ID."
  (let (operation variables result envelope failure)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (request-operation request-variables callback &rest _options)
                 (setq operation request-operation
                       variables request-variables)
                 (funcall
                  callback
                  (chirp-backend-test--payload-at-path
                   '("data" "create_tweet" "tweet_results" "result")
                   '(("rest_id" . "123")))))))
      (chirp-backend-compose
       :kind 'post :text "hello" :attachments nil
       :callback (lambda (created raw-envelope)
                   (setq result created
                         envelope raw-envelope))
       :errback (lambda (message)
                  (setq failure message))))
    (should-not failure)
    (should (equal (plist-get operation :name) "CreateTweet"))
    (should (equal (plist-get result :id) "123"))
    (should envelope)
    (should (equal (alist-get "tweet_text" variables nil nil #'string=)
                   "hello"))
    (should (vectorp
             (chirp-get-in variables '("media" "media_entities"))))
    (should (vectorp
             (chirp-get variables "semantic_annotation_ids")))))

(ert-deftest chirp-backend-compose-builds-reply-quote-and-media-variables ()
  "Replies and quotes should share create routing with structured targets."
  (let ((file (make-temp-file "chirp-backend-compose-" nil ".png")))
    (unwind-protect
        (dolist (kind '(reply quote))
          (let (variables uploaded result)
            (cl-letf (((symbol-function 'chirp-x-upload-media)
                       (lambda (path callback &rest _options)
                         (should (equal path file))
                         (setq uploaded t)
                         (funcall callback "media-1")))
                      ((symbol-function 'chirp-x-graphql-request)
                       (lambda (_operation request-variables callback
                                &rest _options)
                         (setq variables request-variables)
                         (funcall
                          callback
                          (chirp-backend-test--payload-at-path
                           '("data" "create_tweet" "tweet_results" "result")
                           '(("rest_id" . "456")))))))
              (chirp-backend-compose
               :kind kind :text "hello" :target-id "99" :target-handle "alice"
               :attachments (list file)
               :callback (lambda (created _envelope)
                           (setq result created))))
            (should uploaded)
            (should (equal (plist-get result :id) "456"))
            (let* ((entities
                    (chirp-get-in variables '("media" "media_entities")))
                   (entity (aref entities 0)))
              (should (= (length entities) 1))
              (should (equal (chirp-get entity "media_id") "media-1"))
              (should (vectorp (chirp-get entity "tagged_users"))))
            (pcase kind
              ('reply
               (should
                (equal
                 (chirp-get-in
                  variables '("reply" "in_reply_to_tweet_id"))
                 "99")))
              ('quote
               (should
                (equal (chirp-get variables "attachment_url")
                       "https://x.com/alice/status/99"))))))
      (should (equal (chirp-get (chirp-backend--compose-variables
                                 'quote "hello" "99" nil nil)
                                "attachment_url")
                     "https://x.com/i/status/99"))
      (delete-file file))))

(ert-deftest chirp-backend-compose-routes-wide-text-to-create-note-tweet ()
  "Drafts over 280 weighted units should use CreateNoteTweet."
  (let (operation variables result)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (request-operation request-variables callback
                        &rest _options)
                 (setq operation request-operation
                       variables request-variables)
                 (funcall
                  callback
                  (chirp-backend-test--payload-at-path
                   '("data" "notetweet_create" "tweet_results" "result")
                   '(("rest_id" . "789")))))))
      (chirp-backend-compose
       :kind 'post :text (make-string 141 ?你) :attachments nil
       :callback (lambda (created _envelope)
                   (setq result created))))
    (should (equal (plist-get operation :name) "CreateNoteTweet"))
    (should (assoc-string "disallowed_reply_options" variables t))
    (should (equal (plist-get result :id) "789"))
    (should (assoc-string
             "longform_notetweets_creation_enabled"
             (plist-get operation :features) t))))

(ert-deftest chirp-backend-compose-does-not-retry-an-ambiguous-create-failure ()
  "A failed create request should be surfaced after exactly one attempt."
  (let ((request-count 0)
        failure)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_operation _variables _callback &rest options)
                 (setq request-count (1+ request-count))
                 (funcall (plist-get options :errback) "Connection reset"))))
      (chirp-backend-compose
       :kind 'post :text "hello" :attachments nil :callback #'ignore
       :errback (lambda (message)
                  (setq failure message))))
    (should (= request-count 1))
    (should (equal failure "Connection reset"))))

(ert-deftest chirp-backend-compose-rejects-a-success-without-a-tweet-id ()
  "An empty create result should be treated as a failed publication."
  (let (success failure)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_operation _variables callback &rest _options)
                 (funcall callback '(("data" . (("create_tweet" . nil))))))))
      (chirp-backend-compose
       :kind 'post :text "hello" :attachments nil
       :callback (lambda (&rest _args)
                   (setq success t))
       :errback (lambda (message)
                  (setq failure message))))
    (should-not success)
    (should (string-match-p "did not return a created tweet ID" failure))))

(ert-deftest chirp-backend-request-rejects-unknown-actions-without-a-process ()
  "Unknown legacy action names should fail instead of starting a process."
  (let (failure)
    (chirp-backend-request
     '("unknown") #'ignore
     (lambda (message)
       (setq failure message)))
    (should (equal failure "Unknown Chirp backend action: unknown"))))

(ert-deftest chirp-home-paginates-after-the-feed-reorders ()
  "Keep the unread tail before continuing with the refreshed feed's cursor."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (chirp-default-max-results 2)
          (chirp-timeline-load-more-step 2)
          calls)
      (cl-letf (((symbol-function 'chirp-buffer) (lambda () buffer))
                ((symbol-function 'chirp-display-buffer) #'ignore)
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                ((symbol-function 'chirp-x-graphql-request)
                 (lambda (_op variables done &rest _)
                   (let* ((cursor (cdr (assoc "cursor" variables)))
                          (ids (cond (cursor '("4" "5")) (calls '("9")) (t '("1" "2" "3"))))
                          (next (cond (cursor nil) (calls "new-bottom") (t "original-bottom"))))
                     (push cursor calls)
                     (funcall done
                              (chirp-backend-test--home-timeline-payload
                               (append
                                (mapcar (lambda (id)
                                          (chirp-backend-test--timeline-entry
                                           `(("rest_id" . ,id) ("legacy" . (("full_text" . ,id))))))
                                        ids)
                                (when next (list (chirp-backend-test--bottom-cursor next))))))))))
        (chirp-timeline-open-home)
        (chirp-refresh)
        (should (chirp-restore-point-anchor "2"))
        (call-interactively (key-binding (kbd "n")))
        (should (equal calls '(nil nil)))
        (should (equal (chirp-entry-id-at-point) "2"))
        (should (equal chirp--timeline-next-cursor "new-bottom"))
        (call-interactively (key-binding (kbd "N")))
        (should (equal (reverse calls) '(nil nil "new-bottom")))
        (should (equal (mapcar #'chirp-tweet-key (chirp-timeline--buffer-tweets buffer))
                       '("9" "1" "2" "3" "4" "5")))
        (should chirp--timeline-exhausted-p)))))

(ert-deftest chirp-backend-bookmarks-continues-an-oversized-page ()
  "Read the v2 bookmark timeline and exhaust local items before fetching again."
  (let ((chirp-default-max-results 1) requests ids cursor)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (op variables cb &rest _)
                 (push (list (plist-get op :name) (chirp-get variables "count")
                             (chirp-get variables "cursor")) requests)
                 (funcall cb
                          (chirp-backend-test--timeline-payload
                           '("data" "bookmark_timeline_v2" "timeline")
                           (append
                            (mapcar (lambda (id)
                                      (chirp-backend-test--timeline-entry
                                       `(("rest_id" . ,id)
                                         ("legacy" . (("full_text" . "example"))))))
                                    '("71" "72"))
                            (list (chirp-backend-test--bottom-cursor "remote"))))))))
      (dotimes (_ 2)
        (chirp-backend-bookmarks
         (lambda (tweets envelope)
           (push (plist-get (car tweets) :id) ids)
           (setq cursor (chirp-backend-envelope-next-cursor envelope)))
         #'ert-fail nil cursor)))
    (should (equal (nreverse ids) '("71" "72")))
    (should (equal requests '(("Bookmarks" 1 nil))))
    (should (equal cursor "remote"))))

(ert-deftest chirp-backend-bookmark-transport-reads-http-response ()
  "Exercise the public bookmark action down to signed HTTP and back."
  (let ((material (list :key (make-string 48 ?a) :animation "1234abcd"))
        prepared headers user-agent method outcome)
    (cl-letf (((symbol-function 'chirp-x-credentials)
               (lambda () '(:auth-token "example" :ct0 "csrf" :bearer-token "public")))
              ((symbol-function 'chirp-x-transaction-prepare)
               (lambda (_creds _ua cb _err)
                 (setq prepared t)
                 (funcall cb material)))
              ((symbol-function 'url-retrieve)
               (lambda (url cb &optional _args _silent inhibit-cookies)
                 (should inhibit-cookies)
                 (should (string-suffix-p "/CreateBookmark" url))
                 (should (equal url-request-method "POST"))
                 (setq method url-request-method
                       user-agent url-user-agent
                       headers url-request-extra-headers)
                 (should (equal (chirp-get-in (json-parse-string url-request-data
                                                                :object-type 'alist)
                                               '("variables" "tweet_id"))
                                "123"))
                 (with-current-buffer (generate-new-buffer " *chirp test response*")
                   (setq-local url-http-response-status 200)
                   (setq-local url-http-end-of-headers (point-marker))
                   (insert "{\"data\":{\"tweet_bookmark_put\":\"Done\"}}")
                   (funcall cb nil)))))
      (chirp-backend-request '("bookmark" "123")
                             (lambda (data _)
                               (setq outcome (chirp-get-in data '("data" "tweet_bookmark_put"))))
                             #'ert-fail))
    (should prepared)
    (should-not (multibyte-string-p method))
    (should (equal user-agent chirp-x-user-agent))
    (should-not (multibyte-string-p user-agent))
    (should-not (assoc "User-Agent" headers))
    (should-not (assoc "Accept" headers))
    (should (assoc "X-Client-Transaction-Id" headers))
    (should (assoc "X-Client-UUID" headers))
    (should (equal outcome "Done"))))

(ert-deftest chirp-x-post-with-utf8-body-builds-unibyte-http-request ()
  "Posting non-ASCII UTF-8 JSON must produce a strictly unibyte HTTP request."
  (url-do-setup)
  (let ((material (list :key (make-string 48 ?a) :animation "1234abcd"))
        raw-request)
    (with-temp-buffer
      (cl-letf (((symbol-function 'chirp-x-credentials)
                 (lambda () '(:auth-token "example" :ct0 "csrf" :bearer-token "public")))
                ((symbol-function 'chirp-x-transaction-prepare)
                 (lambda (_creds _ua cb _err) (funcall cb material)))
                ((symbol-function 'url-use-cookies) (lambda (_) nil))
                ((symbol-function 'url-retrieve)
                 (lambda (url cb &rest _)
                   (let ((m url-request-method)
                         (ua url-user-agent)
                         (priv url-privacy-level)
                         (acc url-mime-accept-string)
                         (cs url-mime-charset-string)
                         (lang url-mime-language-string)
                         (ext url-extensions-header)
                         (hdrs url-request-extra-headers)
                         (data url-request-data))
                     (with-temp-buffer
                       (setq-local url-http-target-url (url-generic-parse-url url))
                       (setq-local url-http-method m)
                       (setq-local url-user-agent ua)
                       (setq-local url-privacy-level priv)
                       (setq-local url-mime-accept-string acc)
                       (setq-local url-mime-charset-string cs)
                       (setq-local url-mime-language-string lang)
                       (setq-local url-http-extensions-header ext)
                       (setq-local url-http-proxy nil)
                       (setq-local url-http-referer nil)
                       (setq-local url-http-extra-headers hdrs)
                       (setq-local url-http-data data)
                       (setq raw-request (url-http-create-request))))
                   (with-current-buffer (generate-new-buffer " *chirp utf8*")
                     (setq-local url-http-response-status 200)
                     (setq-local url-http-end-of-headers (point-marker))
                     (insert "{\"data\":{\"create_tweet\":{\"tweet_results\":{\"result\":{\"rest_id\":\"42\"}}}}}")
                     (funcall cb nil)))))
        (chirp-backend-compose
         :kind 'quote :text "中文测试 🚀" :target-id "99" :target-handle "alice"
         :attachments nil :callback #'ignore :errback #'ert-fail)))
    (should (stringp raw-request))
    (should-not (multibyte-string-p raw-request))
    (should (= (length raw-request) (string-bytes raw-request)))
    (should (string-match-p (regexp-quote (concat "User-Agent: " chirp-x-user-agent "\r\n"))
                            raw-request))
    (should-not (string-match-p "URL/Emacs" raw-request))
    (should (equal (chirp-redact-http-error "Multibyte text in HTTP request: Cookie: auth_token=secret")
                   "X request encoding error"))
    (should-not (string-match-p "secret"
                                (chirp-redact-http-error "Cookie: auth_token=secret\nX-Csrf-Token: secret")))))

(ert-deftest chirp-backend-search-http-error-is-a-read-failure ()
  (let ((material (list :key (make-string 48 ?a) :animation "1234abcd"))
        headers failure)
    (cl-letf (((symbol-function 'chirp-x-credentials)
               (lambda () '(:auth-token "example" :ct0 "csrf" :bearer-token "public")))
              ((symbol-function 'chirp-x-transaction-prepare)
               (lambda (_creds _ua cb _err)
                 (funcall cb material)))
              ((symbol-function 'url-retrieve)
               (lambda (url callback &rest _)
                 (should (string-suffix-p "/SearchTimeline" url))
                 (should (equal url-request-method "POST"))
                 (setq headers url-request-extra-headers)
                 (with-current-buffer (generate-new-buffer " *chirp search response*")
                   (setq-local url-http-response-status 503)
                   (setq-local url-http-end-of-headers (point-marker))
                   (funcall callback nil)))))
      (chirp-backend-search "emacs" #'ert-fail (lambda (reason) (setq failure reason))))
    (should (assoc "X-Client-Transaction-Id" headers))
    (should (string-match-p "HTTP 503" failure))
    (should-not (string-match-p "write" failure))))

(ert-deftest chirp-x-signs-rest-writes-strictly-and-reads-with-fallback ()
  "All X API calls should attach transaction IDs, with graceful fallback on reads."
  (let ((material (list :key (make-string 48 ?a) :animation "1234abcd"))
        signed-paths captured-headers failure)
    (cl-letf (((symbol-function 'chirp-x-credentials)
               (lambda () '(:auth-token "example" :ct0 "csrf" :bearer-token "public")))
              ((symbol-function 'chirp-x-transaction-prepare)
               (lambda (_creds _ua cb _err) (funcall cb material)))
              ((symbol-function 'chirp-x-transaction-id)
               (lambda (_mat verb path &rest _)
                 (push (cons verb path) signed-paths)
                 "signed-tx"))
              ((symbol-function 'url-retrieve)
               (lambda (_url cb &rest _)
                 (push url-request-extra-headers captured-headers)
                 (with-current-buffer (generate-new-buffer " *chirp rest*")
                   (setq-local url-http-response-status 200)
                   (setq-local url-http-end-of-headers (point-marker))
                   (insert "{\"ok\":true}")
                   (funcall cb nil)))))
      ;; REST POST write (follow) signs strictly with POST and pathname.
      (chirp-x-api-request 'web "1.1/friendships/create.json" #'ignore
                           :method 'post :form '(("user_id" . "42"))
                           :errback #'ert-fail)
      ;; REST GET read signs with GET and query-stripped pathname.
      (chirp-x-api-request 'web "1.1/search/typeahead.json" #'ignore
                           :query '(("q" . "alice"))
                           :errback #'ert-fail)
      (should (equal (nreverse signed-paths)
                     '(("POST" . "/i/api/1.1/friendships/create.json")
                       ("GET" . "/i/api/1.1/search/typeahead.json"))))
      (should (= (length captured-headers) 2))
      (dolist (hdrs captured-headers)
        (should (equal (cdr (assoc "X-Client-Transaction-Id" hdrs)) "signed-tx"))))
    ;; When transaction preparation fails: writes fail closed, reads degrade gracefully.
    (setq captured-headers nil failure nil)
    (cl-letf (((symbol-function 'chirp-x-credentials)
               (lambda () '(:auth-token "example" :ct0 "csrf" :bearer-token "public")))
              ((symbol-function 'chirp-x-transaction-prepare)
               (lambda (_creds _ua _cb err) (funcall err "bootstrap unavailable")))
              ((symbol-function 'url-retrieve)
               (lambda (_url cb &rest _)
                 (push url-request-extra-headers captured-headers)
                 (with-current-buffer (generate-new-buffer " *chirp fallback*")
                   (setq-local url-http-response-status 200)
                   (setq-local url-http-end-of-headers (point-marker))
                   (insert "{\"ok\":true}")
                   (funcall cb nil)))))
      (chirp-x-api-request 'web "1.1/friendships/create.json" #'ert-fail
                           :method 'post :form '(("user_id" . "42"))
                           :errback (lambda (msg) (setq failure msg)))
      (should (equal failure "bootstrap unavailable"))
      (should-not captured-headers)
      (chirp-x-api-request 'web "1.1/search/typeahead.json" #'ignore
                           :query '(("q" . "alice"))
                           :errback #'ert-fail)
      (should (= (length captured-headers) 1))
      (should-not (assoc "X-Client-Transaction-Id" (car captured-headers))))))

(ert-deftest chirp-x-reports-only-the-limit-headers-of-the-failed-request ()
  "Surface quota headers on rate-limit and automation errors without leaking cookies."
  (let* ((body "{\"errors\":[{\"message\":\"Write refused\",\"code\":344}]}")
         (headers "X-Rate-Limit-Remaining: 17\r\nRetry-After: 60")
         (expected "X request failed [x-rate-limit-remaining=17, retry-after=60]: Write refused (344)"))
    (with-temp-buffer
      (insert "HTTP/1.1 200 OK\r\nSet-Cookie: private\r\n" headers "\r\n\r\n")
      (setq-local url-http-end-of-headers (point-marker) url-http-response-status 200)
      (insert body)
      (should (equal (chirp-x--decode-response nil nil 'post) (list :error expected))))))

(ert-deftest chirp-backend-account-change-isolates-viewer-reads ()
  "Switching accounts must isolate both cached and in-flight Viewer reads."
  (let ((chirp-backend--read-session nil)
        (chirp-backend--read-cache (make-hash-table :test #'equal))
        (chirp-backend--pending-read-requests (make-hash-table :test #'equal))
        (chirp-backend-read-cache-ttl 60)
        (process-environment (copy-sequence process-environment))
        replies received)
    (setenv "TWITTER_CT0" "test")
    (setenv "TWITTER_AUTH_TOKEN" "first")
    (cl-letf (((symbol-function 'chirp-x-clear-credentials) #'ignore)
              ((symbol-function 'chirp-backend--viewer-request)
               (lambda (ok fail) (push (cons ok fail) replies))))
      (chirp-backend-whoami #'ert-fail #'ert-fail)
      (chirp-logout)
      (cl-flet ((read-viewer ()
                  (chirp-backend-whoami (lambda (user _) (push user received)) #'ert-fail)))
        (read-viewer)
        (should (= (length replies) 2))
        (funcall (car (cadr replies)) "before logout" nil)
        (read-viewer)
        (funcall (caar replies) "first" nil)
        (read-viewer)
        (should (equal received '("first" "first" "first")))
        (setenv "TWITTER_AUTH_TOKEN" "second")
        (read-viewer)
        (should (= (length replies) 3))
        (setenv "TWITTER_AUTH_TOKEN" "third")
        (read-viewer)
        (should (= (length replies) 4))
        (funcall (caadr replies) "second" nil)
        (funcall (caar replies) "third" nil)
        (read-viewer)
        (should (equal received '("third" "third" "first" "first" "first")))))))

(ert-deftest chirp-home-likes-the-same-post-independently-across-accounts ()
  (save-window-excursion
    (let* ((process-environment (copy-sequence process-environment))
           (chirp-tweet-state-overrides (make-hash-table :test #'equal))
           (chirp-thread-spam-rules-file nil)
           (payload (chirp-backend-test--home-timeline-payload
                     (list (chirp-backend-test--timeline-entry
                            '((rest_id . "423") (legacy . ((full_text . "Shared post"))))))))
           views writes)
      (setenv "TWITTER_CT0" "test")
      (unwind-protect
          (cl-letf (((symbol-function 'chirp-x-graphql-request)
                     (lambda (_op _vars ok &rest _) (funcall ok payload)))
                    ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                    ((symbol-function 'chirp-backend-request)
                     (lambda (args ok _fail) (push (car args) writes) (funcall ok nil nil))))
            (dolist (account '("review-a" "review-b"))
              (setenv "TWITTER_AUTH_TOKEN" account)
              (chirp-timeline-open-home)
              (push (current-buffer) views)
              (goto-char (chirp-entry-position-by-id "423"))
              (call-interactively #'chirp-toggle-like-at-point))
            (should (equal writes '("like" "like"))))
        (mapc #'kill-buffer views)))))

(ert-deftest chirp-x-recognizes-created-post-in-partial-response ()
  (dolist (case '((200 "123" :success) (403 "123" :error)
                  (200 nil :error) (200 "invalid" :error)))
    (pcase-let ((`(,status ,id ,outcome) case))
      (with-temp-buffer
        (setq-local url-http-response-status status)
        (insert (json-encode
                 `((data . ((create_tweet . ((tweet_results . ((result . ((rest_id . ,id)))))))))
                   (errors . [((message . "Optional field unavailable")
                               (path . ["create_tweet" "tweet_results" "result" "card"]))]))))
        (should (eq (car (chirp-x--decode-response nil nil 'post)) outcome))))))

(ert-deftest chirp-backend-notifications-classifies-posts-in-modules ()
  (dolist (case '(("mention") ("quote" ("is_quote_status" . t))))
    (let* ((entry (chirp-backend-test--module-entry
                   `(("rest_id" . "42")
                     ("legacy" . (("full_text" . "@me news") ,@(cdr case))))))
           (item (car (chirp-backend--entry-notifications entry nil))))
      (should (equal (chirp-get item "type") (car case)))
      (should (equal (chirp-get item "tweetId") "42")))))

(ert-deftest chirp-backend-notifications-retains-overflow-before-remote-cursor ()
  (let* ((entries (mapcar (lambda (id) `((content . ((itemContent . ((id . ,id)
                                                                      (rich_message . ((text . "Liked")))))))))
                          '("1" "2" "3")))
         (payload (chirp-backend-test--payload-at-path
                   '("data" "viewer_v2" "user_results" "result" "notification_timeline" "timeline")
                   `((instructions . (((entries . ,(append entries
                                                          (list (chirp-backend-test--bottom-cursor "end"))))))))))
         calls next pages)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_op variables ok &rest _)
                 (push (chirp-get variables "cursor") calls)
                 (funcall ok payload))))
      (cl-flet ((receive (items env)
                  (push (mapcar (lambda (item) (chirp-get item "id")) items) pages)
                  (setq next (chirp-backend-envelope-next-cursor env))))
        (chirp-backend-notifications #'receive #'ert-fail 2)
        (chirp-backend-notifications #'receive #'ert-fail 2 next)
        (should (equal pages '(("3") ("1" "2"))))
        (should (equal calls '(nil)))
        (should (equal next "end"))
        (chirp-backend-notifications #'receive #'ert-fail 2 next)
        (should (equal calls '("end" nil)))))))

(ert-deftest chirp-thread-paginates-after-locating-the-focus ()
  (let ((chirp-thread-max-results 2)
        (chirp-backend-read-cache-ttl 0)
        ids cursor)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_op _args cb &rest _)
                 (funcall cb (chirp-backend-test--thread-payload
                              (mapcar (lambda (id)
                                        (chirp-backend-test--timeline-entry
                                         (list (cons "rest_id" id)
                                               '("legacy" ("full_text" . "text")))))
                                      '("1" "2" "3")))))))
      (chirp-backend-thread
       "3" (lambda (items envelope)
             (setq ids (mapcar #'chirp-tweet-key items)
                   cursor (chirp-backend-envelope-next-cursor envelope))) #'ert-fail)
      (should (equal ids '("3" "1")))
      (chirp-backend-thread "3" (lambda (items _) (should (equal (mapcar #'chirp-tweet-key items) '("2"))))
                            #'ert-fail cursor))))

(ert-deftest chirp-thread-keeps-the-ancestor-chain-on-the-first-page ()
  (let ((chirp-thread-max-results 1)
        (chirp-backend-read-cache-ttl 0)
        ids next)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_op _args ok &rest _)
                 (funcall ok (chirp-backend-test--thread-payload
                              (cl-loop for (id parent) in '(("4" "3") ("2" "1") ("3" "2") ("1" nil))
                                       collect (chirp-backend-test--timeline-entry
                                                `((rest_id . ,id)
                                                  (legacy . ((full_text . "post")
                                                             (in_reply_to_status_id_str . ,parent)))))))))))
      (cl-flet ((receive (items envelope)
                  (setq ids (mapcar #'chirp-tweet-key items)
                        next (chirp-backend-envelope-next-cursor envelope))))
        (chirp-backend-thread "3" #'receive #'ert-fail)
        (should (equal ids '("3" "1" "2")))
        (should next)
        (chirp-backend-thread "3" #'receive #'ert-fail next)
        (should (equal ids '("4")))))))

(ert-deftest chirp-x-distinguishes-partial-reads-from-rejected-writes ()
  (dolist (case '((200 get :success nil) (200 post :error nil)
                  (403 post :error nil) (503 post :error t)))
    (pcase-let ((`(,status ,method ,outcome ,uncertain) case))
      (with-temp-buffer
        (setq-local url-http-response-status status)
        (insert "{\"data\":{\"home\":{\"items\":[1]}},\"errors\":[{\"message\":\"Unavailable\"}]}")
        (let ((result (chirp-x--decode-response nil nil method)))
          (should (eq (car result) outcome))
          (if (eq outcome :success)
              (should (equal (chirp-get-in (cadr result) '("data" "home" "items")) '(1)))
            (should (string-match-p "Unavailable" (cadr result)))
            (should (eq uncertain (not (null (string-match-p "outcome is unknown" (cadr result))))))))))))

(ert-deftest chirp-backend-related-module-preserves-context-and-note-text ()
  (let* ((module (chirp-backend-test--module-entry
                  '((rest_id . "8") (legacy . ((full_text . "preview")))
                    (note_tweet . ((note_tweet_results . ((result . ((text . "full text")))))))))))
    (setcdr (assoc "entryId" module) "tweetdetailrelatedtweets-8")
    (let ((tweet (car (chirp-collect-top-level-tweets (chirp-backend--timeline-entry-tweets module)))))
      (should (eq (plist-get tweet :timeline-context) 'related))
      (should (equal (plist-get tweet :text) "full text")))))

(ert-deftest chirp-backend-native-follow-relationship-preserves-false-and-count ()
  (let ((rest (chirp-normalize-user '((screen_name . "a") (following . t) (followed_by . t))))
        (user (chirp-normalize-user
               '((rest_id . "42") (legacy . ((following . t) (friends_count . 12)))
                 (relationship_perspectives . ((following . nil)))))))
    (should (plist-get rest :viewer-following-p))
    (should (plist-get rest :viewer-followed-by-p))
    (should-not (plist-get rest :following))
    (should (= (plist-get user :following) 12))
    (should-not (plist-get user :viewer-following-p))))

(ert-deftest chirp-upload-validates-a-symlink-before-reading-and-chunks-its-target ()
  (let* ((dir (make-temp-file "chirp-image-" t))
         (image (expand-file-name "target.png" dir))
         (link (expand-file-name "link.png" dir))
         (chirp-x--upload-chunk-size 2)
         calls done)
    (unwind-protect
        (progn
          (with-temp-file image (insert "12345"))
          (make-symbolic-link image link)
          (let* ((material (list :key (make-string 48 ?a) :animation "1234abcd"))
                 (original '(:auth-token "example" :ct0 "csrf" :bearer-token "public"))
                 (active original))
            (cl-letf (((symbol-function 'chirp-x-credentials)
                       (lambda () active))
                      ((symbol-function 'chirp-x-transaction-prepare)
                       (lambda (_creds _ua cb _err) (funcall cb material)))
                      ((symbol-function 'chirp-x--request)
                       (lambda (url _method callback &rest options)
                         (should (string-prefix-p "https://upload.x.com/i/media/" url))
                         (should (equal (plist-get options :credentials) original))
                         (should (stringp (plist-get options :transaction-id)))
                         (let ((body (plist-get options :data)))
                           (cond
                            ((string-prefix-p "command=INIT" body)
                             (should (string-match-p "total_bytes=5" body))
                             (setq active '(:auth-token "second" :ct0 "changed"))
                             (funcall callback '((media_id_string . "42"))))
                            ((string-prefix-p "command=FINALIZE" body) (funcall callback nil))
                            (t (push body calls) (funcall callback nil)))))))
              (chirp-x-upload-media link (lambda (id) (setq done id)) :errback #'ert-fail)))
          (should (equal done "42"))
          (should (= (length calls) 3))
          (let ((chirp-x--upload-image-limit 4))
            (cl-letf (((symbol-function 'chirp-x--file-bytes)
                       (lambda (_) (ert-fail "Oversized file was read"))))
              (let (reason)
                (chirp-x-upload-media link #'ert-fail :errback (lambda (message) (setq reason message)))
                (should (string-match-p "at most" reason))))))
      (delete-directory dir t))))

(ert-deftest chirp-x-clears-transaction-cache-for-auth-and-automation-errors ()
  (dolist (case '((403 32 t t) (403 179 nil nil)
                  (403 353 t t) (200 89 t t)
                  (401 32 t t) (200 226 t nil)
                  (403 226 t nil)))
    (pcase-let ((`(,status ,code ,cleared ,login-hint) case)
                (chirp-x-transaction--cache '("hash" 9999999999 (:key "k" :animation "a"))))
      (with-temp-buffer
        (setq-local url-http-response-status status)
        (insert (format "{\"errors\":[{\"code\":%d,\"message\":\"Rejected\"}]}" code))
        (let ((result (chirp-x--decode-response nil nil 'post)))
          (should (eq (car result) :error))
          (should (eq (null chirp-x-transaction--cache) cleared))
          (should (eq (not (null (string-match-p "chirp-login" (cadr result)))) login-hint))
          (should-not (string-match-p "outcome is unknown" (cadr result))))))))

(ert-deftest chirp-x-query-id-overrides-replace-builtin-graphql-id ()
  "Configured `chirp-x-query-id-overrides' should replace built-in query IDs."
  (let ((chirp-x-query-id-overrides '(("HomeTimeline" . "customQueryId123")))
        (material (list :key (make-string 48 ?a) :animation "1234abcd"))
        requested-url tx-id signed-path)
    (cl-letf (((symbol-function 'chirp-x-credentials)
               (lambda () '(:auth-token "example" :ct0 "csrf" :bearer-token "public")))
              ((symbol-function 'chirp-x-transaction-prepare)
               (lambda (_creds _ua cb _err) (funcall cb material)))
              ((symbol-function 'chirp-x-transaction-id)
               (lambda (_mat verb path &rest _)
                 (setq signed-path (cons verb path))
                 "tx-home"))
              ((symbol-function 'chirp-x--request)
               (lambda (url _method cb &rest options)
                 (setq requested-url url
                       tx-id (plist-get options :transaction-id))
                 (funcall cb '((data . nil))))))
      (chirp-x-graphql-request
       '(:name "HomeTimeline" :query-id "oldId" :method get)
       '(("count" . 20))
       #'ignore))
    (should (string-match-p "/customQueryId123/HomeTimeline\\?" requested-url))
    (should (equal signed-path '("GET" . "/i/api/graphql/customQueryId123/HomeTimeline")))
    (should (equal tx-id "tx-home"))))

(defun chirp-backend-test--transaction-html ()
  "Return a minimal valid X home HTML document for transaction tests."
  (let* ((key (base64-encode-string (apply #'unibyte-string (number-sequence 0 47)) t))
         (row " 10,20 30,40 50,60 h 70 s 80,90 100,110")
         (path (concat "M 10,30 C" (string-join (make-list 16 row) "C")))
         (svgs (mapconcat
                (lambda (idx)
                  (format "<svg id=\"loading-x-anim-%d\"><g><path d=\"M0,0\"/><path d=\"%s\"/></g></svg>"
                          idx path))
                '(0 1 2 3)
                ""))
         (script "x.p=\"https://abs.twimg.com/responsive-web/client-web/\";x.u=e=>(({12:\"ondemand.s\"})[e]||e)+\".\"+({12:\"0123456789abcdef\"})[e]+\"a.js\""))
    (format "<html><head><meta name=\"twitter-site-verification\" content=\"%s\"/></head><body>%s<script>%s</script></body></html>"
            key svgs script)))

(ert-deftest chirp-x-transaction-bootstrap-material-and-id-are-deterministic ()
  "Transaction token generation should parse HTML/script fixtures and fail closed."
  (let* ((html (chirp-backend-test--transaction-html))
         (script "parseInt(k[1], 16); parseInt(k[2], 16); parseInt(k[3], 16); parseInt(k[4], 16);")
         (bootstrap (chirp-x-transaction-bootstrap html))
         (material (chirp-x-transaction-material bootstrap script))
         (id-a (chirp-x-transaction-id material "POST" "/i/api/graphql/abc/CreateTweet" 1700000000 42))
         (id-b (chirp-x-transaction-id material "POST" "/i/api/graphql/abc/CreateTweet" 1700000000 42))
         (id-c (chirp-x-transaction-id material "POST" "/i/api/graphql/abc/FavoriteTweet" 1700000000 42)))
    (should (equal (plist-get bootstrap :script-url)
                   "https://abs.twimg.com/responsive-web/client-web/ondemand.s.0123456789abcdefa.js"))
    (should (= (length (plist-get material :key)) 48))
    (should (string-match-p "\\`[A-Za-z0-9+/]+\\'" id-a))
    (should (equal id-a id-b))
    (should-not (equal id-a id-c))
    (should-error (chirp-x-transaction-bootstrap "<html><body>no meta</body></html>"))))

(ert-deftest chirp-x-transaction-prepare-caches-by-cookies-and-isolates-cdn-request ()
  "Bootstrap fetches should send cookies only to x.com and reuse fresh cache entries."
  (let ((chirp-x-transaction--cache nil)
        (chirp-x-transaction--pending nil)
        (html (chirp-backend-test--transaction-html))
        (script "parseInt(k[1], 16); parseInt(k[2], 16); parseInt(k[3], 16); parseInt(k[4], 16);")
        (creds-a '(:auth-token "token-a" :ct0 "csrf-a" :bearer-token "public"))
        (creds-b '(:auth-token "token-b" :ct0 "csrf-b" :bearer-token "public"))
        requests
        materials)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (url cb &optional _args _silent inhibit-cookies)
                 (should inhibit-cookies)
                 (push (cons url url-request-extra-headers) requests)
                 (with-current-buffer (generate-new-buffer " *chirp tx*")
                   (setq-local url-http-response-status 200)
                   (insert "\n")
                   (setq-local url-http-end-of-headers (copy-marker (1- (point))))
                   (insert (if (string-prefix-p "https://x.com/" url) html script))
                   (funcall cb nil)))))
      (chirp-x-transaction-prepare creds-a "UA" (lambda (m) (push m materials)) #'ert-fail)
      (chirp-x-transaction-prepare creds-a "UA" (lambda (m) (push m materials)) #'ert-fail)
      (should (= (length requests) 2))
      (should (= (length materials) 2))
      (let ((cdn-req (car requests))
            (home-req (cadr requests)))
        (should (equal (car home-req) "https://x.com/home"))
        (should (assoc "Cookie" (cdr home-req)))
        (should (string-prefix-p "https://abs.twimg.com/" (car cdn-req)))
        (should-not (assoc "Cookie" (cdr cdn-req))))
      (chirp-x-transaction-prepare creds-b "UA" (lambda (m) (push m materials)) #'ert-fail)
      (should (= (length requests) 4)))))

(ert-deftest chirp-x-credentials-unifies-env-auth-file-and-auth-source ()
  "Credentials should follow env > auth-file > auth-source identically in GUI and TUI."
  (let* ((dir (make-temp-file "chirp-auth-" t))
         (chirp-x-auth-file (expand-file-name "auth.json" dir))
         (env nil)
         (auth-source-map nil))
    (unwind-protect
        (progn
          (should (equal (chirp-x-parse-cookie-input
                          "Cookie: guest_id=1; auth_token=tok1; ct0=cs1; twid=u%3D1")
                         '("tok1" . "cs1")))
          (should (equal (chirp-x-parse-cookie-input
                          (concat "curl 'https://x.com/i/api/graphql/id/HomeTimeline' \\\n"
                                  "  -H 'cookie: guest_id=1; auth_token=curl-tok; ct0=curl-ct0' \\\n"
                                  "  -H 'x-csrf-token: curl-ct0'"))
                         '("curl-tok" . "curl-ct0")))
          (should (equal (chirp-x-parse-cookie-input
                          (concat "curl ^\"https://x.com/i/api/graphql/id/HomeTimeline^\" ^\r\n"
                                  "  -H ^\"cookie: auth_token=win-tok; ct0=win-ct0^\""))
                         '("win-tok" . "win-ct0")))
          (should-not (chirp-x-parse-cookie-input "plain-token-only"))
          (dolist (graphic '(nil t))
            (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) graphic))
                      ((symbol-function 'getenv) (lambda (name) (cdr (assoc name env))))
                      ((symbol-function 'auth-source-pick-first-password)
                       (lambda (&rest spec)
                         (cdr (assoc (plist-get spec :user) auth-source-map)))))
              (setq env nil auth-source-map nil)
              (chirp-x-clear-credentials)
              (should-not (chirp-x-credentials))
              (setq auth-source-map '(("auth_token" . "as-tok") ("ct0" . "as-ct0")))
              (should (equal (plist-get (chirp-x-credentials) :auth-token) "as-tok"))
              (chirp-x-save-credentials "file-tok" "file-ct0")
              (unless (eq system-type 'windows-nt)
                (should (= (logand (file-modes chirp-x-auth-file) #o777) #o600)))
              (should (equal (plist-get (chirp-x-credentials) :auth-token) "file-tok"))
              (setq env '(("TWITTER_AUTH_TOKEN" . "env-tok") ("TWITTER_CT0" . "env-ct0")))
              (should (equal (plist-get (chirp-x-credentials) :auth-token) "env-tok"))
              (setq env nil)
              (chirp-x-clear-credentials)
              (should-not (file-exists-p chirp-x-auth-file))
              (should (equal (plist-get (chirp-x-credentials) :auth-token) "as-tok")))))
      (when (file-directory-p dir)
        (delete-directory dir t)))))

(ert-deftest chirp-x-cookies-pbkdf2-and-chromium-decryption-round-trip ()
  "PBKDF2-SHA1 and Chromium cookie decryption should handle legacy and v24+ blobs."
  ;; RFC 6070 standard PBKDF2-HMAC-SHA1 vectors.
  (should (equal (encode-hex-string
                  (chirp-x-cookies--pbkdf2-sha1 "password" "salt" 1 20))
                 "0c60c80f961f0e71f3a9b524af6012062fe037a6"))
  (should (equal (encode-hex-string
                  (chirp-x-cookies--pbkdf2-sha1 "password" "salt" 2 20))
                 "ea6c014dc72d6f8ccd1ed92ace1d41f0d8de8957"))
  ;; Fixed ciphertext from an independent implementation, using synthetic data.
  (skip-unless (and (fboundp 'gnutls-ciphers) (assq 'AES-128-CBC (gnutls-ciphers))))
  (cl-letf (((symbol-function 'call-process-region)
             (lambda (&rest _) (ert-fail "Decryption started an external process"))))
    (let ((key (chirp-x-cookies--pbkdf2-sha1 "peanuts" "saltysalt" 1 16)))
      (dolist (sample '(("c9c67cb09644de24b5e44e493895db8b" . "tok-legacy-123")
                        ("10a2e44aa79cd3f87d2ce620638938cb0eacfcae5d4f96ebedbb2697f221877094ff4b3409f26615428052f17065e4e4" . "tok-v24-456")
                        ("c9c67cb09644de24b5e44e493895db8a" . nil)))
        (should (equal (chirp-x-cookies--decrypt-chromium-with-key
                        (concat "v10" (decode-hex-string (car sample))) ".x.com" key)
                       (cdr sample))))
      (cl-letf (((symbol-function 'gnutls-symmetric-decrypt)
                 (lambda (&rest _) (error "Decryption failed"))))
        (should-not (chirp-x-cookies--decrypt-chromium-with-key
                     (concat "v10" (make-string 16 ?a)) ".x.com" key))))))

(ert-deftest chirp-x-cookies-import-reads-sqlite-and-prefers-newest-browser ()
  "Importer should read unexpired SQLite cookies and compare epochs accurately."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (chirp-test-with-temp-dir root "chirp-browser-test-"
    (let* ((ff-root (expand-file-name "ff" root))
           (ff-db (expand-file-name "abc.default/cookies.sqlite" ff-root))
           (cr-root (expand-file-name "chrome" root))
           (cr-db (expand-file-name "Default/Cookies" cr-root))
           (secret-calls 0)
           (now-unix (floor (float-time)))
           (future-unix (+ now-unix 86400))
           (past-unix (- now-unix 86400))
           (now-unix-us (* now-unix 1000000))
           (older-chrome-filetime (+ (- now-unix-us 60000000)
                                     chirp-x-cookies--chromium-epoch-offset))
           (future-chrome-filetime (+ (* future-unix 1000000)
                                      chirp-x-cookies--chromium-epoch-offset))
           (past-chrome-filetime (+ (* past-unix 1000000)
                                    chirp-x-cookies--chromium-epoch-offset)))
      (chirp-test-write-sqlite-db
       ff-db
       `("CREATE TABLE moz_cookies (host TEXT, name TEXT, value TEXT, expiry INTEGER, lastAccessed INTEGER)"
         ;; Expired row with newer lastAccessed must be ignored.
         ("INSERT INTO moz_cookies VALUES ('.x.com', 'auth_token', 'expired-ff', ?, ?)"
          ,past-unix ,(+ now-unix-us 999999))
         ("INSERT INTO moz_cookies VALUES ('.x.com', 'auth_token', 'ff-auth', ?, ?)"
          ,future-unix ,now-unix-us)
         ("INSERT INTO moz_cookies VALUES ('.x.com', 'ct0', 'ff-ct0', 0, ?)"
          ,now-unix-us)))
      (chirp-test-write-sqlite-db
       cr-db
       `("CREATE TABLE cookies (host_key TEXT, name TEXT, value TEXT, encrypted_value BLOB, expires_utc INTEGER, last_access_utc INTEGER)"
         ("INSERT INTO cookies VALUES ('.x.com', 'auth_token', 'expired-cr', '', ?, ?)"
          ,past-chrome-filetime ,(+ older-chrome-filetime 999999))
         ("INSERT INTO cookies VALUES ('.x.com', 'auth_token', 'cr-auth', '', ?, ?)"
          ,future-chrome-filetime ,older-chrome-filetime)
         ("INSERT INTO cookies VALUES ('.x.com', 'ct0', 'cr-ct0', '', 0, ?)"
          ,older-chrome-filetime)))
      (let ((chirp-x-cookie-browser nil)
            (specs `((firefox :label "Firefox" :engine firefox :dirs (,ff-root))
                     (chrome :label "Chrome" :engine chromium :dirs (,cr-root)
                             :keychain-services ("Chrome Safe Storage")))))
        (cl-letf (((symbol-function 'chirp-x-cookies--specs) (lambda () specs))
                  ((symbol-function 'chirp-x-cookies--running-browsers) (lambda (_) nil))
                  ((symbol-function 'chirp-x-cookies--default-browser) (lambda (_) nil))
                  ((symbol-function 'chirp-x-cookies--chromium-secret)
                   (lambda (&rest _) (cl-incf secret-calls) '("pw" . 1))))
          ;; Firefox has newer unexpired timestamp than Chrome despite 1601 epoch offset.
          (let* ((iter (chirp-x-cookies-make-iterator))
                 (first (funcall iter))
                 (second (funcall iter)))
            (should (equal (plist-get first :browser) "Firefox"))
            (should (equal (plist-get first :auth-token) "ff-auth"))
            (should (equal (plist-get first :ct0) "ff-ct0"))
            (should (equal (plist-get second :browser) "Chrome"))
            (should (equal (plist-get second :auth-token) "cr-auth"))
            (should-not (funcall iter))
            (should (= secret-calls 0)))
          ;; Selecting Chrome explicitly imports Chrome's cookies.
          (let ((imported (chirp-x-cookies-import 'chrome)))
            (should (equal (plist-get imported :browser) "Chrome"))
            (should (equal (plist-get imported :auth-token) "cr-auth"))))))))

(ert-deftest chirp-x-cookies-prioritizes-running-browser-and-skips-denied-dirs ()
  "Importer should try running/default browsers first, support multi-profiles, and survive TCC errors."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (chirp-test-with-temp-dir root "chirp-browser-prio-"
    (let* ((chrome-root (expand-file-name "chrome" root))
           (dia-root (expand-file-name "dia" root))
           (dia-db1 (expand-file-name "Personal/Network/Cookies" dia-root))
           (dia-db2 (expand-file-name "Work/Network/Cookies" dia-root))
           (orig-dir-files (symbol-function 'directory-files))
           (chrome-touched nil)
           (future-filetime (+ (* (+ (floor (float-time)) 86400) 1000000)
                               chirp-x-cookies--chromium-epoch-offset))
           (specs `((chrome :label "Chrome" :engine chromium :dirs (,chrome-root)
                            :keychain-services ("Chrome Safe Storage"))
                    (dia :label "Dia" :engine chromium :dirs (,dia-root)
                         :keychain-services ("Dia Safe Storage" "Dia Storage")))))
      (make-directory chrome-root t)
      (chirp-test-write-sqlite-db
       dia-db1
       `("CREATE TABLE cookies (host_key TEXT, name TEXT, value TEXT, encrypted_value BLOB, expires_utc INTEGER, last_access_utc INTEGER)"
         ("INSERT INTO cookies VALUES ('.x.com', 'auth_token', 'dia-personal', '', ?, 13400000000000002)"
          ,future-filetime)
         ("INSERT INTO cookies VALUES ('.x.com', 'ct0', 'ct0-personal', '', ?, 13400000000000002)"
          ,future-filetime)))
      (chirp-test-write-sqlite-db
       dia-db2
       `("CREATE TABLE cookies (host_key TEXT, name TEXT, value TEXT, encrypted_value BLOB, expires_utc INTEGER, last_access_utc INTEGER)"
         ("INSERT INTO cookies VALUES ('.x.com', 'auth_token', 'dia-work', '', ?, 13400000000000001)"
          ,future-filetime)
         ("INSERT INTO cookies VALUES ('.x.com', 'ct0', 'ct0-work', '', ?, 13400000000000001)"
          ,future-filetime)))
      (let ((chirp-x-cookie-browser nil)
            (running '(dia))
            (default nil))
        (cl-letf (((symbol-function 'chirp-x-cookies--specs) (lambda () specs))
                  ((symbol-function 'chirp-x-cookies--running-browsers) (lambda (_) running))
                  ((symbol-function 'chirp-x-cookies--default-browser) (lambda (_) default))
                  ((symbol-function 'directory-files)
                   (lambda (dir &rest args)
                     (if (equal (expand-file-name dir) (expand-file-name chrome-root))
                         (progn
                           (setq chrome-touched t)
                           (signal 'file-error (list "Opening directory" "Operation not permitted" dir)))
                       (apply orig-dir-files dir args)))))
          ;; 1. Running Dia yields both profiles lazily without touching Chrome.
          (let* ((iter (chirp-x-cookies-make-iterator))
                 (first (funcall iter))
                 (second (funcall iter)))
            (should (equal (plist-get first :browser) "Dia (Personal)"))
            (should (equal (plist-get first :auth-token) "dia-personal"))
            (should (equal (plist-get second :browser) "Dia (Work)"))
            (should (equal (plist-get second :auth-token) "dia-work"))
            (should-not chrome-touched)
            (should-not (chirp-x-cookies-last-diagnostic)))
          ;; 2. Fallback scan hits TCC-denied Chrome, records diagnostic, and imports Dia.
          (setq running nil default nil chrome-touched nil)
          (let ((imported (chirp-x-cookies-import)))
            (should chrome-touched)
            (should (string-match-p "Chrome" (chirp-x-cookies-last-diagnostic)))
            (should (equal (plist-get imported :auth-token) "dia-personal")))
          ;; 3. Available-sources disambiguates both Dia profiles and survives Chrome TCC.
          (let ((sources (chirp-x-cookies-available-sources)))
            (should (= (length sources) 2))
            (should (equal (sort (mapcar (lambda (s) (plist-get s :label)) sources) #'string<)
                           '("Dia (Personal)" "Dia (Work)")))
            (should (string-match-p "Chrome" (chirp-x-cookies-last-diagnostic))))
          ;; 4. Selecting one profile explicitly imports only that profile.
          (let ((imported (chirp-x-cookies-import 'dia "Work")))
            (should (equal (plist-get imported :auth-token) "dia-work"))
            (should (equal (plist-get imported :browser) "Dia (Work)")))
          ;; 5. Tier order places running default first, then other running, then remaining.
          (setq running '(chrome dia) default 'dia)
          (should (equal (mapcar (lambda (tier) (mapcar #'car tier))
                                 (chirp-x-cookies--prioritized-tiers specs))
                         '((dia chrome))))
          (setq running nil default 'dia)
          (should (equal (mapcar (lambda (tier) (mapcar #'car tier))
                                 (chirp-x-cookies--prioritized-tiers specs))
                         '((dia) (chrome)))))))))

(ert-deftest chirp-backend-read-delivers-to-other-views-after-callback-error ()
  "A broken thread view must not consume another view's success or error."
  (dolist (reject '(nil t))
    (let ((chirp-backend--read-cache (make-hash-table :test #'equal))
          (chirp-backend--pending-read-requests (make-hash-table :test #'equal))
          (requests 0) resolve fail received warning)
      (cl-letf (((symbol-function 'chirp-x-graphql-request)
                 (lambda (_op _vars ok &rest options)
                   (cl-incf requests)
                   (setq resolve ok fail (plist-get options :errback))))
                ((symbol-function 'display-warning)
                 (lambda (_type text &rest _) (setq warning text))))
        (cl-flet ((broken-view (&rest _) (error "View failed to render")))
          (chirp-backend-thread "42" #'broken-view #'broken-view))
        (chirp-backend-tweet "42" (lambda (tweet _) (setq received (plist-get tweet :id)))
                             (lambda (reason) (setq received reason)))
        (should (= requests 1))
        (if reject
            (funcall fail "Request failed")
          (funcall resolve (chirp-backend-test--thread-payload
                            (list (chirp-backend-test--timeline-entry
                                   '(("rest_id" . "42") ("legacy" . (("full_text" . "post")))))))))
        (should (equal received (if reject "Request failed" "42")))
        (should (string-match-p "View failed to render" warning))))))

(ert-deftest chirp-quoted-detail-restarts-after-logout ()
  (let ((chirp-quoted-tweet-cache (make-hash-table :test #'equal))
        (chirp-backend--pending-read-requests (make-hash-table :test #'equal))
        (chirp-backend--read-cache (make-hash-table :test #'equal))
        (old (list :quoted-tweet (list :id "42")))
        (new (list :quoted-tweet (list :id "42")))
        (another (list :quoted-tweet (list :id "42")))
        requests)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_op _vars callback &rest _)
                 (push callback requests)))
              ((symbol-function 'chirp-x-clear-credentials) #'ignore)
              ((symbol-function 'chirp-x-credentials) #'ignore)
              ((symbol-function 'chirp-request-rerender) #'ignore))
      (chirp-enrich-quoted-tweets (list old) (current-buffer))
      (chirp-logout)
      (chirp-enrich-quoted-tweets (list new another) (current-buffer))
      (should (= 2 (length requests)))
      (funcall (cadr requests)
               '(("data" . (("tweetResult" . (("result" . (("rest_id" . "42")
                                                           ("legacy" . (("full_text" . "old session")))))))))))
      (funcall (car requests)
               '(("data" . (("tweetResult" . (("result" . (("rest_id" . "42")
                                                           ("legacy" . (("full_text" . "new session")))))))))))
      (should-not (plist-get (plist-get old :quoted-tweet) :text))
      (dolist (tweet (list new another))
        (should (equal (plist-get (plist-get tweet :quoted-tweet) :text)
                       "new session"))))))

(ert-deftest chirp-backend-compose-stops-after-upload-on-session-change ()
  (let ((session "first") uploaded created reason)
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () session))
              ((symbol-function 'chirp-x-upload-media)
               (lambda (_file ok &rest _) (setq uploaded ok)))
              ((symbol-function 'chirp-x-graphql-request)
               (lambda (&rest _) (setq created t))))
      (chirp-backend-compose
       :kind 'quote :text "Comment" :target-id "42"
       :attachments (list (locate-library "chirp"))
       :callback #'ignore :errback (lambda (error) (setq reason error)))
      (setq session "second")
      (funcall uploaded "123")
      (should-not created)
      (should (string-match-p "session" reason)))))

(ert-deftest chirp-media-only-and-long-post-validation-precedes-upload ()
  (let ((file (make-temp-file "chirp-media-" nil ".png"))
        uploaded operation failure)
    (unwind-protect
        (cl-letf (((symbol-function 'chirp-backend--upload-compose-media)
                   (lambda (_ ok _) (setq uploaded t) (funcall ok '("7"))))
                  ((symbol-function 'chirp-x-graphql-request)
                   (lambda (op _vars _ok &rest _) (setq operation (plist-get op :name)))))
          (dolist (case '(("" t "CreateTweet") ("" nil nil) (25000 t "CreateNoteTweet") (25001 t nil)))
            (setq operation nil uploaded nil failure nil)
            (chirp-backend-compose
             :kind 'post :text (if (integerp (car case)) (make-string (car case) ?a) (car case))
             :attachments (and (cadr case) (list file)) :callback #'ignore
             :errback (lambda (reason) (setq failure reason)))
            (should (equal operation (nth 2 case)))
            (should (eq uploaded (not (null operation))))
            (should (eq (stringp failure) (null operation)))))
      (delete-file file))))

(ert-deftest chirp-backend-tweet-weighted-length-avoids-redos-and-decimals ()
  "URL length counting should stay linear on long text and ignore decimals."
  (let ((t0 (float-time)))
    (should (= (chirp-backend-tweet-weighted-length (make-string 5000 ?a)) 5000))
    (should (= (chirp-backend-tweet-weighted-length
                (apply #'concat (make-list 1500 "a-")))
               3000))
    (should (< (- (float-time) t0) 0.5)))
  (should (= (chirp-backend-tweet-weighted-length "3.14") 4))
  (should (= (chirp-backend-tweet-weighted-length "Emacs 29.1") 10))
  (should (= (chirp-backend-tweet-weighted-length "init.el") 7))
  (should (= (chirp-backend-tweet-weighted-length "30.x的新特性") 12))
  (should (= (chirp-backend-tweet-weighted-length "foo@bar.com") 11))
  (should (= (chirp-backend-tweet-weighted-length "first.last@example.com") 22))
  (should (= (chirp-backend-tweet-weighted-length "name.al+lastname@foo.com") 24))
  (should (= (chirp-backend-tweet-weighted-length "#test.com @test.com $TVI.CA") 27))
  (should (= (chirp-backend-tweet-weighted-length "foo.bar123") 10))
  (should (= (chirp-backend-tweet-weighted-length "foo.中国123") 11))
  (should (= (chirp-backend-tweet-weighted-length "visit example.com/foo") 29))
  (should (= (chirp-backend-tweet-weighted-length "example.com/@alice") 23))
  (should (= (chirp-backend-tweet-weighted-length "example.com的文章") 29))
  (should (= (chirp-backend-tweet-weighted-length "看example.com的文章") 31))
  (should (= (chirp-backend-tweet-weighted-length "example.xn--fiqs8s") 23))
  (should (= (chirp-backend-tweet-weighted-length "example.xn--fiqs8s的文章") 29))
  (should (= (chirp-backend-tweet-weighted-length "example.xn--vermgensberatung-pwb/path") 23))
  (should (= (chirp-backend-tweet-weighted-length "example.中国") 23))
  (should (= (chirp-backend-tweet-weighted-length "example.中国的文章") 29))
  (should (= (chirp-backend-tweet-weighted-length "sub.example.中国") 23))
  ;; Official twitter-text conformance cases: CJK adjacency, Unicode paths,
  ;; accented/underscore/symbol hosts, newlines, TLD validation, and t.co rules.
  (cl-flet ((extract (text)
              (mapcar (lambda (span) (substring text (car span) (cdr span)))
                      (chirp-backend--tweet-url-spans text))))
    (should (equal (extract "http://twitter.com/これは日本語です。example.com中国語http://t.co/abcde한국twitter.comテストexample2.comテストhttp://twitter.com/abcde")
                   '("http://twitter.com/" "example.com" "http://t.co/abcde"
                     "twitter.com" "example2.com" "http://twitter.com/abcde")))
    (should (equal (extract "test http://example.comだよね.comtest/hogehoge")
                   '("http://example.com")))
    (should (equal (extract "foo.baz foo.co.jp www.xxxxxxx.baz www.foo.co.uk init.el foo.jp")
                   '("foo.co.jp" "www.foo.co.uk" "foo.jp")))
    (should (equal (extract "example.comてすとですtwitter.みんなです")
                   '("example.com" "twitter.みんな")))
    (should (equal (extract "Go to https://en.m.wikipedia.org/wiki/Hatfield–McCoy_feud please")
                   '("https://en.m.wikipedia.org/wiki/Hatfield–McCoy_feud")))
    (should (equal (extract "Go to http://twitter.com/Русские_слова")
                   '("http://twitter.com/Русские_слова")))
    (should (equal (extract "test ELPAÍS.com http://sub_domain-dash.twitter.com http://✪df.ws/ejp")
                   '("ELPAÍS.com" "http://sub_domain-dash.twitter.com" "http://✪df.ws/ejp")))
    (should (equal (extract "http://example.com/path\nexample.com/path\nit.so")
                   '("http://example.com/path" "example.com/path" "it.so")))
    (should (equal (extract "http://t.co/pbY2NfTZ's http://t.co/FNkPfmii- http://t.co/8t7G3ddS#a https://t.co/UqIyJAJTfo?amp=1 https://t.co/asdfdf?a=b#123 http://t.co/abcdefghijklmnopqrstuvwxyz012345678901234")
                   '("http://t.co/pbY2NfTZ" "http://t.co/FNkPfmii"
                     "http://t.co/8t7G3ddS" "https://t.co/UqIyJAJTfo?amp=1"
                     "https://t.co/asdfdf?a=b#123")))
    (should-not (extract "http://xn--はじめよう.com/index.html http://twitter-.com http://trailingunderscore.twitter_.com http://127.0.0.1:8080/index.html")))
  ;; Compose routing across 280 for IDN/CJK, Wikipedia en-dash, t.co params,
  ;; non-TLD filenames (init.el), bare query strings, IPv4, fullwidth stops,
  ;; and Punycode > 63-byte host labels.
  (let* ((jp-prefix (apply #'concat (make-list 12 "あいうえおかきくけこ")))
         (jp-host-5 (apply #'concat (make-list 5 "あいうえおかきくけこ")))
         (short-draft (concat (make-string 255 ?a) " example.xn--fiqs8s"))
         (limit-draft (concat (make-string 256 ?a) " example.xn--fiqs8s"))
         (tco-param-draft (concat (make-string 256 ?a) " https://t.co/UqIyJAJTfo?amp=1"))
         (filename-draft (concat (make-string 269 ?a) " init.el"))
         (wiki-short-draft (concat (make-string 255 ?a) " https://en.m.wikipedia.org/wiki/Hatfield–McCoy_feud"))
         (puny-valid-draft (concat jp-prefix " http://" jp-host-5 "あい.com"))
         (puny-over-draft (concat jp-prefix " http://" jp-host-5 "あいう.com"))
         (bare-query-draft (concat (make-string 256 ?a) " www.example.com?foo=bar"))
         (ipv4-draft (concat (make-string 256 ?a) " http://127.0.0.1:8080/index.html"))
         (fullwidth-stop-draft (concat (make-string 252 ?a) " https://例子.com。版本2.0"))
         (idn-long-draft (concat (make-string 259 ?a) " example.中国"))
         (idn-cjk-long-draft (concat (make-string 254 ?a) " example.中国的文章"))
         (cjk-long-draft (concat (make-string 254 ?a) " example.com的文章"))
         operations)
    (should (= (chirp-backend-tweet-weighted-length short-draft) 279))
    (should (= (chirp-backend-tweet-weighted-length limit-draft) 280))
    (should (= (chirp-backend-tweet-weighted-length tco-param-draft) 280))
    (should (= (chirp-backend-tweet-weighted-length filename-draft) 277))
    (should (= (chirp-backend-tweet-weighted-length wiki-short-draft) 279))
    (should (= (chirp-backend-tweet-weighted-length puny-valid-draft) 264))
    (should (= (chirp-backend-tweet-weighted-length puny-over-draft) 358))
    (should (= (chirp-backend-tweet-weighted-length bare-query-draft) 288))
    (should (= (chirp-backend-tweet-weighted-length ipv4-draft) 289))
    (should (= (chirp-backend-tweet-weighted-length fullwidth-stop-draft) 285))
    (should (= (chirp-backend-tweet-weighted-length idn-long-draft) 283))
    (should (= (chirp-backend-tweet-weighted-length idn-cjk-long-draft) 284))
    (should (= (chirp-backend-tweet-weighted-length cjk-long-draft) 284))
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (op _vars _ok &rest _) (push (plist-get op :name) operations))))
      (dolist (text (list short-draft tco-param-draft filename-draft
                          wiki-short-draft puny-valid-draft
                          puny-over-draft bare-query-draft ipv4-draft
                          fullwidth-stop-draft idn-long-draft
                          idn-cjk-long-draft cjk-long-draft))
        (chirp-backend-compose :kind 'post :text text :callback #'ignore))
      (should (equal (nreverse operations)
                     '("CreateTweet" "CreateTweet" "CreateTweet"
                       "CreateTweet" "CreateTweet"
                       "CreateNoteTweet" "CreateNoteTweet" "CreateNoteTweet"
                       "CreateNoteTweet" "CreateNoteTweet"
                       "CreateNoteTweet" "CreateNoteTweet"))))))

(ert-deftest chirp-x-redacts-all-error-paths-and-formats-percent-safely ()
  "HTTP errors from url.el should redact inline tokens and survive literal %."
  (let (reported)
    (cl-letf (((symbol-function 'chirp-x-credentials)
               (lambda () '(:auth-token "secret-tok" :ct0 "secret-ct0" :bearer-token "pub")))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq reported (apply #'format fmt args))))
              ((symbol-function 'url-retrieve)
               (lambda (_url cb &rest _)
                 (with-current-buffer (generate-new-buffer " *chirp err*")
                   (funcall cb '(:error (error "Failed %20 auth_token=secret-tok; ct0=secret-ct0 Bearer tok123")))))))
      (chirp-x--request "https://x.com/i/api/graphql/id/HomeTimeline" 'get #'ert-fail))
    (should (string-match-p "%20" reported))
    (should-not (string-match-p "secret-tok\\|secret-ct0\\|tok123" reported)))
  (should (equal (chirp-redact-http-error
                  "X request failed: Multibyte text in HTTP request: Cookie: auth_token=abc")
                 "X request encoding error")))

(ert-deftest chirp-x-transaction-clear-cache-and-coalesced-waiters ()
  "Coalesced transaction waiters should survive one failing listener and clear-cache."
  (let* ((html (chirp-backend-test--transaction-html))
         (script "parseInt(k[1], 16); parseInt(k[2], 16); parseInt(k[3], 16); parseInt(k[4], 16);")
         (creds '(:auth-token "tok" :ct0 "csrf" :bearer-token "pub"))
         second-got
         pending-cb)
    (cl-letf (((symbol-function 'display-warning) #'ignore)
              ((symbol-function 'url-retrieve)
               (lambda (url cb &rest _)
                 (let ((buf (generate-new-buffer " *chirp tx-race*")))
                   (with-current-buffer buf
                     (setq-local url-http-response-status 200)
                     (insert "\n")
                     (setq-local url-http-end-of-headers (copy-marker (1- (point))))
                     (insert (if (string-prefix-p "https://x.com/" url) html script)))
                   (if (string-prefix-p "https://x.com/" url)
                       (with-current-buffer buf (funcall cb nil))
                     (setq pending-cb (lambda () (with-current-buffer buf (funcall cb nil)))))))))
      (chirp-x-transaction-prepare creds "UA" (lambda (_m) (error "boom")) #'ert-fail)
      (chirp-x-transaction-prepare creds "UA" (lambda (m) (setq second-got m)) #'ert-fail)
      ;; Clear cache mid-flight: in-flight settle must not repopulate cache.
      (chirp-x-transaction-clear-cache)
      (funcall pending-cb)
      (should second-got)
      (should-not chirp-x-transaction--cache))))

(ert-deftest chirp-x-feature-overrides-preserve-json-false ()
  "Feature overrides should merge `t' and `:json-false' into GraphQL features."
  (let ((chirp-x-feature-overrides '(("existing" . :json-false) ("added" . t))))
    (should (equal (chirp-x--operation-features
                    '(:features (("existing" . t) ("kept" . t) ("omitted" . nil))))
                   '(("kept" . t) ("existing" . :json-false) ("added" . t))))))

(ert-deftest chirp-x-upload-media-polls-processing-info ()
  "Media upload should poll async processing_info and settle cleanly."
  (let* ((file (make-temp-file "chirp-gif-" nil ".gif"))
         (statuses '("pending" "succeeded"))
         (material (list :key (make-string 48 ?a) :animation "1234abcd"))
         done)
    (unwind-protect
        (progn
          (write-region "GIF89a" nil file nil 'silent)
          (cl-letf (((symbol-function 'chirp-x-credentials)
                     (lambda () '(:auth-token "a" :ct0 "c" :bearer-token "b")))
                    ((symbol-function 'chirp-x-transaction-prepare)
                     (lambda (_c _u cb _e) (funcall cb material)))
                    ((symbol-function 'run-at-time)
                     (lambda (_delay _rep fn &rest args) (apply fn args)))
                    ((symbol-function 'chirp-x--request)
                     (lambda (url method cb &rest opts)
                       (let ((data (or (plist-get opts :data) "")))
                         (cond
                          ((eq method 'get)
                           (should (string-match-p "command=STATUS" url))
                           (funcall cb `((processing_info . ((state . ,(pop statuses))
                                                             (check_after_secs . 1))))))
                          ((string-prefix-p "command=INIT" data)
                           (should (string-match-p "media_category=tweet_gif" data))
                           (funcall cb '((media_id_string . "99"))))
                          ((string-prefix-p "command=FINALIZE" data)
                           (funcall cb '((processing_info . ((state . "in_progress")
                                                             (check_after_secs . 1))))))
                          (t (funcall cb nil)))))))
            (chirp-x-upload-media file (lambda (id) (setq done id)) :errback #'ert-fail)
            (should (equal done "99"))))
      (delete-file file))))

(ert-deftest chirp-x-cookies-keychain-and-derived-key-caching ()
  "Chromium decryption should derive PBKDF2-SHA1 once per profile and support Linux keychains."
  (let ((system-type 'gnu/linux)
        calls)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name) (and (equal name "kwallet-query") "/usr/bin/kwallet-query")))
              ((symbol-function 'chirp-x-cookies--process-output)
               (lambda (prog &rest args) (push (cons prog args) calls) "kw-secret")))
      (should (equal (chirp-x-cookies--chromium-secret
                      '(:label "Chrome" :secret-app "chrome"
                        :kwallet-folder "Chrome Keys" :kwallet-entry "Chrome Safe Storage")
                      "v11")
                     '("kw-secret" . 1)))
      (should (equal (chirp-x-cookies--chromium-secret '(:label "Chrome") "v10")
                     '("peanuts" . 1)))))
  (let ((system-type 'darwin))
    (cl-letf (((symbol-function 'chirp-x-cookies--process-output)
               (lambda (prog &rest args)
                 (and (equal prog "/usr/bin/security")
                      (member "Dia Storage" args)
                      "mac-secret"))))
      (should (equal (chirp-x-cookies--chromium-secret
                      '(:label "Dia" :keychain-services ("Dia Safe Storage" "Dia Storage"))
                      "v10")
                     '("mac-secret" . 1003)))))
  (skip-unless (and (fboundp 'gnutls-ciphers) (assq 'AES-128-CBC (gnutls-ciphers))))
  (let ((pbkdf2-calls 0)
        (orig-pbkdf2 (symbol-function 'chirp-x-cookies--pbkdf2-sha1))
        (secret-cache (list nil))
        (blob (concat "v10" (decode-hex-string "c9c67cb09644de24b5e44e493895db8b"))))
    (cl-letf (((symbol-function 'chirp-x-cookies--chromium-secret)
               (lambda (&rest _) '("peanuts" . 1)))
              ((symbol-function 'chirp-x-cookies--pbkdf2-sha1)
               (lambda (&rest args) (cl-incf pbkdf2-calls) (apply orig-pbkdf2 args))))
      (should (equal (chirp-x-cookies--resolve-chromium-row
                      (list ".x.com" "auth_token" "" blob 0) '(:label "Chrome") secret-cache)
                     "tok-legacy-123"))
      (should (equal (chirp-x-cookies--resolve-chromium-row
                      (list ".x.com" "ct0" "" blob 0) '(:label "Chrome") secret-cache)
                     "tok-legacy-123"))
      (should (= pbkdf2-calls 1)))))

(ert-deftest chirp-backend-invalidation-prevents-stale-inflight-caching ()
  "Invalidating a key mid-flight should notify waiters without caching stale data."
  (let ((chirp-backend-read-cache-ttl 60)
        deliver received (fetches 0))
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda (&optional _) "s1")))
      (chirp-backend--cached-read
       '(:article "42")
       (lambda (ok _err) (cl-incf fetches) (setq deliver ok))
       (lambda (val _env) (push val received)))
      (chirp-backend-invalidate-article "42")
      (funcall deliver "stale" nil)
      (should (equal received '("stale")))
      (chirp-backend--cached-read
       '(:article "42")
       (lambda (ok _err) (cl-incf fetches) (funcall ok "fresh" nil))
       (lambda (val _env) (push val received)))
      (should (= fetches 2))
      (should (equal received '("fresh" "stale"))))))

(ert-deftest chirp-backend-invalidation-detaches-inflight-read-for-manual-refresh ()
  "Refreshing after invalidation must start a fresh fetch instead of coalescing."
  (let ((chirp-backend-read-cache-ttl 60)
        deliver-old deliver-new first-result second-result third-result (fetches 0))
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda (&optional _) "s1")))
      (chirp-backend--cached-read
       '(:thread "123" 20 nil)
       (lambda (ok _err) (cl-incf fetches) (setq deliver-old ok))
       (lambda (val _env) (setq first-result val)))
      (chirp-backend-invalidate-thread "123")
      (chirp-backend--cached-read
       '(:thread "123" 20 nil)
       (lambda (ok _err) (cl-incf fetches) (setq deliver-new ok))
       (lambda (val _env) (setq second-result val)))
      (should (= fetches 2))
      ;; Old in-flight read returns first: must not serve refresh caller or cache.
      (funcall deliver-old "stale" nil)
      (should (equal first-result "stale"))
      (should-not second-result)
      (should-not (gethash '(:thread "123" 20 nil) chirp-backend--read-cache))
      ;; New refresh read returns and populates cache for subsequent readers.
      (funcall deliver-new "fresh" nil)
      (should (equal second-result "fresh"))
      (chirp-backend--cached-read
       '(:thread "123" 20 nil)
       (lambda (_ok _err) (cl-incf fetches))
       (lambda (val _env) (setq third-result val)))
      (should (= fetches 2))
      (should (equal third-result "fresh"))
      ;; Session change discards in-flight callbacks completely.
      (let (stale-session-result deliver-session)
        (chirp-backend-invalidate-thread "123")
        (chirp-backend--cached-read
         '(:thread "123" 20 nil)
         (lambda (ok _err) (setq deliver-session ok))
         (lambda (val _env) (setq stale-session-result val)))
        (chirp-backend-clear-cache t)
        (funcall deliver-session "wrong-account" nil)
        (should-not stale-session-result)))))

(ert-deftest chirp-backend-invalidation-preserves-cache-for-unrelated-inflight-read ()
  "Refreshing thread A must not stop an unrelated in-flight thread B from caching."
  (let ((chirp-backend-read-cache-ttl 60)
        deliver-b first-b second-b (fetches-b 0))
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda (&optional _) "s1")))
      (chirp-backend--cached-read
       '(:thread "B" 20 nil)
       (lambda (ok _err) (cl-incf fetches-b) (setq deliver-b ok))
       (lambda (val _env) (setq first-b val)))
      (chirp-backend-invalidate-thread "A")
      (funcall deliver-b "thread-b" nil)
      (should (equal first-b "thread-b"))
      (chirp-backend--cached-read
       '(:thread "B" 20 nil)
       (lambda (_ok _err) (cl-incf fetches-b))
       (lambda (val _env) (setq second-b val)))
      (should (= fetches-b 1))
      (should (equal second-b "thread-b")))))

(ert-deftest chirp-test-helpers-isolate-only-chirp-and-test-timers ()
  "Test isolation must clean Chirp normal/idle timers without touching other timers."
  (let (unrelated-trigger unrelated-normal unrelated-idle chirp-normal chirp-idle)
    (unwind-protect
        (progn
          (setq unrelated-trigger
                (run-at-time
                 0 nil
                 (lambda ()
                   (setq unrelated-normal (run-at-time 60 nil #'ignore))
                   (setq unrelated-idle (run-with-idle-timer 60 nil #'ignore)))))
          (let ((inner
                 (make-ert-test
                  :name 'chirp-test-helpers--inner-timer-probe
                  :body
                  (lambda ()
                    (setq chirp-normal (run-at-time 60 nil #'ignore))
                    (setq chirp-idle (run-with-idle-timer 60 nil #'ignore))
                    (let ((deadline (+ (float-time) 2)))
                      (while (and (not unrelated-idle) (< (float-time) deadline))
                        (accept-process-output nil 0.01)))))))
            (ert-run-test inner))
          (should (timerp unrelated-normal))
          (should (timerp unrelated-idle))
          (should (memq unrelated-normal timer-list))
          (should (memq unrelated-idle timer-idle-list))
          (should-not (memq chirp-normal timer-list))
          (should-not (memq chirp-idle timer-idle-list)))
      (dolist (tm (list unrelated-trigger unrelated-normal unrelated-idle
                        chirp-normal chirp-idle))
        (when (timerp tm)
          (ignore-errors (cancel-timer tm)))))))

(ert-deftest chirp-x-credential-and-session-key-caching ()
  "Auth file, auth-source, and SHA-256 session key lookups should be memoized."
  (chirp-test-with-temp-dir dir "chirp-cred-cache-"
    (let* ((chirp-x-auth-file (expand-file-name "auth.json" dir))
           (reads 0)
           (hashes 0)
           (orig-hash (symbol-function 'secure-hash)))
      (chirp-x-save-credentials "tok-1" "ct0-1")
      (cl-letf (((symbol-function 'insert-file-contents-literally)
                 (let ((orig (symbol-function 'insert-file-contents-literally)))
                   (lambda (&rest args) (cl-incf reads) (apply orig args))))
                ((symbol-function 'secure-hash)
                 (lambda (&rest args) (cl-incf hashes) (apply orig-hash args))))
        (let ((k1 (chirp-x-session-key))
              (k2 (chirp-x-session-key)))
          (should (equal k1 k2))
          (should (= reads 1))
          (should (= hashes 1)))
        (chirp-x-save-credentials "tok-2" "ct0-2")
        (should-not (equal (chirp-x-session-key) nil))
        (should (= reads 2))
        (should (= hashes 2))))))

(ert-deftest chirp-x-overrides-respect-nil-features-and-merge-field-toggles ()
  "Feature overrides must not inject into nil-feature mutations; field toggles merge."
  (let ((chirp-x-feature-overrides '(("added_flag" . t) ("drop_me" . nil)))
        (chirp-x-field-toggle-overrides '(("withArticleRichContentState" . :json-false)
                                          ("remove_toggle" . nil))))
    (should-not (chirp-x--operation-features '(:name "FavoriteTweet" :features nil)))
    (should (equal (chirp-x--operation-features
                    '(:name "HomeTimeline"
                      :features (("keep" . t) ("drop_me" . t))))
                   '(("keep" . t) ("added_flag" . t))))
    (should-not (chirp-x--operation-field-toggles '(:name "HomeTimeline" :field-toggles nil)))
    (should (equal (chirp-x--operation-field-toggles
                    '(:name "TweetDetail"
                      :field-toggles (("withArticleRichContentState" . t)
                                      ("remove_toggle" . t))))
                   '(("withArticleRichContentState" . :json-false))))))

(ert-deftest chirp-x-security-guards-and-timeouts ()
  "REST URL, header, body-limit, and GET vs POST timeout guards must hold."
  (dolist (bad '("/abs" "../escape" "a/../b" "path?q=1" "path#frag" "a\\b" "a\r\nb"))
    (should-error (chirp-x--rest-url 'web bad nil)))
  (should (equal (chirp-x--rest-url 'web "1.1/statuses/home.json" '(("count" . "5")))
                 "https://x.com/i/api/1.1/statuses/home.json?count=5"))
  (should-error (chirp-x--ascii-header "X-Test" "bad\r\nheader"))
  (should-error (chirp-x--ascii-header "X-Test" "non-ascii-中文"))
  (let ((buf (chirp-test-make-http-buffer 200 (make-string 64 ?a))))
    (with-current-buffer buf
      (should-error (chirp-x--response-body-start 10))
      (should (integerp (chirp-x--response-body-start 64)))))
  ;; GET vs POST timeouts report different outcome certainty.
  (let ((creds '(:auth-token "a" :ct0 "c" :bearer-token "b"))
        get-err post-err)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (_url _cb &rest _) (generate-new-buffer " *chirp-hang*")))
              ((symbol-function 'run-at-time)
               (lambda (_secs _rep fn &rest args) (apply fn args) nil)))
      (chirp-x--request "https://x.com/i/api/graphql/qid/Op" 'get #'ignore
                        :credentials creds :errback (lambda (m) (setq get-err m)))
      (chirp-x--request "https://x.com/i/api/graphql/qid/Op" 'post #'ignore
                        :credentials creds :errback (lambda (m) (setq post-err m))))
    (should (equal get-err "X request timed out"))
    (should (string-match-p "unknown" post-err))))

(ert-deftest chirp-x-transaction-timeout-non200-and-cdn-allowlist ()
  "Transaction bootstrap must reject non-200, timeouts, and untrusted script origins."
  (let ((buf (chirp-test-make-http-buffer 403 "Forbidden")))
    (with-current-buffer buf
      (should-error (chirp-x-transaction--extract-body "bootstrap" nil))))
  (should-error (chirp-x-transaction--script-url
                 '("https://evil.example.com/ondemand.s.abcd1234a.js")))
  (let (timed-out)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (_url _cb &rest _) (generate-new-buffer " *chirp-tx-hang*")))
              ((symbol-function 'run-at-time)
               (lambda (_secs _rep fn &rest args) (apply fn args) nil)))
      (chirp-x-transaction--fetch
       "bootstrap" "https://x.com/home" nil "UA" "text/html"
       #'ignore (lambda (msg) (setq timed-out msg))))
    (should (string-match-p "timed out" timed-out))))

(ert-deftest chirp-end-to-end-timeline-render-and-incremental-like ()
  "Raw GraphQL JSON should flow through backend, timeline, render, and incremental like."
  (save-window-excursion
    (let* ((creds '(:auth-token "e2e-tok" :ct0 "e2e-ct0" :bearer-token "b"))
           (payload
            (chirp-backend-test--home-timeline-payload
             (list
              (chirp-backend-test--timeline-entry
               '((rest_id . "101")
                 (core . ((user_results . ((result . ((core . ((name . "Alice")
                                                               (screen_name . "alice")))))))))
                 (legacy . ((full_text . "First post") (favorite_count . 2)))))
              (chirp-backend-test--timeline-entry
               '((rest_id . "102")
                 (core . ((user_results . ((result . ((core . ((name . "Bob")
                                                               (screen_name . "bob")))))))))
                 (legacy . ((full_text . "Second post") (favorite_count . 5))))))))
           (json (json-encode payload))
           (view (generate-new-buffer " *chirp-e2e*"))
           (full-redraws 0))
      (cl-letf (((symbol-function 'chirp-x-credentials) (lambda () creds))
                ((symbol-function 'chirp-x-transaction-prepare)
                 (lambda (_c _u ok _fail) (funcall ok '(:key "k"))))
                ((symbol-function 'chirp-x-transaction-id)
                 (lambda (&rest _) "tx-id"))
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                ((symbol-function 'chirp-media-prefetch-tweets) #'ignore)
                ((symbol-function 'url-retrieve)
                 (lambda (url cb &optional cbargs &rest _)
                   (let* ((is-like (string-match-p "FavoriteTweet" url))
                          (resp (chirp-test-make-http-buffer
                                 200 (if is-like "{\"data\":{\"favorite_tweet\":\"Done\"}}" json))))
                     (with-current-buffer resp
                       (apply cb nil cbargs))
                     resp))))
        (chirp-timeline--open 'home :buffer view)
        (with-current-buffer view
          (should (chirp-entry-position-by-id "101"))
          (should (chirp-entry-position-by-id "102"))
          (let ((orig-rerender chirp--rerender-function))
            (setq-local chirp--rerender-function
                        (lambda () (cl-incf full-redraws) (funcall orig-rerender))))
          (should (chirp-goto-entry-id "101"))
          (cl-letf (((symbol-function 'chirp-request-rerender)
                     (lambda (buf _delay &optional change)
                       (with-current-buffer buf
                         (setq-local chirp--pending-redraw (if change (list change) t))
                         (chirp--run-pending-redraw buf)))))
            (chirp-toggle-like-at-point))
          ;; Incremental redraw updated tweet 101 in place without full buffer rerender.
          (should (= full-redraws 0))
          (should (chirp-goto-entry-id "101"))
          (should (plist-get (chirp-entry-at-point) :liked-p))
          (should (= (plist-get (chirp-entry-at-point) :like-count) 3))
          (should (chirp-goto-entry-id "102"))
          (should (= (plist-get (chirp-entry-at-point) :like-count) 5)))))))

;;; chirp-backend-test.el ends here
