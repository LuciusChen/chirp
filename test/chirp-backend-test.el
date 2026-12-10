;;; chirp-backend-test.el --- Tests for Chirp backend caching -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Exercise backend caching, direct request shaping, and response adaptation.

;;; Code:

(require 'ert)
(require 'hex-util)
(require 'cl-lib)
(require 'url-util)
(require 'chirp-test-helpers
         (expand-file-name "chirp-test-helpers"
                           (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name))))
(require 'chirp-backend)
(require 'chirp-x-cookies)
(require 'chirp)

(defun chirp-backend-test--tweet (id text &rest extra)
  "Return a minimal raw GraphQL tweet alist with ID, TEXT, and EXTRA fields."
  `(("rest_id" . ,id) ("legacy" . (("full_text" . ,text))) ,@extra))

(defun chirp-backend-test--timeline-entry (tweet &optional promoted-p)
  "Return one HomeTimeline entry carrying raw TWEET."
  (let ((item `(("tweet_results" . (("result" . ,tweet))))))
    (when promoted-p (push '("promotedMetadata" . t) item))
    `(("entryId" . "tweet-1") ("content" . (("itemContent" . ,item))))))

(defun chirp-backend-test--module-entry (tweet)
  "Return one nested timeline module entry carrying TWEET."
  `(("entryId" . "conversation-thread-1")
    ("content" . (("items" . ((("item" . (("itemContent" . (("tweet_results" . (("result" . ,tweet))))))))))))))

(defun chirp-backend-test--module-item (tweet)
  "Return one instruction-level module item carrying TWEET."
  `(("entryId" . "module-item-1")
    ("item" . (("itemContent" . (("tweet_results" . (("result" . ,tweet)))))))))

(defun chirp-backend-test--bottom-cursor (cursor)
  "Return an X timeline bottom cursor carrying CURSOR."
  `(("entryId" . "cursor-bottom") ("content" . (("cursorType" . "Bottom") ("value" . ,cursor)))))

(defun chirp-backend-test--payload-at-path (path value)
  "Return a JSON-style payload containing VALUE at PATH."
  (dolist (key (reverse (copy-sequence path)) value)
    (setq value (list (cons key value)))))

(defun chirp-backend-test--timeline-payload (path entries)
  "Return a minimal timeline payload at PATH containing ENTRIES."
  (chirp-backend-test--payload-at-path
   path `(("instructions" . ((("type" . "TimelineAddEntries") ("entries" . ,entries)))))))

(defun chirp-backend-test--home-timeline-payload (entries)
  "Return a minimal HomeTimeline GraphQL payload containing ENTRIES."
  (chirp-backend-test--timeline-payload '("data" "home" "home_timeline_urt") entries))

(defun chirp-backend-test--user-payload (&optional handle user-id)
  "Return a minimal profile payload for HANDLE and USER-ID."
  (chirp-backend-test--payload-at-path
   '("data" "user" "result")
   `(("rest_id" . ,(or user-id "42"))
     ("legacy" . (("screen_name" . ,(or handle "alice")) ("name" . "Alice"))))))

(defun chirp-backend-test--viewer-payload (&optional handle user-id)
  "Return a minimal Viewer payload for HANDLE and USER-ID."
  (chirp-backend-test--payload-at-path
   '("data" "viewer" "user_results" "result")
   `(("rest_id" . ,(or user-id "42"))
     ("core" . (("screen_name" . ,(or handle "alice")) ("name" . "Alice"))))))

(defun chirp-backend-test--user-timeline-payload (entries)
  "Return a minimal user timeline payload containing ENTRIES."
  (chirp-backend-test--timeline-payload '("data" "user" "result" "timeline" "timeline") entries))

(defun chirp-backend-test--thread-payload (entries)
  "Return a minimal TweetDetail payload containing ENTRIES."
  (chirp-backend-test--timeline-payload '("data" "threaded_conversation_with_injections_v2") entries))

(ert-deftest chirp-following-opens-the-gap-in-a-server-grouped-conversation ()
  (save-window-excursion
    (with-temp-buffer
      (let* ((quoted (append (chirp-backend-test--tweet "90" "Quoted post")
                             (chirp-backend-test--payload-at-path
                              '("core" "user_results" "result" "core")
                              '(("screen_name" . "jasper") ("name" . "Jasper")))))
             (views (cons "count" "10"))
             (root (chirp-backend-test--tweet "100" "Original post"
                    (list "views" views)
                    `("quoted_status_result" . (("result" . ,quoted)))))
             (missing (chirp-backend-test--tweet "101" "Intervening reply"))
             (author (car (chirp-backend-test--payload-at-path
                           '("core" "user_results" "result" "core")
                           '(("screen_name" . "goldengrape") ("name" . "Goldengrape")))))
             (reply (chirp-backend-test--tweet "102" "First visible reply" author
                                               '("views" . (("count" . "155")))))
             (last (chirp-backend-test--tweet "103" "Second visible reply" author))
             (sibling (chirp-backend-test--tweet "103b" "Sibling reply to root" author))
             (standalone (chirp-backend-test--tweet "104" "Next post" author))
             (posts (list root missing reply last))
             (module "home-conversation-103")
             (view (current-buffer)) requests opened)
        (push '("in_reply_to_status_id_str" . "100") (cdr (assoc "legacy" sibling)))
        (push '("in_reply_to_screen_name" . "goldengrape") (cdr (assoc "legacy" sibling)))
        (push '("in_reply_to_screen_name" . "mewking") (cdr (assoc "legacy" standalone)))
        (push (car (chirp-backend-test--payload-at-path
                    '("extended_entities" "media")
                    '((("type" . "photo") ("media_url_https" . "https://example.com/root.jpg")))))
              (cdr (assoc "legacy" root)))
        (cl-loop for (parent child) on posts
                 for handle in '("goldengrape" "mewking" "goldengrape")
                 do (push (cons "in_reply_to_status_id_str" (chirp-get parent "rest_id"))
                          (cdr (assoc "legacy" child)))
                 do (push (cons "in_reply_to_screen_name" handle) (cdr (assoc "legacy" child))))
        (let ((group `(("entryId" . ,module)
                       ("content" . (("displayType" . "VerticalConversation")
                                     ("items" . ,(mapcar #'chirp-backend-test--module-item
                                                        (list root reply last sibling))))))))
          (cl-letf (((symbol-function 'chirp-x-graphql-request)
                     (lambda (op vars ok &rest _)
                       (push (plist-get op :name) requests)
                       (funcall ok
                                (pcase (car requests)
                                  ("HomeLatestTimeline"
                                   (chirp-backend-test--home-timeline-payload
                                    (list (chirp-backend-test--timeline-entry root) group
                                          (chirp-backend-test--timeline-entry standalone))))
                                  ("HomeTimeline"
                                   (chirp-backend-test--home-timeline-payload
                                    (list group (chirp-backend-test--timeline-entry root))))
                                  ("TweetDetail"
                                   (push (chirp-get vars "focalTweetId") opened)
                                   (chirp-backend-test--thread-payload
                                    (mapcar #'chirp-backend-test--timeline-entry posts)))
                                  (_ (ert-fail (car requests))))))))
            (chirp-timeline--open 'following :buffer view :limit 2)
            (should (= (how-many "Original post" (point-min) (point-max)) 2))
            (goto-char (chirp-entry-position-by-id (cons module "100")))
            (should-not (get-text-property (point) 'line-prefix))
            (search-forward "Original post")
            (should (text-property-not-all (point) (chirp-entry-position-by-id "102") 'chirp-media-item nil))
            (search-forward "Quoted post")
            (re-search-forward "^›  \\(More replies\\)  ‹$")
            (let ((gap (line-beginning-position))
                  (link (match-beginning 1)))
              (should-not (get-text-property gap 'chirp-entry-item))
              (should (eq (get-text-property link 'face) 'chirp-link-face))
              (goto-char (chirp-entry-position-by-id "102"))
              (should (equal-including-properties (get-text-property gap 'line-prefix)
                                                  (get-text-property (point) 'wrap-prefix)))
              (should (looking-at-p "Goldengrape @goldengrape.*155\n↳ replying to @mewking\nFirst visible reply"))
              (search-forward "@mewking")
              (should (eq (get-text-property (match-beginning 0) 'face) 'chirp-handle-face))
              (call-interactively (key-binding (kbd "RET")))
              (should (equal (chirp-entry-id-at-point) "101"))
              (call-interactively (key-binding (kbd "q")))
              (should (eq (current-buffer) view))
              (goto-char (chirp-entry-position-by-id "103"))
              (should (looking-at-p "Goldengrape @goldengrape\n↳ replying to @goldengrape\nSecond visible reply"))
              (search-forward "↳ replying to @goldengrape")
              (should (eq (get-text-property (1- (point)) 'face) 'chirp-handle-face))
              (beginning-of-line)
              (funcall (key-binding [mouse-1])
                       (list 'mouse-1 (list (selected-window) (point) '(0 . 0) nil)))
              (should (equal (chirp-entry-id-at-point) "102"))
              ;; A sibling reply to the visible root does not add a false gap divider.
              (goto-char (chirp-entry-position-by-id "103b"))
              (should (looking-at-p "Goldengrape @goldengrape\n↳ replying to @goldengrape\nSibling reply to root"))
              (should (= (how-many "^›  More replies  ‹$" (point-min) (point-max)) 1))
              (should-not (search-forward "Next post" nil t))
              (should-not (string-search "Intervening reply" (buffer-string)))
              (dolist (key '([mouse-1] "RET"))
                (goto-char link)
                (if (vectorp key)
                    (funcall (key-binding key)
                             (list 'mouse-1 (list (selected-window) (point) '(0 . 0) nil)))
                  (call-interactively (key-binding (kbd key))))
                (should (equal (chirp-entry-id-at-point) "100"))
                (should (string-search "Intervening reply" (buffer-string)))
                (call-interactively (key-binding (kbd "q")))
                (should (eq (current-buffer) view))))
            (chirp-load-more)
            (dolist (body '("First visible reply" "Second visible reply" "Sibling reply to root"))
              (goto-char (point-min))
              (search-forward body)
              (should (equal (get-text-property (line-beginning-position) 'wrap-prefix) "  ")))
            ;; A standalone reply without a parent ID stays flush at col 0 with a mention-only link.
            (goto-char (chirp-entry-position-by-id "104"))
            (should-not (get-text-property (point) 'line-prefix))
            (should (looking-at-p "Goldengrape @goldengrape\nreplying to @mewking\nNext post"))
            ;; Refreshing For You while point is on a standalone duplicate stays on that card.
            (chirp-timeline--open 'home :buffer view :limit 10)
            (dotimes (_ 4) (call-interactively (key-binding (kbd "n"))))
            (should (equal (chirp-entry-id-at-point) "100"))
            (should-not (plist-get (chirp-entry-at-point) :feed-module))
            (setcdr views "200")
            (call-interactively (key-binding (kbd "g")))
            (should (equal (chirp-entry-id-at-point) "100"))
            (should-not (plist-get (chirp-entry-at-point) :feed-module))
            (should (> (point) (chirp-entry-position-by-id (cons module "100"))))
            (should (equal (plist-get (chirp-entry-at-point) :view-count) "200"))
            (should (equal opened '("100" "101")))
            (should (equal requests '("HomeTimeline" "HomeTimeline"
                                      "TweetDetail" "TweetDetail" "HomeLatestTimeline")))))))))

(ert-deftest chirp-backend-feed-graphql-pagination-following-and-errors ()
  "Home/Following feeds should pick operations, preserve pagination, and reject malformed data."
  (let (operation variables next-cursor tweets success failure)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (op vars cb &rest _)
                 (setq operation op variables vars)
                 (funcall cb (chirp-backend-test--home-timeline-payload
                              (list (chirp-backend-test--timeline-entry
                                     (chirp-backend-test--tweet
                                      "1" "hello"
                                      '("core" . (("user_results" .
                                                   (("result" .
                                                     (("core" . (("screen_name" . "alice") ("name" . "Alice")))
                                                      ("avatar" . (("image_url" . "https://pbs.twimg.com/avatar.jpg")))))))))))
                                    (chirp-backend-test--bottom-cursor "cursor-next")))))))
      (chirp-backend-feed
       (lambda (items env) (setq tweets items next-cursor (chirp-backend-envelope-next-cursor env)))
       nil nil 20 "cursor-prev")
      (should (equal (plist-get operation :name) "HomeTimeline"))
      (should (equal (chirp-get variables "count") 20))
      (should (equal (chirp-get variables "cursor") "cursor-prev"))
      (should (equal (mapcar #'chirp-tweet-key tweets) '("1")))
      (should (equal (plist-get (car tweets) :author-handle) "alice"))
      (should (equal (plist-get (car tweets) :author-avatar-url) "https://pbs.twimg.com/avatar.jpg"))
      (should (equal next-cursor "cursor-next"))
      (chirp-backend-feed #'ignore t)
      (should (equal (plist-get operation :name) "HomeLatestTimeline")))
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_ _ cb &rest _) (funcall cb '(("data" . nil))))))
      (chirp-backend-feed (lambda (&rest _) (setq success t)) nil (lambda (msg) (setq failure msg))))
    (should-not success)
    (should (equal failure "X did not return a home timeline"))))

(ert-deftest chirp-backend-search-uses-post-and-normalizes-modules ()
  "Search should use direct POST and retain tweets nested in modules."
  (let (operation variables)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (op vars cb &rest _)
                 (setq operation op variables vars)
                 (funcall cb (chirp-backend-test--timeline-payload
                              '("data" "search_by_raw_query" "search_timeline" "timeline")
                              (list (chirp-backend-test--module-entry
                                     (chirp-backend-test--tweet "2" "nested"))))))))
      (with-temp-buffer
        (chirp-timeline-open-search "emacs" (current-buffer))
        (should (chirp-entry-position-by-id "2"))
        (should (string-search "nested" (buffer-string)))))
    (should (equal (plist-get operation :name) "SearchTimeline"))
    (should (eq (plist-get operation :method) 'post))
    (should (equal (chirp-get variables "rawQuery") "emacs"))))

(ert-deftest chirp-backend-timeline-keeps-module-items-and-pinned-entry ()
  "Shared timeline adaptation should retain instruction-level special entries."
  (let* ((instructions
          (list (list '("type" . "TimelineAddToModule")
                      (cons "moduleItems" (list (chirp-backend-test--module-item
                                                 (chirp-backend-test--tweet "1" "module")))))
                (list '("type" . "TimelinePinEntry")
                      (cons "entry" (chirp-backend-test--timeline-entry
                                     (chirp-backend-test--tweet "2" "pinned ad" '("is_promoted" . t)))))))
         (payload (chirp-backend-test--payload-at-path
                   '("data" "home" "home_timeline_urt") (list (cons "instructions" instructions)))))
    (dolist (chirp-hide-promoted-posts '(nil t))
      (with-temp-buffer
        (cl-letf (((symbol-function 'chirp-x-graphql-request)
                   (lambda (_ _ ok &rest _) (funcall ok payload))))
          (chirp-timeline--open 'home :buffer (current-buffer))
          (should (chirp-entry-position-by-id "1"))
          (should (eq (null (chirp-entry-position-by-id "2")) chirp-hide-promoted-posts)))))))

(ert-deftest chirp-post-action-keys-write-the-displayed-post-on-x ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((chirp-rerender-idle-delay 0)
            (posts '((:kind tweet :id "123" :author-self-p t :like-count 10))) writes)
        (cl-letf (((symbol-function 'chirp-backend-feed)
                   (lambda (ok &rest _)
                     (funcall ok posts nil)))
                  ((symbol-function 'y-or-n-p) #'always)
                  ((symbol-function 'chirp-x-graphql-request)
                   (lambda (op vars ok &rest _)
                     (when (equal (plist-get op :name) "DeleteTweet") (setq posts nil))
                     (push (list (plist-get op :name)
                                 (or (chirp-get vars "source_tweet_id") (chirp-get vars "tweet_id"))) writes)
                     (funcall ok '((data . nil))))))
          (chirp-timeline--open 'home :buffer (current-buffer))
          (dolist (key '("l" "l" "R" "R" "B" "B" "x d"))
            (execute-kbd-macro (kbd key)))
          (should (equal (nreverse writes)
                         (mapcar (lambda (op) (list op "123"))
                                 '("FavoriteTweet" "UnfavoriteTweet" "CreateRetweet" "DeleteRetweet"
                                   "CreateBookmark" "DeleteBookmark" "DeleteTweet"))))
          (let ((deadline (+ (float-time) 2)))
            (while (and (chirp-entry-position-by-id "123") (< (float-time) deadline))
              (accept-process-output nil 0.01)))
          (should-not (chirp-entry-position-by-id "123")))))))

(ert-deftest chirp-follow-stops-if-account-changes-during-user-lookup ()
  (let ((session 'first) found failure)
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () session))
              ((symbol-function 'chirp-backend-user) (lambda (_ ok _) (setq found ok)))
              ((symbol-function 'chirp-x-api-request)
               (lambda (&rest _) (ert-fail "Follow was sent for the new account"))))
      (chirp-backend-request '("follow" "Alice") #'ignore (lambda (reason) (setq failure reason)))
      (setq session 'second)
      (funcall found '(:id "42") nil)
      (should (equal failure "X account changed")))))

(ert-deftest chirp-profile-continues-posts-with-the-cursor-from-x ()
  (with-temp-buffer
    (let ((chirp-profile-post-limit 15) cursors)
      (cl-letf (((symbol-function 'chirp-x-graphql-request)
                 (lambda (op vars ok &rest _)
                   (pcase (plist-get op :name)
                     ("Viewer" (funcall ok (chirp-backend-test--viewer-payload)))
                     ("UserByScreenName" (funcall ok (chirp-backend-test--user-payload)))
                     ("UserTweets"
                      (let ((cursor (chirp-get vars "cursor")))
                        (should (equal (chirp-get vars "userId") "42"))
                        (should (= (chirp-get vars "count") 15))
                        (push cursor cursors)
                        (funcall ok (chirp-backend-test--user-timeline-payload
                                     (list (chirp-backend-test--timeline-entry
                                            (chirp-backend-test--tweet (if cursor "2" "1") "Post"))
                                           (chirp-backend-test--bottom-cursor "older"))))))
                     (name (ert-fail name))))))
        (chirp-profile-open "alice" (current-buffer))
        (call-interactively (key-binding (kbd "N")))
        (should (< (chirp-entry-position-by-id "1") (chirp-entry-position-by-id "2")))
        (should (equal cursors '("older" nil)))
        (should-not chirp--timeline-next-cursor)))))

(ert-deftest chirp-backend-lists-merge-direct-collections-and-use-cache ()
  "The catalog should contain only owned and followed lists, deduplicated by ID."
  (let ((chirp-backend-read-cache-ttl 15) (now 1000) (request-count 0) first second)
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) now))
              ((symbol-function 'chirp-backend-whoami) (lambda (cb &optional _) (funcall cb '(:id "42") nil)))
              ((symbol-function 'chirp-x-api-request)
               (lambda (_ path cb &rest _)
                 (cl-incf request-count)
                 (funcall cb
                          (cond
                           ((string-match-p "ownerships" path)
                            '(("lists" . ((("id_str" . "1") ("name" . "Owned"))
                                          (("id_str" . "2") ("name" . "Shared"))))
                              ("next_cursor_str" . "0")))
                           ((string-match-p "subscriptions" path)
                            '(("lists" . ((("id_str" . "2") ("name" . "Shared"))
                                          (("id_str" . "3") ("name" . "Subscribed"))))
                              ("next_cursor_str" . "0")))
                           (t (ert-fail (format "Unexpected list endpoint: %s" path))))))))
      (chirp-backend-lists (lambda (lists _) (setq first lists)))
      (chirp-backend-lists (lambda (lists _) (setq second lists)))
      (should (= request-count 2))
      (should (equal first second))
      (should-not (eq first second))
      (should (equal (chirp-get (cl-find "2" first :key (lambda (item) (chirp-get item "id")) :test #'equal) "sources")
                     '("owned" "subscribed")))
      (should (equal (mapcar (lambda (item) (chirp-get item "id")) first) '("1" "2" "3")))
      (setq now 1016)
      (chirp-backend-lists #'ignore)
      (should (= request-count 4)))))

(ert-deftest chirp-profiles-share-account-lookups-and-show-likes-only-for-me ()
  (let ((chirp-backend-read-cache-ttl 60) requests reply)
    (cl-letf (((symbol-function 'chirp-x-credentials)
               (lambda () '(:auth-token "test" :ct0 "test")))
              ((symbol-function 'chirp-x-graphql-request)
               (lambda (op vars ok &rest _)
                 (let ((name (plist-get op :name)))
                   (push name requests)
                   (pcase name
                     ("Viewer" (funcall ok (chirp-backend-test--viewer-payload)))
                     ("UserByScreenName"
                      (if (equal (chirp-get vars "screen_name") "bob")
                          (setq reply ok)
                        (funcall ok (chirp-backend-test--user-payload))))
                     ("UserTweets" (funcall ok (chirp-backend-test--user-timeline-payload nil)))
                     (_ (ert-fail name)))))))
      (save-window-excursion
        (chirp-me)
        (should (text-property-any (point-min) (point-max) 'chirp-profile-view-mode 'likes))
        (with-temp-buffer
          (let ((first (current-buffer)))
            (chirp-profile-open "bob" first)
            (with-temp-buffer
              (let ((second (current-buffer)))
                (chirp-profile-open "@bob" second)
                (funcall reply (chirp-backend-test--user-payload "bob" "43"))
                (dolist (view (list first second))
                  (with-current-buffer view
                    (should (string-search "@bob" (buffer-string)))
                    (should-not (text-property-any (point-min) (point-max) 'chirp-profile-view-mode 'likes))))))))
        (should (= (cl-count "Viewer" requests :test #'equal) 1))
        (should (= (cl-count "UserByScreenName" requests :test #'equal) 2))))))

(ert-deftest chirp-likes-unlikes-the-listed-post-from-its-quote ()
  (dolist (view '(timeline profile))
    (save-window-excursion
      (with-temp-buffer
        (let* ((chirp-tweet-state-overrides (make-hash-table :test #'equal))
               (chirp-pending-tweet-states (make-hash-table :test #'equal))
               (chirp-backend-read-cache-ttl 0)
               (tweet '((rest_id . "123") (legacy . ((full_text . "My liked post")))
                        (quoted_status_result . ((result . ((rest_id . "456") (legacy . ((full_text . "Quoted body")))))))))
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
                         ("Likes" (should (equal (chirp-get vars "userId") "42")) (funcall ok payload))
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
  (let ((chirp-backend-read-cache-ttl 60) requests)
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
  (let ((chirp-backend-read-cache-ttl 60) requests users next)
    (cl-letf (((symbol-function 'chirp-backend-user) (lambda (_ ok _) (funcall ok '(:id "42") nil)))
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

(ert-deftest chirp-backend-list-normalizes-list-urls ()
  "List requests should pass a URL's numeric id to direct X GraphQL."
  (let (operation variables)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (op vars cb &rest _)
                 (setq operation op variables vars)
                 (funcall cb (chirp-backend-test--timeline-payload '("data" "list" "tweets_timeline" "timeline") nil)))))
      (with-temp-buffer
        (chirp-timeline-open-list "https://x.com/i/lists/1956792682412345678" (current-buffer))))
    (should (equal (plist-get operation :name) "ListLatestTweetsTimeline"))
    (should (equal (chirp-get variables "listId") "1956792682412345678"))))

(ert-deftest chirp-backend-thread-limit-and-retweet-wrapper-matching ()
  "Thread requests should pass explicit limits and match retweet wrapper IDs."
  (let ((chirp-thread-max-results 20) (chirp-backend-read-cache-ttl 0)
        operation variables result failure)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (op vars cb &rest _)
                 (setq operation op variables vars)
                 (funcall cb (chirp-backend-test--thread-payload
                              (list (chirp-backend-test--timeline-entry
                                     (chirp-backend-test--tweet "123" "hello"))))))))
      (chirp-backend-thread "123" #'ignore))
    (should (equal (plist-get operation :name) "TweetDetail"))
    (should (equal (chirp-get variables "focalTweetId") "123"))
    (should (equal (chirp-get variables "count") 20))
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_ _ cb &rest _)
                 (let ((wrapper `(("rest_id" . "100")
                                  ("legacy" . (("full_text" . "RT @user: original")
                                               ("retweeted_status_result" .
                                                (("result" . ,(chirp-backend-test--tweet "200" "original")))))))))
                   (funcall cb (chirp-backend-test--thread-payload
                                (list (chirp-backend-test--timeline-entry wrapper))))))))
      (chirp-backend-thread "100" (lambda (tweets _) (setq result tweets))
                            (lambda (msg) (setq failure msg))))
    (should-not failure)
    (should (equal (plist-get (car result) :id) "200"))))

(ert-deftest chirp-backend-article-uses-direct-rich-content-operation ()
  "Article enrichment should request and normalize direct X article data."
  (let ((chirp-backend-read-cache-ttl 0) operation variables result failure)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (op vars cb &rest _)
                 (setq operation op variables vars)
                 (funcall cb (chirp-backend-test--payload-at-path
                              '("data" "tweetResult" "result")
                              (chirp-backend-test--tweet
                               "123" "Article preview"
                               '("article" . (("article_results" .
                                               (("result" . (("title" . "Longform")
                                                             ("plain_text" . "Full article body.")))))))))))))
      (chirp-backend-article "123" (lambda (tw _) (setq result tw)) (lambda (msg) (setq failure msg))))
    (should-not failure)
    (should (equal (plist-get operation :name) "TweetResultByRestId"))
    (should (equal (chirp-get variables "tweetId") "123"))
    (should (equal (plist-get result :article-title) "Longform"))
    (should (equal (plist-get result :article-text) "Full article body."))))

(ert-deftest chirp-backend-compose-routing-and-error-handling ()
  "Compose should route short vs long posts, surface single-attempt errors, and require a tweet ID."
  (let (operation variables result envelope failure (request-count 0) success)
    ;; Short post -> CreateTweet.
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (op vars cb &rest _)
                 (setq operation op variables vars)
                 (funcall cb (chirp-backend-test--payload-at-path
                              '("data" "create_tweet" "tweet_results" "result") '(("rest_id" . "123")))))))
      (chirp-backend-compose :kind 'post :text "hello" :attachments nil
                             :callback (lambda (created env) (setq result created envelope env))
                             :errback (lambda (msg) (setq failure msg))))
    (should-not failure)
    (should (equal (plist-get operation :name) "CreateTweet"))
    (should (equal (plist-get result :id) "123"))
    (should envelope)
    (should (equal (chirp-get variables "tweet_text") "hello"))
    (should (vectorp (chirp-get-in variables '("media" "media_entities"))))
    (should (vectorp (chirp-get variables "semantic_annotation_ids")))
    ;; Wide text (> 280 weighted units) -> CreateNoteTweet.
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (op vars cb &rest _)
                 (setq operation op variables vars)
                 (funcall cb (chirp-backend-test--payload-at-path
                              '("data" "notetweet_create" "tweet_results" "result") '(("rest_id" . "789")))))))
      (chirp-backend-compose :kind 'post :text (make-string 141 ?你) :attachments nil
                             :callback (lambda (created _) (setq result created))))
    (should (equal (plist-get operation :name) "CreateNoteTweet"))
    (should (assoc-string "disallowed_reply_options" variables t))
    (should (equal (plist-get result :id) "789"))
    (should (assoc-string "longform_notetweets_creation_enabled" (plist-get operation :features) t))
    ;; Ambiguous create failure is surfaced after exactly one attempt.
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_ _ _ &rest opts) (cl-incf request-count) (funcall (plist-get opts :errback) "Connection reset"))))
      (chirp-backend-compose :kind 'post :text "hello" :attachments nil :callback #'ignore
                             :errback (lambda (msg) (setq failure msg))))
    (should (= request-count 1))
    (should (equal failure "Connection reset"))
    ;; Empty create result fails cleanly.
    (setq failure nil)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_ _ cb &rest _) (funcall cb '(("data" . (("create_tweet" . nil))))))))
      (chirp-backend-compose :kind 'post :text "hello" :attachments nil
                             :callback (lambda (&rest _) (setq success t))
                             :errback (lambda (msg) (setq failure msg))))
    (should-not success)
    (should (string-match-p "did not return a created tweet ID" failure))))

(ert-deftest chirp-backend-quotes-a-target-without-a-handle ()
  (let (url)
    (cl-letf (((symbol-function 'chirp-x-graphql-request)
               (lambda (_ vars &rest _) (setq url (chirp-get vars "attachment_url")))))
      (chirp-backend-compose :kind 'quote :text "hello" :target-id "99" :callback #'ignore))
    (should (equal url "https://x.com/i/status/99"))))

(ert-deftest chirp-home-paginates-after-the-feed-reorders ()
  "Keep the unread tail before continuing with the refreshed feed's cursor."
  (save-window-excursion
    (let ((chirp-default-max-results 2)
          (chirp-timeline-load-more-step 2)
          calls)
      (cl-letf (((symbol-function 'chirp-render-prepare-tweets) #'ignore)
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
        (should (equal (mapcar #'chirp-tweet-key (chirp-timeline--buffer-tweets (current-buffer)))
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
  (let ((url-automatic-caching t)
        (material (list :key (make-string 48 ?a) :animation "1234abcd"))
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
                 (should-not url-automatic-caching)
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

(defun chirp-backend-test--request-result (method status body &optional headers)
  "Exercise HTTP METHOD against a fixture with STATUS, BODY and HEADERS."
  (let (result)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (_url callback &optional args &rest _)
                 (let ((response (chirp-test-make-http-buffer status body headers)))
                   (with-current-buffer response (apply callback nil args))
                   response))))
      (chirp-x--request "https://x.com/i/api/1.1/account/settings.json" method
                        (lambda (data) (setq result (list :success data)))
                        :credentials '(:auth-token "test" :ct0 "test" :bearer-token "test")
                        :errback (lambda (reason) (setq result (list :error reason)))))
    result))

(ert-deftest chirp-x-reports-only-the-limit-headers-of-the-failed-request ()
  (should (equal (chirp-backend-test--request-result
                  'post 200 "{\"errors\":[{\"message\":\"Write refused\",\"code\":344}]}"
                  '("Set-Cookie: private" "X-Rate-Limit-Remaining: 17" "Retry-After: 60"))
                 '(:error "X request failed [x-rate-limit-remaining=17, retry-after=60]: Write refused (344)"))))

(ert-deftest chirp-me-opens-the-new-account-after-signing-out ()
  (save-window-excursion
    (let ((process-environment (copy-sequence process-environment)) viewers)
      (setenv "TWITTER_CT0" "test")
      (cl-letf (((symbol-function 'chirp-x-graphql-request)
                 (lambda (op vars ok &rest _)
                   (pcase (plist-get op :name)
                     ("Viewer" (push ok viewers))
                     ("UserByScreenName"
                      (funcall ok (chirp-backend-test--user-payload (chirp-get vars "screen_name"))))
                     ("UserTweets" (funcall ok (chirp-backend-test--user-timeline-payload nil)))
                     (name (ert-fail name))))))
        (setenv "TWITTER_AUTH_TOKEN" "first")
        (chirp-me)
        (chirp-logout)
        (setenv "TWITTER_AUTH_TOKEN" "second")
        (chirp-me)
        (should (= (length viewers) 2))
        (funcall (car viewers) (chirp-backend-test--viewer-payload "second"))
        (funcall (cadr viewers) (chirp-backend-test--viewer-payload "first"))
        (should (string-search "@second" (buffer-string)))
        (should-not (string-search "@first" (buffer-string)))))))

(ert-deftest chirp-home-likes-the-same-post-independently-across-accounts ()
  (save-window-excursion
    (let* ((process-environment (copy-sequence process-environment))
           (chirp-thread-spam-rules-file nil)
           (payload (chirp-backend-test--home-timeline-payload
                     (list (chirp-backend-test--timeline-entry
                            '((rest_id . "423") (legacy . ((full_text . "Shared post"))))))))
           writes)
      (setenv "TWITTER_CT0" "test")
      (cl-letf (((symbol-function 'chirp-x-graphql-request) (lambda (_ _ ok &rest _) (funcall ok payload)))
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                ((symbol-function 'chirp-backend-request)
                 (lambda (args ok _) (push (car args) writes) (funcall ok nil nil))))
        (dolist (account '("review-a" "review-b"))
          (setenv "TWITTER_AUTH_TOKEN" account)
          (chirp-timeline-open-home)
          (goto-char (chirp-entry-position-by-id "423"))
          (call-interactively #'chirp-toggle-like-at-point))
        (should (equal writes '("like" "like")))))))

(ert-deftest chirp-x-recognizes-created-post-in-partial-response ()
  (dolist (case '((200 "123" :success) (403 "123" :error)
                  (200 nil :error) (200 "invalid" :error)))
    (pcase-let* ((`(,status ,id ,outcome) case)
                 (body (json-encode
                        `((data . ((create_tweet . ((tweet_results . ((result . ((rest_id . ,id)))))))))
                          (errors . [((message . "Optional field unavailable")
                                      (path . ["create_tweet" "tweet_results" "result" "card"]))])))))
      (should (eq (car (chirp-backend-test--request-result 'post status body)) outcome)))))

(ert-deftest chirp-notifications-shows-the-recipient-and-full-group-reply ()
  (dolist (version '(range note legacy))
    (let* ((legacy '((full_text . "@bob @me Good point, @alice") (in_reply_to_screen_name . "bob")))
           (post `((rest_id . "42")
                   (legacy . ,(append legacy (unless (eq version 'legacy) '((display_text_range . (9 27))))))
                   ,@(when (eq version 'note)
                       '((note_tweet (note_tweet_results (result (text . "@alice full reply")))))))))
      (with-temp-buffer
        (cl-letf (((symbol-function 'chirp-x-graphql-request)
                   (lambda (_ _ ok &rest _)
                     (funcall ok (chirp-backend-test--timeline-payload
                                  '("data" "viewer_v2" "user_results" "result" "notification_timeline" "timeline")
                                  (list (chirp-backend-test--module-entry post)))))))
          (chirp-notifications-open (current-buffer))
          (goto-char (point-min))
          (search-forward "replying to @bob")
          (forward-line 1)
          (should (equal (string-trim (buffer-substring (point) (line-end-position)))
                         (pcase version
                           ('range "Good point, @alice")
                           ('note "@alice full reply")
                           ('legacy "@bob @me Good point, @alice")))))))))

(ert-deftest chirp-backend-notifications-classifies-posts-in-modules ()
  (dolist (case '(("mention") ("quote" ("is_quote_status" . t))))
    (let* ((entry (chirp-backend-test--module-entry
                   `(("rest_id" . "42")
                     ("legacy" . (("full_text" . "@me news") ,@(cdr case))))))
           (payload (chirp-backend-test--timeline-payload
                     '("data" "viewer_v2" "user_results" "result" "notification_timeline" "timeline")
                     (list entry)))
           received)
      (cl-letf (((symbol-function 'chirp-x-graphql-request)
                 (lambda (_ _ ok &rest _) (funcall ok payload))))
        (chirp-backend-notifications (lambda (items _) (setq received (car items))) #'ert-fail))
      (should (equal (chirp-get received "type") (car case)))
      (should (equal (chirp-get received "tweetId") "42")))))

(ert-deftest chirp-notifications-keeps-the-tab-and-drains-local-items-before-paging ()
  (with-temp-buffer
    (let ((chirp-notifications-max-results 1) requests)
      (cl-letf (((symbol-function 'chirp-x-graphql-request)
                 (lambda (_ vars ok &rest _)
                   (let ((cursor (chirp-get vars "cursor")))
                     (push (list (chirp-get vars "timeline_type") cursor) requests)
                     (should (= (chirp-get vars "count") 1))
                     (funcall ok (chirp-backend-test--timeline-payload
                                  '("data" "viewer_v2" "user_results" "result" "notification_timeline" "timeline")
                                  (append (mapcar (lambda (id)
                                                    `((entryId . ,id)
                                                      (content (itemContent (id . ,id)
                                                                            (rich_message (text . ,id))))))
                                                  (if cursor '("Third") '("First" "Second")))
                                          (unless cursor (list (chirp-backend-test--bottom-cursor "older"))))))))))
        (chirp-notifications-open (current-buffer))
        (call-interactively (key-binding (kbd "TAB")))
        (call-interactively (key-binding (kbd "TAB")))
        (should (string-search "First" (buffer-string)))
        (should-not (string-search "Second" (buffer-string)))
        (call-interactively (key-binding (kbd "N")))
        (should (string-search "Second" (buffer-string)))
        (should (= (length requests) 3))
        (should-not (string-search "Third" (buffer-string)))
        (call-interactively (key-binding (kbd "N")))
        (should (string-search "Third" (buffer-string)))
        (should (equal (nreverse requests)
                       '(("All" nil) ("Verified" nil) ("Mentions" nil) ("Mentions" "older"))))))))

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
      (let ((result (chirp-backend-test--request-result
                     method status "{\"data\":{\"home\":{\"items\":[1]}},\"errors\":[{\"message\":\"Unavailable\"}]}")))
        (should (eq (car result) outcome))
        (if (eq outcome :success)
            (should (equal (chirp-get-in (cadr result) '("data" "home" "items")) '(1)))
          (should (string-match-p "Unavailable" (cadr result)))
          (should (eq uncertain (not (null (string-match-p "outcome is unknown" (cadr result)))))))))))

(ert-deftest chirp-backend-related-module-preserves-context-and-note-text ()
  (let* ((module (chirp-backend-test--module-entry
                  '((rest_id . "8") (legacy . ((full_text . "preview")))
                    (note_tweet . ((note_tweet_results . ((result . ((text . "full text")))))))))))
    (setcdr (assoc "entryId" module) "tweetdetailrelatedtweets-8")
    (with-temp-buffer
      (cl-letf (((symbol-function 'chirp-x-graphql-request)
                 (lambda (_ _ ok &rest _)
                   (funcall ok (chirp-backend-test--thread-payload
                                (list (chirp-backend-test--timeline-entry
                                       (chirp-backend-test--tweet "1" "Main post")) module))))))
        (chirp-thread-open "1" "1" (current-buffer))
        (goto-char (point-min))
        (should (search-forward "Related" nil t))
        (should (search-forward "full text" nil t))))))

(ert-deftest chirp-backend-native-follow-relationship-preserves-false-and-count ()
  (let ((rest (chirp-normalize-user '((screen_name . "a") (following . t) (followed_by . t))))
        (user (chirp-normalize-user
               '((rest_id . "42") (legacy . ((screen_name . "b") (following . t) (friends_count . 12)))
                 (relationship_perspectives . ((following . nil)))))))
    (with-temp-buffer
      (chirp-render-insert-user-summary rest t)
      (should (string-search "[Following]  Mutuals" (buffer-string)))
      (erase-buffer)
      (chirp-render-insert-user-summary user t)
      (should (string-search "[Follow]" (buffer-string)))
      (should (string-search "12 Following" (buffer-string))))))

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
      (let ((failure (cadr (chirp-backend-test--request-result
                            'post status (format "{\"errors\":[{\"code\":%d,\"message\":\"Rejected\"}]}" code)))))
        (should (stringp failure))
        (should (eq (null chirp-x-transaction--cache) cleared))
        (should (eq (not (null (string-match-p "chirp-login" failure))) login-hint))
        (should-not (string-match-p "outcome is unknown" failure))))))

(ert-deftest chirp-x-graphql-request-applies-configured-overrides ()
  "Send the configured query ID and feature values in the outgoing request."
  (let ((chirp-x-query-id-overrides '(("HomeTimeline" . "customQueryId123")))
        (chirp-x-feature-overrides '(("existing" . :json-false) ("added" . t) ("drop" . nil)))
        (chirp-x-field-toggle-overrides '(("richContent" . :json-false)))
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
       '(:name "HomeTimeline" :query-id "oldId" :method get
         :features (("existing" . t) ("drop" . t)) :field-toggles (("richContent" . t)))
       '(("count" . 20))
       #'ignore))
    (should (string-match-p "/customQueryId123/HomeTimeline\\?" requested-url))
    (let* ((query (url-parse-query-string (cadr (split-string requested-url "?"))))
           (features (json-parse-string (cadr (assoc "features" query)) :object-type 'alist)))
      (should (equal (alist-get 'existing features) :false))
      (should (eq (alist-get 'added features) t))
      (should-not (assq 'drop features))
      (should (equal (json-parse-string (cadr (assoc "fieldToggles" query)) :object-type 'alist)
                     '((richContent . :false)))))
    (should (equal signed-path '("GET" . "/i/api/graphql/customQueryId123/HomeTimeline")))
    (should (equal tx-id "tx-home"))))

(defun chirp-backend-test--transaction-html (&optional script)
  "Return a minimal valid X home HTML document for transaction tests.
Optional SCRIPT overrides the inline runtime script."
  (let* ((key (base64-encode-string (apply #'unibyte-string (number-sequence 0 47)) t))
         (row " 10,20 30,40 50,60 h 70 s 80,90 100,110")
         (path (concat "M 10,30 C" (string-join (make-list 16 row) "C")))
         (svgs (mapconcat
                (lambda (idx)
                  (format "<svg id=\"loading-x-anim-%d\"><g><path d=\"M0,0\"/><path d=\"%s\"/></g></svg>"
                          idx path))
                '(0 1 2 3)
                ""))
         (script (or script
                     "x.p=\"https://abs.twimg.com/responsive-web/client-web/\";x.u=e=>(({12:\"ondemand.s\"})[e]||e)+\".\"+({12:\"0123456789abcdef\"})[e]+\"a.js\"")))
    (format "<html><head><meta name=\"twitter-site-verification\" content=\"%s\"/></head><body>%s<script>%s</script></body></html>"
            key svgs script)))

(ert-deftest chirp-x-transaction-prepare-caches-by-cookies-and-isolates-cdn-request ()
  "Bootstrap fetches should send cookies only to x.com and reuse fresh cache entries."
  (let ((url-automatic-caching t)
        (chirp-x-transaction--cache nil)
        (chirp-x-transaction--pending nil)
        (html (chirp-backend-test--transaction-html))
        (script "parseInt(k[1], 16); parseInt(k[2], 16); parseInt(k[3], 16); parseInt(k[4], 16);")
        (creds-a '(:auth-token "token-a" :ct0 "csrf-a" :bearer-token "public"))
        (creds-b '(:auth-token "token-b" :ct0 "csrf-b" :bearer-token "public"))
        requests respond
        materials)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (url cb &optional _args _silent inhibit-cookies)
                 (should inhibit-cookies)
                 (should (eq url-automatic-caching (string-prefix-p "https://abs.twimg.com/" url)))
                 (push (cons url url-request-extra-headers) requests)
                 (let ((buffer (chirp-test-make-http-buffer
                                200 (if (equal url "https://x.com/home") html script))))
                   (setq respond (lambda () (with-current-buffer buffer (funcall cb nil))))
                   buffer))))
      (chirp-x-transaction-prepare creds-a "UA" (lambda (m) (push m materials)) #'ert-fail)
      (funcall respond)
      (funcall respond)
      (chirp-x-transaction-prepare creds-a "UA" (lambda (m) (push m materials)) #'ert-fail)
      (should (= (length requests) 2))
      (should (= (length materials) 2))
      (let* ((material (car materials))
             (path "/i/api/graphql/abc/CreateTweet")
             (id (chirp-x-transaction-id material "POST" path 1700000000 42)))
        (should (string-match-p "\\`[A-Za-z0-9+/]+\\'" id))
        (should (equal id (chirp-x-transaction-id (cadr materials) "POST" path 1700000000 42)))
        (should-not (equal id (chirp-x-transaction-id material "POST" "/other" 1700000000 42))))
      (let ((cdn-req (car requests))
            (home-req (cadr requests)))
        (should (equal (car home-req) "https://x.com/home"))
        (should (assoc "Cookie" (cdr home-req)))
        (should (string-prefix-p "https://abs.twimg.com/" (car cdn-req)))
        (should-not (assoc "Cookie" (cdr cdn-req))))
      (chirp-x-transaction-prepare creds-b "UA" (lambda (m) (push m materials)) #'ert-fail)
      (funcall respond)
      (funcall respond)
      (should (= (length requests) 4)))))

(ert-deftest chirp-x-transaction-prepare-follows-xweb-esm-modules ()
  "Bootstrap should resolve x-web ESM entry, helper, and transaction chunks without cookies."
  (let* ((url-automatic-caching t)
         (chirp-x-transaction--cache nil)
         (chirp-x-transaction--pending nil)
         (entry-url "https://abs.twimg.com/x-web/x-web/entry-client-abc.js")
         (helper-url "https://abs.twimg.com/x-web/x-web/assets/helper-1.js")
         (tx-url "https://abs.twimg.com/x-web/x-web/assets/tx-2.js")
         (html (chirp-backend-test--transaction-html (format "var entryHref=\"%s\";" entry-url)))
         (bodies `((,entry-url . "import{nf as Fr}from\"./assets/helper-1.js\";import(\"./other.js\").then(e=>e.default());({getClientTransactionId:(e,t)=>Fr(e,t,da)});")
                   (,helper-url . ,(concat "import(`./distant.js`).then(e=>e.default());"
                                           (make-string 2100 ?\s)
                                           "function Z(){return import(`./tx-2.js`).then(e=>e.default())}i.set(`x-client-transaction-id`,r);"))
                   (,tx-url . "parseInt(k[1], 16); parseInt(k[2], 16); parseInt(k[3], 16); parseInt(k[4], 16);")))
         requests material)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (url cb &optional _args _silent inhibit-cookies)
                 (should inhibit-cookies)
                 (push (cons url url-request-extra-headers) requests)
                 (let ((buffer (chirp-test-make-http-buffer
                                200 (if (equal url "https://x.com/home") html
                                      (cdr (assoc url bodies))))))
                   (with-current-buffer buffer (funcall cb nil))
                   buffer))))
      (chirp-x-transaction-prepare '(:auth-token "tok" :ct0 "csrf") "UA"
                                   (lambda (m) (setq material m)) #'ert-fail)
      (should material)
      (let ((ordered (nreverse requests)))
        (should (equal (mapcar #'car ordered)
                       (list "https://x.com/home" entry-url helper-url tx-url)))
        (should (assoc "Cookie" (cdr (car ordered))))
        (dolist (req (cdr ordered))
          (should-not (assoc "Cookie" (cdr req))))))))

(ert-deftest chirp-x-transaction-prepare-reuses-revalidated-script ()
  "A revalidated CDN script should use its cached body, not the 304 headers."
  (let ((html (chirp-backend-test--transaction-html))
        (script "parseInt(k[1], 16); parseInt(k[2], 16); parseInt(k[3], 16); parseInt(k[4], 16);")
        (creds '(:auth-token "tok" :ct0 "csrf"))
        (chirp-x-transaction--cache nil)
        (chirp-x-transaction--pending nil)
        (cached t)
        material failure)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (url callback &rest _)
                 (let ((home (equal url "https://x.com/home")))
                   (with-current-buffer
                       (cond (home (chirp-test-make-http-buffer 200 html))
                             (cached (chirp-test-make-http-buffer 200 script))
                             (t (chirp-test-make-http-buffer 304 nil)))
                     (unless home
                       ;; url.el replaces the buffer with the cached response
                       ;; without updating the 304 status or header marker.
                       (setq-local url-http-response-status 304)
                       (setq-local url-http-end-of-headers (point-min-marker)))
                     (funcall callback nil))))))
      (chirp-x-transaction-prepare
       creds "UA" (lambda (value) (setq material value))
       (lambda (reason) (setq failure reason)))
      (should-not failure)
      (should (equal material
                     (chirp-x-transaction-material
                      (chirp-x-transaction-bootstrap html) script)))
      (chirp-x-transaction-clear-cache)
      (setq cached nil material nil)
      (chirp-x-transaction-prepare
       creds "UA" (lambda (value) (setq material value))
       (lambda (reason) (setq failure reason)))
      (should-not material)
      (should (string-match-p (regexp-quote "HTTP 304") failure)))))

(ert-deftest chirp-http-request-disables-automatic-caching-unless-allowed ()
  "Authenticated HTTP requests should disable `url-automatic-caching' by default."
  (dolist (case '((t nil nil) (t t t) (nil t nil)))
    (pcase-let ((`(,url-automatic-caching ,allow ,expected) case)
                (buffer (chirp-test-make-http-buffer 200 "{}"))
                (callback nil))
      (cl-letf (((symbol-function 'url-retrieve)
                 (lambda (_url cb &rest _)
                   (should (eq url-automatic-caching expected))
                   (setq callback cb)
                   buffer)))
        (unwind-protect
            (progn
              (chirp-http-request "https://example.test/" :allow-cache allow :on-response #'ignore)
              (with-current-buffer buffer
                (should (eq url-automatic-caching expected))
                (should (eq (local-variable-p 'url-automatic-caching) (not allow)))))
          (with-current-buffer buffer (funcall callback nil)))))))

(ert-deftest chirp-x-credentials-unifies-env-auth-file-and-auth-source ()
  "Credentials should follow env > auth-file > auth-source and memoize lookups."
  (chirp-test-with-temp-dir dir "chirp-auth-"
    (let* ((default-directory (file-name-as-directory dir))
           (chirp-cache-directory (expand-file-name "var/chirp" dir))
           (chirp-x-auth-file "auth.json")
           (file (expand-file-name "auth.json" chirp-cache-directory))
           env auth-source-map)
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
          (should (equal (chirp-x-save-credentials "file-tok" "file-ct0") file))
          (unless (eq system-type 'windows-nt)
            (should (= (logand (file-modes file) #o777) #o600)))
          (should (equal (plist-get (chirp-x-credentials) :auth-token) "file-tok"))
          (setq env '(("TWITTER_AUTH_TOKEN" . "env-tok") ("TWITTER_CT0" . "env-ct0")))
          (should (equal (plist-get (chirp-x-credentials) :auth-token) "env-tok"))
          (setq env nil)
          (chirp-x-clear-credentials)
          (should-not (file-exists-p file))
          (should (equal (plist-get (chirp-x-credentials) :auth-token) "as-tok"))))
      ;; Repeated auth-file reads should hit the file cache until rewritten.
      (let ((reads 0)
            (orig-read (symbol-function 'insert-file-contents-literally)))
        (chirp-x-save-credentials "tok-1" "ct0-1")
        (cl-letf (((symbol-function 'insert-file-contents-literally)
                   (lambda (&rest args) (cl-incf reads) (apply orig-read args))))
          (let ((k1 (chirp-x-session-key))
                (k2 (chirp-x-session-key)))
            (should (equal k1 k2))
            (should (= reads 1))
            (chirp-x-save-credentials "tok-2" "ct0-2")
            (let ((k3 (chirp-x-session-key)))
              (should k3)
              (should-not (equal k1 k3))
              (should (= reads 2))))))
      ;; HTTP 401 should clear cached auth-source credentials so updated entries take effect.
      (let ((chirp-x--auth-source-cache '("stale-tok" . "stale-ct0")))
        (should (eq (car (chirp-backend-test--request-result 'get 401 "{}")) :error))
        (should-not chirp-x--auth-source-cache)))))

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
                   (lambda (&rest _) (cl-incf secret-calls) '("peanuts" . 1))))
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
          (when (and (fboundp 'gnutls-ciphers) (assq 'AES-128-CBC (gnutls-ciphers)))
            (chirp-test-write-sqlite-db
             cr-db
             '("UPDATE cookies SET value = '', encrypted_value = x'763130c9c67cb09644de24b5e44e493895db8b' WHERE value = 'cr-auth'"
               "UPDATE cookies SET value = '', encrypted_value = x'76313010a2e44aa79cd3f87d2ce620638938cb0eacfcae5d4f96ebedbb2697f221877094ff4b3409f26615428052f17065e4e4' WHERE value = 'cr-ct0'"))
            (let ((imported (chirp-x-cookies-import 'chrome)))
              (should (equal (plist-get imported :auth-token) "tok-legacy-123"))
              (should (equal (plist-get imported :ct0) "tok-v24-456"))
              (should (= secret-calls 1)))))))))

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
            (should (equal (plist-get imported :browser) "Dia (Work)"))))))))

(ert-deftest chirp-quoted-detail-restarts-after-logout ()
  (let ((old (list :quoted-tweet (list :id "42")))
        (new (list :quoted-tweet (list :id "42")))
        (another (list :quoted-tweet (list :id "42")))
        requests)
    (cl-letf (((symbol-function 'chirp-x-graphql-request) (lambda (_ _ cb &rest _) (push cb requests)))
              ((symbol-function 'chirp-x-clear-credentials) #'ignore)
              ((symbol-function 'chirp-x-credentials) #'ignore)
              ((symbol-function 'chirp-request-rerender) #'ignore))
      (chirp-enrich-quoted-tweets (list old) (current-buffer))
      (chirp-logout)
      (chirp-enrich-quoted-tweets (list new another) (current-buffer))
      (should (= 2 (length requests)))
      (funcall (cadr requests) (chirp-backend-test--payload-at-path
                                '("data" "tweetResult" "result") (chirp-backend-test--tweet "42" "old session")))
      (funcall (car requests) (chirp-backend-test--payload-at-path
                               '("data" "tweetResult" "result") (chirp-backend-test--tweet "42" "new session")))
      (should-not (plist-get (plist-get old :quoted-tweet) :text))
      (dolist (tweet (list new another))
        (should (equal (plist-get (plist-get tweet :quoted-tweet) :text) "new session"))))))

(ert-deftest chirp-backend-compose-stops-after-upload-on-session-change ()
  (let ((session "first") uploaded created reason)
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () session))
              ((symbol-function 'chirp-x-upload-media) (lambda (_ ok &rest _) (setq uploaded ok)))
              ((symbol-function 'chirp-x-graphql-request) (lambda (&rest _) (setq created t))))
      (chirp-backend-compose :kind 'quote :text "Comment" :target-id "42"
                             :attachments (list (locate-library "chirp"))
                             :callback #'ignore :errback (lambda (err) (setq reason err)))
      (setq session "second")
      (funcall uploaded "123")
      (should-not created)
      (should (string-match-p "session" reason)))))

(ert-deftest chirp-media-only-and-long-post-validation-precedes-upload ()
  (let ((file (expand-file-name "media.png" chirp-cache-directory))
        uploaded operation failure)
    (make-directory chirp-cache-directory t)
    (write-region "png" nil file nil 'silent)
    (cl-letf (((symbol-function 'chirp-backend--upload-compose-media)
               (lambda (_ ok _) (setq uploaded t) (funcall ok '("7"))))
              ((symbol-function 'chirp-x-graphql-request)
               (lambda (op _ _ &rest _) (setq operation (plist-get op :name)))))
      (dolist (case '(("" t "CreateTweet") ("" nil nil) (25000 t "CreateNoteTweet") (25001 t nil)))
        (setq operation nil uploaded nil failure nil)
        (chirp-backend-compose
         :kind 'post :text (if (integerp (car case)) (make-string (car case) ?a) (car case))
         :attachments (and (cadr case) (list file)) :callback #'ignore
         :errback (lambda (reason) (setq failure reason)))
        (should (equal operation (nth 2 case)))
        (should (eq uploaded (not (null operation))))
        (should (eq (stringp failure) (null operation)))))))

(ert-deftest chirp-compose-selects-the-post-operation-by-weighted-length ()
  "URLs and wide characters affect whether a draft needs a note tweet."
  (let ((cases (list (list (concat (make-string 256 ?a) " https://t.co/UqIyJAJTfo?amp=1") "CreateTweet")
                     (list (concat (make-string 269 ?a) " init.el") "CreateTweet")
                     (list (concat (make-string 255 ?a) " https://en.m.wikipedia.org/wiki/Hatfield–McCoy_feud") "CreateTweet")
                     (list (concat (make-string 256 ?a) " http://127.0.0.1:8080/index.html") "CreateNoteTweet")
                     (list (concat "https://example.com" (make-string 150 ?中)) "CreateNoteTweet")
                     (list (concat (make-string 258 ?a) " https://example.com/long/path") "CreateNoteTweet")))
        op)
    (cl-letf (((symbol-function 'chirp-x-graphql-request) (lambda (o _ _ &rest _) (setq op (plist-get o :name)))))
      (dolist (case cases)
        (pcase-let ((`(,text ,expected-op) case))
          (setq op nil)
          (chirp-backend-compose :kind 'post :text text :callback #'ignore)
          (should (equal op expected-op)))))))

(ert-deftest chirp-x-request-redacts-errors-before-displaying-them ()
  (dolist (reason '("Failed %20 auth_token=secret-tok; ct0=secret-ct0 Bearer tok123"
                    "Failed %20 AUTH_TOKEN=\"secret-tok\"; CT0='secret-ct0'"
                    "Multibyte text in HTTP request: Cookie: auth_token=abc"))
    (let (reported)
      (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (setq reported (apply #'format fmt args))))
                ((symbol-function 'url-retrieve)
                 (lambda (_ cb &rest _)
                   (with-current-buffer (generate-new-buffer " *chirp err*")
                     (funcall cb (list :error (list 'error reason)))))))
        (chirp-x--request "https://x.com/i/api/test" 'get #'ert-fail
                          :credentials '(:auth-token "test" :ct0 "test" :bearer-token "test")))
      (should (string-search (if (string-prefix-p "Failed" reason) "%20" "encoding error") reported))
      (should-not (string-search "<REDACTED>" reported))
      (should-not (string-match-p (regexp-opt '("secret-tok" "secret-ct0" "tok123" "auth_token=abc")) reported)))))

(ert-deftest chirp-x-transaction-reports-rejected-and-timed-out-requests ()
  (dolist (status '(403 timeout))
    (let (failure)
      (cl-letf (((symbol-function 'url-retrieve)
                 (lambda (_ cb &rest _)
                   (if (eq status 'timeout) (generate-new-buffer " *chirp-tx-hang*")
                     (with-current-buffer (chirp-test-make-http-buffer status "Forbidden")
                       (funcall cb nil)))))
                ((symbol-function 'run-at-time)
                 (lambda (_ _ fn &rest args)
                   (when (eq status 'timeout) (apply fn args)))))
        (chirp-x-transaction-prepare '(:auth-token "tok" :ct0 "csrf") "UA" #'ert-fail
                                     (lambda (reason) (setq failure reason)))
        (should (string-match-p (if (eq status 'timeout) "timed out" "403") failure))))))

(ert-deftest chirp-compose-publishes-clipboard-media-after-processing ()
  (let ((gif (expand-file-name "anim.gif" chirp-cache-directory))
        (clip (expand-file-name "test/fixtures/clip.mp4"))
        (chirp-x--upload-chunk-size 1024))
    (make-directory chirp-cache-directory t)
    (let ((coding-system-for-write 'binary))
      (write-region chirp-test-gif nil gif nil 'silent))
    (pcase-dolist (`(,file ,paste-type ,mime)
                   `((,gif nil "image/gif") (,clip nil "video/mp4")
                     (,clip "video/mp4" "video/mp4") (,clip "video/quicktime" "video/quicktime")
                     (,clip "public.mpeg-4" "video/mp4")))
      (let ((states '("pending" "succeeded")) chunks vars draft)
        (cl-letf (((symbol-function 'process-file)
                   (lambda (program _in out _display &rest args)
                     (should (equal program "/usr/bin/osascript"))
                     (cond ((bufferp (car out)) (insert (or paste-type file)) 0)
                           ((and paste-type (equal (car (last args)) paste-type))
                            (copy-file file (cadar out) t) 0)
                           (t 1))))
                  ((symbol-function 'chirp-x-credentials)
                   (lambda () '(:auth-token "a" :ct0 "c" :bearer-token "b")))
                  ((symbol-function 'run-at-time) (lambda (_ _ fn &rest args) (apply fn args)))
                  ((symbol-function 'chirp-x--signed-request)
                   (lambda (url method ok &rest options)
                     (let ((data (plist-get options :data)))
                       (cond
                        ((string-suffix-p "/CreateTweet" url)
                         (should-not states)
                         (setq vars (chirp-get (json-parse-string data :object-type 'alist) "variables"))
                         (funcall ok '((data (create_tweet (tweet_results (result (rest_id . "42"))))))))
                        ((eq method 'get)
                         (should (string-search "command=STATUS" url))
                         (funcall ok `((processing_info (state . ,(pop states))))))
                        ((string-prefix-p "command=INIT" data)
                         (should (equal (cadr (assoc "media_type" (url-parse-query-string data))) mime))
                         (should (string-search (if (equal file gif) "media_category=tweet_gif"
                                                  "media_category=tweet_video") data))
                         (funcall ok '((media_id_string . "99"))))
                        ((string-prefix-p "command=FINALIZE" data)
                         (should (equal (apply #'concat (nreverse chunks))
                                        (with-temp-buffer
                                          (set-buffer-multibyte nil)
                                          (insert-file-contents-literally file)
                                          (buffer-string))))
                         (funcall ok '((processing_info (state . "in_progress")))))
                        (t
                         (let* ((header "Content-Type: application/octet-stream\r\n\r\n")
                                (start (+ (string-search header data) (length header)))
                                (boundary (substring data 0 (string-search "\r\n" data))))
                           (push (substring data start (string-search (concat "\r\n" boundary "--") data start))
                                 chunks))
                         (funcall ok nil)))))))
          (save-window-excursion
            (switch-to-buffer (get-buffer-create " *chirp-test-feed*"))
            (chirp-view-mode)
            (execute-kbd-macro "c")
            (setq draft (current-buffer))
            (let ((system-type 'darwin))
              (call-interactively (key-binding (kbd "C-c C-v"))))
            (insert "Attached")
            (call-interactively (key-binding (kbd "C-c C-c"))))
          (should (equal (chirp-get vars "tweet_text") "Attached"))
          (should (equal (chirp-get (aref (chirp-get-in vars '("media" "media_entities")) 0)
                                    "media_id") "99"))
          (should-not (buffer-live-p draft))
          (should (file-exists-p file)))))))

(ert-deftest chirp-thread-refresh-reads-updated-posts-and-caches-the-result ()
  (with-temp-buffer
    (let ((chirp-backend-read-cache-ttl 60) (now 1000) (requests 0))
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                ((symbol-function 'chirp-x-graphql-request)
                 (lambda (_ _ ok &rest _)
                   (funcall ok (chirp-backend-test--thread-payload
                                (list (chirp-backend-test--timeline-entry
                                       (chirp-backend-test--tweet
                                        "42" (format "Revision %d" (cl-incf requests))))))))))
        (chirp-thread-open "42" "42" (current-buffer))
        (should (string-search "Revision 1" (buffer-string)))
        (call-interactively (key-binding (kbd "g")))
        (should (string-search "Revision 2" (buffer-string)))
        (chirp-thread-open "42" "42" (current-buffer))
        (should (string-search "Revision 2" (buffer-string)))
        (should (= requests 2))
        (setq now 1061)
        (chirp-thread-open "42" "42" (current-buffer))
        (should (string-search "Revision 3" (buffer-string)))))))

(ert-deftest chirp-x-request-reports-invalid-input-responses-and-timeouts ()
  "Report path, response and timeout errors to the request caller."
  (let (failure)
    (chirp-x-api-request 'web "../escape" #'ert-fail :errback (lambda (why) (setq failure why)))
    (should (string-match-p "path" failure)))
  (dolist (token '("line\r\nbreak" "中文"))
    (should-error (chirp-x--request "https://x.com/i/api/test" 'get #'ert-fail
                                    :credentials (list :bearer-token token :auth-token "a" :ct0 "c"))))
  (let ((chirp-x--read-response-limit 32))
    (should (eq (car (chirp-backend-test--request-result 'get 200 "{\"ok\":true}<html>")) :error))
    (should (string-search "exceeds 32 bytes"
                           (cadr (chirp-backend-test--request-result
                                  'get 200 (json-encode (make-string 48 ?a)))))))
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
                 (legacy . ((full_text . "a &gt; b &amp; c &lt; d &quot;hi&quot; &#39;now&#39; A&#10;B&#x21;") (favorite_count . 2)))))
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
          (let* ((start (chirp-entry-position-by-id "101"))
                 (end (chirp-entry-position-by-id "102"))
                 (rendered (buffer-substring-no-properties start end)))
            (should (string-search "a > b & c < d \"hi\" 'now' A\nB!" rendered))
            (should (string-match-p "3" rendered))
            (should-not (string-match-p "2" rendered)))
          (should (chirp-goto-entry-id "102"))
          (should (= (plist-get (chirp-entry-at-point) :like-count) 5)))))))

;;; chirp-backend-test.el ends here
