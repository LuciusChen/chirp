;;; chirp-render-test.el --- Tests for Chirp rendering helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'chirp-test-helpers
         (expand-file-name "chirp-test-helpers"
                           (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name))))
(require 'chirp-core)
(require 'chirp-render)
(require 'chirp-thread)

(defun chirp-test--face-member-p (face value)
  "Return non-nil when FACE appears in text property VALUE."
  (cond
   ((eq value face) t)
   ((listp value)
    (or (memq face value)
        (cl-some (lambda (item)
                   (chirp-test--face-member-p face item))
                 value)))
   (t nil)))

(defun chirp-test--slice-displays ()
  "Return (POSITION . DISPLAY) pairs for image slices in the current buffer."
  (let (result)
    (dotimes (offset (buffer-size))
      (let* ((position (1+ offset))
             (display (get-text-property position 'display)))
        (when (eq (car-safe (car-safe display)) 'slice)
          (push (cons position display) result))))
    (nreverse result)))

(defun chirp-test--sample-article-tweet ()
  "Return a normalized tweet payload with article metadata."
  (chirp-normalize-tweet
   '(("id" . "123")
     ("text" . "Read this https://t.co/demo")
     ("urls" . ("https://example.com/article"))
     ("articleTitle" . "Longform title")
     ("articleText" . "First paragraph with [details](https://example.com/article).\n\nSecond paragraph.")
     ("author" . (("screenName" . "alice")
                  ("name" . "Alice"))))))

(defun chirp-test--sample-article-tweet-with-image ()
  "Return a normalized article tweet that includes one inline image."
  (chirp-normalize-tweet
   '(("id" . "124")
     ("text" . "Longform https://t.co/demo")
     ("urls" . ("https://example.com/article"))
     ("articleTitle" . "Longform title")
     ("articleText" . "First paragraph.\n\n![Cover](https://example.com/cover.jpg)\n\nSecond paragraph.")
     ("author" . (("screenName" . "alice")
                  ("name" . "Alice"))))))

(defun chirp-test--sample-quoted-tweet ()
  "Return a normalized tweet payload with a quoted tweet."
  (chirp-normalize-tweet
   '(("id" . "999")
     ("text" . "Commentary https://t.co/quoted")
     ("urls" . ("https://x.com/bob/status/456"))
     ("author" . (("screenName" . "alice")
                  ("name" . "Alice")))
     ("quotedTweet" . (("id" . "456")
                       ("text" . "Quoted body text that is intentionally long enough to be shown as a short preview instead of the entire post verbatim.")
                       ("author" . (("screenName" . "bob")
                                    ("name" . "Bob"))))))))

(defun chirp-test--sample-quoted-tweet-with-media ()
  "Return a normalized tweet payload whose quoted tweet has media."
  (chirp-normalize-tweet
   '(("id" . "998")
     ("text" . "Commentary https://t.co/quoted")
     ("urls" . ("https://x.com/bob/status/456"))
     ("author" . (("screenName" . "alice")
                  ("name" . "Alice")))
     ("quotedTweet" . (("id" . "456")
                       ("text" . "")
                       ("author" . (("screenName" . "bob")
                                    ("name" . "Bob")))
                       ("media" . ((("type" . "photo")
                                    ("url" . "https://example.com/quoted.jpg")))))))))

(defun chirp-test--sample-retweeted-tweet ()
  "Return a normalized tweet payload with retweet social context."
  (chirp-normalize-tweet
   '(("id" . "321")
     ("text" . "Boosted post")
     ("retweetedBy" . "dotey")
     ("author" . (("screenName" . "alice")
                  ("name" . "Alice"))))))

(defun chirp-test--sample-adjacent-reply-tweets ()
  "Return two tweets where the second replies to the first."
  (list
   (chirp-normalize-tweet
    '(("id" . "100")
      ("text" . "Parent body text")
      ("author" . (("screenName" . "dingyi")
                   ("name" . "Ding")))))
   (chirp-normalize-tweet
    '(("id" . "101")
      ("text" . "Reply body text")
      ("inReplyToStatusId" . "100")
      ("inReplyToScreenName" . "dingyi")
      ("author" . (("screenName" . "nowazhu")
                   ("name" . "Nowa")))))))

(defun chirp-test--sample-adjacent-reply-tweets-with-handle-fallback ()
  "Return two tweets linked by handle and conversation metadata."
  (list
   (chirp-normalize-tweet
    '(("id" . "200")
      ("conversationId" . "200")
      ("text" . "Parent body text")
      ("author" . (("screenName" . "dingyi")
                   ("name" . "Ding")))))
   (chirp-normalize-tweet
    '(("id" . "201")
      ("conversationId" . "200")
      ("text" . "Reply body text")
      ("inReplyToScreenName" . "dingyi")
      ("author" . (("screenName" . "nowazhu")
                   ("name" . "Nowa")))))))

(defun chirp-test--sample-note-tweet-with-entity-links ()
  "Return a normalized note tweet whose expanded URLs live in entity metadata."
  (chirp-normalize-tweet
   '(("id" . "777")
     ("author" . (("screenName" . "alice")
                  ("name" . "Alice")))
     ("note_tweet" . (("note_tweet_results" . (("result" . (("text" . "GitHub仓库 https://t.co/repo\n在线阅读 https://t.co/read")
                                                            ("entity_set" . (("urls" . ((("expanded_url" . "https://github.com/example/project"))
                                                                                        (("expanded_url" . "https://example.com/read")))))))))))))))

(defun chirp-test--sample-tweet-with-incomplete-expanded-urls ()
  "Return a normalized tweet whose short links outnumber expanded URLs."
  (chirp-normalize-tweet
   '(("id" . "778")
     ("text" . "GitHub仓库 https://t.co/repo 在线阅读 https://t.co/read")
     ("urls" . ("https://github.com/example/project"))
     ("author" . (("screenName" . "alice")
                  ("name" . "Alice"))))))

(ert-deftest chirp-normalize-tweet-expands-short-urls-and-keeps-article-fields ()
  "Short links should resolve in the display text while article data survives."
  (let ((tweet (chirp-test--sample-article-tweet)))
    (should (equal (plist-get tweet :text) "Read this https://example.com/article"))
    (should (equal (plist-get tweet :raw-text) "Read this https://t.co/demo"))
    (should (equal (plist-get tweet :urls) '("https://example.com/article")))
    (should (equal (plist-get tweet :article-title) "Longform title"))
    (should (equal (chirp-tweet-article-preview tweet 80)
                   "First paragraph with details."))))

(ert-deftest chirp-render-insert-tweet-shows-cached-translation ()
  "A cached translation should render directly below the original text."
  (clrhash chirp-tweet-state-overrides)
  (unwind-protect
      (progn
        (chirp-set-tweet-state-override "123" :translation "你好")
        (chirp-set-tweet-state-override "123" :translation-language "zh")
        (let ((tweet (chirp-normalize-tweet
                      '(("id" . "123")
                        ("text" . "Hello")
                        ("author" . (("screenName" . "alice")
                                     ("name" . "Alice")))))))
          (with-temp-buffer
            (chirp-render-insert-tweet tweet)
            (should (string-match-p "Hello\nTranslation · zh\n你好"
                                    (buffer-string))))))
    (clrhash chirp-tweet-state-overrides)))

(ert-deftest chirp-article-segments-split-inline-images-out-of-body-text ()
  "Article helpers should split Markdown image paragraphs into media items."
  (let* ((tweet (chirp-test--sample-article-tweet-with-image))
         (segments (chirp-article-segments (plist-get tweet :article-text)))
         (images (chirp-tweet-article-images tweet)))
    (should (= (length segments) 3))
    (should (equal (mapcar (lambda (segment) (plist-get segment :type)) segments)
                   '(text image text)))
    (should (equal (plist-get (car images) :url)
                   "https://example.com/cover.jpg"))))

(ert-deftest chirp-normalize-tweet-keeps-quoted-tweet-and-filters-quote-link ()
  "Quoted tweets should survive normalization without duplicate permalinks."
  (let* ((tweet (chirp-test--sample-quoted-tweet))
         (quoted (plist-get tweet :quoted-tweet)))
    (should quoted)
    (should (equal (plist-get quoted :id) "456"))
    (should (equal (plist-get tweet :text) "Commentary"))
    (should (string-match-p "Quoted body text" (plist-get quoted :text)))
    (should-not (plist-get tweet :urls))))

(ert-deftest chirp-normalize-tweet-preserves-related-timeline-context-only ()
  "Known timeline context should normalize without interning arbitrary values."
  (let ((related
         (chirp-normalize-tweet
          '(("id" . "123")
            ("text" . "Related body")
            ("timelineContext" . "related"))))
        (snake-related
         (chirp-normalize-tweet
          '(("id" . "234")
            ("text" . "Related body")
            ("timeline_context" . "related"))))
        (unknown
         (chirp-normalize-tweet
          '(("id" . "456")
            ("text" . "Unknown body")
            ("timelineContext" . "future-context")))))
    (should (eq (plist-get related :timeline-context) 'related))
    (should (eq (plist-get snake-related :timeline-context) 'related))
    (should-not (plist-get unknown :timeline-context))))

(ert-deftest chirp-normalize-tweet-filters-own-permalink ()
  "A tweet's own permalink should not be rendered as an expanded link."
  (dolist (permalink '("https://twitter.com/alice/status/123?ref_src=twsrc"
                       "https://x.com/i/web/status/123"))
    (let ((tweet (chirp-normalize-tweet
                  `(("id" . "123")
                    ("text" . "Original body https://t.co/self")
                    ("urls" . (,permalink))
                    ("author" . (("screenName" . "alice")
                                 ("name" . "Alice")))))))
      (should (equal (plist-get tweet :text) "Original body"))
      (should-not (plist-get tweet :urls)))))

(ert-deftest chirp-normalize-tweet-hides-photo-and-video-links ()
  "Media placeholders and resource URLs should not be displayed as links."
  (dolist (media '((("type" . "photo")
                     ("url" . "https://pbs.twimg.com/media/example.jpg"))
                    (("type" . "video")
                     ("url" . "https://video.twimg.com/ext_tw_video/example.mp4"))))
    (let* ((media-url (cdr (assoc "url" media)))
           (tweet (chirp-normalize-tweet
                   `(("id" . "123")
                     ("text" . "External https://t.co/site Media https://t.co/media")
                     ("urls" . ("https://example.com/article" ,media-url))
                     ("media" . (,media))
                     ("author" . (("screenName" . "alice")
                                  ("name" . "Alice")))))))
      (should (equal (plist-get tweet :text) "External https://example.com/article Media"))
      (should (equal (plist-get tweet :urls)
                     '("https://example.com/article"))))))

(ert-deftest chirp-normalize-tweet-strips-unexpanded-media-placeholder ()
  "A rendered media item should cover its otherwise unexpanded short URL."
  (let ((tweet (chirp-normalize-tweet
                '(("id" . "123")
                  ("text" . "Photo https://t.co/media")
                  ("media" . ((("type" . "photo")
                               ("url" . "https://pbs.twimg.com/media/example.jpg"))))
                  ("author" . (("screenName" . "alice")
                               ("name" . "Alice")))))))
    (should (equal (plist-get tweet :text) "Photo"))
    (should-not (plist-get tweet :urls))))

(ert-deftest chirp-normalize-tweet-hides-known-media-host-without-metadata ()
  "A known media host should stay hidden without structured media metadata."
  (let ((tweet (chirp-normalize-tweet
                '(("id" . "123")
                  ("text" . "Photo https://t.co/media")
                  ("urls" . ("https://pic.x.com/example"))
                  ("author" . (("screenName" . "alice")
                               ("name" . "Alice")))))))
    (should (equal (plist-get tweet :text) "Photo"))
    (should-not (plist-get tweet :urls))))

(ert-deftest chirp-normalize-tweet-extracts-multiple-note-tweet-links ()
  "Expanded URLs should survive even when they only appear in note-tweet entities."
  (let ((tweet (chirp-test--sample-note-tweet-with-entity-links)))
    (should (equal (plist-get tweet :text) "GitHub仓库 https://github.com/example/project\n在线阅读 https://example.com/read"))
    (should (equal (plist-get tweet :urls)
                   '("https://github.com/example/project"
                     "https://example.com/read")))))

(ert-deftest chirp-normalize-tweet-keeps-short-urls-when-expanded-links-are-incomplete ()
  "Display text should keep `t.co` placeholders when expansion coverage is incomplete."
  (let ((tweet (chirp-test--sample-tweet-with-incomplete-expanded-urls)))
    (should (equal (plist-get tweet :text)
                   "GitHub仓库 https://t.co/repo 在线阅读 https://t.co/read\nhttps://github.com/example/project"))
    (should (equal (plist-get tweet :urls)
                   '("https://github.com/example/project")))))

(ert-deftest chirp-normalize-tweet-preserves-retweeted-by-handle ()
  "Structured tweets should preserve retweet social context handles."
  (let ((tweet (chirp-test--sample-retweeted-tweet)))
    (should (equal (plist-get tweet :retweeted-by) "dotey"))))

(ert-deftest chirp-normalize-user-parses-structured-profile-payload-with-blank-name ()
  "Structured profile payloads should survive blank display-name fields."
  (let ((user (chirp-normalize-user
               '(("rest_id" . "50683")
                 ("legacy" . (("name" . "")
                              ("screen_name" . "dingyi")
                              ("description" . "promote")
                              ("followers_count" . 148033)
                              ("friends_count" . 4908)
                              ("statuses_count" . 59745)
                              ("profile_image_url_https" . "")))
                 ("relationship_perspectives" . (("following" . t)
                                                 ("followed_by" . :json-false)))))))
    (should user)
    (should (equal (plist-get user :handle) "dingyi"))
    (should (equal (plist-get user :name) "dingyi"))
    (should (equal (plist-get user :bio) "promote"))
    (should (= (plist-get user :followers) 148033))
    (should (= (plist-get user :following) 4908))
    (should (= (plist-get user :posts) 59745))
    (should (plist-get user :viewer-following-p))
    (should-not (plist-get user :viewer-followed-by-p))
    ;; Non-string unparseable timestamps must not crash `chirp-render-timestamp'.
    (should (stringp (chirp-render-timestamp '(bad . stamp))))))

(ert-deftest chirp-render-insert-tweet-renders-expanded-links-and-article-preview ()
  "Tweet rendering should show expanded links and article metadata."
  (let ((tweet (chirp-test--sample-article-tweet)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (let ((rendered (buffer-string)))
        (should (string-match-p "Longform title" rendered))
        (should (string-match-p "First paragraph with details\\." rendered))
        (should (string-match-p "https://example.com/article" rendered))
        (should-not (string-match-p "https://t\\.co/demo" rendered))))))

(ert-deftest chirp-native-article-card-opens-from-its-cover-and-omits-its-own-link ()
  (let* ((article-url "https://x.com/i/article/12")
         (post (chirp-normalize-tweet
                `((rest_id . "77")
                  (legacy (full_text . "Read https://t.co/site https://t.co/article")
                          (entities (urls ((url . "https://t.co/site")
                                           (expanded_url . "https://example.org"))
                                          ((url . "https://t.co/article") (expanded_url . ,article-url)))))
                  (article (article_results
                            (result (rest_id . "12") (title . "Article title")
                                    (preview_text . "Publisher excerpt")
                                    (plain_text . "Text without embedded content")
                                    (cover_media (media_info (original_img_url . "https://pbs.twimg.com/cover.jpg")))))))))
         (quote (list :kind 'tweet :id "88" :quoted-tweet post))
         clicked)
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-render--media-grid-max-width) (lambda (&rest _) 240))
                ((symbol-function 'chirp-render--thumbnail-row-metrics) (lambda (&rest _) '(20 . 75)))
                ((symbol-function 'chirp-media-thumbnail-image)
                 (lambda (media size)
                   (should (equal (plist-get media :url) "https://pbs.twimg.com/cover.jpg"))
                   (should (equal size '(240 . 100)))
                   '(image :type png)))
                ((symbol-function 'image-size) (lambda (&rest _) '(240 . 100)))
                ((symbol-function 'chirp-thread-open)
                 (lambda (item focus &rest _) (setq clicked (list (plist-get item :id) focus)))))
        (dolist (tweet (list post quote))
          (let ((inhibit-read-only t)) (erase-buffer) (chirp-render-insert-tweet tweet))
          (should-not (string-search article-url (buffer-string)))
          (should (string-search "https://example.org" (buffer-string)))
          (let ((cover (caar (chirp-test--slice-displays)))
                (title (string-search "Article title" (buffer-string)))
                (excerpt (string-search "Publisher excerpt" (buffer-string))))
            (should (< cover (1+ title) (1+ excerpt)))
            (goto-char cover)
            (call-interactively (key-binding (kbd "RET")))
            (should (equal clicked '("77" "77")))
            (setq clicked nil)))))))

(ert-deftest chirp-open-at-point-expands-the-article-card ()
  "RET on the card expands its body while RET on the post opens the thread."
  (let ((tweet (chirp-test--sample-article-tweet))
        opened-thread)
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image)
                 (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image)
                 (lambda (&rest _args) nil))
                ((symbol-function 'chirp-thread-open)
                 (lambda (tweet-or-url &optional focus-id _buffer)
                   (setq opened-thread
                         (list (plist-get tweet-or-url :id) focus-id)))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet))
        (goto-char (point-min))
        (search-forward "Read this")
        (goto-char (match-beginning 0))
        (chirp-open-at-point)
        (should (equal opened-thread '("123" "123")))
        (setq opened-thread nil)
        (goto-char (point-min))
        (should (search-forward "Longform title" nil t))
        (goto-char (match-beginning 0))
        (should (equal (get-text-property (point) 'chirp-expand-tweet-id)
                       "123"))
        (chirp-open-at-point)
        (should-not opened-thread)
        (should (gethash "123" chirp--expanded-tweet-ids))
        (should (string-match-p "Second paragraph" (buffer-string)))
        (should-not (string-match-p "Show more" (buffer-string)))))))

(ert-deftest chirp-render-insert-tweet-highlights-genuine-external-links ()
  "Genuine external links should highlight on hover and open themselves."
  (let ((tweet (chirp-normalize-tweet
                '(("id" . "123")
                  ("text" . "Read https://t.co/article")
                  ("urls" . ("https://example.com/article"))
                  ("author" . (("screenName" . "alice")
                               ("name" . "Alice")))))))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (goto-char (point-min))
      (search-forward "https://example.com/article")
      (let ((position (match-beginning 0)))
        (should (eq (get-text-property position 'face) 'chirp-link-face))
        (should (eq (get-text-property position 'mouse-face) 'highlight))
        (goto-char position)
        (should (equal (chirp-entry-url-at-point) "https://example.com/article"))))))

(ert-deftest chirp-render-insert-tweet-renders-multiple-note-tweet-links ()
  "Tweet rendering should show multiple expanded links extracted from note entities."
  (let ((tweet (chirp-test--sample-note-tweet-with-entity-links)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (let ((rendered (buffer-string)))
        (should (string-match-p "GitHub仓库" rendered))
        (should (string-match-p "在线阅读" rendered))
        (should (string-match-p "https://github.com/example/project" rendered))
        (should (string-match-p "https://example.com/read" rendered))
        (should-not (string-match-p "https://t\\.co/repo" rendered))
        (should-not (string-match-p "https://t\\.co/read" rendered))))))

(ert-deftest chirp-render-insert-tweet-keeps-short-urls-when-expanded-links-are-incomplete ()
  "Rendering should prefer visible short links over silently swallowing them."
  (let ((tweet (chirp-test--sample-tweet-with-incomplete-expanded-urls)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (let ((rendered (buffer-string)))
        (should (string-match-p "https://t\\.co/repo" rendered))
        (should (string-match-p "https://t\\.co/read" rendered))
        (should (string-match-p "https://github.com/example/project" rendered))))))

(ert-deftest chirp-render-insert-tweet-renders-retweet-social-context ()
  "Tweet rendering should show who retweeted the current post."
  (let ((tweet (chirp-test--sample-retweeted-tweet)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (goto-char (point-min))
      (should (looking-at (regexp-quote
                           (concat (if (fboundp 'nerd-icons-faicon)
                                       (nerd-icons-faicon "nf-fa-retweet") "⇄")
                                   " retweeted by @dotey"))))
      (search-forward "retweeted by ")
      (should (eq (get-text-property (1- (point)) 'face) 'chirp-social-context-face))
      (should (equal (get-text-property (point) 'chirp-mention) "@dotey")))))

(ert-deftest chirp-render-premium-badges-follow-the-author-and-display-option ()
  "The same account should keep its blue checkmark across posts, quotes and profiles."
  (let* ((user '(("core" . (("name" . "Alice") ("screen_name" . "alice")))
                 ("is_blue_verified" . t)))
         (post (chirp-normalize-tweet
                `(("rest_id" . "1") ("legacy" . (("full_text" . "Hello")))
                  ("core" . (("user_results" . (("result" . ,user))))))))
         (quote-post (list :kind 'tweet :id "2" :author-name "Bob" :author-handle "bob"
                           :text "See below" :quoted-tweet post))
         (chirp-show-avatars nil))
    (dolist (chirp-show-premium-badges '(t nil))
      (with-temp-buffer
        (chirp-render-insert-user-summary (chirp-normalize-user user))
        (chirp-render-insert-tweet post)
        (chirp-render-insert-tweet quote-post)
        (goto-char (point-min))
        (should (= (how-many "Alice ✪ @alice") (if chirp-show-premium-badges 3 0)))
        (should (search-forward "Bob @bob" nil t))))))

(ert-deftest chirp-user-premium-badge-requires-a-blue-checkmark ()
  "Old verification, organization checkmarks and explicit false values should stay unbadged."
  (dolist (fields '((("legacy" . (("verified" . t))))
                    (("is_blue_verified" . chirp-json-false))
                    (("is_blue_verified" . t) ("verification" . (("verified_type" . "Business"))))
                    (("is_blue_verified" . t) ("legacy" . (("verified_type" . "Government"))))))
    (should-not (plist-get (chirp-normalize-user (cons '("screen_name" . "alice")
                                                       (cons '("name" . "Alice") fields)))
                           :blue-verified-p))))

(ert-deftest chirp-render-insert-tweet-can-hide-avatar-and-keep-author-text ()
  "Hiding avatars should leave the display name and handle visible."
  (let ((chirp-show-avatars nil)
        (tweet (chirp-test--sample-quoted-tweet)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image)
                 (lambda (&rest _args)
                   (ert-fail "avatar image should not be requested")))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (goto-char (point-min))
      (should (search-forward "Alice @alice" nil t)))))

(ert-deftest chirp-render-text-media-remains-actionable ()
  "Hidden images and terminal views show text descriptions with working actions."
  (let* ((photo '(:type "photo" :url "photo.jpg" :alt "A photo"))
         (video '(:type "video" :url "clip.mp4" :width 640 :height 360))
         (tweet (list :kind 'tweet :id "1" :author-name "Alice" :media (list photo video)))
         (chirp-show-avatars nil))
    (dolist (terminal '(nil t))
      (let ((chirp-show-tweet-media terminal) opened)
        (with-temp-buffer
          (chirp-view-mode)
          (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) (not terminal)))
                    ((symbol-function 'chirp-render--insert-media-grid)
                     (lambda (&rest _) (ert-fail "Text media entered pixel layout")))
                    ((symbol-function 'chirp-media-open)
                     (lambda (items index &rest _) (setq opened (nth index items)))))
            (let ((inhibit-read-only t)) (chirp-render-insert-tweet tweet))
            (goto-char (point-min))
            (search-forward "[image: A photo]")
            (should (looking-at "\n\\[video 640x360\\]\n\n[^\n]"))
            (beginning-of-line)
            (call-interactively (key-binding (kbd "RET")))
            (should (eq opened photo))
            (forward-line)
            (call-interactively (key-binding (kbd "RET")))
            (should (eq opened video))))))))

(ert-deftest chirp-render-post-lines-align-with-the-author ()
  "Post content and wrap prefixes should share the author's avatar gutter."
  (let ((tweet (append '(:translation "Translated" :reply-to-handle "bob"
                         :media ((:type "photo" :alt "Photo")))
                       (chirp-test--sample-quoted-tweet)))
        (chirp-avatar-size 23)
        (chirp-show-tweet-media nil))
    (dolist (mode '(avatars hidden terminal))
      (let ((chirp-show-avatars (not (eq mode 'hidden)))
            (expected (if (eq mode 'avatars)
                          (concat "  " (propertize " " 'display '(space :width (23))) " ")
                        "  ")))
        (with-temp-buffer
          (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) (not (eq mode 'terminal))))
                    ((symbol-function 'chirp-media-avatar-image) #'ignore))
            (chirp-render-insert-tweet tweet t "  "))
          (goto-char (point-min))
          (search-forward "Alice")
          (should (equal (get-text-property (point-min) 'line-prefix) "  "))
          (when (eq mode 'avatars)
            (should (equal (get-text-property (point-min) 'display) '(space :width (23)))))
          (dolist (label '("replying to" "Commentary" "Translated" "[image" "Bob @bob"))
            (search-forward label)
            (let* ((start (match-beginning 0))
                   (prefix (get-text-property start 'line-prefix)))
              (should (= start (line-beginning-position)))
              (should (equal-including-properties prefix (get-text-property start 'wrap-prefix)))
              (if (equal label "Bob @bob")
                  (should (equal prefix (concat expected "▎ ")))
                (should (equal-including-properties prefix expected)))))
          (goto-char (text-property-any (point) (point-max) 'chirp-tweet-action 'reply))
          (should (bolp))
          (should (equal-including-properties (get-text-property (point) 'line-prefix)
                                              expected)))))))

(ert-deftest chirp-render-insert-tweet-list-links-adjacent-replies ()
  "List rendering should indent replies to the previous visible tweet."
  (pcase-let ((`(,parent ,reply) (chirp-test--sample-adjacent-reply-tweets)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list (list parent reply))))
      (goto-char (point-min))
      (should (search-forward "↳ replying to @dingyi above" nil t))
      (should (equal (get-text-property (match-beginning 0) 'chirp-reply-parent-id)
                     "100"))
      (goto-char (point-min))
      (search-forward "@dingyi")
      (should (eq (get-text-property (match-beginning 0) 'face)
                  'chirp-handle-face))
      (goto-char (point-min))
      (search-forward "Reply body text")
      (let* ((needle "Reply body text")
             (pos (- (point) (length needle)))
             (wrap-prefix (get-text-property pos 'wrap-prefix)))
        (should (stringp wrap-prefix))
        (should (string-match-p "^  " wrap-prefix))))))

(ert-deftest chirp-open-at-point-jumps-to-visible-reply-parent ()
  "RET on an inline reply context should jump to the visible parent tweet."
  (pcase-let ((`(,parent ,reply) (chirp-test--sample-adjacent-reply-tweets)))
    (let (opened-thread)
      (with-temp-buffer
        (chirp-view-mode)
        (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                  ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil))
                  ((symbol-function 'chirp-thread-open)
                   (lambda (&rest args)
                     (setq opened-thread args))))
          (let ((inhibit-read-only t))
            (chirp-render-insert-tweet-list (list parent reply)))
          (goto-char (point-min))
          (search-forward "↳ replying to @dingyi above")
          (goto-char (match-beginning 0))
          (chirp-open-at-point)
          (should (equal (plist-get (chirp-entry-at-point) :id) "100"))
          (should-not opened-thread))))))

(ert-deftest chirp-render-insert-tweet-list-links-replies-via-handle-fallback ()
  "Resolve a handle to its latest post in the adjacent conversation only."
  (pcase-let ((`(,parent ,reply) (chirp-test--sample-adjacent-reply-tweets-with-handle-fallback)))
    (with-temp-buffer
      (chirp-view-mode)
      (let* ((inhibit-read-only t)
             (repeat-author '(:kind tweet :id "202" :author-handle "DingYi"
                                    :reply-to-id "201" :conversation-id "200"))
             (latest-reply (plist-put (copy-sequence reply) :id "203"))
             (unrelated '(:id "300" :kind tweet))
             (detached (plist-put (copy-sequence reply) :id "204")))
        (chirp-render-insert-tweet-list (list parent reply repeat-author))
        (chirp-render-insert-tweet-list (list latest-reply unrelated detached) repeat-author)
        (goto-char (chirp-entry-position-by-id (plist-get reply :id)))
        (back-to-indentation)
        (should (equal (get-text-property (point) 'chirp-reply-parent-id) "200"))
        (goto-char (chirp-entry-position-by-id "203"))
        (back-to-indentation)
        (should (equal (get-text-property (point) 'chirp-reply-parent-id) "202"))
        (goto-char (chirp-entry-position-by-id "204"))
        (back-to-indentation)
        (should-not (get-text-property (point) 'chirp-reply-parent-id))))))

(ert-deftest chirp-render-thread-focus-renders-full-article-body ()
  "Thread focus rendering should include the full article text."
  (let ((tweet (chirp-test--sample-article-tweet)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list (list tweet) nil (plist-get tweet :id))))
      (let ((rendered (buffer-string)))
        (should (string-match-p "Longform title" rendered))
        (should (string-match-p "First paragraph with details" rendered))
        (should (string-match-p "Second paragraph\\." rendered))))))

(ert-deftest chirp-render-thread-focus-renders-article-images ()
  "Thread focus rendering should show inline article images instead of raw Markdown."
  (let ((tweet (chirp-test--sample-article-tweet-with-image))
        (chirp-show-avatars nil))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                ((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list (list tweet) nil (plist-get tweet :id))))
      (let ((rendered (buffer-string)))
        (should (string-match-p "First paragraph\\." rendered))
        (should (string-match-p "Second paragraph\\." rendered))
        (should (string-match-p "\\[image\\]" rendered))
        (should-not (string-match-p "!\\[Cover\\]" rendered))))))

(ert-deftest chirp-render-media-post-keeps-two-inline-links-before-its-quote ()
  (let* ((raw '((rest_id . "100")
                (legacy . ((full_text . "优惠 https://t.co/deals\n\nVPS https://t.co/vps https://t.co/photo https://t.co/quote")
                           (entities . ((urls . (((url . "https://t.co/vps") (display_url . "vps.ding.one")
                                                  (expanded_url . "https://vps.ding.one/"))
                                                 ((url . "https://t.co/deals") (display_url . "bfdeals.here")
                                                  (expanded_url . "https://bfdeals.here/"))))))
                           (extended_entities . ((media . (((type . "photo") (url . "https://t.co/photo")
                                                            (media_url_https . "https://pbs.twimg.com/media/1"))))))
                           (quoted_status_permalink . ((url . "https://t.co/quote")
                                                       (expanded . "https://x.com/dingyi/status/99")))))
                (quoted_status_result . ((result . ((rest_id . "99")
                                                    (legacy . ((full_text . "Quoted video")))))))))
         (tweet (chirp-normalize-tweet raw))
         (chirp-show-tweet-media nil))
    (with-temp-buffer
      (chirp-render-insert-tweet tweet)
      (goto-char (point-min))
      (search-forward "优惠 bfdeals.here\n\nVPS vps.ding.one")
      (should (equal (get-text-property (1- (point)) 'chirp-link-url) "https://vps.ding.one/"))
      (search-forward "[image]")
      (search-forward "Quoted video")
      (goto-char (point-min))
      (should (= (how-many "bfdeals.here") 1))
      (should (= (how-many "vps.ding.one") 1))
      (should-not (search-forward "t.co/" nil t)))))

(ert-deftest chirp-render-shows-the-card-selected-by-x ()
  (let* ((raw '((rest_id . "125")
                (note_tweet . ((text . "First https://t.co/a and second https://t.co/b")
                               (entity_set . ((urls . (((url . "https://t.co/a")
                                                        (expanded_url . "https://first.example/"))
                                                       ((url . "https://t.co/b")
                                                        (expanded_url . "https://v.ps/cloud"))))))))
                (card . ((legacy . ((name . "summary") (url . "https://t.co/b")
                                    (binding_values . (((key . "title")
                                                        (value . ((string_value . "Cloud KVM VPS"))))))))))))
         (tweet (chirp-normalize-tweet raw)))
    (dolist (limit '(0 1 2))
      (let ((chirp-link-card-max-per-tweet limit))
        (with-temp-buffer
          (chirp-render-insert-tweet tweet)
          (goto-char (point-min))
          (search-forward "First https://first.example/ and second")
          (if (zerop limit)
              (progn (search-forward " https://v.ps/cloud")
                     (should-not (search-forward "Cloud KVM VPS" nil t)))
            (search-forward "\nCloud KVM VPS\n↗ v.ps")
            (should (equal (get-text-property (1- (point)) 'chirp-link-url) "https://v.ps/cloud"))
            (should-not (string-search "https://v.ps/cloud" (buffer-string)))))))))

(ert-deftest chirp-render-link-preview-slices-open-the-page ()
  (let* ((github "https://github.com/example/project")
         (page "https://example.org/story")
         (tweet (list :kind 'tweet :id "1" :link-card (list :url github :image-url "repo-cover")
                      :quoted-tweet (list :kind 'tweet :id "2"
                                          :link-card (list :url page :image-url "cover"))))
         opened)
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-thumbnail-image) (lambda (_) '(image :type png)))
                ((symbol-function 'image-size) (lambda (&rest _) '(160 . 60)))
                ((symbol-function 'chirp-render--thumbnail-row-metrics) (lambda (&rest _) '(20 . 75)))
                ((symbol-function 'chirp-render--media-grid-max-width)
                 (lambda (prefix _) (if (and prefix (> (string-width prefix) 2)) 120 200)))
                ((symbol-function 'browse-url) (lambda (url &rest _) (push url opened))))
        (let ((inhibit-read-only t)) (chirp-render-insert-tweet tweet))
        (let ((slices (chirp-test--slice-displays)))
          (cl-loop for slice in slices
                   for index from 0
                   for final-p = (or (= index 2) (= index 5))
                   do (goto-char (car slice))
                   do (let ((quoted (equal (get-text-property (point) 'chirp-link-url) page)))
                        (should (bolp))
                        (should (equal (get-text-property (point) 'line-prefix)
                                       (if quoted "▎ ▎ " "▎ ")))
                        (should (equal (nth 3 (cadr slice)) (if quoted 120 1.0)))
                        (if final-p
                            (progn
                              (should-not (get-text-property (line-end-position) 'line-spacing))
                              (should (equal (get-text-property (line-end-position) 'line-height)
                                             `((nil . 1.0)
                                               (nil . ,(+ 1.0 chirp-render-media-line-spacing))))))
                          (should (eq (get-text-property (line-end-position) 'line-height) t)))
                        (should (eq (get-text-property (point) 'pointer) 'hand))
                        (call-interactively (key-binding (kbd "RET"))))))
        (should (equal (nreverse opened) (list github github github page page page)))))))

(ert-deftest chirp-render-metric-string-uses-action-specific-active-faces ()
  "Liked, bookmarked, and retweeted metrics should use distinct active faces."
  (should (eq (get-text-property 0 'face
                                 (chirp-render--metric-string 'like 12 t))
              'chirp-liked-metric-face))
  (should (eq (get-text-property 0 'face
                                 (chirp-render--metric-string 'bookmark 3 t))
              'chirp-bookmarked-metric-face))
  (should (eq (get-text-property 0 'face
                                 (chirp-render--metric-string 'retweet 5 t))
              'chirp-retweeted-metric-face))
  (should (eq (get-text-property 0 'face
                                 (chirp-render--metric-string 'reply 1 nil))
              'chirp-tweet-action-face))
  (should (eq (get-text-property 0 'face
                                 (chirp-render--metric-string 'view 99 nil))
              'chirp-meta-face)))

(ert-deftest chirp-render-insert-tweet-marks-mouse-action-metrics ()
  "Clickable tweet action buttons should be visually and structurally separated from views."
  (let ((tweet '(:kind tweet
                 :id "mouse-1"
                 :text "Clickable actions"
                 :author-name "Alice"
                 :author-handle "alice"
                 :reply-count 1
                 :retweet-count 2
                 :like-count 3
                 :quote-count 4
                 :bookmark-count 5
                 :view-count 6
                 :retweeted-p t
                 :liked-p t
                 :bookmarked-p t)))
    (with-temp-buffer
      (chirp-view-mode)
      (let ((inhibit-read-only t))
        (chirp-render-insert-tweet tweet))
      (let (actions action-line view-line)
        (goto-char (point-min))
        (while (< (point) (point-max))
          (when-let* ((action (get-text-property (point) 'chirp-tweet-action)))
            (push (list action
                        (point)
                        (get-text-property (point) 'face)
                        (get-text-property (point) 'mouse-face)
                        (get-text-property (point) 'pointer)
                        (get-text-property (point) 'help-echo)
                        (get-text-property (point) 'chirp-entry-item))
                  actions))
          (goto-char
           (or (next-single-property-change
                (point) 'chirp-tweet-action nil (point-max))
               (point-max))))
        (setq actions (nreverse actions))
        (should (equal (mapcar #'car actions)
                       '(reply retweet like quote bookmark)))
        (dolist (action-data actions)
          (pcase-let ((`(,action ,position ,face ,mouse-face ,pointer ,help
                                  ,entry)
                       action-data))
            (should (eq face
                        (pcase action
                          ((or 'reply 'quote) 'chirp-tweet-action-face)
                          ('retweet 'chirp-retweeted-metric-face)
                          ('like 'chirp-liked-metric-face)
                          ('bookmark 'chirp-bookmarked-metric-face))))
            (should (eq mouse-face 'highlight))
            (should (eq pointer 'hand))
            (should (string-match-p "\\`Mouse-1:" help))
            (goto-char position)
            (setq action-line (line-number-at-pos))
            (should (eq (key-binding (kbd "RET"))
                        #'chirp-open-at-point))
            (should (equal entry tweet))))
        (goto-char (point-min))
        (search-forward (chirp-render--metric-string 'view 6))
        (setq view-line (line-number-at-pos))
        (should-not (= view-line action-line))
        (should (eq (get-text-property (1- (point)) 'face) 'chirp-meta-face))
        (should-not (get-text-property (1- (point)) 'chirp-tweet-action))
        (should-not (get-text-property (1- (point)) 'pointer))
        (should buffer-read-only)))))

(ert-deftest chirp-render-insert-tweet-renders-quoted-tweet-preview ()
  "Tweet rendering should show quoted tweet text instead of just its link."
  (let ((tweet (chirp-test--sample-quoted-tweet)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (let ((rendered (buffer-string)))
        (should (string-match-p "Bob @bob" rendered))
        (should (string-match-p "Quoted body text" rendered))
        (should-not (string-match-p "https://x\\.com/bob/status/456" rendered)))
      (goto-char (point-min))
      (search-forward "Bob @bob")
      (should (eq (get-text-property (1- (point)) 'pointer) 'hand))
      (search-forward "Quoted body")
      (should-not (get-text-property (point) 'pointer))
      (should (equal (chirp-entry-url-at-point) "https://x.com/bob/status/456"))
      (should (equal (plist-get (chirp-entry-at-point) :id) "456")))))

(ert-deftest chirp-render-thread-reply-highlights-reply-handle ()
  "Thread reply context should highlight only the target handle."
  (let ((tweet '(:kind tweet
                 :id "reply-1"
                 :text "Reply body"
                 :reply-to-handle "bob"
                 :author-name "Alice"
                 :author-handle "alice")))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image)
                 (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list (list tweet) nil "focus")))
      (goto-char (point-min))
      (search-forward "replying to ")
      (should (eq (get-text-property (match-beginning 0) 'face)
                  'chirp-thread-reply-context-face))
      (search-forward "@bob")
      (should (eq (get-text-property (match-beginning 0) 'face)
                  'chirp-handle-face)))))

(ert-deftest chirp-render-insert-tweet-highlights-quoted-tweet-block ()
  "Quoted tweet previews should carry a distinct block face."
  (let ((tweet (chirp-test--sample-quoted-tweet)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (goto-char (point-min))
      (search-forward "Bob @bob")
      (should (chirp-test--face-member-p
               'chirp-quoted-tweet-block-face
               (get-text-property (match-beginning 0) 'face)))
      (goto-char (point-min))
      (search-forward "Quoted body text")
      (should (chirp-test--face-member-p
               'chirp-quoted-tweet-block-face
               (get-text-property (match-beginning 0) 'face))))))

(ert-deftest chirp-render-quoted-tweet-lines-use-wrap-prefix ()
  "Quoted tweet body lines should keep the quote indent on visual wraps."
  (let ((tweet (chirp-test--sample-quoted-tweet)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (goto-char (point-min))
      (search-forward "Quoted body text")
        (let* ((needle "Quoted body text")
               (pos (- (point) (length needle)))
               (wrap-prefix (get-text-property pos 'wrap-prefix)))
          (should (stringp wrap-prefix))
        (should (string-match-p "^▎ " wrap-prefix))))))

(ert-deftest chirp-render-thumbnail-slices-cover-an-integer-pixel-canvas ()
  "Thumbnail slices should cover a copied one-to-one pixel canvas exactly."
  (let ((source '(image :type png :file "/tmp/fake.png")))
    (cl-letf (((symbol-function 'image-size)
               (lambda (&rest _args) '(64 . 45))))
      (let* ((cell (chirp-render--thumbnail-cell source '(20 . 80)))
             (slices (plist-get cell :rows)))
        (should (= (plist-get cell :width) 85))
        (should (= (length slices) 3))
        (cl-loop for slice in slices
                 for offset in '(0 20 40)
                 for display = (get-text-property 0 'display slice)
                 for image = (cadr display)
                 do (should (equal (car display)
                                   `(slice 0 ,offset 1.0 20)))
                 do (should (= (plist-get (cdr image) :width) 85))
                 do (should (= (plist-get (cdr image) :height) 60))
                 do (should (= (plist-get (cdr image) :scale) 1.0))
                 do (should (= (plist-get (cdr image) :ascent) 80))
                 do (should (eq (get-text-property 0 'line-height slice) t)))
        (should (equal source
                       '(image :type png :file "/tmp/fake.png")))))))

(ert-deftest chirp-render-quoted-tweet-media-uses-gapless-image-slices ()
  "Quoted tweet media should repeat its indent across gapless image slices."
  (let ((tweet (chirp-test--sample-quoted-tweet-with-media))
        (chirp-show-avatars nil)
        (fake-image '(image :type png :file "/tmp/fake.png")))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                ((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) fake-image))
                ((symbol-function 'chirp-media-thumbnail-placeholder-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-render--thumbnail-row-metrics)
                 (lambda (&rest _args) '(24 . 75)))
                ((symbol-function 'image-size)
                 (lambda (&rest _args) '(64 . 96))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (let ((slices (chirp-test--slice-displays)))
        (should (eq line-spacing 0))
        (should (= (length slices) 4))
        (should (equal
                 (mapcar (lambda (item) (nth 2 (car (cdr item)))) slices)
                 '(0 24 48 72)))
        (cl-loop for (position . display) in slices
                 for finalp = (= position (caar (last slices)))
                 do (should (equal (get-text-property position 'line-prefix) "▎ "))
                 do (should (= (plist-get (cdr (cadr display)) :height) 96))
                 do (should (= (plist-get (cdr (cadr display)) :ascent) 75))
                 do (should (plist-get
                             (get-text-property position 'chirp-media-item)
                             :url))
                 do (unless finalp
                      (save-excursion
                        (goto-char position)
                        (should (eq (char-after (line-end-position)) ?\n))
                        (should (eq (get-text-property
                                     (line-end-position) 'line-height)
                                    t)))))))))

(ert-deftest chirp-render-video-placeholder-cover-is-sliced ()
  "Video placeholders should use the same sliced cover path as photos."
  (let ((media '(:type "video" :url "https://example.com/video.mp4"))
        (placeholder '(image :type svg :data "video-cover")))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                ((symbol-function 'chirp-media-thumbnail-image)
                 (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-placeholder-image)
                 (lambda (&rest _args) placeholder))
                ((symbol-function 'chirp-render--thumbnail-row-metrics)
                 (lambda (&rest _args) '(20 . 75)))
                ((symbol-function 'image-size)
                 (lambda (&rest _args) '(80 . 45))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-media-strip (list media))))
      (let ((slices (chirp-test--slice-displays)))
        (should (= (length slices) 3))
        (dolist (item slices)
          (should (equal (get-text-property (car item) 'chirp-media-item)
                         media)))))))

(ert-deftest chirp-render-sliced-media-grid-reserves-shorter-image-column ()
  "Later slice rows should keep shorter images from shifting the media grid."
  (let ((media-list '((:type "photo" :url "short")
                      (:type "photo" :url "tall"))))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                ((symbol-function 'chirp-media-thumbnail-image)
                 (lambda (media)
                   `(image :type png :file ,(plist-get media :url))))
                ((symbol-function 'chirp-media-thumbnail-placeholder-image)
                 (lambda (&rest _args) nil))
                ((symbol-function 'chirp-render--thumbnail-row-metrics)
                 (lambda (&rest _args) '(20 . 75)))
                ((symbol-function 'image-size)
                 (lambda (image &rest _args)
                   (if (equal (plist-get (cdr image) :file) "short")
                       '(40 . 40)
                     '(40 . 60)))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-media-strip media-list)))
      (goto-char (point-min))
      (forward-line 2)
      (should (equal (get-text-property (point) 'display)
                     '(space :width (40))))
      (should (= (get-text-property (point) 'chirp-media-index) 0))
      (forward-char 1)
      (should (equal (get-text-property (point) 'display)
                     `(space :width (,chirp-render--media-grid-gap))))
      (should-not (get-text-property (point) 'chirp-media-item))
      (forward-char 1)
      (should (eq (car-safe (car-safe (get-text-property (point) 'display)))
                  'slice))
      (should (= (get-text-property (point) 'chirp-media-index) 1)))))

(ert-deftest chirp-open-at-point-opens-profile-from-avatar-and-handle ()
  (with-temp-buffer
    (chirp-view-mode)
    (let ((chirp-show-avatars t) (inhibit-read-only t) opened)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) #'ignore)
                ((symbol-function 'chirp-profile-open)
                 (lambda (handle &rest _) (push handle opened)))
                ((symbol-function 'chirp-thread-open) #'ert-fail))
        (chirp-render-insert-tweet '(:kind tweet :id "1" :author-handle "alice"))
        (goto-char (point-min))
        (call-interactively (key-binding (kbd "RET")))
        (search-forward "@alice")
        (goto-char (match-beginning 0))
        (call-interactively (key-binding (kbd "RET")))
        (should (equal opened '("alice" "alice")))))))

(ert-deftest chirp-render-user-summaries-align-details-with-the-author ()
  "Profile and user-list details use display gutters, including wrapped lines."
  (let ((user '(:kind user :name "Alice" :handle "alice"
                :bio "From China\nwechat: alice00" :viewer-following-p t
                :following 12 :followers 34 :posts 56 :joined "2026-11-01"
                :profile-url "https://x.com/alice"))
        (chirp-avatar-size 23))
    (dolist (mode '(avatars hidden terminal))
      (let* ((chirp-show-avatars (not (eq mode 'hidden)))
             (prefix (when (eq mode 'avatars)
                       (concat (propertize " " 'display '(space :width (23))) " "))))
        (with-temp-buffer
          (cl-letf (((symbol-function 'display-images-p)
                     (lambda (&rest _) (not (eq mode 'terminal))))
                    ((symbol-function 'chirp-media-avatar-image) #'ignore))
            (chirp-render-insert-user-summary user)
            (chirp-render-insert-profile-view-strip 'posts '(posts replies)))
          (should-not (get-text-property (point-min) 'line-prefix))
          (should (equal-including-properties
                   (get-text-property (point-min) 'wrap-prefix) prefix))
          (dolist (label '("From China" "wechat:" "Following\n" "Following 12"
                           "Posts 56" "https://x.com/alice"))
            (goto-char (point-min))
            (search-forward label)
            (goto-char (match-beginning 0))
            ;; No leading buffer characters can be entered before the text.
            (should (bolp))
            (should (equal-including-properties (get-text-property (point) 'line-prefix)
                                                prefix))
            (should (equal-including-properties (get-text-property (point) 'wrap-prefix)
                                                prefix)))
          (goto-char (point-min))
          (search-forward "Posts  Replies")
          (should-not (get-text-property (match-beginning 0) 'line-prefix)))))))

(ert-deftest chirp-render-insert-user-summary-marks-followers-and-following-regions ()
  "Profile summaries should expose clickable followers/following regions."
  (let ((user '(:kind user
                :name "Alice"
                :handle "alice"
                :followers 34
                :following 12
                :posts 56)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-user-summary user)))
      (let (following-line followers-line posts-line)
        (goto-char (point-min))
        (search-forward "Following 12")
        (setq following-line (line-number-at-pos))
        (should (eq (get-text-property (match-beginning 0) 'chirp-profile-list-kind)
                    'following))
        (should (equal (get-text-property (match-beginning 0) 'chirp-profile-list-handle)
                       "alice"))
        (should (eq (get-text-property (match-beginning 0) 'face)
                    'chirp-action-metric-face))
        (should (eq (get-text-property (match-beginning 0) 'mouse-face)
                    'highlight))
        (goto-char (point-min))
        (search-forward "Followers 34")
        (setq followers-line (line-number-at-pos))
        (should (eq (get-text-property (match-beginning 0) 'chirp-profile-list-kind)
                    'followers))
        (should (equal (get-text-property (match-beginning 0) 'chirp-profile-list-handle)
                       "alice"))
        (should (eq (get-text-property (match-beginning 0) 'face)
                    'chirp-action-metric-face))
        (goto-char (point-min))
        (search-forward "Posts 56")
        (setq posts-line (line-number-at-pos))
        (should (= following-line followers-line))
        (should-not (= posts-line following-line))
        (should (eq (get-text-property (match-beginning 0) 'face)
                    'chirp-meta-face))
        (should-not (get-text-property (match-beginning 0) 'chirp-profile-list-kind))))))

(ert-deftest chirp-render-insert-user-summary-adds-follow-action-region ()
  "Profile summaries should expose a clickable follow-state action."
  (let ((user '(:kind user
                :name "Alice"
                :handle "alice"
                :followers 34
                :following 12
                :posts 56
                :viewer-followed-by-p t)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-user-summary user)))
      (goto-char (point-min))
      (search-forward "Follow back")
      (should (eq (get-text-property (match-beginning 0) 'chirp-profile-action)
                  'toggle-follow)))))

(ert-deftest chirp-open-at-point-opens-followers-list-from-profile-summary ()
  "RET on profile follower/following counts should open the matching list."
  (let ((user '(:kind user
                :name "Alice"
                :handle "alice"
                :followers 34
                :following 12
                :posts 56))
        opened-followers
        opened-following)
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-profile-followers)
                 (lambda (handle &optional _buffer)
                   (setq opened-followers handle)))
                ((symbol-function 'chirp-profile-following-users)
                 (lambda (handle &optional _buffer)
                   (setq opened-following handle))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-user-summary user))
        (goto-char (point-min))
        (search-forward "Followers 34")
        (goto-char (match-beginning 0))
        (chirp-open-at-point)
        (should (equal opened-followers "alice"))
        (goto-char (point-min))
        (search-forward "Following 12")
        (goto-char (match-beginning 0))
        (chirp-open-at-point)
        (should (equal opened-following "alice"))))))

(ert-deftest chirp-open-at-point-toggles-follow-from-profile-summary ()
  "RET on the profile follow button should toggle follow state."
  (let ((user '(:kind user
                :name "Alice"
                :handle "alice"
                :followers 34
                :following 12
                :posts 56
                :viewer-following-p t))
        toggled)
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-toggle-follow-user-at-point)
                 (lambda ()
                   (setq toggled t))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-user-summary user))
        (goto-char (point-min))
        (search-forward "Following")
        (goto-char (match-beginning 0))
        (chirp-open-at-point)
        (should toggled)))))

(ert-deftest chirp-open-at-point-opens-profile-post-thread-in-composite-profile-buffer ()
  "RET on a recent post inside a profile buffer should open the tweet thread."
  (let ((user '(:kind user
                :name "Alice"
                :handle "alice"
                :followers 34
                :following 12
                :posts 56))
        (tweet '(:kind tweet
                 :id "123"
                 :text "Hello world"
                 :author-name "Alice"
                 :author-handle "alice"
                 :reply-count 0
                 :retweet-count 0
                 :like-count 0
                 :quote-count 0
                 :bookmark-count 0
                 :view-count 0))
        opened-thread
        opened-profile)
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-thread-open)
                 (lambda (tweet-or-url &optional focus-id _buffer)
                   (setq opened-thread (list (plist-get tweet-or-url :id) focus-id))))
                ((symbol-function 'chirp-profile-open)
                 (lambda (handle &optional _buffer)
                   (setq opened-profile handle))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-user-summary user)
          (chirp-render-insert-tweet-list (list tweet)))
        (goto-char (point-min))
        (search-forward "Hello world")
        (goto-char (match-beginning 0))
        (chirp-open-at-point)
        (should (equal opened-thread '("123" "123")))
        (should-not opened-profile)))))

(ert-deftest chirp-open-at-point-uses-thread-for-profile-owned-post-author-region ()
  "RET on the current profile owner's post avatar/name should open thread, not reopen profile."
  (let ((tweet '(:kind tweet
                 :id "123"
                 :text "Hello world"
                 :author-name "Alice"
                 :author-handle "alice"
                 :reply-count 0
                 :retweet-count 0
                 :like-count 0
                 :quote-count 0
                 :bookmark-count 0
                 :view-count 0))
        opened-thread
        opened-profile)
    (with-temp-buffer
      (chirp-view-mode)
      (setq-local chirp--profile-handle "alice")
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-thread-open)
                 (lambda (tweet-or-url &optional focus-id _buffer)
                   (setq opened-thread (list (plist-get tweet-or-url :id) focus-id))))
                ((symbol-function 'chirp-profile-open)
                 (lambda (handle &optional _buffer)
                   (setq opened-profile handle))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet))
        (goto-char (point-min))
        (search-forward "@alice")
        (goto-char (match-beginning 0))
        (chirp-open-at-point)
        (should (equal opened-thread '("123" "123")))
        (should-not opened-profile)))))

(ert-deftest chirp-entry-navigation-can-disable-wraparound ()
  "List-style buffers should be able to stop at the ends instead of wrapping."
  (let ((tweets (list
                 '(:kind tweet :id "100" :text "First" :author-name "Alice" :author-handle "alice"
                   :reply-count 0 :retweet-count 0 :like-count 0 :quote-count 0 :bookmark-count 0 :view-count 0)
                 '(:kind tweet :id "101" :text "Second" :author-name "Bob" :author-handle "bob"
                   :reply-count 0 :retweet-count 0 :like-count 0 :quote-count 0 :bookmark-count 0 :view-count 0))))
    (with-temp-buffer
      (chirp-view-mode)
      (setq-local chirp--entry-wrap-navigation nil)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list tweets)))
      (goto-char (point-min))
      (search-forward "Second")
      (goto-char (match-beginning 0))
      (should-error (chirp-next-entry) :type 'user-error)
      (goto-char (point-min))
      (search-forward "First")
      (goto-char (match-beginning 0))
      (should-error (chirp-previous-entry) :type 'user-error))))

(ert-deftest chirp-enrich-quoted-tweets-upgrades-preview-and-prefetches-media ()
  "Enriched quotes and their media belong to the account that fetched them."
  (with-temp-buffer
    (chirp-view-mode)
    (setq chirp-view-session 'reader)
    (let ((chirp-quoted-tweet-cache (make-hash-table :test #'equal))
          (tweet (chirp-test--sample-quoted-tweet))
          (account 'reader)
          (preview '((quotedTweet . ((id . "456") (text . "Preview")))))
          (photo '(:url "https://example.com/quoted.jpg"))
          rerendered prefetched)
      (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () account))
                ((symbol-function 'chirp-backend-tweet)
                 (lambda (id ok &optional _err)
                   (funcall ok (list :id id :media (list photo)) nil)))
                ((symbol-function 'chirp-request-rerender)
                 (lambda (target _delay id) (setq rerendered (list target id))))
                ((symbol-function 'chirp-media-prefetch-tweet)
                 (lambda (quoted _buffer) (setq prefetched (plist-get quoted :media)))))
        (chirp-enrich-quoted-tweets (list tweet) (current-buffer))
        (should (equal rerendered (list (current-buffer) "456")))
        (should (equal prefetched (list photo)))
        (should (plist-get (plist-get tweet :quoted-tweet) :chirp-enriched-p))
        (should (equal (plist-get (chirp-normalize-quoted-tweet preview) :media) (list photo)))
        (setq account 'other)
        (should-not (plist-get (chirp-normalize-quoted-tweet preview) :media))))))

(ert-deftest chirp-entry-navigation-jumps-between-top-level-tweets ()
  "Entry navigation should move between top-level tweets from nested regions."
  (let ((tweet-a (chirp-test--sample-quoted-tweet))
        (tweet-b (chirp-test--sample-article-tweet)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet-a)
          (chirp-render-insert-tweet tweet-b)))
      (goto-char (point-min))
      (search-forward "Bob @bob")
      (chirp-next-entry)
      (should (equal (plist-get (chirp-entry-at-point) :id) "123"))
      (search-forward "First paragraph")
      (chirp-previous-entry)
      (should (equal (plist-get (chirp-entry-at-point) :id) "999")))))

(ert-deftest chirp-thread-article-fetch-needed-for-link-only-or-preview-tweets ()
  "Thread views should enrich article-like tweets when body text is missing."
  (should (chirp-thread--article-fetch-needed-p
           (chirp-normalize-tweet
            '((rest_id . "123") (text . "https://t.co/article")
              (urls . ("https://x.com/i/article/123"))))))
  (should (chirp-thread--article-fetch-needed-p
           '(:id "123"
             :text "Read this"
             :article-title "Longform title")))
  (should-not (chirp-thread--article-fetch-needed-p
               '(:id "123"
                 :text "Read this"
                 :article-title "Article" :article-text "Full article body.")))
  (should (chirp-thread--article-fetch-needed-p
           '(:id "123" :article-url "https://x.com/i/article/12" :article-text "Cached plain text"))))

(ert-deftest chirp-render-click-targets-respect-text-and-handle-boundaries ()
  (with-temp-buffer
    (chirp-render-insert-tweet
     '(:kind tweet :id "123" :text "感谢@alice分享 #中文 mail@host.test" :like-count 999950))
    (goto-char (point-min))
    (search-forward "感谢")
    (should-not (get-text-property (- (point) 2) 'pointer))
    (should (equal (get-text-property (point) 'chirp-mention) "@alice"))
    (search-forward "alice")
    (should-not (get-text-property (point) 'pointer))
    (search-forward "中文")
    (should (equal (get-text-property (1- (point)) 'chirp-hashtag) "#中文"))
    (search-forward "@host")
    (should-not (get-text-property (1- (point)) 'chirp-mention))
    (search-forward "1M")
    (should (string-match-p "999950" (get-text-property (1- (point)) 'help-echo)))))

(ert-deftest chirp-render-native-article-keeps-link-and-style-ranges ()
  (let* ((label "ref [a] \\ path")
         (url "https://example.org/(one)?q=%29")
         (block `((type . "unstyled") (text . ,(concat "🌿 " label))
                  (entityRanges . (((offset . 2) (length . ,(length label)) (key . 0))))
                  (inlineStyleRanges . (((offset . 2) (length . 3) (style . "Bold"))
                                        ((offset . 2) (length . 1) (style . "Italic"))))))
         (state `((blocks . (,block))
                  (entityMap . (("0" (type . "LINK") (data (url . ,url)))))))
         (tweet (chirp-normalize-tweet
                 `((id . "99") (article (article_results
                                         (result (title . "A &amp;amp; B")
                                                 (content_state . ,state))))))))
    (with-temp-buffer
      (chirp-render-insert-tweet-list (list tweet) nil "99")
      (goto-char (point-min))
      (search-forward "A &amp; B")
      (search-forward label)
      (let ((beg (- (point) (length label))))
        (should (equal (get-text-property beg 'chirp-link-url) url))
        (should (equal (get-text-property (1- (point)) 'chirp-link-url) url))
        (should (memq 'bold (get-text-property beg 'face)))
        (should (memq 'italic (get-text-property beg 'face)))
        (should-not (get-text-property (1- beg) 'chirp-link-url))))))

(ert-deftest chirp-render-article-markdown-tables-refit-and-code-stays-literal ()
  (let* ((md (string-join '("~~~~markdown" "  **literal**" "" "| a | b |"
                            "| --- | --- |" "~~~~" "" "| Name | Description |"
                            "| :--- | --- |" "| **中** | left\\|right |" "| A |"
                            "B" "| C | [Link](https://example.org/a(b(c))) | extra |"
                            "# Next" "Open [Wiki](https://example.org/a\\(b\\)).") "\n"))
         (tweet (chirp-normalize-tweet
                 `((id . "99") (article (article_results
                                         (result (title . "Sample") (content_state
                                                                     (blocks . (((type . "atomic") (entityRanges . (((key . 0)))))))
                                                                     (entityMap . (("0" (type . "MARKDOWN") (data (markdown . ,md)))))))))))))
    (dolist (example (list (cons 70 tweet) (cons 16 tweet)
                           (cons 16 (list :kind 'tweet :id "99" :article-text md))))
      (with-temp-buffer
        (let ((chirp-render--layout-width (car example)))
          (cl-letf (((symbol-function 'chirp-render--media-grid-max-width)
                     (lambda (&rest _) nil)))
            (chirp-render-insert-tweet-list (list (cdr example)) nil "99")))
        (goto-char (point-min))
        (search-forward "  **literal**\n\n| a | b |\n| --- | --- |")
        (should (eq (get-text-property (1- (point)) 'face) 'fixed-pitch))
        (search-forward "Name │ ")
        (beginning-of-line)
        (let (first-column column)
          (while (and (not (eobp)) (not (looking-at-p "Next$")))
            (let ((line (buffer-substring (point) (line-end-position))))
              (should (< (string-width line) (car example)))
              (unless (string-search "┼" line)
                (should (= (cl-count ?│ line) 1))
                (let ((cells (split-string line "│")))
                  (push (string-trim (car cells)) first-column)
                  (push (string-trim (cadr cells)) column)))
              (when-let* ((i (string-search "中" line)))
                (should (memq 'bold (get-text-property i 'face line)))))
            (forward-line 1))
          (should (looking-at-p "Next$"))
          (should (equal (string-join (nreverse first-column)) "Name中ABC"))
          (should (equal (string-join (nreverse column)) "Descriptionleft|rightLink"))
          (search-backward "Link")
          (cl-letf (((symbol-function 'browse-url) #'identity))
            (should (equal (chirp-open-at-point) "https://example.org/a(b(c))"))
            (search-forward "Open Wiki.")
            (backward-char 2)
            (should (equal (chirp-open-at-point) "https://example.org/a(b)"))))))))

(ert-deftest chirp-render-wide-article-table-in-narrow-windows ()
  "Keep each value and its heading readable at compact and stacked widths."
  (let* ((headers (cl-loop for i below 10 collect (format "H%d" i)))
         (values (cl-loop for i below 10 collect (format "V%d" i)))
         (article (mapconcat (lambda (row) (string-join row "|"))
                             (list headers (make-list 10 "---") values) "\n")))
    (dolist (width '(40 15))
      (with-temp-buffer
        (let ((chirp-render--layout-width width))
          (chirp-render-insert-tweet-list (list (list :id "99" :article-text article)) nil "99"))
        (goto-char (point-min))
        (search-forward "H0")
        (beginning-of-line)
        (if (= width 40)
            (dolist (row (list headers nil values))
              (let ((line (buffer-substring-no-properties (point) (line-end-position))))
                (should (< (string-width line) width))
                (when row (should (equal (split-string line "│") row))))
              (forward-line 1))
          (cl-loop for header in headers for value in values do
                   (should (equal (buffer-substring-no-properties (point) (line-end-position))
                                  (concat header " " value)))
                   (forward-line 1)))))))

(ert-deftest chirp-render-social-and-reply-handles-are-clickable ()
  "Retweeted-by and thread replying-to handles should open profiles."
  (let ((retweeted (chirp-test--sample-retweeted-tweet))
        (reply '(:kind tweet
                 :id "reply-2"
                 :text "Hello"
                 :reply-to-handle "bob"
                 :author-name "Alice"
                 :author-handle "alice")))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet retweeted)
          (chirp-render-insert-tweet-list (list reply) nil "focus")))
      (goto-char (point-min))
      (search-forward "@dotey")
      (should (equal (get-text-property (1- (point)) 'chirp-mention) "@dotey"))
      (should (eq (get-text-property (1- (point)) 'pointer) 'hand))
      (search-forward "replying to @bob")
      (should (equal (get-text-property (1- (point)) 'chirp-mention) "@bob"))
      (should (eq (get-text-property (1- (point)) 'pointer) 'hand)))))

(ert-deftest chirp-view-current-entry-overlay-tracks-active-entry ()
  "Active entry highlighting follows point after a view is redrawn."
  (let ((tweets (list
                 '(:kind tweet :id "100" :text "First" :author-name "Alice" :author-handle "alice"
                   :reply-count 0 :retweet-count 0 :like-count 0 :quote-count 0 :bookmark-count 0 :view-count 0)
                 '(:kind tweet :id "101" :text "Second" :author-name "Bob" :author-handle "bob"
                   :reply-count 0 :retweet-count 0 :like-count 0 :quote-count 0 :bookmark-count 0 :view-count 0))))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list tweets)))
      (goto-char (point-min))
      (chirp--update-current-entry-overlay)
      (should (overlayp chirp--current-entry-overlay))
      (should (overlay-buffer chirp--current-entry-overlay))
      (should (string-match-p "Alice"
                              (buffer-substring-no-properties
                               (overlay-start chirp--current-entry-overlay)
                               (overlay-end chirp--current-entry-overlay))))
      (let ((old chirp--current-entry-overlay))
        (chirp-render-into-buffer (current-buffer) "Test" nil
                                  (lambda () (chirp-render-insert-tweet-list tweets)))
        (should-not (overlay-buffer old)))
      (goto-char (chirp-entry-position-by-id "101"))
      (chirp--update-current-entry-overlay)
      (should (equal (overlay-start chirp--current-entry-overlay) (point))))))

(ert-deftest chirp-render-sliced-media-grid-stays-single-row-with-overflow-badge ()
  "Overflowing media lists should stay on one row with a clickable `+N' badge."
  (let ((media-list (cl-loop for i below 5
                             collect (list :type "photo"
                                           :url (format "img-%d.jpg" i)))))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                ((symbol-function 'chirp-media-thumbnail-image)
                 (lambda (media)
                   `(image :type png :file ,(plist-get media :url))))
                ((symbol-function 'chirp-media-thumbnail-placeholder-image)
                 (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-overflow-badge-image)
                 (lambda (count width height)
                   `(image :type svg :data ,(format "+%d" count)
                           :width ,width :height ,height)))
                ((symbol-function 'chirp-render--thumbnail-row-metrics)
                 (lambda (&rest _args) '(20 . 75)))
                ((symbol-function 'chirp-render--media-grid-max-width)
                 (lambda (&rest _) 270))
                ((symbol-function 'image-size)
                 (lambda (image &rest _args)
                   (if (eq (plist-get (cdr image) :type) 'svg)
                       (cons (plist-get (cdr image) :width)
                             (plist-get (cdr image) :height))
                     '(100 . 40)))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-media-strip media-list)))
      (let ((lines (split-string (buffer-string) "\n")))
        ;; 2 visible thumbnails (100px each) + 1 `+3' badge (48px) + two 6px gaps = 260px <= 270px:
        ;; strictly ONE single 2-row band (5 chars per row: img, gap, img, gap, badge), ending with "\n\n".
        (should (equal (mapcar #'length lines) '(5 5 0 0))))
      (goto-char (point-min))
      ;; First cell targets index 0 with full 5-item media list.
      (should (= (get-text-property (point) 'chirp-media-index) 0))
      (should (= (length (get-text-property (point) 'chirp-media-list)) 5))
      ;; Overflow badge at column 4 targets the first hidden item (index 2) with full list.
      (forward-char 4)
      (should (= (get-text-property (point) 'chirp-media-index) 2))
      (should (= (length (get-text-property (point) 'chirp-media-list)) 5))
      (should (equal (plist-get (get-text-property (point) 'chirp-media-item) :url)
                     "img-2.jpg")))))

(ert-deftest chirp-render-background-media-stays-with-its-author ()
  "Measuring a thumbnail in another window must preserve the insertion point."
  (save-window-excursion
    (let ((other (split-window-right))
          (chirp-show-avatars nil)
          (chirp-show-tweet-media t))
      (with-temp-buffer
        (set-window-buffer other (current-buffer))
        (chirp-view-mode)
        (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                  ((symbol-function 'chirp-media-thumbnail-image) #'ignore))
          (let ((inhibit-read-only t))
            (chirp-render-insert-tweet-list
             '((:id "1" :author-name "First" :text "First body" :media ((:type "photo")))
               (:id "2" :author-name "Second" :text "Second body" :media ((:type "photo"))))))
          (goto-char (point-min))
          (dolist (label '("First body" "[image]" "Second body" "[image]"))
            (should (search-forward label nil t))))))))

(ert-deftest chirp-render-hidden-view-uses-its-own-row-height ()
  "A link opened from a zoomed source uses the target view's font."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (text-scale-set 2)
      (with-temp-buffer
        (chirp-view-mode)
        (cl-letf (((symbol-function 'display-graphic-p) #'ignore)
                  ((symbol-function 'display-multi-font-p) #'ignore)
                  ((symbol-function 'window-font-height)
                   (lambda (&rest _)
                     (ert-fail "Hidden view measured another window's font")))
                  ((symbol-function 'default-font-height)
                   (lambda () (if text-scale-mode 32 16))))
          (should (= (car (chirp-render--thumbnail-row-metrics)) 16)))))))

(ert-deftest chirp-render-media-reslices-on-buffer-zoom ()
  "Zoom changes slice heights and redraws preserve minor modes without re-running hooks."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((chirp-show-avatars nil) (chirp-show-tweet-media t)
             (hook-runs 0)
             (chirp-view-mode-hook
              (list (lambda () (cl-incf hook-runs) (text-scale-set 2))))
             (tweet '(:id "1" :text "Reading here" :media ((:type "photo") (:type "video")))))
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                  ((symbol-function 'display-images-p) (lambda (&rest _) t))
                  ((symbol-function 'window-body-width) (lambda (&rest _) 600))
                  ((symbol-function 'text-scale-min-amount) (lambda () -10))
                  ((symbol-function 'chirp-render--thumbnail-row-metrics)
                   (lambda (&rest _) (cons (+ 16 (* 4 text-scale-mode-amount)) 75)))
                  ((symbol-function 'chirp-media-thumbnail-image) (lambda (_) '(image :type png)))
                  ((symbol-function 'image-size) (lambda (&rest _) '(48 . 80))))
          (cl-flet ((draw () (chirp-render-insert-tweet tweet)))
            (chirp-render-into-buffer (current-buffer) "Following" #'ignore #'draw)
            (should (= hook-runs 1))
            (should (= text-scale-mode-amount 2))
            (visual-line-mode 1)
            (dolist (level '(1 -1 0))
              (text-scale-set level)
              (let* ((height (+ 16 (* 4 level)))
                     (slices (chirp-test--slice-displays)))
                (should (= (length slices) (* 2 (ceiling 80 height))))
                (dolist (slice slices) (should (= (nth 4 (cadr slice)) height))))
              (chirp-render-into-buffer (current-buffer) "Following" #'ignore #'draw)
              (should (= hook-runs 1))
              (should visual-line-mode)
              (should (= text-scale-mode-amount level)))))))))

(ert-deftest chirp-render-gallery-refits-on-window-changes ()
  "Refit overflowing slices in the resize hook, preserving nearby posts."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (chirp-view-mode)
      (let ((wide (selected-window)) (body-width (symbol-function 'window-body-width))
            (images 0) (chirp-media-strip-max-width 250)
            (chirp-show-avatars nil) (chirp-show-tweet-media t))
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                  ((symbol-function 'display-images-p) (lambda (&rest _) t))
                  ((symbol-function 'window-body-width)
                   (lambda (&optional window pixels)
                     (* (if pixels 8 1) (funcall body-width window))))
                  ((symbol-function 'chirp-render--thumbnail-row-metrics)
                   (lambda (&rest _) '(20 . 75)))
                  ((symbol-function 'chirp-media-thumbnail-image)
                   (lambda (_) (cl-incf images) '(image :type png)))
                  ((symbol-function 'image-size) (lambda (&rest _) '(72 . 40)))
                  ((symbol-function 'chirp-media-overflow-badge-image) #'ignore))
          (let ((inhibit-read-only t))
            (chirp-render-insert-tweet-list
             (list (list :id "gallery" :kind 'tweet :media (make-list 5 '(:type "photo")))
                   (list :id "single" :kind 'tweet :media '((:type "photo")))
                   '(:id "text" :kind tweet :text "Reader position"))))
          (search-backward "position")
          (let ((original (buffer-string)) (offset (point))
                (peer (split-window wide -45 'right)))
            (run-hooks 'window-configuration-change-hook)
            (should (string-match-p "[+]3" original))
            (should (= images 5))
            (window-resize peer -20 t)
            (run-hooks 'window-configuration-change-hook)
            (should (string-match-p "[+]4" (buffer-string)))
            (should (looking-at "position"))
            (should (= images 9))
            (window-resize peer -1 t)
            (run-hooks 'window-configuration-change-hook)
            (should (= images 9))
            (set-window-buffer peer (get-buffer-create "*scratch*"))
            (run-hooks 'window-configuration-change-hook)
            (should (= images 13))
            (should (equal (buffer-string) original))
            (should (= offset (point)))))))))

(ert-deftest chirp-render-gallery-badge-opens-first-hidden-image ()
  "Only whole thumbnails fit, including when the last image is narrower than a badge."
  (let ((media (list '(:type "photo" :width 100) '(:type "photo" :width 25)))
        (chirp-media-strip-max-width 200))
    (dolist (case '((400 2 nil) (131 2 nil) (130 0 "+2") (48 0 "+2") (40 0 "+2")))
      (pcase-let ((`(,room ,visible ,badge) case))
        (with-temp-buffer
          (chirp-view-mode)
          (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                    ((symbol-function 'chirp-media-thumbnail-image)
                     (lambda (item) (list 'image :width (plist-get item :width))))
                    ((symbol-function 'image-size) (lambda (img &rest _) (cons (plist-get (cdr img) :width) 40)))
                    ((symbol-function 'chirp-media-overflow-badge-image) #'ignore)
                    ((symbol-function 'chirp-render--thumbnail-row-metrics) (lambda (&rest _) '(20 . 75)))
                    ((symbol-function 'chirp-render--media-grid-max-width) (lambda (_) room)))
            (let ((inhibit-read-only t)) (chirp-render-insert-media-strip media)))
          (should (= (length (chirp-test--slice-displays)) (* 2 visible)))
          (when badge
            (goto-char (point-min))
            (should (looking-at (regexp-quote badge)))
            (cl-letf (((symbol-function 'chirp-media-open)
                       (lambda (items index &rest _) (should (eq items media)) (should (= index visible)))))
              (call-interactively (key-binding (kbd "RET"))))))))))

(ert-deftest chirp-render-insert-tweet-list-links-sibling-replies-across-pages ()
  "Appended sibling replies link to the original parent."
  (pcase-let* ((`(,parent ,reply1) (chirp-test--sample-adjacent-reply-tweets))
               (reply2 '(:kind tweet
                         :id "102"
                         :text "Sibling reply"
                         :reply-to-id "100"
                         :reply-to-handle "DingYi"
                         :conversation-id "100"
                         :author-name "Carol"
                         :author-handle "carol"
                         :reply-count 0 :retweet-count 0 :like-count 0
                         :quote-count 0 :bookmark-count 0 :view-count 0)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          ;; The nearer author matches the root, but the explicit parent is 100.
          (setq reply1 (plist-put reply1 :author-handle "dingyi"))
          (setq reply1 (plist-put reply1 :conversation-id "100"))
          (chirp-render-insert-tweet-list (list parent reply1))
          (chirp-render-insert-tweet-list (list reply2) reply1)))
      (goto-char (point-min))
      (should (search-forward "↳ replying to @dingyi above" nil t))
      (should (search-forward "↳ replying to @DingYi above" nil t))
      (should (equal (get-text-property (1- (point)) 'chirp-reply-parent-id) "100")))))

(ert-deftest chirp-render-pads-text-around-graphical-media ()
  "Graphical media blocks should add 0.25 line spacing against adjacent text."
  (let* ((fake-image '(image :type png :file "/tmp/fake.png"))
         (photo '((:type "photo" :url "https://example.com/photo.jpg")))
         (tweet `(:kind tweet :id "pad-1" :author-name "Phil" :author-handle "phil"
                  :text "Read https://example.com/post"
                  :media ,photo
                  :quoted-tweet (:kind tweet :id "pad-2" :author-name "Bob" :author-handle "bob"
                                 :text "Quoted caption" :media ,photo)))
         (card-tweet '(:kind tweet :id "pad-3" :author-name "Alice" :author-handle "alice"
                       :text "Link intro"
                       :link-card (:url "https://example.com/story"
                                   :title "Story headline"
                                   :image-url "https://example.com/card.jpg")))
         (article-tweet '(:kind tweet :id "pad-4" :author-name "Cara" :author-handle "cara"
                          :text "Article intro"
                          :article-title "Deep Dive"
                          :article-preview "Summary line"
                          :article-cover-url "https://example.com/cover.jpg")))
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
              ((symbol-function 'chirp-media-avatar-image) (lambda (&rest _) nil))
              ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _) fake-image))
              ((symbol-function 'chirp-media-thumbnail-placeholder-image) (lambda (&rest _) nil))
              ((symbol-function 'chirp-render--thumbnail-row-metrics) (lambda (&rest _) '(20 . 75)))
              ((symbol-function 'chirp-render--media-grid-max-width) (lambda (&rest _) 300))
              ((symbol-function 'image-size) (lambda (&rest _) '(80 . 40))))
      ;; Main tweet + quoted tweet media strips pad the preceding text newline,
      ;; and social context lines pad above a graphical author avatar.
      (with-temp-buffer
        (chirp-view-mode)
        (let ((inhibit-read-only t)
              (chirp-show-avatars t))
          (chirp-render-insert-tweet
           (append '(:retweeted-by "reposter") tweet)))
        (goto-char (point-min))
        (should (search-forward "retweeted by @reposter" nil t))
        (should (equal (get-text-property (point) 'line-spacing)
                       chirp-render-media-line-spacing))
        (should (search-forward "Read https://example.com/post" nil t))
        (should (equal (get-text-property (point) 'line-spacing)
                       chirp-render-media-line-spacing))
        ;; Inside cards, spacing uses `line-height' so the left rail stays seamless.
        (should (search-forward "Quoted caption" nil t))
        (should-not (get-text-property (point) 'line-spacing))
        (should (equal (get-text-property (point) 'line-height)
                       `((nil . 1.0) (nil . ,(+ 1.0 chirp-render-media-line-spacing))))))
      ;; Link card and X Article covers pad both above and below without blank lines.
      (dolist (pair (list (cons card-tweet "Story headline")
                          (cons article-tweet "Deep Dive")))
        (with-temp-buffer
          (chirp-view-mode)
          (let ((inhibit-read-only t))
            (chirp-render-insert-tweet (car pair)))
          (let ((slices (chirp-test--slice-displays)))
            (should (= (length slices) 2))
            ;; Preceding text newline has card spacing before the first slice.
            (should (equal (get-text-property (1- (caar slices)) 'line-spacing)
                           chirp-render-card-line-spacing))
            ;; Interior slice keeps gapless line-height t.
            (goto-char (caar slices))
            (should (eq (get-text-property (line-end-position) 'line-height) t))
            ;; Last slice keeps breathing room inside `line-height' for a continuous rail.
            (goto-char (caadr slices))
            (should-not (get-text-property (line-end-position) 'line-spacing))
            (should (equal (get-text-property (line-end-position) 'line-height)
                           `((nil . 1.0) (nil . ,(+ 1.0 chirp-render-media-line-spacing)))))
            (forward-line 1)
            (should (looking-at-p (regexp-quote (cdr pair)))))))
      ;; An existing blank line before media is left untouched.
      (with-temp-buffer
        (chirp-view-mode)
        (let ((inhibit-read-only t))
          (insert "Paragraph\n\n")
          (chirp-render-insert-media-strip photo))
        (goto-char (point-min))
        (forward-line 1)
        (should-not (get-text-property (point) 'line-spacing)))
      ;; Non-like notification avatar strip pads above and below.
      (with-temp-buffer
        (chirp-view-mode)
        (let ((inhibit-read-only t)
              (chirp-show-avatars t))
          (insert "Reposted  1m\n")
          (chirp-render-insert-avatar-strip '((:handle "alice" :avatar-url "u")) ""))
        (goto-char (point-min))
        (should (equal (get-text-property (line-end-position) 'line-spacing)
                       chirp-render-media-line-spacing))
        (forward-line 1)
        (should (equal (get-text-property (line-end-position) 'line-spacing)
                       chirp-render-media-line-spacing))))
    ;; Terminal text placeholders do not add graphical line-spacing.
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) nil)))
      (with-temp-buffer
        (chirp-view-mode)
        (let ((inhibit-read-only t))
          (insert "Terminal caption\n")
          (chirp-render-insert-media-strip photo))
        (goto-char (point-min))
        (should-not (get-text-property (line-end-position) 'line-spacing))))))

(ert-deftest chirp-cache-put-evicts-fifo-supports-nil-and-sweeps ()
  "Bounded cache should evict oldest keys in FIFO order and handle nil values."
  (let ((table (make-hash-table :test #'equal)))
    (should-not (chirp-cache-put "k1" nil table 3))
    (should (equal (gethash "k1" table :missing) nil))
    ;; Updating an existing key must not duplicate queue entries or evict early.
    (chirp-cache-put "k1" 'updated table 3)
    (chirp-cache-put "k2" 2 table 3)
    (chirp-cache-put "k3" 3 table 3)
    (should (= (hash-table-count table) 3))
    (chirp-cache-put "k4" 4 table 3)
    (should (= (hash-table-count table) 3))
    (should (eq (gethash "k1" table :missing) :missing))
    (should (equal (gethash "k2" table) 2))
    (should (equal (gethash "k4" table) 4))
    ;; External clrhash and re-inserting same keys in reversed order must keep true FIFO.
    (clrhash table)
    (chirp-cache-put "k3" 30 table 2)
    (chirp-cache-put "k1" 10 table 2)
    (chirp-cache-put "k2" 20 table 2)
    (should (eq (gethash "k3" table :missing) :missing))
    (should (equal (gethash "k1" table) 10))
    (should (equal (gethash "k2" table) 20))
    ;; Sweeping removes matching keys without disturbing surviving ones,
    ;; and repeated insert+sweep cycles must not accumulate stale queue entries.
    (chirp-cache-sweep table (lambda (_k v) (= v 10)))
    (should (eq (gethash "k1" table :missing) :missing))
    (should (equal (gethash "k2" table) 20))
    (chirp-cache-put "k1" 11 table 2)
    (chirp-cache-put "k9" 99 table 2)
    (should (eq (gethash "k2" table :missing) :missing))
    (should (equal (gethash "k1" table) 11))
    (chirp-cache-clear table)
    (dotimes (i 200)
      (chirp-cache-put (format "tmp-%d" i) i table 512)
      (chirp-cache-sweep table (lambda (_k _v) t)))
    (should (= (hash-table-count table) 0))
    (should-not (gethash table chirp--cache-queues))
    ;; Queue compaction triggered during insert on a non-empty table must retain
    ;; the newly inserted key in FIFO order.
    (chirp-cache-put "anchor" 'a table 3)
    (dotimes (i 15)
      (let ((k (format "churn-%d" i)))
        (chirp-cache-put k i table 3)
        (remhash k table)))
    ;; This insert crosses the compaction threshold and must stay in FIFO order.
    (should (eq (chirp-cache-put "trigger" 'tr table 3) 'tr))
    (chirp-cache-put "newer" 'nw table 3)
    (chirp-cache-put "extra1" 'e1 table 3)
    (should (eq (gethash "anchor" table :missing) :missing))
    (chirp-cache-put "extra2" 'e2 table 3)
    (should (eq (gethash "trigger" table :missing) :missing))
    (should (eq (gethash "newer" table) 'nw))
    (should (eq (gethash "extra2" table) 'e2))))

(ert-deftest chirp-request-rerender-coalesces-idle-and-media-viewer-falls-back ()
  "Idle redraws should batch without resetting timers, and media viewers fall back."
  (let ((orig-run-at-time (symbol-function 'run-at-time))
        timed-calls idle-calls)
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'current-idle-time) (lambda () (seconds-to-time 2)))
                ((symbol-function 'run-at-time)
                 (lambda (secs _rep _fn &rest _)
                   (push secs timed-calls)
                   (funcall orig-run-at-time 60 nil #'ignore)))
                ((symbol-function 'run-with-idle-timer)
                 (lambda (secs _rep _fn &rest _)
                   (push secs idle-calls)
                   (funcall orig-run-at-time 60 nil #'ignore))))
        (chirp-request-rerender (current-buffer) 0.2 "a")
        (chirp-request-rerender (current-buffer) 0.2 "b")
        (should (= (length timed-calls) 1))
        (should (<= (car timed-calls) 0.1))
        (should-not idle-calls)
        (should (member "a" chirp--pending-redraw))
        (should (member "b" chirp--pending-redraw)))))
  ;; Media viewer buffers carry no `chirp-render--fit' properties and fall back.
  (let ((full-redraws 0))
    (with-temp-buffer
      (chirp-media-view-mode)
      (let ((inhibit-read-only t))
        (insert "Preview loading...\n"))
      (setq-local chirp--rerender-function (lambda () (cl-incf full-redraws)))
      (setq-local chirp--pending-redraw '("/tmp/photo.jpg"))
      (chirp--run-pending-redraw (current-buffer))
      (should (= full-redraws 1)))))

(ert-deftest chirp-render-upgraded-cards-and-thread-visuals ()
  "Quote, link, article, thread, and separator visuals should render structured cards."
  (let* ((chirp-show-avatars t)
         (chirp-show-tweet-media t)
         (chirp-show-entry-separators t)
         (avatar-sizes nil)
         (quote-post
          (chirp-test-make-tweet
           :id "10" :author-name "Alice" :author-handle "alice" :text "Take a look"
           :quoted-tweet
           (chirp-test-make-tweet
            :id "11" :author-name "Bob" :author-handle "bob"
            :author-avatar-url "https://pbs.twimg.com/profile_images/bob.jpg"
            :created-at "2026-12-01T12:00:00Z"
            :text "Quoted insight"
            :media '((:type "photo" :url "https://pbs.twimg.com/media/q.jpg")))))
         (link-post
          (chirp-test-make-tweet
           :id "20" :text "Read this"
           :link-card '(:url "https://example.org/post"
                        :title "Example Post"
                        :description "Summary line")))
         (article-post
          (chirp-test-make-tweet
           :id "30" :text "Article lead"
           :article-title "Deep Essay"
           :article-preview "Preview text"))
         (ancestor (chirp-test-make-tweet :id "1" :author-handle "root" :text "Root"))
         (focus (chirp-test-make-tweet :id "2" :author-handle "mid" :reply-to-id "1"
                                       :reply-to-handle "root" :text "Focused"))
         (reply (chirp-test-make-tweet :id "3" :author-handle "leaf" :reply-to-id "2"
                                       :reply-to-handle "mid" :text "Child reply")))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'display-images-p) (lambda (&rest _) t))
              ((symbol-function 'chirp-media-avatar-image)
               (lambda (_url &optional size)
                 (push size avatar-sizes)
                 '(image :type svg :data "<svg/>" :width 16 :height 16)))
              ((symbol-function 'chirp-media-thumbnail-image)
               (lambda (&rest _) '(image :type png :width 48 :height 32)))
              ((symbol-function 'chirp-render--thumbnail-row-metrics)
               (lambda (&rest _) '(16 . 75)))
              ((symbol-function 'chirp-render--media-grid-max-width)
               (lambda (&rest _) 400)))
      ;; Quote card: 16px mini avatar and continuous pixel quote rail.
      (with-temp-buffer
        (chirp-view-mode)
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list (list quote-post link-post article-post)))
        (should (memq 16 avatar-sizes))
        (goto-char (point-min))
        (should (search-forward "Quoted insight" nil t))
        (let* ((lp (get-text-property (line-beginning-position) 'line-prefix))
               (idx (string-search "▎" lp)))
          (should idx)
          (should (equal (get-text-property idx 'display lp) '(space :width (3))))
          (should (equal (get-text-property idx 'face lp)
                         '(:inverse-video t :underline nil :overline nil
                           :strike-through nil :box nil :inherit chirp-quote-border))))
        ;; Link card uses ↗ domain and continuous pixel link card border/surface.
        (should (search-forward "↗ example.org" nil t))
        (let* ((lp (get-text-property (line-beginning-position) 'line-prefix))
               (idx (string-search "▎" lp)))
          (should (equal (get-text-property idx 'display lp) '(space :width (3))))
          (should (equal (get-text-property idx 'face lp)
                         '(:inverse-video t :underline nil :overline nil
                           :strike-through nil :box nil :inherit chirp-link-card-border))))
        (should (chirp-test--face-member-p
                 'chirp-card-block (get-text-property (point) 'face)))
        ;; Article card uses continuous pixel article border/surface and converts
        ;; its title spacing proportionally (not >1.5x line height).
        (should (search-forward "Deep Essay" nil t))
        (let* ((lp (get-text-property (line-beginning-position) 'line-prefix))
               (idx (string-search "▎" lp))
               (lh (get-text-property (line-end-position) 'line-height)))
          (should (equal (get-text-property idx 'display lp) '(space :width (3))))
          (should (equal (get-text-property idx 'face lp)
                         '(:inverse-video t :underline nil :overline nil
                           :strike-through nil :box nil :inherit chirp-article-card-border)))
          (should-not (get-text-property (line-end-position) 'line-spacing))
          (should (consp lh))
          (should (< (cdr (cadr lh)) 1.5)))
        (should (chirp-test--face-member-p
                 'chirp-card-block (get-text-property (point) 'face)))
        ;; Entry separators carry `chirp-entry-separator'.
        (should (text-property-any (point-min) (point-max) 'face 'chirp-entry-separator)))
      ;; Thread view: ancestor connector, full-width focal post (no left rail),
      ;; centered Replies heading, and clean 2-space indented reply (no left rail).
      (with-temp-buffer
        (chirp-view-mode)
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list
           (list ancestor focus) nil "2" nil
           (list (cons ancestor 'ancestor) (cons focus 'focus)))
          (chirp-render-insert-replies-heading)
          (chirp-render-insert-tweet-list (list reply) focus "2"))
        (goto-char (point-min))
        (should (search-forward "│" nil t))
        (should (search-forward "Focused" nil t))
        (let ((lp (or (get-text-property (line-beginning-position) 'line-prefix) "")))
          (should-not (string-search "▎" lp))
          (should-not (string-search "│" lp)))
        (should (search-forward "───  Replies  ───" nil t))
        (should (get-text-property (line-beginning-position) 'chirp-replies-section-heading))
        (should (search-forward "Child reply" nil t))
        (let ((lp (get-text-property (line-beginning-position) 'line-prefix)))
          (should (string-prefix-p "  " lp))
          (should-not (string-search "│" lp)))))))

(ert-deftest chirp-render-metrics-cache-distinguishes-prefix-properties ()
  "Display metrics cache must not collide prefixes with different display properties."
  (with-temp-buffer
    (chirp-view-mode)
    (let ((calls 0)
          (avatar-prefix (concat (propertize " " 'display '(space :width (28))) " "))
          (plain-prefix "  "))
      (cl-letf (((symbol-function 'buffer-text-pixel-size)
                 (lambda (&rest _)
                   (cl-incf calls)
                   (cons (if (get-text-property (point-min) 'display) 36 16) 14))))
        (should (= (chirp-render--prefix-pixel-width avatar-prefix (selected-window)) 36))
        (should (= (chirp-render--prefix-pixel-width plain-prefix (selected-window)) 16))
        (should (= (chirp-render--prefix-pixel-width avatar-prefix (selected-window)) 36))
        (should (= calls 2))))))

;;; chirp-render-test.el ends here
