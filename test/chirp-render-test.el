;;; chirp-render-test.el --- Tests for Chirp rendering helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;;; Code:

(require 'ert)
(require 'cl-lib)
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
               '(("id" . "50683")
                 ("name" . "")
                 ("screenName" . "dingyi")
                 ("bio" . "promote")
                 ("followers" . 148033)
                 ("following" . 4908)
                 ("tweets" . 59745)
                 ("profileImageUrl" . "")
                 ("viewerFollowing" . t)
                 ("viewerFollowedBy" . chirp-json-false)))))
    (should user)
    (should (equal (plist-get user :handle) "dingyi"))
    (should (equal (plist-get user :name) "dingyi"))
    (should (equal (plist-get user :bio) "promote"))
    (should (= (plist-get user :followers) 148033))
    (should (= (plist-get user :posts) 59745))
    (should (plist-get user :viewer-following-p))
    (should-not (plist-get user :viewer-followed-by-p))))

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
        opened-thread
        (rerender-count 0))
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
        (setq-local
         chirp--rerender-function
         (let ((buffer (current-buffer)))
           (lambda ()
             (cl-incf rerender-count)
             (chirp-render-into-buffer
              buffer "Test" nil
              (lambda ()
                (chirp-render-insert-tweet tweet))))))
        (goto-char (point-min))
        (search-forward "Read this")
        (goto-char (match-beginning 0))
        (chirp-open-at-point)
        (should (equal opened-thread '("123" "123")))
        (should (zerop rerender-count))
        (setq opened-thread nil)
        (goto-char (point-min))
        (should (search-forward "Longform title" nil t))
        (goto-char (match-beginning 0))
        (should (equal (get-text-property (point) 'chirp-expand-tweet-id)
                       "123"))
        (chirp-open-at-point)
        (should (= rerender-count 1))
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
      (should (search-forward "retweeted by @dotey" nil t))
      (should (chirp-test--face-member-p
               'chirp-social-context-face
               (get-text-property (match-beginning 0) 'face))))))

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

(ert-deftest chirp-render-insert-tweet-can-hide-media-and-show-alt-text ()
  "Hidden media should render as a compact alt-aware text entry."
  (let ((chirp-show-tweet-media nil)
        (tweet '(:kind tweet
                 :id "media-1"
                 :text "Photo post"
                 :author-name "Alice"
                 :author-handle "alice"
                 :media ((:type "photo"
                          :url "https://example.com/cat.jpg"
                          :alt "A black cat looking out the window")
                         (:type "video"
                          :url "https://example.com/cat.mp4"
                          :width 640
                          :height 360))
                 :reply-count 0
                 :retweet-count 0
                 :like-count 0
                 :quote-count 0
                 :bookmark-count 0
                 :view-count 0)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image)
                 (lambda (&rest _args)
                   (ert-fail "thumbnail image should not be requested")))
                ((symbol-function 'chirp-media-thumbnail-placeholder-image)
                 (lambda (&rest _args)
                   (ert-fail "thumbnail placeholder should not be requested"))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (goto-char (point-min))
      (should (search-forward "[image: A black cat looking out the window]" nil t))
      (let ((image-start (match-beginning 0)))
        (should (looking-at "\n\\[video 640x360\\]\n\n"))
        (should-not (looking-at "\n\\[video 640x360\\]\n\n\n"))
        (should (get-text-property image-start 'chirp-media-item))))))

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
          (dolist (label '("Alice" "replying to" "Commentary" "Translated" "[image" "│ Quoted"))
            (search-forward label)
            (let* ((pos (match-beginning 0))
                   (start (line-beginning-position)))
              (should (equal (buffer-substring-no-properties start pos) expected))
              (should (equal (get-text-property (+ start 2) 'display)
                             (and (eq mode 'avatars) '(space :width (23)))))
              (when (equal label "Commentary")
                (should (equal-including-properties (get-text-property pos 'wrap-prefix)
                                                    expected)))))
          (let ((action (text-property-any (point) (point-max) 'chirp-tweet-action 'reply)))
            (should action)
            (should (equal-including-properties (get-text-property action 'wrap-prefix)
                                                expected))
            (goto-char action)
            (should (equal (buffer-substring-no-properties (line-beginning-position) action)
                           expected))))))))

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

(ert-deftest chirp-render-insert-tweet-list-inserts-customizable-separator ()
  "List rendering should place a non-entry separator between tweets."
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
      (should (search-forward chirp-tweet-separator nil t))
      (let* ((pos (match-beginning 0))
             (sep-bol (save-excursion (goto-char pos) (line-beginning-position)))
             (sep-eol (save-excursion (goto-char pos) (line-end-position))))
        (should (chirp-test--face-member-p
                 'chirp-tweet-separator-face
                 (get-text-property pos 'face)))
        (should-not (get-text-property pos 'chirp-entry-item))
        (goto-char sep-bol)
        (should-not (chirp-entry-at-point))
        (should-error (call-interactively (key-binding (kbd "l"))) :type 'user-error)
        ;; No blank lines directly above or below the separator.
        (should (eq (char-before sep-bol) ?\n))
        (should-not (eq (char-before (1- sep-bol)) ?\n))
        (should (eq (char-after sep-eol) ?\n))
        (should-not (eq (char-after (1+ sep-eol)) ?\n))
        (should (get-text-property (1+ sep-eol) 'chirp-entry-start))))))

(ert-deftest chirp-render-insert-tweet-list-indents-separator-from-left ()
  "List separators should use a stable left indent."
  (let ((chirp-tweet-separator "|")
        (chirp-tweet-separator-indent 6)
        (tweets (list
                 '(:kind tweet :id "100" :text "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx"
                   :author-name "Alice" :author-handle "alice"
                   :reply-count 0 :retweet-count 0 :like-count 0 :quote-count 0
                   :bookmark-count 0 :view-count 0)
                 '(:kind tweet :id "101" :text "Second" :author-name "Bob" :author-handle "bob"
                   :reply-count 0 :retweet-count 0 :like-count 0 :quote-count 0
                   :bookmark-count 0 :view-count 0))))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-render--metric-string) (lambda (&rest _args) "")))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list tweets)))
      (goto-char (point-min))
      (should (search-forward "|" nil t))
      (should (= (save-excursion
                   (goto-char (match-beginning 0))
                   (current-column))
                 6)))))

(ert-deftest chirp-render-insert-tweet-list-can-disable-separator ()
  "Setting `chirp-tweet-separator' to nil should disable list separators."
  (let ((chirp-tweet-separator nil)
        (tweets (list
                 '(:kind tweet :id "100" :text "First" :author-name "Alice" :author-handle "alice"
                   :reply-count 0 :retweet-count 0 :like-count 0 :quote-count 0 :bookmark-count 0 :view-count 0)
                 '(:kind tweet :id "101" :text "Second" :author-name "Bob" :author-handle "bob"
                   :reply-count 0 :retweet-count 0 :like-count 0 :quote-count 0 :bookmark-count 0 :view-count 0))))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list tweets)))
      (should-not (string-match-p "- - - -" (buffer-string)))
      (should (string-match-p "\n\n[^\n]*Bob" (buffer-string))))))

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
  (let ((tweet (chirp-test--sample-article-tweet-with-image)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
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
            (search-forward "\nCloud KVM VPS\nv.ps")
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
                 (lambda (prefix) (if prefix 120 200)))
                ((symbol-function 'browse-url) (lambda (url &rest _) (push url opened))))
        (let ((inhibit-read-only t)) (chirp-render-insert-tweet tweet))
        (dolist (slice (chirp-test--slice-displays))
          (goto-char (car slice))
          (let ((quoted (equal (get-text-property (point) 'chirp-link-url) page)))
            (should (= (current-column) (if quoted 2 0)))
            (should (equal (nth 3 (cadr slice)) (if quoted 120 1.0)))
            (should (eq (get-text-property (line-end-position) 'line-height) t))
            (should (eq (get-text-property (point) 'pointer) 'hand))
            (call-interactively (key-binding (kbd "RET")))))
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
        (should (string-match-p "Quoted @bob (Bob)" rendered))
        (should (string-match-p "Quoted body text" rendered))
        (should-not (string-match-p "https://x\\.com/bob/status/456" rendered)))
      (goto-char (point-min))
      (search-forward "Quoted @bob (Bob)")
      (should (eq (get-text-property (1- (point)) 'pointer) 'hand))
      (search-forward "Quoted body")
      (should-not (get-text-property (point) 'pointer))
      (should (equal (chirp-entry-url-at-point) "https://x.com/bob/status/456"))
      (should (equal (plist-get (chirp-entry-at-point) :id) "456")))))

(ert-deftest chirp-render-thread-reply-labels-related-tweet ()
  "Thread replies should visibly distinguish related timeline items."
  (let ((tweet
         (chirp-normalize-tweet
          '(("id" . "related-1")
            ("text" . "Related body")
            ("timelineContext" . "related")
            ("author" . (("screenName" . "alice")
                          ("name" . "Alice")))))))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image)
                 (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list (list tweet) nil "focus")))
      (goto-char (point-min))
      (search-forward "Related tweet")
      (let ((label-position (match-beginning 0)))
        (should (chirp-test--face-member-p
                 'chirp-thread-related-context
                 (get-text-property label-position 'face)))
        (search-forward "Alice @alice")
        (should (< label-position (match-beginning 0)))))))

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
      (search-forward "Quoted @bob (Bob)")
      (should (chirp-test--face-member-p
               'chirp-quoted-tweet-block-face
               (get-text-property (match-beginning 0) 'face)))
      (goto-char (point-min))
      (search-forward "│ Quoted body text")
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
        (should (string-match-p "^│ " wrap-prefix))))))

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
        (fake-image '(image :type png :file "/tmp/fake.png")))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) fake-image))
                ((symbol-function 'chirp-media-thumbnail-placeholder-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-render--thumbnail-row-metrics)
                 (lambda (&rest _args) '(24 . 75)))
                ((symbol-function 'image-size)
                 (lambda (&rest _args) '(64 . 96))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet)))
      (let ((quoted-prefix-lines 0)
            (slices (chirp-test--slice-displays)))
        (dolist (line (split-string (buffer-string) "\n"))
          (when (string-prefix-p "│ " line)
            (setq quoted-prefix-lines (1+ quoted-prefix-lines))))
        (should (eq line-spacing 0))
        (should (>= quoted-prefix-lines 5))
        (should (= (length slices) 4))
        (should (equal
                 (mapcar (lambda (item) (nth 2 (car (cdr item)))) slices)
                 '(0 24 48 72)))
        (cl-loop for (position . display) in slices
                 for finalp = (= position (caar (last slices)))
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
      (cl-letf (((symbol-function 'chirp-media-thumbnail-image)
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
      (cl-letf (((symbol-function 'chirp-media-thumbnail-image)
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

(ert-deftest chirp-open-at-point-opens-profile-when-point-is-on-avatar ()
  "RET on an avatar should open the author profile, not the tweet thread."
  (let ((tweet (chirp-test--sample-quoted-tweet))
        opened-profile
        opened-thread)
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-profile-open)
                 (lambda (handle &optional _buffer)
                   (setq opened-profile handle)))
                ((symbol-function 'chirp-thread-open)
                 (lambda (&rest args)
                   (setq opened-thread args))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet))
        (goto-char (point-min))
        (chirp-open-at-point)))
    (should (equal opened-profile "alice"))
    (should-not opened-thread)))

(ert-deftest chirp-open-at-point-opens-profile-when-point-is-on-author-handle ()
  "RET on the author name or handle should open the profile."
  (let ((tweet (chirp-test--sample-quoted-tweet))
        opened-profile
        opened-thread)
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-profile-open)
                 (lambda (handle &optional _buffer)
                   (setq opened-profile handle)))
                ((symbol-function 'chirp-thread-open)
                 (lambda (&rest args)
                   (setq opened-thread args))))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet tweet))
        (goto-char (point-min))
        (search-forward "@alice")
        (goto-char (match-beginning 0))
        (chirp-open-at-point)))
    (should (equal opened-profile "alice"))
    (should-not opened-thread)))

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
  "Quoted tweet enrichment should replace the preview and kick media prefetch."
  (let ((chirp-quoted-tweet-cache (make-hash-table :test #'equal))
        (tweet (chirp-test--sample-quoted-tweet))
        rerendered-buffer
        prefetched-media-url)
    (unwind-protect
        (let ((buffer (generate-new-buffer " *chirp-quote-enrich-test*")))
          (with-current-buffer buffer
            (chirp-view-mode))
          (cl-letf (((symbol-function 'chirp-backend-tweet)
                     (lambda (_tweet-id callback &optional _errback)
                       (funcall
                        callback
                        (chirp-normalize-tweet
                         '(("id" . "456")
                           ("text" . "Quoted body text with image")
                           ("author" . (("screenName" . "bob")
                                        ("name" . "Bob")))
                           ("media" . ((("type" . "photo")
                                        ("url" . "https://example.com/quoted.jpg"))))))
                        nil)))
                    ((symbol-function 'chirp-request-rerender)
                     (lambda (target &optional _delay)
                       (setq rerendered-buffer target)))
                    ((symbol-function 'chirp-media-prefetch-tweet)
                     (lambda (quoted _buffer)
                       (setq prefetched-media-url
                             (plist-get (car (plist-get quoted :media)) :url)))))
            (chirp-enrich-quoted-tweets (list tweet) buffer))
          (let ((quoted (plist-get tweet :quoted-tweet)))
            (should (plist-get quoted :chirp-enriched-p))
            (should (equal rerendered-buffer buffer))
            (should (equal prefetched-media-url "https://example.com/quoted.jpg"))
            (should (equal (plist-get (car (plist-get quoted :media)) :url)
                           "https://example.com/quoted.jpg"))))
      (dolist (name '(" *chirp-quote-enrich-test*"))
        (when-let* ((buffer (get-buffer name)))
          (kill-buffer buffer))))))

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
      (search-forward "Quoted @bob (Bob)")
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
                 :article-text "Full article body."))))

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

(ert-deftest chirp-render-article-link-round-trips-punctuation ()
  (let* ((label "ref [a] \\ path")
         (url "https://example.org/(one)?q=%29")
         (block `((text . ,label)
                  (entityRanges . (((offset . 0) (length . ,(length label)) (key . 0))))))
         (entities `(("0" (type . "LINK") (data (url . ,url)))))
         (body (chirp--article-render-text-block block entities))
         (tweet (chirp-normalize-tweet
                 `((id . "99") (articleText . ,body) (articleTitle . "A &amp;amp; B")))))
    (with-temp-buffer
      (chirp-render-insert-tweet-list (list tweet) nil (plist-get tweet :id))
      (goto-char (point-min))
      (search-forward "A &amp; B")
      (search-forward label)
      (should (equal (get-text-property (1- (point)) 'chirp-link-url) url)))))

(ert-deftest chirp-render-insert-tweet-list-omits-separator-inside-reply-chains ()
  "Separators should appear only between independent posts, not reply chains."
  (pcase-let* ((`(,parent ,reply) (chirp-test--sample-adjacent-reply-tweets))
               (followup '(:kind tweet
                           :id "102"
                           :text "Chained reply"
                           :reply-to-id "101"
                           :reply-to-handle "alice"
                           :conversation-id "100"
                           :author-name "Ding"
                           :author-handle "dingyi"
                           :reply-count 0 :retweet-count 0 :like-count 0
                           :quote-count 0 :bookmark-count 0 :view-count 0))
               (standalone '(:kind tweet
                             :id "200"
                             :text "Independent post"
                             :author-name "Bob"
                             :author-handle "bob"
                             :reply-count 0 :retweet-count 0 :like-count 0
                             :quote-count 0 :bookmark-count 0 :view-count 0)))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-avatar-image) (lambda (&rest _args) nil))
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _args) nil)))
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list (list parent reply followup standalone))))
      (goto-char (point-min))
      (let* ((reply-pos (save-excursion (search-forward "Reply body text") (point)))
             (followup-pos (save-excursion (search-forward "Chained reply") (point)))
             (standalone-pos (save-excursion (search-forward "Independent post") (point)))
             (sep-pos (save-excursion
                        (goto-char (point-min))
                        (and (search-forward chirp-tweet-separator nil t)
                             (match-beginning 0)))))
        (should sep-pos)
        (should (> sep-pos followup-pos))
        (should (< sep-pos standalone-pos))
        (should-not (string-match-p
                     (regexp-quote chirp-tweet-separator)
                     (buffer-substring-no-properties (point-min) followup-pos)))
        (should (> reply-pos (point-min)))))))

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
  "Active entry highlighting should follow point and clear on separators."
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
      (search-forward chirp-tweet-separator)
      (goto-char (match-beginning 0))
      (chirp--update-current-entry-overlay)
      (should-not (overlay-buffer chirp--current-entry-overlay)))))

(ert-deftest chirp-render-sliced-media-grid-stays-single-row-with-overflow-badge ()
  "Overflowing media lists should stay on one row with a clickable `+N' badge."
  (let ((media-list (cl-loop for i below 5
                             collect (list :type "photo"
                                           :url (format "img-%d.jpg" i)))))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'chirp-media-thumbnail-image)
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
                 (lambda (&optional _prefix) 270))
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

(ert-deftest chirp-render-gallery-refits-on-window-changes ()
  "A gallery should collapse and expand as its narrowest window changes."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (chirp-view-mode)
      (let* ((gallery (make-list 5 '(:type "photo")))
             (wide (selected-window))
             (body-width (symbol-function 'window-body-width))
             (redraws 0))
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                  ((symbol-function 'window-body-width)
                   (lambda (&optional window pixels)
                     (* (if pixels 8 1) (funcall body-width window))))
                  ((symbol-function 'chirp-render--thumbnail-row-metrics)
                   (lambda (&rest _) '(20 . 75)))
                  ((symbol-function 'chirp-media-thumbnail-image)
                   (lambda (_) '(image :type png)))
                  ((symbol-function 'image-size) (lambda (&rest _) '(72 . 40)))
                  ((symbol-function 'chirp-media-overflow-badge-image) #'ignore))
          (setq-local chirp--rerender-function
                      (lambda ()
                        (cl-incf redraws)
                        (let ((inhibit-read-only t))
                          (erase-buffer)
                          (chirp-render-insert-media-strip gallery))))
          (funcall chirp--rerender-function)
          (should (text-property-any (point-min) (point-max) 'chirp-media-index 4))
          (let ((narrow (split-window wide -24 'right)))
            (cl-flet ((refit ()
                        (run-hooks 'window-configuration-change-hook)
                        (sleep-for 0.01)))
              (refit)
              (should (string-match-p "[+]4" (buffer-string)))
              (refit)
              (should (= redraws 2))
              ;; The wide window keeps its size when the narrow one switches away.
              (set-window-buffer narrow (get-buffer-create "*scratch*"))
              (refit)
              (should (text-property-any (point-min) (point-max) 'chirp-media-index 4))
              (should (= redraws 3)))))))))

(ert-deftest chirp-render-crops-wide-media-to-the-window ()
  (dolist (case '((200 1 200 nil) (200 3 146 1) (40 3 40 nil)))
    (pcase-let ((`(,width ,count ,expected-width ,badge) case))
      (with-temp-buffer
        (chirp-view-mode)
        (cl-letf (((symbol-function 'chirp-media-thumbnail-image)
                   (lambda (_) '(image :type png)))
                  ((symbol-function 'image-size) (lambda (&rest _) '(320 . 40)))
                  ((symbol-function 'chirp-media-overflow-badge-image) #'ignore)
                  ((symbol-function 'chirp-render--thumbnail-row-metrics)
                   (lambda (&rest _) '(20 . 75)))
                  ((symbol-function 'chirp-render--media-grid-max-width)
                   (lambda (&rest _) width)))
          (let ((inhibit-read-only t))
            (chirp-render-insert-media-strip (make-list count '(:type "photo")))))
        (goto-char (point-min))
        (dotimes (row 2)
          (should (= (length (get-text-property (point) 'chirp-media-list)) count))
          (should (equal (car (get-text-property (point) 'display))
                         (list 'slice (/ (- 320 expected-width) 2) (* row 20) expected-width 20)))
          (should (equal (and (< (+ (point) 2) (line-end-position))
                              (get-text-property (+ (point) 2) 'chirp-media-index))
                         badge))
          (forward-line 1))))))

(ert-deftest chirp-render-insert-tweet-list-links-sibling-replies-without-separator ()
  "Sibling replies to the same root in one conversation should share no separator."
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
                         :quote-count 0 :bookmark-count 0 :view-count 0))
               (standalone '(:kind tweet
                             :id "200"
                             :text "Next topic"
                             :author-name "Bob"
                             :author-handle "bob"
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
          (chirp-render-insert-tweet-list (list reply2 standalone) reply1)))
      (goto-char (point-min))
      (should (search-forward "↳ replying to @dingyi above" nil t))
      (should (search-forward "↳ replying to @DingYi above" nil t))
      (should (equal (get-text-property (1- (point)) 'chirp-reply-parent-id) "100"))
      (let ((sibling-pos (point))
            (sep-pos (save-excursion
                       (goto-char (point-min))
                       (and (search-forward chirp-tweet-separator nil t)
                            (match-beginning 0)))))
        (should sep-pos)
        (should (> sep-pos sibling-pos))))))

(provide 'chirp-render-test)

;;; chirp-render-test.el ends here
