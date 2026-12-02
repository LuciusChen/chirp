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
  (or (eq value face)
      (and (listp value)
           (or (memq face value)
               (cl-some (lambda (item) (chirp-test--face-member-p face item)) value)))))

(defun chirp-test--slice-displays ()
  "Return (POSITION . DISPLAY) pairs for image slices in the current buffer."
  (cl-loop for pos from 1 to (buffer-size)
           for display = (get-text-property pos 'display)
           when (eq (car-safe (car-safe display)) 'slice)
           collect (cons pos display)))

(defmacro chirp-render-test--with-view (&rest body)
  "Run BODY in a writable `chirp-view-mode' temp buffer with images stubbed out."
  (declare (indent 0))
  `(with-temp-buffer
     (chirp-view-mode)
     (cl-letf (((symbol-function 'chirp-media-avatar-image) #'ignore)
               ((symbol-function 'chirp-media-thumbnail-image) #'ignore))
       (let ((inhibit-read-only t))
         ,@body))))

(defun chirp-test--user-core (handle name)
  "Return a minimal X GraphQL author core wrapper for HANDLE and NAME."
  `("core" . (("user_results" . (("result" . (("core" . (("screen_name" . ,handle) ("name" . ,name))))))))))

(defun chirp-test--sample-article-tweet (&optional with-image)
  "Return a normalized article tweet, optionally WITH-IMAGE."
  (chirp-normalize-tweet
   `(("rest_id" . ,(if with-image "124" "123"))
     ,(chirp-test--user-core "alice" "Alice")
     ("legacy" . (("full_text" . ,(if with-image "Longform https://t.co/demo" "Read this https://t.co/demo"))
                  ("entities" . (("urls" . ((("url" . "https://t.co/demo")
                                             ("expanded_url" . "https://example.com/article"))))))))
     ("article" .
      (("article_results" .
        (("result" .
          (("title" . "Longform title")
           ("content_state" .
            ,(if with-image
                 '(("blocks" . ((("type" . "atomic") ("entityRanges" . ((("key" . 0)))))))
                   ("entityMap" .
                    (("0" . (("type" . "MARKDOWN")
                             ("data" . (("markdown" . "First paragraph.\n\n![Cover](https://example.com/cover.jpg)\n\nSecond paragraph."))))))))
               '(("blocks" . ((("type" . "unstyled") ("text" . "First paragraph with details."))
                              (("type" . "unstyled") ("text" . "Second paragraph."))))))))))))))))

(defun chirp-test--sample-quoted-tweet (&optional with-media)
  "Return a normalized tweet with a quoted tweet, optionally WITH-MEDIA."
  (chirp-normalize-tweet
   `(("rest_id" . ,(if with-media "998" "999"))
     ,(chirp-test--user-core "alice" "Alice")
     ("legacy" . (("full_text" . "Commentary https://t.co/quoted")
                  ("quoted_status_permalink" . (("url" . "https://t.co/quoted")
                                                ("expanded" . "https://x.com/bob/status/456")))))
     ("quoted_status_result" .
      (("result" .
        (("rest_id" . "456")
         ,(chirp-test--user-core "bob" "Bob")
         ("legacy" . (("full_text" . ,(if with-media ""
                                        "Quoted body text that is intentionally long enough to be shown as a short preview instead of the entire post verbatim."))
                      ,@(when with-media
                          '(("extended_entities" .
                             (("media" . ((("type" . "photo")
                                           ("media_url_https" . "https://example.com/quoted.jpg")))))))))))))))))

(defun chirp-test--sample-retweeted-tweet ()
  "Return a normalized tweet with retweet social context."
  (chirp-normalize-tweet
   `(("rest_id" . "322")
     ,(chirp-test--user-core "dotey" "Dotey")
     ("legacy" . (("retweeted_status_result" .
                   (("result" .
                     (("rest_id" . "321")
                      ,(chirp-test--user-core "alice" "Alice")
                      ("legacy" . (("full_text" . "Boosted post"))))))))))))

(defun chirp-test--sample-adjacent-reply-tweets (&optional handle-fallback)
  "Return two adjacent tweets where the second replies to the first.
With HANDLE-FALLBACK, link by conversation and handle instead of reply-to-id."
  (list
   (chirp-normalize-tweet
    `(("rest_id" . ,(if handle-fallback "200" "100"))
      ,(chirp-test--user-core "dingyi" "Ding")
      ("legacy" . (("full_text" . "Parent body text")
                   ,@(when handle-fallback '(("conversation_id_str" . "200")))))))
   (chirp-normalize-tweet
    `(("rest_id" . ,(if handle-fallback "201" "101"))
      ,(chirp-test--user-core "nowazhu" "Nowa")
      ("legacy" . (("full_text" . "Reply body text")
                   ("in_reply_to_screen_name" . "dingyi")
                   ,@(if handle-fallback
                         '(("conversation_id_str" . "200"))
                       '(("in_reply_to_status_id_str" . "100")))))))))

(ert-deftest chirp-normalize-tweet-urls-articles-quotes-and-metadata ()
  "Normalization should expand links, filter media/permalinks, and keep metadata."
  ;; Article fields and short-link expansion.
  (let ((tweet (chirp-test--sample-article-tweet)))
    (should (equal (plist-get tweet :text) "Read this https://example.com/article"))
    (should (equal (plist-get tweet :raw-text) "Read this https://t.co/demo"))
    (should (equal (plist-get tweet :urls) '("https://example.com/article")))
    (should (equal (plist-get tweet :article-title) "Longform title"))
    (should (equal (chirp-tweet-article-preview tweet 80) "First paragraph with details.")))
  ;; Article inline image splitting.
  (let* ((tweet (chirp-test--sample-article-tweet t))
         (segments (chirp-article-segments (chirp-tweet-article-body tweet))))
    (should (equal (mapcar (lambda (s) (plist-get s :type)) segments) '(text image text)))
    (should (equal (plist-get (car (chirp-tweet-article-images tweet)) :url)
                   "https://example.com/cover.jpg")))
  ;; Quoted tweet + quote permalink filtering.
  (let* ((tweet (chirp-test--sample-quoted-tweet))
         (quoted (plist-get tweet :quoted-tweet)))
    (should (equal (plist-get quoted :id) "456"))
    (should (equal (plist-get tweet :text) "Commentary"))
    (should (string-match-p "Quoted body text" (plist-get quoted :text)))
    (should-not (plist-get tweet :urls)))
  ;; Timeline context only interns known values.
  (dolist (case '((("timeline_context" . "related") . related)
                  (("timeline_context" . "future-context") . nil)))
    (should (eq (plist-get (chirp-normalize-tweet
                            `(("rest_id" . "1") ("legacy" . (("full_text" . "Body"))) ,(car case)))
                           :timeline-context)
                (cdr case))))
  ;; Own permalink filtering.
  (dolist (permalink '("https://twitter.com/alice/status/123?ref_src=twsrc"
                       "https://x.com/i/web/status/123"))
    (let ((tweet (chirp-normalize-tweet
                  `(("rest_id" . "123")
                    ,(chirp-test--user-core "alice" "Alice")
                    ("legacy" . (("full_text" . "Original body https://t.co/self")
                                 ("entities" . (("urls" . ((("url" . "https://t.co/self")
                                                            ("expanded_url" . ,permalink))))))))))))
      (should (equal (plist-get tweet :text) "Original body"))
      (should-not (plist-get tweet :urls))))
  ;; Photo/video media URL filtering, short media link removal, and known media hosts.
  (dolist (media '((("type" . "photo") ("url" . "https://t.co/media")
                    ("media_url_https" . "https://pbs.twimg.com/media/example.jpg"))
                   (("type" . "video") ("url" . "https://t.co/media")
                    ("media_url_https" . "https://video.twimg.com/ext_tw_video/example.mp4"))))
    (let ((tweet (chirp-normalize-tweet
                  `(("rest_id" . "123")
                    ("legacy" . (("full_text" . "External https://t.co/site Media https://t.co/media")
                                 ("entities" . (("urls" . ((("url" . "https://t.co/site")
                                                            ("expanded_url" . "https://example.com/article"))
                                                           (("url" . "https://t.co/media")
                                                            ("expanded_url" . ,(cdr (assoc "media_url_https" media))))))))
                                 ("extended_entities" . (("media" . (,media))))))))))
      (should (equal (plist-get tweet :text) "External https://example.com/article Media"))
      (should (equal (plist-get tweet :urls) '("https://example.com/article")))))
  (let ((stripped (chirp-normalize-tweet
                   '(("rest_id" . "123")
                     ("legacy" . (("full_text" . "Photo https://t.co/media")
                                  ("extended_entities" .
                                   (("media" . ((("type" . "photo") ("url" . "https://t.co/media")
                                                 ("media_url_https" . "https://pbs.twimg.com/media/example.jpg")))))))))))
        (known-host (chirp-normalize-tweet
                     '(("rest_id" . "123")
                       ("legacy" . (("full_text" . "Photo https://t.co/media")
                                    ("entities" . (("urls" . ((("url" . "https://t.co/media")
                                                               ("expanded_url" . "https://pic.x.com/example"))))))))))))
    (should (equal (plist-get stripped :text) "Photo"))
    (should-not (plist-get stripped :urls))
    (should (equal (plist-get known-host :text) "Photo"))
    (should-not (plist-get known-host :urls)))
  ;; Retweeted-by handle.
  (should (equal (plist-get (chirp-test--sample-retweeted-tweet) :retweeted-by) "dotey")))

(ert-deftest chirp-render-insert-tweet-shows-cached-translation ()
  "A cached translation should render directly below the original text."
  (chirp-set-tweet-state-override "123" :translation "你好")
  (chirp-set-tweet-state-override "123" :translation-language "zh")
  (let ((tweet (chirp-normalize-tweet
                `(("rest_id" . "123")
                  ,(chirp-test--user-core "alice" "Alice")
                  ("legacy" . (("full_text" . "Hello")))))))
    (with-temp-buffer
      (chirp-render-insert-tweet tweet)
      (should (string-match-p "Hello\nTranslation · zh\n你好" (buffer-string))))))

(ert-deftest chirp-normalize-user-parses-structured-profile-payload-with-blank-name ()
  "Structured profile payloads should survive blank display-name fields."
  (let ((user (chirp-normalize-user
               '(("rest_id" . "50683")
                 ("legacy" . (("name" . "") ("screen_name" . "dingyi")
                              ("description" . "promote") ("followers_count" . 148033)
                              ("friends_count" . 4908) ("statuses_count" . 59745)
                              ("profile_image_url_https" . "")))
                 ("relationship_perspectives" . (("following" . t)
                                                 ("followed_by" . :json-false)))))))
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
  "Tweet rendering should show expanded links, highlight them, and handle note-tweet URLs."
  ;; Article preview + highlighted external link.
  (chirp-render-test--with-view
    (chirp-render-insert-tweet (chirp-test--sample-article-tweet))
    (let ((rendered (buffer-string)))
      (should (string-match-p "Longform title" rendered))
      (should (string-match-p "First paragraph with details\\." rendered))
      (should-not (string-match-p "https://t\\.co/demo" rendered)))
    (goto-char (point-min))
    (search-forward "https://example.com/article")
    (let ((pos (match-beginning 0)))
      (should (eq (get-text-property pos 'face) 'chirp-link-face))
      (should (eq (get-text-property pos 'mouse-face) 'highlight))
      (goto-char pos)
      (should (equal (chirp-entry-url-at-point) "https://example.com/article"))))
  ;; Multiple note-tweet entity links and unmapped short links.
  (let ((note (chirp-normalize-tweet
               `(("rest_id" . "777")
                 ,(chirp-test--user-core "alice" "Alice")
                 ("note_tweet" . (("note_tweet_results" .
                                   (("result" .
                                     (("text" . "GitHub仓库 https://t.co/repo\n在线阅读 https://t.co/read")
                                      ("entity_set" .
                                       (("urls" . ((("url" . "https://t.co/repo")
                                                    ("expanded_url" . "https://github.com/example/project"))
                                                   (("url" . "https://t.co/read")
                                                    ("expanded_url" . "https://example.com/read"))))))))))))))))
    (should (equal (plist-get note :urls)
                   '("https://github.com/example/project" "https://example.com/read")))
    (chirp-render-test--with-view
      (chirp-render-insert-tweet note)
      (let ((rendered (buffer-string)))
        (should (string-match-p "GitHub仓库 https://github\\.com/example/project" rendered))
        (should (string-match-p "在线阅读 https://example\\.com/read" rendered))
        (should-not (string-match-p "https://t\\.co/" rendered)))))
  (let ((unmapped (chirp-normalize-tweet
                   `(("rest_id" . "778")
                     ,(chirp-test--user-core "alice" "Alice")
                     ("legacy" . (("full_text" . "GitHub仓库 https://t.co/repo 在线阅读 https://t.co/read")
                                  ("entities" . (("urls" . ((("url" . "https://t.co/repo")
                                                             ("expanded_url" . "https://github.com/example/project"))))))))))))
    (should (equal (plist-get unmapped :text)
                   "GitHub仓库 https://github.com/example/project 在线阅读 https://t.co/read"))
    (chirp-render-test--with-view
      (chirp-render-insert-tweet unmapped)
      (let ((rendered (buffer-string)))
        (should (string-match-p "https://github\\.com/example/project" rendered))
        (should (string-match-p "https://t\\.co/read" rendered))))))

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
    (chirp-render-test--with-view
      (cl-letf (((symbol-function 'chirp-thread-open)
                 (lambda (item &optional focus-id _buffer)
                   (setq opened-thread (list (plist-get item :id) focus-id)))))
        (chirp-render-insert-tweet tweet)
        (goto-char (point-min))
        (search-forward "Read this")
        (goto-char (match-beginning 0))
        (chirp-open-at-point)
        (should (equal opened-thread '("123" "123")))
        (setq opened-thread nil)
        (goto-char (point-min))
        (should (search-forward "Longform title" nil t))
        (goto-char (match-beginning 0))
        (should (equal (get-text-property (point) 'chirp-expand-tweet-id) "123"))
        (chirp-open-at-point)
        (should-not opened-thread)
        (should (gethash "123" chirp--expanded-tweet-ids))
        (should (string-match-p "Second paragraph" (buffer-string)))
        (should-not (string-match-p "Show more" (buffer-string)))))))

(ert-deftest chirp-render-insert-tweet-renders-retweet-social-context ()
  "Tweet rendering should show who retweeted the current post."
  (chirp-render-test--with-view
    (chirp-render-insert-tweet (chirp-test--sample-retweeted-tweet))
    (goto-char (point-min))
    (should (looking-at (regexp-quote
                         (concat (if (fboundp 'nerd-icons-faicon)
                                     (nerd-icons-faicon "nf-fa-retweet") "⇄")
                                 " retweeted by @dotey"))))
    (search-forward "retweeted by ")
    (should (eq (get-text-property (1- (point)) 'face) 'chirp-social-context-face))
    (should (equal (get-text-property (point) 'chirp-mention) "@dotey"))))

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
  (let ((chirp-show-avatars nil))
    (chirp-render-test--with-view
      (cl-letf (((symbol-function 'chirp-media-avatar-image)
                 (lambda (&rest _) (ert-fail "avatar image should not be requested"))))
        (chirp-render-insert-tweet (chirp-test--sample-quoted-tweet)))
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
  "List rendering should indent adjacent replies and jump to the visible parent on RET."
  (pcase-let ((`(,parent ,reply) (chirp-test--sample-adjacent-reply-tweets)))
    (let (opened-thread)
      (chirp-render-test--with-view
        (cl-letf (((symbol-function 'chirp-thread-open)
                   (lambda (&rest args) (setq opened-thread args))))
          (chirp-render-insert-tweet-list (list parent reply))
          (goto-char (point-min))
          (should (search-forward "↳ replying to @dingyi" nil t))
          (let ((ctx-pos (match-beginning 0)))
            (should (equal (get-text-property ctx-pos 'chirp-reply-parent-id) "100"))
            (goto-char ctx-pos)
            (search-forward "@dingyi")
            (should (eq (get-text-property (match-beginning 0) 'face) 'chirp-handle-face))
            (search-forward "Reply body text")
            (should (string-prefix-p "  " (get-text-property (match-beginning 0) 'wrap-prefix)))
            (goto-char ctx-pos)
            (chirp-open-at-point)
            (should (equal (plist-get (chirp-entry-at-point) :id) "100"))
            (should-not opened-thread)))))))

(ert-deftest chirp-render-insert-tweet-list-links-replies-via-handle-fallback ()
  "Resolve a handle to its latest post in the adjacent conversation only."
  (pcase-let ((`(,parent ,reply) (chirp-test--sample-adjacent-reply-tweets t)))
    (chirp-render-test--with-view
      (let ((repeat-author '(:kind tweet :id "202" :author-handle "DingYi"
                             :reply-to-id "201" :conversation-id "200"))
            (latest-reply (plist-put (copy-sequence reply) :id "203"))
            (detached (plist-put (copy-sequence reply) :id "204")))
        (chirp-render-insert-tweet-list (list parent reply repeat-author))
        (chirp-render-insert-tweet-list (list latest-reply '(:id "300" :kind tweet) detached)
                                        repeat-author)
        (dolist (pair (list (cons (plist-get reply :id) "200")
                            '("203" . "202") '("204" . nil)))
          (goto-char (chirp-entry-position-by-id (car pair)))
          (back-to-indentation)
          (should (equal (get-text-property (point) 'chirp-reply-parent-id) (cdr pair))))))))

(ert-deftest chirp-render-thread-focus-renders-full-article-body-and-images ()
  "Thread focus rendering should include full article text and inline images."
  (chirp-render-test--with-view
    (let ((tweet (chirp-test--sample-article-tweet)))
      (chirp-render-insert-tweet-list (list tweet) nil (plist-get tweet :id))
      (let ((rendered (buffer-string)))
        (should (string-match-p "Longform title" rendered))
        (should (string-match-p "First paragraph with details" rendered))
        (should (string-match-p "Second paragraph\\." rendered)))))
  (let ((tweet (chirp-test--sample-article-tweet t))
        (chirp-show-avatars nil))
    (chirp-render-test--with-view
      (cl-letf (((symbol-function 'display-images-p) #'always))
        (chirp-render-insert-tweet-list (list tweet) nil (plist-get tweet :id)))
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
                (note_tweet . ((note_tweet_results .
                                ((result . ((text . "First https://t.co/a and second https://t.co/b")
                                            (entity_set . ((urls . (((url . "https://t.co/a")
                                                                     (expanded_url . "https://first.example/"))
                                                                    ((url . "https://t.co/b")
                                                                     (expanded_url . "https://v.ps/cloud"))))))))))))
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

(ert-deftest chirp-render-insert-tweet-marks-mouse-action-metrics ()
  "Clickable tweet action buttons should be visually and structurally separated from views."
  (dolist (spec '((like 12 t chirp-liked-metric-face)
                  (bookmark 3 t chirp-bookmarked-metric-face)
                  (retweet 5 t chirp-retweeted-metric-face)
                  (reply 1 nil chirp-tweet-action-face)
                  (view 99 nil chirp-meta-face)))
    (pcase-let ((`(,kind ,n ,active ,face) spec))
      (should (eq (get-text-property 0 'face (chirp-render--metric-string kind n active)) face))))
  (let ((tweet (chirp-test-make-tweet
                :id "mouse-1" :text "Clickable actions" :author-name "Alice" :author-handle "alice"
                :reply-count 1 :retweet-count 2 :like-count 3 :quote-count 4
                :bookmark-count 5 :view-count 6 :retweeted-p t :liked-p t :bookmarked-p t)))
    (chirp-render-test--with-view
      (chirp-render-insert-tweet tweet)
      (let (actions action-line view-line)
        (goto-char (point-min))
        (while (< (point) (point-max))
          (when-let* ((action (get-text-property (point) 'chirp-tweet-action)))
            (push (list action (point)
                        (get-text-property (point) 'face)
                        (get-text-property (point) 'mouse-face)
                        (get-text-property (point) 'pointer)
                        (get-text-property (point) 'help-echo)
                        (get-text-property (point) 'chirp-entry-item))
                  actions))
          (goto-char (or (next-single-property-change (point) 'chirp-tweet-action nil (point-max))
                         (point-max))))
        (setq actions (nreverse actions))
        (should (equal (mapcar #'car actions) '(reply retweet like quote bookmark)))
        (dolist (action-data actions)
          (pcase-let ((`(,action ,position ,face ,mouse-face ,pointer ,help ,entry) action-data))
            (should (eq face (pcase action
                               ((or 'reply 'quote) 'chirp-tweet-action-face)
                               ('retweet 'chirp-retweeted-metric-face)
                               ('like 'chirp-liked-metric-face)
                               ('bookmark 'chirp-bookmarked-metric-face))))
            (should (eq mouse-face 'highlight))
            (should (eq pointer 'hand))
            (should (string-match-p "\\`Mouse-1:" help))
            (goto-char position)
            (setq action-line (line-number-at-pos))
            (should (eq (key-binding (kbd "RET")) #'chirp-open-at-point))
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
  "Tweet rendering should show styled quoted tweet previews with wrap-prefix and click targets."
  (chirp-render-test--with-view
    (chirp-render-insert-tweet (chirp-test--sample-quoted-tweet))
    (let ((rendered (buffer-string)))
      (should (string-match-p "Bob @bob" rendered))
      (should (string-match-p "Quoted body text" rendered))
      (should-not (string-match-p "https://x\\.com/bob/status/456" rendered)))
    (goto-char (point-min))
    (search-forward "Bob @bob")
    (should (chirp-test--face-member-p
             'chirp-quoted-tweet-block-face (get-text-property (match-beginning 0) 'face)))
    (should (eq (get-text-property (1- (point)) 'pointer) 'hand))
    (search-forward "Quoted body text")
    (let ((beg (match-beginning 0)))
      (should (chirp-test--face-member-p
               'chirp-quoted-tweet-block-face (get-text-property beg 'face)))
      (should (string-match-p "^▎ " (or (get-text-property beg 'wrap-prefix) "")))
      (goto-char (+ beg 11))
      (should-not (get-text-property (point) 'pointer))
      (should (equal (chirp-entry-url-at-point) "https://x.com/bob/status/456"))
      (should (equal (plist-get (chirp-entry-at-point) :id) "456")))))

(ert-deftest chirp-render-thread-reply-and-social-handles-are-styled-and-clickable ()
  "Retweeted-by and thread replying-to handles should be highlighted and clickable."
  (let ((retweeted (chirp-test--sample-retweeted-tweet))
        (reply (chirp-test-make-tweet :id "reply-1" :text "Reply body"
                                      :reply-to-handle "bob" :author-name "Alice"
                                      :author-handle "alice")))
    (chirp-render-test--with-view
      (chirp-render-insert-tweet retweeted)
      (chirp-render-insert-tweet-list (list reply) nil "focus")
      (goto-char (point-min))
      (search-forward "@dotey")
      (should (equal (get-text-property (1- (point)) 'chirp-mention) "@dotey"))
      (should (eq (get-text-property (1- (point)) 'pointer) 'hand))
      (search-forward "replying to ")
      (should (eq (get-text-property (match-beginning 0) 'face) 'chirp-thread-reply-context-face))
      (search-forward "@bob")
      (should (eq (get-text-property (match-beginning 0) 'face) 'chirp-handle-face))
      (should (equal (get-text-property (1- (point)) 'chirp-mention) "@bob"))
      (should (eq (get-text-property (1- (point)) 'pointer) 'hand)))))

(ert-deftest chirp-render-thumbnail-slices-cover-an-integer-pixel-canvas ()
  "Thumbnail slices should cover a copied one-to-one pixel canvas exactly."
  (let ((source '(image :type png :file "/tmp/fake.png")))
    (cl-letf (((symbol-function 'image-size) (lambda (&rest _) '(64 . 45))))
      (let* ((cell (chirp-render--thumbnail-cell source '(20 . 80)))
             (slices (plist-get cell :rows)))
        (should (= (plist-get cell :width) 85))
        (should (= (length slices) 3))
        (cl-loop for slice in slices
                 for offset in '(0 20 40)
                 for display = (get-text-property 0 'display slice)
                 for image = (cadr display)
                 do (should (equal (car display) `(slice 0 ,offset 1.0 20)))
                 do (should (= (plist-get (cdr image) :width) 85))
                 do (should (= (plist-get (cdr image) :height) 60))
                 do (should (= (plist-get (cdr image) :scale) 1.0))
                 do (should (= (plist-get (cdr image) :ascent) 80))
                 do (should (eq (get-text-property 0 'line-height slice) t)))
        (should (equal source '(image :type png :file "/tmp/fake.png")))))))

(ert-deftest chirp-render-quoted-tweet-media-uses-gapless-image-slices ()
  "Quoted tweet media should repeat its indent across gapless image slices."
  (let ((tweet (chirp-test--sample-quoted-tweet t))
        (chirp-show-avatars nil)
        (fake-image '(image :type png :file "/tmp/fake.png")))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'display-images-p) #'always)
                ((symbol-function 'chirp-media-avatar-image) #'ignore)
                ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _) fake-image))
                ((symbol-function 'chirp-media-thumbnail-placeholder-image) #'ignore)
                ((symbol-function 'chirp-render--thumbnail-row-metrics) (lambda (&rest _) '(24 . 75)))
                ((symbol-function 'image-size) (lambda (&rest _) '(64 . 96))))
        (let ((inhibit-read-only t)) (chirp-render-insert-tweet tweet)))
      (let ((slices (chirp-test--slice-displays)))
        (should (eq line-spacing 0))
        (should (= (length slices) 4))
        (should (equal (mapcar (lambda (item) (nth 2 (cadr item))) slices) '(0 24 48 72)))
        (cl-loop for (position . display) in slices
                 for finalp = (= position (caar (last slices)))
                 do (should (equal (get-text-property position 'line-prefix) "▎ "))
                 do (should (= (plist-get (cdr (cadr display)) :height) 96))
                 do (should (= (plist-get (cdr (cadr display)) :ascent) 75))
                 do (should (plist-get (get-text-property position 'chirp-media-item) :url))
                 do (unless finalp
                      (save-excursion
                        (goto-char position)
                        (should (eq (char-after (line-end-position)) ?\n))
                        (should (eq (get-text-property (line-end-position) 'line-height) t)))))))))

(ert-deftest chirp-render-video-placeholder-cover-is-sliced ()
  "Video placeholders should use the same sliced cover path as photos."
  (let ((media '(:type "video" :url "https://example.com/video.mp4"))
        (placeholder '(image :type svg :data "video-cover")))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'display-images-p) #'always)
                ((symbol-function 'chirp-media-thumbnail-image) #'ignore)
                ((symbol-function 'chirp-media-thumbnail-placeholder-image) (lambda (&rest _) placeholder))
                ((symbol-function 'chirp-render--thumbnail-row-metrics) (lambda (&rest _) '(20 . 75)))
                ((symbol-function 'image-size) (lambda (&rest _) '(80 . 45))))
        (let ((inhibit-read-only t)) (chirp-render-insert-media-strip (list media))))
      (let ((slices (chirp-test--slice-displays)))
        (should (= (length slices) 3))
        (dolist (item slices)
          (should (equal (get-text-property (car item) 'chirp-media-item) media)))))))

(ert-deftest chirp-render-sliced-media-grid-reserves-shorter-image-column ()
  "Later slice rows should keep shorter images from shifting the media grid."
  (let ((media-list '((:type "photo" :url "short") (:type "photo" :url "tall"))))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'display-images-p) #'always)
                ((symbol-function 'chirp-media-thumbnail-image)
                 (lambda (media) `(image :type png :file ,(plist-get media :url))))
                ((symbol-function 'chirp-media-thumbnail-placeholder-image) #'ignore)
                ((symbol-function 'chirp-render--thumbnail-row-metrics) (lambda (&rest _) '(20 . 75)))
                ((symbol-function 'image-size)
                 (lambda (image &rest _)
                   (if (equal (plist-get (cdr image) :file) "short") '(40 . 40) '(40 . 60)))))
        (let ((inhibit-read-only t)) (chirp-render-insert-media-strip media-list)))
      (goto-char (point-min))
      (forward-line 2)
      (should (equal (get-text-property (point) 'display) '(space :width (40))))
      (should (= (get-text-property (point) 'chirp-media-index) 0))
      (forward-char 1)
      (should (equal (get-text-property (point) 'display)
                     `(space :width (,chirp-render--media-grid-gap))))
      (should-not (get-text-property (point) 'chirp-media-item))
      (forward-char 1)
      (should (eq (car-safe (car-safe (get-text-property (point) 'display))) 'slice))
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

(ert-deftest chirp-render-user-summary-regions-and-actions ()
  "Profile summaries should expose clickable follower/following and follow-state actions."
  (let ((user '(:kind user :name "Alice" :handle "alice"
                :followers 34 :following 12 :posts 56))
        opened-followers opened-following toggled)
    (chirp-render-test--with-view
      (cl-letf (((symbol-function 'chirp-profile-followers)
                 (lambda (handle &optional _) (setq opened-followers handle)))
                ((symbol-function 'chirp-profile-following-users)
                 (lambda (handle &optional _) (setq opened-following handle)))
                ((symbol-function 'chirp-toggle-follow-user-at-point)
                 (lambda () (setq toggled t))))
        (chirp-render-insert-user-summary (append user '(:viewer-following-p t)))
        (let (following-line followers-line posts-line)
          (dolist (spec '(("Following 12" following) ("Followers 34" followers)))
            (goto-char (point-min))
            (search-forward (car spec))
            (let ((beg (match-beginning 0)))
              (if (eq (cadr spec) 'following)
                  (setq following-line (line-number-at-pos))
                (setq followers-line (line-number-at-pos)))
              (should (eq (get-text-property beg 'chirp-profile-list-kind) (cadr spec)))
              (should (equal (get-text-property beg 'chirp-profile-list-handle) "alice"))
              (should (eq (get-text-property beg 'face) 'chirp-action-metric-face))
              (should (eq (get-text-property beg 'mouse-face) 'highlight))
              (goto-char beg)
              (chirp-open-at-point)))
          (should (equal opened-followers "alice"))
          (should (equal opened-following "alice"))
          (goto-char (point-min))
          (search-forward "Posts 56")
          (setq posts-line (line-number-at-pos))
          (should (= following-line followers-line))
          (should-not (= posts-line following-line))
          (should (eq (get-text-property (match-beginning 0) 'face) 'chirp-meta-face))
          (should-not (get-text-property (match-beginning 0) 'chirp-profile-list-kind))
          (goto-char (point-min))
          (search-forward "Following")
          (goto-char (match-beginning 0))
          (chirp-open-at-point)
          (should toggled))
        (erase-buffer)
        (chirp-render-insert-user-summary (append user '(:viewer-followed-by-p t)))
        (goto-char (point-min))
        (search-forward "Follow back")
        (should (eq (get-text-property (match-beginning 0) 'chirp-profile-action) 'toggle-follow))))))

(ert-deftest chirp-open-at-point-opens-profile-post-thread-in-composite-profile-buffer ()
  "RET on a profile post body or owner's own author region should open the tweet thread."
  (let ((user '(:kind user :name "Alice" :handle "alice" :followers 34 :following 12 :posts 56))
        (tweet (chirp-test-make-tweet :id "123" :text "Hello world"
                                      :author-name "Alice" :author-handle "alice"))
        opened-thread opened-profile)
    (chirp-render-test--with-view
      (cl-letf (((symbol-function 'chirp-thread-open)
                 (lambda (tweet-or-url &optional focus-id _)
                   (setq opened-thread (list (plist-get tweet-or-url :id) focus-id))))
                ((symbol-function 'chirp-profile-open)
                 (lambda (handle &optional _) (setq opened-profile handle))))
        (chirp-render-insert-user-summary user)
        (chirp-render-insert-tweet-list (list tweet))
        (goto-char (point-min))
        (search-forward "Hello world")
        (goto-char (match-beginning 0))
        (chirp-open-at-point)
        (should (equal opened-thread '("123" "123")))
        (should-not opened-profile)
        (setq opened-thread nil)
        (setq-local chirp--profile-handle "alice")
        (erase-buffer)
        (chirp-render-insert-tweet tweet)
        (goto-char (point-min))
        (search-forward "@alice")
        (goto-char (match-beginning 0))
        (chirp-open-at-point)
        (should (equal opened-thread '("123" "123")))
        (should-not opened-profile)))))

(ert-deftest chirp-entry-navigation-can-disable-wraparound ()
  "List-style buffers should be able to stop at the ends instead of wrapping."
  (let ((tweets (list (chirp-test-make-tweet :id "100" :text "First" :author-name "Alice" :author-handle "alice")
                      (chirp-test-make-tweet :id "101" :text "Second" :author-name "Bob" :author-handle "bob"))))
    (chirp-render-test--with-view
      (setq-local chirp--entry-wrap-navigation nil)
      (chirp-render-insert-tweet-list tweets)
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
    (let* ((preview '((quoted_status_result . ((result . ((rest_id . "456") (legacy . ((full_text . "Preview")))))))))
           (tweet (chirp-normalize-tweet `((rest_id . "999") (legacy . ((full_text . "Commentary"))) ,@preview)))
           (account 'reader)
           (photo '(:url "https://example.com/quoted.jpg"))
           rerendered prefetched)
      (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () account))
                ((symbol-function 'chirp-backend-tweet)
                 (lambda (id ok &optional _) (funcall ok (list :id id :media (list photo)) nil)))
                ((symbol-function 'chirp-request-rerender)
                 (lambda (target _delay id) (setq rerendered (list target id))))
                ((symbol-function 'chirp-media-prefetch-tweet)
                 (lambda (quoted _) (setq prefetched (plist-get quoted :media)))))
        (chirp-enrich-quoted-tweets (list tweet) (current-buffer))
        (should (equal rerendered (list (current-buffer) "456")))
        (should (equal prefetched (list photo)))
        (should (plist-get (plist-get tweet :quoted-tweet) :chirp-enriched-p))
        (should (equal (plist-get (chirp-normalize-quoted-tweet preview) :media) (list photo)))
        (setq account 'other)
        (should-not (plist-get (chirp-normalize-quoted-tweet preview) :media))))))

(ert-deftest chirp-entry-navigation-jumps-between-top-level-tweets ()
  "Entry navigation should move between top-level tweets from nested regions."
  (chirp-render-test--with-view
    (chirp-render-insert-tweet (chirp-test--sample-quoted-tweet))
    (chirp-render-insert-tweet (chirp-test--sample-article-tweet))
    (goto-char (point-min))
    (search-forward "Bob @bob")
    (chirp-next-entry)
    (should (equal (plist-get (chirp-entry-at-point) :id) "123"))
    (search-forward "First paragraph")
    (chirp-previous-entry)
    (should (equal (plist-get (chirp-entry-at-point) :id) "999"))))

(ert-deftest chirp-thread-article-fetch-needed-for-link-only-or-preview-tweets ()
  "Thread views should enrich article-like tweets when body text is missing."
  (should (chirp-thread--article-fetch-needed-p
           (chirp-normalize-tweet
            '((rest_id . "123")
              (legacy . ((full_text . "https://t.co/article")
                         (entities . ((urls . (((url . "https://t.co/article")
                                                (expanded_url . "https://x.com/i/article/123"))))))))))))
  (should (chirp-thread--article-fetch-needed-p
           '(:id "123" :text "Read this" :article-title "Longform title")))
  (should-not (chirp-thread--article-fetch-needed-p
               '(:id "123" :text "Read this" :article-title "Article" :article-text "Full article body.")))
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
                 `((rest_id . "99") (article (article_results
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
                 `((rest_id . "99") (article (article_results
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

(ert-deftest chirp-view-current-entry-overlay-tracks-active-entry ()
  "Active entry highlighting follows point after a view is redrawn."
  (let ((tweets (list (chirp-test-make-tweet :id "100" :text "First" :author-name "Alice" :author-handle "alice")
                      (chirp-test-make-tweet :id "101" :text "Second" :author-name "Bob" :author-handle "bob"))))
    (chirp-render-test--with-view
      (chirp-render-insert-tweet-list tweets)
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
  (let ((media-list (cl-loop for i below 5 collect (list :type "photo" :url (format "img-%d.jpg" i)))))
    (with-temp-buffer
      (chirp-view-mode)
      (cl-letf (((symbol-function 'display-images-p) #'always)
                ((symbol-function 'chirp-media-thumbnail-image)
                 (lambda (media) `(image :type png :file ,(plist-get media :url))))
                ((symbol-function 'chirp-media-thumbnail-placeholder-image) #'ignore)
                ((symbol-function 'chirp-media-overflow-badge-image)
                 (lambda (count width height)
                   `(image :type svg :data ,(format "+%d" count) :width ,width :height ,height)))
                ((symbol-function 'chirp-render--thumbnail-row-metrics) (lambda (&rest _) '(20 . 75)))
                ((symbol-function 'chirp-render--media-grid-max-width) (lambda (&rest _) 270))
                ((symbol-function 'image-size)
                 (lambda (image &rest _)
                   (if (eq (plist-get (cdr image) :type) 'svg)
                       (cons (plist-get (cdr image) :width) (plist-get (cdr image) :height))
                     '(100 . 40)))))
        (let ((inhibit-read-only t)) (chirp-render-insert-media-strip media-list)))
      (let ((lines (split-string (buffer-string) "\n")))
        ;; 2 thumbnails (100px each) + `+3' badge (48px) + two 6px gaps = 260px <= 270px:
        ;; one 2-row band (5 chars/row: img, gap, img, gap, badge), ending with "\n\n".
        (should (equal (mapcar #'length lines) '(5 5 0 0))))
      (goto-char (point-min))
      (should (= (get-text-property (point) 'chirp-media-index) 0))
      (should (= (length (get-text-property (point) 'chirp-media-list)) 5))
      (forward-char 4)
      (should (= (get-text-property (point) 'chirp-media-index) 2))
      (should (= (length (get-text-property (point) 'chirp-media-list)) 5))
      (should (equal (plist-get (get-text-property (point) 'chirp-media-item) :url) "img-2.jpg")))))

(ert-deftest chirp-render-background-media-stays-with-its-author ()
  "Measuring a thumbnail in another window must preserve the insertion point."
  (save-window-excursion
    (let ((other (split-window-right))
          (chirp-show-avatars nil)
          (chirp-show-tweet-media t))
      (with-temp-buffer
        (set-window-buffer other (current-buffer))
        (chirp-view-mode)
        (cl-letf (((symbol-function 'display-images-p) #'always)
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
                   (lambda (&rest _) (ert-fail "Hidden view measured another window's font")))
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
        (cl-letf (((symbol-function 'display-graphic-p) #'always)
                  ((symbol-function 'display-images-p) #'always)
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
        (cl-letf (((symbol-function 'display-graphic-p) #'always)
                  ((symbol-function 'display-images-p) #'always)
                  ((symbol-function 'window-body-width)
                   (lambda (&optional window pixels)
                     (* (if pixels 8 1) (funcall body-width window))))
                  ((symbol-function 'chirp-render--thumbnail-row-metrics) (lambda (&rest _) '(20 . 75)))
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
          (cl-letf (((symbol-function 'display-images-p) #'always)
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
               (reply2 (chirp-test-make-tweet
                        :id "102" :text "Sibling reply" :reply-to-id "100"
                        :reply-to-handle "DingYi" :conversation-id "100"
                        :author-name "Carol" :author-handle "carol")))
    (chirp-render-test--with-view
      ;; The nearer author matches the root, but the explicit parent is 100.
      (setq reply1 (plist-put (plist-put reply1 :author-handle "dingyi") :conversation-id "100"))
      (chirp-render-insert-tweet-list (list parent reply1))
      (chirp-render-insert-tweet-list (list reply2) reply1)
      (goto-char (point-min))
      (should (search-forward "↳ replying to @dingyi" nil t))
      (should (search-forward "↳ replying to @DingYi" nil t))
      (should (equal (get-text-property (1- (point)) 'chirp-reply-parent-id) "100")))))

(ert-deftest chirp-render-pads-text-around-graphical-media ()
  "Graphical media blocks should add 0.25 line spacing against adjacent text."
  (let* ((fake-image '(image :type png :file "/tmp/fake.png"))
         (photo '((:type "photo" :url "https://example.com/photo.jpg")))
         (tweet `(:kind tweet :id "pad-1" :author-name "Phil" :author-handle "phil"
                  :text "Read https://example.com/post" :media ,photo
                  :quoted-tweet (:kind tweet :id "pad-2" :author-name "Bob" :author-handle "bob"
                                 :text "Quoted caption" :media ,photo)))
         (card-tweet '(:kind tweet :id "pad-3" :author-name "Alice" :author-handle "alice"
                       :text "Link intro"
                       :link-card (:url "https://example.com/story" :title "Story headline"
                                   :image-url "https://example.com/card.jpg")))
         (article-tweet '(:kind tweet :id "pad-4" :author-name "Cara" :author-handle "cara"
                          :text "Article intro" :article-title "Deep Dive"
                          :article-preview "Summary line"
                          :article-cover-url "https://example.com/cover.jpg")))
    (cl-letf (((symbol-function 'display-images-p) #'always)
              ((symbol-function 'chirp-media-avatar-image) #'ignore)
              ((symbol-function 'chirp-media-thumbnail-image) (lambda (&rest _) fake-image))
              ((symbol-function 'chirp-media-thumbnail-placeholder-image) #'ignore)
              ((symbol-function 'chirp-render--thumbnail-row-metrics) (lambda (&rest _) '(20 . 75)))
              ((symbol-function 'chirp-render--media-grid-max-width) (lambda (&rest _) 300))
              ((symbol-function 'image-size) (lambda (&rest _) '(80 . 40))))
      (with-temp-buffer
        (chirp-view-mode)
        (let ((inhibit-read-only t) (chirp-show-avatars t))
          (chirp-render-insert-tweet (append '(:retweeted-by "reposter") tweet)))
        (goto-char (point-min))
        (dolist (needle '("retweeted by @reposter" "Read https://example.com/post"))
          (should (search-forward needle nil t))
          (should (equal (get-text-property (point) 'line-spacing) chirp-render-media-line-spacing)))
        ;; Inside cards, spacing uses `line-height' so the left rail stays seamless.
        (should (search-forward "Quoted caption" nil t))
        (should-not (get-text-property (point) 'line-spacing))
        (should (equal (get-text-property (point) 'line-height)
                       `((nil . 1.0) (nil . ,(+ 1.0 chirp-render-media-line-spacing))))))
      ;; Link card and X Article covers pad both above and below without blank lines.
      (dolist (pair (list (cons card-tweet "Story headline") (cons article-tweet "Deep Dive")))
        (with-temp-buffer
          (chirp-view-mode)
          (let ((inhibit-read-only t)) (chirp-render-insert-tweet (car pair)))
          (let ((slices (chirp-test--slice-displays)))
            (should (= (length slices) 2))
            (should (equal (get-text-property (1- (caar slices)) 'line-spacing)
                           chirp-render-card-line-spacing))
            (goto-char (caar slices))
            (should (eq (get-text-property (line-end-position) 'line-height) t))
            (goto-char (caadr slices))
            (should-not (get-text-property (line-end-position) 'line-spacing))
            (should (equal (get-text-property (line-end-position) 'line-height)
                           `((nil . 1.0) (nil . ,(+ 1.0 chirp-render-media-line-spacing)))))
            (forward-line 1)
            (should (looking-at-p (regexp-quote (cdr pair)))))))
      ;; Existing blank line before media stays untouched; avatar strip pads above/below.
      (with-temp-buffer
        (chirp-view-mode)
        (let ((inhibit-read-only t))
          (insert "Paragraph\n\n")
          (chirp-render-insert-media-strip photo))
        (goto-char (point-min))
        (forward-line 1)
        (should-not (get-text-property (point) 'line-spacing)))
      (with-temp-buffer
        (chirp-view-mode)
        (let ((inhibit-read-only t) (chirp-show-avatars t))
          (insert "Reposted  1m\n")
          (chirp-render-insert-avatar-strip '((:handle "alice" :avatar-url "u")) ""))
        (goto-char (point-min))
        (dotimes (_ 2)
          (should (equal (get-text-property (line-end-position) 'line-spacing)
                         chirp-render-media-line-spacing))
          (forward-line 1))))
    ;; Terminal text placeholders do not add graphical line-spacing.
    (cl-letf (((symbol-function 'display-images-p) #'ignore))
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
    (chirp-cache-put "k1" 'updated table 3)
    (chirp-cache-put "k2" 2 table 3)
    (chirp-cache-put "k3" 3 table 3)
    (should (= (hash-table-count table) 3))
    (chirp-cache-put "k4" 4 table 3)
    (should (= (hash-table-count table) 3))
    (should (eq (gethash "k1" table :missing) :missing))
    (should (equal (gethash "k2" table) 2))
    (should (equal (gethash "k4" table) 4))
    ;; External clrhash and reversed re-insertion keep true FIFO.
    (clrhash table)
    (chirp-cache-put "k3" 30 table 2)
    (chirp-cache-put "k1" 10 table 2)
    (chirp-cache-put "k2" 20 table 2)
    (should (eq (gethash "k3" table :missing) :missing))
    (should (equal (gethash "k1" table) 10))
    (should (equal (gethash "k2" table) 20))
    ;; Sweeping removes matching keys cleanly without accumulating stale queue entries.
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
      (chirp-cache-sweep table #'always))
    (should (= (hash-table-count table) 0))
    (should-not (gethash table chirp--cache-queues))
    ;; Queue compaction during insert preserves FIFO order for surviving + new keys.
    (chirp-cache-put "anchor" 'a table 3)
    (dotimes (i 15)
      (let ((k (format "churn-%d" i)))
        (chirp-cache-put k i table 3)
        (remhash k table)))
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
  (let ((full-redraws 0))
    (with-temp-buffer
      (chirp-media-view-mode)
      (let ((inhibit-read-only t)) (insert "Preview loading...\n"))
      (setq-local chirp--rerender-function (lambda () (cl-incf full-redraws)))
      (setq-local chirp--pending-redraw '("/tmp/photo.jpg"))
      (chirp--run-pending-redraw (current-buffer))
      (should (= full-redraws 1)))))

(ert-deftest chirp-render-upgraded-cards-and-thread-visuals ()
  "Quote, link, article, thread, and separator visuals should render structured cards."
  (let* ((chirp-show-avatars t) (chirp-show-tweet-media t) (chirp-show-entry-separators t)
         (avatar-sizes nil)
         (quote-post
          (chirp-test-make-tweet
           :id "10" :author-name "Alice" :author-handle "alice" :text "Take a look"
           :quoted-tweet
           (chirp-test-make-tweet
            :id "11" :author-name "Bob" :author-handle "bob"
            :author-avatar-url "https://pbs.twimg.com/profile_images/bob.jpg"
            :created-at "2026-12-01T12:00:00Z" :text "Quoted insight @carol"
            :media '((:type "photo" :url "https://pbs.twimg.com/media/q.jpg")))))
         (link-post
          (chirp-test-make-tweet
           :id "20" :text "Read this"
           :link-card '(:url "https://example.org/post" :title "Example Post"
                        :description "Summary line")))
         (article-post
          (chirp-test-make-tweet
           :id "30" :text "Article lead"
           :article-title "Deep Essay" :article-preview "Preview text"))
         (ancestor (chirp-test-make-tweet :id "1" :author-handle "root" :text "Root"))
         (focus (chirp-test-make-tweet :id "2" :author-handle "mid" :reply-to-id "1"
                                       :reply-to-handle "root" :text "Focused"))
         (reply (chirp-test-make-tweet :id "3" :author-handle "leaf" :reply-to-id "2"
                                       :reply-to-handle "mid" :text "Child reply")))
    (cl-letf (((symbol-function 'display-graphic-p) #'always)
              ((symbol-function 'display-images-p) #'always)
              ((symbol-function 'chirp-media-avatar-image)
               (lambda (_url &optional size)
                 (push size avatar-sizes)
                 '(image :type svg :data "<svg/>" :width 16 :height 16)))
              ((symbol-function 'chirp-media-thumbnail-image)
               (lambda (&rest _) '(image :type png :width 48 :height 32)))
              ((symbol-function 'chirp-render--thumbnail-row-metrics) (lambda (&rest _) '(16 . 75)))
              ((symbol-function 'chirp-render--media-grid-max-width) (lambda (&rest _) 400)))
      (with-temp-buffer
        (chirp-view-mode)
        (let ((inhibit-read-only t))
          (chirp-render-insert-tweet-list (list quote-post link-post article-post)))
        (should (memq 16 avatar-sizes))
        (goto-char (point-min))
        (dolist (spec '(("Quoted insight" chirp-quote-border nil)
                        ("↗ example.org" chirp-link-card-border t)
                        ("Deep Essay" chirp-article-card-border t)))
          (pcase-let ((`(,needle ,border ,card-face-p) spec))
            (should (search-forward needle nil t))
            (let* ((lp (get-text-property (line-beginning-position) 'line-prefix))
                   (idx (string-search "▎" lp)))
              (should idx)
              (should (equal (get-text-property idx 'display lp) '(space :width (3))))
              (should (equal (get-text-property idx 'face lp)
                             `(:inverse-video t :underline nil :overline nil
                               :strike-through nil :box nil :inherit ,border))))
            (when card-face-p
              (should (chirp-test--face-member-p
                       'chirp-card-block (get-text-property (match-beginning 0) 'face)))
              (should (eq (get-text-property (match-beginning 0) 'pointer) 'hand)))
            ;; Left-rail cards must avoid `mouse-face' so hover does not erase the bar.
            (should-not (text-property-any (line-beginning-position) (line-end-position)
                                           'mouse-face 'highlight))))
        ;; Article title spacing converts proportionally (not >1.5x line height).
        (let ((lh (get-text-property (line-end-position) 'line-height)))
          (should-not (get-text-property (line-end-position) 'line-spacing))
          (should (consp lh))
          (should (< (cdr (cadr lh)) 1.5)))
        (let* ((sep (text-property-any (point-min) (point-max) 'face 'chirp-entry-separator))
               (ov (and sep (car (overlays-at sep))))
               (after (and ov (overlay-get ov 'after-string))))
          (should sep)
          (should-not (get-text-property sep 'display))
          (should (overlay-get ov 'evaporate))
          (should (equal (get-text-property 0 'display after)
                         '(space :align-to (- right 1))))
          (should (eq (get-text-property 0 'face after) 'chirp-entry-separator))))
      (let ((sub-reply (chirp-test-make-tweet :id "4" :author-handle "sub" :reply-to-id "3"
                                              :reply-to-handle "leaf" :text "Follow-up reply"))
            (related (chirp-test-make-tweet :id "5" :author-handle "rec" :text "Related post"
                                            :timeline-context 'related)))
        (with-temp-buffer
          (chirp-view-mode)
          (let ((inhibit-read-only t))
            (chirp-render-insert-tweet-list
             (list ancestor focus) nil "2" nil (list (cons ancestor 'ancestor) (cons focus 'focus)))
            (chirp-render-insert-replies-heading)
            (chirp-render-insert-tweet-list (list reply sub-reply) focus "2")
            (chirp-render-insert-related-heading)
            (chirp-render-insert-tweet-list (list related) nil "2"))
          (goto-char (point-min))
          ;; No orphan vertical connector tick or divider between ancestor and focus.
          (should-not (search-forward "│" nil t))
          (should (search-forward "↳ replying to @root" nil t))
          (should-not (string-search "above" (buffer-string)))
          (should (search-forward "Focused" nil t))
          (should-not (text-property-any (point-min) (point) 'face 'chirp-entry-separator))
          (let ((lp (or (get-text-property (line-beginning-position) 'line-prefix) "")))
            (should-not (string-search "▎" lp))
            (should-not (string-search "│" lp)))
          ;; Replies heading is fused into a full-width horizontal divider.
          (should (search-forward "  Replies  " nil t))
          (let* ((bol (line-beginning-position))
                 (eol (line-end-position))
                 (ov-l (car (overlays-at bol)))
                 (ov-r (car (overlays-at (1- eol)))))
            (should (get-text-property bol 'chirp-replies-section-heading))
            (should (equal (get-text-property 0 'face (overlay-get ov-l 'after-string))
                           'chirp-entry-separator))
            (should (equal (get-text-property 0 'display (overlay-get ov-r 'after-string))
                           '(space :align-to (- right 1)))))
          ;; Direct reply to focus is full-width without a redundant replying-to line;
          ;; its follow-up sub-reply indents, links via `↳ replying to @leaf', and omits the divider.
          (should (search-forward "Child reply" nil t))
          (let ((p-reply (chirp-entry-position-by-id "3"))
                (p-sub (chirp-entry-position-by-id "4")))
            (should-not (get-text-property p-reply 'line-prefix))
            (should-not (string-search "replying to @mid" (buffer-substring p-reply p-sub)))
            (should-not (text-property-any p-reply p-sub 'face 'chirp-entry-separator)))
          (should (search-forward "↳ replying to @leaf" nil t))
          (should (search-forward "Follow-up reply" nil t))
          (let ((lp (get-text-property (line-beginning-position) 'line-prefix)))
            (should (string-prefix-p "  " lp))
            (should-not (string-search "│" lp)))
          ;; Related tweets fuses with the trailing separator of the last reply (no double line).
          (let* ((p-sub (chirp-entry-position-by-id "4"))
                 (rel-pos (text-property-any (point-min) (point-max) 'chirp-related-heading t)))
            (should rel-pos)
            (should-not (text-property-any p-sub rel-pos 'face 'chirp-entry-separator))
            (chirp-render-refresh-entries '("4"))
            (let ((rel-after (text-property-any (point-min) (point-max) 'chirp-related-heading t)))
              (should-not (text-property-any (chirp-entry-position-by-id "4") rel-after
                                             'face 'chirp-entry-separator))))))
      ;; Timeline reply chains render as one unit with no separator between parent and reply,
      ;; including when the reply arrives on the next page.
      (let ((other (chirp-test-make-tweet :id "9" :author-handle "other" :text "Next topic")))
        (with-temp-buffer
          (chirp-view-mode)
          (let ((inhibit-read-only t))
            (chirp-render-insert-tweet-list (list ancestor focus other)))
          (let ((p1 (chirp-entry-position-by-id "1"))
                (p2 (chirp-entry-position-by-id "2"))
                (p9 (chirp-entry-position-by-id "9")))
            (should-not (text-property-any p1 p2 'face 'chirp-entry-separator))
            (should (text-property-any p2 p9 'face 'chirp-entry-separator))))
        (with-temp-buffer
          (chirp-view-mode)
          (let ((inhibit-read-only t))
            (chirp-render-insert-tweet-list (list ancestor))
            (chirp-render-append-tweet-list (current-buffer) (list ancestor focus other)))
          (let ((p1 (chirp-entry-position-by-id "1"))
                (p2 (chirp-entry-position-by-id "2"))
                (p9 (chirp-entry-position-by-id "9")))
            (should-not (text-property-any p1 p2 'face 'chirp-entry-separator))
            (should (text-property-any p2 p9 'face 'chirp-entry-separator))
            ;; Refitting the first post must not reintroduce the stripped separator.
            (chirp-render-refresh-entries '("1"))
            (should-not (text-property-any (chirp-entry-position-by-id "1")
                                           (chirp-entry-position-by-id "2")
                                           'face 'chirp-entry-separator))))))))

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
