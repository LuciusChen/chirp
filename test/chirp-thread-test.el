;;; chirp-thread-test.el --- Tests for Chirp thread loading -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'chirp-test-helpers
         (expand-file-name "chirp-test-helpers"
                           (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name))))
(require 'chirp-thread)
(require 'chirp-timeline)

(ert-deftest chirp-thread-views-quotes-of-the-focus-post ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((post (list :kind 'tweet :id "42" :quote-count nil :retweet-count 0))
            (reply '(:kind tweet :id "43" :text "Reply")) queries)
        (cl-letf (((symbol-function 'chirp-backend-search)
                   (lambda (query ok &rest _) (push query queries) (funcall ok nil nil)))
                  ((symbol-function 'chirp-backend-retweeters)
                   (lambda (&rest _) (ert-fail "Unexpected repost request"))))
          (chirp-thread--render-view (current-buffer) "Thread" #'ignore (list post reply))
          (goto-char (text-property-any (point-min) (point-max) 'chirp-profile-view-mode 'quotes))
          (call-interactively (key-binding (kbd "RET")))
          (should (string-search "No quotes yet." (buffer-string)))
          (should (eq (get-text-property (point) 'chirp-profile-view-mode) 'quotes))
          (should (chirp-entry-position-by-id "42"))
          (chirp-thread--render-view (current-buffer) "Thread" #'ignore (list post reply))
          (goto-char (chirp-entry-position-by-id "43"))
          (call-interactively #'chirp-view-quotes)
          (setf (plist-get post :quote-count) 0)
          (call-interactively #'chirp-view-reposts)
          (should (string-search "No reposts yet." (buffer-string)))
          (should (eq (get-text-property (point) 'chirp-profile-view-mode) 'reposts))
          (call-interactively #'chirp-view-quotes)
          (should (string-search "No quotes yet." (buffer-string)))
          (should (equal queries '("quoted_tweet_id:42" "quoted_tweet_id:42")))
          (funcall chirp--refresh-function)
          (should (= 3 (length queries)))
          (cl-letf (((symbol-function 'chirp-backend-thread)
                     (lambda (_ ok _fail) (funcall ok (list post reply) nil))))
            (chirp-view-replies)
            (should (eq (get-text-property (point) 'chirp-profile-view-mode) 'replies))))))))

(ert-deftest chirp-thread-continues-replies-and-can-retry ()
  "A failed page remains retryable, and repeated entries are displayed once."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (chirp-thread-spam-keywords nil)
          (focus '(:id "1" :text "First" :kind tweet))
          (reply '(:id "2" :text "Reply" :kind tweet))
          calls success failure rendered)
      (cl-letf (((symbol-function 'chirp-backend-thread)
                 (lambda (_target ok err &optional cursor)
                   (push cursor calls)
                   (setq success ok failure err)))
                ((symbol-function 'chirp-thread--render-view)
                 (lambda (_buffer _title _refresh tweets &rest _args)
                   (setq rendered (mapcar #'chirp-tweet-key tweets))))
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                ((symbol-function 'chirp-display-buffer) #'ignore))
        (chirp-thread-open "1" "1" buffer)
        (funcall success (list focus)
                 '(("pagination" . (("nextCursor" . "page2")))))
        (chirp-load-more)
        (chirp-load-more)
        (should (equal calls '("page2" nil)))
        (funcall failure "Page unavailable")
        (chirp-load-more)
        (funcall success (list focus reply) nil)
        (should (equal rendered '("1" "2")))
        (chirp-load-more)
        (should (equal calls '("page2" "page2" nil)))))))

(ert-deftest chirp-thread-open-renders-seed-focus-tweet-before-network-thread-load ()
  "Opening a thread from a visible tweet should render that tweet immediately."
  (with-temp-buffer
    (let ((focus '(:kind tweet :id "123" :text "Focus tweet ending" :preview-length 5))
          thread-callback)
      (cl-letf (((symbol-function 'chirp-backend-thread)
                 (lambda (_ cb &optional _) (setq thread-callback cb)))
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                ((symbol-function 'chirp-display-buffer) #'ignore))
        (chirp-thread-open focus "123" (current-buffer))
        (should (string-search "Focus tweet ending" (buffer-string)))
        (funcall thread-callback (list focus '(:kind tweet :id "456" :text "Reply")) nil)
        (should (string-search "Focus tweet ending" (buffer-string)))
        (should (chirp-entry-position-by-id "456"))
        (should-not (string-search "Show more" (buffer-string)))))))

(ert-deftest chirp-thread-open-retains-the-richest-article-response ()
  "Keep the readable seed while loading and enrich it in either callback order."
  (let* ((seed (chirp-normalize-tweet
                '((rest_id . "123") (article (article_results
                                              (result (title . "Article") (plain_text . "Fallback")))))))
         (preview '(:kind tweet :id "123" :article-title "Edited" :like-count 42))
         (rich '(:kind tweet :id "123" :article-body ((:type paragraph :text "Full"))))
         article-callback thread-callback rendered)
    (dolist (order '(article-first thread-first plain-last fresh-plain))
      (with-temp-buffer
        (cl-letf (((symbol-function 'chirp-backend-article)
                   (lambda (_id cb &optional _) (should-not article-callback) (setq article-callback cb)))
                  ((symbol-function 'chirp-backend-thread)
                   (lambda (_id cb &optional _) (setq thread-callback cb)))
                  ((symbol-function 'chirp-thread--render-view)
                   (lambda (_ _ _ ordered &rest _) (setq rendered ordered)))
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
          (setq article-callback nil)
          (chirp-thread-open seed "123" (current-buffer))
          (should (equal (chirp-tweet-article-body (car rendered)) "Fallback"))
          (pcase order
            ('article-first
             (funcall article-callback rich nil)
             (funcall thread-callback (list preview) nil))
            ('thread-first
             (funcall thread-callback (list preview) nil)
             (should (equal (chirp-tweet-article-body (car rendered)) "Fallback"))
             (should (equal (plist-get (car rendered) :article-title) "Edited"))
             (funcall article-callback rich nil))
            ('plain-last
             (funcall thread-callback (list (append '(:like-count 42) rich)) nil)
             (funcall article-callback seed nil))
            ('fresh-plain
             (funcall thread-callback
                      (list (append preview '(:article-text "New body" :article-plain-p t))) nil)
             (should (equal (plist-get (car rendered) :article-title) "Edited"))))
          (if (eq order 'fresh-plain)
              (should (equal (chirp-tweet-article-body (car rendered)) "New body"))
            (should (equal (chirp-tweet-article-body (car rendered) t) (plist-get rich :article-body))))
          (should (= (plist-get (car rendered) :like-count) 42)))))))

(ert-deftest chirp-thread-open-filters-keyword-spam-replies ()
  "Thread loading should hide matching replies without hiding the focus tweet."
  (with-temp-buffer
    (let ((chirp-thread-spam-keywords '("dm me" "t.me/" "推广昵称" "  "))
          (chirp-thread-spam-rules-file nil)
          thread-callback rendered)
      (cl-letf (((symbol-function 'chirp-begin-background-request) (lambda (_ _) 'thread-token))
                ((symbol-function 'chirp-request-current-p) (lambda (_ tok) (eq tok 'thread-token)))
                ((symbol-function 'chirp-backend-thread) (lambda (_ cb &optional _) (setq thread-callback cb)))
                ((symbol-function 'chirp-backend-article) #'ignore)
                ((symbol-function 'chirp-thread--render-view)
                 (lambda (_ _ _ ordered &rest _) (setq rendered ordered)))
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                ((symbol-function 'chirp-display-buffer) #'ignore))
        (chirp-thread-open '(:kind tweet :id "123" :text "DM me is quoted in the focus")
                           "123" (current-buffer))
        (should (functionp thread-callback))
        (funcall thread-callback
                 (list '(:kind tweet :id "123" :text "DM me is quoted in the focus")
                       '(:kind tweet :id "spam-text" :text "Please DM ME for support")
                       '(:kind tweet :id "spam-url" :text "More details" :urls ("https://t.me/example"))
                       '(:kind tweet :id "spam-author" :text "Ordinary reply" :author-name "这是推广昵称")
                       '(:kind tweet :id "related" :text "DM me for context" :timeline-context related)
                       '(:kind tweet :id "legit" :text "Useful reply"))
                 nil)
        (should (equal (mapcar #'chirp-tweet-key rendered) '("123" "related" "legit")))))))

(ert-deftest chirp-thread-user-spam-rules-scope-and-disable ()
  "Persistent rules should share reply scope and disable when keywords are nil."
  (let ((chirp-thread-spam-rules-file (expand-file-name "spam-rules" chirp-cache-directory)))
    (make-directory chirp-cache-directory t)
    (with-temp-file chirp-thread-spam-rules-file
      (insert "local phrase\nPromo Name\nspam_handle\n"))
    (let ((chirp-thread-spam-keywords '("built-in phrase")))
      (should (equal (mapcar #'chirp-tweet-key
                             (car (chirp-spam-rules-partition-replies
                                   (list '(:id "focus" :text "built-in phrase")
                                         '(:id "built-in" :text "contains BUILT-IN PHRASE")
                                         '(:id "text" :text "contains LOCAL PHRASE")
                                         '(:id "name" :text "ordinary" :author-name "Promo Name 01")
                                         '(:id "handle" :text "ordinary" :author-handle "Spam_Handle_01")
                                         '(:id "related" :text "local phrase" :timeline-context related)
                                         '(:id "legit" :text "ordinary" :author-name "Alice")))))
                     '("focus" "related" "legit"))))
    (let ((chirp-thread-spam-keywords nil)
          (tweets '((:id "focus" :text "ordinary") (:id "reply" :text "local phrase"))))
      (should (equal (chirp-spam-rules-partition-replies tweets) (cons tweets nil))))))

(ert-deftest chirp-thread-add-spam-rule-persists-deduplicates-and-rejects-comments ()
  "Adding a rule should persist once, reject comments, and refresh only for new rules."
  (let ((chirp-thread-spam-rules-file (expand-file-name "add-rules" chirp-cache-directory))
        (chirp-thread-spam-keywords '("built-in"))
        (refresh-count 0) initial-input)
    (make-directory chirp-cache-directory t)
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "# ignored")))
      (should-error (chirp-thread-add-spam-rule) :type 'user-error)
      (should-not (file-exists-p chirp-thread-spam-rules-file)))
    (with-temp-buffer
      (chirp-view-mode)
      (setq-local chirp-spam-rules-reapply-function (lambda () (cl-incf refresh-count)))
      (let ((inhibit-read-only t)) (insert "Selected phrase"))
      (set-mark (point-min))
      (activate-mark)
      (let ((transient-mark-mode t))
        (cl-letf (((symbol-function 'read-string)
                   (lambda (_ &optional initial &rest _)
                     (setq initial-input initial)
                     "Selected phrase")))
          (chirp-thread-add-spam-rule)
          (should (equal initial-input "Selected phrase"))
          (should (= refresh-count 1))
          (with-temp-buffer
            (insert-file-contents chirp-thread-spam-rules-file)
            (should (equal (buffer-string) "Selected phrase\n")))
          (chirp-thread-add-spam-rule)
          (should (= refresh-count 1))
          (with-temp-buffer
            (insert-file-contents chirp-thread-spam-rules-file)
            (should (equal (buffer-string) "Selected phrase\n"))))))))

(ert-deftest chirp-content-rule-capture-starts-empty-or-with-the-link-domain ()
  "Capture only an explicit selection or link, even inside a full tweet."
  (with-temp-buffer
    (chirp-view-mode)
    (let ((inhibit-read-only t) prompts)
      (insert (propertize "ordinary post text" 'chirp-entry-item
                          '(:kind tweet :text "ordinary post text")))
      (insert (propertize " website" 'chirp-link-url "https://example.com/post"))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_ initial &rest _) (push initial prompts) "@alice")))
        (goto-char (point-min))
        (should-error (call-interactively #'chirp-thread-add-spam-rule) :type 'user-error)
        (goto-char (point-max))
        (should-error (call-interactively #'chirp-thread-add-spam-rule) :type 'user-error)
        (should (equal prompts '("host:example.com" nil)))))))

(ert-deftest chirp-rules-edit-scopes-and-inherit-new-defaults ()
  "Native saving should preserve local changes as the package defaults evolve."
  (let* ((file (expand-file-name "edit-rules" chirp-cache-directory))
         (chirp-thread-spam-rules-file file)
         (chirp-thread-spam-keywords '("narrow" "broaden" ("a" "b") "keep")))
    (make-directory chirp-cache-directory t)
    (unwind-protect
        (save-window-excursion
          (with-temp-file file (insert "# my comment\n@legacy\nold mute\n"))
          (chirp-thread-edit-spam-rules)
          (should (derived-mode-p 'text-mode))
          (let ((button (next-button (point-min))) opened)
            (cl-letf (((symbol-function 'browse-url) (lambda (url) (setq opened url))))
              (button-activate button)
              (should (string-suffix-p "?template=spam-rule.yml" opened))))
          (search-forward "narrow") (replace-match "specific")
          (search-forward "broaden") (delete-region (line-beginning-position) (line-beginning-position 2))
          (goto-char (point-max)) (insert "broaden\n")
          (call-interactively (key-binding (kbd "C-x C-s")))
          (let ((disk (with-temp-buffer (insert-file-contents file) (buffer-string))))
            (should (string-match-p "# my comment\n@legacy\nold mute\nbroaden" disk))
            (should-not (string-match-p "keep\\|a && b" disk)))
          (setq chirp-thread-spam-keywords (cons "new default" chirp-thread-spam-keywords))
          (revert-buffer t t)
          (should (derived-mode-p 'text-mode))
          (let ((replies (list '(:id "focus") '(:id "n" :text "narrow")
                               '(:id "s" :text "specific") '(:id "b" :text "broaden")
                               '(:id "u" :text "new default") '(:id "k" :text "keep")
                               '(:id "f" :text "specific" :author-following-p t))))
            (should (equal (mapcar #'chirp-tweet-key (car (chirp-spam-rules-partition-replies replies)))
                           '("focus" "n" "f")))
            (should (equal (mapcar #'chirp-tweet-key (chirp-thread-filter-user-tweets replies))
                           '("focus" "n" "s" "u" "k" "f"))))
          (goto-char (point-max)) (insert "/[/\n")
          (should-error (save-buffer) :type 'user-error)
          (should (looking-at-p (regexp-quote "/[/")))
          (should (buffer-modified-p))
          (with-temp-buffer (insert-file-contents file)
                            (should-not (search-forward "/[/" nil t))))
      (when-let* ((buf (find-buffer-visiting file)))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)))))

(defun chirp-thread-test--matched-rule (reply)
  "Return the rule that hides REPLY in a thread with a neutral focus post."
  (let ((chirp-thread-spam-rules-file nil))
    (cdadr (chirp-spam-rules-partition-replies (list '(:id "focus") reply)))))

(ert-deftest chirp-thread-default-spam-rules-have-no-redundant-overlap ()
  (dolist (rule chirp-spam-rules-default)
    (let ((reply (list :text (string-join (ensure-list rule) " · ")))
          (chirp-thread-spam-keywords (cl-remove rule chirp-spam-rules-default :count 1 :test #'equal)))
      (ert-info ((format "Another default matches %S" rule))
        (should-not (chirp-thread-test--matched-rule reply))))))

(ert-deftest chirp-thread-default-spam-rules-match-collected-variants ()
  "Default spam rules should match collected evasive variants."
  (dolist (text '("线下sao货没人pK比她sao😂👌 y7N"
                  "线下sao货pK比她sao🎍🎼比我骚的没我好看"
                  "比我好看的没我骚🎍🎼比我骚的没我好看"
                  "我果然太涩了🌜🤲有人想锐评一下我的福嘛"
                  "FoxLink🚀银狐全球高速连接"
                  "体制内幼师🌻📣sao的很Q1"
                  "三网优化专线" "刚放个人主页上了" "比她好看的没她骚" "我福不黑不信你看"
                  "应该没人比我玩的开" "應該沒人比我玩得開" "返佣" "只入身体，不入生活"
                  "check my bio asappp" "dm me or follow back"
                  "no upfront payment is required until after a successful recovery"))
    (should (chirp-thread-test--matched-rule (list :text text))))
  (dolist (text '("我是一名体制内幼师"
                  "空投详情现已公布" "更多详情请查看公告"
                  "主页" "私信" "微信" "带单" "稳赚" "空投" "DM me"))
    (should-not (chirp-thread-test--matched-rule (list :text text)))))

(ert-deftest chirp-thread-default-spam-rules-match-collected-author-variants ()
  "Default spam rules should match collected author-name templates."
  (dolist (name '("深币Deepcoin93%大户返佣"
                  "FoxLink银狐全球高速连接"
                  "草莓熊🍑找炮友🍑点主页🍑"
                  "方露🌸同城上门♥线下选妃"
                  "返85 Gate·Visa卡可领"
                  "返佣85·Gate｜Visa卡免费"
                  "👈催情💊春💊男用💊听话 🧳 🎌 🍀"))
    (should
     (chirp-thread-test--matched-rule
      (list :text "普通回复" :author-name name))))
  (dolist (text '("只入身体🌱🪐不入生活。"
                  "只入身体🍁🍁不入生活。"))
    (should (chirp-thread-test--matched-rule (list :text text))))
  (dolist (name '("FoxLink 服务"
                  "银狐读书会"
                  "Deepcoin 使用体验"
                  "Gate 平台"
                  "Visa卡可领"
                  "同城生活"
                  "请勿轻信催情药"))
    (should-not
     (chirp-thread-test--matched-rule
      (list :text "普通回复" :author-name name)))))

(ert-deftest chirp-thread-spam-groups-and-author-identity ()
  "Grouped rules should require every fragment and inspect author names/handles."
  (let ((chirp-thread-spam-keywords '(("体制内幼师" "sao的很") "推广昵称" "spam_handle")))
    (should (chirp-thread-test--matched-rule '(:text "体制内幼师🌻📣sao的很Q1")))
    (should-not (chirp-thread-test--matched-rule '(:text "体制内幼师的日常")))
    (should-not (chirp-thread-test--matched-rule '(:text "这个说法 sao的很")))
    (should (chirp-thread-test--matched-rule '(:text "普通回复" :author-name "这是推广昵称" :author-handle "alice")))
    (should (chirp-thread-test--matched-rule '(:text "普通回复" :author-name "Alice" :author-handle "Spam_Handle_01")))
    (should-not (chirp-thread-test--matched-rule '(:text "普通回复" :author-name "Alice" :author-handle "alice")))
    (should-not (chirp-thread-test--matched-rule
                 '(:text "推广昵称" :author-name "推广昵称" :author-handle "spam_handle"
                   :timeline-context related)))))

(ert-deftest chirp-thread-spam-filter-protects-op-self-and-followed-authors ()
  "Built-in spam rules should never hide OP, self, or followed replies."
  (let ((chirp-thread-spam-keywords '("返佣")) (chirp-thread-spam-rules-file nil))
    (pcase-let* ((tweets (list '(:id "focus" :text "Topic" :author-handle "op_user")
                               '(:id "op-reply" :text "警惕返佣骗局" :author-handle "OP_USER")
                               '(:id "self-reply" :text "我也遇到返佣" :author-handle "me" :author-self-p t)
                               '(:id "friend-reply" :text "返佣都是坑" :author-handle "friend" :author-following-p t)
                               '(:id "stranger-spam" :text "返佣85" :author-handle "bot")))
                 (`(,visible . ,hidden) (chirp-spam-rules-partition-replies tweets)))
      (should (equal (mapcar #'chirp-tweet-key visible) '("focus" "op-reply" "self-reply" "friend-reply")))
      (should (equal (mapcar (lambda (e) (cons (chirp-tweet-key (car e)) (cdr e))) hidden)
                     '(("stranger-spam" . "返佣")))))))

(ert-deftest chirp-thread-spam-filter-inspects-bio-quoted-tweet-and-evasive-text ()
  "Matcher should inspect author bios and quoted tweets while defeating text evasion."
  (let ((chirp-thread-spam-keywords '("返佣" ("体制内幼师" "sao的很")))
        (chirp-thread-spam-rules-file nil))
    (should (equal (chirp-thread-test--matched-rule '(:text "确实不错" :author-handle "bot1" :author-bio "大户返佣私信")) "返佣"))
    (should (equal (chirp-thread-test--matched-rule
                    '(:text "看这个" :author-handle "bot2" :quoted-tweet (:text "高额返佣渠道" :author-handle "promo")))
                   "返佣"))
    (should (chirp-thread-test--matched-rule (list :text (concat "体\u200b制内幼师\nｓａｏ\ufeff的很"))))))

(ert-deftest chirp-thread-spam-filter-supports-handle-host-and-regexp-rules ()
  "Rule syntax should support `@handle', `host:', `A && B', and `/regexp/'."
  (let ((chirp-thread-spam-keywords
         '("@spam_bot" "host:t.me" "找炮友 && 点主页" "/应该没人比[我她]玩得?更?开/" "/[invalid-regex/"))
        (chirp-thread-spam-rules-file nil))
    (should (equal (chirp-thread-test--matched-rule '(:text "hi" :author-handle "SPAM_BOT")) "@spam_bot"))
    (should-not (chirp-thread-test--matched-rule '(:text "talking about spam_bot" :author-handle "spam_bot_fan")))
    (should (equal (chirp-thread-test--matched-rule '(:text "join" :urls ("https://sub.t.me/channel"))) "host:t.me"))
    (should-not (chirp-thread-test--matched-rule '(:text "mentioning t.me" :urls ("https://example.com/?q=t.me"))))
    (should (equal (chirp-thread-test--matched-rule '(:text "找炮友 请点主页")) "找炮友 && 点主页"))
    (should-not (chirp-thread-test--matched-rule '(:text "点主页看看")))
    (should (equal (chirp-thread-test--matched-rule '(:text "应该没人比她玩得更开")) "/应该没人比[我她]玩得?更?开/"))))

(ert-deftest chirp-thread-appends-siblings-with-the-same-layout-as-a-redraw ()
  (with-temp-buffer
    (let ((focus '(:kind tweet :id "1" :author-handle "root"))
          (first '(:kind tweet :id "2" :author-handle "alice" :reply-to-id "1" :text "First reply"))
          (sub '(:kind tweet :id "3" :reply-to-id "2" :text "Follow-up reply"))
          (second '(:kind tweet :id "5" :reply-to-id "1" :text "Another reply"))
          (related '(:kind tweet :id "4" :timeline-context related :text "Another topic"))
          (chirp-thread-spam-rules-file nil)
          success)
      (cl-letf (((symbol-function 'chirp-backend-thread) (lambda (_ ok &rest _) (setq success ok)))
                ((symbol-function 'chirp-display-buffer) #'ignore)
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
        (chirp-thread-open "1" "1" (current-buffer))
        (funcall success (list focus) '(("pagination" ("nextCursor" . "first"))))
        (chirp-load-more)
        (funcall success (list focus) '(("pagination" ("nextCursor" . "second"))))
        (should-not (text-property-any (point-min) (point-max) 'chirp-replies-heading t))
        (chirp-load-more)
        (funcall success (list first) '(("pagination" ("nextCursor" . "next"))))
        (chirp-load-more)
        (funcall success (list sub second related) nil)
        (goto-char (chirp-entry-position-by-id "3"))
        (search-forward "↳ replying to @alice")
        (should (equal (get-text-property (1- (point)) 'chirp-reply-parent-id) "2"))
        (should-not (string-search "replying to @root" (buffer-string)))
        (let ((paged (buffer-string)))
          (funcall chirp--rerender-function)
          (should (equal-including-properties paged (buffer-string))))))))

(ert-deftest chirp-thread-groups-related-tweets-across-pages ()
  "Keep later replies before one related section, including after a redraw."
  (with-temp-buffer
    (let ((focus '(:kind tweet :id "1" :text "Focus post"))
          (first '(:kind tweet :id "2" :text "First suggestion" :timeline-context related))
          (second '(:kind tweet :id "3" :text "Next suggestion" :timeline-context related))
          (reply '(:kind tweet :id "4" :text "Late reply"))
          (chirp-thread-spam-keywords nil) success)
      (cl-letf (((symbol-function 'chirp-backend-thread) (lambda (_ ok &rest _) (setq success ok)))
                ((symbol-function 'chirp-display-buffer) #'ignore)
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
        (chirp-thread-open "1" "1" (current-buffer))
        (funcall success (list focus) '(("pagination" ("nextCursor" . "a"))))
        (should-not (text-property-any (point-min) (point-max) 'chirp-related-heading t))
        (dolist (page (list (cons first "b") (cons second "c") (list reply)))
          (chirp-load-more)
          (funcall success (list (car page)) `(("pagination" ("nextCursor" . ,(cdr page)))))
          (should (= 1 (how-many "Related tweets" (point-min) (point-max)))))
        (goto-char (point-min))
        (dolist (text '("Focus post" "Late reply" "Related tweets" "First suggestion" "Next suggestion"))
          (search-forward text))
        (let ((paged (buffer-string)))
          (funcall chirp--rerender-function)
          (should (equal-including-properties paged (buffer-string))))))))

(ert-deftest chirp-thread-keeps-related-heading-when-focus-post-deleted ()
  "Deleting the focus post must keep remaining related tweets under their heading."
  (with-temp-buffer
    (let ((focus '(:kind tweet :id "1" :text "Focus post"))
          (related '(:kind tweet :id "2" :text "Suggested post" :timeline-context related))
          (chirp-thread-spam-keywords nil) success)
      (cl-letf (((symbol-function 'chirp-backend-thread) (lambda (_ ok &rest _) (setq success ok)))
                ((symbol-function 'chirp-display-buffer) #'ignore)
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
        (chirp-thread-open "1" "1" (current-buffer))
        (funcall success (list focus related) nil)
        (should (= 1 (how-many "Related tweets" (point-min) (point-max))))
        (puthash "1" t chirp-deleted-posts)
        (funcall chirp--rerender-function)
        (should-not (string-match-p "Focus post" (buffer-string)))
        (should (= 1 (how-many "Related tweets" (point-min) (point-max))))
        (goto-char (point-min))
        (search-forward "Related tweets")
        (search-forward "Suggested post")))))

(ert-deftest chirp-thread-appends-related-tweets-incrementally-with-collapsed-replies ()
  "Appending related tweets must not redraw the thread when collapsed reply count is unchanged."
  (with-temp-buffer
    (let* ((focus '(:kind tweet :id "1" :text "Focus post"))
           (spam '(:kind tweet :id "spam-1" :text "高额返佣"))
           (existing (cl-loop for i from 1 to 30
                              collect (list :kind 'tweet :id (format "rel-%d" i)
                                            :text (format "Suggestion %d" i) :timeline-context 'related)))
           (next-related '(:kind tweet :id "rel-31" :text "Suggestion 31" :timeline-context related))
           (late-reply '(:kind tweet :id "reply-1" :text "Late reply"))
           (next-related-after-reply '(:kind tweet :id "rel-32" :text "Suggestion 32" :timeline-context related))
           (next-spam '(:kind tweet :id "spam-2" :text "更多返佣"))
           (next-related-2 '(:kind tweet :id "rel-33" :text "Suggestion 33" :timeline-context related))
           (chirp-thread-spam-keywords '("返佣"))
           (chirp-thread-spam-rules-file (expand-file-name "rel-rules" chirp-cache-directory))
           (orig-insert-list (symbol-function 'chirp-render-insert-tweet-list))
           (rendered-count 0) success)
      (cl-letf (((symbol-function 'chirp-backend-thread) (lambda (_ ok &rest _) (setq success ok)))
                ((symbol-function 'chirp-display-buffer) #'ignore)
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                ((symbol-function 'chirp-render-insert-tweet-list)
                 (lambda (tweets &rest rest)
                   (cl-incf rendered-count (length tweets))
                   (apply orig-insert-list tweets rest))))
        (chirp-thread-open "1" "1" (current-buffer))
        (funcall success (cons focus (cons spam existing)) '(("pagination" ("nextCursor" . "p2"))))
        (should (string-match-p "Show 1 filtered reply" (buffer-string)))
        (setq rendered-count 0)
        (chirp-load-more)
        (funcall success (list next-related) '(("pagination" ("nextCursor" . "p3"))))
        (should (= rendered-count 1))
        (should (= 1 (how-many "Related tweets" (point-min) (point-max))))
        (should (string-match-p "Suggestion 31" (buffer-string)))
        (chirp-load-more)
        (funcall success (list late-reply) '(("pagination" ("nextCursor" . "p4"))))
        (setq rendered-count 0)
        (chirp-load-more)
        (funcall success (list next-related-after-reply) '(("pagination" ("nextCursor" . "p5"))))
        (should (= rendered-count 1))
        (should (= 1 (how-many "Related tweets" (point-min) (point-max))))
        (should (string-match-p "Suggestion 32" (buffer-string)))
        (let ((paged (buffer-string)))
          (funcall chirp--rerender-function)
          (should (equal-including-properties paged (buffer-string))))
        (chirp-load-more)
        (funcall success (list next-spam next-related-2) nil)
        (should (string-match-p "Show 2 filtered replies" (buffer-string)))
        (should (= 1 (how-many "Related tweets" (point-min) (point-max))))
        (should (string-match-p "Suggestion 33" (buffer-string)))))))

(ert-deftest chirp-thread-hidden-replies-toggle-expands-with-rule-badges ()
  "The filter control follows visible replies, including those on later pages."
  (let ((buffer (generate-new-buffer " *chirp-thread-toggle-test*"))
        (chirp-thread-spam-keywords '("返佣"))
        (chirp-thread-spam-rules-file (expand-file-name "toggle-rules" chirp-cache-directory))
        thread-callback)
    (make-directory chirp-cache-directory t)
    (unwind-protect
        (cl-letf (((symbol-function 'chirp-backend-thread) (lambda (_ cb &rest _) (setq thread-callback cb)))
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                  ((symbol-function 'chirp-display-buffer) #'ignore))
          (chirp-thread-open '(:kind tweet :id "1" :text "Focus") "1" buffer)
          (funcall thread-callback
                   (list (chirp-test-make-tweet :id "1" :text "Focus" :author-name "OP" :author-handle "op")
                         (chirp-test-make-tweet :id "2" :text "Good reply" :author-name "Bob" :author-handle "bob")
                         (chirp-test-make-tweet :id "3" :text "高额返佣" :author-name "Bot" :author-handle "bot"))
                   '(("pagination" ("nextCursor" . "older"))))
          (with-current-buffer buffer
            (should-not (string-match-p "高额返佣" (buffer-string)))
            (let ((heading (text-property-any (point-min) (point-max) 'chirp-replies-heading t)))
              (should (< (chirp-entry-position-by-id "2") heading))
              (should (eq (get-text-property heading 'pointer) 'hand))
              (goto-char heading)
              (should (looking-at-p "Show 1 filtered reply"))
              (chirp-load-more)
              (funcall thread-callback (list '(:kind tweet :id "4" :text "Later reply")
                                             '(:kind tweet :id "5" :text "更多返佣")) nil)
              (should (< (chirp-entry-position-by-id "4") (point)))
              (should (looking-at-p "Show 2 filtered replies"))
              (chirp-open-at-point))
            (should (looking-at-p "Hide 2 filtered replies"))
            (should (< (point) (chirp-entry-position-by-id "3")))
            (should (string-match-p "\\[filtered: 返佣\\]" (buffer-string)))
            (should (string-match-p "高额返佣" (buffer-string)))
            (chirp-open-at-point)
            (should (looking-at-p "Show 2 filtered replies"))
            (should-not (string-match-p "高额返佣" (buffer-string)))
            (save-window-excursion
              (chirp-thread-edit-spam-rules)
              (search-forward "返佣")
              (delete-region (line-beginning-position) (line-beginning-position 2))
              (save-buffer))
            (should (chirp-entry-position-by-id "3"))
            (should (chirp-entry-position-by-id "5"))
            (should-not (text-property-any (point-min) (point-max) 'chirp-replies-heading t))))
      (when-let* ((editor (find-buffer-visiting chirp-thread-spam-rules-file)))
        (kill-buffer editor)))))

(ert-deftest chirp-timeline-applies-user-spam-rules-without-builtin-defaults ()
  "Persistent user rules should filter timelines while built-in defaults stay thread-only."
  (let ((chirp-thread-spam-rules-file (expand-file-name "user-rules" chirp-cache-directory))
        (chirp-thread-spam-keywords '("返佣"))
        (tweets (list '(:id "1" :text "聊一下返佣现象" :author-handle "alice")
                      '(:id "2" :text "剧透警告" :author-handle "bob")
                      '(:id "3" :text "hello" :author-handle "noisy_bot")
                      '(:id "4" :text "剧透我自己发的" :author-handle "me" :author-self-p t))))
    (make-directory chirp-cache-directory t)
    (with-temp-file chirp-thread-spam-rules-file (insert "@noisy_bot\n剧透\n"))
    (should (equal (mapcar #'chirp-tweet-key (chirp-thread-filter-user-tweets tweets)) '("1" "4")))))

(ert-deftest chirp-spam-rules-exempts-viewer-handle-and-ignores-comments-on-encode ()
  "Self-post exemption should use the verified viewer handle and encoding should skip comments."
  (let ((chirp-thread-spam-rules-file (expand-file-name "self-rules" chirp-cache-directory))
        (chirp-thread-spam-keywords '("返佣"))
        (chirp-backend--viewer-identity (cons "sess-1" "MyHandle")))
    (make-directory chirp-cache-directory t)
    (with-temp-file chirp-thread-spam-rules-file (insert "剧透\n"))
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda (&optional _) "sess-1")))
      (let ((tweets '((:id "1" :text "剧透我自己发的" :author-handle "myhandle")
                      (:id "2" :text "剧透别人发的" :author-handle "other"))))
        (should (equal (mapcar #'chirp-tweet-key (chirp-thread-filter-user-tweets tweets)) '("1"))))
      (pcase-let ((`(,visible . ,hidden)
                   (chirp-spam-rules-partition-replies
                    '((:id "op" :text "topic" :author-handle "op")
                      (:id "self" :text "返佣说明" :author-handle "myhandle")
                      (:id "spam" :text "返佣85" :author-handle "bot")))))
        (should (equal (mapcar #'chirp-tweet-key visible) '("op" "self")))
        (should (equal (mapcar (lambda (e) (chirp-tweet-key (car e))) hidden) '("spam")))))
    (with-temp-buffer
      (setq-local chirp-spam-rules--defaults '("返佣"))
      (insert "# Reply filters\n\n# my comment\n返佣\n新规则\n\n# Content mutes\n剧透\n")
      (chirp-spam-rules--encode (point-min) (point-max) (current-buffer))
      (should (equal (buffer-string) "# chirp-reply+ 新规则\n剧透\n")))))

;;; chirp-thread-test.el ends here
