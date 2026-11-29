;;; chirp-render.el --- Rendering helpers for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Shared text, link, tweet, and media rendering for Chirp view buffers.

;;; Code:

(declare-function nerd-icons-faicon "nerd-icons" (icon-name &rest args))
(declare-function nerd-icons-mdicon "nerd-icons" (icon-name &rest args))

(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)
(require 'chirp-core)
(require 'chirp-media)
(require 'nerd-icons nil t)

(defface chirp-author-face
  '((t :inherit (bold font-lock-keyword-face)))
  "Face used for author names."
  :group 'chirp)

(defface chirp-handle-face
  '((t :inherit font-lock-variable-name-face))
  "Face used for handles."
  :group 'chirp)

(defface chirp-meta-face
  '((t :inherit shadow))
  "Face used for metadata."
  :group 'chirp)

(defface chirp-translation-face
  '((t :inherit font-lock-doc-face))
  "Face used for translated tweet text."
  :group 'chirp)

(defface chirp-link-face
  '((t :inherit link))
  "Face used for expanded links."
  :group 'chirp)

(defface chirp-article-title-face
  '((t :inherit bold))
  "Face used for article titles."
  :group 'chirp)

(defface chirp-article-summary-face
  '((t :inherit default))
  "Face used for short article previews."
  :group 'chirp)

(defface chirp-link-card-title-face
  '((t :inherit bold))
  "Face used for external link-card titles."
  :group 'chirp)

(defface chirp-link-card-description-face
  '((t :inherit shadow))
  "Face used for external link-card descriptions."
  :group 'chirp)

(defface chirp-quoted-tweet-block-face
  '((t :inherit fringe
       :foreground unspecified
       :extend t))
  "Face layered beneath quoted-tweet blocks."
  :group 'chirp)

(defface chirp-quoted-tweet-face
  '((t :inherit (bold font-lock-doc-face)))
  "Face used for quoted-tweet headers."
  :group 'chirp)

(defface chirp-media-placeholder-face
  '((t :inherit shadow :box t))
  "Face used for text media placeholders."
  :group 'chirp)

(defface chirp-thread-reply-context-face
  '((t :inherit shadow :slant italic))
  "Face used for reply context lines in thread views."
  :group 'chirp)

(defface chirp-thread-related-context
  '((t :inherit (bold font-lock-keyword-face)))
  "Face used for related-tweet context lines in thread views."
  :group 'chirp)

(defconst chirp-render-list-reply-prefix "  "
  "Indentation used for direct replies to the previous visible tweet.")

(defface chirp-social-context-face
  '((t :inherit shadow))
  "Face used for home/following social context lines."
  :group 'chirp)

(defface chirp-thread-divider-face
  '((t :inherit shadow))
  "Face used for separators inside thread views."
  :group 'chirp)

(defface chirp-tweet-separator-face
  '((t :inherit chirp-thread-divider-face))
  "Face used for separators between tweet list entries."
  :group 'chirp)

(defcustom chirp-tweet-separator "- - - - - - - - - - - -"
  "Separator text inserted between tweets in list views.

Set this to nil or an empty string to disable tweet separators."
  :type '(choice (const :tag "No separator" nil)
                 (string :tag "Separator text"))
  :group 'chirp)

(defcustom chirp-tweet-separator-indent 6
  "Number of leading spaces before tweet list separators."
  :type 'integer
  :group 'chirp)

(defface chirp-profile-view-active-face
  '((t :inherit (mode-line-emphasis link)))
  "Face used for the active profile subview label."
  :group 'chirp)

(defface chirp-profile-view-inactive-face
  '((t :inherit shadow))
  "Face used for inactive profile subview labels."
  :group 'chirp)

(defface chirp-profile-action-face
  '((t :inherit button))
  "Face used for clickable profile action buttons."
  :group 'chirp)

(defface chirp-profile-action-secondary-face
  '((t :inherit shadow))
  "Face used for secondary profile relationship labels."
  :group 'chirp)

(defface chirp-action-metric-face
  '((((class color) (background light))
     :foreground "#374151"
     :underline (:color "#cbd5e1" :style line))
    (((class color) (background dark))
     :foreground "#c9d1d9"
     :underline (:color "#484f58" :style line))
    (t :inherit button))
  "Face used for inactive clickable tweet action and profile count buttons."
  :group 'chirp)

(defface chirp-active-metric-face
  '((t :inherit (bold success)))
  "Face used for active tweet state metrics."
  :group 'chirp)

(defface chirp-tweet-action-face
  '((t :inherit chirp-action-metric-face :underline nil))
  "Face used for inactive action buttons below a tweet."
  :group 'chirp)

(defface chirp-liked-metric-face
  '((((class color) (background light))
     :inherit bold
     :foreground "#d73a49")
    (((class color) (background dark))
     :inherit bold
     :foreground "#ff7b8b")
    (t :inherit chirp-active-metric-face))
  "Face used for liked tweet metrics."
  :group 'chirp)

(defface chirp-retweeted-metric-face
  '((((class color) (background light))
     :inherit bold
     :foreground "#1f9d55")
    (((class color) (background dark))
     :inherit bold
     :foreground "#4ddf83")
    (t :inherit chirp-active-metric-face))
  "Face used for retweeted tweet metrics."
  :group 'chirp)

(defface chirp-bookmarked-metric-face
  '((((class color) (background light))
     :inherit bold
     :foreground "#2563eb")
    (((class color) (background dark))
     :inherit bold
     :foreground "#6ea8ff")
    (t :inherit chirp-active-metric-face))
  "Face used for bookmarked tweet metrics."
  :group 'chirp)

(defun chirp-render--metric-face (label active)
  "Return the face used for metric LABEL.

When ACTIVE is non-nil, prefer the action-specific face for LABEL.
Read-only metrics such as `view' use `chirp-meta-face', whereas
interactive action buttons use `chirp-tweet-action-face'."
  (cond
   (active
    (pcase label
      ('like 'chirp-liked-metric-face)
      ('retweet 'chirp-retweeted-metric-face)
      ('bookmark 'chirp-bookmarked-metric-face)
      (_ 'chirp-active-metric-face)))
   ((eq label 'view)
    'chirp-meta-face)
   (t
    'chirp-tweet-action-face)))

(defun chirp-render-mark-entry (start end entry)
  "Mark the region from START to END as ENTRY."
  (when (< start end)
    (add-text-properties
     start end
     `(chirp-entry-item ,entry
                        chirp-entry-url
                        ,(or (plist-get entry :url)
                             (plist-get entry :profile-url))
                        rear-nonsticky t))
    (put-text-property start (1+ start) 'chirp-entry-start t)))

(defun chirp-render--mark-url-region (start end url)
  "Mark the region from START to END as opening URL in a browser."
  (when (and (< start end)
             (stringp url)
             (not (string-empty-p url)))
    (add-text-properties
     start end
     `(chirp-link-url ,url
                      mouse-face highlight
                      pointer hand
                      help-echo "RET, Mouse-1 or o: open in browser"))))

(defun chirp-render--mark-author-region (start end handle)
  "Mark the region from START to END as the avatar region for HANDLE."
  (when (and handle
             (< start end))
    (add-text-properties
     start end
     `(chirp-author-handle ,handle
                           chirp-author-profile-url
                           ,(format "https://x.com/%s" handle)
                           pointer hand
                           help-echo "RET: open author profile  a: add to list  C-u a: remove  o: browser"))))

(defun chirp-render--mark-profile-list-region (start end kind handle)
  "Mark the region from START to END as profile list KIND for HANDLE."
  (when (and handle
             (< start end))
    (add-text-properties
     start end
     `(chirp-profile-list-kind ,kind
                               chirp-profile-list-handle ,handle
                               mouse-face highlight
                               pointer hand
                               help-echo
                               ,(pcase kind
                                  ('followers "RET: open followers")
                                  ('following "RET: open following")
                                  (_ "RET: open profile list"))))))

(defun chirp-render--mark-profile-view-region (start end mode)
  "Mark the region from START to END as profile subview MODE."
  (when (< start end)
    (add-text-properties
     start end
     `(chirp-profile-view-mode ,mode
                               pointer hand
                               help-echo "RET/TAB: switch profile view"))))

(defun chirp-render--mark-profile-action-region (start end action handle)
  "Mark the region from START to END as profile ACTION for HANDLE."
  (when (and handle
             (< start end))
    (add-text-properties
     start end
     `(chirp-profile-action ,action
                            chirp-profile-action-handle ,handle
                            pointer hand
                            help-echo "RET: toggle follow"))))

(defun chirp-render--mark-tweet-action-region (start end action)
  "Mark the region from START to END as tweet ACTION."
  (when (< start end)
    (let ((count (get-text-property (1- end) 'help-echo))
          (hint (pcase action
                  ('quote "quote this tweet")
                  ('reply "reply to this tweet")
                  ('retweet "toggle repost/retweet")
                  ('like "toggle like")
                  ('bookmark "toggle bookmark"))))
      (add-text-properties
       start end
       (list 'chirp-tweet-action action 'mouse-face 'highlight 'pointer 'hand
             'help-echo (concat "Mouse-1: " hint (and count (concat " · " count)))
             'rear-nonsticky t)))))

(defun chirp-render--profile-follow-action-label (user)
  "Return the primary follow button label for USER, or nil."
  (cond
   ((plist-get user :self-p) nil)
   ((plist-get user :viewer-following-p) "Following")
   ((plist-get user :follow-requested-p) "Requested")
   ((plist-get user :viewer-followed-by-p) "Follow back")
   (t "Follow")))

(defun chirp-render-insert-profile-view-strip (current-mode modes)
  "Insert a lightweight profile subview strip for MODES.

CURRENT-MODE marks the active entry."
  (when modes
    (dolist (mode modes)
      (let ((start (point)))
        (insert
         (propertize
         (pcase mode
            ('posts "Posts")
            ('replies "Replies")
            ('highlights "Highlights")
            ('media "Media")
            ('likes "Likes")
            (_ (capitalize (symbol-name mode))))
          'face (if (eq mode current-mode)
                    'chirp-profile-view-active-face
                  'chirp-profile-view-inactive-face)))
        (chirp-render--mark-profile-view-region start (point) mode))
      (unless (eq mode (car (last modes)))
        (insert (propertize "  " 'face 'shadow))))
    (insert "\n\n")))

(defun chirp-render-insert-empty (message)
  "Insert MESSAGE for an empty state."
  (insert message)
  (insert "\n"))

(defun chirp-render--insert-prefix (prefix &optional face)
  "Insert PREFIX using FACE."
  (when prefix
    (insert (if face
                (propertize prefix 'face face)
              prefix))))

(defun chirp-render--prefix-string (prefix face)
  "Return PREFIX propertized with FACE, or nil."
  (when prefix
    (if face
        (propertize prefix 'face face)
      prefix)))

(defun chirp-render--apply-wrap-prefix (start end prefix face)
  "Apply PREFIX as the visual wrap prefix on text between START and END."
  (when (and prefix
             (< start end))
    (put-text-property start end
                       'wrap-prefix
                       (chirp-render--prefix-string prefix face))))

(defun chirp-render--metric-string (label value &optional active)
  "Return a metric string for LABEL and VALUE.

When ACTIVE is non-nil, emphasize the metric."
  (let* ((face (chirp-render--metric-face label active))
         (prefix
          (pcase label
            ('reply
             (if (fboundp 'nerd-icons-faicon)
                 (nerd-icons-faicon "nf-fa-reply" :face face)
               "Replies"))
            ('retweet
             (if (fboundp 'nerd-icons-faicon)
                 (nerd-icons-faicon "nf-fa-retweet" :face face)
               (if active "RTed" "RT")))
            ('like
             (if (fboundp 'nerd-icons-faicon)
                 (nerd-icons-faicon "nf-fa-heart" :face face)
               (if active "Liked" "Likes")))
            ('quote
             (if (fboundp 'nerd-icons-mdicon)
                 (nerd-icons-mdicon "nf-md-format_quote_open" :face face)
               "Quotes"))
            ('bookmark
             (if (fboundp 'nerd-icons-mdicon)
                 (nerd-icons-mdicon "nf-md-bookmark" :face face)
               (if active "Saved" "Bookmarks")))
            ('view
             (if (fboundp 'nerd-icons-mdicon)
                 (nerd-icons-mdicon "nf-md-eye" :face face)
               "Views"))
            (_
             (format "%s" label)))))
    (propertize (format "%s %s" prefix (chirp-format-count value))
                'face face)))

(defun chirp-render--insert-metric (label value &optional active)
  "Insert the metric for LABEL and VALUE, returning its buffer region.

When ACTIVE is non-nil, emphasize the metric."
  (let ((start (point)))
    (insert (chirp-render--metric-string label value active))
    (cons start (point))))

(defun chirp-render--insert-state-metric (label tweet state-key count-key)
  "Insert LABEL for TWEET, previewing a pending STATE-KEY and its COUNT-KEY."
  (let* ((state (chirp-boolean-value (plist-get tweet state-key)))
         (pending (gethash (list chirp-view-session (plist-get tweet :id) state-key)
                           chirp-pending-tweet-states))
         (active (if pending (eq pending 'on) state))
         (count (plist-get tweet count-key)))
    (chirp-render--insert-metric label (if (eq active state) count
                                         (chirp-adjust-count count (if active 1 -1)))
                                 active)))

(defun chirp-render-timestamp (stamp)
  "Format STAMP in local time, with the full timestamp on hover."
  (condition-case nil
      (let* ((time (if (stringp stamp) (date-to-time stamp) stamp))
             (age (max 0 (- (float-time) (float-time time))))
             (label (cond ((< age 60) "now")
                          ((< age 3600) (format "%dm" (floor age 60)))
                          ((< age 86400) (format "%dh" (floor age 3600)))
                          (t (format-time-string
                              (if (equal (format-time-string "%Y" time) (format-time-string "%Y"))
                                  "%b %-d" "%Y-%m-%d") time)))))
        (propertize label 'face 'chirp-meta-face 'help-echo
                    (format-time-string "%Y-%m-%d %H:%M:%S %Z" time)))
    (error (propertize stamp 'face 'chirp-meta-face))))

(defun chirp-render--insert-filled-text (text &optional prefix prefix-face)
  "Insert TEXT and let Emacs wrap it visually in the current window.

Precede each line with PREFIX using PREFIX-FACE when provided."
  (dolist (line (split-string text "\n" nil))
    (chirp-render--insert-prefix prefix prefix-face)
    (let ((start (point)))
      (insert line)
      (save-excursion
        (let ((end (point)))
          (goto-char start)
          (let ((case-fold-search nil))
            (while (re-search-forward
                    (rx (or line-start (not (in "A-Za-z0-9_@#/")))
                        (group (or (seq "@" (+ (in "A-Za-z0-9_")))
                                   (seq "#" (+ (or alnum "_"))))))
                    end t)
              (let* ((tag (match-string-no-properties 1))
                     (mention (= (aref tag 0) ?@)))
                (unless (get-text-property (match-beginning 1) 'chirp-link-url)
                  (add-text-properties
                   (match-beginning 1) (match-end 1)
                   (list (if mention 'chirp-mention 'chirp-hashtag) tag
                         'face 'chirp-handle-face 'pointer 'hand 'mouse-face 'highlight
                         'help-echo (if mention "RET: open profile  a: add to list  C-u a: remove" "Search hashtag")))))))
          (let ((pos start))
            (while (< pos end)
              (let ((next (next-single-property-change pos 'chirp-link-url nil end)))
                (when-let* ((url (get-text-property pos 'chirp-link-url)))
                  (put-text-property pos next 'face 'chirp-link-face)
                  (chirp-render--mark-url-region pos next url))
                (setq pos next))))))
      (insert "\n")
      (chirp-render--apply-wrap-prefix start (point) prefix prefix-face))))

(defun chirp-render--insert-face-text (text face &optional prefix prefix-face)
  "Insert TEXT using FACE, optionally preceded by PREFIX.

Apply PREFIX-FACE to that prefix when provided."
  (dolist (line (split-string text "\n" nil))
    (chirp-render--insert-prefix prefix prefix-face)
    (let ((start (point)))
      (if (string-empty-p line)
          (insert "")
        (insert (propertize line 'face face)))
      (insert "\n")
      (chirp-render--apply-wrap-prefix start (point) prefix prefix-face))))

(defun chirp-render--insert-translation (tweet &optional prefix prefix-face)
  "Insert the cached translation for TWEET when present.

Precede each line with PREFIX using PREFIX-FACE when provided."
  (when-let* ((translation (plist-get tweet :translation))
              ((not (string-empty-p translation))))
    (chirp-render--insert-prefix prefix prefix-face)
    (let ((start (point))
          (language (plist-get tweet :translation-language)))
      (insert (propertize
               (if language
                   (format "Translation · %s" language)
                 "Translation")
               'face 'chirp-meta-face))
      (insert "\n")
      (chirp-render--apply-wrap-prefix start (point) prefix prefix-face))
    (chirp-render--insert-face-text
     translation 'chirp-translation-face prefix prefix-face)))

(defun chirp-render--insert-tweet-body (tweet prefix prefix-face &optional preview)
  "Insert TWEET text with PREFIX and PREFIX-FACE, shortening it for PREVIEW."
  (let* ((text (or (plist-get tweet :text) ""))
         (end (length text))
         (trailing (and (> end 0) (get-text-property (1- end) 'chirp-link-url text)))
         (article-url (plist-get tweet :article-url)))
    ;; A card represents a trailing link.  Keep links inside sentences in place.
    (when (and trailing
               (or (equal trailing (plist-get (chirp-media-tweet-link-card tweet) :url))
                   (and article-url (plist-get tweet :article-title)
                        (equal article-url (car (split-string trailing "[?#]"))))))
      (setq text (string-trim-right
                  (substring text 0 (previous-single-property-change
                                     end 'chirp-link-url text 0)))))
    (when preview
      (setq text (replace-regexp-in-string
                  "[ \t\n\r]+" " " text t))
      (when (> (length text) 140)
        (setq text (concat (string-trim-right (substring text 0 137)) "..."))))
    (unless (string-empty-p text)
      (chirp-render--insert-filled-text text prefix prefix-face))))

(defun chirp-render--article-card-text (text columns &optional excerpt)
  "Wrap TEXT to COLUMNS and limit an EXCERPT to three lines."
  (with-temp-buffer
    (let ((fill-column (max 1 columns))
          (sentence-end-double-space nil))
      (dolist (line (split-string text "\n" t))
        (let ((start (point)))
          (insert line)
          (fill-region-as-paragraph start (point)))
        (insert "\n"))
      (when excerpt
        (goto-char (point-min))
        (forward-line 3)
        (unless (eobp)
          (delete-region (1- (point)) (point-max))
          (let ((last (buffer-substring (line-beginning-position) (point))))
            (delete-region (line-beginning-position) (point))
            (insert (string-trim-right (truncate-string-to-width last (1- fill-column))) "…"))))
      (string-trim-right (buffer-string)))))

(defun chirp-render--insert-article-card (tweet prefix prefix-face &optional quoted)
  "Insert TWEET's article card with PREFIX and PREFIX-FACE.
A QUOTED card opens its post so the parent remains in view."
  (when (or (plist-get tweet :article-title) (plist-get tweet :article-preview)
            (plist-get tweet :article-text))
    (let* ((start (point))
           (title (plist-get tweet :article-title))
           (width (when-let* ((available (chirp-render--media-grid-max-width prefix)))
                    (min 540 available)))
           (columns (max 1 (- (if width (/ width (max 1 (frame-char-width)))
                                (min 72 (- (window-body-width) (string-width (or prefix "")))))
                              2)))
           (inset (concat prefix "  "))
           (preview (chirp-tweet-article-preview tweet))
           (expand (and (not quoted) (plist-get tweet :article-text) (plist-get tweet :id))))
      (if (and width chirp-show-tweet-media
               (when-let* ((url (plist-get tweet :article-cover-url)))
                 (chirp-render--insert-card-image url prefix prefix-face width)))
          (insert (propertize "\n" 'line-height 0.45))
        (chirp-render--insert-face-text "X Article" 'chirp-meta-face inset prefix-face))
      (when (and title (not (equal title (plist-get tweet :text))))
        (chirp-render--insert-face-text (chirp-render--article-card-text title columns)
                                        'chirp-article-title-face inset prefix-face)
        (when width (put-text-property (1- (point)) (point) 'line-spacing 3)))
      (when (and preview (not (member preview (list title (plist-get tweet :text)))))
        (when (and (plist-get tweet :article-preview)
                   (not (or (string-suffix-p "…" preview) (string-suffix-p "..." preview)
                            (equal preview (plist-get tweet :article-text)))))
          (setq preview (concat preview "…")))
        (chirp-render--insert-face-text (chirp-render--article-card-text preview columns t)
                                        'chirp-article-summary-face inset prefix-face))
      (when width (put-text-property (1- (point)) (point) 'line-spacing 5))
      (add-text-properties start (1- (point))
                           `(pointer hand mouse-face highlight help-echo "Read article"
                                     ,@(when expand (list 'chirp-expand-tweet-id expand)))))))

(defun chirp-render--insert-article-text (text prefix prefix-face)
  "Render article TEXT with PREFIX and PREFIX-FACE on each line."
  (let (code)
    (dolist (line (split-string text "\n"))
      (if (string-prefix-p "```" line)
          (setq code (not code))
        (let ((face (cond (code 'fixed-pitch)
                          ((string-match "^#+ +\\(.*\\)" line)
                           (setq line (match-string 1 line)) 'chirp-article-title-face)
                          ((string-prefix-p "> " line)
                           (setq line (concat "│ " (substring line 2))) 'shadow))))
          (chirp-render--insert-prefix prefix prefix-face)
          (let ((start (point)) (pos 0))
            (unless code
              (while (string-match
                      (rx "[" (group (+ (or (seq "\\" nonl) (not (in "]\\\n"))))) "]("
                          (group (or "https://" "http://")
                                 (+ (or (seq "\\" nonl) (not (in " )\\\n"))))) ")")
                      line pos)
                (let ((label (match-string 1 line)) (url (match-string 2 line))
                      (beg (match-beginning 0)) (end (match-end 0)))
                  (insert (substring line pos beg))
                  (let ((from (point)))
                    (insert (propertize
                             (replace-regexp-in-string (rx "\\" (group (in "[]\\"))) "\\1" label)
                             'face 'link))
                    (chirp-render--mark-url-region
                     from (point)
                     (replace-regexp-in-string (rx "\\" (group (in ")\\"))) "\\1" url)))
                  (setq pos end))))
            (insert (substring line pos))
            (when face (add-face-text-property start (point) face))
            (chirp-render--apply-wrap-prefix start (point) prefix prefix-face)
            (insert "\n")))))))

(defun chirp-render--insert-article-body (tweet &optional prefix prefix-face)
  "Insert the full article content for TWEET.

Precede each line with PREFIX using PREFIX-FACE when provided."
  (let ((title (plist-get tweet :article-title))
        (text (or (plist-get tweet :text) "")))
    (when (and title
               (not (string-empty-p title))
               (not (string= title text)))
      (chirp-render--insert-face-text title 'chirp-article-title-face prefix prefix-face))
    (dolist (segment (chirp-article-segments (plist-get tweet :article-text)))
      (pcase (plist-get segment :type)
        ('text
         (chirp-render--insert-article-text (plist-get segment :text) prefix prefix-face)
         (insert "\n"))
        ('image
         (chirp-render-insert-media-strip (list (plist-get segment :media))
                                          prefix
                                          prefix-face))))))

(defun chirp-render--insert-card-image (url prefix prefix-face &optional cover-width)
  "Insert sliced card image URL with PREFIX and PREFIX-FACE when available.
COVER-WIDTH sizes an article cover to the window at its 5:2 aspect ratio."
  (let* ((metrics (chirp-render--thumbnail-row-metrics prefix prefix-face))
         (row (car metrics))
         (size (and cover-width
                    (cons cover-width (* row (max 1 (round cover-width (* 2.5 row)))))))
         (media (list :type "photo" :url url)))
    (when-let* ((image (if size (chirp-media-thumbnail-image media size)
                         (chirp-media-thumbnail-image media))))
      (let ((cell (chirp-render--thumbnail-cell image metrics))
            (width (or cover-width (chirp-render--media-grid-max-width prefix))))
        (when (and width (> (plist-get cell :width) width))
          (chirp-render--clip-media-cell cell width))
        (dolist (slice (plist-get cell :rows))
          (chirp-render--insert-prefix prefix prefix-face)
          (insert slice (propertize "\n" 'line-height t)))
        t))))

(defun chirp-render--truncate-link-card-text (text max-length)
  "Return TEXT truncated to MAX-LENGTH characters when needed."
  (let ((cleaned (chirp-clean-text text)))
    (if (<= (length cleaned) max-length)
        cleaned
      (concat (string-trim-right (substring cleaned 0 (max 0 (- max-length 3))))
              "..."))))

(defun chirp-render--insert-link-card (card &optional prefix prefix-face)
  "Insert one external link CARD.

Precede each line with PREFIX using PREFIX-FACE when provided."
  (let* ((start (point))
         (url (plist-get card :url))
         (title (plist-get card :title))
         (description (plist-get card :description))
         (image-url (plist-get card :image-url)))
    (when (and image-url chirp-show-tweet-media)
      (chirp-render--insert-card-image image-url prefix prefix-face))
    (when (and title
               (not (string-empty-p title)))
      (chirp-render--insert-face-text
       (chirp-render--truncate-link-card-text title 180)
       'chirp-link-card-title-face
       prefix
       prefix-face))
    (when (and description
               (not (string-empty-p description))
               (not (string= description title)))
      (chirp-render--insert-face-text
       (chirp-render--truncate-link-card-text description 220)
       'chirp-link-card-description-face
       prefix
       prefix-face))
    (when-let* ((domain (url-host (url-generic-parse-url url))))
      (chirp-render--insert-face-text domain 'chirp-meta-face prefix prefix-face))
    (chirp-render--mark-url-region start (point) url)))

(defun chirp-render--insert-quoted-tweet (tweet &optional prefix prefix-face)
  "Insert the quoted tweet preview inside TWEET.

Nest it below PREFIX.  PREFIX-FACE is accepted for caller consistency; the
quoted-tweet face is used for the nested block."
  (ignore prefix-face)
  (when-let* ((quoted (plist-get tweet :quoted-tweet)) ((not (chirp-post-deleted-p quoted))))
    (let* ((start (point))
           (quoted-prefix (concat prefix "│ "))
           (quoted-prefix-face 'chirp-quoted-tweet-block-face)
           (handle (plist-get quoted :author-handle))
           (name (plist-get quoted :author-name))
           (label (cond
                   ((and handle name)
                    (format "Quoted @%s (%s)" handle name))
                   (handle
                    (format "Quoted @%s" handle))
                   (name
                    (format "Quoted %s" name))
                   (t
                    "Quoted tweet"))))
      (let ((line-start (point)))
        (chirp-render--insert-prefix quoted-prefix quoted-prefix-face)
        (insert (propertize label 'pointer 'hand 'mouse-face 'highlight
                            'help-echo "Open quoted post"
                            'face '(chirp-quoted-tweet-face
                                    chirp-quoted-tweet-block-face)))
        (insert "\n")
        (chirp-render--apply-wrap-prefix
         line-start (point) quoted-prefix quoted-prefix-face))
      (chirp-render--insert-tweet-body quoted quoted-prefix quoted-prefix-face t)
      (chirp-render--insert-translation
       quoted quoted-prefix quoted-prefix-face)
      (chirp-render--insert-article-card quoted quoted-prefix quoted-prefix-face t)
      (chirp-render-insert-media-strip (plist-get quoted :media)
                                       quoted-prefix
                                       quoted-prefix-face)
      (when-let* ((card (chirp-media-tweet-link-card quoted)))
        (chirp-render--insert-link-card card quoted-prefix quoted-prefix-face))
      (add-face-text-property start (point) 'chirp-quoted-tweet-block-face 'append)
      (put-text-property start (point) 'chirp-subentry-item quoted))))

(defun chirp-render--insert-list-reply-context (tweet reply-parent &optional prefix prefix-face)
  "Link TWEET to REPLY-PARENT shown earlier in the view.

Precede the line with PREFIX using PREFIX-FACE when provided."
  (let ((parent-id (plist-get reply-parent :id))
        (handle (or (plist-get tweet :reply-to-handle)
                    (plist-get reply-parent :author-handle))))
    (when parent-id
      (chirp-render--insert-prefix prefix prefix-face)
      (let ((start (point)))
        (if handle
            (progn
              (insert (propertize "↳ replying to "
                                  'face 'chirp-thread-reply-context-face))
              (insert (propertize (format "@%s" handle)
                                  'face 'chirp-handle-face))
              (insert (propertize " above"
                                  'face 'chirp-thread-reply-context-face)))
          (insert (propertize "↳ reply to above"
                              'face 'chirp-thread-reply-context-face)))
        (insert "\n")
        (chirp-render--apply-wrap-prefix start (point) prefix prefix-face)
        (add-text-properties
         start (max start (1- (point)))
         `(chirp-reply-parent-id ,parent-id
                                 pointer hand))))))

(defun chirp-render--index-parent (tweet parents)
  "Index TWEET in PARENTS for replies later in the same chain."
  (let ((id (plist-get tweet :id))
        (handle (plist-get tweet :author-handle))
        (conversation (plist-get tweet :conversation-id)))
    (when id (puthash id tweet parents))
    (when handle
      (let ((name (downcase handle)))
        (when id (puthash (cons id name) tweet parents))
        (when conversation (puthash (cons conversation name) tweet parents))))))

(defun chirp-render--insert-avatar (url size)
  "Insert the cached avatar for URL or reserve SIZE pixels until it loads."
  (if-let* ((image (chirp-media-avatar-image url)))
      (insert-image image " ")
    (insert (propertize " " 'display `(space :width (,size))))))

(defun chirp-render--author-avatar-size ()
  "Return the displayed author avatar width in pixels, or nil."
  (and chirp-show-avatars (display-images-p) chirp-avatar-size))

(defun chirp-render-insert-author (name handle avatar-url)
  "Insert an author header with NAME, HANDLE and AVATAR-URL."
  (let ((start (point)))
    (when-let* ((size (chirp-render--author-avatar-size)))
      (chirp-render--insert-avatar avatar-url size)
      (insert " "))
    (insert (propertize (or name handle "Unknown") 'face 'chirp-author-face))
    (when handle
      (insert " " (propertize (concat "@" handle) 'face 'chirp-handle-face)))
    (chirp-render--mark-author-region start (point) handle)))

(defun chirp-render--rendered-thumbnail-row-metrics
    (text minimum-height window)
  "Return rendered metrics for TEXT using MINIMUM-HEIGHT in WINDOW, or nil."
  (when (and window
             (display-graphic-p (window-frame window)))
    (let ((remapping face-remapping-alist))
      (with-temp-buffer
        (setq-local face-remapping-alist remapping
                    line-spacing 0
                    truncate-lines t)
        (insert text (propertize "x" 'face 'default))
        (when-let* ((rendered-height
                     (ignore-errors
                       (cdr (buffer-text-pixel-size
                             (current-buffer) window t))))
                    ((numberp rendered-height))
                    ((> rendered-height 0)))
          (insert (propertize
                   " " 'display
                   `(space :height (,rendered-height) :ascent 100)))
          (when-let* ((probe-height
                       (ignore-errors
                         (cdr (buffer-text-pixel-size
                               (current-buffer) window t))))
                      ((numberp probe-height))
                      ((> probe-height 0)))
            (let* ((content-ascent (- (* 2 rendered-height) probe-height))
                   (height (max minimum-height rendered-height))
                   (ascent (+ content-ascent
                              (/ (- height rendered-height) 2)))
                   (ascent-percent
                    (max 0 (min 100 (ceiling
                                     (* 100 (/ (float ascent) height)))))))
              (cons height ascent-percent))))))))

(defun chirp-render--thumbnail-row-metrics (&optional prefix prefix-face)
  "Return metrics for one thumbnail row using PREFIX and PREFIX-FACE.

The result is (HEIGHT . ASCENT).  HEIGHT is in pixels and ASCENT is an image
ascent percentage, or nil when final-layout measurement is unavailable."
  (let* ((window (get-buffer-window (current-buffer) t))
         (frame (if window (window-frame window) (selected-frame)))
         (minimum-height
          (max 1 (ceiling
                  (or (and window
                           (ignore-errors
                             (window-font-height window 'default)))
                      (frame-char-height frame)))))
         (text (or (chirp-render--prefix-string prefix prefix-face) "")))
    (or (chirp-render--rendered-thumbnail-row-metrics
         text minimum-height window)
        (cons minimum-height nil))))

(defun chirp-render--thumbnail-cell (image row-metrics)
  "Return a cell of sliced rows for IMAGE using ROW-METRICS.

The cell records its rendered pixel width and matching padding.  Its slices
use one-to-one integer pixel coordinates on a copy of IMAGE."
  (pcase-let* ((`(,display-width . ,display-height) (image-size image t))
               (display-width (max 1 (ceiling display-width)))
               (display-height (max 1 (ceiling display-height)))
               (row-height (car row-metrics))
               (row-count
                (max 1 (ceiling (/ display-height (float row-height)))))
               (source-height (* row-count row-height))
               (target-width
                (max 1 (round (* display-width
                                 (/ (float source-height) display-height)))))
               (properties (copy-sequence (cdr image))))
    (setq properties (plist-put properties :width target-width)
          properties (plist-put properties :height source-height)
          properties (plist-put properties :scale 1.0))
    (when (cdr row-metrics)
      (setq properties (plist-put properties :ascent (cdr row-metrics))))
    (let ((prepared (cons 'image properties)))
      (list
       :width target-width
       :padding (propertize " " 'display `(space :width (,target-width)))
       :rows
       (cl-loop for row below row-count
                collect
                (propertize
                 " "
                 'display `((slice 0 ,(* row row-height) 1.0 ,row-height)
                            ,prepared)
                 'line-height t
                 'rear-nonsticky '(display)))))))

(defun chirp-render--media-placeholder-text (media &optional compactp)
  "Return a text placeholder for MEDIA.

When COMPACTP is non-nil, omit alt text and make a missing video actionable."
  (let* ((alt (chirp-first-nonblank (plist-get media :alt)))
         (kind (pcase (plist-get media :type)
                 ("video"
                  (format "video%s"
                          (if-let* ((width (plist-get media :width))
                                    (height (plist-get media :height)))
                              (format " %sx%s" width height)
                            (if compactp " open" ""))))
                 ("animated_gif" "gif")
                 (_ "image"))))
    (if (and (not compactp) alt)
        (format "[%s: %s]" kind (chirp-render--truncate-link-card-text alt 220))
      (format "[%s]" kind))))

(defun chirp-render--mark-media-region (start end media media-list index)
  "Mark START..END as MEDIA at INDEX in MEDIA-LIST."
  (add-text-properties
   start end
   `(chirp-media-item ,media
                      chirp-media-index ,index
                      chirp-media-list ,media-list
                      pointer hand
                      help-echo "RET: open media  D: download  o: browser")))

(defun chirp-render--media-grid-cell (media index row-metrics)
  "Return sliced grid data for MEDIA at INDEX using ROW-METRICS."
  (if-let* ((image (or (chirp-media-thumbnail-image media)
                       (chirp-media-thumbnail-placeholder-image media))))
      (append (list :media media :index index)
              (chirp-render--thumbnail-cell image row-metrics))
    (let ((placeholder (chirp-render--media-placeholder-text media t)))
      (list :media media
            :index index
            :width (* (max 1 (string-width placeholder))
                      (max 1 (frame-char-width)))
            :rows (list (propertize placeholder
                                    'face 'chirp-media-placeholder-face))
            :padding (make-string (max 1 (string-width placeholder)) ?\s)))))

(defvar-local chirp-render--layout-width nil
  "Narrowest window body width used to lay out cards and media strips.")

(defun chirp-render--narrowest-window-width (windows)
  "Return the narrowest graphical body width in WINDOWS, or the TTY width."
  (cl-loop for window in windows
           for width = (window-body-width window t)
           if (display-graphic-p (window-frame window)) minimize width into pixels
           else minimize width into columns
           finally return (or pixels columns)))

(defun chirp-render--refit-window ()
  "Refit this buffer when its narrowest visible window changes width."
  (let ((width (chirp-render--narrowest-window-width
                (get-buffer-window-list (current-buffer) nil 'visible))))
    (when (and width (not (equal width chirp-render--layout-width)))
      (setq chirp-render--layout-width width)
      (chirp-request-rerender (current-buffer) 0))))

(defun chirp-render--media-grid-max-width (&optional prefix)
  "Measure space for a band with PREFIX and refit it on window changes."
  (let ((windows (or (get-buffer-window-list (current-buffer) nil 'visible)
                     (list (selected-window))))
        (remapping face-remapping-alist))
    (unless chirp-render--layout-width
      (setq chirp-render--layout-width (chirp-render--narrowest-window-width windows))
      (add-hook 'window-configuration-change-hook #'chirp-render--refit-window nil t))
    (with-temp-buffer
      (setq-local face-remapping-alist remapping
                  truncate-lines t)
      ;; Include one trailing space so the last image slice cannot wrap.
      (insert (or prefix "") " ")
      (cl-loop for window in windows
               when (display-graphic-p (window-frame window))
               minimize (max 1 (- (window-body-width window t)
                                  (car (buffer-text-pixel-size nil window t))))))))

(defconst chirp-render--media-grid-gap 6
  "Horizontal pixel gap between adjacent media thumbnails in one row.")

(defun chirp-render-insert-avatar-strip (actors &optional prefix)
  "Insert one row of ACTORS' avatars in order, indented with PREFIX."
  (when-let* ((actors) (chirp-show-avatars) ((display-images-p))
              (width (chirp-render--media-grid-max-width prefix)))
    (let* ((size (max 1 chirp-avatar-size))
           (gap chirp-render--media-grid-gap)
           (capacity (/ (+ width gap) (+ size gap)))
           (space (propertize " " 'display `(space :width (,gap)))))
      (when (> capacity 0)
        (chirp-render--insert-prefix prefix)
        (cl-loop for actor in actors repeat capacity
                 for first = t then nil
                 unless first do (insert space)
                 do (let ((start (point)))
                      (chirp-render--insert-avatar (plist-get actor :avatar-url) size)
                      (chirp-render--mark-author-region start (point) (plist-get actor :handle))))
        (insert "\n")))))

(defconst chirp-render--media-overflow-card-width 48
  "Pixel width of the `+N' overflow badge card at the end of a single-row strip.")

(defun chirp-render--clip-media-cell (cell width)
  "Center-crop the slices of CELL to WIDTH pixels, or shorten its text."
  (let* ((left (/ (- (plist-get cell :width) width) 2))
         (padding (propertize " " 'display `(space :width (,width)))))
    (plist-put cell :rows
               (cl-loop for row in (plist-get cell :rows)
                        for display = (get-text-property 0 'display row)
                        collect
                        (if display
                            (pcase-let ((`((slice ,_ ,y ,_ ,h) ,image) display))
                              (propertize " " 'display `((slice ,left ,y ,width ,h) ,image)
                                          'line-height t 'rear-nonsticky '(display)))
                          (let ((text (truncate-string-to-width
                                       row (/ width (max 1 (frame-char-width))))))
                            (if (string-empty-p text) padding text)))))
    (plist-put cell :padding padding)
    (plist-put cell :width width)))

(defun chirp-render--fit-media-single-row (cells max-width)
  "Return (VISIBLE . HIDDEN-COUNT) for CELLS fitting within MAX-WIDTH pixels.
When even a badge and a slice cannot fit together, show the first item alone.
Every item opens the full gallery."
  (let ((gap chirp-render--media-grid-gap))
    (if (or (null max-width)
            (<= (+ (cl-loop for cell in cells sum (plist-get cell :width))
                   (* gap (1- (length cells))))
                max-width))
        (cons cells 0)
      (let* ((badge-p (and (cdr cells)
                           (> max-width (+ gap chirp-render--media-overflow-card-width))))
             (budget (if badge-p (- max-width gap chirp-render--media-overflow-card-width)
                       max-width))
             (first (car cells))
             (width (plist-get first :width)))
        (when (> width budget)
          (chirp-render--clip-media-cell first budget))
        (let ((used (plist-get first :width))
              (remaining (cdr cells))
              (visible (list first)))
          (while (and remaining
                      (<= (+ used gap (plist-get (car remaining) :width)) budget))
            (setq used (+ used gap (plist-get (car remaining) :width)))
            (push (pop remaining) visible))
          (cons (nreverse visible) (if badge-p (length remaining) 0)))))))

(defun chirp-render--media-overflow-cell (media index hidden-count row-count row-metrics)
  "Return a `+HIDDEN-COUNT' overflow cell targeting MEDIA at INDEX.

ROW-COUNT and ROW-METRICS align the badge card height with the visible strip."
  (let* ((target-height (* (max 1 row-count) (car row-metrics)))
         (badge (chirp-media-overflow-badge-image
                 hidden-count
                 chirp-render--media-overflow-card-width
                 target-height)))
    (if badge
        (append (list :media media :index index :overflow-count hidden-count)
                (chirp-render--thumbnail-cell badge row-metrics))
      (let ((label (format "+%d" hidden-count)))
        (list :media media
              :index index
              :width chirp-render--media-overflow-card-width
              :rows (list (propertize label 'face 'chirp-media-placeholder-face))
              :padding (make-string (length label) ?\s)
              :overflow-count hidden-count)))))

(defun chirp-render--insert-media-grid
    (media-list &optional prefix prefix-face)
  "Insert one horizontal row of sliced media thumbnails for MEDIA-LIST.

Precede each slice row with PREFIX using PREFIX-FACE when provided.  When more
items exist than fit on a single row, append a clickable `+N' badge card;
opening any item lets the user cycle through the full MEDIA-LIST."
  (pcase-let* ((row-metrics
                (chirp-render--thumbnail-row-metrics prefix prefix-face))
               (cells
                (cl-loop for media in media-list
                         for index from 0
                         collect (chirp-render--media-grid-cell
                                  media index row-metrics)))
               (`(,visible . ,hidden-count)
                (chirp-render--fit-media-single-row
                 cells (chirp-render--media-grid-max-width prefix)))
               (row-count (apply #'max
                                 (mapcar (lambda (cell)
                                           (length (plist-get cell :rows)))
                                         visible)))
               (band (if (> hidden-count 0)
                         (let ((first-hidden (length visible)))
                           (append visible
                                   (list (chirp-render--media-overflow-cell
                                          (nth first-hidden media-list)
                                          first-hidden
                                          hidden-count
                                          row-count
                                          row-metrics))))
                       visible))
               (final-row-count (apply #'max
                                       (mapcar (lambda (cell)
                                                 (length (plist-get cell :rows)))
                                               band)))
               (gap-spacer (propertize
                            " "
                            'display `(space :width (,chirp-render--media-grid-gap))
                            'line-height t)))
    (dotimes (row final-row-count)
      (chirp-render--insert-prefix prefix prefix-face)
      (cl-loop for cell in band
               for cell-index from 0
               do
               (when (> cell-index 0)
                 (insert gap-spacer))
               (let ((start (point)))
                 (insert (or (nth row (plist-get cell :rows))
                             (plist-get cell :padding)))
                 (chirp-render--mark-media-region
                  start (point)
                  (plist-get cell :media) media-list (plist-get cell :index))))
      (when (< (1+ row) final-row-count)
        (insert (propertize "\n" 'line-height t))))))

(defun chirp-render--insert-media-text-cell (media media-list index &optional prefix prefix-face)
  "Insert one compact text entry for hidden MEDIA.

Associate it with INDEX in MEDIA-LIST.  Precede it with PREFIX using
PREFIX-FACE when provided."
  (chirp-render--insert-prefix prefix prefix-face)
  (let ((start (point)))
    (insert (propertize (chirp-render--media-placeholder-text media)
                        'face 'chirp-media-placeholder-face))
    (chirp-render--apply-wrap-prefix start (point) prefix prefix-face)
    (chirp-render--mark-media-region start (point) media media-list index)))

(defun chirp-render-insert-media-strip (media-list &optional prefix prefix-face)
  "Insert a grid of thumbnails for MEDIA-LIST.

Precede each row with PREFIX using PREFIX-FACE when provided."
  (when media-list
    (if (not chirp-show-tweet-media)
        (cl-loop for media in media-list
                 for index from 0
                 do (unless (zerop index)
                      (insert "\n"))
                 do (chirp-render--insert-media-text-cell media media-list index prefix prefix-face))
      (chirp-render--insert-media-grid media-list prefix prefix-face))
    (insert "\n\n")))

(defun chirp-render--insert-mention-handle (handle)
  "Insert clickable @HANDLE with profile navigation properties."
  (let ((tag (format "@%s" (string-remove-prefix "@" handle))))
    (insert (propertize tag
                        'face 'chirp-handle-face
                        'chirp-mention tag
                        'mouse-face 'highlight
                        'pointer 'hand
                        'help-echo "RET: open profile  a: add to list  C-u a: remove"))))

(cl-defun chirp-render--insert-tweet
    (tweet &key prefix prefix-face show-reply-context article-mode reply-parent filtered-rule)
  "Insert TWEET at point, optionally prefixed for thread rendering.

Use PREFIX and PREFIX-FACE for indentation.  When SHOW-REPLY-CONTEXT is
non-nil, show the reply target.  A string supplies context when no target
handle is available.  ARTICLE-MODE controls full article rendering, and
REPLY-PARENT supplies the visible parent.  FILTERED-RULE labels a revealed
reply with its matched rule."
  (let* ((start (point))
         (outer-prefix prefix)
         (avatar-size (chirp-render--author-avatar-size))
         (prefix (if avatar-size
                     (concat prefix (propertize " " 'display `(space :width (,avatar-size))) " ")
                   prefix))
         (author (plist-get tweet :author-name))
         (handle (plist-get tweet :author-handle))
         (retweeted-by (plist-get tweet :retweeted-by))
         (created-at (plist-get tweet :created-at))
         (article-mode
          (if (or (eq article-mode 'full)
                  (chirp--tweet-expanded-p tweet))
              'full
            article-mode))
         (meta-start nil)
         (action-regions nil))
    (when filtered-rule
      (chirp-render--insert-face-text (format "[filtered: %s]" filtered-rule)
                                      'chirp-thread-reply-context-face prefix prefix-face))
    (when reply-parent
      (chirp-render--insert-list-reply-context tweet reply-parent prefix prefix-face))
    (when (and show-reply-context
               (eq (plist-get tweet :timeline-context) 'related))
      (chirp-render--insert-prefix prefix prefix-face)
      (insert (propertize "Related tweet"
                          'face 'chirp-thread-related-context))
      (insert "\n"))
    (when retweeted-by
      (chirp-render--insert-prefix prefix prefix-face)
      (insert (propertize "retweeted by " 'face 'chirp-social-context-face))
      (chirp-render--insert-mention-handle retweeted-by)
      (insert "\n"))
    (chirp-render--insert-prefix outer-prefix prefix-face)
    (chirp-render-insert-author author handle (plist-get tweet :author-avatar-url))
    (when created-at
      (insert "  ")
      (insert (chirp-render-timestamp created-at)))
    (when-let* ((view-count (plist-get tweet :view-count)))
      (insert (propertize (if created-at " · " "  ") 'face 'chirp-meta-face))
      (chirp-render--insert-metric 'view view-count))
    (insert (if avatar-size (propertize "\n" 'line-spacing 4) "\n"))
    (when (and show-reply-context (not reply-parent))
      (if-let* ((target (plist-get tweet :reply-to-handle)))
          (progn
            (chirp-render--insert-prefix prefix prefix-face)
            (insert (propertize "replying to " 'face 'chirp-thread-reply-context-face))
            (chirp-render--insert-mention-handle target)
            (insert "\n"))
        (when (stringp show-reply-context)
          (chirp-render--insert-face-text show-reply-context 'chirp-thread-reply-context-face
                                          prefix prefix-face))))
    (chirp-render--apply-wrap-prefix start (point) prefix prefix-face)
    (chirp-render--insert-tweet-body tweet prefix prefix-face)
    (chirp-render--insert-translation tweet prefix prefix-face)
    (if (and (eq article-mode 'full) (plist-get tweet :article-text))
        (chirp-render--insert-article-body tweet prefix prefix-face)
      (chirp-render--insert-article-card tweet prefix prefix-face))
    (when-let* ((card (chirp-media-tweet-link-card tweet)))
      (chirp-render--insert-link-card card prefix prefix-face))
    (chirp-render-insert-media-strip (plist-get tweet :media)
                                     prefix
                                     prefix-face)
    (chirp-render--insert-quoted-tweet tweet prefix prefix-face)
    (setq meta-start (point))
    (chirp-render--insert-prefix prefix prefix-face)
    (push (cons 'reply
                (chirp-render--insert-metric
                 'reply (plist-get tweet :reply-count)))
          action-regions)
    (insert "   ")
    (push (cons 'retweet
                (chirp-render--insert-state-metric 'retweet tweet :retweeted-p :retweet-count))
          action-regions)
    (insert "   ")
    (push (cons 'like
                (chirp-render--insert-state-metric 'like tweet :liked-p :like-count))
          action-regions)
    (insert "   ")
    (push (cons 'quote (chirp-render--insert-metric 'quote (plist-get tweet :quote-count)))
          action-regions)
    (insert "   ")
    (push (cons 'bookmark
                (chirp-render--insert-state-metric 'bookmark tweet :bookmarked-p :bookmark-count))
          action-regions)
    (insert "\n")
    (chirp-render--apply-wrap-prefix meta-start (point) prefix prefix-face)
    (insert "\n")
    (chirp-render-mark-entry start (point) tweet)
    (dolist (action-region action-regions)
      (pcase-let ((`(,action ,region-start . ,region-end) action-region))
        (if (chirp-post-action-available-p tweet action)
            (chirp-render--mark-tweet-action-region region-start region-end action)
          (add-face-text-property region-start region-end 'shadow))))
    (put-text-property meta-start (point) 'rear-nonsticky t)))

(defun chirp-render-prepare-tweets (tweets buffer)
  "Load media and quoted post details for TWEETS displayed in BUFFER."
  (chirp-media-prefetch-tweets tweets buffer)
  (chirp-enrich-quoted-tweets tweets buffer))

(defun chirp-render-insert-tweet (tweet &optional notification-context prefix)
  "Insert TWEET at point.
Show the reply target or NOTIFICATION-CONTEXT below the author when supplied.
Indent the card with PREFIX."
  (chirp-render--insert-tweet tweet :prefix prefix :show-reply-context notification-context))

(defun chirp-render--tweet-separator-line ()
  "Return the tweet separator line, or nil when disabled."
  (when (and (stringp chirp-tweet-separator)
             (not (string-empty-p chirp-tweet-separator)))
    (concat (make-string (max 0 chirp-tweet-separator-indent) ?\s)
            chirp-tweet-separator)))

(defun chirp-render-insert-tweet-separator ()
  "Insert the configured separator between tweet list entries."
  (when-let* ((line (chirp-render--tweet-separator-line)))
    ;; Drop the trailing blank line from the previous tweet so the separator
    ;; sits directly between entries without extra blank lines above or below.
    (when (and (> (point) (1+ (point-min)))
               (eq (char-before (point)) ?\n)
               (eq (char-before (1- (point))) ?\n))
      (delete-char -1))
    (insert (propertize line 'face 'chirp-tweet-separator-face))
    (insert "\n")))

(defvar-local chirp-render--reply-parents nil
  "Post IDs and conversation/author pairs in the current reply chain.")

(defvar-local chirp-render--last-tweet nil
  "Last tweet rendered in the current list.")

(defun chirp-render-insert-tweet-list (tweets &optional previous focus-id filtered)
  "Insert TWEETS, continuing the adjacent reply chain ending at PREVIOUS.
In a thread, FOCUS-ID identifies the post whose article opens in full.
FILTERED associates revealed tweets with their matched rule labels."
  (unless (and previous (eq previous chirp-render--last-tweet))
    (setq chirp-render--last-tweet previous
          chirp-render--reply-parents (make-hash-table :test #'equal))
    (when previous (chirp-render--index-parent previous chirp-render--reply-parents)))
  (dolist (tweet tweets)
    (let* ((key (or (plist-get tweet :reply-to-id)
                    (when-let* ((conversation (plist-get tweet :conversation-id))
                                (handle (plist-get tweet :reply-to-handle)))
                      (cons conversation (downcase handle)))))
           (parent (and key (gethash key chirp-render--reply-parents))))
      (unless parent
        ;; A section heading already separates the posts on either side.
        (when (and chirp-render--last-tweet (not (bobp))
                   (get-text-property (1- (point)) 'chirp-entry-item))
          (chirp-render-insert-tweet-separator))
        (clrhash chirp-render--reply-parents))
      (chirp-render--insert-tweet
       tweet :prefix (and parent chirp-render-list-reply-prefix) :reply-parent parent
       :show-reply-context t
       :article-mode (and focus-id (equal focus-id (plist-get tweet :id)) 'full)
       :filtered-rule (cdr (assq tweet filtered)))
      (chirp-render--index-parent tweet chirp-render--reply-parents)
      (setq chirp-render--last-tweet tweet))))

(defun chirp-render-insert-filter-toggle (count expanded)
  "Insert the control for COUNT filtered replies, currently shown if EXPANDED."
  (insert (propertize (format "%s %d filtered %s"
                              (if expanded "Hide" "Show") count
                              (if (= count 1) "reply" "replies"))
                      'face 'chirp-thread-divider-face 'chirp-replies-heading t
                      'pointer 'hand 'mouse-face 'highlight
                      'help-echo "RET or click to toggle filtered replies")
          "\n\n"))

(defun chirp-render-insert-user-summary (user)
  "Insert USER summary."
  (let ((start (point)))
    (chirp-render-insert-author (plist-get user :name) (plist-get user :handle)
                                (plist-get user :avatar-url))
    (insert "\n")
    (when-let* ((bio (plist-get user :bio)))
      (unless (string-empty-p bio)
        (chirp-render--insert-filled-text bio)))
    (when-let* ((action-label (chirp-render--profile-follow-action-label user))
                (handle (plist-get user :handle)))
      (let ((action-start (point)))
        (insert (propertize action-label 'face 'chirp-profile-action-face))
        (chirp-render--mark-profile-action-region
         action-start (point) 'toggle-follow handle))
      (when (and (plist-get user :viewer-following-p)
                 (plist-get user :viewer-followed-by-p))
        (insert (propertize "  Mutuals" 'face 'chirp-profile-action-secondary-face)))
      (insert "\n"))
    (let ((following-start (point)))
      (insert (propertize
               (format "Following %s" (chirp-format-count (plist-get user :following)))
               'face 'chirp-action-metric-face))
      (chirp-render--mark-profile-list-region
       following-start (point) 'following (plist-get user :handle)))
    (insert "   ")
    (let ((followers-start (point)))
      (insert (propertize
               (format "Followers %s" (chirp-format-count (plist-get user :followers)))
               'face 'chirp-action-metric-face))
      (chirp-render--mark-profile-list-region
       followers-start (point) 'followers (plist-get user :handle)))
    (insert "\n")
    (insert (propertize (format "Posts %s" (chirp-format-count (plist-get user :posts)))
                        'face 'chirp-meta-face))
    (when-let* ((joined (plist-get user :joined)))
      (insert (propertize
               (format " · Joined %s"
                       (condition-case nil
                           (format-time-string "%b %Y" (date-to-time joined))
                         (error joined)))
               'face 'chirp-meta-face)))
    (insert "\n")
    (when-let* ((url (plist-get user :profile-url)))
      (let ((start (point)))
        (insert (propertize url 'face 'link))
        (chirp-render--mark-url-region start (point) url))
      (insert "\n"))
    (insert "\n")
    (chirp-render-mark-entry start (point) user)))

(provide 'chirp-render)

;;; chirp-render.el ends here
