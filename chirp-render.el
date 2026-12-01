;;; chirp-render.el --- Rendering helpers for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Shared text, link, tweet, and media rendering for Chirp view buffers.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'svg)
(require 'seq)
(require 'text-property-search)
(require 'url-parse)
(require 'chirp-core)
(require 'chirp-media)
(require 'nerd-icons nil t)

(declare-function image-size "image.c" (spec &optional pixels frame))

(defface chirp-author-face
  '((t :inherit (bold font-lock-keyword-face)))
  "Face used for author names."
  :group 'chirp)

(defface chirp-premium-badge-face
  '((((class color) (background light)) :foreground "#0969da")
    (((class color) (background dark)) :foreground "#1d9bf0")
    (t :inherit bold))
  "Face used for X Premium blue checkmarks."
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
  '((t :inherit (link font-lock-constant-face)))
  "Face used for links and inline expansion controls in posts and articles."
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

(defcustom chirp-show-entry-separators t
  "When non-nil, draw a subtle horizontal hairline between top-level entries."
  :type 'boolean
  :group 'chirp)

(defface chirp-quoted-tweet-block-face
  '((((class color) (background light))
     :background "#f4f6f8"
     :extend t)
    (((class color) (background dark))
     :background "#1e242c"
     :extend t)
    (t :inherit fringe
       :foreground unspecified
       :extend t))
  "Face layered beneath quoted-tweet cards."
  :group 'chirp)

(defface chirp-card-block-face
  '((((class color) (background light))
     :background "#f6f8fa"
     :extend t)
    (((class color) (background dark))
     :background "#1c2128"
     :extend t)
    (t :inherit chirp-quoted-tweet-block-face))
  "Face layered beneath external link cards and X Article cards."
  :group 'chirp)

(defface chirp-quote-border-face
  '((((class color) (background light)) :foreground "#64748b")
    (((class color) (background dark)) :foreground "#6e7f91")
    (t :inherit shadow))
  "Face used for the left accent rail on quoted-tweet cards."
  :group 'chirp)

(defface chirp-link-card-border-face
  '((((class color) (background light)) :foreground "#3b82f6")
    (((class color) (background dark)) :foreground "#58a6ff")
    (t :inherit link))
  "Face used for the left accent rail on external link cards."
  :group 'chirp)

(defface chirp-article-card-border-face
  '((((class color) (background light)) :foreground "#d97706")
    (((class color) (background dark)) :foreground "#e3b341")
    (t :inherit warning))
  "Face used for the left accent rail on X Article cards."
  :group 'chirp)

(defface chirp-reply-rail-face
  '((((class color) (background light)) :foreground "#94a3b8")
    (((class color) (background dark)) :foreground "#484f58")
    (t :inherit shadow))
  "Face used for thread connectors and section divider rules."
  :group 'chirp)

(defface chirp-entry-separator-face
  '((((class color) (background light))
     :foreground "#e2e8f0"
     :strike-through "#e2e8f0")
    (((class color) (background dark))
     :foreground "#2d333b"
     :strike-through "#2d333b")
    (t :inherit shadow))
  "Face used for the subtle horizontal hairline between entries."
  :group 'chirp)

(defface chirp-thread-section-face
  '((((class color) (background light)) :foreground "#64748b" :weight semi-bold)
    (((class color) (background dark)) :foreground "#8b949e" :weight semi-bold)
    (t :inherit shadow))
  "Face used for thread section headings such as Replies."
  :group 'chirp)

(defface chirp-quoted-tweet-face
  '((t :inherit (bold font-lock-doc-face)))
  "Face used for quoted-tweet author names."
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
  "Face used for the related tweets heading in thread views."
  :group 'chirp)

(defconst chirp-render-list-reply-prefix "  "
  "Indentation used for direct replies to the previous visible tweet.")

(defconst chirp-render-media-line-spacing 0.25
  "Vertical spacing around graphical media rows, relative to default line height.")

(defconst chirp-render-card-line-spacing 0.35
  "Vertical breathing space above and below embedded cards.")

(defun chirp-render--pixel-bar (border-face width &optional fallback)
  "Return a solid vertical bar in BORDER-FACE of WIDTH pixels for graphical frames.
On text terminals, return FALLBACK (default \"▎\") styled with BORDER-FACE."
  (let ((text (or fallback "▎")))
    (if (display-graphic-p)
        (let ((color (face-foreground border-face nil t)))
          (propertize text
                      'display `(space :width (,width))
                      'face (if (and (stringp color)
                                     (not (equal color "unspecified-fg")))
                                (list (list :background color) border-face)
                              (list :inverse-video t border-face))))
      (propertize text 'face border-face))))

(defun chirp-render-card-rail (border-face &optional block-face)
  "Return a continuous left accent rail with BORDER-FACE and optional BLOCK-FACE."
  (let ((bar (chirp-render--pixel-bar border-face 3 "▎"))
        (gap (if (display-graphic-p)
                 (propertize " " 'display '(space :width (8)) 'face block-face)
               (if block-face (propertize " " 'face block-face) " "))))
    (when (and block-face (not (display-graphic-p)))
      (add-face-text-property 0 1 block-face 'append bar))
    (concat bar gap)))

(defun chirp-render--seal-card-spacing (start end)
  "Convert internal `line-spacing' in START..END to `line-height'.
Keeping spacing inside the row box prevents horizontal breaks across
a card's left accent rail and tinted background."
  (let ((pos start)
        row-height)
    (while (< pos end)
      (let ((next (next-single-property-change pos 'line-spacing nil end))
            (spacing (get-text-property pos 'line-spacing)))
        (when (and (numberp spacing) (> spacing 0)
                   (not (get-text-property pos 'line-height)))
          (let ((ratio (if (floatp spacing)
                           spacing
                         (unless row-height
                           (setq row-height
                                 (max 1 (if (display-graphic-p)
                                            (car (chirp-render--thumbnail-row-metrics))
                                          16))))
                         (/ (float spacing) row-height))))
            (remove-text-properties pos next '(line-spacing nil))
            (put-text-property pos next 'line-height
                               `((nil . 1.0) (nil . ,(+ 1.0 ratio))))))
        (setq pos next)))))

(defun chirp-render--pad-before-media (&optional spacing)
  "Add vertical SPACING on the preceding text line before graphical media or cards."
  (let ((prev (1- (point))))
    (when (and (> prev (point-min))
               (eq (char-after prev) ?\n)
               (not (eq (char-after (1- prev)) ?\n))
               (not (get-text-property prev 'line-spacing))
               (not (eq (get-text-property prev 'line-height) t)))
      (put-text-property prev (point) 'line-spacing
                         (or spacing chirp-render-media-line-spacing)))))

(defun chirp-render--pad-block-end (&optional spacing)
  "Add vertical SPACING below the line ending right before point."
  (let ((prev (1- (point))))
    (when (and (>= prev (point-min))
               (eq (char-after prev) ?\n)
               (not (eq (get-text-property prev 'line-height) t)))
      (put-text-property prev (point) 'line-spacing
                         (or spacing chirp-render-card-line-spacing)))))

(defun chirp-render--insert-card-block (prefix border-face block-face draw-fn)
  "Insert a left-rail shaded card after PREFIX using BORDER-FACE and BLOCK-FACE.
DRAW-FN is called with the inner card prefix and inserts the card body.
Return `(START . END)' when content was inserted, or nil."
  (chirp-render--pad-before-media chirp-render-card-line-spacing)
  (let* ((start (point))
         (card-prefix (concat prefix (chirp-render-card-rail border-face block-face))))
    (funcall draw-fn card-prefix)
    (when (> (point) start)
      ;; Avoid an empty shaded trailing line after an inner media strip.
      (while (and (> (- (point) start) 1)
                  (eq (char-before) ?\n)
                  (eq (char-before (1- (point))) ?\n))
        (delete-char -1))
      (chirp-render--seal-card-spacing start (1- (point)))
      (chirp-render-indent start (point) card-prefix)
      (add-face-text-property start (point) block-face 'append)
      (chirp-render--pad-block-end chirp-render-card-line-spacing)
      (cons start (point)))))

(defface chirp-social-context-face
  '((t :inherit shadow))
  "Face used for home/following social context lines."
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
                           help-echo "RET: open author profile  x +: list member  o: browser"))))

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
          (capitalize (symbol-name mode))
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

(defun chirp-render-indent (start end prefix)
  "Display PREFIX before lines from START to END, including visual wraps.
Preserve the more specific indentation of nested cards."
  (when prefix
    (let ((props (list 'line-prefix prefix 'wrap-prefix prefix)))
      (while (< start end)
        (let ((next (next-single-property-change start 'line-prefix nil end)))
          (unless (get-text-property start 'line-prefix)
            (add-text-properties start next props))
          (setq start next))))))

(defvar chirp-render--icon-cache (make-hash-table :test #'equal)
  "Cached icon glyphs keyed by `(NAME . FACE)'.")

(defun chirp-render--icon (fn name face fallback)
  "Return a cached Nerd Icon from FN for NAME in FACE, or propertized FALLBACK."
  (if (fboundp fn)
      (let ((key (list fn name face)))
        (or (gethash key chirp-render--icon-cache)
            (chirp-cache-put key (funcall fn name :face face)
                             chirp-render--icon-cache 128)))
    (propertize fallback 'face face)))

(defun chirp-render--retweet-icon (face fallback)
  "Return the repost icon in FACE, using FALLBACK when Nerd Icons is absent."
  (chirp-render--icon 'nerd-icons-faicon "nf-fa-retweet" face fallback))

(defun chirp-render--metric-string (label value &optional active)
  "Return a metric string for LABEL and VALUE.

When ACTIVE is non-nil, emphasize the metric."
  (let* ((face (chirp-render--metric-face label active))
         (prefix
          (pcase label
            ('reply
             (chirp-render--icon 'nerd-icons-faicon "nf-fa-reply" face "Replies"))
            ('retweet
             (chirp-render--retweet-icon face (if active "RTed" "RT")))
            ('like
             (chirp-render--icon 'nerd-icons-faicon "nf-fa-heart" face
                                 (if active "Liked" "Likes")))
            ('quote
             (chirp-render--icon 'nerd-icons-mdicon "nf-md-format_quote_open" face "Quotes"))
            ('bookmark
             (chirp-render--icon 'nerd-icons-mdicon "nf-md-bookmark" face
                                 (if active "Saved" "Bookmarks")))
            ('view
             (chirp-render--icon 'nerd-icons-mdicon "nf-md-eye" face "Views"))
            (_
             (format "%s" label)))))
    (propertize (format "%s %s" prefix (chirp-format-count value))
                'face face)))

(defun chirp-render--insert-actions (tweet)
  "Insert the action buttons with their current counts and state for TWEET."
  (pcase-dolist (`(,action ,count-key . ,state-key)
                 '((reply :reply-count) (retweet :retweet-count . :retweeted-p)
                   (like :like-count . :liked-p) (quote :quote-count)
                   (bookmark :bookmark-count . :bookmarked-p)))
    (unless (eq action 'reply) (insert "   "))
    (let* ((start (point))
           (count (plist-get tweet count-key))
           (state (and state-key (chirp-boolean-value (plist-get tweet state-key))))
           (pending (and state-key
                         (gethash (list chirp-view-session (plist-get tweet :id) state-key)
                                  chirp-pending-tweet-states)))
           (active (if pending (eq pending 'on) state)))
      (insert (chirp-render--metric-string
               action (if (eq active state) count (chirp-adjust-count count (if active 1 -1)))
               active))
      (if (chirp-post-action-available-p tweet action)
          (chirp-render--mark-tweet-action-region start (point) action)
        (add-face-text-property start (point) 'shadow)))))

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
    (error (propertize (format "%s" stamp) 'face 'chirp-meta-face))))

(defun chirp-render--mark-text-links (start end)
  "Activate links carried by text between START and END."
  (while (< start end)
    (let ((next (next-single-property-change start 'chirp-link-url nil end)))
      (when-let* ((url (get-text-property start 'chirp-link-url)))
        (add-face-text-property start next 'chirp-link-face t)
        (chirp-render--mark-url-region start next url))
      (setq start next))))

(defun chirp-render--insert-filled-text (text)
  "Insert TEXT and let Emacs wrap it visually in the current window."
  (dolist (line (split-string text "\n" nil))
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
                         'help-echo (if mention "RET: open profile  x +: list member" "Search hashtag")))))))
          (chirp-render--mark-text-links start end)))
      (insert "\n"))))

(defun chirp-render--insert-face-text (text face)
  "Insert TEXT using FACE and end the line."
  (insert (propertize text 'face face) "\n"))

(defun chirp-render--translation-text (tweet)
  "Return the cached translation for TWEET if it adds readable text."
  (let ((source (plist-get tweet :translation-auto-source))
        (language (plist-get tweet :translation-language)))
    (when-let* ((translation (chirp-first-nonblank (plist-get tweet :translation)))
                ((not (member (string-trim translation)
                              (list (plist-get tweet :text) (plist-get tweet :raw-text)))))
                ((or (null source)
                     (and (chirp-language-matches-p language chirp-translation-language)
                          (chirp-auto-translate-language-p source chirp-translation-language)))))
      translation)))

(defun chirp-render--tweet-body-text (tweet)
  "Return TWEET text with any trailing card link omitted."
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
    text))

(defun chirp-render--insert-tweet-body (tweet &optional quoted)
  "Insert the text and translation of TWEET, using a shorter preview if QUOTED."
  (let* ((id (plist-get tweet :id))
         (limit (and id (not (chirp--tweet-expanded-p tweet)) (if quoted 140 280)))
         (text (chirp-render--tweet-body-text tweet))
         (translation (chirp-render--translation-text tweet))
         folded)
    (cl-flet ((preview (value max-length)
                (if (and max-length (> (length value) max-length))
                    (progn
                      (setq folded t)
                      (concat (string-trim-right (substring value 0 max-length)) "…"))
                  value)))
      (unless (string-empty-p text)
        (setq text (preview text (and limit (min limit (or (plist-get tweet :preview-length) limit)))))
        (chirp-render--insert-filled-text
         (if (and quoted limit) (replace-regexp-in-string "[ \t\n\r]+" " " text t) text)))
      (when translation
        (chirp-render--insert-face-text
         (if-let* ((lang (plist-get tweet :translation-language)))
             (format "Translation · %s" lang) "Translation")
         'chirp-meta-face)
        (chirp-render--insert-face-text (preview translation limit) 'chirp-translation-face)))
    (when folded
      (insert (propertize "Show more" 'face 'chirp-link-face 'pointer 'hand
                          'mouse-face 'highlight 'chirp-expand-tweet-id id)
              "\n"))))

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

(defvar-local chirp-render--layout-width nil
  "Narrowest window body width used to lay out cards and media strips.")

(defvar-local chirp-render--layout-unit nil
  "Unit of `chirp-render--layout-width': `px' for graphical frames, `cols' for TTY.")

(defvar-local chirp-render--layout-scale 0
  "Text scale used for the current media slices.")

(defun chirp-render--insert-article-card (tweet prefix &optional quoted)
  "Insert TWEET's article card with PREFIX.
A QUOTED card opens its post so the parent remains in view."
  (when (or (plist-get tweet :article-title) (plist-get tweet :article-preview)
            (chirp-tweet-article-body tweet))
    (let* ((title (plist-get tweet :article-title))
           (preview (chirp-tweet-article-preview tweet))
           (expand (and (not quoted) (chirp-tweet-article-body tweet t) (plist-get tweet :id)))
           (bounds
            (chirp-render--insert-card-block
             prefix
             'chirp-article-card-border-face
             (if quoted 'chirp-quoted-tweet-block-face 'chirp-card-block-face)
             (lambda (card-prefix)
               (let* ((width (when-let* ((available (chirp-render--media-grid-max-width
                                                     card-prefix 540 72)))
                               (min 540 available)))
                      (columns (max 1 (- (if width (/ width (max 1 (frame-char-width)))
                                           (min 72 (- (or chirp-render--layout-width (window-body-width))
                                                      (string-width (or card-prefix "")))))
                                         2))))
                 (unless (and width chirp-show-tweet-media
                              (when-let* ((url (plist-get tweet :article-cover-url)))
                                (chirp-render--insert-card-image
                                 url card-prefix (min width (max 1 chirp-media-strip-max-width)))))
                   (chirp-render--insert-face-text "X Article" 'chirp-meta-face))
                 (when (and title (not (equal title (plist-get tweet :text))))
                   (chirp-render--insert-face-text (chirp-render--article-card-text title columns)
                                                   'chirp-article-title-face)
                   (when width (put-text-property (1- (point)) (point) 'line-spacing 3)))
                 (when (and preview (not (member preview (list title (plist-get tweet :text)))))
                   (when (and (plist-get tweet :article-preview)
                              (not (or (string-suffix-p "…" preview) (string-suffix-p "..." preview)
                                       (equal preview (chirp-tweet-article-body tweet)))))
                     (setq preview (concat preview "…")))
                   (chirp-render--insert-face-text (chirp-render--article-card-text preview columns t)
                                                   'chirp-article-summary-face)))))))
      (when bounds
        (add-text-properties
         (car bounds) (max (car bounds) (1- (cdr bounds)))
         `(pointer hand mouse-face highlight help-echo "Read article"
                   ,@(when expand (list 'chirp-expand-tweet-id expand))))))))

(defun chirp-render--table-cells (line)
  "Split a pipe table LINE, keeping escaped pipes inside cells."
  (let* ((row (string-trim line)) (start 0) (pos 0) cells)
    (while (string-match (rx (or (seq "\\" nonl) "|")) row pos)
      (setq pos (match-end 0))
      (when (= (aref row (match-beginning 0)) ?|)
        (unless (= pos 1)
          (push (string-trim (substring row start (1- pos))) cells))
        (setq start pos)))
    (when (< start (length row))
      (push (string-trim (substring row start)) cells))
    (nreverse cells)))

(defun chirp-render--link-destination-end (text start)
  "Find the end of a Markdown link destination in TEXT after START."
  (cl-loop with depth = 1
           for i from start below (length text)
           do (pcase (aref text i)
                (?\\ (cl-incf i))
                (?\( (cl-incf depth))
                (?\) (when (zerop (cl-decf depth)) (cl-return i)))
                ((or ?\s ?\t ?\n ?\r) (cl-return nil)))))

(defun chirp-render--article-links (text)
  "Replace Markdown links in TEXT with labels carrying their target URLs."
  (let ((pos 0) (last 0) parts)
    (while (string-match
            (rx "[" (group (+ (or (seq "\\" nonl) (not (in "]\\\n"))))) "]("
                (group (or "https://" "http://")))
            text pos)
      (setq pos (match-end 0))
      (when-let* ((end (chirp-render--link-destination-end text pos))
                  ((> end pos)))
        (let ((label (match-string 1 text))
              (url (substring text (match-beginning 2) end)))
          (push (substring text last (match-beginning 0)) parts)
          (push (propertize
                 (replace-regexp-in-string (rx "\\" (group (in "[]\\"))) "\\1" label)
                 'chirp-link-url
                 (replace-regexp-in-string (rx "\\" (group (in "()\\"))) "\\1" url))
                parts))
        (setq last (1+ end) pos last)))
    (if parts (apply #'concat (nreverse (cons (substring text last) parts))) text)))

(defun chirp-render--table-cell-text (cell)
  "Return CELL with its Markdown links, escapes, and bold spans rendered."
  (replace-regexp-in-string
   (rx (or (seq "\\" (in "|\\*"))
           (seq "**" (+ (not (in "*"))) "**")))
   (lambda (s)
     (if (= (aref s 0) ?\\) (substring s 1)
       (propertize (substring s 2 -2) 'face 'bold)))
   (chirp-render--article-links cell) t t))

(defun chirp-render--read-table (lines)
  "Read a pipe table at LINES and return (ROWS . REMAINING-LINES)."
  (when (and (cadr lines) (string-search "|" (car lines))
             (string-match-p (rx string-start (+ (in " |:\t-")) string-end) (cadr lines)))
    (let ((head (chirp-render--table-cells (car lines)))
          (rule (chirp-render--table-cells (cadr lines)))
          (rest (cddr lines)) rows)
      (when (and head (= (length head) (length rule))
                 (seq-every-p (lambda (cell)
                                (string-match-p (rx string-start (? ":") (+ "-") (? ":") string-end)
                                                cell))
                              rule))
        (push head rows)
        (while (and rest
                    (not (string-match-p
                          (rx string-start (* blank)
                              (or string-end ">" (seq (or (+ "#") (in "*+-")
                                                          (seq (+ digit) (in ".)")))
                                                      (or blank string-end))
                                  (seq (or (>= 3 "-") (>= 3 "*") (>= 3 "_")) (* blank) string-end)))
                          (car rest))))
          (let ((cells (chirp-render--table-cells (pop rest))))
            (push (mapcar (lambda (_) (or (pop cells) "")) head) rows)))
        (cons (mapcar (lambda (row) (mapcar #'chirp-render--table-cell-text row))
                      (nreverse rows))
              rest)))))

(defun chirp-render--table-cell-lines (text width)
  "Wrap TEXT to WIDTH columns, including words wider than the cell."
  (let (lines)
    (dolist (line (split-string (string-fill text width) "\n"))
      (if (<= (string-width line) width)
          (push line lines)
        (let ((start 0) (pos 0) (used 0))
          (dolist (glyph (string-glyph-split line))
            (let ((size (string-width glyph)))
              (when (and (> pos start) (> (+ used size) width))
                (push (substring line start pos) lines)
                (setq start pos used 0))
              (cl-incf used size)
              (cl-incf pos (length glyph))))
          (push (substring line start) lines))))
    (nreverse lines)))

(defun chirp-render--insert-table-grid (rows widths compact align)
  "Insert ROWS using column WIDTHS and thin separators when COMPACT.
ALIGN is the graphical table's pixel offset and cell width, or nil."
  (let ((gap (if compact 1 3)))
    (cl-loop for row in rows for header = t then nil do
             (let ((cells (cl-mapcar #'chirp-render--table-cell-lines row widths))
                   (beg (point)))
               (while (seq-some #'identity cells)
                 (cl-loop for cell in cells for widths-left on widths
                          for width = (car widths-left) for s = (or (car cell) "")
                          sum (+ width gap) into column
                          do (insert s)
                          when (cdr widths-left)
                          do (let* ((n (- (+ width (if compact 0 1)) (string-width s)))
                                    (pad (make-string (max (if align 1 0) n) ?\s)))
                               (when align
                                 ;; Align separators even when Emacs substitutes a font.
                                 (put-text-property
                                  0 (length pad) 'display
                                  (list 'space :align-to
                                        (list (+ (car align) (* (- column gap) (cdr align)))))
                                  pad))
                               (insert pad (if compact "│" "│ "))))
                 (insert "\n")
                 (setq cells (mapcar #'cdr cells)))
               (when header
                 (add-face-text-property beg (point) 'bold)
                 (insert (mapconcat (lambda (w) (make-string w ?─)) widths
                                    (if compact "┼" "─┼─"))
                         "\n"))))))

(defun chirp-render--insert-stacked-table (rows width)
  "Show each record in ROWS with its column headings, wrapped to WIDTH."
  (let ((headers (mapcar (lambda (s) (propertize s 'face 'bold)) (car rows))))
    (cl-loop for tail on (or (cdr rows) (list (make-list (length headers) ""))) do
             (cl-loop for header in headers for value in (car tail)
                      for field = (if (string-empty-p value) header (concat header " " value))
                      do (insert (string-join (chirp-render--table-cell-lines field width) "\n") "\n"))
             when (cdr tail) do (insert "\n"))))

(defun chirp-render--insert-table (rows prefix)
  "Insert ROWS as a table that fits the window after PREFIX."
  (let* ((pixels (chirp-render--media-grid-max-width prefix))
         (space (or pixels (- chirp-render--layout-width (string-width (or prefix "")) 1)))
         (unit (if pixels
                   (let ((remapping face-remapping-alist)
                         (window (get-buffer-window (current-buffer) t)))
                     (with-temp-buffer
                       (setq-local face-remapping-alist remapping)
                       (insert (propertize "0" 'face 'fixed-pitch))
                       (max 1 (car (buffer-text-pixel-size nil window t)))))
                 1))
         (natural (cl-loop for col in (apply #'cl-mapcar #'list rows)
                           collect (max 1 (apply #'max (mapcar #'string-width col)))))
         (boundaries (1- (length natural)))
         (minimum (cl-loop for n in natural sum (min 2 n)))
         (regular-min (* unit (+ minimum (* 3 boundaries))))
         (compact (< space regular-min))
         (gap (if compact 1 3))
         (start (point)))
    (if (< space (* unit (+ minimum boundaries)))
        (let ((width (max 1 (/ space unit))))
          (chirp-render--record-fit space (* width unit) (1- (* (1+ width) unit)))
          (chirp-render--insert-stacked-table rows width))
      (let* ((maximum (min 24 (apply #'max natural))) (cap maximum))
        (cl-flet ((needed (limit)
                    (* unit (+ (* gap boundaries)
                               (cl-loop for n in natural sum (min limit n))))))
          (while (> (needed cap) space) (cl-decf cap))
          (chirp-render--record-fit space (needed cap)
                                    (when (< cap maximum) (1- (needed (1+ cap)))))
          (when compact (chirp-render--record-fit space 0 (1- regular-min))))
        (chirp-render--insert-table-grid
         rows (mapcar (apply-partially #'min cap) natural) compact
         (and pixels (cons (- chirp-render--layout-width space) unit)))))
    (add-face-text-property start (point) 'fixed-pitch t)))

(defun chirp-render--insert-article-line (line)
  "Insert a plain article LINE with its heading, quote, and link markup."
  (let ((start (point))
        (face (cond ((string-match "^#+ +\\(.*\\)" line)
                     (setq line (match-string 1 line)) 'chirp-article-title-face)
                    ((string-prefix-p "> " line)
                     (setq line (concat "│ " (substring line 2))) 'shadow))))
    (insert (chirp-render--article-links line))
    (when face (add-face-text-property start (point) face))
    (insert "\n")))

(defun chirp-render--insert-article-text (text prefix)
  "Render article TEXT with markup and size its tables after PREFIX."
  (let ((start (point)) (lines (split-string text "\n")))
    (while lines
      (if-let* ((table (chirp-render--read-table lines)))
          (progn (chirp-render--insert-table (car table) prefix)
                 (setq lines (cdr table)))
        (chirp-render--insert-article-line (pop lines))))
    (chirp-render--mark-text-links start (point))))

(defun chirp-render--insert-article-body (tweet prefix)
  "Insert the full article from TWEET, sizing images to fit after PREFIX."
  (let ((title (plist-get tweet :article-title))
        (text (or (plist-get tweet :text) "")))
    (when (and title
               (not (string-empty-p title))
               (not (string= title text)))
      (chirp-render--insert-face-text title 'chirp-article-title-face))
    (dolist (segment (chirp-article-segments (chirp-tweet-article-body tweet)))
      (pcase (plist-get segment :type)
        ('text
         (chirp-render--insert-article-text (plist-get segment :text) prefix)
         (insert "\n"))
        ((or 'paragraph 'quote 'heading 'code)
         (let ((start (point)))
           (when (eq (plist-get segment :type) 'quote) (insert "│ "))
           (insert (plist-get segment :text))
           (chirp-render--mark-text-links start (point))
           (when-let* ((face (cdr (assq (plist-get segment :type)
                                        '((heading . chirp-article-title-face)
                                          (quote . shadow) (code . fixed-pitch))))))
             (add-face-text-property start (point) face t))
           (insert "\n\n")))
        ('image
         (chirp-render-insert-media-strip (list (plist-get segment :media))
                                          prefix))))))

(defun chirp-render--insert-card-image (url prefix &optional cover-width)
  "Insert sliced card image URL within the space available after PREFIX.
COVER-WIDTH sizes an article cover to the window at its 5:2 aspect ratio."
  (let* ((metrics (chirp-render--thumbnail-row-metrics prefix))
         (row (car metrics))
         (size (and cover-width
                    (cons cover-width (* row (max 1 (round cover-width (* 2.5 row)))))))
         (media (list :type "photo" :url url)))
    (when-let* ((image (if size (chirp-media-thumbnail-image media size)
                         (chirp-media-thumbnail-image media))))
      (let* ((cell (chirp-render--thumbnail-cell image metrics))
             (natural (plist-get cell :width))
             (limit (min (max 1 chirp-media-strip-max-width) natural))
             (width (or cover-width
                        (when-let* ((room (chirp-render--media-grid-max-width prefix limit)))
                          (min limit room))))
             (left (and width (< width natural) (/ (- natural width) 2))))
        (chirp-render--pad-before-media)
        (cl-loop for tail on (plist-get cell :rows)
                 for slice = (car tail)
                 do (when left
                      (pcase-let ((`((slice ,_ ,y ,_ ,h) ,image)
                                   (get-text-property 0 'display slice)))
                        (put-text-property 0 1 'display `((slice ,left ,y ,width ,h) ,image) slice)))
                 do (insert slice
                            (if (cdr tail)
                                (propertize "\n" 'line-height t)
                              (propertize "\n" 'line-spacing chirp-render-media-line-spacing))))
        t))))

(defun chirp-render--truncate-link-card-text (text max-length)
  "Return TEXT truncated to MAX-LENGTH characters when needed."
  (let ((cleaned (chirp-clean-text text)))
    (if (<= (length cleaned) max-length)
        cleaned
      (concat (string-trim-right (substring cleaned 0 (max 0 (- max-length 3))))
              "..."))))

(defun chirp-render--insert-link-card (card prefix &optional quoted)
  "Insert external link CARD, sizing its image to fit after PREFIX.
When QUOTED is non-nil, blend into the enclosing quoted-tweet card surface."
  (let* ((url (plist-get card :url))
         (title (plist-get card :title))
         (description (plist-get card :description))
         (image-url (plist-get card :image-url))
         (bounds
          (chirp-render--insert-card-block
           prefix
           'chirp-link-card-border-face
           (if quoted 'chirp-quoted-tweet-block-face 'chirp-card-block-face)
           (lambda (card-prefix)
             (when (and image-url chirp-show-tweet-media)
               (chirp-render--insert-card-image image-url card-prefix))
             (when (and title (not (string-empty-p title)))
               (chirp-render--insert-face-text
                (chirp-render--truncate-link-card-text title 180)
                'chirp-link-card-title-face))
             (when (and description
                        (not (string-empty-p description))
                        (not (string= description title)))
               (chirp-render--insert-face-text
                (chirp-render--truncate-link-card-text description 220)
                'chirp-link-card-description-face))
             (when-let* ((domain (url-host (url-generic-parse-url url))))
               (chirp-render--insert-face-text (concat "↗ " domain) 'chirp-meta-face))))))
    (when bounds
      (chirp-render--mark-url-region (car bounds) (cdr bounds) url))))

(defun chirp-render--verified-badge ()
  "Return a blue verification badge sized to the surrounding text."
  (let ((badge (propertize "✪" 'face 'chirp-premium-badge-face)))
    (when (and (display-images-p) (image-type-available-p 'svg))
      (let* ((size (max 1 (round (* 0.8 (default-font-height)))))
             (fg (face-foreground 'chirp-premium-badge-face nil t))
             (image
              (chirp-media-cached-svg
               (list 'verified-badge size fg)
               (lambda ()
                 (let ((svg (svg-create size size :viewBox "0 0 24 24")))
                   (svg-node svg 'path
                             :d (concat "M12 3 Q15 0 17 4 Q21 3 21 8 Q25 10 22 13 "
                                        "Q24 17 19.5 18.5 Q19.5 23 15 21.5 Q12 25 9 21.5 "
                                        "Q4.5 23 4.5 18.5 Q0 17 2 13 Q-1 10 3 8 "
                                        "Q3 3 7 4 Q9 0 12 3Z")
                             :fill fg)
                   (svg-node svg 'path :d "M7.5 12l3 3 6-6" :fill "none" :stroke "white"
                             :stroke-width 2.2 :stroke-linecap "round" :stroke-linejoin "round")
                   (svg-image svg :scale 1.0 :ascent 'center))))))
        (when image
          (put-text-property 0 1 'display image badge))))
    badge))

(defun chirp-render-account-label (label face blue-verified-p)
  "Style LABEL with FACE and show a Premium checkmark when BLUE-VERIFIED-P.
`chirp-show-premium-badges' controls whether the checkmark is visible."
  (let ((name (propertize label 'face face)))
    (if (and chirp-show-premium-badges blue-verified-p)
        (concat name " " (chirp-render--verified-badge))
      name)))

(defconst chirp-render--quote-avatar-size 16
  "Pixel diameter of mini avatars shown on quoted-tweet headers.")

(defun chirp-render--insert-quoted-header (quoted)
  "Insert the author header line for QUOTED post.
Return non-nil when a graphical mini avatar was displayed."
  (let* ((header-start (point))
         (handle (plist-get quoted :author-handle))
         (name (plist-get quoted :author-name))
         (verified (plist-get quoted :author-blue-verified-p))
         (created-at (plist-get quoted :created-at))
         (avatar-url (plist-get quoted :author-avatar-url))
         (mini-avatar (and chirp-show-avatars (display-images-p) avatar-url
                           (chirp-media-avatar-image avatar-url chirp-render--quote-avatar-size))))
    (when mini-avatar
      (insert-image mini-avatar " ")
      (insert " "))
    (cond
     ((and name handle)
      (insert (chirp-render-account-label
               name '(chirp-quoted-tweet-face chirp-quoted-tweet-block-face) verified)
              " "
              (propertize (concat "@" handle) 'face 'chirp-handle-face)))
     (handle
      (insert (chirp-render-account-label
               (concat "@" handle) '(chirp-quoted-tweet-face chirp-quoted-tweet-block-face) verified)))
     (name
      (insert (chirp-render-account-label
               name '(chirp-quoted-tweet-face chirp-quoted-tweet-block-face) verified)))
     (t
      (insert (propertize "Quoted tweet"
                          'face '(chirp-quoted-tweet-face chirp-quoted-tweet-block-face)))))
    (when created-at
      (insert (propertize " · " 'face 'chirp-meta-face)
              (chirp-render-timestamp created-at)))
    (add-text-properties header-start (point)
                         '(pointer hand mouse-face highlight help-echo "Open quoted post"))
    (insert (if mini-avatar
                (propertize "\n" 'line-spacing chirp-render-media-line-spacing)
              "\n"))
    mini-avatar))

(defun chirp-render--insert-quoted-tweet (tweet prefix)
  "Insert the quoted post inside TWEET, nesting it below PREFIX."
  (when-let* ((quoted (plist-get tweet :quoted-tweet))
              ((not (chirp-post-deleted-p quoted))))
    (when-let* ((bounds
                 (chirp-render--insert-card-block
                  prefix
                  'chirp-quote-border-face
                  'chirp-quoted-tweet-block-face
                  (lambda (quoted-prefix)
                    (chirp-render--insert-quoted-header quoted)
                    (chirp-render--insert-tweet-body quoted t)
                    (chirp-render--insert-article-card quoted quoted-prefix t)
                    (chirp-render-insert-media-strip (plist-get quoted :media) quoted-prefix)
                    (when-let* ((card (chirp-media-tweet-link-card quoted)))
                      (chirp-render--insert-link-card card quoted-prefix t))))))
      (put-text-property (car bounds) (cdr bounds) 'chirp-subentry-item quoted))))

(defun chirp-render--insert-list-reply-context (tweet reply-parent)
  "Link TWEET to REPLY-PARENT shown earlier in the view."
  (let ((parent-id (plist-get reply-parent :id))
        (handle (or (plist-get tweet :reply-to-handle)
                    (plist-get reply-parent :author-handle))))
    (when parent-id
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

(defun chirp-render--author-prefix (avatar-size &optional prefix)
  "Return a body prefix for AVATAR-SIZE after optional PREFIX.
A nil AVATAR-SIZE leaves PREFIX unchanged."
  (if avatar-size
      (concat prefix (propertize " " 'display `(space :width (,avatar-size))) " ")
    prefix))

(defun chirp-render-insert-like-icon (prefix)
  "Insert a like icon and return the following content inset after PREFIX.
Use an avatar-sized heart on graphical displays and a text heart in terminals."
  (if (and (display-images-p) (image-type-available-p 'svg))
      (let* ((size (max 1 chirp-avatar-size))
             (fg (face-foreground 'chirp-liked-metric-face nil t))
             (image
              (chirp-media-cached-svg
               (list 'like-icon size fg)
               (lambda ()
                 (let ((svg (svg-create size size :viewBox "0 0 24 24")))
                   (svg-node svg 'path
                             :d "M12 21 C10 19 2 14 2 8 C2 2 9 1 12 6 C15 1 22 2 22 8 C22 14 14 19 12 21 Z"
                             :fill fg)
                   (svg-image svg :scale 1.0 :ascent 'center))))))
        (insert-image image (propertize "♥" 'face 'chirp-liked-metric-face))
        (insert " ")
        (chirp-render--author-prefix size prefix))
    (insert (propertize "♥ " 'face 'chirp-liked-metric-face))
    (concat prefix (make-string (string-width "♥ ") ?\s))))

(defun chirp-render-insert-author (name handle avatar-url &optional blue-verified-p)
  "Insert an author header with NAME, HANDLE, AVATAR-URL and BLUE-VERIFIED-P."
  (let ((start (point)))
    (when-let* ((size (chirp-render--author-avatar-size)))
      (chirp-render--pad-before-media)
      (chirp-render--insert-avatar avatar-url size)
      (insert " "))
    (insert (chirp-render-account-label (or name handle "Unknown") 'chirp-author-face
                                        blue-verified-p))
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

(defvar-local chirp-render--metrics-cache nil
  "Buffer-local cache of measured row metrics and prefix pixel widths.")

(defvar-local chirp-render--refit-timer nil
  "Debounce timer for interactive window resize refits.")

(defun chirp-render--metrics-table ()
  "Return the current buffer's display-metrics cache hash table."
  (or chirp-render--metrics-cache
      (setq-local chirp-render--metrics-cache (make-hash-table :test #'equal))))

(defun chirp-render--thumbnail-row-metrics (&optional prefix)
  "Return metrics for one thumbnail row using PREFIX.

The result is (HEIGHT . ASCENT).  HEIGHT is in pixels and ASCENT is an image
ascent percentage, or nil when final-layout measurement is unavailable."
  (let* ((window (get-buffer-window (current-buffer) t))
         (measure-window (or window (selected-window)))
         ;; Measuring a displayed buffer's font can move its insertion point.
         (height (if window (save-excursion (window-font-height window))
                   (default-font-height)))
         (minimum-height (max 1 (ceiling height)))
         (text (or prefix ""))
         (key (list 'row-metrics text minimum-height
                    (and measure-window (display-graphic-p (window-frame measure-window)))
                    face-remapping-alist))
         (table (chirp-render--metrics-table)))
    (or (gethash key table)
        (let ((result
               (or (chirp-render--rendered-thumbnail-row-metrics
                    text minimum-height measure-window)
                   (cons minimum-height nil))))
          (chirp-cache-put key result table 64)))))

(defun chirp-render--thumbnail-cell (image row-metrics)
  "Return a cell of sliced rows for IMAGE using ROW-METRICS.

The cell records its rendered pixel width and matching padding.  Its slices
use one-to-one integer pixel coordinates on a copy of IMAGE."
  (pcase-let* ((spec (and (consp image) (cdr image)))
               (spec-w (plist-get spec :width))
               (spec-h (plist-get spec :height))
               (`(,display-width . ,display-height)
                (cond
                 ((and (integerp spec-w) (> spec-w 0)
                       (integerp spec-h) (> spec-h 0))
                  (cons spec-w spec-h))
                 ((fboundp 'image-size)
                  (image-size image t))
                 (t
                  (cons 1 1))))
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

(defun chirp-render--narrowest-window-spec (windows)
  "Return `(UNIT . WIDTH)' for WINDOWS (`px' when graphical, `cols' for TTY)."
  (cl-loop for window in windows
           for width = (window-body-width window t)
           if (display-graphic-p (window-frame window)) minimize width into pixels
           else minimize width into columns
           finally return (cond (pixels (cons 'px pixels))
                                (columns (cons 'cols columns)))))

(defun chirp-render--narrowest-window-width (windows)
  "Return the narrowest graphical body width in WINDOWS, or the TTY width."
  (cdr (chirp-render--narrowest-window-spec windows)))

(defvar chirp-render--fit-range nil
  "Inclusive window widths that preserve the layout of the entry being drawn.")

(defun chirp-render--record-fit (available low &optional high)
  "Record that the layout at AVAILABLE pixels fits from LOW through HIGH.
An omitted HIGH permits any larger window.  Include the entry's left inset."
  (when (and available chirp-render--layout-width chirp-render--fit-range)
    (let ((inset (- chirp-render--layout-width available)))
      (setcar chirp-render--fit-range (max (car chirp-render--fit-range) (+ inset low)))
      (when high
        (setcdr chirp-render--fit-range (min (cdr chirp-render--fit-range) (+ inset high)))))))

(defun chirp-render-fit-entry (draw &rest args)
  "Insert an entry with DRAW and ARGS, recording what can change its layout."
  (if chirp-render--fit-range
      (apply draw args)
    (let ((start (point)) (chirp-render--fit-range (cons 0 most-positive-fixnum))
          (chirp-media-missing-files nil))
      (apply draw args)
      (when (< start (point))
        (let ((entry (get-text-property start 'chirp-entry-item))
              (keys chirp-media-missing-files))
          (when (eq (plist-get entry :kind) 'tweet)
            (dolist (post (list entry (plist-get entry :quoted-tweet)))
              (when-let* ((id (plist-get post :id))) (push id keys))))
          (pcase-let ((`(,low . ,high) chirp-render--fit-range))
            (when (or keys (> low 0) (< high most-positive-fixnum))
              (put-text-property start (point) 'chirp-render--fit
                                 (list low high draw args keys)))))))))

(defun chirp-render--refit-entries (predicate)
  "Redraw entries whose recorded layout satisfies PREDICATE."
  (let (match changed)
    (save-excursion
      (goto-char (point-min))
      (while (setq match (text-property-search-forward 'chirp-render--fit))
        (when (funcall predicate (prop-match-value match))
          (push match changed))))
    (when changed
      (let* ((states (mapcar #'chirp-capture-window-state
                             (get-buffer-window-list (current-buffer) nil t)))
             (anchor (unless states (chirp-capture-point-anchor)))
             (inhibit-read-only t))
        (save-excursion
          (atomic-change-group
            ;; Work backwards so each remaining range keeps its positions.
            (dolist (region changed)
              (pcase-let ((`(,_ ,_ ,draw ,args . ,_) (prop-match-value region)))
                (goto-char (prop-match-beginning region))
                (delete-region (point) (prop-match-end region))
                (apply #'chirp-render-fit-entry draw args)))))
        (if anchor (chirp-restore-point-anchor anchor)
          (mapc #'chirp-restore-window-state states)
          (chirp--update-current-entry-overlay))))))

(defun chirp-render-refresh-entries (changes)
  "Redraw entries affected by CHANGES, a list of post IDs and media paths."
  (let ((lookup (when (> (length changes) 4)
                  (let ((table (make-hash-table :test #'equal :size (length changes))))
                    (dolist (item changes) (puthash item t table))
                    table))))
    (chirp-render--refit-entries
     (if lookup
         (lambda (fit) (seq-some (lambda (key) (gethash key lookup)) (nth 4 fit)))
       (lambda (fit) (seq-some (lambda (key) (member key changes)) (nth 4 fit)))))))

(defun chirp-render--refit-window ()
  "Refit entries when window width, frame unit, or buffer text scale changes."
  (setq chirp-render--refit-timer nil)
  (let* ((windows (get-buffer-window-list (current-buffer) nil 'visible))
         (spec (chirp-render--narrowest-window-spec windows))
         (unit (car spec))
         (width (cdr spec))
         (scale (chirp-buffer-text-scale))
         (unit-changed (not (eq unit chirp-render--layout-unit)))
         (reslice (or unit-changed (not (equal scale chirp-render--layout-scale)))))
    (when reslice
      (setq-local chirp-render--metrics-cache nil))
    (when (and width (or reslice (not (equal width chirp-render--layout-width))))
      (setq chirp-render--layout-width width
            chirp-render--layout-unit unit
            chirp-render--layout-scale scale)
      (chirp-render--refit-entries
       (pcase-lambda (`(,low ,high . ,_))
         (if reslice (or (> low 0) (< high most-positive-fixnum))
           (not (<= low width high))))))))

(defun chirp-render--schedule-refit ()
  "Schedule `chirp-render--refit-window', debouncing interactive resizes."
  (if noninteractive
      (chirp-render--refit-window)
    (let ((buffer (current-buffer)))
      (when (timerp chirp-render--refit-timer)
        (cancel-timer chirp-render--refit-timer))
      (setq chirp-render--refit-timer
            (run-at-time 0.05 nil
                         (lambda ()
                           (when (buffer-live-p buffer)
                             (with-current-buffer buffer
                               (chirp-render--refit-window)))))))))

(defun chirp-render--prefix-pixel-width (prefix window)
  "Return the cached pixel width of PREFIX plus a space in WINDOW."
  (let* ((remapping face-remapping-alist)
         (font (frame-parameter (window-frame window) 'font))
         (key (list 'prefix-width (or prefix "") font remapping))
         (table (chirp-render--metrics-table)))
    (or (gethash key table)
        (let ((px (with-temp-buffer
                    (setq-local face-remapping-alist remapping truncate-lines t)
                    ;; Leave a trailing space so the last slice cannot wrap.
                    (insert (or prefix "") " ")
                    (car (buffer-text-pixel-size nil window t)))))
          (chirp-cache-put key px table 64)))))

(defun chirp-render--media-grid-max-width (prefix &optional natural-width terminal)
  "Measure space after PREFIX for graphical content.
For continuously sized content, NATURAL-WIDTH is the width where it stops
growing.  TERMINAL supplies the corresponding limit in character columns."
  (let* ((windows (or (get-buffer-window-list (current-buffer) nil 'visible)
                      (list (selected-window))))
         (available
          (cl-loop for window in windows
                   when (display-graphic-p (window-frame window))
                   minimize (max 1 (- (window-body-width window t)
                                      (chirp-render--prefix-pixel-width prefix window))))))
    (unless chirp-render--layout-width
      (let ((spec (chirp-render--narrowest-window-spec windows)))
        (setq chirp-render--layout-unit (car spec)
              chirp-render--layout-width (cdr spec)
              chirp-render--layout-scale (chirp-buffer-text-scale)))
      (add-hook 'text-scale-mode-hook #'chirp-render--refit-window nil t)
      (add-hook 'window-configuration-change-hook #'chirp-render--schedule-refit nil t))
    (let ((space (or available chirp-render--layout-width))
          (limit (if available natural-width (and terminal (+ terminal (string-width (or prefix "")))))))
      (when limit
        (chirp-render--record-fit space (min limit space) (and (< space limit) space))))
    available))

(defconst chirp-render--media-grid-gap 6
  "Horizontal pixel gap between adjacent media thumbnails in one row.")

(defun chirp-render-insert-avatar-strip (actors &optional prefix inline)
  "Insert ACTORS' avatars in order, indented with PREFIX.
Show user handles when images are unavailable or avatars are hidden.
With INLINE, omit the final newline.  Return non-nil if anything was inserted."
  (when actors
    (let* ((start (point))
           (images (and chirp-show-avatars (display-images-p)))
           (size (max 1 chirp-avatar-size))
           (gap chirp-render--media-grid-gap)
           (width (when images
                    (chirp-render--media-grid-max-width
                     prefix (- (* (length actors) (+ size gap)) gap))))
           (capacity (if images (if width (/ (+ width gap) (+ size gap)) 0) (length actors)))
           (space (if images (propertize " " 'display `(space :width (,gap))) " ")))
      (when (and images (not inline) (> capacity 0))
        (chirp-render--pad-before-media))
      (cl-loop for actor in actors repeat capacity
               for handle = (plist-get actor :handle)
               unless (= (point) start) do (insert space)
               do (let ((from (point)))
                    (if images
                        (chirp-render--insert-avatar (plist-get actor :avatar-url) size)
                      (insert (chirp-render-account-label
                               (if handle (concat "@" handle) (or (plist-get actor :name) "Unknown"))
                               'chirp-handle-face (plist-get actor :blue-verified-p))))
                    (chirp-render--mark-author-region from (point) handle)))
      (when (> (point) start)
        (unless inline
          (insert (if images
                      (propertize "\n" 'line-spacing chirp-render-media-line-spacing)
                    "\n")))
        (chirp-render-indent start (point) prefix)
        t))))

(defconst chirp-render--media-overflow-card-width 48
  "Pixel width of the `+N' overflow badge card at the end of a single-row strip.")

(defun chirp-render--fit-media-single-row (media-list prefix metrics)
  "Return visible cells and any overflow badge width for MEDIA-LIST.
Measure after PREFIX and slice thumbnails using METRICS."
  (let* ((gap chirp-render--media-grid-gap)
         (cap (max 1 chirp-media-strip-max-width))
         (room (chirp-render--media-grid-max-width prefix))
         (width (if room (min cap room) cap))
         (total (- gap))
         ;; Once a prefix exceeds the cap, later images can never appear.
         (cells (cl-loop for media in media-list for index from 0
                         while (or (null room) (<= total cap))
                         for cell = (chirp-render--media-grid-cell media index metrics)
                         collect cell do (cl-incf total (+ gap (plist-get cell :width))))))
    (if (or (null room) (<= total width))
        (progn (chirp-render--record-fit room total) (cons cells nil))
      (let ((badge (min width chirp-render--media-overflow-card-width))
            (used 0) visible)
        ;; USED includes the gap before the next thumbnail or badge.
        (while (<= (+ used (plist-get (car cells) :width) gap badge) width)
          (cl-incf used (+ (plist-get (car cells) :width) gap))
          (push (pop cells) visible))
        ;; All remaining thumbnails can sometimes fit sooner than the next
        ;; thumbnail plus a badge, for example when the last image is narrow.
        (let ((next (min total
                         (if (< badge chirp-render--media-overflow-card-width) (1+ width)
                           (+ used (plist-get (car cells) :width) gap badge)))))
          (chirp-render--record-fit room (+ used badge) (and (<= next cap) (1- next))))
        (cons (nreverse visible) badge)))))

(defun chirp-render--media-overflow-cell (hidden index size metrics)
  "Build a badge for HIDDEN media at INDEX, with pixel SIZE and row METRICS."
  (let* ((count (length hidden))
         (badge (chirp-media-overflow-badge-image count (car size) (cdr size)))
         (label (format "+%d" count)))
    (append (list :media (car hidden) :index index)
            (if badge (chirp-render--thumbnail-cell badge metrics)
              (list :width (car size) :rows (list (propertize label 'face 'chirp-media-placeholder-face))
                    :padding (make-string (length label) ?\s))))))

(defun chirp-render--insert-media-grid (media-list prefix)
  "Insert one horizontal row of sliced thumbnails for MEDIA-LIST after PREFIX.
When items exceed the available width, show a clickable overflow badge if
it fits.  Opening any item lets the user cycle through MEDIA-LIST."
  (pcase-let* ((metrics (chirp-render--thumbnail-row-metrics prefix))
               (`(,visible . ,badge-width) (chirp-render--fit-media-single-row media-list prefix metrics))
               (row-count (apply #'max 1 (mapcar (lambda (cell) (length (plist-get cell :rows))) visible)))
               (band (if badge-width
                         (let ((index (length visible))
                               (size (cons badge-width (* row-count (car metrics)))))
                           (append visible (list (chirp-render--media-overflow-cell
                                                  (nthcdr index media-list) index size metrics))))
                       visible))
               (gap-spacer (propertize
                            " "
                            'display `(space :width (,chirp-render--media-grid-gap))
                            'line-height t)))
    (dotimes (row row-count)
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
      (when (< (1+ row) row-count)
        (insert (propertize "\n" 'line-height t))))))

(defun chirp-render-insert-media-strip (media-list &optional prefix prefix-face)
  "Insert thumbnails or text placeholders for MEDIA-LIST.
Indent each row with PREFIX, optionally styled with PREFIX-FACE."
  (when media-list
    (chirp-render-fit-entry
     (lambda ()
       (let ((start (point))
             (prefix (if (and prefix prefix-face) (propertize prefix 'face prefix-face) prefix)))
         (if (and chirp-show-tweet-media (display-images-p))
             (progn
               (chirp-render--pad-before-media)
               (chirp-render--insert-media-grid media-list prefix))
           (cl-loop for media in media-list for index from 0
                    do (unless (zerop index) (insert "\n"))
                    do (let ((from (point)))
                         (insert (propertize (chirp-render--media-placeholder-text media)
                                             'face 'chirp-media-placeholder-face))
                         (chirp-render--mark-media-region from (point) media media-list index))))
         (insert "\n\n")
         (chirp-render-indent start (point) prefix))))))

(defun chirp-render--insert-mention-handle (handle)
  "Insert clickable @HANDLE with profile navigation properties."
  (let ((tag (format "@%s" (string-remove-prefix "@" handle))))
    (insert (propertize tag
                        'face 'chirp-handle-face
                        'chirp-mention tag
                        'mouse-face 'highlight
                        'pointer 'hand
                        'help-echo "RET: open profile  x +: list member"))))

(defun chirp-render--insert-entry-separator (&optional outer-prefix)
  "Insert a subtle horizontal hairline or blank line below a rendered entry.
Optional OUTER-PREFIX aligns the separator with the entry's outer indent."
  (if (and chirp-show-entry-separators (display-graphic-p))
      (let ((start (point)))
        (insert (propertize " "
                            'display '(space :align-to (- right 1))
                            'face 'chirp-entry-separator-face)
                "\n")
        (when outer-prefix
          (put-text-property start (point) 'line-prefix outer-prefix)))
    (insert "\n")))

(defun chirp-render--insert-thread-connector (avatar-size outer-prefix)
  "Insert a vertical thread connector line linking an ancestor to the next post.
Align under AVATAR-SIZE when present, after OUTER-PREFIX."
  (let ((start (point))
        (pad (if avatar-size
                 (propertize " " 'display `(space :width (,(max 0 (/ (- avatar-size 2) 2)))))
               ""))
        (bar (chirp-render--pixel-bar 'chirp-reply-rail-face 2 "│")))
    (insert pad bar "\n")
    (when outer-prefix
      (put-text-property start (point) 'line-prefix outer-prefix))))

(cl-defun chirp-render--insert-tweet
    (tweet &key prefix show-reply-context article-mode reply-parent filtered-rule thread-role)
  "Insert TWEET at point, optionally prefixed for thread rendering.

Use PREFIX for indentation.  When SHOW-REPLY-CONTEXT is
non-nil, show the reply target.  A string supplies context when no target
handle is available.  ARTICLE-MODE controls full article rendering, and
REPLY-PARENT supplies the visible parent.  FILTERED-RULE labels a revealed
reply with its matched rule.  THREAD-ROLE is `ancestor', `focus', or nil."
  (let* ((start (point))
         (outer-prefix prefix)
         (avatar-size (chirp-render--author-avatar-size))
         (prefix (chirp-render--author-prefix avatar-size outer-prefix))
         (author (plist-get tweet :author-name))
         (handle (plist-get tweet :author-handle))
         (retweeted-by (plist-get tweet :retweeted-by))
         (created-at (plist-get tweet :created-at))
         (article-mode
          (if (or (eq article-mode 'full)
                  (chirp--tweet-expanded-p tweet))
              'full
            article-mode))
         header-start
         meta-start)
    (when filtered-rule
      (chirp-render--insert-face-text (format "[filtered: %s]" filtered-rule)
                                      'chirp-thread-reply-context-face))
    (when reply-parent
      (chirp-render--insert-list-reply-context tweet reply-parent))
    (when retweeted-by
      (insert (chirp-render--retweet-icon 'chirp-social-context-face "⇄")
              (propertize " retweeted by " 'face 'chirp-social-context-face))
      (chirp-render--insert-mention-handle retweeted-by)
      (insert "\n"))
    (setq header-start (point))
    (chirp-render-insert-author author handle (plist-get tweet :author-avatar-url)
                                (plist-get tweet :author-blue-verified-p))
    (when created-at
      (insert "  ")
      (insert (chirp-render-timestamp created-at)))
    (when-let* ((view-count (plist-get tweet :view-count)))
      (insert (propertize (if created-at " · " "  ") 'face 'chirp-meta-face))
      (insert (chirp-render--metric-string 'view view-count)))
    (insert (if avatar-size
                (propertize "\n" 'line-spacing chirp-render-media-line-spacing)
              "\n"))
    (when (and show-reply-context (not reply-parent))
      (if-let* ((target (plist-get tweet :reply-to-handle)))
          (progn
            (insert (propertize "replying to " 'face 'chirp-thread-reply-context-face))
            (chirp-render--insert-mention-handle target)
            (insert "\n"))
        (when (stringp show-reply-context)
          (chirp-render--insert-face-text show-reply-context 'chirp-thread-reply-context-face))))
    (chirp-render--insert-tweet-body tweet)
    (if (and (eq article-mode 'full) (chirp-tweet-article-body tweet))
        (chirp-render--insert-article-body tweet prefix)
      (chirp-render--insert-article-card tweet prefix))
    (when-let* ((card (chirp-media-tweet-link-card tweet)))
      (chirp-render--insert-link-card card prefix))
    (chirp-render-insert-media-strip (plist-get tweet :media) prefix)
    (chirp-render--insert-quoted-tweet tweet prefix)
    (setq meta-start (point))
    (chirp-render--insert-actions tweet)
    (insert "\n")
    (chirp-render-indent start (point) prefix)
    ;; The avatar is content on the header line and a gutter on its wraps.
    (put-text-property header-start (1+ header-start) 'line-prefix outer-prefix)
    (cond
     ((eq thread-role 'ancestor)
      (chirp-render--insert-thread-connector avatar-size outer-prefix))
     ((eq thread-role 'focus)
      (insert "\n"))
     (t
      (chirp-render--insert-entry-separator outer-prefix)))
    (chirp-render-mark-entry start (point) tweet)
    (put-text-property meta-start (point) 'rear-nonsticky t)))

(defun chirp-render-prepare-tweets (tweets buffer)
  "Load media and quoted post details for TWEETS displayed in BUFFER."
  (chirp-media-prefetch-tweets tweets buffer)
  (chirp-enrich-quoted-tweets tweets buffer))

(defun chirp-render-insert-tweet (tweet &optional notification-context prefix)
  "Insert TWEET at point.
Show the reply target or NOTIFICATION-CONTEXT below the author when supplied.
Indent the card with PREFIX."
  (chirp-render-fit-entry #'chirp-render--insert-tweet tweet :prefix prefix
                          :show-reply-context notification-context))

(defvar-local chirp-render--reply-parents nil
  "Post IDs and conversation/author pairs in the current reply chain.")

(defvar-local chirp-render--last-tweet nil
  "Last tweet rendered in the current list.")

(defun chirp-render--reset-render-state ()
  "Reset per-render layout and reply-chain locals before a full redraw."
  (when (timerp chirp-render--refit-timer)
    (cancel-timer chirp-render--refit-timer))
  (setq-local chirp-render--reply-parents nil
              chirp-render--last-tweet nil
              chirp-render--layout-width nil
              chirp-render--layout-unit nil
              chirp-render--layout-scale 0
              chirp-render--metrics-cache nil
              chirp-render--refit-timer nil))

(add-hook 'chirp--before-render-hook #'chirp-render--reset-render-state)

(defun chirp-render-insert-tweet-list
    (tweets &optional previous focus-id filtered thread-roles)
  "Insert TWEETS, continuing the adjacent reply chain ending at PREVIOUS.
In a thread, FOCUS-ID identifies the post whose article opens in full.
FILTERED associates revealed tweets with their matched rule labels.
THREAD-ROLES is an alist mapping tweet objects to `ancestor' or `focus'."
  (unless (and previous (eq previous chirp-render--last-tweet))
    (setq chirp-render--last-tweet previous
          chirp-render--reply-parents (make-hash-table :test #'equal))
    (when previous (chirp-render--index-parent previous chirp-render--reply-parents)))
  (dolist (tweet tweets)
    (let* ((role (cdr (assq tweet thread-roles)))
           (key (or (plist-get tweet :reply-to-id)
                    (when-let* ((conversation (plist-get tweet :conversation-id))
                                (handle (plist-get tweet :reply-to-handle)))
                      (cons conversation (downcase handle)))))
           (parent (and key (gethash key chirp-render--reply-parents))))
      (unless parent
        (clrhash chirp-render--reply-parents))
      (chirp-render-fit-entry
       #'chirp-render--insert-tweet tweet
       :prefix (and parent (not role) chirp-render-list-reply-prefix)
       :reply-parent parent
       :show-reply-context t
       :article-mode (and focus-id (equal focus-id (plist-get tweet :id)) 'full)
       :filtered-rule (cdr (assq tweet filtered))
       :thread-role role)
      (chirp-render--index-parent tweet chirp-render--reply-parents)
      (setq chirp-render--last-tweet tweet))))

(defun chirp-render-append-tweet-list (buffer tail)
  "Append the new posts in TAIL to BUFFER, preserving point and reply context.
The first post in TAIL is the last previously displayed post."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (chirp-render-insert-tweet-list (cdr tail) (car tail))))))

(defun chirp-render--insert-section-heading (title face &optional prop value)
  "Insert a centered section divider for TITLE in FACE.
Optional PROP and VALUE are attached to the leading alignment character."
  (let* ((rule (propertize "───" 'face 'chirp-reply-rail-face))
         (label (concat rule "  " (propertize title 'face face) "  " rule))
         (lead (propertize " "
                           'display `(space :align-to (- center (,(/ (string-width label) 2.0) . width))))))
    (when prop
      (put-text-property 0 1 prop value lead))
    (insert lead label (propertize "\n" 'line-spacing chirp-render-card-line-spacing))))

(defun chirp-render-insert-replies-heading ()
  "Insert the centered heading separating a thread's focus post from replies."
  (chirp-render--insert-section-heading
   "Replies" 'chirp-thread-section-face 'chirp-replies-section-heading t))

(defun chirp-render-insert-related-heading ()
  "Insert the centered heading for a thread's related tweets."
  (chirp-render--insert-section-heading
   "Related tweets" 'chirp-thread-related-context 'chirp-related-heading t))

(defun chirp-render-insert-filter-toggle (count expanded)
  "Insert the control for COUNT filtered replies, currently shown if EXPANDED."
  (insert (propertize (format "%s %d filtered %s"
                              (if expanded "Hide" "Show") count
                              (if (= count 1) "reply" "replies"))
                      'face 'shadow 'chirp-replies-heading t
                      'chirp-replies-count count
                      'pointer 'hand 'mouse-face 'highlight
                      'help-echo "RET or click to toggle filtered replies")
          "\n\n"))

(defun chirp-render-insert-user-summary (user)
  "Insert USER summary and update its avatar when it arrives."
  (chirp-render-fit-entry #'chirp-render--insert-user-summary user))

(defun chirp-render--insert-user-summary (user)
  "Draw the summary for USER."
  (let* ((start (point))
         (avatar-size (chirp-render--author-avatar-size))
         (prefix (chirp-render--author-prefix avatar-size)))
    (chirp-render-insert-author (plist-get user :name) (plist-get user :handle)
                                (plist-get user :avatar-url) (plist-get user :blue-verified-p))
    (insert (if avatar-size
                (propertize "\n" 'line-spacing chirp-render-media-line-spacing)
              "\n"))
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
    (chirp-render-indent start (point) prefix)
    (put-text-property start (1+ start) 'line-prefix nil)
    (chirp-render-mark-entry start (point) user)))

(provide 'chirp-render)

;;; chirp-render.el ends here
