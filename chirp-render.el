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

(declare-function chirp-profile-preview-at-point "chirp-profile" ())
(declare-function chirp-profile--hover "chirp-profile" (window object position))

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
  '((t :inherit chirp-link-face :underline nil))
  "Face used for handles."
  :group 'chirp)

(defface chirp-meta-face
  '((t :inherit shadow))
  "Face used for metadata."
  :group 'chirp)

(defface chirp-translation-face
  '((t :inherit font-lock-doc-face))
  "Face used for translated text."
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
  "When non-nil, draw a horizontal separator line between top-level entries."
  :type 'boolean
  :group 'chirp)

(defface chirp-quoted-tweet-block-face
  '((t :inherit fringe
       :foreground reset
       :extend t))
  "Face layered beneath quoted-tweet cards."
  :group 'chirp)

(defface chirp-card-block
  '((t :inherit chirp-quoted-tweet-block-face))
  "Face layered beneath external link cards and X Article cards."
  :group 'chirp)

(defface chirp-quote-border
  '((t :inherit shadow))
  "Face used for the left accent rail on quoted-tweet cards."
  :group 'chirp)

(defface chirp-link-card-border
  '((t :inherit link :underline nil))
  "Face used for the left accent rail on external link cards."
  :group 'chirp)

(defface chirp-article-card-border
  '((t :inherit warning))
  "Face used for the left accent rail on X Article cards."
  :group 'chirp)

(defface chirp-reply-rail
  '((t :inherit shadow))
  "Face used for section divider rules."
  :group 'chirp)

(defface chirp-entry-separator
  '((t :inherit shadow :strike-through t))
  "Face used for the horizontal line between entries."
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

(defconst chirp-render-media-line-spacing 0.25
  "Vertical spacing around graphical media rows, relative to default line height.")

(defconst chirp-render-card-line-spacing 0.35
  "Vertical spacing above and below embedded cards, relative to line height.")

(defun chirp-render--graphic-p ()
  "Return non-nil when the current buffer displays on a graphical frame."
  (if-let* ((window (get-buffer-window (current-buffer) 'visible)))
      (display-graphic-p (window-frame window))
    (display-graphic-p)))

(defun chirp-render--pixel-bar (border-face width &optional fallback)
  "Return a solid vertical bar in BORDER-FACE of WIDTH pixels for graphical frames.
On text terminals, return FALLBACK (default \"▎\") styled with BORDER-FACE."
  (let ((text (or fallback "▎")))
    (if (chirp-render--graphic-p)
        (propertize text
                    'display `(space :width (,width))
                    'face `(:inverse-video t
                            :underline nil
                            :overline nil
                            :strike-through nil
                            :box nil
                            :inherit ,border-face))
      (propertize text 'face border-face))))

(defun chirp-render-card-rail (border-face &optional block-face)
  "Return a continuous left accent rail with BORDER-FACE and optional BLOCK-FACE."
  (let* ((graphic (chirp-render--graphic-p))
         (bar (chirp-render--pixel-bar border-face 3 "▎"))
         (gap (if graphic
                  (propertize " " 'display '(space :width (8)) 'face block-face)
                (if block-face (propertize " " 'face block-face) " "))))
    (when (and block-face (not graphic))
      (add-face-text-property 0 1 block-face 'append bar))
    (concat bar gap)))

(defun chirp-render--pad-before-media (&optional spacing)
  "Add vertical SPACING on the preceding text line before graphical media or cards."
  (let ((prev (1- (point))))
    (when (and (> prev (point-min))
               (eq (char-after prev) ?\n)
               (not (eq (char-after (1- prev)) ?\n))
               (not (get-text-property prev 'chirp-entry-item))
               (not (get-text-property prev 'line-spacing))
               (not (eq (get-text-property prev 'line-height) t)))
      (put-text-property prev (point) 'line-spacing
                         (or spacing chirp-render-media-line-spacing)))))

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
      ;; Convert internal `line-spacing' to `line-height' so the rail stays solid.
      (let ((pos start) (limit (1- (point))))
        (while (< pos limit)
          (let ((next (next-single-property-change pos 'line-spacing nil limit))
                (spacing (get-text-property pos 'line-spacing)))
            (when (and (numberp spacing) (> spacing 0) (not (get-text-property pos 'line-height)))
              (remove-text-properties pos next '(line-spacing nil))
              (put-text-property pos next 'line-height
                                 `((nil . 1.0)
                                   (nil . ,(+ 1.0 (if (floatp spacing) spacing (/ (float spacing) 16.0)))))))
            (setq pos next))))
      ;; Emacs `show_mouse_face' highlights `line-prefix'/`wrap-prefix' from col 0
      ;; on subsequent or wrapped lines, erasing stretch-glyph left rails.
      (remove-text-properties start (point) '(mouse-face nil))
      (chirp-render-indent start (point) card-prefix)
      (add-face-text-property start (point) block-face 'append)
      (let ((prev (1- (point))))
        (when (and (>= prev start)
                   (eq (char-after prev) ?\n)
                   (not (eq (get-text-property prev 'line-height) t)))
          (put-text-property prev (point) 'line-spacing
                             chirp-render-card-line-spacing)))
      (cons start (point)))))

(defface chirp-social-context-face
  '((t :inherit shadow))
  "Face used for home/following social context lines."
  :group 'chirp)

(defface chirp-profile-view-active-face
  '((t :inherit font-lock-keyword-face :weight bold :slant normal :inverse-video t))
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

(defun chirp-render-mark-entry (start end entry)
  "Mark the region from START to END as ENTRY."
  (when (< start end)
    (add-text-properties
     start end
     `(chirp-entry-item ,entry
                        chirp-entry-url ,(or (plist-get entry :url)
                                             (plist-get entry :profile-url))
                        rear-nonsticky t))
    (put-text-property start (1+ start) 'chirp-entry-start t)))

(defun chirp-render--mark-url-region (start end url &optional no-mouse-face)
  "Mark the region from START to END as opening URL in a browser.
When NO-MOUSE-FACE is non-nil, omit `mouse-face' so left-rail cards keep
their accent bar visible on hover."
  (when (and (< start end) (stringp url) (not (string-empty-p url)))
    (add-text-properties
     start end
     `(chirp-link-url ,url pointer hand
                      help-echo "RET, Mouse-1 or o: open in browser; C-u y: copy link"
                      ,@(unless no-mouse-face '(mouse-face highlight))))))

(defvar chirp-render--profile-preview-map
  (define-keymap "SPC" #'chirp-profile-preview-at-point)
  "Keymap active on handles with graphical profile previews.")

(defun chirp-render--mark-profile-preview (start end handle)
  "Enable keyboard and mouse profile previews for HANDLE from START to END."
  (add-text-properties start end (list 'chirp-preview-handle (string-remove-prefix "@" handle)
                                       'help-echo #'chirp-profile--hover))
  (when (display-graphic-p)
    (put-text-property start end 'keymap chirp-render--profile-preview-map)))

(defun chirp-render--mark-author-region (start end handle)
  "Mark the region from START to END as the avatar region for HANDLE."
  (when (and handle (< start end))
    (chirp-render--mark-profile-preview start end handle)
    (add-text-properties
     start end
     `(chirp-author-handle ,handle
                           chirp-author-profile-url ,(format "https://x.com/%s" handle)
                           pointer hand))))

(defun chirp-render-insert-profile-view-strip (current-mode modes)
  "Insert a lightweight profile subview strip for MODES.

CURRENT-MODE marks the active entry."
  (when modes
    (insert (mapconcat
             (lambda (mode)
               (propertize (format " %s " (pcase mode
                                          ('quotes "Quote Tweets")
                                          ('reposts "Retweets")
                                          (_ (capitalize (symbol-name mode)))))
                           'face (if (eq mode current-mode)
                                     'chirp-profile-view-active-face
                                   'chirp-profile-view-inactive-face)
                           'chirp-profile-view-mode mode 'mouse-face 'highlight
                           'pointer 'hand 'help-echo "RET: select tab"))
             modes " ")
            "\n\n")))

(defun chirp-render-insert-empty (message)
  "Insert MESSAGE for an empty state."
  (insert message "\n"))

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
  "Cached icon glyphs keyed by `(FN NAME FACE)'.")

(defun chirp-render--icon (fn name face fallback)
  "Return a cached Nerd Icon from FN for NAME in FACE, or propertized FALLBACK."
  (if (fboundp fn)
      (let ((key (list fn name face)))
        (or (gethash key chirp-render--icon-cache)
            (chirp-cache-put key (funcall fn name :face face)
                             chirp-render--icon-cache 128)))
    (propertize fallback 'face face)))

(defun chirp-render--metric-string (label value &optional active)
  "Return a metric string for LABEL and VALUE.

When ACTIVE is non-nil, emphasize the metric."
  (let* ((face (cond
                (active (or (cdr (assq label '((like . chirp-liked-metric-face)
                                               (retweet . chirp-retweeted-metric-face)
                                               (bookmark . chirp-bookmarked-metric-face))))
                            'chirp-active-metric-face))
                ((eq label 'view) 'chirp-meta-face)
                (t 'chirp-tweet-action-face)))
         (prefix
          (pcase label
            ('reply (chirp-render--icon 'nerd-icons-faicon "nf-fa-reply" face "Replies"))
            ('retweet (chirp-render--icon 'nerd-icons-faicon "nf-fa-retweet" face (if active "RTed" "RT")))
            ('like (chirp-render--icon 'nerd-icons-faicon "nf-fa-heart" face (if active "Liked" "Likes")))
            ('quote (chirp-render--icon 'nerd-icons-mdicon "nf-md-format_quote_open" face "Quotes"))
            ('bookmark (chirp-render--icon 'nerd-icons-mdicon "nf-md-bookmark" face (if active "Saved" "Bookmarks")))
            ('view (chirp-render--icon 'nerd-icons-mdicon "nf-md-eye" face "Views"))
            (_ (format "%s" label)))))
    (propertize (format "%s %s" prefix (chirp-format-count value))
                'face face)))

(defun chirp-render--insert-actions (tweet)
  "Insert the action buttons with their current counts and state for TWEET."
  (pcase-dolist (`(,action ,count-key ,state-key ,hint)
                 '((reply :reply-count nil "reply to this tweet")
                   (retweet :retweet-count :retweeted-p "toggle repost/retweet")
                   (like :like-count :liked-p "toggle like")
                   (quote :quote-count nil "quote this tweet")
                   (bookmark :bookmark-count :bookmarked-p "toggle bookmark")))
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
          (let ((exact (get-text-property (1- (point)) 'help-echo)))
            (add-text-properties
             start (point)
             (list 'chirp-tweet-action action 'mouse-face 'highlight 'pointer 'hand
                   'help-echo (concat "Mouse-1: " hint (and exact (concat " · " exact)))
                   'rear-nonsticky t)))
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
                         'help-echo "Search hashtag"))
                  (when mention
                    (chirp-render--mark-profile-preview (match-beginning 1) (match-end 1) tag))))))
          (chirp-render--mark-text-links start end)))
      (insert "\n"))))

(defun chirp-render--insert-face-text (text face)
  "Insert TEXT using FACE and end the line."
  (insert (propertize text 'face face) "\n"))

(defun chirp-render--insert-translation (text language)
  "Insert translated TEXT with its LANGUAGE label."
  (chirp-render--insert-face-text
   (if language (format "Translation · %s" language) "Translation") 'chirp-meta-face)
  (chirp-render--insert-face-text text 'chirp-translation-face))

(defun chirp-render--insert-tweet-body (tweet &optional mode)
  "Insert TWEET and its translation.  MODE is `full', `quote', or nil."
  (let* ((id (plist-get tweet :id))
         (limit (and id (pcase mode ('full nil) ('quote 140) (_ 280))))
         (text (or (plist-get tweet :text) ""))
         (end (length text))
         (trailing (and (> end 0) (get-text-property (1- end) 'chirp-link-url text)))
         (article-url (plist-get tweet :article-url))
         (source (plist-get tweet :translation-auto-source))
         (lang (plist-get tweet :translation-language))
         (translation
          (when-let* ((tr (chirp-first-nonblank (plist-get tweet :translation)))
                      ((not (member (string-trim tr) (list text (plist-get tweet :raw-text)))))
                      ((or (null source)
                           (and (chirp-language-matches-p lang chirp-translation-language)
                                (chirp-auto-translate-language-p source chirp-translation-language)))))
            tr))
         folded)
    ;; A card represents a trailing link.  Keep links inside sentences in place.
    (when (and trailing
               (or (equal trailing (plist-get (chirp-media-tweet-link-card tweet) :url))
                   (and article-url (plist-get tweet :article-title)
                        (equal article-url (car (split-string trailing "[?#]"))))))
      (setq text (string-trim-right
                  (substring text 0 (previous-single-property-change
                                     end 'chirp-link-url text 0)))))
    (cl-flet ((preview (value max-length)
                (if (and max-length (> (length value) max-length))
                    (progn
                      (setq folded t)
                      (concat (string-trim-right (substring value 0 max-length)) "…"))
                  value)))
      (unless (string-empty-p text)
        (setq text (preview text (and limit (min limit (or (plist-get tweet :preview-length) limit)))))
        (chirp-render--insert-filled-text
         (if (and (eq mode 'quote) limit) (replace-regexp-in-string "[ \t\n\r]+" " " text t) text)))
      (when translation
        (chirp-render--insert-translation (preview translation limit) lang)))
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
           (bounds
            (chirp-render--insert-card-block
             prefix
             'chirp-article-card-border
             (if quoted 'chirp-quoted-tweet-block-face 'chirp-card-block)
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
                   (when width
                     (put-text-property (1- (point)) (point)
                                        'line-spacing chirp-render-media-line-spacing)))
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
         '(pointer hand help-echo "Open article in post details"))))))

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

(defun chirp-render--article-links (text)
  "Replace Markdown links in TEXT with labels carrying their target URLs."
  (let ((pos 0) (last 0) parts)
    (while (string-match
            (rx "[" (group (+ (or (seq "\\" nonl) (not (in "]\\\n"))))) "]("
                (group (or "https://" "http://")))
            text pos)
      (setq pos (match-end 0))
      (when-let* ((end (cl-loop with depth = 1
                                for i from pos below (length text)
                                do (pcase (aref text i)
                                     (?\\ (cl-incf i))
                                     (?\( (cl-incf depth))
                                     (?\) (when (zerop (cl-decf depth)) (cl-return i)))
                                     ((or ?\s ?\t ?\n ?\r) (cl-return nil)))))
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
        (cons (mapcar (lambda (row)
                        (mapcar (lambda (cell)
                                  (replace-regexp-in-string
                                   (rx (or (seq "\\" (in "|\\*"))
                                           (seq "**" (+ (not (in "*"))) "**")))
                                   (lambda (s)
                                     (if (= (aref s 0) ?\\) (substring s 1)
                                       (propertize (substring s 2 -2) 'face 'bold)))
                                   (chirp-render--article-links cell) t t))
                                row))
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
        (let ((width (max 1 (/ space unit)))
              (headers (mapcar (lambda (s) (propertize s 'face 'bold)) (car rows))))
          (chirp-render--record-fit space (* width unit) (1- (* (1+ width) unit)))
          (cl-loop for tail on (or (cdr rows) (list (make-list (length headers) ""))) do
                   (cl-loop for header in headers for value in (car tail)
                            for field = (if (string-empty-p value) header (concat header " " value))
                            do (insert (string-join (chirp-render--table-cell-lines field width) "\n") "\n"))
                   when (cdr tail) do (insert "\n")))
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

(defun chirp-render--insert-article-body (tweet prefix)
  "Insert the full article from TWEET, sizing images to fit after PREFIX."
  (let ((title (plist-get tweet :article-title))
        (text (or (plist-get tweet :text) "")))
    (when (and title (not (string-empty-p title)) (not (string= title text)))
      (chirp-render--insert-face-text title 'chirp-article-title-face))
    (dolist (segment (chirp-article-segments (chirp-tweet-article-body tweet)))
      (pcase (plist-get segment :type)
        ('text
         (let ((start (point)) (lines (split-string (plist-get segment :text) "\n")))
           (while lines
             (if-let* ((table (chirp-render--read-table lines)))
                 (progn (chirp-render--insert-table (car table) prefix)
                        (setq lines (cdr table)))
               (let* ((line (pop lines))
                      (lstart (point))
                      (face (cond ((string-match "^#+ +\\(.*\\)" line)
                                   (setq line (match-string 1 line)) 'chirp-article-title-face)
                                  ((string-prefix-p "> " line)
                                   (setq line (concat "│ " (substring line 2))) 'shadow))))
                 (insert (chirp-render--article-links line))
                 (when face (add-face-text-property lstart (point) face))
                 (insert "\n"))))
           (chirp-render--mark-text-links start (point)))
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
         (chirp-render-insert-media-strip (list (plist-get segment :media)) prefix))))))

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
           'chirp-link-card-border
           (if quoted 'chirp-quoted-tweet-block-face 'chirp-card-block)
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
      (chirp-render--mark-url-region
       (car bounds) (max (car bounds) (1- (cdr bounds))) url t))))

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
  "Insert the author header line for QUOTED post."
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
      (insert (chirp-render-account-label name 'chirp-quoted-tweet-face verified)
              " "
              (propertize (concat "@" handle) 'face 'chirp-handle-face)))
     (handle
      (insert (chirp-render-account-label
               (concat "@" handle) 'chirp-handle-face verified)))
     (name
      (insert (chirp-render-account-label name 'chirp-quoted-tweet-face verified)))
     (t
      (insert (propertize "Quoted tweet" 'face 'chirp-quoted-tweet-face))))
    (when handle (chirp-render--mark-profile-preview header-start (point) handle))
    (let ((stamp-start (point)))
      (when created-at
        (insert (propertize " · " 'face 'chirp-meta-face)
                (chirp-render-timestamp created-at)))
      (put-text-property (if handle stamp-start header-start) (point) 'help-echo "Open quoted post"))
    (put-text-property header-start (point) 'pointer 'hand)
    (insert (if mini-avatar
                (propertize "\n" 'line-spacing chirp-render-media-line-spacing)
              "\n"))))

(defun chirp-render--insert-reply-context (tweet reply-parent context)
  "Insert TWEET's reply target line below the author.
REPLY-PARENT supplies missing metadata.  A string CONTEXT supplies fallback
notification prose and keeps mention-only links."
  (let* ((notification (stringp context))
         (parent-id (unless notification
                      (or (plist-get tweet :reply-to-id) (plist-get reply-parent :id))))
         (handle (or (plist-get tweet :reply-to-handle)
                     (plist-get reply-parent :author-handle))))
    (cond
     (parent-id
      (let ((start (point)))
        (insert (propertize (if handle "↳ replying to" "↳ reply")
                            'face 'chirp-thread-reply-context-face))
        (when handle
          (insert " " (propertize (concat "@" handle) 'face 'chirp-handle-face)))
        (add-text-properties
         start (point)
         (list 'chirp-reply-parent-id parent-id 'pointer 'hand
               'mouse-face 'highlight 'help-echo "Go to parent post"))
        (when handle
          (chirp-render--mark-profile-preview (- (point) (1+ (length handle))) (point) handle))
        (insert "\n")))
     (handle
      (insert (propertize "replying to " 'face 'chirp-thread-reply-context-face))
      (chirp-render--insert-mention-handle handle)
      (insert "\n"))
     (notification
      (chirp-render--insert-face-text context 'chirp-thread-reply-context-face)))))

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
  "Insert the cached avatar for URL or reserve SIZE pixels while loading."
  (if-let* ((image (chirp-media-avatar-image url size)))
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

(defun chirp-render-insert-activity-icon (kind face prefix)
  "Insert the icon for KIND in FACE and return the inset after PREFIX.
Return nil for activity kinds that use a text heading."
  (when-let* ((icon (assoc kind
                           '(("like" "♥" "M12 21 C10 19 2 14 2 8 C2 2 9 1 12 6 C15 1 22 2 22 8 C22 14 14 19 12 21 Z")
                             ("retweet" "⇄" "M6 3L0 9h4.5v7a4 4 0 0 0 4 4H13l-2.5-2.5h-2a1.5 1.5 0 0 1-1.5-1.5V9h4z M18 21l6-6h-4.5V8a4 4 0 0 0-4-4H11l2.5 2.5h2A1.5 1.5 0 0 1 17 8v7h-4z")
                             ("follow" "+" "M12 2a4.5 4.5 0 1 0 0 9a4.5 4.5 0 1 0 0-9z M3 22a9 10 0 0 1 18 0z"))))
              (glyph (propertize (cadr icon) 'face face)))
    (if (and (display-images-p) (image-type-available-p 'svg))
        (let* ((size (max 1 chirp-avatar-size))
               (fg (face-foreground face nil t))
               (image (chirp-media-cached-svg
                       (list 'activity-icon kind size fg)
                       (lambda ()
                         (let ((svg (svg-create size size :viewBox "0 0 24 24")))
                           (svg-node svg 'path :d (nth 2 icon) :fill fg)
                           (svg-image svg :scale 1.0 :ascent 'center))))))
          (insert-image image glyph)
          (insert " ")
          (chirp-render--author-prefix size prefix))
      (insert glyph " ")
      (concat prefix (make-string (1+ (string-width glyph)) ?\s)))))

(defun chirp-render-insert-author (name handle avatar-url &optional blue-verified-p avatar-size)
  "Insert NAME and HANDLE with the avatar from AVATAR-URL.
BLUE-VERIFIED-P adds a badge.  AVATAR-SIZE overrides the default pixel width."
  (let ((start (point)))
    (when-let* ((size (or avatar-size (chirp-render--author-avatar-size))))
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
  (when (and (window-live-p window) (display-graphic-p (window-frame window)))
    (let ((remapping face-remapping-alist))
      (with-temp-buffer
        (setq-local face-remapping-alist remapping
                    line-spacing 0
                    truncate-lines t)
        (insert text (propertize "x" 'face 'default))
        (when-let* ((rendered-height (cdr (buffer-text-pixel-size nil window t)))
                    ((numberp rendered-height))
                    ((> rendered-height 0)))
          (insert (propertize
                   " " 'display
                   `(space :height (,rendered-height) :ascent 100)))
          (when-let* ((probe-height (cdr (buffer-text-pixel-size nil window t)))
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

(define-hash-table-test 'chirp-render--equal-props
  #'equal-including-properties
  #'sxhash-equal-including-properties)

(defvar-local chirp-render--metrics-cache nil
  "Buffer-local cache of measured row metrics and prefix pixel widths.")

(defvar-local chirp-render--refit-timer nil
  "Debounce timer for interactive window resize refits.")

(defun chirp-render--metrics-table ()
  "Return the current buffer's display-metrics cache hash table."
  (or chirp-render--metrics-cache
      (setq-local chirp-render--metrics-cache
                  (make-hash-table :test 'chirp-render--equal-props))))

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
         (frame (and measure-window (window-frame measure-window)))
         (key (list 'row-metrics text minimum-height
                    (and frame (display-graphic-p frame))
                    (and frame (frame-parameter frame 'font))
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
                      help-echo "RET: open  m: open media  D: download  o: open in browser")))

(defun chirp-render--narrowest-window-spec (windows)
  "Return `(UNIT . WIDTH)' for WINDOWS (`px' when graphical, `cols' for TTY)."
  (cl-loop for window in windows
           for width = (window-body-width window t)
           if (display-graphic-p (window-frame window)) minimize width into pixels
           else minimize width into columns
           finally return (cond (pixels (cons 'px pixels))
                                (columns (cons 'cols columns)))))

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
          (when (and (eq (plist-get entry :kind) 'user) (plist-get entry :handle))
            (push (cons 'user (downcase (plist-get entry :handle))) keys))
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

(defun chirp-render-refresh-entries (keys)
  "Redraw entries matching KEYS, post IDs, user keys or media paths.
Return non-nil when the current buffer tracks fit entries for partial redraws."
  (when (text-property-not-all (point-min) (point-max) 'chirp-render--fit nil)
    (chirp-render--refit-entries
     (lambda (fit) (seq-some (lambda (key) (member key keys)) (nth 4 fit))))
    t))

(defun chirp-render--cancel-refit-timer ()
  "Cancel any pending resize refit timer for the current buffer."
  (when (timerp chirp-render--refit-timer)
    (cancel-timer chirp-render--refit-timer))
  (setq chirp-render--refit-timer nil))

(defun chirp-render--refit-window ()
  "Refit entries when window width, frame unit, or text scale differ."
  (chirp-render--cancel-refit-timer)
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
         (cond
          (unit-changed t)
          (reslice (or (> low 0) (< high most-positive-fixnum)))
          (t (not (<= low width high)))))))))

(defun chirp-render--schedule-refit ()
  "Schedule `chirp-render--refit-window', debouncing interactive resizes."
  (if noninteractive
      (chirp-render--refit-window)
    (let ((buffer (current-buffer)))
      (chirp-render--cancel-refit-timer)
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
      (add-hook 'window-configuration-change-hook #'chirp-render--schedule-refit nil t)
      (add-hook 'kill-buffer-hook #'chirp-render--cancel-refit-timer nil t))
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
                         for cell = (if-let* ((image (or (chirp-media-thumbnail-image media)
                                                         (chirp-media-thumbnail-placeholder-image media))))
                                        (append (list :media media :index index)
                                                (chirp-render--thumbnail-cell image metrics))
                                      (let* ((label (propertize (chirp-render--media-placeholder-text media t)
                                                                'face 'chirp-media-placeholder-face))
                                             (width (string-pixel-width label)))
                                        (list :media media :index index :width width :rows (list label)
                                              :padding (propertize " " 'display `(space :width (,width))))))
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

(defun chirp-render--insert-media-grid (media-list prefix)
  "Insert one horizontal row of sliced thumbnails for MEDIA-LIST after PREFIX.
When items exceed the available width, show a clickable overflow badge if
it fits.  Opening any item lets the user cycle through MEDIA-LIST."
  (pcase-let* ((metrics (chirp-render--thumbnail-row-metrics prefix))
               (`(,visible . ,badge-width) (chirp-render--fit-media-single-row media-list prefix metrics))
               (row-count (apply #'max 1 (mapcar (lambda (cell) (length (plist-get cell :rows))) visible)))
               (band (if badge-width
                         (let* ((index (length visible))
                                (hidden (nthcdr index media-list))
                                (count (length hidden))
                                (badge (chirp-media-overflow-badge-image
                                        count badge-width (* row-count (car metrics))))
                                (label (format "+%d" count)))
                           (append visible
                                   (list (append (list :media (car hidden) :index index)
                                                 (if badge (chirp-render--thumbnail-cell badge metrics)
                                                   (list :width badge-width
                                                         :rows (list (propertize label 'face 'chirp-media-placeholder-face))
                                                         :padding (make-string (length label) ?\s)))))))
                       visible))
               (gap-spacer (propertize
                            " "
                            ;; Word motion stops on either side of the gap.
                            'syntax-table (string-to-syntax "w")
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
                  (plist-get cell :media) media-list (plist-get cell :index))
                 (when (cdr band) (put-text-property start (point) 'syntax-table (string-to-syntax ".")))))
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

(defconst chirp-render--notification-thumbnail-size 67
  "Side length in pixels of a notification media thumbnail.")

(defun chirp-render--notification-slices (start end size)
  "Measure visual rows from START to END for a square thumbnail of side SIZE."
  (let* ((window (or (get-buffer-window (current-buffer) t) (selected-window)))
         (char-width (frame-char-width (window-frame window)))
         (cols (- (/ (float (- (window-body-width window t) size)) char-width) 2))
         (height 0) rows)
    (when-let* ((width (chirp-render--media-grid-max-width nil)))
      (chirp-render--record-fit width width width))
    (goto-char start)
    (while (and (< (point) end) (< height size))
      (let* ((bol (point))
             (eol (line-end-position))
             (pos (save-restriction
                    (narrow-to-region bol end)
                    (vertical-motion (cons (max 1 cols) 0) window)
                    (min eol (max (1+ bol) (point)))))
             (next (if (= pos eol) (1+ pos) pos))
             (row (buffer-substring bol pos))
             (metrics (chirp-render--rendered-thumbnail-row-metrics row 1 window)))
        (goto-char (min end next))
        (when metrics
          (let ((h (if (>= next end) (max (car metrics) (- size height)) (car metrics))))
            (push (list pos height h (cdr metrics) (< pos eol)) rows)
            (cl-incf height h)))))
    (when (>= height size) rows)))

(defun chirp-render-insert-notification-thumbnail (media-list start)
  "Tile the first item in MEDIA-LIST beside existing rows from START to point."
  (when-let* ((media (car media-list)))
    (let ((end (point)) (size chirp-render--notification-thumbnail-size))
      (save-excursion
        (if-let* ((rows (and chirp-show-tweet-media (display-images-p)
                             (chirp-render--notification-slices start end size)))
                  (height (+ (nth 1 (car rows)) (nth 2 (car rows))))
                  (image (chirp-media-thumbnail-image media nil (cons size height))))
            ;; Work backwards so inserting a slice preserves earlier positions.
            (pcase-dolist (`(,pos ,y ,h ,ascent ,wrap) rows)
              (goto-char pos)
              (let ((prefix (get-text-property pos 'wrap-prefix)))
                (insert (propertize " " 'display `(space :align-to (- right 1 (,size)))))
                (insert-image (cons 'image (plist-put (copy-sequence (cdr image)) :ascent ascent))
                              " " nil (list 0 y size h))
                (chirp-render--mark-media-region (1- (point)) (point) media media-list 0)
                (when wrap (insert (propertize "\n" 'line-prefix prefix)) (backward-char))
                (when (< (+ y h) height)
                  (remove-text-properties (point) (1+ (point)) '(line-spacing nil))
                  (put-text-property (point) (1+ (point)) 'line-height t))))
          (goto-char start)
          (end-of-line)
          (insert " ")
          (let ((from (point)))
            (insert (propertize (chirp-render--media-placeholder-text media t)
                                'face 'chirp-media-placeholder-face))
            (chirp-render--mark-media-region from (point) media media-list 0)))))))

(defun chirp-render--insert-mention-handle (handle)
  "Insert clickable @HANDLE with profile navigation properties."
  (let ((tag (format "@%s" (string-remove-prefix "@" handle))) (start (point)))
    (insert (propertize tag
                        'face 'chirp-handle-face
                        'chirp-mention tag
                        'mouse-face 'highlight
                        'pointer 'hand))
    (chirp-render--mark-profile-preview start (point) handle)))

(defun chirp-render-insert-entry-separator (prefix)
  "Insert the entry divider at PREFIX, or a blank line on text displays."
  (if (and chirp-show-entry-separators (chirp-render--graphic-p))
      (let ((start (point)))
        ;; Keep point on one cell while the overlay extends the rule to the edge.
        (insert (propertize " " 'face 'chirp-entry-separator) "\n")
        (let ((ov (make-overlay start (1+ start) nil t)))
          (overlay-put ov 'evaporate t)
          (overlay-put ov 'after-string
                       (propertize " " 'display '(space :align-to (- right 1))
                                   'face 'chirp-entry-separator)))
        (when prefix (put-text-property start (point) 'line-prefix prefix)))
    (insert "\n")))

(defun chirp-render--reply-indent ()
  "Return the outer indentation prefix for a nested reply card."
  (or (chirp-render--author-prefix (chirp-render--author-avatar-size)) "  "))

(defun chirp-render--center-padding (text)
  "Return display space that centers TEXT in its window."
  `(space :align-to (- center (,(/ (string-width text) 2.0) . width))))

(defun chirp-render--insert-reply-gap (thread-id)
  "Insert a standalone clickable divider for omitted replies in THREAD-ID."
  (let ((label (concat (propertize "›  " 'face 'chirp-reply-rail)
                       (propertize "More replies" 'face 'chirp-link-face 'mouse-face 'highlight)
                       (propertize "  ‹" 'face 'chirp-reply-rail))))
    (insert (propertize label 'line-prefix (chirp-render--author-prefix (chirp-render--author-avatar-size)
                                                                        (chirp-render--reply-indent))
                        'chirp-thread-id thread-id 'pointer 'hand
                        'help-echo "RET or click: open full thread")
            "\n")))

(cl-defun chirp-render--insert-tweet
    (tweet &key prefix nested show-reply-context expanded reply-parent filtered-rule
           thread-role (separator t))
  "Insert TWEET at point, optionally prefixed for thread rendering.

Use PREFIX for view-wide indentation.  When NESTED is non-nil, indent the card
to the parent tweet's body margin while keeping the trailing separator
full-width.  When SHOW-REPLY-CONTEXT is non-nil, show the reply target below
the author; a string supplies fallback notification context.  EXPANDED shows
the full post and article, and REPLY-PARENT supplies the visible parent.
FILTERED-RULE labels a revealed reply with its matched rule.  THREAD-ROLE is
`ancestor', `focus', or nil.  When SEPARATOR is nil, omit the divider hairline
and leave a blank line; when it is `none', omit the trailing blank line too,
such as before a fused section divider."
  (let* ((start (point))
         (outer-prefix (if nested (chirp-render--reply-indent) prefix))
         (notification (stringp show-reply-context))
         (avatar-size (chirp-render--author-avatar-size))
         (prefix (chirp-render--author-prefix avatar-size outer-prefix))
         (author (plist-get tweet :author-name))
         (handle (plist-get tweet :author-handle))
         (retweeted-by (plist-get tweet :retweeted-by))
         (created-at (plist-get tweet :created-at))
         header-start
         meta-start)
    (when filtered-rule
      (chirp-render--insert-face-text (format "[filtered: %s]" filtered-rule)
                                      'chirp-thread-reply-context-face))
    (when retweeted-by
      (insert (chirp-render--icon 'nerd-icons-faicon "nf-fa-retweet"
                                  'chirp-social-context-face "⇄")
              (propertize " retweeted by " 'face 'chirp-social-context-face))
      (let ((start (point)))
        (chirp-render--insert-mention-handle retweeted-by)
        (put-text-property start (point) 'chirp-preview-user
                           (plist-get tweet :retweeter)))
      (insert "\n"))
    (setq header-start (point))
    (chirp-render-insert-author author handle (plist-get tweet :author-avatar-url)
                                (plist-get tweet :author-blue-verified-p))
    (when created-at
      (insert "  " (chirp-render-timestamp created-at)))
    (when-let* ((view-count (plist-get tweet :view-count)))
      (insert (propertize (if created-at " · " "  ") 'face 'chirp-meta-face)
              (chirp-render--metric-string 'view view-count)))
    (insert (if avatar-size
                (propertize "\n" 'line-spacing chirp-render-media-line-spacing)
              "\n"))
    (when show-reply-context
      (chirp-render--insert-reply-context tweet reply-parent show-reply-context))
    (chirp-render--insert-tweet-body tweet (and (or expanded (chirp--tweet-expanded-p tweet)) 'full))
    (if (and expanded (chirp-tweet-article-body tweet))
        (chirp-render--insert-article-body tweet prefix)
      (chirp-render--insert-article-card tweet prefix))
    (when-let* ((card (chirp-media-tweet-link-card tweet)))
      (chirp-render--insert-link-card card prefix))
    (unless notification
      (chirp-render-insert-media-strip (plist-get tweet :media) prefix))
    (when-let* ((quoted (plist-get tweet :quoted-tweet))
                ((not (chirp-post-deleted-p quoted)))
                (bounds
                 (chirp-render--insert-card-block
                  prefix 'chirp-quote-border 'chirp-quoted-tweet-block-face
                  (lambda (quoted-prefix)
                    (chirp-render--insert-quoted-header quoted)
                    (chirp-render--insert-tweet-body quoted (if (chirp--tweet-expanded-p quoted) 'full 'quote))
                    (let ((chirp-show-tweet-media (and chirp-show-tweet-media (not notification))))
                      (chirp-render--insert-article-card quoted quoted-prefix t)
                      (unless notification
                        (chirp-render-insert-media-strip (plist-get quoted :media) quoted-prefix))
                      (when-let* ((qcard (chirp-media-tweet-link-card quoted)))
                        (chirp-render--insert-link-card qcard quoted-prefix t)))))))
      (put-text-property (car bounds) (cdr bounds) 'chirp-subentry-item quoted))
    (chirp-render-indent start (point) prefix)
    ;; The avatar is content on the header line and a gutter on its wraps.
    (put-text-property header-start (1+ header-start) 'line-prefix outer-prefix)
    (when notification
      (chirp-render-insert-notification-thumbnail (plist-get tweet :media) header-start))
    (setq meta-start (point))
    (chirp-render--insert-actions tweet)
    (insert "\n")
    (chirp-render-indent meta-start (point) prefix)
    (unless (eq separator 'none)
      (if (and separator (not (memq thread-role '(ancestor focus))))
          (chirp-render-insert-entry-separator (unless nested outer-prefix))
        (insert "\n")))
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
  (chirp-render--cancel-refit-timer)
  (remove-hook 'text-scale-mode-hook #'chirp-render--refit-window t)
  (remove-hook 'window-configuration-change-hook #'chirp-render--schedule-refit t)
  (setq-local chirp-render--reply-parents nil
              chirp-render--last-tweet nil
              chirp-render--layout-width nil
              chirp-render--layout-unit nil
              chirp-render--layout-scale 0
              chirp-render--metrics-cache nil))

(add-hook 'chirp--reset-content-hook #'chirp-render--reset-render-state)

(defun chirp-render--strip-trailing-separator (&optional remove-line)
  "Remove a graphical entry separator immediately before point.
When REMOVE-LINE is non-nil, also remove the separator's newline or a
preceding entry's trailing blank line so a fused section divider replaces it."
  (let* ((end (point))
         (sep (- end 2))
         (has-rule (and (>= sep (point-min))
                        (eq (char-after sep) ?\s)
                        (eq (char-after (1+ sep)) ?\n)
                        (eq (get-text-property sep 'face) 'chirp-entry-separator)))
         (has-blank (and remove-line (not has-rule)
                         (>= sep (point-min))
                         (eq (char-after (1- end)) ?\n)
                         (eq (char-after sep) ?\n)
                         (get-text-property (1- end) 'chirp-entry-item))))
    (cond
     ((and has-rule remove-line)
      (delete-region sep end))
     (has-rule
      (delete-region sep (1+ sep))
      (remove-text-properties sep (point) '(line-prefix nil)))
     (has-blank
      (delete-region (1- end) end)))
    (when-let* ((prev (1- (point)))
                ((>= prev (point-min)))
                (fit (get-text-property prev 'chirp-render--fit))
                (args (nth 3 fit)))
      (setf (nth 3 fit)
            (cons (car args)
                  (plist-put (copy-sequence (cdr args)) :separator
                             (and remove-line 'none)))))))

(defun chirp-render-insert-tweet-list
    (tweets &optional previous focus-id filtered thread-roles skip)
  "Insert TWEETS, continuing the adjacent reply chain ending at PREVIOUS.
In a thread, FOCUS-ID identifies the post to show in full.
FILTERED associates revealed tweets with their matched rule labels.
THREAD-ROLES maps tweets to `ancestor' or `focus'.  SKIP leaves that many
leading cards in place while including them in reply-chain layout."
  (when (and (> (or skip 0) 0) (eq (nth (1- skip) tweets) chirp-render--last-tweet))
    (setq previous chirp-render--last-tweet tweets (nthcdr skip tweets) skip nil))
  (unless (and previous (eq previous chirp-render--last-tweet))
    (setq chirp-render--last-tweet previous
          chirp-render--reply-parents (make-hash-table :test #'equal))
    (when previous (chirp-render--index-parent previous chirp-render--reply-parents)))
  (let ((items
         (cl-loop for tweet in tweets
                  for role = (cdr (assq tweet thread-roles))
                  for reply-id = (plist-get tweet :reply-to-id)
                  for parent = (or (gethash reply-id chirp-render--reply-parents)
                                   (when-let* ((conversation (plist-get tweet :conversation-id))
                                               (handle (plist-get tweet :reply-to-handle)))
                                     (gethash (cons conversation (downcase handle))
                                              chirp-render--reply-parents)))
                  for direct-focus = (and focus-id (not role)
                                          (equal (or reply-id (plist-get parent :id)) focus-id))
                  for grouped = (and parent (not role) (not direct-focus))
                  do (unless parent (clrhash chirp-render--reply-parents))
                  do (chirp-render--index-parent tweet chirp-render--reply-parents)
                  do (setq chirp-render--last-tweet tweet)
                  collect (list tweet role (unless direct-focus parent) grouped direct-focus))))
    (when skip (setq items (nthcdr skip items)))
    (when (nth 3 (car items))
      (chirp-render--strip-trailing-separator))
    (cl-loop for tail on items
             for (tweet role parent _grouped direct-focus) = (car tail)
             for next-grouped = (nth 3 (cadr tail))
             do (chirp-render-fit-entry
                 #'chirp-render--insert-tweet tweet
                 :nested (and parent (not role))
                 :reply-parent parent
                 :show-reply-context (not direct-focus)
                 :expanded (and focus-id (equal focus-id (plist-get tweet :id)))
                 :filtered-rule (cdr (assq tweet filtered))
                 :thread-role role
                 :separator (not next-grouped)))))

(defun chirp-render-insert-feed (tweets &optional previous)
  "Insert home feed TWEETS in X's conversation groups, continuing PREVIOUS."
  (cl-loop with root = previous
           with seen = (and previous (list (cons (plist-get previous :id) previous)))
           for tail on tweets
           for tweet = (car tail)
           for module = (plist-get tweet :feed-module)
           for joined = (and module (equal module (plist-get previous :feed-module)))
           for reply-id = (plist-get tweet :reply-to-id)
           for parent = (and joined reply-id (cdr (assoc reply-id seen)))
           for gap = (and joined reply-id (not parent)
                          (or (plist-get tweet :conversation-id)
                              (plist-get root :conversation-id) (plist-get root :id)))
           unless joined do (setq root tweet seen nil)
           when (or gap (and joined (eq tail tweets))) do (chirp-render--strip-trailing-separator gap)
           when gap do (chirp-render--insert-reply-gap gap)
           do (chirp-render-fit-entry
               #'chirp-render--insert-tweet tweet
               :nested joined
               :show-reply-context t
               :reply-parent parent
               :separator (not (and module (equal module (plist-get (cadr tail) :feed-module)))))
           do (when-let* ((id (plist-get tweet :id))) (push (cons id tweet) seen))
           do (setq previous tweet)))

(defun chirp-render-append-tweet-list (buffer tail &optional insert-posts)
  "Append the new posts in TAIL to BUFFER, preserving point and reply context.
The first post in TAIL is the last previously displayed post.
INSERT-POSTS defaults to `chirp-render-insert-tweet-list'."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (funcall (or insert-posts #'chirp-render-insert-tweet-list) (cdr tail) (car tail))))))

(defun chirp-render-insert-related-heading ()
  "Insert the centered heading for a thread's related tweets."
  (let ((title (propertize "Related tweets" 'face 'chirp-thread-related-context)))
    (if (and chirp-show-entry-separators (chirp-render--graphic-p))
        (let* ((padded (concat "  " title "  "))
               start trail)
          (chirp-render--strip-trailing-separator t)
          (setq start (point))
          (insert (propertize " " 'face 'chirp-entry-separator 'chirp-related-heading t))
          (let ((ov-left (make-overlay start (1+ start) nil t)))
            (overlay-put ov-left 'evaporate t)
            (overlay-put ov-left 'after-string
                         (propertize " " 'display (chirp-render--center-padding padded)
                                     'face 'chirp-entry-separator)))
          (insert "  " title " ")
          (setq trail (point))
          (insert " ")
          (let ((ov-right (make-overlay trail (1+ trail) nil t)))
            (overlay-put ov-right 'evaporate t)
            (overlay-put ov-right 'after-string
                         (propertize " " 'display '(space :align-to (- right 1))
                                     'face 'chirp-entry-separator)))
          (insert (propertize "\n" 'line-spacing chirp-render-card-line-spacing)))
      (let* ((rule (propertize "───" 'face 'chirp-reply-rail))
             (label (concat rule "  " title "  " rule))
             (lead (propertize " " 'chirp-related-heading t
                               'display (chirp-render--center-padding label))))
        (insert lead label (propertize "\n" 'line-spacing chirp-render-card-line-spacing))))))

(defun chirp-render-insert-filter-toggle (count expanded)
  "Insert the control for COUNT filtered replies, currently shown if EXPANDED."
  (insert (propertize (format "%s %d filtered %s"
                              (if expanded "Hide" "Show") count
                              (if (= count 1) "reply" "replies"))
                      'face 'shadow 'chirp-replies-heading t
                      'chirp-filter-state (cons count expanded)
                      'pointer 'hand 'mouse-face 'highlight
                      'help-echo "RET or click to toggle filtered replies")
          "\n\n"))

(defun chirp-render-insert-user-summary (user &optional layout)
  "Insert USER using LAYOUT: t for profiles, compact for repost rows."
  (chirp-render-fit-entry #'chirp-render--insert-user-summary user layout))

(defun chirp-render--follow-control (user inline)
  "Return USER's follow control with INLINE styling when requested."
  (when (and (plist-get user :handle) (not (plist-get user :self-p)))
    (let* ((following (plist-get user :viewer-following-p))
           (requested (plist-get user :follow-requested-p))
           (follows-you (plist-get user :viewer-followed-by-p))
           (label (cond (following "Following") (requested "Requested")
                        (follows-you "Follow back")
                        (t "Follow"))))
      (concat (propertize (if inline (format "[%s]" label) label)
                          'face (if (and inline (or following requested))
                                    'chirp-profile-action-secondary-face
                                  'chirp-profile-action-face)
                          'chirp-profile-action 'toggle-follow
                          'chirp-profile-action-handle (plist-get user :handle)
                          'pointer 'hand 'help-echo "RET: toggle follow")
              (when (and following follows-you)
                (propertize "  Mutuals" 'face 'chirp-profile-action-secondary-face))))))

(defun chirp-render--insert-user-summary (user layout)
  "Draw USER with the requested LAYOUT."
  (let* ((profile-header (eq layout t))
         (start (point))
         (avatar-size (chirp-render--author-avatar-size))
         (handle (plist-get user :handle))
         (url (plist-get user :profile-url))
         (follow (chirp-render--follow-control user layout)))
    (chirp-render-insert-author (plist-get user :name) handle
                                (plist-get user :avatar-url) (plist-get user :blue-verified-p)
                                (and profile-header avatar-size (round (* 1.5 avatar-size))))
    (when (and profile-header handle url)
      (chirp-render--mark-url-region (- (point) 1 (length handle)) (point) url))
    (when (and layout follow) (insert "  " follow))
    (insert (if avatar-size
                (propertize "\n" 'line-spacing chirp-render-media-line-spacing)
              "\n"))
    (when-let* ((bio (plist-get user :bio)) ((not (string-empty-p bio))))
      (chirp-render--insert-filled-text bio)
      (when-let* ((translation (and profile-header (plist-get user :bio-translation)))
                  ((not (equal bio (cdr translation)))))
        (chirp-render--insert-translation (cdr translation) (car translation))))
    (unless (eq layout 'compact)
      (when (and follow (not layout)) (insert follow "\n"))
      (pcase-dolist (`(,kind ,label ,key ,hint)
                     '((following "Following" :following "RET: open following")
                       (followers "Followers" :followers "RET: open followers")))
        (when (eq kind 'followers) (insert "   "))
        (let* ((count (chirp-format-count (plist-get user key)))
               (text (if profile-header
                         (concat (propertize count 'face 'bold) " " label)
                       (propertize (concat label " " count) 'face 'chirp-action-metric-face))))
          (when handle
            (add-text-properties
             0 (length text)
             (list 'chirp-profile-list-kind kind 'chirp-profile-list-handle handle
                   'mouse-face 'highlight 'pointer 'hand 'help-echo hint)
             text))
          (insert text)))
      (insert "\n"
              (propertize (format (if profile-header "%s posts" "Posts %s")
                                  (chirp-format-count (plist-get user :posts)))
                          'face 'chirp-meta-face))
      (when-let* ((joined (plist-get user :joined)))
        (insert (propertize
                 (format " · Joined %s"
                         (condition-case nil
                             (format-time-string "%b %Y" (date-to-time joined))
                           (error joined)))
                 'face 'chirp-meta-face)))
      (insert "\n")
      (when (and url (not (and profile-header handle)))
        (let ((url-start (point)))
          (insert (propertize url 'face 'link))
          (chirp-render--mark-url-region url-start (point) url))
        (insert "\n")))
    (insert "\n")
    (unless profile-header
      (chirp-render-indent start (point) (chirp-render--author-prefix avatar-size))
      (put-text-property start (1+ start) 'line-prefix nil))
    (chirp-render-mark-entry start (point) user)))

(provide 'chirp-render)

;;; chirp-render.el ends here
