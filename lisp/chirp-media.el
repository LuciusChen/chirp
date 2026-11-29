;;; chirp-media.el --- Media fetching and display for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Fetch, cache, prefetch, render, and open media attached to Chirp entries.

;;; Code:

(require 'cl-lib)
(require 'image-mode)
(require 'subr-x)
(require 'svg)
(require 'url)
(require 'url-parse)
(require 'warnings)
(require 'chirp-core)

(defcustom chirp-cache-directory
  (locate-user-emacs-file "chirp/")
  "Directory used for cached Chirp media files."
  :type 'directory
  :group 'chirp)

(defcustom chirp-media-download-directory
  "~/Downloads/"
  "Directory used as the default target for downloaded media."
  :type 'directory
  :group 'chirp)

(defcustom chirp-avatar-size 28
  "Maximum pixel size for avatars."
  :type 'integer
  :group 'chirp)

(defcustom chirp-media-thumbnail-size 128
  "Target pixel height for timeline and thread thumbnails."
  :type 'integer
  :group 'chirp)

(defcustom chirp-media-view-max-width 1200
  "Maximum image width in the media viewer."
  :type 'integer
  :group 'chirp)

(defcustom chirp-media-view-max-height 900
  "Maximum image height in the media viewer."
  :type 'integer
  :group 'chirp)

(defcustom chirp-media-render-from-cache-only t
  "When non-nil, list views render avatars and thumbnails only from cache.

Missing files are prefetched in the background instead of blocking first paint."
  :type 'boolean
  :group 'chirp)

(defcustom chirp-media-prefetch-images t
  "When non-nil, Chirp prefetches missing list-view images in the background."
  :type 'boolean
  :group 'chirp)

(defcustom chirp-media-prefetch-concurrency 4
  "Maximum number of concurrent background media downloads."
  :type 'integer
  :group 'chirp)

(defcustom chirp-media-thumbnail-concurrency 1
  "Maximum number of concurrent video/GIF thumbnail extraction jobs."
  :type 'integer
  :group 'chirp)

(defcustom chirp-link-card-prefetch-enabled t
  "When non-nil, Chirp fetches lightweight link-card metadata for external URLs."
  :type 'boolean
  :group 'chirp)

(defcustom chirp-link-card-prefetch-concurrency 2
  "Maximum number of concurrent background link-card metadata fetches."
  :type 'integer
  :group 'chirp)

(defcustom chirp-link-card-max-per-tweet 1
  "Maximum number of external link cards rendered for one tweet."
  :type 'integer
  :group 'chirp)

(defcustom chirp-link-card-fetch-timeout 15
  "Maximum seconds allowed for one background link-card fetch."
  :type 'integer
  :group 'chirp)

(defcustom chirp-media-prefetch-video-remote-thumbnail t
  "When non-nil, try extracting video/GIF thumbnails directly from media URLs.

This restores list thumbnails for video-like media without immediately caching
the full file locally.  When remote extraction fails, Chirp can still fall back
to downloading the whole media file if
`chirp-media-prefetch-video-fallback-download' is non-nil."
  :type 'boolean
  :group 'chirp)

(defcustom chirp-media-prefetch-video-fallback-download nil
  "When non-nil, download full video/GIF files to synthesize list thumbnails.

This can consume substantial bandwidth when upstream data does not include a
lightweight preview image.  When nil, Chirp keeps the text placeholder instead."
  :type 'boolean
  :group 'chirp)

(defcustom chirp-media-prefetch-command
  (executable-find "curl")
  "Command used for background media prefetching.

When nil, Chirp skips background prefetch and only uses cached list-view images."
  :type '(choice (const :tag "Disabled" nil) string)
  :group 'chirp)

(defcustom chirp-video-player-command
  (executable-find "mpv")
  "External video player command used for tweet videos.
When nil, Chirp opens video URLs in a browser."
  :type '(choice (const :tag "Browser" nil) string)
  :group 'chirp)

(defcustom chirp-video-player-window-size nil
  "Preferred initial mpv window size for tweet videos.

When non-nil and `chirp-video-player-command' points to `mpv', Chirp adds
`--geometry=WIDTHxHEIGHT' when launching external playback.  Other players
ignore this setting."
  :type '(choice (const :tag "Player default" nil)
                 (cons :tag "Width x Height" integer integer))
  :group 'chirp)

(defcustom chirp-video-playback-max-bitrate 2176000
  "Maximum preferred MP4 bitrate for direct external playback.

When non-nil, Chirp picks the highest video variant at or below this bitrate.
If all known variants exceed the limit, Chirp falls back to the lowest bitrate
variant to keep playback responsive."
  :type '(choice (const :tag "Highest available" nil) integer)
  :group 'chirp)

(defcustom chirp-video-thumbnail-command
  (executable-find "ffmpeg")
  "Command used to extract video and animated GIF thumbnails.
When nil, Chirp falls back to a text placeholder for video-like media."
  :type '(choice (const :tag "Disabled" nil) string)
  :group 'chirp)

(defcustom chirp-video-thumbnail-offset 0.0
  "Seconds into a video-like media item used for thumbnail extraction."
  :type 'number
  :group 'chirp)

(defvar-local chirp--media-list nil
  "Media list displayed by the current Chirp media buffer.")

(defvar-local chirp--media-index 0
  "Currently selected media index in the current media buffer.")

(defvar-local chirp--media-title nil
  "Base title used by the current media buffer.")

(defvar-local chirp--media-source-buffer nil
  "Source Chirp buffer that opened the current media buffer.")

(defvar-local chirp--media-source-anchor nil
  "Saved source point anchor used when closing the current media buffer.")

(defvar-local chirp--media-source-window-state nil
  "Saved source window state used when closing the current media buffer.")

(defvar chirp-media--prefetch-queue nil
  "Queued background media download jobs.")

(defvar chirp-media--prefetch-active 0
  "Number of active background media download jobs.")

(defvar chirp-media--prefetch-pending (make-hash-table :test #'equal)
  "Map cache file paths to pending prefetch callbacks.")

(defvar chirp-media--thumbnail-pending (make-hash-table :test #'equal)
  "Map video thumbnail paths to pending extraction callbacks.")

(defvar chirp-media--thumbnail-queue nil
  "Queued background thumbnail extraction jobs.")

(defvar chirp-media--thumbnail-active 0
  "Number of active background thumbnail extraction jobs.")

(defconst chirp-media--link-card-fetch-failed :chirp-link-card-fetch-failed
  "Sentinel stored in `chirp-media-link-card-cache' for failed fetches.")

(defconst chirp-media--link-card-retry-interval 120
  "Seconds to wait before retrying a failed external link-card fetch.")

(defconst chirp-media--user-agent
  (concat "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) "
          "AppleWebKit/537.36 (KHTML, like Gecko) "
          "Chrome/135.0.0.0 Safari/537.36")
  "Browser User-Agent used when fetching external link cards and media.")

(defconst chirp-media--known-extensions
  '("jpg" "jpeg" "png" "gif" "webp" "svg" "mp4" "mov" "webm" "m4v" "avif")
  "Recognized media file extensions accepted from remote URLs.")

(defvar chirp-media-link-card-cache (make-hash-table :test #'equal)
  "Map external URLs to cached link-card metadata.")

(defvar chirp-media--link-card-pending (make-hash-table :test #'equal)
  "Map external URLs to pending link-card callbacks.")

(defvar chirp-media--link-card-queue nil
  "Queued background link-card metadata jobs.")

(defvar chirp-media--link-card-active 0
  "Number of active background link-card metadata fetches.")

(defun chirp-media-quit ()
  "Close the current media buffer."
  (interactive)
  (let ((source-buffer chirp--media-source-buffer)
        (source-anchor chirp--media-source-anchor)
        (source-window-state chirp--media-source-window-state))
    (chirp-quit-current-buffer)
    (when (buffer-live-p source-buffer)
      (chirp-display-buffer source-buffer)
      (or (chirp-restore-window-state source-window-state)
          (with-current-buffer source-buffer
            (when source-anchor
              (chirp-restore-point-anchor source-anchor)))))))

(defvar chirp-media-view-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "n") #'chirp-media-next)
    (define-key map (kbd "p") #'chirp-media-previous)
    (define-key map (kbd "c") #'chirp-media-copy-image)
    (define-key map (kbd "w") #'chirp-media-copy-image)
    (define-key map (kbd "D") #'chirp-media-download-at-point)
    (define-key map (kbd "v") #'chirp-media-play)
    (define-key map (kbd "o") #'chirp-media-browse)
    (define-key map (kbd "q") #'chirp-media-quit)
    map)
  "Keymap for `chirp-media-view-mode'.")

(define-derived-mode chirp-media-view-mode special-mode "Chirp-Media"
  "Major mode for large media in Chirp.")

(defvar chirp-media-image-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map image-mode-map)
    (define-key map (kbd "n") #'chirp-media-next)
    (define-key map (kbd "p") #'chirp-media-previous)
    (define-key map (kbd "c") #'chirp-media-copy-image)
    (define-key map (kbd "w") #'chirp-media-copy-image)
    (define-key map (kbd "D") #'chirp-media-download-at-point)
    (define-key map (kbd "v") #'chirp-media-play)
    (define-key map (kbd "o") #'chirp-media-browse)
    (define-key map (kbd "q") #'chirp-media-quit)
    map)
  "Keymap for `chirp-media-image-mode'.")

(define-derived-mode chirp-media-image-mode image-mode "Chirp-Image"
  "Image mode used for Chirp photo viewing."
  (setq-local header-line-format nil))

(defun chirp-media-video-like-p (media)
  "Return non-nil when MEDIA is video-like."
  (member (plist-get media :type) '("video" "animated_gif")))

(defun chirp-media-at-point ()
  "Return the media item stored at point, or nil."
  (or (get-text-property (point) 'chirp-media-item)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'chirp-media-item))))

(defun chirp-media-index-at-point ()
  "Return the media index stored at point, or nil."
  (or (get-text-property (point) 'chirp-media-index)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'chirp-media-index))))

(defun chirp-media-list-at-point ()
  "Return the media list stored at point, or nil."
  (or (get-text-property (point) 'chirp-media-list)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'chirp-media-list))))

(defun chirp-media--cache-subdir (kind)
  "Return the cache subdirectory for KIND."
  (let ((dir (expand-file-name kind chirp-cache-directory)))
    (make-directory dir t)
    dir))

(defun chirp-media--url-extension (url fallback)
  "Return a recognized media file extension for URL, or FALLBACK."
  (let* ((parsed (ignore-errors (url-generic-parse-url url)))
         (path-and-query (and parsed (url-path-and-query parsed)))
         (path (car path-and-query))
         (query (cdr path-and-query))
         (base (and path (file-name-nondirectory path)))
         (raw-ext (and base (file-name-extension base)))
         (ext (and raw-ext (downcase raw-ext)))
         (query-ext
          (and (stringp query)
               (string-match "\\(?:\\`\\|&\\)format=\\([A-Za-z0-9]+\\)" query)
               (downcase (match-string 1 query)))))
    (cond
     ((and ext (member ext chirp-media--known-extensions)) ext)
     ((and query-ext (member query-ext chirp-media--known-extensions)) query-ext)
     (t (downcase fallback)))))

(defun chirp-media--nonempty-file-p (path)
  "Return non-nil when PATH exists and is non-empty."
  (and (stringp path)
       (file-exists-p path)
       (> (or (file-attribute-size (file-attributes path)) 0) 0)))

(defun chirp-media--valid-downloaded-file-p (partial target)
  "Return non-nil when downloaded PARTIAL is valid for cache file TARGET."
  (and (chirp-media--nonempty-file-p partial)
       (let ((ext (downcase (or (file-name-extension target) ""))))
         (if (and (member ext '("jpg" "jpeg" "png" "gif" "webp"))
                  (fboundp 'image-type-from-file-header))
             (not (null (ignore-errors (image-type-from-file-header partial))))
           t))))

(defun chirp-media--photo-original-url (url)
  "Return the original-resolution photo URL for URL when possible."
  (if (and (stringp url)
           (string-match-p "\\`https://pbs\\.twimg\\.com/" url))
      (if (string-match-p "[?&]name=" url)
          (replace-regexp-in-string
           "\\([?&]name=\\)[^&#]*"
           "\\1orig"
           url
           t
           nil)
        (concat url (if (string-match-p "\\?" url) "&" "?") "name=orig"))
    url))

(defun chirp-media--cache-file (url kind fallback-ext)
  "Return a cache file path for URL of KIND using FALLBACK-EXT when needed."
  (expand-file-name
   (format "%s.%s"
           (secure-hash 'sha1 url)
           (chirp-media--url-extension url fallback-ext))
   (chirp-media--cache-subdir kind)))

(defun chirp-media-cached-file (url kind &optional fallback-ext)
  "Return the cached local file for URL of KIND, or nil when absent.

Use FALLBACK-EXT when URL has no recognizable extension."
  (when (and (stringp url)
             (not (string-empty-p url)))
    (let ((path (chirp-media--cache-file url kind (or fallback-ext "bin"))))
      (when (chirp-media--nonempty-file-p path)
        path))))

(defun chirp-media--download-file (url path)
  "Download URL to PATH if needed."
  (unless (chirp-media--nonempty-file-p path)
    (condition-case nil
        (let ((inhibit-message t))
          (url-copy-file url path t))
      (error nil)))
  (when (chirp-media--nonempty-file-p path)
    path))

(defun chirp-media-local-file (url kind &optional fallback-ext)
  "Return a local cached file for URL of KIND.

Use FALLBACK-EXT when URL has no recognizable extension."
  (when (and (stringp url)
             (not (string-empty-p url)))
    (chirp-media--download-file
     url
     (chirp-media--cache-file url kind (or fallback-ext "bin")))))

(defun chirp-media--prefetch-enabled-p ()
  "Return non-nil when background prefetching can run."
  (and chirp-media-prefetch-images
       (display-images-p)
       chirp-media-prefetch-command
       (> chirp-media-prefetch-concurrency 0)))

(defun chirp-media--link-card-enabled-p ()
  "Return non-nil when external link-card fetching can run."
  (and chirp-link-card-prefetch-enabled
       chirp-media-prefetch-command
       (> chirp-link-card-prefetch-concurrency 0)))

(defun chirp-media--add-pending-callback (key callback table)
  "Add CALLBACK for KEY to pending callback TABLE."
  (puthash key (cons callback (gethash key table)) table))

(defun chirp-media--dispatch-callback (kind key callback &rest args)
  "Run media CALLBACK for KIND and KEY, reporting recoverable errors."
  (condition-case err
      (apply callback args)
    (error
     (display-warning
      'chirp-media
      (format "Chirp media %s callback failed for %s: %s"
              kind key (error-message-string err))
      :warning))))

(defun chirp-media--prefetch-finish (path success)
  "Finish a background prefetch for PATH with SUCCESS."
  (let ((callbacks (prog1 (gethash path chirp-media--prefetch-pending)
                      (remhash path chirp-media--prefetch-pending))))
    (setq chirp-media--prefetch-active (max 0 (1- chirp-media--prefetch-active)))
    (dolist (callback callbacks)
      (when callback
        (chirp-media--dispatch-callback 'prefetch path callback success path)))
    (chirp-media--start-next-prefetch)))

(defun chirp-media--thumbnail-finish (path success)
  "Finish a background thumbnail extraction for PATH with SUCCESS."
  (let ((callbacks (prog1 (gethash path chirp-media--thumbnail-pending)
                     (remhash path chirp-media--thumbnail-pending))))
    (setq chirp-media--thumbnail-active (max 0 (1- chirp-media--thumbnail-active)))
    (dolist (callback callbacks)
      (when callback
        (chirp-media--dispatch-callback 'thumbnail path callback success path)))
    (chirp-media--start-next-thumbnail)))

(defun chirp-media--link-card-failed-entry-p (entry)
  "Return non-nil when cached link-card ENTRY marks a failed fetch."
  (or (eq entry chirp-media--link-card-fetch-failed)
      (and (consp entry)
           (eq (car entry) chirp-media--link-card-fetch-failed))))

(defun chirp-media--link-card-failed-active-p (entry)
  "Return non-nil when failed link-card ENTRY is still within its cooldown."
  (or (eq entry chirp-media--link-card-fetch-failed)
      (and (consp entry)
           (eq (car entry) chirp-media--link-card-fetch-failed)
           (numberp (cdr entry))
           (< (float-time) (cdr entry)))))

(defun chirp-media--link-card-finish (url card)
  "Finish a background link-card fetch for URL with CARD."
  (let ((callbacks (prog1 (gethash url chirp-media--link-card-pending)
                     (remhash url chirp-media--link-card-pending))))
    (setq chirp-media--link-card-active (max 0 (1- chirp-media--link-card-active)))
    (chirp-cache-put url
                     (or card
                         (cons chirp-media--link-card-fetch-failed
                               (+ (float-time) chirp-media--link-card-retry-interval)))
                     chirp-media-link-card-cache)
    (if callbacks
        (dolist (callback callbacks)
          (when callback
            (chirp-media--dispatch-callback 'link-card url callback card)))
      (when-let* ((image-url (and chirp-show-tweet-media
                                  (plist-get card :image-url))))
        (chirp-media-prefetch-file image-url "media" "jpg")))
    (chirp-media--start-next-link-card-fetch)))

(defun chirp-media--start-next-thumbnail ()
  "Start queued thumbnail jobs while capacity is available."
  (while (and chirp-media--thumbnail-queue
              (< chirp-media--thumbnail-active chirp-media-thumbnail-concurrency))
    (let* ((job (pop chirp-media--thumbnail-queue))
           (thumbnail-file (plist-get job :path))
           (process-buffer (generate-new-buffer " *chirp-thumb*")))
      (setq chirp-media--thumbnail-active (1+ chirp-media--thumbnail-active))
      (make-process
       :name "chirp-thumb"
       :buffer process-buffer
      :command (plist-get job :command)
       :noquery t
       :sentinel (chirp-media--thumbnail-sentinel thumbnail-file)))))

(defun chirp-media--start-next-link-card-fetch ()
  "Start queued link-card metadata fetches while capacity is available."
  (while (and chirp-media--link-card-queue
              (< chirp-media--link-card-active chirp-link-card-prefetch-concurrency))
    (let* ((job (pop chirp-media--link-card-queue))
           (url (plist-get job :url))
           (process-buffer (generate-new-buffer " *chirp-link-card*")))
      (setq chirp-media--link-card-active (1+ chirp-media--link-card-active))
      (make-process
       :name "chirp-link-card"
       :buffer process-buffer
       :command (list chirp-media-prefetch-command
                      "-L" "-f" "-sS" "--compressed"
                      "-A" chirp-media--user-agent
                      "-H" "Accept: text/html,application/xhtml+xml;q=0.9,*/*;q=0.8"
                      "--max-time" (number-to-string chirp-link-card-fetch-timeout)
                      url)
       :noquery t
       :sentinel
       (lambda (process _event)
         (when (memq (process-status process) '(exit signal))
           (let* ((status (process-exit-status process))
                  (buf (process-buffer process))
                  (html (when (and (buffer-live-p buf)
                                   (or (zerop status)
                                       (and (= status 28)
                                            (> (buffer-size buf) 0))))
                          (with-current-buffer buf
                            (buffer-substring-no-properties
                             (point-min)
                             (min (point-max) (+ (point-min) 262144))))))
                  (card (and html
                             (chirp-media--parse-link-card-html html url))))
             (when (buffer-live-p buf)
               (kill-buffer buf))
             (chirp-media--link-card-finish url card))))))))

(defun chirp-media--queue-thumbnail-extraction (thumbnail-file command callback)
  "Queue COMMAND to build THUMBNAIL-FILE and run CALLBACK on completion."
  (cond
   ((file-exists-p thumbnail-file)
    thumbnail-file)
   ((or (not (listp command))
        (<= chirp-media-thumbnail-concurrency 0))
    nil)
   ((gethash thumbnail-file chirp-media--thumbnail-pending)
    (chirp-media--add-pending-callback
     thumbnail-file callback chirp-media--thumbnail-pending)
    thumbnail-file)
   (t
    (chirp-media--add-pending-callback
     thumbnail-file callback chirp-media--thumbnail-pending)
    (setq chirp-media--thumbnail-queue
          (nconc chirp-media--thumbnail-queue
                 (list (list :path thumbnail-file :command command))))
    (chirp-media--start-next-thumbnail)
    thumbnail-file)))

(defun chirp-media--start-next-prefetch ()
  "Start queued prefetch jobs while capacity is available."
  (while (and chirp-media--prefetch-queue
              (< chirp-media--prefetch-active chirp-media-prefetch-concurrency))
    (let* ((job (pop chirp-media--prefetch-queue))
           (url (plist-get job :url))
           (path (plist-get job :path))
           (partial (make-temp-file (concat path ".part-")))
           (buffer (generate-new-buffer " *chirp-prefetch*")))
      (setq chirp-media--prefetch-active (1+ chirp-media--prefetch-active))
      (make-process
       :name "chirp-prefetch"
       :buffer buffer
       :command (list chirp-media-prefetch-command
                      "-L" "-f" "-sS"
                      "-A" chirp-media--user-agent
                      "--max-time" "30"
                      "-o" partial
                      url)
       :noquery t
       :sentinel
       (lambda (process _event)
         (when (memq (process-status process) '(exit signal))
           (let ((ok (and (zerop (process-exit-status process))
                          (chirp-media--valid-downloaded-file-p partial path))))
             (if ok (rename-file partial path t)
               (when (file-exists-p partial) (delete-file partial)))
             (when (buffer-live-p (process-buffer process))
               (kill-buffer (process-buffer process)))
             (chirp-media--prefetch-finish path ok))))))))

(defun chirp-media-prefetch-file (url kind &optional fallback-ext callback)
  "Prefetch URL of KIND and run CALLBACK when newly available.

Use FALLBACK-EXT when URL has no recognizable extension."
  (when (chirp-media--prefetch-enabled-p)
    (let ((path (chirp-media--cache-file url kind (or fallback-ext "bin"))))
      (cond
       ((chirp-media--nonempty-file-p path)
        path)
       ((gethash path chirp-media--prefetch-pending)
        (chirp-media--add-pending-callback
         path callback chirp-media--prefetch-pending)
        path)
       (t
        (chirp-media--add-pending-callback
         path callback chirp-media--prefetch-pending)
        (setq chirp-media--prefetch-queue
              (nconc chirp-media--prefetch-queue
                     (list (list :url url :path path))))
        (chirp-media--start-next-prefetch)
        path)))))

(defun chirp-media--link-card-rerender-callback (buffer)
  "Return a callback that prefetches card media and rerenders BUFFER."
  (when (buffer-live-p buffer)
    (lambda (card)
      (when (buffer-live-p buffer)
        (when-let* ((image-url (and chirp-show-tweet-media
                                    (plist-get card :image-url))))
          (chirp-media-prefetch-file image-url "media" "jpg"
                                     (chirp-media--prefetch-callback buffer)))
        (chirp-request-rerender buffer)))))

(defun chirp-media--normalize-link-card-field (value)
  "Normalize one link-card field VALUE."
  (when-let* ((text (and (stringp value)
                         (chirp-clean-text value))))
    (unless (string-empty-p text)
      text)))

(defun chirp-media--resolve-link-card-url (candidate base-url)
  "Return CANDIDATE resolved against BASE-URL."
  (when-let* ((raw (chirp-media--normalize-link-card-field candidate)))
    (let ((absolute (ignore-errors (url-expand-file-name raw base-url))))
      (when (and (stringp absolute)
                 (string-match-p "\\`https?://" absolute))
        absolute))))

(defun chirp-media--extract-meta-content (html key)
  "Return content for HTML meta KEY, or nil."
  (let ((case-fold-search t) (pos 0))
    (catch 'value
      (while (string-match "<meta\\b[^>]*>" html pos)
        (let ((tag (match-string 0 html)))
          (setq pos (match-end 0))
          (when (and (string-match-p
                      (format "\\b\\(?:property\\|name\\|itemprop\\)\\s-*=\\s-*['\"]%s['\"]"
                              (regexp-quote key)) tag)
                     (string-match "\\bcontent\\s-*=\\s-*\\(?:\"\\([^\"]*\\)\"\\|'\\([^']*\\)'\\)" tag))
            (throw 'value (chirp-media--normalize-link-card-field
                           (or (match-string 1 tag) (match-string 2 tag))))))))))

(defun chirp-media--extract-html-title (html)
  "Return the HTML <title> from HTML, or nil."
  (let ((case-fold-search t))
    (chirp-media--normalize-link-card-field
     (and (string-match "<title[^>]*>\\([^<]+\\)</title>" html)
          (match-string 1 html)))))

(defun chirp-media--parse-link-card-html (html url)
  "Parse HTML for URL into a cached link-card plist."
  (let* ((title (or (chirp-media--extract-meta-content html "og:title")
                    (chirp-media--extract-meta-content html "twitter:title")
                    (chirp-media--extract-html-title html)))
         (description (or (chirp-media--extract-meta-content html "og:description")
                          (chirp-media--extract-meta-content html "twitter:description")
                          (chirp-media--extract-meta-content html "description")))
         (image-url (chirp-media--resolve-link-card-url
                     (or (chirp-media--extract-meta-content html "og:image")
                         (chirp-media--extract-meta-content html "og:image:secure_url")
                         (chirp-media--extract-meta-content html "og:image:url")
                         (chirp-media--extract-meta-content html "twitter:image")
                         (chirp-media--extract-meta-content html "twitter:image:src"))
                     url)))
    (when (or image-url title description)
      (list :url url
            :title title
            :description description
            :image-url image-url))))

(defun chirp-media-link-card (url)
  "Return the cached link-card for URL, or nil."
  (let ((card (gethash url chirp-media-link-card-cache)))
    (unless (chirp-media--link-card-failed-entry-p card)
      card)))

(defun chirp-media--link-card-candidate-p (url)
  "Return non-nil when URL is a good external link-card candidate."
  (and (stringp url)
       (string-match-p "\\`https?://" url)
       (not (string-match-p
             "\\`https?://\\(?:x\\.com\\|twitter\\.com\\|t\\.co\\|pbs\\.twimg\\.com\\|video\\.twimg\\.com\\)/"
             url))
       (not (string-match-p
             "\\.\\(?:png\\|jpe?g\\|gif\\|webp\\|svg\\|mp4\\|mov\\|webm\\)\\(?:\\?[^#]*\\)?\\(?:#.*\\)?\\'"
             (downcase url)))))

(defun chirp-media-link-card-urls (tweet)
  "Return external URLs from TWEET that should get a link-card preview."
  (let ((limit (max 0 chirp-link-card-max-per-tweet))
        urls)
    (dolist (url (plist-get tweet :urls) (nreverse urls))
      (when (and (> limit (length urls))
                 (chirp-media--link-card-candidate-p url))
        (push url urls)))))

(defun chirp-media-link-cards-for-tweet (tweet)
  "Return native and cached link-card previews for TWEET."
  (let ((limit (max 0 chirp-link-card-max-per-tweet))
        (native (plist-get tweet :link-card))
        cards
        seen)
    (when (and (> limit 0) native)
      (let* ((url (plist-get native :url))
             (cached (and url (chirp-media-link-card url)))
             (merged (if (and cached (not (plist-get native :image-url))
                              (plist-get cached :image-url))
                         (plist-put (copy-sequence native)
                                    :image-url (plist-get cached :image-url))
                       native)))
        (push merged cards)
        (when url (push url seen))))
    (dolist (url (chirp-media-link-card-urls tweet))
      (when (and (< (length cards) limit)
                 (not (member url seen)))
        (when-let* ((card (chirp-media-link-card url)))
          (push card cards)
          (push url seen))))
    (nreverse cards)))

(defun chirp-media-prefetch-link-card (url buffer)
  "Prefetch external link-card metadata for URL and rerender BUFFER when ready."
  (when (and (chirp-media--link-card-enabled-p)
             (chirp-media--link-card-candidate-p url))
    (let ((cached (gethash url chirp-media-link-card-cache)))
      (cond
       ((chirp-media--link-card-failed-active-p cached)
        nil)
       ((and (consp cached) (not (chirp-media--link-card-failed-entry-p cached)))
        (when-let* ((image-url (plist-get cached :image-url)))
          (when chirp-show-tweet-media
            (chirp-media-prefetch-file image-url "media" "jpg"
                                       (chirp-media--prefetch-callback buffer))))
        cached)
       ((gethash url chirp-media--link-card-pending)
        (chirp-media--add-pending-callback
         url
         (chirp-media--link-card-rerender-callback buffer)
         chirp-media--link-card-pending))
       (t
        (chirp-media--add-pending-callback
         url
         (chirp-media--link-card-rerender-callback buffer)
         chirp-media--link-card-pending)
        (setq chirp-media--link-card-queue
              (nconc chirp-media--link-card-queue
                     (list (list :url url))))
        (chirp-media--start-next-link-card-fetch))))))

(defun chirp-media--prefetch-callback (buffer)
  "Return a callback that requests a rerender of BUFFER after media arrives."
  (when (buffer-live-p buffer)
    (lambda (success _path)
      (when (and success
                 (buffer-live-p buffer))
        (chirp-request-rerender buffer)))))

(defun chirp-media-prefetch-avatar (url buffer)
  "Prefetch avatar URL for BUFFER."
  (when (and (stringp url)
             (not (string-empty-p url)))
    (chirp-media-prefetch-file url "avatars" "jpg"
                               (chirp-media--prefetch-callback buffer))))

(defun chirp-media--thumbnail-sentinel (thumbnail-file)
  "Return a sentinel that finalizes THUMBNAIL-FILE extraction."
  (lambda (process _event)
    (when (memq (process-status process) '(exit signal))
      (let ((ok (and (zerop (process-exit-status process))
                     (file-exists-p thumbnail-file))))
        (unless ok
          (ignore-errors
            (when (file-exists-p thumbnail-file)
              (delete-file thumbnail-file))))
        (when (buffer-live-p (process-buffer process))
          (kill-buffer (process-buffer process)))
        (chirp-media--thumbnail-finish thumbnail-file ok)))))

(defun chirp-media--prefetch-video-thumbnail-from-file (media video-file buffer)
  "Extract a thumbnail for MEDIA from VIDEO-FILE and rerender BUFFER on success."
  (let* ((thumbnail-file (chirp-media--video-thumbnail-file media))
         (callback (chirp-media--prefetch-callback buffer)))
    (when (and chirp-video-thumbnail-command
               (file-exists-p video-file))
      (chirp-media--queue-thumbnail-extraction
       thumbnail-file
       (list chirp-video-thumbnail-command
             "-y"
             "-loglevel" "error"
             "-ss" (number-to-string chirp-video-thumbnail-offset)
             "-i" video-file
             "-frames:v" "1"
             thumbnail-file)
       callback))))

(defun chirp-media--prefetch-video-thumbnail-from-url (media buffer &optional fallback)
  "Extract a thumbnail for MEDIA directly from its remote URL for BUFFER.

When FALLBACK is non-nil, call it if remote extraction fails."
  (let* ((thumbnail-file (chirp-media--video-thumbnail-file media))
         (callback (chirp-media--prefetch-callback buffer))
         (url (plist-get media :url)))
    (when (and chirp-video-thumbnail-command
               chirp-media-prefetch-video-remote-thumbnail
               (stringp url)
               (not (string-empty-p url)))
      (chirp-media--queue-thumbnail-extraction
       thumbnail-file
       (list chirp-video-thumbnail-command
             "-y"
             "-loglevel" "error"
             "-ss" (number-to-string chirp-video-thumbnail-offset)
             "-i" url
             "-frames:v" "1"
             thumbnail-file)
       (lambda (success path)
         (when callback
           (funcall callback success path))
         (when (and (not success) fallback)
           (funcall fallback)))))))

(defun chirp-media--prefetch-video-thumbnail-via-download (media buffer)
  "Download MEDIA in the background and extract a thumbnail for BUFFER."
  (chirp-media-prefetch-file
   (plist-get media :url)
   "media"
   "mp4"
   (lambda (success video-file)
     (when success
       (chirp-media--prefetch-video-thumbnail-from-file media video-file buffer)))))

(defun chirp-media-prefetch-video-thumbnail (media buffer)
  "Prefetch a list-view thumbnail for video-like MEDIA in BUFFER."
  (let* ((preview-url (plist-get media :preview-url))
         (download-fallback
          (lambda ()
            (when chirp-media-prefetch-video-fallback-download
              (chirp-media--prefetch-video-thumbnail-via-download media buffer)))))
    (cond
     ((and (stringp preview-url)
           (not (string-empty-p preview-url)))
      (chirp-media-prefetch-file
       preview-url
       "video-thumbnails"
       "jpg"
       (lambda (success _path)
         (if success
             (when-let* ((callback (chirp-media--prefetch-callback buffer)))
               (funcall callback t nil))
           (or (chirp-media--prefetch-video-thumbnail-from-url media buffer download-fallback)
               (funcall download-fallback))))))
     ((chirp-media--prefetch-video-thumbnail-from-url media buffer download-fallback))
     (t
      (funcall download-fallback)))))

(defun chirp-media-prefetch-media (media buffer)
  "Prefetch list-view MEDIA for BUFFER."
  (when (and (stringp (plist-get media :url))
             (not (string-empty-p (plist-get media :url))))
    (cond
     ((string= (plist-get media :type) "photo")
      (chirp-media-prefetch-file (plist-get media :url) "media" "jpg"
                                 (chirp-media--prefetch-callback buffer)))
     ((chirp-media-video-like-p media)
      (chirp-media-prefetch-video-thumbnail media buffer)))))

(defun chirp-media-prefetch-tweet (tweet buffer)
  "Prefetch list-view assets for TWEET in BUFFER."
  (when chirp-show-avatars
    (chirp-media-prefetch-avatar (plist-get tweet :author-avatar-url) buffer))
  (when chirp-show-tweet-media
    (dolist (media (plist-get tweet :media))
      (chirp-media-prefetch-media media buffer))
    (dolist (media (chirp-tweet-article-images tweet))
      (chirp-media-prefetch-media media buffer)))
  (let* ((native-card (plist-get tweet :link-card))
         (native-url (plist-get native-card :url))
         (native-image (plist-get native-card :image-url)))
    (when (and chirp-show-tweet-media native-image)
      (chirp-media-prefetch-file native-image "media" "jpg"
                                 (chirp-media--prefetch-callback buffer)))
    (dolist (url (chirp-media-link-card-urls tweet))
      (unless (and native-image (equal url native-url))
        (chirp-media-prefetch-link-card url buffer))))
  (when-let* ((quoted (plist-get tweet :quoted-tweet)))
    (chirp-media-prefetch-tweet quoted buffer)))

(defun chirp-media-prefetch-tweets (tweets buffer)
  "Prefetch list-view assets for TWEETS in BUFFER."
  (when (chirp-media--prefetch-enabled-p)
    (dolist (tweet tweets)
      (chirp-media-prefetch-tweet tweet buffer))))

(defun chirp-media-prefetch-user (user buffer)
  "Prefetch list-view assets for USER in BUFFER."
  (when (chirp-media--prefetch-enabled-p)
    (when chirp-show-avatars
      (chirp-media-prefetch-avatar (plist-get user :avatar-url) buffer))))

(defun chirp-media--scaled-image (file max-width max-height)
  "Create a FILE image descriptor constrained by MAX-WIDTH and MAX-HEIGHT."
  (when (and file
             (display-images-p))
    (condition-case nil
        (let ((image (create-image file)))
          (when image
            (pcase-let* ((`(,width . ,height) (image-size image t))
                         (scale (min 1.0
                                     (/ (float max-width) (max 1.0 width))
                                     (/ (float max-height) (max 1.0 height)))))
              (when (< scale 1.0)
                (plist-put (cdr image) :scale scale))
              image)))
      (error nil))))

(defconst chirp-media--thumbnail-min-aspect 0.45
  "Minimum width/height ratio for uniform-height thumbnails before center-crop.")

(defconst chirp-media--thumbnail-max-aspect 2.5
  "Maximum width/height ratio for uniform-height thumbnails before center-crop.")

(defun chirp-media--thumbnail-dimensions (width height target-height)
  "Return (TARGET-WIDTH . TARGET-HEIGHT) scaling WIDTH x HEIGHT to TARGET-HEIGHT.

Preserve aspect ratio for normal images while clamping extreme aspect ratios to
`[chirp-media--thumbnail-min-aspect, chirp-media--thumbnail-max-aspect]' so
every thumbnail in a row shares the same height."
  (let* ((w (max 1.0 (float width)))
         (h (max 1.0 (float height)))
         (target-h (max 1 target-height))
         (min-w (max 1 (round (* target-h chirp-media--thumbnail-min-aspect))))
         (max-w (max min-w (round (* target-h chirp-media--thumbnail-max-aspect))))
         (scaled-w (round (* target-h (/ w h)))))
    (cons (max min-w (min max-w scaled-w))
          target-h)))

(defun chirp-media--mime-type (file)
  "Return a MIME type for FILE, preferring file header inspection."
  (pcase (and (stringp file)
              (file-readable-p file)
              (fboundp 'image-type-from-file-header)
              (ignore-errors (image-type-from-file-header file)))
    ('jpeg "image/jpeg")
    ('png "image/png")
    ('gif "image/gif")
    ('webp "image/webp")
    ('svg "image/svg+xml")
    (_
     (pcase (downcase (or (file-name-extension file) ""))
       ((or "jpg" "jpeg") "image/jpeg")
       ("gif" "image/gif")
       ("webp" "image/webp")
       ("svg" "image/svg+xml")
       (_ "image/png")))))

(defun chirp-media--circular-avatar-image (file size)
  "Return FILE rendered as a circular avatar of SIZE pixels."
  (when (and file
             (display-images-p))
    (condition-case nil
        (let* ((svg (svg-create size size))
               (radius (/ size 2.0))
               (clip (svg-clip-path svg :id "avatar-clip")))
          (dom-append-child
           clip
           (dom-node 'circle
                     `((cx . ,radius)
                       (cy . ,radius)
                       (r . ,radius))))
          (svg-embed svg
                     file
                     (chirp-media--mime-type file)
                     nil
                     :x 0
                     :y 0
                     :width size
                     :height size
                     :preserveAspectRatio "xMidYMid slice"
                     :clip-path "url(#avatar-clip)")
          (svg-image svg :ascent 'center))
      (error nil))))

(defun chirp-media--rounded-thumbnail-svg (file target-width target-height)
  "Return a rounded SVG embedding FILE at TARGET-WIDTH by TARGET-HEIGHT."
  (let* ((svg (svg-create target-width target-height))
         (radius (min 6.0 (/ (min target-width target-height) 4.0)))
         (dark-p (eq (frame-parameter nil 'background-mode) 'dark))
         (stroke (if dark-p "rgba(255,255,255,0.14)" "rgba(0,0,0,0.12)"))
         (clip (svg-clip-path svg :id "thumb-clip")))
    (dom-append-child
     clip
     (dom-node 'rect
               `((x . 0)
                 (y . 0)
                 (width . ,target-width)
                 (height . ,target-height)
                 (rx . ,radius)
                 (ry . ,radius))))
    (svg-embed svg
               file
               (chirp-media--mime-type file)
               nil
               :x 0
               :y 0
               :width target-width
               :height target-height
               :preserveAspectRatio "xMidYMid slice"
               :clip-path "url(#thumb-clip)")
    (dom-append-child
     svg
     (dom-node 'rect
               `((x . 0.5)
                 (y . 0.5)
                 (width . ,(max 1 (- target-width 1)))
                 (height . ,(max 1 (- target-height 1)))
                 (rx . ,radius)
                 (ry . ,radius)
                 (fill . "none")
                 (stroke . ,stroke)
                 (stroke-width . "1"))))
    svg))

(defun chirp-media--photo-thumbnail-image (file target-height)
  "Render FILE as a uniform-height SVG thumbnail of TARGET-HEIGHT pixels."
  (when (and file
             (display-images-p))
    (condition-case nil
        (let ((base-image (create-image file)))
          (when base-image
            (pcase-let* ((`(,width . ,height) (image-size base-image t))
                         (`(,target-width . ,resolved-height)
                          (chirp-media--thumbnail-dimensions
                           width height target-height))
                         (svg (chirp-media--rounded-thumbnail-svg
                               file target-width resolved-height)))
              (svg-image svg :ascent 'center))))
      (error nil))))

(defun chirp-media--video-badged-thumbnail-image (file target-height)
  "Return FILE rendered as a TARGET-HEIGHT thumbnail with a play badge."
  (when (and file
             (display-images-p))
    (condition-case nil
        (let* ((base-image (ignore-errors (create-image file)))
               (dims (if base-image
                         (pcase-let ((`(,width . ,height) (image-size base-image t)))
                           (chirp-media--thumbnail-dimensions
                            width height target-height))
                       (cons target-height target-height)))
               (target-width (car dims))
               (resolved-height (cdr dims))
               (svg (chirp-media--rounded-thumbnail-svg
                     file target-width resolved-height))
               (cx (/ target-width 2.0))
               (cy (/ resolved-height 2.0))
               (radius (max 10.0 (/ (min target-width resolved-height) 6.0)))
               (left (- cx (* radius 0.35)))
               (top (- cy (* radius 0.55)))
               (bottom (+ cy (* radius 0.55)))
               (right (+ cx (* radius 0.55))))
          (dom-append-child
           svg
           (dom-node 'circle
                     `((cx . ,cx)
                       (cy . ,cy)
                       (r . ,radius)
                       (fill . "rgba(0,0,0,0.5)")
                       (stroke . "rgba(255,255,255,0.85)")
                       (stroke-width . "1.5"))))
          (dom-append-child
           svg
           (dom-node 'polygon
                     `((points . ,(format "%s,%s %s,%s %s,%s"
                                          left top
                                          left bottom
                                          right cy))
                       (fill . "white"))))
          (svg-image svg :ascent 'center))
      (error nil))))

(defun chirp-media--video-placeholder-image (size &optional animated-gif-p)
  "Return a fixed-size placeholder image for video-like media of SIZE.

When ANIMATED-GIF-P is non-nil, add a subtle GIF label to the badge."
  (when (display-images-p)
    (condition-case nil
        (let* ((svg (svg-create size size))
               (dark-p (eq (frame-parameter nil 'background-mode) 'dark))
               (bg (if dark-p "#27303a" "#dfe6ec"))
               (bg-accent (if dark-p "#313b46" "#e8eef3"))
               (stroke (if dark-p "#4d5966" "#bcc7d1"))
               (badge-fill "rgba(0,0,0,0.45)")
               (badge-stroke "rgba(255,255,255,0.82)")
               (center (/ size 2.0))
               (radius (max 10.0 (/ size 6.0)))
               (left (- center (* radius 0.35)))
               (top (- center (* radius 0.55)))
               (bottom (+ center (* radius 0.55)))
               (right (+ center (* radius 0.55))))
          (dom-append-child
           svg
           (dom-node 'rect
                     `((x . 0)
                       (y . 0)
                       (width . ,size)
                       (height . ,size)
                       (rx . 10)
                       (ry . 10)
                       (fill . ,bg)
                       (stroke . ,stroke)
                       (stroke-width . "1"))))
          (dom-append-child
           svg
           (dom-node 'rect
                     `((x . 0)
                       (y . ,(* size 0.58))
                       (width . ,size)
                       (height . ,(* size 0.42))
                       (rx . 10)
                       (ry . 10)
                       (fill . ,bg-accent))))
          (dom-append-child
           svg
           (dom-node 'circle
                     `((cx . ,center)
                       (cy . ,center)
                       (r . ,radius)
                       (fill . ,badge-fill)
                       (stroke . ,badge-stroke)
                       (stroke-width . "1.5"))))
          (dom-append-child
           svg
           (dom-node 'polygon
                     `((points . ,(format "%s,%s %s,%s %s,%s"
                                          left top
                                          left bottom
                                          right center))
                       (fill . "white"))))
          (when animated-gif-p
            (svg-text svg
                      "GIF"
                      :x (* size 0.5)
                      :y (- size 12)
                      :text-anchor "middle"
                      :font-size "12"
                      :font-family "monospace"
                      :font-weight "700"
                      :fill (if dark-p "#d9e2ea" "#52606d")))
          (svg-image svg :ascent 'center))
      (error nil))))

(defun chirp-media-thumbnail-placeholder-image (media)
  "Return a stable thumbnail placeholder image for MEDIA, or nil."
  (when (chirp-media-video-like-p media)
    (chirp-media--video-placeholder-image
     chirp-media-thumbnail-size
     (string= (plist-get media :type) "animated_gif"))))

(defun chirp-media-overflow-badge-image (count width height)
  "Return a `+COUNT' overflow card SVG of WIDTH by HEIGHT pixels, or nil."
  (when (and (> count 0)
             (display-images-p))
    (condition-case nil
        (let* ((w (max 1 width))
               (h (max 1 height))
               (radius (min 6.0 (/ (min w h) 4.0)))
               (dark-p (eq (frame-parameter nil 'background-mode) 'dark))
               (bg (if dark-p "#27303a" "#e9eef3"))
               (stroke (if dark-p "rgba(255,255,255,0.16)" "rgba(0,0,0,0.14)"))
               (fg (if dark-p "#e6edf3" "#24292f"))
               (font-size (max 11 (min 16 (round (/ (min w h) 3.0)))))
               (svg (svg-create w h)))
          (dom-append-child
           svg
           (dom-node 'rect
                     `((x . 0.5)
                       (y . 0.5)
                       (width . ,(max 1 (1- w)))
                       (height . ,(max 1 (1- h)))
                       (rx . ,radius)
                       (ry . ,radius)
                       (fill . ,bg)
                       (stroke . ,stroke)
                       (stroke-width . "1"))))
          (svg-text svg
                    (format "+%d" count)
                    :x (/ w 2.0)
                    :y (+ (/ h 2.0) (* font-size 0.35))
                    :text-anchor "middle"
                    :font-size (number-to-string font-size)
                    :font-family "sans-serif"
                    :font-weight "600"
                    :fill fg)
          (svg-image svg :ascent 'center))
      (error nil))))

(defun chirp-media-avatar-image (url)
  "Return a small avatar image descriptor for URL."
  (when-let* ((file (if chirp-media-render-from-cache-only
                        (chirp-media-cached-file url "avatars" "jpg")
                      (chirp-media-local-file url "avatars" "jpg"))))
    (or (chirp-media--circular-avatar-image file chirp-avatar-size)
        (chirp-media--scaled-image file chirp-avatar-size chirp-avatar-size))))

(defun chirp-media-thumbnail-image (media)
  "Return a thumbnail descriptor for MEDIA."
  (cond
   ((string= (plist-get media :type) "photo")
    (when-let* ((file (if chirp-media-render-from-cache-only
                          (chirp-media-cached-file (plist-get media :url)
                                                   "media"
                                                   "jpg")
                        (chirp-media-local-file (plist-get media :url)
                                                "media"
                                                "jpg"))))
      (let ((max-width (max 1 (round (* chirp-media-thumbnail-size
                                        chirp-media--thumbnail-max-aspect)))))
        (or (chirp-media--photo-thumbnail-image file
                                                chirp-media-thumbnail-size)
            (chirp-media--scaled-image file
                                       max-width
                                       chirp-media-thumbnail-size)))))
   ((chirp-media-video-like-p media)
    (when-let* ((file (if chirp-media-render-from-cache-only
                          (or (and-let* ((preview-url (plist-get media :preview-url)))
                                (chirp-media-cached-file preview-url
                                                         "video-thumbnails"
                                                         "jpg"))
                              (let ((thumbnail-file (chirp-media--video-thumbnail-file media)))
                                (and (file-exists-p thumbnail-file)
                                     thumbnail-file)))
                        (chirp-media-video-thumbnail-file media))))
      (let ((max-width (max 1 (round (* chirp-media-thumbnail-size
                                        chirp-media--thumbnail-max-aspect)))))
        (or (chirp-media--video-badged-thumbnail-image file
                                                       chirp-media-thumbnail-size)
            (chirp-media--scaled-image file
                                       max-width
                                       chirp-media-thumbnail-size)))))))

(defun chirp-media-view-image (media)
  "Return a large image descriptor for MEDIA."
  (when-let* ((file (chirp-media-local-file (plist-get media :url)
                                            "media"
                                            "jpg")))
    (chirp-media--scaled-image file
                               chirp-media-view-max-width
                               chirp-media-view-max-height)))

(defun chirp-media-browse ()
  "Browse the current media URL."
  (interactive)
  (if-let* ((media (or (chirp-media-at-point)
                       (nth chirp--media-index chirp--media-list)))
            (url (chirp-media-playback-url media)))
      (browse-url url)
    (user-error "No media URL available")))

(defun chirp-media-download-url (media)
  "Return the best download URL for MEDIA."
  (pcase (plist-get media :type)
    ("photo"
     (chirp-media--photo-original-url (plist-get media :url)))
    ((or "video" "animated_gif")
     (let ((chirp-video-playback-max-bitrate nil))
       (chirp-media-playback-url media)))
    (_
     (plist-get media :url))))

(defun chirp-media--download-filename (media)
  "Return a default download file name for MEDIA."
  (let* ((url (chirp-media-download-url media))
         (parsed (and (stringp url) (ignore-errors (url-generic-parse-url url))))
         (path (and parsed (url-filename parsed)))
         (base (and path
                    (car (split-string (file-name-nondirectory path) "\\?"))))
         (fallback-ext
          (pcase (plist-get media :type)
            ("photo" "jpg")
            ((or "video" "animated_gif") "mp4")
            (_ "bin")))
         (ext (chirp-media--url-extension url fallback-ext))
         (name (cond
                ((and base (not (string-empty-p base)) (file-name-extension base))
                 base)
                ((and base (not (string-empty-p base)))
                 (concat base "." ext))
                (t
                 (format "chirp-media-%s.%s"
                         (secure-hash 'sha1 (or url ""))
                         ext)))))
    name))

(defun chirp-media--candidate-label (media index)
  "Return a minibuffer label for MEDIA at INDEX."
  (let ((dims (if-let* ((width (plist-get media :width))
                        (height (plist-get media :height)))
                  (format " %sx%s" width height)
                "")))
    (format "%d. %s %s%s"
            (1+ index)
            (or (plist-get media :type) "media")
            (chirp-media--download-filename media)
            dims)))

(defun chirp-media--select-download-media ()
  "Return the media item that should be downloaded from the current context."
  (or (chirp-media-at-point)
      (and chirp--media-list
           (nth chirp--media-index chirp--media-list))
      (let* ((entry (chirp-entry-at-point))
             (media-list (or (plist-get entry :media)
                             (chirp-tweet-article-images entry))))
        (pcase media-list
          (`nil (user-error "No media available at point"))
          (`(,single) single)
          (_
           (let* ((choices
                   (cl-loop for media in media-list
                            for index from 0
                            collect (cons (chirp-media--candidate-label media index)
                                          media)))
                  (selection
                   (completing-read "Download media: "
                                    choices
                                    nil
                                    t)))
             (cdr (assoc selection choices))))))))

(defun chirp-media--read-download-target (media)
  "Prompt for a target path for MEDIA."
  (let* ((directory (file-name-as-directory
                     (expand-file-name chirp-media-download-directory)))
         (default-name (chirp-media--download-filename media))
         (default-path (expand-file-name default-name directory))
         (target (read-file-name "Save media as: "
                                 directory
                                 default-path
                                 nil
                                 default-name)))
    (expand-file-name target)))

(defun chirp-media--cached-download-file (media)
  "Return a cached local file that matches MEDIA's download URL, or nil."
  (let* ((url (chirp-media-download-url media))
         (kind "media")
         (fallback-ext
          (pcase (plist-get media :type)
            ("photo" "jpg")
            ((or "video" "animated_gif") "mp4")
            (_ "bin"))))
    (chirp-media-cached-file url kind fallback-ext)))

(defun chirp-media--download-sentinel (target)
  "Return a process sentinel that finalizes download into TARGET."
  (lambda (process _event)
    (when (memq (process-status process) '(exit signal))
      (let ((ok (and (zerop (process-exit-status process))
                     (file-exists-p target))))
        (unless ok
          (ignore-errors
            (when (file-exists-p target)
              (delete-file target))))
        (when (buffer-live-p (process-buffer process))
          (kill-buffer (process-buffer process)))
        (message "%s"
                 (if ok
                     (format "Downloaded %s" (abbreviate-file-name target))
                   (format "Failed to download %s" (abbreviate-file-name target))))))))

(defconst chirp-media--macos-copy-image-script
  "ObjC.import('AppKit');
function run(argv) {
  var img = $.NSImage.alloc.initWithContentsOfFile(argv[0]);
  if (!img || img.isNil()) { throw new Error('Could not load image'); }
  var pb = $.NSPasteboard.generalPasteboard;
  pb.clearContents;
  if (!pb.writeObjects($.NSArray.arrayWithObject(img))) {
    throw new Error('Could not write image to clipboard');
  }
}"
  "JXA script used on macOS to copy an image file to the system clipboard.")

(defun chirp-media--copy-image-file (file)
  "Copy local image FILE to the system clipboard."
  (let ((expanded (expand-file-name file))
        program)
    (unless (file-readable-p expanded)
      (user-error "Image file is not readable: %s" expanded))
    (cond
     ((eq system-type 'darwin)
      (let ((status (call-process "/usr/bin/osascript" nil nil nil
                                  "-l" "JavaScript"
                                  "-e" chirp-media--macos-copy-image-script
                                  "--" expanded)))
        (unless (and (numberp status) (zerop status))
          (user-error "Failed to copy image to macOS clipboard"))))
     ((setq program (and (getenv "WAYLAND_DISPLAY") (executable-find "wl-copy")))
      (let ((status (call-process program expanded nil nil
                                  "--type" (chirp-media--mime-type expanded))))
        (unless (and (numberp status) (zerop status))
          (user-error "Failed to copy image with wl-copy"))))
     ((setq program (and (getenv "DISPLAY") (executable-find "xclip")))
      (let ((status (call-process program nil nil nil
                                  "-selection" "clipboard"
                                  "-t" (chirp-media--mime-type expanded)
                                  "-i" expanded)))
        (unless (and (numberp status) (zerop status))
          (user-error "Failed to copy image with xclip"))))
     (t
      (user-error "No supported image clipboard tool found (requires macOS, wl-copy, or xclip)")))))

(defun chirp-media-copy-image ()
  "Copy the current photo media item to the system clipboard."
  (interactive)
  (let ((media (or (chirp-media-at-point)
                   (and chirp--media-list
                        (nth chirp--media-index chirp--media-list))
                   (chirp-media--select-download-media))))
    (unless (string= (plist-get media :type) "photo")
      (user-error "Only photo media can be copied to the clipboard"))
    (let ((file (or (chirp-media--cached-download-file media)
                    (chirp-media--photo-file media))))
      (unless file
        (user-error "Image file unavailable"))
      (chirp-media--copy-image-file file)
      (message "Copied image to clipboard."))))

(defun chirp-media-download-at-point ()
  "Download the current media item at its original or highest-quality URL."
  (interactive)
  (let* ((media (chirp-media--select-download-media))
         (url (chirp-media-download-url media))
         (target (chirp-media--read-download-target media))
         (cached-file (chirp-media--cached-download-file media)))
    (unless (and (stringp url)
                 (not (string-empty-p url)))
      (user-error "No downloadable media URL available"))
    (make-directory (file-name-directory target) t)
    (when (and (file-exists-p target)
               (not (y-or-n-p (format "Overwrite %s? "
                                      (abbreviate-file-name target)))))
      (user-error "Download cancelled"))
    (cond
     (cached-file
      (copy-file cached-file target t)
      (message "Downloaded %s" (abbreviate-file-name target)))
     (chirp-media-prefetch-command
      (let ((buffer (generate-new-buffer " *chirp-download*")))
        (make-process
         :name "chirp-download"
         :buffer buffer
         :command (list chirp-media-prefetch-command
                        "-L" "-f" "-sS"
                        "-o" target
                        url)
         :noquery t
         :sentinel (chirp-media--download-sentinel target))
        (message "Downloading %s..." (file-name-nondirectory target))))
     (t
      (condition-case err
          (progn
            (url-copy-file url target t)
            (message "Downloaded %s" (abbreviate-file-name target)))
        (error
         (ignore-errors
           (when (file-exists-p target)
             (delete-file target)))
         (user-error "Download failed: %s" (error-message-string err))))))))

(defun chirp-media--variant-bitrate (variant)
  "Return numeric bitrate from media VARIANT, or 0."
  (let ((value (plist-get variant :bitrate)))
    (cond
     ((numberp value) value)
     ((and (stringp value)
           (string-match-p "\\`[0-9]+\\'" value))
      (string-to-number value))
     (t 0))))

(defun chirp-media-playback-url (media)
  "Return the preferred playable URL for MEDIA."
  (if (not (chirp-media-video-like-p media))
      (plist-get media :url)
    (let* ((variants (plist-get media :variants))
           (mp4 (seq-filter
                 (lambda (item)
                   (or (equal (plist-get item :content-type) "video/mp4")
                       (string-match-p "\\.mp4\\(?:[?#]\\|\\'\\)" (or (plist-get item :url) ""))))
                 variants))
           (sorted (sort (copy-sequence (or mp4 variants))
                         (lambda (a b) (> (chirp-media--variant-bitrate a)
                                          (chirp-media--variant-bitrate b)))))
           (best (if chirp-video-playback-max-bitrate
                     (or (seq-find (lambda (item) (<= (chirp-media--variant-bitrate item)
                                                      chirp-video-playback-max-bitrate))
                                   sorted)
                         (car (last sorted)))
                   (car sorted))))
      (or (plist-get best :url)
          (unless (equal (plist-get media :url) (plist-get media :preview-url))
            (plist-get media :url))))))

(defun chirp-media--play-external (media)
  "Open video-like MEDIA in the configured external player."
  (if-let* (((chirp-media-video-like-p media))
            (url (chirp-media-playback-url media)))
      (if chirp-video-player-command
          (let* ((program chirp-video-player-command)
                 (mpv-p (string-match-p
                         "\\`mpv\\(?:\\.exe\\)?\\'"
                         (file-name-nondirectory program)))
                 (geometry
                  (when (and mpv-p
                             (consp chirp-video-player-window-size)
                             (integerp (car chirp-video-player-window-size))
                             (integerp (cdr chirp-video-player-window-size))
                             (> (car chirp-video-player-window-size) 0)
                             (> (cdr chirp-video-player-window-size) 0))
                    (format "--geometry=%dx%d"
                            (car chirp-video-player-window-size)
                            (cdr chirp-video-player-window-size))))
                 (process-connection-type nil)
                process)
            (setq process
                  (make-process
                   :name "chirp-video"
                   :buffer nil
                   :command (append (list program)
                                    (and geometry (list geometry))
                                    (list url))
                   :connection-type 'pipe
                   :noquery t))
            (set-process-query-on-exit-flag process nil)
            (message "Opening video with %s" program))
        (browse-url url))
    (user-error "Current media is not a video or GIF")))

(defun chirp-media-play ()
  "Play the current video or GIF using the configured external player."
  (interactive)
  (chirp-media--play-external
   (or (chirp-media-at-point)
       (nth chirp--media-index chirp--media-list))))

(defun chirp-media--photo-file (media)
  "Return a local file path for photo MEDIA."
  (chirp-media-local-file (plist-get media :url) "media" "jpg"))

(defun chirp-media--video-file (media)
  "Return a local file path for video-like MEDIA."
  (when-let* ((url (chirp-media-playback-url media)))
    (chirp-media-local-file url "media" "mp4")))

(defun chirp-media--video-thumbnail-file (media)
  "Return the cached thumbnail path for video-like MEDIA."
  (expand-file-name
   (format "%s.jpg"
           (secure-hash
            'sha1
            (format "%s@%s"
                    (or (plist-get media :url) "")
                    chirp-video-thumbnail-offset)))
   (chirp-media--cache-subdir "video-thumbnails")))

(defun chirp-media--cached-video-preview-file (media)
  "Return a cached still preview file for video-like MEDIA, or nil."
  (or (and-let* ((preview-url (plist-get media :preview-url)))
        (chirp-media-cached-file preview-url "video-thumbnails" "jpg"))
      (let ((thumbnail-file (chirp-media--video-thumbnail-file media)))
        (and (file-exists-p thumbnail-file)
             thumbnail-file))))

(defun chirp-media--cached-video-preview-image (media)
  "Return a cached still preview image for video-like MEDIA, or nil."
  (when-let* ((file (chirp-media--cached-video-preview-file media)))
    (chirp-media--scaled-image file
                               chirp-media-view-max-width
                               chirp-media-view-max-height)))

(defun chirp-media--extract-video-thumbnail (video-file thumbnail-file)
  "Extract a thumbnail from VIDEO-FILE into THUMBNAIL-FILE."
  (when (and chirp-video-thumbnail-command
             (file-exists-p video-file))
    (let ((status (call-process chirp-video-thumbnail-command
                                nil nil nil
                                "-y"
                                "-loglevel" "error"
                                "-ss" (number-to-string chirp-video-thumbnail-offset)
                                "-i" video-file
                                "-frames:v" "1"
                                thumbnail-file)))
      (and (zerop status)
           (file-exists-p thumbnail-file)
           thumbnail-file))))

(defun chirp-media-video-thumbnail-file (media)
  "Return a thumbnail file path for video-like MEDIA, or nil."
  (when (chirp-media-video-like-p media)
    (or (and-let* ((preview-url (plist-get media :preview-url)))
          (chirp-media-local-file preview-url "video-thumbnails" "jpg"))
        (when-let* ((video-file (chirp-media--video-file media)))
          (let ((thumbnail-file (chirp-media--video-thumbnail-file media)))
            (or (and (file-exists-p thumbnail-file)
                     thumbnail-file)
                (chirp-media--extract-video-thumbnail video-file thumbnail-file)))))))

(defun chirp-media--init-view-buffer (buffer media-list index title)
  "Initialize shared media view state for MEDIA-LIST at INDEX with TITLE in BUFFER."
  (setq-local chirp--media-list media-list)
  (setq-local chirp--media-index index)
  (setq-local chirp--media-title title)
  (setq-local chirp--view-title title)
  (setq-local chirp--timeline-kind nil)
  (setq-local chirp--refresh-function nil)
  (setq-local chirp--rerender-function
              (lambda ()
                (chirp-media-open media-list index title buffer)))
  (setq-local header-line-format nil))

(defun chirp-media--render-image-buffer (buffer media-list index title)
  "Render photo MEDIA-LIST at INDEX into BUFFER using `image-mode'."
  (let* ((media (nth index media-list))
         (file (chirp-media--photo-file media)))
    (unless file
      (user-error "Image preview unavailable"))
    (if (not (display-images-p))
        (chirp-media--render-buffer buffer media-list index title)
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert-file-contents-literally file))
        (chirp-media-image-mode)
        (chirp-media--init-view-buffer buffer media-list index title)
        (goto-char (point-min)))
      (chirp-display-buffer buffer)
      (let* ((total (length media-list))
             (alt (chirp-first-nonblank (plist-get media :alt)))
             (hint (if (> total 1)
                       "n/p: switch · c: copy · D: download · o: browser · q: back"
                     "c: copy · D: download · o: browser · q: back")))
        (message "%s (%d/%d)%s  [%s]"
                 title (1+ index) total
                 (if alt (format " — %s" (truncate-string-to-width alt 80 nil nil "…")) "")
                 hint)))))

(defun chirp-media--render-buffer (buffer media-list index title)
  "Render MEDIA-LIST at INDEX into BUFFER."
  (let* ((media (nth index media-list))
         (total (length media-list)))
    (with-current-buffer buffer
      (chirp-media-view-mode)
      (chirp-media--init-view-buffer buffer media-list index title)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%s (%d/%d)\n\n" title (1+ index) total))
        (cond
         ((string= (plist-get media :type) "photo")
          (if-let* ((image (chirp-media-view-image media)))
              (insert-image image (format "[image %d]" (1+ index)))
            (insert "Image preview unavailable.\n"))
          (insert "\n\n"))
         ((chirp-media-video-like-p media)
          (if-let* ((image (chirp-media--cached-video-preview-image media)))
              (progn
                (insert-image image (format "[video %d]" (1+ index)))
                (insert "\n\n"))
            (chirp-media-prefetch-media media buffer)
            (insert "Preview loading...\n\n"))
          (insert (if (string= (plist-get media :type) "animated_gif")
                      "Animated GIF media.\n\n"
                    "Video media.\n\n"))
          (insert "Press `v` to play externally, `D` to download the original media, or `o` to open the source URL.\n\n"))
         (t
          (insert "Unsupported media type.\n\n")))
        (insert (format "Type: %s\n" (or (plist-get media :type) "unknown")))
        (when-let* ((width (plist-get media :width))
                    (height (plist-get media :height)))
          (insert (format "Size: %sx%s\n" width height)))
        (when-let* ((alt (chirp-first-nonblank (plist-get media :alt))))
          (insert (format "Alt: %s\n" alt)))
        (when-let* ((url (plist-get media :url)))
          (insert (format "URL: %s\n" url)))
        (goto-char (point-min))))
    (chirp-display-buffer buffer)))

(defun chirp-media-open (media-list index &optional title buffer)
  "Open MEDIA-LIST at INDEX with TITLE in BUFFER."
  (let* ((safe-index (max 0 (min index (1- (length media-list)))))
         (media (nth safe-index media-list))
         (base-title (or title "Chirp Media")))
    (if (null media)
        (user-error "No media available")
      (if (chirp-media-video-like-p media)
          (chirp-media--play-external media)
        (let* ((buffer (or buffer (chirp-buffer)))
               (source-buffer
                (or (and (buffer-live-p buffer)
                         (with-current-buffer buffer
                           chirp--media-source-buffer))
                    (current-buffer)))
               (source-anchor
                (or (and (buffer-live-p buffer)
                         (with-current-buffer buffer
                           chirp--media-source-anchor))
                    (and (buffer-live-p source-buffer)
                         (with-current-buffer source-buffer
                           (chirp-capture-point-anchor)))))
               (source-window-state
                (or (and (buffer-live-p buffer)
                         (with-current-buffer buffer
                           chirp--media-source-window-state))
                    (chirp-capture-window-state source-buffer))))
          (if (string= (plist-get media :type) "photo")
              (chirp-media--render-image-buffer
               buffer
               media-list
               safe-index
               base-title)
            (chirp-media--render-buffer
             buffer
             media-list
             safe-index
             base-title))
          (with-current-buffer buffer
            (setq-local chirp--media-source-buffer source-buffer)
            (setq-local chirp--media-source-anchor source-anchor)
            (setq-local chirp--media-source-window-state source-window-state)))))))

(defun chirp-media-open-at-point ()
  "Open the media item at point."
  (interactive)
  (let ((media-list (chirp-media-list-at-point))
        (index (or (chirp-media-index-at-point) 0)))
    (if media-list
        (chirp-media-open media-list
                          index
                          (or chirp--view-title "Chirp Media"))
      (user-error "No media at point"))))

(defun chirp-media-next ()
  "Open the next media item in the current viewer."
  (interactive)
  (if (<= (length chirp--media-list) 1)
      (user-error "No next media item")
    (chirp-media-open chirp--media-list
                      (mod (1+ chirp--media-index) (length chirp--media-list))
                      chirp--media-title
                      (current-buffer))))

(defun chirp-media-previous ()
  "Open the previous media item in the current viewer."
  (interactive)
  (if (<= (length chirp--media-list) 1)
      (user-error "No previous media item")
    (chirp-media-open chirp--media-list
                      (mod (1- chirp--media-index) (length chirp--media-list))
                      chirp--media-title
                      (current-buffer))))

(provide 'chirp-media)

;;; chirp-media.el ends here
