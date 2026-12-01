;;; chirp-media.el --- Media fetching and display for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Fetch, cache, prefetch, render, and open media attached to Chirp entries.

;;; Code:

(require 'cl-lib)
(require 'image-mode)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'url)
(require 'url-parse)
(require 'warnings)
(require 'chirp-core)

(declare-function image-size "image.c" (spec &optional pixels frame))

(defcustom chirp-cache-directory
  (locate-user-emacs-file "chirp/")
  "Directory used for cached Chirp media files."
  :type 'directory
  :group 'chirp)

(defcustom chirp-media-cache-max-bytes (* 256 1024 1024)
  "Maximum total size in bytes kept under `chirp-cache-directory', or nil.
When exceeded, Chirp lazily removes the oldest cached media files."
  :type '(choice (const :tag "Unlimited" nil) natnum)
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

(defcustom chirp-media-strip-max-width 540
  "Maximum pixel width of an inline media strip, including gaps and its badge.
A narrower window shows fewer thumbnails.  The media viewer has its own size."
  :type 'natnum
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

(defcustom chirp-link-card-max-per-tweet 1
  "Show the website card supplied by X when positive, or hide it when zero."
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
  "Number of download slots reserved by running curl processes.")

(defvar chirp-media--single-transfer-command nil
  "Prefetch command that lacks curl's per-transfer status reporting.")

(defvar chirp-media--prefetch-pending (make-hash-table :test #'equal)
  "Map cache file paths to pending prefetch callbacks.")

(defvar chirp-media--thumbnail-pending (make-hash-table :test #'equal)
  "Map video thumbnail paths to pending extraction callbacks.")

(defvar chirp-media--thumbnail-queue nil
  "Queued background thumbnail extraction jobs.")

(defvar chirp-media--thumbnail-active 0
  "Number of active background thumbnail extraction jobs.")

(defvar chirp-media--image-size-cache (make-hash-table :test #'equal)
  "Map `(FILE MTIME SIZE)' to cached pixel dimensions `(WIDTH . HEIGHT)'.")

(defvar chirp-media--avatar-cache (make-hash-table :test #'equal)
  "Map `(FILE MTIME SIZE PX)' to cached circular avatar image descriptors.")

(defvar chirp-media--thumbnail-cache (make-hash-table :test #'equal)
  "Map thumbnail cache keys to rendered SVG image descriptors.")

(defvar chirp-media--svg-ui-cache (make-hash-table :test #'equal)
  "Shared bounded cache for small UI SVGs (badges, placeholders, icons).")

(defvar chirp-media--pruned-cache-dir nil
  "Last `(DIRECTORY . TIMESTAMP)' scheduled for idle disk-cache pruning.")

(defun chirp-media-clear-memory-caches ()
  "Clear Chirp's in-memory image, dimension, and SVG caches."
  (chirp-cache-clear chirp-media--image-size-cache)
  (chirp-cache-clear chirp-media--avatar-cache)
  (chirp-cache-clear chirp-media--thumbnail-cache)
  (chirp-cache-clear chirp-media--svg-ui-cache))

(defun chirp-media-cached-svg (key builder)
  "Return cached SVG/UI object for KEY, invoking BUILDER on cache miss."
  (or (gethash key chirp-media--svg-ui-cache)
      (when-let* ((value (funcall builder)))
        (chirp-cache-put key value chirp-media--svg-ui-cache 128))))

(defun chirp-media--file-signature (file)
  "Return `(FILE MTIME SIZE)' for nonempty FILE, or nil."
  (when-let* (((stringp file))
              (attrs (file-attributes file))
              (size (file-attribute-size attrs))
              ((> size 0)))
    (list file (file-attribute-modification-time attrs) size)))

(defun chirp-media--file-dimensions (file)
  "Return cached `(WIDTH . HEIGHT)' in pixels for image FILE, or nil."
  (when-let* (((fboundp 'image-size))
              (sig (chirp-media--file-signature file)))
    (or (gethash sig chirp-media--image-size-cache)
        (when-let* ((image (ignore-errors (create-image file)))
                    (dims (ignore-errors (image-size image t))))
          (chirp-cache-put sig dims chirp-media--image-size-cache 512)))))

;;;###autoload
(defun chirp-media-prune-cache (&optional max-bytes)
  "Remove stale partial downloads and oldest files past MAX-BYTES.
Return the number of removed cache files."
  (interactive)
  (let* ((limit (or max-bytes chirp-media-cache-max-bytes))
         (now (float-time))
         (total 0)
         (removed 0)
         entries)
    (when (and (stringp chirp-cache-directory)
               (file-directory-p chirp-cache-directory)
               (not (file-symlink-p chirp-cache-directory)))
      (dolist (sub '("avatars" "media" "video-thumbnails"))
        (let ((dir (expand-file-name sub chirp-cache-directory)))
          (when (and (file-directory-p dir) (not (file-symlink-p dir)))
            (dolist (file (directory-files dir t "\\`[^.]"))
              (when-let* ((attrs (file-attributes file))
                          ((not (file-attribute-type attrs)))
                          (size (or (file-attribute-size attrs) 0))
                          (mtime (float-time (file-attribute-modification-time attrs))))
                (if (string-match-p "\\.part-" (file-name-nondirectory file))
                    (when (> (- now mtime) 3600)
                      (when (ignore-error file-error (delete-file file) t)
                        (cl-incf removed)))
                  (cl-incf total size)
                  (push (list mtime size file) entries)))))))
      (when (and (integerp limit) (>= limit 0) (> total limit))
        (setq entries (sort entries (lambda (a b) (< (car a) (car b)))))
        (while (and entries (> total limit))
          (pcase-let ((`(,_ ,size ,file) (pop entries)))
            (when (ignore-error file-error (delete-file file) t)
              (cl-incf removed)
              (cl-decf total size))))))
    (when (called-interactively-p 'interactive)
      (message "Pruned %d cached media file%s." removed (if (= removed 1) "" "s")))
    removed))

(defun chirp-media--maybe-schedule-prune ()
  "Schedule an idle disk-cache prune at most once per hour per cache directory."
  (when (and (not noninteractive)
             chirp-media-cache-max-bytes
             (stringp chirp-cache-directory))
    (let ((now (float-time)))
      (when (or (not (equal (car-safe chirp-media--pruned-cache-dir)
                            chirp-cache-directory))
                (> (- now (or (cdr-safe chirp-media--pruned-cache-dir) 0)) 3600))
        (setq chirp-media--pruned-cache-dir (cons chirp-cache-directory now))
        (run-with-idle-timer 15 nil #'chirp-media-prune-cache)))))

(defconst chirp-media--user-agent
  (concat "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) "
          "AppleWebKit/537.36 (KHTML, like Gecko) "
          "Chrome/135.0.0.0 Safari/537.36")
  "Browser User-Agent used when fetching media.")

(defconst chirp-media--known-extensions
  '("jpg" "jpeg" "png" "gif" "webp" "svg" "mp4" "mov" "webm" "m4v" "avif")
  "Recognized media file extensions accepted from remote URLs.")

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

(defun chirp-media--viewer-keymap (parent)
  "Return a fresh media viewer keymap inheriting from PARENT."
  (define-keymap :parent parent
    "n" #'chirp-media-next
    "p" #'chirp-media-previous
    "c" #'chirp-media-copy-image
    "w" #'chirp-media-copy-image
    "D" #'chirp-media-download-at-point
    "v" #'chirp-media-play
    "o" #'chirp-media-browse
    "q" #'chirp-media-quit))

(defvar chirp-media-view-mode-map (chirp-media--viewer-keymap special-mode-map)
  "Keymap for `chirp-media-view-mode'.")

(define-derived-mode chirp-media-view-mode special-mode "Chirp-Media"
  "Major mode for large media in Chirp.")

(defvar chirp-media-image-mode-map (chirp-media--viewer-keymap image-mode-map)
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
      (and (not (bobp))
           (get-text-property (1- (point)) 'chirp-media-item))))

(defun chirp-media-index-at-point ()
  "Return the media index stored at point, or nil."
  (or (get-text-property (point) 'chirp-media-index)
      (and (not (bobp))
           (get-text-property (1- (point)) 'chirp-media-index))))

(defun chirp-media-list-at-point ()
  "Return the media list stored at point, or nil."
  (or (get-text-property (point) 'chirp-media-list)
      (and (not (bobp))
           (get-text-property (1- (point)) 'chirp-media-list))))

(defun chirp-media--cache-subdir (kind)
  "Return the cache subdirectory for KIND."
  (let ((dir (expand-file-name kind chirp-cache-directory)))
    (unless (file-directory-p dir)
      (make-directory dir t))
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
  (when-let* (((stringp path))
              (attrs (file-attributes path))
              (size (file-attribute-size attrs)))
    (> size 0)))

(defun chirp-media--image-type-from-header (file)
  "Return the image type symbol detected from FILE's header bytes, or nil."
  (when (and (stringp file) (file-readable-p file))
    (or (and (fboundp 'image-type-from-file-header)
             (ignore-errors (image-type-from-file-header file)))
        (condition-case nil
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally file nil 0 512)
              (let ((head (buffer-string)))
                (cond
                 ((string-prefix-p "\211PNG\r\n\032\n" head) 'png)
                 ((string-prefix-p "\377\330\377" head) 'jpeg)
                 ((or (string-prefix-p "GIF87a" head)
                      (string-prefix-p "GIF89a" head))
                  'gif)
                 ((and (>= (length head) 12)
                       (string-prefix-p "RIFF" head)
                       (equal (substring head 8 12) "WEBP"))
                  'webp)
                 ((string-match-p
                   "\\`[ \t\r\n]*\\(?:<\\?xml[^>]*\\?>[ \t\r\n]*\\)?\\(?:<!DOCTYPE[ \t\r\n]+svg[^>]*>[ \t\r\n]*\\)?<svg\\b"
                   head)
                  'svg))))
          (error nil)))))

(defun chirp-media--valid-downloaded-file-p (partial target)
  "Return non-nil when downloaded PARTIAL is valid for cache file TARGET."
  (and (chirp-media--nonempty-file-p partial)
       (let ((ext (downcase (or (file-name-extension target) ""))))
         (cond
          ((member ext '("jpg" "jpeg" "png" "gif" "webp"))
           (memq (chirp-media--image-type-from-header partial)
                 '(jpeg png gif webp)))
          ((equal ext "svg")
           (eq (chirp-media--image-type-from-header partial) 'svg))
          (t t)))))

(defun chirp-media--pbs-sized-url (url size-name &optional media-only)
  "Return URL with `pbs.twimg.com' `name=' set to SIZE-NAME when applicable.
When MEDIA-ONLY is non-nil, only rewrite `/media/' photo URLs."
  (let ((pattern (if media-only
                     "\\`https://pbs\\.twimg\\.com/media/"
                   "\\`https://pbs\\.twimg\\.com/")))
    (if (and (stringp url) (string-match-p pattern url))
        (if (string-match-p "[?&]name=" url)
            (replace-regexp-in-string
             "\\([?&]name=\\)[^&#]*"
             (concat "\\1" size-name)
             url t nil)
          (concat url (if (string-match-p "\\?" url) "&" "?")
                  "name=" size-name))
      url)))

(defun chirp-media--photo-thumbnail-url (url)
  "Return a lightweight thumbnail URL for timeline photos when possible."
  (chirp-media--pbs-sized-url url "small" t))

(defun chirp-media--cache-file (url kind fallback-ext)
  "Return a cache file path for URL of KIND using FALLBACK-EXT when needed."
  (expand-file-name
   (format "%s.%s"
           (secure-hash 'sha1 url)
           (chirp-media--url-extension url fallback-ext))
   (chirp-media--cache-subdir kind)))

(defvar chirp-media-missing-files :ignore
  "Dynamically bind to nil while drawing to collect missing preview paths.")

(defun chirp-media--cached-preview (path)
  "Return nonempty PATH, recording a cache miss for the entry being drawn."
  (if (chirp-media--nonempty-file-p path)
      path
    (unless (eq chirp-media-missing-files :ignore)
      (push path chirp-media-missing-files))
    nil))

(defun chirp-media-cached-file (url kind &optional fallback-ext)
  "Return the cached local file for URL of KIND, or nil when absent.

Use FALLBACK-EXT when URL has no recognizable extension."
  (when (and (stringp url)
             (not (string-empty-p url)))
    (chirp-media--cached-preview (chirp-media--cache-file url kind (or fallback-ext "bin")))))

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
    (dolist (callback callbacks)
      (when callback
        (chirp-media--dispatch-callback 'prefetch path callback success path)))))

(defun chirp-media--thumbnail-finish (path success)
  "Finish a background thumbnail extraction for PATH with SUCCESS."
  (let ((callbacks (prog1 (gethash path chirp-media--thumbnail-pending)
                     (remhash path chirp-media--thumbnail-pending))))
    (setq chirp-media--thumbnail-active (max 0 (1- chirp-media--thumbnail-active)))
    (dolist (callback callbacks)
      (when callback
        (chirp-media--dispatch-callback 'thumbnail path callback success path)))
    (chirp-media--start-next-thumbnail)))

(defun chirp-media--start-next-thumbnail ()
  "Start queued thumbnail jobs while capacity is available."
  (while (and chirp-media--thumbnail-queue
              (< chirp-media--thumbnail-active chirp-media-thumbnail-concurrency))
    (let* ((job (pop chirp-media--thumbnail-queue))
           (thumbnail-file (plist-get job :path))
           (process-buffer (generate-new-buffer " *chirp-thumb*")))
      (setq chirp-media--thumbnail-active (1+ chirp-media--thumbnail-active))
      (condition-case err
          (make-process
           :name "chirp-thumb"
           :buffer process-buffer
           :command (plist-get job :command)
           :noquery t
           :sentinel (chirp-media--thumbnail-sentinel thumbnail-file))
        (error
         (when (buffer-live-p process-buffer)
           (kill-buffer process-buffer))
         (display-warning 'chirp-media (error-message-string err) :warning)
         (chirp-media--thumbnail-finish thumbnail-file nil))))))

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

(defun chirp-media--publish-prefetch (job success)
  "Publish JOB's temporary file on SUCCESS and notify its subscribers."
  (pcase-let ((`(,_ ,path ,partial) job))
    (setq success (and success (chirp-media--valid-downloaded-file-p partial path)
                       (condition-case err
                           (progn (rename-file partial path t) t)
                         (file-error
                          (display-warning 'chirp-media (error-message-string err))
                          nil))))
    (unless success (ignore-errors (delete-file partial)))
    (chirp-media--prefetch-finish path success)))

(defun chirp-media--prepare-prefetch (job)
  "Allocate a temporary file for JOB when dispatched, including on a retry."
  (pcase-let ((`(,_ ,path ,partial) job))
    (condition-case err
        (progn
          (unless partial (setf (nth 2 job) (make-temp-file (concat path ".part-"))))
          job)
      (file-error
       (display-warning 'chirp-media (error-message-string err))
       (chirp-media--prefetch-finish path nil)
       nil))))

(defun chirp-media--start-next-prefetch ()
  "Download queued previews, sharing curl's connection pool within a batch."
  (if (not (stringp chirp-media-prefetch-command))
      (while chirp-media--prefetch-queue
        (let ((job (pop chirp-media--prefetch-queue)))
          (when (nth 2 job)
            (ignore-error file-error (delete-file (nth 2 job))))
          (chirp-media--prefetch-finish (nth 1 job) nil)))
    (while (and chirp-media--prefetch-queue
                (< chirp-media--prefetch-active chirp-media-prefetch-concurrency))
      (let* ((command chirp-media-prefetch-command)
             (free (- chirp-media-prefetch-concurrency chirp-media--prefetch-active))
             ;; A requeued job already owns a temporary file.  Retry it alone.
             (limit (if (or (nth 2 (car chirp-media--prefetch-queue))
                            (equal command chirp-media--single-transfer-command))
                        1 (min 16 (* 4 free))))
             (jobs (vconcat (cl-loop repeat limit while chirp-media--prefetch-queue
                                     for job = (chirp-media--prepare-prefetch
                                                (pop chirp-media--prefetch-queue))
                                     when job collect job)))
             (slots (min free (length jobs))))
        (when (> slots 0)
          (cl-incf chirp-media--prefetch-active slots)
          (chirp-media--download-batch command jobs slots))))))

(defun chirp-media--transfer-status (jobs line)
  "Publish a finished transfer in JOBS from curl's status LINE."
  (when (string-match "\\`\\([0-9]+\\) \\([0-9]+\\)\r?\\'" line)
    (let* ((index (string-to-number (match-string 1 line)))
           (ok (equal (match-string 2 line) "0"))
           (job (and (< index (length jobs)) (aref jobs index))))
      (when job
        (aset jobs index nil)
        (chirp-media--publish-prefetch job ok)))))

(defun chirp-media--download-batch (command jobs slots)
  "Run curl COMMAND for JOBS using SLOTS simultaneous transfers."
  (let ((batch (> (length jobs) 1))
        (tail "")
        unsupported)
    (condition-case err
        (make-process
         :name "chirp-prefetch" :connection-type 'pipe :noquery t
         :command
         (append (list command "-Lfsg" "--max-time" "30" "-A" chirp-media--user-agent
                       "--proto" "=http,https" "--proto-redir" "=http,https")
                 (when batch
                   ;; stderr streams each status even when stdout is buffered.
                   (list "--parallel" "--no-fail-early" "--parallel-max"
                         (number-to-string slots)
                         "--write-out" "%{stderr}%{urlnum} %{exitcode}\\n"))
                 (cl-loop for (url _path partial) across jobs
                          append (list "-o" partial "--url" url)))
         :filter
         (lambda (_process chunk)
           (setq tail (concat tail chunk))
           (while (string-match "\n" tail)
             (let ((line (substring tail 0 (match-beginning 0))))
               (setq tail (substring tail (match-end 0)))
               (if (string-match-p
                    (concat "unknown .*variable.*\\(?:exitcode\\|urlnum\\|stderr\\)"
                            "\\|--\\(?:parallel\\|no-fail-early\\).*unknown"
                            "\\|option --\\(?:parallel\\|no-fail-early\\): is unknown")
                    line)
                   (setq unsupported t)
                 (chirp-media--transfer-status jobs line))))
           ;; Once curl has fewer transfers left than slots, another batch can
           ;; use the spare capacity while a slow transfer is still running.
           (let ((needed (min slots (seq-count #'identity jobs))))
             (when (< needed slots)
               (cl-decf chirp-media--prefetch-active (- slots needed))
               (setq slots needed)
               (chirp-media--start-next-prefetch))))
         :sentinel
         (lambda (process _event)
           (when (memq (process-status process) '(exit signal))
             (let ((remaining (delq nil (append jobs nil))))
               (cond
                ((and batch remaining (eq (process-status process) 'exit))
                 (when (or unsupported
                           (and (= (process-exit-status process) 2)
                                (= (length remaining) (length jobs))))
                   (setq chirp-media--single-transfer-command command))
                 (setq chirp-media--prefetch-queue
                       (nconc remaining chirp-media--prefetch-queue)))
                (t (dolist (job remaining)
                     (chirp-media--publish-prefetch
                      job (and (not batch) (zerop (process-exit-status process))))))))
             (cl-decf chirp-media--prefetch-active slots)
             (chirp-media--start-next-prefetch))))
      (file-error
       (if batch
           ;; A group of valid URLs can exceed the OS process argument limit.
           (setq chirp-media--prefetch-queue
                 (nconc (append jobs nil) chirp-media--prefetch-queue))
         (display-warning 'chirp-media (error-message-string err))
         (chirp-media--publish-prefetch (aref jobs 0) nil))
       (cl-decf chirp-media--prefetch-active slots)))))

(defun chirp-media-prefetch-file (url kind &optional fallback-ext callback)
  "Prefetch URL of KIND and run CALLBACK when newly available.

Use FALLBACK-EXT when URL has no recognizable extension."
  (when (and (chirp-media--prefetch-enabled-p)
             (stringp url)
             (string-match-p "\\`https?://" url))
    (chirp-media--maybe-schedule-prune)
    (let ((path (chirp-media--cache-file url kind (or fallback-ext "bin"))))
      (cond
       ((chirp-media--nonempty-file-p path)
        path)
       ((gethash path chirp-media--prefetch-pending)
        (chirp-media--add-pending-callback
         path callback chirp-media--prefetch-pending)
        path)
       (t
        (let ((job (list url path nil)))
          (chirp-media--add-pending-callback
           path callback chirp-media--prefetch-pending)
          (unless chirp-media--prefetch-queue
            (run-at-time 0 nil #'chirp-media--start-next-prefetch))
          (setq chirp-media--prefetch-queue
                (nconc chirp-media--prefetch-queue (list job))))
        path)))))

(defun chirp-media--prefetch-callback (buffer)
  "Return a callback that requests a rerender of BUFFER after media arrives."
  (when (buffer-live-p buffer)
    (lambda (success path)
      (when (and success (buffer-live-p buffer))
        (with-current-buffer buffer
          (chirp-request-rerender buffer nil (and chirp-media-render-from-cache-only path)))))))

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
          (ignore-error file-error (delete-file thumbnail-file)))
        (when (buffer-live-p (process-buffer process))
          (kill-buffer (process-buffer process)))
        (chirp-media--thumbnail-finish thumbnail-file ok)))))

(defun chirp-media--thumbnail-args (input output)
  "Return ffmpeg arguments to extract one frame from INPUT into OUTPUT."
  (append (list "-y" "-loglevel" "error")
          (when (string-match-p "\\`https?://" input)
            '("-protocol_whitelist" "http,https,tcp,tls,crypto"
              "-rw_timeout" "15000000"))
          (list "-ss" (number-to-string chirp-video-thumbnail-offset)
                "-i" input "-frames:v" "1" output)))

(defun chirp-media--prefetch-video-thumbnail-from-file (media video-file buffer)
  "Extract a thumbnail for MEDIA from VIDEO-FILE and rerender BUFFER on success."
  (let* ((thumbnail-file (chirp-media--video-thumbnail-file media))
         (callback (chirp-media--prefetch-callback buffer)))
    (when (and chirp-video-thumbnail-command
               (file-exists-p video-file))
      (chirp-media--queue-thumbnail-extraction
       thumbnail-file
       (cons chirp-video-thumbnail-command (chirp-media--thumbnail-args video-file thumbnail-file))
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
               (string-match-p "\\`https?://" url))
      (chirp-media--queue-thumbnail-extraction
       thumbnail-file
       (cons chirp-video-thumbnail-command (chirp-media--thumbnail-args url thumbnail-file))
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
       (lambda (success path)
         (if success
             (when-let* ((callback (chirp-media--prefetch-callback buffer)))
               (funcall callback t path))
           (or (chirp-media--prefetch-video-thumbnail-from-url media buffer download-fallback)
               (funcall download-fallback))))))
     ((chirp-media--prefetch-video-thumbnail-from-url media buffer download-fallback))
     (t
      (funcall download-fallback)))))

(defun chirp-media-prefetch-media (media buffer)
  "Prefetch list-view MEDIA for BUFFER."
  (when-let* ((url (plist-get media :url))
              ((stringp url))
              ((not (string-empty-p url))))
    (cond
     ((string= (plist-get media :type) "photo")
      (chirp-media-prefetch-file (chirp-media--photo-thumbnail-url url)
                                 "media" "jpg"
                                 (chirp-media--prefetch-callback buffer)))
     ((chirp-media-video-like-p media)
      (chirp-media-prefetch-video-thumbnail media buffer)))))

(defun chirp-media-tweet-link-card (tweet)
  "Return the website card to display for TWEET."
  (and (> chirp-link-card-max-per-tweet 0)
       (not (plist-get tweet :media))
       (plist-get tweet :link-card)))

(defun chirp-media-prefetch-tweet (tweet buffer)
  "Prefetch list-view assets for TWEET in BUFFER."
  (when chirp-show-avatars
    (chirp-media-prefetch-avatar (plist-get tweet :author-avatar-url) buffer))
  (when chirp-show-tweet-media
    (dolist (media (plist-get tweet :media))
      (chirp-media-prefetch-media media buffer))
    (when-let* ((cover (plist-get tweet :article-cover-url)))
      (chirp-media-prefetch-file cover "media" "jpg" (chirp-media--prefetch-callback buffer)))
    (when-let* ((image (plist-get (chirp-media-tweet-link-card tweet) :image-url)))
      (chirp-media-prefetch-file image "media" "jpg"
                                 (chirp-media--prefetch-callback buffer))))
  (when-let* ((quoted (plist-get tweet :quoted-tweet)))
    (chirp-media-prefetch-tweet quoted buffer)))

(defun chirp-media-prefetch-article-body (tweet buffer)
  "Load the inline images of TWEET when its full article is shown in BUFFER."
  (when (and (chirp-tweet-article-body tweet) chirp-show-tweet-media (chirp-media--prefetch-enabled-p))
    (dolist (image (chirp-tweet-article-images tweet))
      (chirp-media-prefetch-media image buffer))))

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
             (display-images-p)
             (fboundp 'image-size))
    (condition-case nil
        (let ((image (create-image file nil nil :scale 1.0)))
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
  (pcase (chirp-media--image-type-from-header file)
    ('jpeg "image/jpeg")
    ('png "image/png")
    ('gif "image/gif")
    ('webp "image/webp")
    ('svg "image/svg+xml")
    (_ (or (chirp-extension-mime (file-name-extension file))
           "image/png"))))

(defun chirp-media--circular-avatar-image (file size)
  "Return FILE rendered as a circular avatar of SIZE pixels."
  (when (and file (display-images-p) (image-type-available-p 'svg))
    (let* ((sig (chirp-media--file-signature file))
           (key (and sig (cons size sig))))
      (or (and key (gethash key chirp-media--avatar-cache))
          (condition-case nil
              (let* ((svg (svg-create size size))
                     (radius (/ size 2.0))
                     (clip (svg-clip-path svg :id "avatar-clip")))
                (svg-circle clip radius radius radius)
                (svg-embed svg file (chirp-media--mime-type file) nil
                           :x 0 :y 0 :width size :height size
                           :preserveAspectRatio "xMidYMid slice"
                           :clip-path "url(#avatar-clip)")
                (let ((desc (svg-image svg :scale 1.0 :ascent 'center)))
                  (if key
                      (chirp-cache-put key desc chirp-media--avatar-cache 256)
                    desc)))
            (error nil))))))

(defun chirp-media--rounded-thumbnail-svg (file target-width target-height &optional article)
  "Embed FILE at TARGET-WIDTH by TARGET-HEIGHT with rounded corners.
For an ARTICLE cover, badge the lower left corner when it fits."
  (let* ((svg (svg-create target-width target-height))
         (radius (min 6.0 (/ (min target-width target-height) 4.0)))
         (dark-p (eq (frame-parameter nil 'background-mode) 'dark))
         (stroke (if dark-p "rgba(255,255,255,0.14)" "rgba(0,0,0,0.12)"))
         (clip (svg-clip-path svg :id "thumb-clip")))
    (svg-rectangle clip 0 0 target-width target-height :rx radius :ry radius)
    (svg-embed svg file (chirp-media--mime-type file) nil
               :x 0 :y 0 :width target-width :height target-height
               :preserveAspectRatio "xMidYMid slice" :clip-path "url(#thumb-clip)")
    (when (and article (>= target-width 90) (>= target-height 32))
      (svg-rectangle svg 10 (- target-height 30) 66 21 :rx 4 :ry 4
                     :fill "black" :fill-opacity 0.65)
      (svg-text svg "X Article" :x 17 :y (- target-height 15)
                :fill "white" :font-family "sans-serif" :font-size 13))
    (svg-rectangle svg 0.5 0.5 (max 1 (1- target-width)) (max 1 (1- target-height))
                   :rx radius :ry radius :fill "none" :stroke stroke :stroke-width 1)
    svg))

(defun chirp-media--draw-play-button (svg width height fill stroke)
  "Draw a play button on SVG of WIDTH by HEIGHT, using FILL and STROKE."
  (let* ((cx (/ width 2.0)) (cy (/ height 2.0))
         (radius (max 10.0 (/ (min width height) 6.0)))
         (left (- cx (* radius 0.35)))
         (offset (* radius 0.55)))
    (svg-circle svg cx cy radius :fill fill :stroke stroke :stroke-width 1.5)
    (svg-polygon svg (list (cons left (- cy offset)) (cons left (+ cy offset))
                           (cons (+ cx offset) cy)) :fill "white")))

(defun chirp-media--draw-video-duration (svg width height duration-ms)
  "Draw DURATION-MS in the lower left of SVG of size WIDTH by HEIGHT."
  (when (and (integerp duration-ms) (> duration-ms 0))
    (let* ((seconds (/ duration-ms 1000))
           (label (if (< seconds 3600)
                      (format "%d:%02d" (/ seconds 60) (% seconds 60))
                    (format "%d:%02d:%02d" (/ seconds 3600)
                            (% (/ seconds 60) 60) (% seconds 60))))
           (em-width (* 0.62 (length label)))
           (size (min 12 (floor (- width 12) em-width) (- height 10))))
      (when (>= size 8)
        (svg-rectangle svg 4 (- height size 8) (+ 6 (ceiling (* em-width size))) (+ size 4)
                       :rx 3 :fill "black" :fill-opacity 0.75)
        (svg-text svg label :x 7 :y (- height 7) :fill "white"
                  :font-family "monospace" :font-size size)))))

(defun chirp-media--thumbnail-svg-image (file media cover-size)
  "Render FILE as a rounded thumbnail for MEDIA, or nil if unavailable.
COVER-SIZE gives the exact dimensions of an article cover."
  (when (and (display-images-p) (image-type-available-p 'svg))
    (condition-case nil
        (let* ((video (chirp-media-video-like-p media))
               (meta-w (plist-get media :width))
               (meta-h (plist-get media :height))
               (size (cond
                      (cover-size)
                      ((and (integerp meta-w) (> meta-w 0)
                            (integerp meta-h) (> meta-h 0))
                       (chirp-media--thumbnail-dimensions
                        meta-w meta-h chirp-media-thumbnail-size))
                      ((when-let* ((dims (chirp-media--file-dimensions file)))
                         (chirp-media--thumbnail-dimensions
                          (car dims) (cdr dims) chirp-media-thumbnail-size)))
                      ;; SVG can still embed a video poster Emacs cannot size.
                      (video (cons chirp-media-thumbnail-size chirp-media-thumbnail-size)))))
          (when size
            (pcase-let* ((`(,w . ,h) size)
                         (dark-p (eq (frame-parameter nil 'background-mode) 'dark))
                         (duration (and video (plist-get media :duration-ms)))
                         (sig (chirp-media--file-signature file))
                         (key (and sig (list sig w h dark-p video duration (and cover-size t)))))
              (or (and key (gethash key chirp-media--thumbnail-cache))
                  (let* ((svg (chirp-media--rounded-thumbnail-svg file w h cover-size)))
                    (when video
                      (chirp-media--draw-play-button svg w h "rgba(0,0,0,0.5)" "rgba(255,255,255,0.85)")
                      (chirp-media--draw-video-duration svg w h duration))
                    (let ((desc (svg-image svg :scale 1.0 :ascent 'center :width w :height h)))
                      (if key
                          (chirp-cache-put key desc chirp-media--thumbnail-cache 128)
                        desc)))))))
      (error nil))))

(defun chirp-media-thumbnail-placeholder-image (media)
  "Return a stable thumbnail placeholder image for MEDIA, or nil."
  (when (and (chirp-media-video-like-p media)
             (display-images-p)
             (image-type-available-p 'svg))
    (let* ((size chirp-media-thumbnail-size)
           (dark-p (eq (frame-parameter nil 'background-mode) 'dark))
           (type (plist-get media :type))
           (duration (plist-get media :duration-ms)))
      (chirp-media-cached-svg
       (list 'video-placeholder size dark-p type duration)
       (lambda ()
         (condition-case nil
             (let* ((svg (svg-create size size))
                    (bg (if dark-p "#27303a" "#dfe6ec"))
                    (bg-accent (if dark-p "#313b46" "#e8eef3"))
                    (stroke (if dark-p "#4d5966" "#bcc7d1")))
               (svg-rectangle svg 0 0 size size :rx 10 :ry 10
                              :fill bg :stroke stroke :stroke-width 1)
               (svg-rectangle svg 0 (* size 0.58) size (* size 0.42)
                              :rx 10 :ry 10 :fill bg-accent)
               (chirp-media--draw-play-button svg size size
                                              "rgba(0,0,0,0.45)" "rgba(255,255,255,0.82)")
               (chirp-media--draw-video-duration svg size size duration)
               (when (equal type "animated_gif")
                 (svg-text svg
                           "GIF"
                           :x (* size 0.5)
                           :y (- size 12)
                           :text-anchor "middle"
                           :font-size "12"
                           :font-family "monospace"
                           :font-weight "700"
                           :fill (if dark-p "#d9e2ea" "#52606d")))
               (svg-image svg :scale 1.0 :ascent 'center :width size :height size))
           (error nil)))))))

(defun chirp-media-overflow-badge-image (count width height)
  "Return a `+COUNT' overflow card SVG of WIDTH by HEIGHT pixels, or nil."
  (when (and (> count 0)
             (display-images-p)
             (image-type-available-p 'svg))
    (let* ((w (max 1 width))
           (h (max 1 height))
           (dark-p (eq (frame-parameter nil 'background-mode) 'dark)))
      (chirp-media-cached-svg
       (list 'overflow-badge count w h dark-p)
       (lambda ()
         (condition-case nil
             (let* ((radius (min 6.0 (/ (min w h) 4.0)))
                    (bg (if dark-p "#27303a" "#e9eef3"))
                    (stroke (if dark-p "rgba(255,255,255,0.16)" "rgba(0,0,0,0.14)"))
                    (fg (if dark-p "#e6edf3" "#24292f"))
                    (font-size (max 11 (min 16 (round (/ (min w h) 3.0)))))
                    (svg (svg-create w h)))
               (svg-rectangle svg 0.5 0.5 (max 1 (1- w)) (max 1 (1- h))
                              :rx radius :ry radius :fill bg :stroke stroke :stroke-width 1)
               (svg-text svg
                         (format "+%d" count)
                         :x (/ w 2.0)
                         :y (+ (/ h 2.0) (* font-size 0.35))
                         :text-anchor "middle"
                         :font-size (number-to-string font-size)
                         :font-family "sans-serif"
                         :font-weight "600"
                         :fill fg)
               (svg-image svg :scale 1.0 :ascent 'center :width w :height h))
           (error nil)))))))

(defun chirp-media-avatar-image (url &optional size)
  "Return a small avatar image descriptor for URL at optional pixel SIZE."
  (let ((px (or size chirp-avatar-size)))
    (when-let* ((file (if chirp-media-render-from-cache-only
                          (chirp-media-cached-file url "avatars" "jpg")
                        (chirp-media-local-file url "avatars" "jpg"))))
      (or (chirp-media--circular-avatar-image file px)
          (chirp-media--scaled-image file px px)))))

(defun chirp-media-thumbnail-image (media &optional cover-size)
  "Return a thumbnail descriptor for MEDIA.
For an article cover, COVER-SIZE gives its displayed width and height."
  (let* ((photo (equal (plist-get media :type) "photo"))
         (url (plist-get media :url))
         (thumb-url (and photo (if cover-size url (chirp-media--photo-thumbnail-url url))))
         (file (cond
                (photo
                 (if chirp-media-render-from-cache-only
                     (or (chirp-media-cached-file thumb-url "media" "jpg")
                         (and (not (equal thumb-url url))
                              (chirp-media-cached-file url "media" "jpg")))
                   (chirp-media-local-file thumb-url "media" "jpg")))
                ((chirp-media-video-like-p media)
                 (if chirp-media-render-from-cache-only (chirp-media--cached-video-preview-file media)
                   (chirp-media-video-thumbnail-file media))))))
    (when file
      (let ((article-size (and photo cover-size)))
        (or (chirp-media--thumbnail-svg-image file media article-size)
            (chirp-media--scaled-image
             file (or (car article-size)
                      (max 1 (round (* chirp-media-thumbnail-size chirp-media--thumbnail-max-aspect))))
             (or (cdr article-size) chirp-media-thumbnail-size)))))))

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
     (chirp-media--pbs-sized-url (plist-get media :url) "orig"))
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

(defun chirp-media--download-sentinel (target partial)
  "Return a process sentinel that publishes PARTIAL into TARGET."
  (lambda (process _event)
    (when (memq (process-status process) '(exit signal))
      (let ((ok (and (zerop (process-exit-status process))
                     (chirp-media--nonempty-file-p partial)
                     (condition-case nil
                         (progn (rename-file partial target t) t)
                       (file-error nil)))))
        (unless ok
          (ignore-error file-error (delete-file partial)))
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

(defconst chirp-media--windows-copy-image-script
  "$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.Windows.Forms
Add-Type -AssemblyName System.Drawing
$img = [System.Drawing.Image]::FromFile($env:CHIRP_IMAGE_FILE)
try { [System.Windows.Forms.Clipboard]::SetImage($img) }
finally { $img.Dispose() }"
  "PowerShell script used on Windows to copy an image file to the clipboard.")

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
     ((eq system-type 'windows-nt)
      (unless (setq program (executable-find "powershell.exe"))
        (user-error "No supported image clipboard tool found (requires powershell.exe)"))
      (let* ((process-environment
              (cons (concat "CHIRP_IMAGE_FILE=" expanded)
                    process-environment))
             (status (call-process program nil nil nil
                                   "-NoProfile" "-NonInteractive" "-STA"
                                   "-Command" chirp-media--windows-copy-image-script)))
        (unless (and (numberp status) (zerop status))
          (user-error "Failed to copy image to Windows clipboard"))))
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
      (user-error "No supported image clipboard tool found (requires macOS, Windows PowerShell, wl-copy, or xclip)")))))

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
                 (string-match-p "\\`https?://" url))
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
      (let ((buffer (generate-new-buffer " *chirp-download*"))
            (partial (make-temp-file (concat target ".part-"))))
        (condition-case err
            (progn
              (make-process
               :name "chirp-download"
               :buffer buffer
               :command (list chirp-media-prefetch-command
                              "-L" "-f" "-sS"
                              "--proto" "=http,https"
                              "--proto-redir" "=http,https"
                              "-o" partial
                              "--url" url)
               :noquery t
               :sentinel (chirp-media--download-sentinel target partial))
              (message "Downloading %s..." (file-name-nondirectory target)))
          (error
           (when (buffer-live-p buffer)
             (kill-buffer buffer))
           (ignore-error file-error (delete-file partial))
           (user-error "Download failed: %s" (error-message-string err))))))
     (t
      (let ((partial (make-temp-file (concat target ".part-"))))
        (condition-case err
            (progn
              (url-copy-file url partial t)
              (rename-file partial target t)
              (message "Downloaded %s" (abbreviate-file-name target)))
          (error
           (ignore-error file-error (delete-file partial))
           (user-error "Download failed: %s" (error-message-string err)))))))))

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
            (url (chirp-media-playback-url media))
            ((and (stringp url) (string-match-p "\\`https?://" url))))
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
                                    (and mpv-p '("--"))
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
      (chirp-media--cached-preview (chirp-media--video-thumbnail-file media))))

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
    (let ((status (apply #'call-process chirp-video-thumbnail-command nil nil nil
                         (chirp-media--thumbnail-args video-file thumbnail-file))))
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
