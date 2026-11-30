;;; chirp-media-test.el --- Tests for Chirp media prefetch helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Code:

(require 'ert)
(require 'dom)
(require 'cl-lib)
(require 'chirp-core)
(require 'chirp-media)

(ert-deftest chirp-media-prefetch-video-thumbnail-tries-remote-extraction-without-preview ()
  "Video/GIF thumbnail prefetch should try remote extraction before full download."
  (let ((chirp-media-prefetch-video-fallback-download nil)
        (chirp-media-prefetch-video-remote-thumbnail t)
        remote-called
        download-called
        prefetch-called)
    (cl-letf (((symbol-function 'chirp-media--prefetch-video-thumbnail-from-url)
               (lambda (&rest _args)
                 (setq remote-called t)
                 t))
              ((symbol-function 'chirp-media--prefetch-video-thumbnail-via-download)
               (lambda (&rest _args)
                 (setq download-called t)))
              ((symbol-function 'chirp-media-prefetch-file)
               (lambda (&rest _args)
                 (setq prefetch-called t))))
      (chirp-media-prefetch-video-thumbnail
       '(:type "animated_gif" :url "https://example.com/anim.mp4")
       (current-buffer)))
    (should remote-called)
    (should-not download-called)
    (should-not prefetch-called)))

(ert-deftest chirp-media-prefetch-video-thumbnail-falls-back-to-download-after-remote-failure ()
  "Full download fallback should run only after remote extraction fails."
  (let ((chirp-media-prefetch-video-fallback-download t)
        (chirp-media-prefetch-video-remote-thumbnail t)
        download-called)
    (cl-letf (((symbol-function 'chirp-media--prefetch-video-thumbnail-from-url)
               (lambda (_media _buffer fallback)
                 (funcall fallback)
                 t))
              ((symbol-function 'chirp-media--prefetch-video-thumbnail-via-download)
               (lambda (&rest _args)
                 (setq download-called t))))
      (chirp-media-prefetch-video-thumbnail
       '(:type "video" :url "https://example.com/video.mp4")
       (current-buffer)))
    (should download-called)))

(ert-deftest chirp-media-prefetch-video-thumbnail-prefers-preview-url ()
  "Video thumbnail prefetch should use preview images when available."
  (let ((chirp-media-prefetch-video-fallback-download nil)
        captured)
    (cl-letf (((symbol-function 'chirp-media-prefetch-file)
               (lambda (url kind ext callback)
                 (setq captured (list url kind ext (functionp callback)))))
              ((symbol-function 'chirp-media--prefetch-video-thumbnail-via-download)
               (lambda (&rest _args)
                 (ert-fail "unexpected full download fallback"))))
      (chirp-media-prefetch-video-thumbnail
       '(:type "video"
         :url "https://example.com/video.mp4"
         :preview-url "https://example.com/preview.jpg")
       (current-buffer)))
    (should (equal captured
                   '("https://example.com/preview.jpg" "video-thumbnails" "jpg" t)))))

(ert-deftest chirp-media-queue-thumbnail-extraction-skips-callback-when-cached ()
  "Existing thumbnails should not retrigger render callbacks.

Timeline rendering calls prefetch after every draw.  If cached video thumbnails
invoke callbacks synchronously, each draw schedules another timer-driven full
rerender and creates a CPU loop."
  (let ((thumbnail-file (make-temp-file "chirp-thumb-" nil ".jpg"))
        callback-called)
    (unwind-protect
        (progn
          (should (equal (chirp-media--queue-thumbnail-extraction
                          thumbnail-file
                          '("ffmpeg")
                          (lambda (&rest _args)
                            (setq callback-called t)))
                         thumbnail-file))
          (should-not callback-called))
      (when (file-exists-p thumbnail-file)
        (delete-file thumbnail-file)))))

(ert-deftest chirp-media-prefetch-publishes-successful-files-around-a-failure ()
  "Subscribe twice to one download and finish the batch around a missing file."
  (skip-unless (executable-find "curl"))
  (let* ((chirp-cache-directory (make-temp-file "chirp-prefetch-" t))
         (process-environment (copy-sequence process-environment))
         (chirp-media-prefetch-concurrency 1)
         (chirp-media--single-transfer-command nil)
         (chirp-media-prefetch-command (executable-find "curl"))
         (chirp-media--prefetch-queue nil)
         (chirp-media--prefetch-active 0)
         (chirp-media--prefetch-pending (make-hash-table :test #'equal))
         results)
    (setenv "CURL_HOME" chirp-cache-directory)
    (write-region "fail-early\n" nil (expand-file-name ".curlrc" chirp-cache-directory)
                  nil 'silent)
    (unwind-protect
        (cl-letf (((symbol-function 'display-images-p) (lambda () t)))
          (dolist (name '("first" "missing" "first" "last"))
            (let ((source (expand-file-name name chirp-cache-directory)))
              (unless (equal name "missing")
                (write-region name nil source nil 'silent))
              (chirp-media-prefetch-file
               (browse-url-file-url source) "media" "bin"
               (lambda (ok path)
                 (push (if ok (with-temp-buffer
                                (insert-file-contents path) (buffer-string))
                         'missing)
                       results)))))
          (let ((deadline (+ (float-time) 5)))
            (while (and (< (length results) 4) (< (float-time) deadline))
              (accept-process-output nil 0.02)))
          (should (= (length results) 4))
          (should (= (cl-count "first" results :test #'equal) 2))
          (should (member "last" results))
          (should (memq 'missing results))
          (should-not (directory-files-recursively chirp-cache-directory "\\.part-")))
      (delete-directory chirp-cache-directory t))))

(ert-deftest chirp-media-prefetch-retries-a-batch-that-cannot-start ()
  "Recover individual downloads and keep batching available for the next page."
  (skip-unless (executable-find "curl"))
  (let* ((chirp-cache-directory (make-temp-file "chirp-retry-" t))
         (chirp-media-prefetch-command (executable-find "curl"))
         (chirp-media--single-transfer-command nil)
         (chirp-media--prefetch-queue nil)
         (chirp-media--prefetch-active 0)
         (chirp-media--prefetch-pending (make-hash-table :test #'equal))
         (start (symbol-function 'make-process))
         (batches 0)
         results)
    (unwind-protect
        (cl-letf (((symbol-function 'display-images-p) (lambda () t))
                  ((symbol-function 'make-process)
                   (lambda (&rest args)
                     (when (and (member "--parallel" (plist-get args :command))
                                (= (cl-incf batches) 1))
                       (signal 'file-error '("Argument list too long")))
                     (apply start args))))
          (dotimes (page 2)
            (dotimes (i 2)
              (let ((file (expand-file-name (format "%d-%d" page i)
                                            chirp-cache-directory)))
                (write-region "preview" nil file nil 'silent)
                (chirp-media-prefetch-file (browse-url-file-url file) "media" "bin"
                                           (lambda (ok _path) (push ok results)))))
            (let ((deadline (+ (float-time) 5)))
              (while (and (or chirp-media--prefetch-queue
                              (> chirp-media--prefetch-active 0))
                          (< (float-time) deadline))
                (accept-process-output nil 0.02))))
          (should (equal results '(t t t t)))
          (should (= batches 2))
          (should-not (directory-files-recursively chirp-cache-directory "\\.part-")))
      (delete-directory chirp-cache-directory t))))

(ert-deftest chirp-media-prefetch-starts-next-batch-before-slow-transfer-finishes ()
  "A pending transfer must not hold all slots once its peers finish."
  (let ((chirp-cache-directory (make-temp-file "chirp-batch-" t))
        (chirp-media-prefetch-command "curl")
        (chirp-media-prefetch-concurrency 2)
        (chirp-media--single-transfer-command nil)
        (chirp-media--prefetch-queue nil)
        (chirp-media--prefetch-active 0)
        (chirp-media--prefetch-pending (make-hash-table :test #'equal))
        filters)
    (unwind-protect
        (cl-letf (((symbol-function 'display-images-p) (lambda () t))
                  ((symbol-function 'make-process)
                   (lambda (&rest args) (push (plist-get args :filter) filters))))
          (dotimes (i 2)
            (chirp-media-prefetch-file (format "https://example.org/%d" i) "media"))
          (should-not (directory-files-recursively chirp-cache-directory "\\.part-"))
          (sit-for 0.01)
          (should (= (length filters) 1))
          (let ((filter (car filters)))
            (chirp-media-prefetch-file "https://example.org/next" "media")
            (sit-for 0.01)
            (should (= (length filters) 1))
            (funcall filter nil "0 2")
            (funcall filter nil "2\r\n")
            (should (= (length filters) 2))))
      (delete-directory chirp-cache-directory t))))

(ert-deftest chirp-media-prefetch-callback-errors-do-not-block-other-subscribers ()
  "A failed media callback should warn and allow later callbacks to run."
  (let ((chirp-media--prefetch-pending (make-hash-table :test #'equal))
        (path "/tmp/chirp-prefetch-test.jpg")
        warning
        later-called)
    (puthash path
             (list (lambda (&rest _args)
                     (error "prefetch callback failed"))
                   (lambda (_success _path)
                     (setq later-called t)))
             chirp-media--prefetch-pending)
    (cl-letf (((symbol-function 'display-warning)
               (lambda (type message &rest _args)
                 (setq warning (list type message)))))
      (chirp-media--prefetch-finish path t))
    (should later-called)
    (should (eq (car warning) 'chirp-media))
    (should (string-match-p
             "prefetch callback failed for /tmp/chirp-prefetch-test.jpg"
             (cadr warning)))))

(ert-deftest chirp-media-prefetch-tweet-recurses-into-quoted-tweet ()
  "Quoted tweet media should also be prefetched."
  (let (avatars media-urls)
    (cl-letf (((symbol-function 'chirp-media-prefetch-avatar)
               (lambda (url _buffer)
                 (push url avatars)))
              ((symbol-function 'chirp-media-prefetch-media)
               (lambda (media _buffer)
                 (push (plist-get media :url) media-urls))))
      (chirp-media-prefetch-tweet
       '(:author-avatar-url "https://example.com/main-avatar.jpg"
         :media ((:type "photo" :url "https://example.com/main.jpg"))
         :quoted-tweet (:author-avatar-url "https://example.com/quoted-avatar.jpg"
                        :media ((:type "photo" :url "https://example.com/quoted.jpg"))))
       (current-buffer)))
    (should (equal avatars
                   '("https://example.com/quoted-avatar.jpg"
                     "https://example.com/main-avatar.jpg")))
    (should (equal media-urls
                   '("https://example.com/quoted.jpg"
                     "https://example.com/main.jpg")))))

(ert-deftest chirp-media-prefetch-tweet-skips-hidden-avatars-and-media ()
  "Hidden avatars/media should not be prefetched in the background."
  (let ((chirp-show-avatars nil)
        (chirp-show-tweet-media nil)
        avatars
        media-urls)
    (cl-letf (((symbol-function 'chirp-media-prefetch-avatar)
               (lambda (url _buffer)
                 (push url avatars)))
              ((symbol-function 'chirp-media-prefetch-media)
               (lambda (media _buffer)
                 (push (plist-get media :url) media-urls))))
      (chirp-media-prefetch-tweet
       '(:author-avatar-url "https://example.com/avatar.jpg"
         :media ((:type "photo" :url "https://example.com/main.jpg"))
         :article-text "Intro.\n\n![Cover](https://example.com/cover.jpg)"
         :quoted-tweet (:author-avatar-url "https://example.com/quoted-avatar.jpg"
                        :media ((:type "photo" :url "https://example.com/quoted.jpg"))))
       (current-buffer)))
    (should-not avatars)
    (should-not media-urls)))

(ert-deftest chirp-media-prefetches-only-displayed-media-and-card-images ()
  (let* ((image "https://pbs.twimg.com/card_img/1")
         (card (list :url "https://example.org/story" :image-url image))
         (tweet (list :urls '("https://bfdeals.here/" "https://vps.ding.one/")
                      :media '((:type "photo" :url "https://pbs.twimg.com/media/1"))
                      :article-cover-url "https://example.org/cover.jpg"
                      :article-text "![Diagram](https://example.org/body.jpg)"
                      :link-card card :quoted-tweet (list :link-card card)))
         (chirp-show-avatars nil)
         (chirp-show-tweet-media t)
         files)
    (cl-letf (((symbol-function 'chirp-media-prefetch-file)
               (lambda (url &rest _) (push url files))))
      (chirp-media-prefetch-tweet tweet (current-buffer))
      (should (equal (nreverse files)
                     (list "https://pbs.twimg.com/media/1" "https://example.org/cover.jpg" image)))
      (setq files nil)
      (cl-letf (((symbol-function 'chirp-media--prefetch-enabled-p) (lambda () t)))
        (chirp-media-prefetch-article-body tweet (current-buffer)))
      (should (equal files '("https://example.org/body.jpg")))
      (setq files nil)
      (let ((chirp-link-card-max-per-tweet 0))
        (chirp-media-prefetch-tweet (plist-get tweet :quoted-tweet) (current-buffer))
        (should-not files)))))

(ert-deftest chirp-media-mime-type-and-extension-handle-github-opengraph-pngs ()
  "Extensionless or dotted GitHub OG PNG URLs must use real PNG MIME and reject HTML."
  (should (equal (chirp-media--url-extension
                  "https://opengraph.githubassets.com/abc/owner/repo" "jpg")
                 "jpg"))
  (should (equal (chirp-media--url-extension
                  "https://opengraph.githubassets.com/abc/owner/diffs.el" "jpg")
                 "jpg"))
  (should (equal (chirp-media--url-extension
                  "https://pbs.twimg.com/media/abc?format=png&name=small" "jpg")
                 "png"))
  (let* ((dir (make-temp-file "chirp-og-mime-" t))
         (png-as-jpg (expand-file-name "github-og.jpg" dir))
         (html-as-jpg (expand-file-name "error.jpg" dir)))
    (unwind-protect
        (progn
          (with-temp-file png-as-jpg
            (set-buffer-multibyte nil)
            (insert (unibyte-string #x89 ?P ?N ?G 13 10 26 10 0 0 0 13)))
          (with-temp-file html-as-jpg
            (insert "<!DOCTYPE html><html><body>Rate limited</body></html>"))
          (should (equal (chirp-media--mime-type png-as-jpg) "image/png"))
          (should (chirp-media--valid-downloaded-file-p png-as-jpg png-as-jpg))
          (should-not (chirp-media--valid-downloaded-file-p html-as-jpg html-as-jpg)))
      (delete-directory dir t))))

(ert-deftest chirp-normalize-tweet-extracts-native-x-link-card ()
  "Native X GraphQL link cards should supply card metadata and image directly."
  (let* ((raw '(("rest_id" . "900")
                ("legacy" . (("full_text" . "Check this repo https://t.co/gh1")
                             ("entities" . (("urls" . ((("url" . "https://t.co/gh1")
                                                        ("expanded_url" . "https://github.com/owner/repo"))))))))
                ("card" . (("legacy" . (("name" . "summary_large_image")
                                        ("url" . "https://t.co/gh1")
                                        ("binding_values"
                                         . ((("key" . "title")
                                             ("value" . (("string_value" . "GitHub - owner/repo"))))
                                            (("key" . "description")
                                             ("value" . (("string_value" . "A great project"))))
                                            (("key" . "card_url")
                                             ("value" . (("string_value" . "https://t.co/gh1"))))
                                            (("key" . "summary_photo_image_large")
                                             ("value" . (("image_value" . (("url" . "https://pbs.twimg.com/card_img/123/thumb?format=png"))))))))))))))
         (tweet (chirp-normalize-tweet raw))
         (card (plist-get tweet :link-card))
         prefetched-images)
    (should (equal (plist-get card :url) "https://github.com/owner/repo"))
    (should (equal (plist-get card :title) "GitHub - owner/repo"))
    (should (equal (plist-get card :description) "A great project"))
    (should (equal (plist-get card :image-url)
                   "https://pbs.twimg.com/card_img/123/thumb?format=png"))
    (cl-letf (((symbol-function 'chirp-media-prefetch-avatar) #'ignore)
              ((symbol-function 'chirp-media-prefetch-file)
               (lambda (u _kind _ext cb)
                 (push (cons u (functionp cb)) prefetched-images))))
      (chirp-media-prefetch-tweet tweet (current-buffer)))
    (should (equal prefetched-images
                   '(("https://pbs.twimg.com/card_img/123/thumb?format=png" . t))))))

(ert-deftest chirp-media-thumbnail-dimensions-unify-height-and-clamp-extremes ()
  "Thumbnails should share a uniform height while preserving normal aspect ratios."
  ;; Portrait mobile screenshot (9:19.5) and wide landscape (16:9) share 128px height.
  (should (equal (chirp-media--thumbnail-dimensions 540 1170 128)
                 '(59 . 128)))
  (should (equal (chirp-media--thumbnail-dimensions 921 1008 128)
                 '(117 . 128)))
  (should (equal (chirp-media--thumbnail-dimensions 1651 1079 128)
                 '(196 . 128)))
  (should (equal (chirp-media--thumbnail-dimensions 1200 675 128)
                 '(228 . 128)))
  ;; Extreme vertical strips and ultra-wide panoramas are clamped cleanly.
  (should (equal (chirp-media--thumbnail-dimensions 400 3200 128)
                 '(58 . 128)))
  (should (equal (chirp-media--thumbnail-dimensions 3000 300 128)
                 '(320 . 128))))

(defun chirp-test--thumbnail-dom (image)
  "Return the SVG tree of the thumbnail IMAGE."
  (with-temp-buffer
    (insert (image-property image :data))
    (libxml-parse-xml-region (point-min) (point-max))))

(ert-deftest chirp-media-thumbnails-reserve-duration-for-each-video ()
  "Each video keeps its own lower-left label before and after the cover loads."
  (let ((cover (make-temp-file "chirp-cover-" nil ".svg"
                               "<svg xmlns='http://www.w3.org/2000/svg' width='72' height='128'/>"))
        (chirp-media-render-from-cache-only t)
        (photo '(:type "photo" :url "photo.jpg")))
    (unwind-protect
        (cl-letf (((symbol-function 'display-images-p) (lambda () t))
                  ((symbol-function 'image-size) (lambda (&rest _) '(72 . 128)))
                  ((symbol-function 'chirp-media-cached-file) (lambda (&rest _) cover)))
          (dolist (case '((21501 "0:21") (23846 "0:23") (3723000 "1:02:03") (nil nil)))
            (let ((item (chirp-normalize-media-item
                         `((type . "video") (media_url_https . "cover.jpg")
                           (video_info . ((duration_millis . ,(car case))))))))
              (dolist (render '(chirp-media-thumbnail-image chirp-media-thumbnail-placeholder-image))
                (let* ((svg (chirp-test--thumbnail-dom (funcall render item)))
                       (label (car (dom-by-tag svg 'text))))
                  (should (dom-by-tag svg 'polygon))
                  (should (eq (not (null (dom-by-tag svg 'image)))
                              (eq render 'chirp-media-thumbnail-image)))
                  (should (equal (and label (string-trim (car (dom-children label)))) (cadr case)))
                  (when label
                    (should (< (string-to-number (dom-attr label 'x))
                               (/ (string-to-number (dom-attr svg 'width)) 2)))
                    (should (> (string-to-number (dom-attr label 'y))
                               (/ (string-to-number (dom-attr svg 'height)) 2))))))))
          (let ((svg (chirp-test--thumbnail-dom (chirp-media-thumbnail-image photo))))
            (should (dom-by-tag svg 'image))
            (should-not (dom-by-tag svg 'polygon)))
          (let ((svg (chirp-test--thumbnail-dom (chirp-media-thumbnail-image photo '(250 . 100)))))
            (should (equal (dom-attr svg 'width) "250"))
            (should (equal (dom-attr svg 'height) "100"))
            (should (equal (string-trim (car (dom-children (car (dom-by-tag svg 'text))))) "X Article")))
          (should-not (chirp-media-thumbnail-placeholder-image photo))
          (let* ((gif (chirp-media-thumbnail-placeholder-image '(:type "animated_gif")))
                 (label (car (dom-by-tag (chirp-test--thumbnail-dom gif) 'text))))
            (should (equal (string-trim (car (dom-children label))) "GIF"))))
      (delete-file cover))))

(ert-deftest chirp-media-overflow-badge-requires-hidden-items ()
  (cl-letf (((symbol-function 'display-images-p) (lambda () t)))
    (should (chirp-media-overflow-badge-image 2 48 128))
    (should-not (chirp-media-overflow-badge-image 0 48 128))))

(ert-deftest chirp-normalize-media-item-preserves-preview-and-variants ()
  "Structured media payloads should keep preview URLs and variant lists."
  (let* ((media
          (chirp-normalize-media-item
           '(("type" . "video")
             ("url" . "https://high.mp4")
             ("previewUrl" . "https://preview.jpg")
             ("altText" . "A demo video")
             ("variants"
              . ((("url" . "https://high.mp4")
                  ("bitrate" . 2176000))
                 (("url" . "https://low.mp4")
                  ("bitrate" . 832000))))))))
    (should (equal (plist-get media :preview-url) "https://preview.jpg"))
    (should (equal (plist-get media :alt) "A demo video"))
    (should (equal (mapcar (lambda (variant) (plist-get variant :url))
                           (plist-get media :variants))
                   '("https://high.mp4" "https://low.mp4")))))

(ert-deftest chirp-media-quit-restores-source-buffer-point ()
  "Closing media should restore point and scroll state in the source buffer."
  (let ((source (generate-new-buffer " *chirp-media-source*"))
        (viewer (generate-new-buffer " *chirp-media-viewer*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (with-current-buffer source
            (chirp-view-mode)
            (let ((inhibit-read-only t))
              (dotimes (index 80)
                (insert (format "line %02d\n" index))))
            (goto-char (point-min))
            (forward-line 40)
            (set-window-start (selected-window)
                              (save-excursion
                                (goto-char (point-min))
                                (forward-line 34)
                                (point)))
            (recenter 0))
          (let ((source-point (with-current-buffer source (point)))
                (source-window-state (chirp-capture-window-state source)))
            (cl-letf (((symbol-function 'chirp-media--render-image-buffer)
                       (lambda (buffer media-list index title)
                         (with-current-buffer buffer
                           (chirp-media-view-mode)
                           (setq-local chirp--media-list media-list)
                           (setq-local chirp--media-index index)
                           (setq-local chirp--media-title title)
                           (setq-local chirp--view-title title))
                         (chirp-display-buffer buffer))))
              (chirp-media-open
               '((:type "photo" :url "https://example.com/photo.jpg"))
               0
               "Media"
               viewer))
            (with-current-buffer viewer
              (chirp-media-quit))
            (should (eq (window-buffer (selected-window)) source))
            (with-current-buffer source
              (should (= (point) source-point)))
            (should (= (window-point (selected-window)) source-point))
            (should
             (= (window-start (selected-window))
                (with-current-buffer source
                  (chirp-point-position-from-anchor
                   (plist-get source-window-state :start-anchor)))))))
      (dolist (buffer (list source viewer))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest chirp-media-open-video-launches-player-with-pipe-connection ()
  "Opening video media should launch the external player without a PTY."
  (let ((chirp-video-player-command "/usr/bin/mpv")
        (chirp-video-playback-max-bitrate 2176000)
        (source (generate-new-buffer " *chirp-video-source*"))
        captured-command
        captured-connection-type
        captured-query-flag)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer source)
          (with-current-buffer source
            (chirp-view-mode))
          (cl-letf (((symbol-function 'make-process)
                     (lambda (&rest args)
                       (setq captured-command (plist-get args :command))
                       (setq captured-connection-type (plist-get args :connection-type))
                       'fake-process))
                    ((symbol-function 'set-process-query-on-exit-flag)
                     (lambda (_process flag)
                       (setq captured-query-flag flag))))
            (chirp-media-open
             '((:type "video"
                :url "https://example.com/high.mp4"
                :variants ((:url "https://example.com/high.mp4" :bitrate 4096000)
                           (:url "https://example.com/mid.mp4" :bitrate 2176000)
                           (:url "https://example.com/low.mp4" :bitrate 832000))))
             0
             "Media"))
          (should (equal captured-command
                         '("/usr/bin/mpv" "https://example.com/mid.mp4")))
          (should (eq captured-connection-type 'pipe))
          (should (eq captured-query-flag nil)))
      (dolist (buffer (list source))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest chirp-media-play-launches-configured-player ()
  "Media viewer playback should launch the configured external player on demand."
  (let ((chirp-video-player-command "/usr/bin/mpv")
        (chirp-video-playback-max-bitrate 2176000)
        captured-command
        captured-query-flag)
    (with-temp-buffer
      (chirp-media-view-mode)
      (setq-local chirp--media-list '((:type "animated_gif"
                                       :url "https://example.com/anim-high.mp4"
                                       :variants ((:url "https://example.com/anim-high.mp4" :bitrate 4096000)
                                                  (:url "https://example.com/anim-low.mp4" :bitrate 832000)))))
      (setq-local chirp--media-index 0)
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest args)
                   (setq captured-command (plist-get args :command))
                   'fake-process))
                ((symbol-function 'set-process-query-on-exit-flag)
                 (lambda (_process flag)
                   (setq captured-query-flag flag))))
        (chirp-media-play)))
    (should (equal captured-command
                   '("/usr/bin/mpv" "https://example.com/anim-low.mp4")))
    (should (eq captured-query-flag nil))))

(ert-deftest chirp-media-play-launches-mpv-with-configured-window-size ()
  "mpv playback should honor `chirp-video-player-window-size'."
  (let ((chirp-video-player-command "/usr/bin/mpv")
        (chirp-video-player-window-size '(1280 . 720))
        captured-command)
    (with-temp-buffer
      (chirp-media-view-mode)
      (setq-local chirp--media-list '((:type "video"
                                       :url "https://example.com/video.mp4")))
      (setq-local chirp--media-index 0)
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest args)
                   (setq captured-command (plist-get args :command))
                   'fake-process))
                ((symbol-function 'set-process-query-on-exit-flag)
                 (lambda (&rest _args)
                   nil)))
        (chirp-media-play)))
    (should (equal captured-command
                   '("/usr/bin/mpv" "--geometry=1280x720" "https://example.com/video.mp4")))))

(ert-deftest chirp-media-play-falls-back-to-browser-when-player-is-disabled ()
  "When no external player is configured, Chirp should browse the media URL."
  (let ((chirp-video-player-command nil)
        browsed-url)
    (with-temp-buffer
      (chirp-media-view-mode)
      (setq-local chirp--media-list '((:type "animated_gif"
                                       :url "https://example.com/anim.mp4")))
      (setq-local chirp--media-index 0)
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _args)
                   (setq browsed-url url))))
        (chirp-media-play)))
    (should (equal browsed-url "https://example.com/anim.mp4"))))

(ert-deftest chirp-media-download-url-prefers-original-photo-and-highest-video-variant ()
  "Downloads should prefer original photos and the highest bitrate video URL."
  (should
   (equal
    (chirp-media-download-url
     '(:type "photo"
       :url "https://pbs.twimg.com/media/abc123.jpg?name=small"))
    "https://pbs.twimg.com/media/abc123.jpg?name=orig"))
  (should
   (equal
    (chirp-media-download-url
     '(:type "video"
       :url "https://example.com/mid.mp4"
       :variants ((:url "https://example.com/low.mp4" :bitrate 832000)
                  (:url "https://example.com/high.mp4" :bitrate 4096000)
                  (:url "https://example.com/mid.mp4" :bitrate 2176000))))
    "https://example.com/high.mp4")))

(ert-deftest chirp-media-download-at-point-starts-async-download ()
  "Downloading media should prompt for a target path and spawn curl asynchronously."
  (let ((chirp-media-prefetch-command "/usr/bin/curl")
        (chirp-media-download-directory "~/Downloads/")
        captured-command
        start-message)
    (with-temp-buffer
      (chirp-media-view-mode)
      (setq-local chirp--media-list '((:type "video"
                                       :url "https://example.com/mid.mp4"
                                       :variants ((:url "https://example.com/high.mp4" :bitrate 4096000)))))
      (setq-local chirp--media-index 0)
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (&rest _args)
                   "/tmp/chirp-download.mp4"))
                ((symbol-function 'file-exists-p)
                 (lambda (_path)
                   nil))
                ((symbol-function 'make-directory) #'ignore)
                ((symbol-function 'make-process)
                 (lambda (&rest args)
                   (setq captured-command (plist-get args :command))
                   'fake-process))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq start-message (apply #'format format-string args)))))
        (chirp-media-download-at-point)))
    (should (equal captured-command
                   '("/usr/bin/curl"
                     "-L" "-f" "-sS"
                     "-o" "/tmp/chirp-download.mp4"
                     "https://example.com/high.mp4")))
    (should (equal start-message "Downloading chirp-download.mp4..."))))

(ert-deftest chirp-media-download-at-point-falls-back-to-browserless-copy-when-no-curl ()
  "Downloading media without curl should use `url-copy-file'."
  (let ((chirp-media-prefetch-command nil)
        copied-url
        copied-target
        final-message)
    (with-temp-buffer
      (chirp-media-view-mode)
      (setq-local chirp--media-list '((:type "photo"
                                       :url "https://pbs.twimg.com/media/abc123.jpg")))
      (setq-local chirp--media-index 0)
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (&rest _args)
                   "/tmp/chirp-photo.jpg"))
                ((symbol-function 'file-exists-p)
                 (lambda (_path)
                   nil))
                ((symbol-function 'make-directory) #'ignore)
                ((symbol-function 'url-copy-file)
                 (lambda (url target &optional _ok-if-exists)
                   (setq copied-url url
                         copied-target target)))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (setq final-message (apply #'format format-string args)))))
        (chirp-media-download-at-point)))
    (should (equal copied-url
                   "https://pbs.twimg.com/media/abc123.jpg?name=orig"))
    (should (equal copied-target "/tmp/chirp-photo.jpg"))
    (should (equal final-message "Downloaded /tmp/chirp-photo.jpg"))))

(ert-deftest chirp-media-video-cover-and-playback-stay-distinct ()
  (let* ((chirp-video-playback-max-bitrate 1000)
         (media (chirp-normalize-media-item
                 '((type . "video") (media_url_https . "cover.jpg")
                   (video_info . ((variants . (((url . "hls") (content_type . "application/x-mpegURL"))
                                               ((url . "movie") (content_type . "video/mp4") (bitrate . 5000))))))))))
    (should (equal (plist-get media :preview-url) "cover.jpg"))
    (should (equal (chirp-media-playback-url media) "movie"))
    (should (equal (chirp-media-download-url media) "movie"))))

(ert-deftest chirp-media-copy-image-copies-current-photo-and-binds-keys ()
  "Media viewers should bind `c' and `w' to copy photos and reject videos."
  (should (eq (lookup-key chirp-media-image-mode-map (kbd "c")) #'chirp-media-copy-image))
  (should (eq (lookup-key chirp-media-image-mode-map (kbd "w")) #'chirp-media-copy-image))
  (should (eq (lookup-key chirp-media-view-mode-map (kbd "c")) #'chirp-media-copy-image))
  (should (eq (lookup-key chirp-media-view-mode-map (kbd "w")) #'chirp-media-copy-image))
  (let ((photo-file (make-temp-file "chirp-copy-" nil ".jpg"))
        copied-file
        captured-args)
    (unwind-protect
        (progn
          (with-temp-buffer
            (chirp-media-view-mode)
            (setq-local chirp--media-list
                        '((:type "photo" :url "https://example.com/pic.jpg")
                          (:type "video" :url "https://example.com/clip.mp4")))
            (setq-local chirp--media-index 0)
            (cl-letf (((symbol-function 'chirp-media--cached-download-file) (lambda (_) nil))
                      ((symbol-function 'chirp-media--photo-file) (lambda (_) photo-file))
                      ((symbol-function 'chirp-media--copy-image-file)
                       (lambda (file) (setq copied-file file)))
                      ((symbol-function 'message) #'ignore))
              (chirp-media-copy-image)
              (should (equal copied-file photo-file)))
            (setq-local chirp--media-index 1)
            (should-error (chirp-media-copy-image) :type 'user-error))
          (let ((system-type 'darwin))
            (cl-letf (((symbol-function 'call-process)
                       (lambda (program &rest args)
                         (setq captured-args (cons program args))
                         0)))
              (chirp-media--copy-image-file photo-file))
            (should (equal (car captured-args) "/usr/bin/osascript"))
            (should (equal (car (last captured-args)) (expand-file-name photo-file)))))
      (when (file-exists-p photo-file)
        (delete-file photo-file)))))

(ert-deftest chirp-media-copies-with-the-active-display-backend ()
  (let ((system-type 'gnu/linux)
        (process-environment (copy-sequence process-environment))
        (file (locate-library "chirp-media")) invoked)
    (setenv "DISPLAY" ":1")
    (cl-letf (((symbol-function 'executable-find) #'identity)
              ((symbol-function 'call-process)
               (lambda (program &rest _) (setq invoked program) 0)))
      (dolist (wayland '(nil "wayland-1"))
        (setenv "WAYLAND_DISPLAY" wayland)
        (chirp-media--copy-image-file file)
        (should (equal invoked (if wayland "wl-copy" "xclip")))))))

;;; chirp-media-test.el ends here
