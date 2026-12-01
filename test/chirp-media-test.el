;;; chirp-media-test.el --- Tests for Chirp media prefetch helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Code:

(require 'ert)
(require 'dom)
(require 'cl-lib)
(require 'chirp-test-helpers
         (expand-file-name "chirp-test-helpers"
                           (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name))))
(require 'chirp-core)
(require 'chirp-media)

(defvar image-types)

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

(defun chirp-test--http-server-filter (files proc chunk)
  "Serve HTTP GET requests for FILES on loopback client PROC with CHUNK."
  (let ((buf (concat (or (process-get proc 'chirp-req) "") chunk)))
    (while (string-match "\r\n\r\n" buf)
      (let* ((header (substring buf 0 (match-beginning 0)))
             (rest (substring buf (match-end 0)))
             (path (and (string-match "\\`GET /\\([^ ?\r\n]*\\) HTTP/" header)
                        (match-string 1 header)))
             (body (and path (cdr (assoc path files))))
             (response
              (if body
                  (format "HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n%s"
                          (string-bytes body) body)
                "HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n")))
        (setq buf rest)
        (when (process-live-p proc)
          (ignore-errors (process-send-string proc response)))))
    (process-put proc 'chirp-req buf)))

(defun chirp-test--with-http-server (files fn)
  "Run FN with a loopback HTTP base URL serving FILES alist."
  (let* ((clients nil)
         (server
          (condition-case err
              (make-network-process
               :name "chirp-test-http"
               :server t
               :host "127.0.0.1"
               :service 0
               :family 'ipv4
               :coding 'binary
               :noquery t
               :log (lambda (_server client _message)
                      (push client clients))
               :filter (lambda (proc chunk)
                         (chirp-test--http-server-filter files proc chunk)))
            (file-error
             (ert-skip (format "Loopback server unavailable: %s"
                               (error-message-string err))))))
         (port (process-contact server :service))
         (probe (condition-case err
                    (make-network-process
                     :name "chirp-test-http-probe"
                     :host "127.0.0.1"
                     :service port
                     :family 'ipv4
                     :noquery t)
                  (file-error
                   (when (process-live-p server)
                     (ignore-errors (delete-process server)))
                   (ert-skip (format "Loopback connection unavailable: %s"
                                     (error-message-string err))))))
         (process-environment
          (append '("NO_PROXY=127.0.0.1,localhost"
                    "no_proxy=127.0.0.1,localhost")
                  process-environment)))
    (when (process-live-p probe)
      (ignore-errors (delete-process probe)))
    (unwind-protect
        (funcall fn (format "http://127.0.0.1:%d" port))
      (dolist (client clients)
        (when (process-live-p client)
          (ignore-errors (delete-process client))))
      (when (process-live-p server)
        (ignore-errors (delete-process server))))))

(ert-deftest chirp-media-prefetch-publishes-successful-files-around-a-failure ()
  "Subscribe twice to one download and finish the batch around a missing file."
  (skip-unless (executable-find "curl"))
  (chirp-test-with-temp-dir chirp-cache-directory "chirp-prefetch-"
    (let ((process-environment (copy-sequence process-environment))
          (chirp-media-prefetch-concurrency 1)
          (chirp-media-prefetch-command (executable-find "curl"))
          results)
      (setenv "CURL_HOME" chirp-cache-directory)
      (write-region "fail-early\n" nil (expand-file-name ".curlrc" chirp-cache-directory)
                    nil 'silent)
      (chirp-test--with-http-server
       '(("first" . "first") ("last" . "last"))
       (lambda (base-url)
         (cl-letf (((symbol-function 'display-images-p) (lambda () t)))
           (dolist (name '("first" "missing" "first" "last"))
             (chirp-media-prefetch-file
              (format "%s/%s" base-url name) "media" "bin"
              (lambda (ok path)
                (push (if ok (with-temp-buffer
                               (insert-file-contents path) (buffer-string))
                        'missing)
                      results))))
           (let ((deadline (+ (float-time) 5)))
             (while (and (< (length results) 4) (< (float-time) deadline))
               (accept-process-output nil 0.02)))
           (should (= (length results) 4))
           (should (= (cl-count "first" results :test #'equal) 2))
           (should (member "last" results))
           (should (memq 'missing results))
           (should-not (directory-files-recursively chirp-cache-directory "\\.part-"))))))))

(ert-deftest chirp-media-prefetch-retries-a-batch-that-cannot-start ()
  "Recover individual downloads and keep batching available for the next page."
  (skip-unless (executable-find "curl"))
  (chirp-test-with-temp-dir chirp-cache-directory "chirp-retry-"
    (let ((chirp-media-prefetch-command (executable-find "curl"))
          (start (symbol-function 'make-process))
          (batches 0)
          results)
      (chirp-test--with-http-server
       '(("0-0" . "preview") ("0-1" . "preview")
         ("1-0" . "preview") ("1-1" . "preview"))
       (lambda (base-url)
         (cl-letf (((symbol-function 'display-images-p) (lambda () t))
                   ((symbol-function 'make-process)
                    (lambda (&rest args)
                      (when (and (member "--parallel" (plist-get args :command))
                                 (= (cl-incf batches) 1))
                        (signal 'file-error '("Argument list too long")))
                      (apply start args))))
           (dotimes (page 2)
             (dotimes (i 2)
               (chirp-media-prefetch-file
                (format "%s/%d-%d" base-url page i) "media" "bin"
                (lambda (ok _path) (push ok results))))
             (let ((deadline (+ (float-time) 5)))
               (while (and (or chirp-media--prefetch-queue
                               (> chirp-media--prefetch-active 0))
                           (< (float-time) deadline))
                 (accept-process-output nil 0.02))))
           (should (equal results '(t t t t)))
           (should (= batches 2))
           (should-not (directory-files-recursively chirp-cache-directory "\\.part-"))))))))

(ert-deftest chirp-media-prefetch-starts-next-batch-before-slow-transfer-finishes ()
  "A pending transfer must not hold all slots once its peers finish."
  (chirp-test-with-temp-dir chirp-cache-directory "chirp-batch-"
    (let ((chirp-media-prefetch-command "curl")
          (chirp-media-prefetch-concurrency 2)
          filters)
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
          (should (= (length filters) 2)))))))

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
                     (list "https://pbs.twimg.com/media/1?name=small"
                           "https://example.org/cover.jpg" image)))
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
        (image-types (cl-adjoin 'svg (bound-and-true-p image-types)))
        (photo '(:type "photo" :url "photo.jpg")))
    (unwind-protect
        (cl-letf (((symbol-function 'display-images-p) (lambda () t))
                  ((symbol-function 'image-type-available-p) (lambda (_) t))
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
  (let ((image-types (cl-adjoin 'svg (bound-and-true-p image-types))))
    (cl-letf (((symbol-function 'display-images-p) (lambda () t))
              ((symbol-function 'image-type-available-p) (lambda (_) t)))
      (should (chirp-media-overflow-badge-image 2 48 128))
      (should-not (chirp-media-overflow-badge-image 0 48 128)))))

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
                         '("/usr/bin/mpv" "--" "https://example.com/mid.mp4")))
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
                   '("/usr/bin/mpv" "--" "https://example.com/anim-low.mp4")))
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
                   '("/usr/bin/mpv" "--geometry=1280x720" "--" "https://example.com/video.mp4")))))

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
  "Downloads should prefer original photos and thumbnails should request small PBS images."
  (should
   (equal
    (chirp-media-download-url
     '(:type "photo"
       :url "https://pbs.twimg.com/media/abc123.jpg?name=small"))
    "https://pbs.twimg.com/media/abc123.jpg?name=orig"))
  (should
   (equal
    (chirp-media--photo-thumbnail-url
     "https://pbs.twimg.com/media/abc?format=png&name=large")
    "https://pbs.twimg.com/media/abc?format=png&name=small"))
  (should
   (equal
    (chirp-media--photo-thumbnail-url "https://example.org/photo.jpg")
    "https://example.org/photo.jpg"))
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
  "Downloading media should download to a temp file with restricted protocols."
  (let* ((dir (make-temp-file "chirp-dl-" t))
         (target (expand-file-name "chirp-download.mp4" dir))
         (chirp-media-prefetch-command "/usr/bin/curl")
         (chirp-media-download-directory dir)
         captured-command
         captured-sentinel
         start-message)
    (unwind-protect
        (progn
          (with-temp-buffer
            (chirp-media-view-mode)
            (setq-local chirp--media-list
                        '((:type "video"
                           :url "https://example.com/mid.mp4"
                           :variants ((:url "https://example.com/high.mp4" :bitrate 4096000)))))
            (setq-local chirp--media-index 0)
            (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _args) target))
                      ((symbol-function 'make-process)
                       (lambda (&rest args)
                         (setq captured-command (plist-get args :command)
                               captured-sentinel (plist-get args :sentinel))
                         'fake-process))
                      ((symbol-function 'message)
                       (lambda (format-string &rest args)
                         (setq start-message (apply #'format format-string args)))))
              (chirp-media-download-at-point)))
          (let ((partial (cadr (member "-o" captured-command))))
            (should (equal (cl-subseq captured-command 0 8)
                           '("/usr/bin/curl" "-L" "-f" "-sS"
                             "--proto" "=http,https"
                             "--proto-redir" "=http,https")))
            (should (string-prefix-p (concat target ".part-") partial))
            (should (equal (last captured-command 2)
                           '("--url" "https://example.com/high.mp4")))
            (should (equal start-message "Downloading chirp-download.mp4..."))
            ;; Preserves an existing target file if an overwrite download fails.
            (write-region "keep-me" nil target nil 'silent)
            (cl-letf (((symbol-function 'process-status) (lambda (_) 'exit))
                      ((symbol-function 'process-exit-status) (lambda (_) 22))
                      ((symbol-function 'process-buffer) (lambda (_) nil))
                      ((symbol-function 'message) #'ignore))
              (funcall captured-sentinel 'fake-process "exited"))
            (should (file-exists-p target))
            (should-not (file-exists-p partial))
            (with-temp-buffer
              (insert-file-contents target)
              (should (equal (buffer-string) "keep-me")))))
      (delete-directory dir t))))

(ert-deftest chirp-media-download-at-point-falls-back-to-browserless-copy-when-no-curl ()
  "Downloading media without curl should use `url-copy-file' via a temp file."
  (let* ((dir (make-temp-file "chirp-dl-nocurl-" t))
         (target (expand-file-name "chirp-photo.jpg" dir))
         (chirp-media-prefetch-command nil)
         copied-url
         final-message)
    (unwind-protect
        (progn
          (with-temp-buffer
            (chirp-media-view-mode)
            (setq-local chirp--media-list '((:type "photo"
                                             :url "https://pbs.twimg.com/media/abc123.jpg")))
            (setq-local chirp--media-index 0)
            (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _args) target))
                      ((symbol-function 'url-copy-file)
                       (lambda (url dest &optional _ok-if-exists)
                         (setq copied-url url)
                         (write-region "photo-bytes" nil dest nil 'silent)))
                      ((symbol-function 'message)
                       (lambda (format-string &rest args)
                         (setq final-message (apply #'format format-string args)))))
              (chirp-media-download-at-point)))
          (should (equal copied-url "https://pbs.twimg.com/media/abc123.jpg?name=orig"))
          (should (file-exists-p target))
          (should (equal final-message (format "Downloaded %s" (abbreviate-file-name target)))))
      (delete-directory dir t))))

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
        (should (equal invoked (if wayland "wl-copy" "xclip"))))))
  (let* ((dir (make-temp-file "chirp win space " t))
         (file (expand-file-name "my photo.png" dir))
         captured
         captured-env)
    (unwind-protect
        (progn
          (write-region "png" nil file nil 'silent)
          (let ((system-type 'windows-nt))
            (cl-letf (((symbol-function 'executable-find)
                       (lambda (name) (and (equal name "powershell.exe") "powershell.exe")))
                      ((symbol-function 'call-process)
                       (lambda (program &rest args)
                         (setq captured (cons program args)
                               captured-env (getenv "CHIRP_IMAGE_FILE"))
                         0)))
              (chirp-media--copy-image-file file)
              (should (equal (car captured) "powershell.exe"))
              (should (equal (car (last captured)) chirp-media--windows-copy-image-script))
              (should-not (member (expand-file-name file) captured))
              (should (equal captured-env (expand-file-name file)))
              (should (string-match-p "\\$env:CHIRP_IMAGE_FILE"
                                      chirp-media--windows-copy-image-script))
              (should-not (string-match-p "\\$args"
                                          chirp-media--windows-copy-image-script)))))
      (delete-directory dir t))))

(ert-deftest chirp-media-prefetch-rejects-non-http-urls-and-keeps-proto-flags ()
  "Non-HTTP(S) URLs must not enqueue or weaken curl protocol restrictions."
  (chirp-test-with-temp-dir chirp-cache-directory "chirp-proto-"
    (let ((chirp-media-prefetch-command "curl")
          (chirp-media-prefetch-concurrency 2)
          commands)
      (cl-letf (((symbol-function 'display-images-p) (lambda () t))
                ((symbol-function 'make-process)
                 (lambda (&rest args)
                   (push (plist-get args :command) commands)
                   'fake-proc)))
        (should-not (chirp-media-prefetch-file "file:///etc/passwd" "media" "jpg"))
        (should-not (chirp-media-prefetch-file "ftp://example.org/a.jpg" "media" "jpg"))
        (should (chirp-media-prefetch-file "https://example.org/a.jpg" "media" "jpg"))
        (should (chirp-media-prefetch-file "http://example.org/b.jpg" "media" "jpg"))
        (chirp-media--start-next-prefetch)
        (should (= (length commands) 1))
        (let ((cmd (car commands)))
          (should (equal (cadr (member "--proto" cmd)) "=http,https"))
          (should (equal (cadr (member "--proto-redir" cmd)) "=http,https"))
          (should (member "https://example.org/a.jpg" cmd))
          (should (member "http://example.org/b.jpg" cmd))
          (should-not (member "file:///etc/passwd" cmd))
          (should-not (member "ftp://example.org/a.jpg" cmd)))))))

(ert-deftest chirp-media-prefetch-handles-nil-command-and-old-curl-fallback ()
  "Prefetching should handle nil command and curl lacking `--no-fail-early'."
  (chirp-test-with-temp-dir chirp-cache-directory "chirp-pf-edge-"
    (let (outcomes captured-sentinel)
      ;; Nil command fails queued jobs cleanly without leaking slots.
      (let ((chirp-media-prefetch-command nil)
            (path (expand-file-name "a.jpg" chirp-cache-directory)))
        (puthash path (list (lambda (ok _p) (push ok outcomes)))
                 chirp-media--prefetch-pending)
        (setq chirp-media--prefetch-queue (list (list "https://example.org/a.jpg" path nil)))
        (chirp-media--start-next-prefetch)
        (should (equal outcomes '(nil)))
        (should (= chirp-media--prefetch-active 0)))
      ;; Exit code 2 with zero completed transfers marks command single-transfer.
      (let ((chirp-media-prefetch-command "/usr/bin/old-curl")
            (chirp-media-prefetch-concurrency 2)
            commands)
        (cl-letf (((symbol-function 'display-images-p) (lambda () t))
                  ((symbol-function 'make-process)
                   (lambda (&rest args)
                     (push (plist-get args :command) commands)
                     (setq captured-sentinel (plist-get args :sentinel))
                     'fake-proc)))
          (chirp-media-prefetch-file "https://example.org/1.jpg" "media" "jpg")
          (chirp-media-prefetch-file "https://example.org/2.jpg" "media" "jpg")
          (chirp-media--start-next-prefetch)
          (should (member "--proto" (car commands)))
          (should (member "--no-fail-early" (car commands)))
          (cl-letf (((symbol-function 'process-status) (lambda (_) 'exit))
                    ((symbol-function 'process-exit-status) (lambda (_) 2)))
            (funcall captured-sentinel 'fake-proc "exited"))
          (should (equal chirp-media--single-transfer-command "/usr/bin/old-curl"))
          (should-not (member "--parallel" (car commands))))))))

(ert-deftest chirp-media-thumbnail-spawn-error-does-not-deadlock ()
  "Thumbnail extraction failures on spawn should clean up and advance the queue."
  (let ((chirp-media-thumbnail-concurrency 1)
        results)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _) (signal 'file-error '("No such file" "ffmpeg"))))
              ((symbol-function 'display-warning) #'ignore))
      (chirp-media--queue-thumbnail-extraction
       "/tmp/chirp-missing-thumb-1.jpg" '("ffmpeg")
       (lambda (ok _p) (push ok results)))
      (chirp-media--queue-thumbnail-extraction
       "/tmp/chirp-missing-thumb-2.jpg" '("ffmpeg")
       (lambda (ok _p) (push ok results))))
    (should (equal results '(nil nil)))
    (should (= chirp-media--thumbnail-active 0))))

(ert-deftest chirp-media-avatar-image-caches-per-size ()
  "Avatar SVG descriptors should be cached independently for each requested size."
  (chirp-test-with-temp-dir dir "chirp-avatar-cache-"
    (let ((file (expand-file-name "avatar.png" dir))
          (builds 0))
      (with-temp-file file
        (set-buffer-multibyte nil)
        (insert (unibyte-string #x89 ?P ?N ?G 13 10 26 10 0 0 0 13)))
      (cl-letf (((symbol-function 'display-images-p) (lambda () t))
                ((symbol-function 'image-type-available-p) (lambda (_) t))
                ((symbol-function 'chirp-media-cached-file) (lambda (&rest _) file))
                ((symbol-function 'svg-image)
                 (lambda (svg &rest props)
                   (cl-incf builds)
                   (apply #'list 'image :type 'svg :width (dom-attr svg 'width)
                          :height (dom-attr svg 'height) props))))
        (let ((a1 (chirp-media-avatar-image "https://example.org/a.png"))
              (a2 (chirp-media-avatar-image "https://example.org/a.png"))
              (mini (chirp-media-avatar-image "https://example.org/a.png" 16)))
          (should (eq a1 a2))
          (should (= builds 2))
          (should (= (plist-get (cdr mini) :width) 16))
          (should (= (plist-get (cdr a1) :width) chirp-avatar-size)))))))

(ert-deftest chirp-media-prune-cache-evicts-oldest-entries-to-budget ()
  "Cache pruner should delete stale partials and oldest cached files, preserving active partials."
  (chirp-test-with-temp-dir chirp-cache-directory "chirp-prune-"
    (let* ((sub (expand-file-name "media" chirp-cache-directory))
           (old (expand-file-name "old.jpg" sub))
           (mid (expand-file-name "mid.jpg" sub))
           (new (expand-file-name "new.jpg" sub))
           (active-part (expand-file-name "live.jpg.part-123" sub))
           (stale-part (expand-file-name "dead.jpg.part-999" sub))
           (xml-err (expand-file-name "error.jpg" sub))
           (now (float-time)))
      (make-directory sub t)
      (dolist (spec (list (list old 100 1000)
                          (list mid 100 2000)
                          (list new 100 3000)
                          (list active-part 200 (- now 30))
                          (list stale-part 100 (- now 7200))))
        (write-region (make-string (nth 1 spec) ?x) nil (nth 0 spec) nil 'silent)
        (set-file-times (nth 0 spec) (seconds-to-time (nth 2 spec))))
      (should (= (chirp-media-prune-cache 150) 3))
      (should-not (file-exists-p old))
      (should-not (file-exists-p mid))
      (should-not (file-exists-p stale-part))
      (should (file-exists-p new))
      (should (file-exists-p active-part))
      ;; Non-SVG XML error responses must not validate as raster images.
      (write-region "<?xml version=\"1.0\"?><Error><Code>AccessDenied</Code></Error>"
                    nil xml-err nil 'silent)
      (should-not (chirp-media--valid-downloaded-file-p xml-err xml-err)))))

;;; chirp-media-test.el ends here
