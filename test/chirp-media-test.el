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

(defun chirp-test--http-server-filter (files proc chunk)
  "Serve HTTP GET requests for FILES on loopback client PROC with CHUNK."
  (let ((buf (concat (or (process-get proc 'chirp-req) "") chunk)))
    (while (string-match "\r\n\r\n" buf)
      (let* ((header (substring buf 0 (match-beginning 0)))
             (rest (substring buf (match-end 0)))
             (path (and (string-match "\\`GET /\\([^ ?\r\n]*\\) HTTP/" header)
                        (match-string 1 header)))
             (body (and path (cdr (assoc path files))))
             (result (if (functionp body) (funcall body) body))
             (response
              (cond ((integerp result)
                     (format "HTTP/1.1 %d Error\r\nContent-Length: 0\r\n\r\n" result))
                    (result
                     (format "HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n%s"
                             (string-bytes result) result))
                    (t "HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n"))))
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
       `(("first" . "first") ("last" . "last") ("invalid.jpg" . "<html>rate limited</html>")
         ("repo.jpg" . ,chirp-test-gif))
       (lambda (base-url)
         (cl-letf (((symbol-function 'display-images-p) #'always))
           (dolist (name '("first" "missing" "first" "last" "repo.jpg" "invalid.jpg"))
             (chirp-media-prefetch-file
              (format "%s/%s" base-url name) "media" (or (file-name-extension name) "bin")
              (lambda (ok path)
                (push (if ok (with-temp-buffer
                               (set-buffer-multibyte nil) (insert-file-contents-literally path) (buffer-string))
                        'missing)
                      results))))
           (let ((deadline (+ (float-time) 5)))
             (while (and (< (length results) 6) (< (float-time) deadline))
               (accept-process-output nil 0.02)))
           (should (= (length results) 6))
           (should (= (cl-count "first" results :test #'equal) 2))
           (should (member "last" results))
           (should (member chirp-test-gif results))
           (should (= (cl-count 'missing results) 2))
           (should-not (directory-files-recursively chirp-cache-directory "\\.part-"))))))))

(ert-deftest chirp-media-visible-thumbnails-recover-without-refresh ()
  "Exercise curl, the shared retry budget, cache publication and entry redraw."
  (skip-unless (executable-find "curl"))
  (let ((requests (make-hash-table :test #'equal))
        (names '("recover" "missing" "ready" "exhaust" "hidden"))
        (chirp-rerender-idle-delay 0)
        (buffer (generate-new-buffer "*chirp-recovery*")))
    (save-window-excursion
      (switch-to-buffer buffer)
      (chirp-test--with-http-server
       (mapcar (lambda (name)
                 (cons name (lambda ()
                              (let ((n (cl-incf (gethash name requests 0))))
                                (cond ((equal name "missing") 404)
                                      ((or (equal name "ready")
                                           (and (equal name "recover") (= n 2))) chirp-test-gif)
                                      (t 503))))))
               names)
       (lambda (base)
         (cl-letf (((symbol-function 'display-images-p) #'always))
           (cl-labels ((url (name) (concat base "/" name))
                       (draw (name)
                         (insert name (if (chirp-media-cached-file (url name) "media" "gif")
                                          " ready\n" " missing\n")))
                       (paint ()
                         (erase-buffer)
                         (dolist (name (cons "hidden" (cons "recover" (butlast names))))
                           (chirp-render-fit-entry #'draw name))
                         (goto-char (point-min)))
                       (wait-for (predicate)
                         (let ((until (+ (float-time) 6)))
                           (while (and (not (funcall predicate)) (< (float-time) until))
                             (accept-process-output nil 0.02))
                           (should (funcall predicate)))))
             (paint)
             (dolist (name (cons "recover" names))
               (chirp-media-prefetch-file (url name) "media" "gif"
                                          (chirp-media--prefetch-callback buffer)))
             (wait-for (lambda () (string-match-p "ready ready" (buffer-string))))
             (should (= (gethash "recover" requests) 1))
             (dotimes (_ 3) (paint))
             ;; Scroll the first entry out of the window during backoff.
             (forward-line 1)
             (set-window-start (selected-window) (point))
             (wait-for (lambda () (and (= (gethash "exhaust" requests 0) 3)
                                       (zerop (hash-table-count chirp-media--prefetch-pending)))))
             (should (= (how-many "^recover ready$" (point-min) (point-max)) 2))
             (should (equal (mapcar (lambda (name) (gethash name requests)) names)
                            '(2 1 1 3 1)))
             (let ((log (with-current-buffer "*Messages*" (buffer-string))))
               (dolist (case '(("missing" 404 1) ("exhaust" 503 3)))
                 (pcase-let* ((`(,name ,status ,attempt) case)
                              (path (chirp-media--cache-file (url name) "media" "gif")))
                   (should (string-match-p
                            (regexp-quote (format "127.0.0.1 %s: curl=22 http=%d attempt=%d"
                                                  (substring (file-name-nondirectory path) 0 8)
                                                  status attempt))
                            log)))))
             (let ((file (chirp-media-cached-file (url "recover") "media" "gif")))
               (should (equal (with-temp-buffer
                                (set-buffer-multibyte nil)
                                (insert-file-contents-literally file)
                                (buffer-string))
                              chirp-test-gif))))))))))

(ert-deftest chirp-media-open-retries-once-without-visible-entry ()
  "Opening a queued photo shares its transfer and retries one transient failure."
  (skip-unless (executable-find "curl"))
  (let ((recover 0) (fail 0) results)
    (chirp-test--with-http-server
     (list (cons "ok.gif" (lambda () (if (= (cl-incf recover) 1) 503 chirp-test-gif)))
           (cons "fail.gif" (lambda () (cl-incf fail) 503)))
     (lambda (base)
       (cl-letf (((symbol-function 'display-images-p) #'always))
         (chirp-media-prefetch-file (concat base "/ok.gif") "media" "jpg")
         (dolist (name '("ok.gif" "fail.gif"))
           (chirp-media--load-photo
            (concat base "/" name) (lambda (ok path) (push (and ok (file-exists-p path)) results))))
         (let ((deadline (+ (float-time) 6)))
           (while (and (< (length results) 2) (< (float-time) deadline))
             (accept-process-output nil 0.02)))
         (should (equal (list recover fail) '(2 2)))
         (should (= (length results) 2))
         (should (memq t results))
         (should (memq nil results)))))))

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
          (funcall filter nil "2 404\r\n")
          (should (= (length filters) 2)))))))

(ert-deftest chirp-following-fetches-the-visible-post-and-quote-images ()
  (dolist (show '(t nil))
    (with-temp-buffer
      (let ((chirp-show-avatars show) (chirp-show-tweet-media show) files)
        (cl-letf (((symbol-function 'display-images-p) #'always)
                  ((symbol-function 'chirp-media-prefetch-file) (lambda (url &rest _) (push url files)))
                  ((symbol-function 'chirp-backend-feed)
                   (lambda (ok &rest _)
                     (funcall ok '((:kind tweet :id "1" :author-avatar-url "avatar.jpg"
                                    :media ((:type "photo" :url "main.jpg"))
                                    :quoted-tweet (:author-avatar-url "quote-avatar.jpg" :text "Quoted"
                                                  :media ((:type "photo" :url "quoted.jpg"))))) nil))))
          (chirp-timeline--open 'following :buffer (current-buffer))
          (should (equal (nreverse files)
                         (and show '("avatar.jpg" "main.jpg" "quote-avatar.jpg" "quoted.jpg")))))))))

(ert-deftest chirp-media-prefetches-only-displayed-media-and-card-images ()
  (let* ((image "https://pbs.twimg.com/card_img/1")
         (card (list :url "https://example.org/story" :image-url image))
         (tweet (list :urls '("https://bfdeals.here/" "https://vps.ding.one/")
                      :media '((:type "photo" :url "https://pbs.twimg.com/media/1"))
                      :article-cover-url "https://example.org/cover.jpg"
                      :article-text "![Diagram](https://example.org/body.jpg)"
                      :link-card card :quoted-tweet (list :link-card card)))
         (chirp-show-avatars nil) (chirp-show-tweet-media t) files)
    (cl-letf (((symbol-function 'chirp-media-prefetch-file) (lambda (url &rest _) (push url files))))
      (chirp-media-prefetch-tweet tweet (current-buffer))
      (should (equal (nreverse files)
                     (list "https://pbs.twimg.com/media/1?name=small"
                           "https://example.org/cover.jpg" image)))
      (setq files nil)
      (cl-letf (((symbol-function 'chirp-media--prefetch-enabled-p) #'always))
        (chirp-media-prefetch-article-body tweet (current-buffer)))
      (should (equal files '("https://example.org/body.jpg")))
      (setq files nil)
      (let ((chirp-link-card-max-per-tweet 0))
        (chirp-media-prefetch-tweet (plist-get tweet :quoted-tweet) (current-buffer))
        (should-not files)))))

(ert-deftest chirp-normalize-tweet-extracts-native-x-link-card ()
  "Native X GraphQL link cards should supply card metadata and image directly."
  (let* ((raw '(("rest_id" . "900")
                ("legacy" . (("full_text" . "Check this repo https://t.co/gh1")
                             ("entities" . (("urls" . ((("url" . "https://t.co/gh1")
                                                        ("expanded_url" . "https://github.com/owner/repo"))))))))
                ("card" . (("legacy" . (("name" . "summary_large_image") ("url" . "https://t.co/gh1")
                                        ("binding_values"
                                         . ((("key" . "title") ("value" . (("string_value" . "GitHub - owner/repo"))))
                                            (("key" . "description") ("value" . (("string_value" . "A great project"))))
                                            (("key" . "card_url") ("value" . (("string_value" . "https://t.co/gh1"))))
                                            (("key" . "summary_photo_image_large")
                                             ("value" . (("image_value" . (("url" . "https://pbs.twimg.com/card_img/123/thumb?format=png"))))))))))))))
         (tweet (chirp-normalize-tweet raw))
         (card (plist-get tweet :link-card))
         prefetched-images)
    (should (equal (plist-get card :url) "https://github.com/owner/repo"))
    (should (equal (plist-get card :title) "GitHub - owner/repo"))
    (should (equal (plist-get card :description) "A great project"))
    (should (equal (plist-get card :image-url) "https://pbs.twimg.com/card_img/123/thumb?format=png"))
    (cl-letf (((symbol-function 'chirp-media-prefetch-avatar) #'ignore)
              ((symbol-function 'chirp-media-prefetch-file)
               (lambda (u _ _ cb) (push (cons u (functionp cb)) prefetched-images))))
      (chirp-media-prefetch-tweet tweet (current-buffer)))
    (should (equal prefetched-images '(("https://pbs.twimg.com/card_img/123/thumb?format=png" . t))))))

(defun chirp-test--thumbnail-dom (image)
  "Return the SVG tree of the thumbnail IMAGE."
  (with-temp-buffer
    (insert (image-property image :data))
    (libxml-parse-xml-region (point-min) (point-max))))

(ert-deftest chirp-media-thumbnails-reserve-duration-for-each-video ()
  "Each video keeps its own lower-left label before and after the cover loads."
  (let ((cover (expand-file-name "cover.svg" chirp-cache-directory))
        (chirp-media-render-from-cache-only t)
        (image-types (cl-adjoin 'svg (bound-and-true-p image-types)))
        (photo '(:type "photo" :url "photo.jpg")))
    (make-directory chirp-cache-directory t)
    (write-region "<svg xmlns='http://www.w3.org/2000/svg' width='72' height='128'/>" nil cover nil 'silent)
    (cl-letf (((symbol-function 'display-images-p) #'always)
              ((symbol-function 'image-type-available-p) #'always)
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
              (should (eq (not (null (dom-by-tag svg 'image))) (eq render 'chirp-media-thumbnail-image)))
              (should (equal (and label (string-trim (car (dom-children label)))) (cadr case)))
              (when label
                (should (< (string-to-number (dom-attr label 'x)) (/ (string-to-number (dom-attr svg 'width)) 2)))
                (should (> (string-to-number (dom-attr label 'y)) (/ (string-to-number (dom-attr svg 'height)) 2))))))))
      (let ((chirp-media-thumbnail-size 128))
        (dolist (spec '((540 1170 59) (921 1008 117) (1651 1079 196)
                        (1200 675 228) (400 3200 58) (3000 300 320)))
          (pcase-let* ((`(,w ,h ,expected) spec)
                       (item (append photo (list :width w :height h)))
                       (svg (chirp-test--thumbnail-dom (chirp-media-thumbnail-image item))))
            (should (= (string-to-number (dom-attr svg 'width)) expected))
            (should (equal (dom-attr svg 'height) "128")))))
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
        (should (equal (string-trim (car (dom-children label))) "GIF"))))))

(ert-deftest chirp-media-quit-restores-source-buffer-point ()
  "Closing media should restore point and scroll state in the source buffer."
  (let ((source (generate-new-buffer " *chirp-media-source*"))
        (viewer (generate-new-buffer " *chirp-media-viewer*")))
    (save-window-excursion
      (switch-to-buffer source)
      (with-current-buffer source
        (chirp-view-mode)
        (let ((inhibit-read-only t)) (dotimes (i 80) (insert (format "line %02d\n" i))))
        (goto-char (point-min))
        (forward-line 40)
        (set-window-start (selected-window) (save-excursion (goto-char (point-min)) (forward-line 34) (point)))
        (recenter 0))
      (set-window-vscroll (selected-window) 8 t)
      (let ((source-point (with-current-buffer source (point)))
            (start (window-start))
            (vscroll (window-vscroll nil t)))
        (let ((items '((:type "photo" :url "first.jpg")
                       (:type "video" :url "https://example.org/movie.mp4")
                       (:type "photo" :url "last.jpg")))
              (photo (expand-file-name "screenshots/timeline.png"
                                       (file-name-directory (locate-library "chirp"))))
              (chirp-video-player-command nil) played)
          (cl-letf (((symbol-function 'chirp-media-local-file) (lambda (&rest _) photo))
                    ((symbol-function 'browse-url) (lambda (url &rest _) (push url played))))
            (chirp-media-open items 0 "Media" viewer)
            (call-interactively (key-binding (kbd "n")))
            (call-interactively (key-binding (kbd "n")))
            (should (equal played '("https://example.org/movie.mp4")))
            (should (= chirp--media-index 2))
            (call-interactively (key-binding (kbd "q")))))
        (should (eq (window-buffer (selected-window)) source))
        (should (= (with-current-buffer source (point)) source-point))
        (should (= (window-point (selected-window)) source-point))
        (should (= (window-vscroll nil t) vscroll))
        (should (= (window-start) start))))))

(ert-deftest chirp-media-open-video-and-play-use-configured-player-or-browser ()
  "Opening/playing video should use pipe-connected mpv with bitrate/geometry or browse fallback."
  (let ((chirp-video-player-command "/usr/bin/mpv")
        (chirp-video-playback-max-bitrate 2176000)
        captured-command captured-connection-type captured-query-flag browsed-url)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq captured-command (plist-get args :command)
                       captured-connection-type (plist-get args :connection-type))
                 'fake-process))
              ((symbol-function 'set-process-query-on-exit-flag)
               (lambda (_ flag) (setq captured-query-flag flag)))
              ((symbol-function 'browse-url) (lambda (url &rest _) (setq browsed-url url))))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (chirp-view-mode)
          (chirp-media-open
           '((:type "video" :url "https://example.com/high.mp4"
              :variants ((:url "https://example.com/high.mp4" :bitrate 4096000)
                         (:url "https://example.com/mid.mp4" :bitrate 2176000)
                         (:url "https://example.com/low.mp4" :bitrate 832000))))
           0 "Media")
          (should (equal captured-command '("/usr/bin/mpv" "--" "https://example.com/mid.mp4")))
          (should (eq captured-connection-type 'pipe))
          (should (eq captured-query-flag nil))))
      (with-temp-buffer
        (chirp-media-view-mode)
        (setq-local chirp--media-index 0
                    chirp--media-list
                    '((:type "animated_gif" :url "https://example.com/anim-high.mp4"
                       :variants ((:url "https://example.com/anim-high.mp4" :bitrate 4096000)
                                  (:url "https://example.com/anim-low.mp4" :bitrate 832000)))))
        (chirp-media-play)
        (should (equal captured-command '("/usr/bin/mpv" "--" "https://example.com/anim-low.mp4")))
        (should (eq captured-query-flag nil))
        (setq-local chirp--media-list '((:type "video" :url "https://example.com/video.mp4")))
        (let ((chirp-video-player-window-size '(1280 . 720)))
          (chirp-media-play)
          (should (equal captured-command
                         '("/usr/bin/mpv" "--geometry=1280x720" "--" "https://example.com/video.mp4"))))
        (setq-local chirp--media-list '((:type "animated_gif" :url "https://example.com/anim.mp4")))
        (let ((chirp-video-player-command nil))
          (chirp-media-play)
          (should (equal browsed-url "https://example.com/anim.mp4")))))))

(ert-deftest chirp-media-download-at-point-async-and-url-copy-fallback ()
  "Downloading media should use restricted curl temp files or fall back to `url-copy-file'."
  (let* ((dir chirp-media-download-directory)
         (target (expand-file-name "chirp-download.mp4" dir))
         (photo-target (expand-file-name "chirp-photo.jpg" dir))
         captured-command captured-sentinel start-message copied-url final-message)
    (make-directory dir t)
    (with-temp-buffer
      (chirp-media-view-mode)
      (setq-local chirp--media-index 0
                  chirp--media-list
                  (list (chirp-normalize-media-item
                         '((type . "video") (media_url_https . "cover.jpg")
                           (video_info . ((variants . (((url . "https://example.com/low.mp4") (bitrate . 832000))
                                                       ((url . "https://example.com/high.mp4") (bitrate . 4096000))))))))))
      (let ((chirp-media-prefetch-command "/usr/bin/curl"))
        (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) target))
                  ((symbol-function 'make-process)
                   (lambda (&rest args)
                     (setq captured-command (plist-get args :command)
                           captured-sentinel (plist-get args :sentinel))
                     'fake-process))
                  ((symbol-function 'message) (lambda (fmt &rest args) (setq start-message (apply #'format fmt args)))))
          (chirp-media-download-at-point))))
    (let ((partial (cadr (member "-o" captured-command))))
      (should (equal (cl-subseq captured-command 0 8)
                     '("/usr/bin/curl" "-L" "-f" "-sS" "--proto" "=http,https" "--proto-redir" "=http,https")))
      (should (string-prefix-p (concat target ".part-") partial))
      (should (equal (last captured-command 2) '("--url" "https://example.com/high.mp4")))
      (should (equal start-message "Downloading chirp-download.mp4..."))
      (write-region "keep-me" nil target nil 'silent)
      (cl-letf (((symbol-function 'process-status) (lambda (_) 'exit))
                ((symbol-function 'process-exit-status) (lambda (_) 22))
                ((symbol-function 'process-buffer) #'ignore)
                ((symbol-function 'message) #'ignore))
        (funcall captured-sentinel 'fake-process "exited"))
      (should (file-exists-p target))
      (should-not (file-exists-p partial))
      (with-temp-buffer (insert-file-contents target) (should (equal (buffer-string) "keep-me"))))
    ;; Without curl, fall back to `url-copy-file'.
    (with-temp-buffer
      (chirp-media-view-mode)
      (setq-local chirp--media-index 0
                  chirp--media-list '((:type "photo" :url "https://pbs.twimg.com/media/abc123.jpg")))
      (let ((chirp-media-prefetch-command nil))
        (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) photo-target))
                  ((symbol-function 'url-copy-file)
                   (lambda (url dest &optional _)
                     (setq copied-url url)
                     (write-region "photo-bytes" nil dest nil 'silent)))
                  ((symbol-function 'message) (lambda (fmt &rest args) (setq final-message (apply #'format fmt args)))))
          (chirp-media-download-at-point))))
    (should (equal copied-url "https://pbs.twimg.com/media/abc123.jpg?name=orig"))
    (should (file-exists-p photo-target))
    (should (equal final-message (format "Downloaded %s" (abbreviate-file-name photo-target))))))

(ert-deftest chirp-media-copies-the-viewed-photo-to-the-active-clipboard ()
  (let ((file (expand-file-name "my photo.jpg" chirp-cache-directory))
        (process-environment (copy-sequence process-environment))
        command windows-file)
    (make-directory chirp-cache-directory t)
    (with-temp-file file
      (set-buffer-multibyte nil)
      (insert (unibyte-string #x89 ?P ?N ?G 13 10 26 10 0 0 0 13)))
    (with-temp-buffer
      (chirp-media-view-mode)
      (setq-local chirp--media-list '((:type "photo" :url "photo.jpg") (:type "video")))
      (cl-letf (((symbol-function 'chirp-media--cached-download-file) (lambda (_) file))
                ((symbol-function 'executable-find) #'identity)
                ((symbol-function 'call-process)
                 (lambda (program &rest args)
                   (setq command (cons program args) windows-file (getenv "CHIRP_IMAGE_FILE"))
                   0)))
        (setenv "DISPLAY" ":1")
        (dolist (platform '(darwin gnu/linux windows-nt))
          (let ((system-type platform))
            (call-interactively (key-binding (kbd "c")))
            (pcase platform
              ('darwin (should (member file command)))
              ('gnu/linux
               (setenv "WAYLAND_DISPLAY" "wayland-1")
               (call-interactively (key-binding (kbd "w")))
               (should (member "image/png" command))
               (should (equal (car command) "wl-copy"))
               (setenv "WAYLAND_DISPLAY" nil)
               (call-interactively (key-binding (kbd "w")))
               (should (equal (car command) "xclip")))
              ('windows-nt
               (should (equal (car command) "powershell.exe"))
               (should (equal windows-file file))
               (should-not (member file command))))))
        (setq-local chirp--media-index 1)
        (should-error (call-interactively (key-binding (kbd "c"))) :type 'user-error)))))

(ert-deftest chirp-media-prefetch-rejects-non-http-urls-and-keeps-proto-flags ()
  "Non-HTTP(S) URLs must not enqueue or weaken curl protocol restrictions."
  (let ((chirp-media-prefetch-command "curl") (chirp-media-prefetch-concurrency 2) commands)
    (cl-letf (((symbol-function 'display-images-p) #'always)
              ((symbol-function 'make-process)
               (lambda (&rest args) (push (plist-get args :command) commands) 'fake-proc)))
      (should-not (chirp-media-prefetch-file "file:///etc/passwd" "media" "jpg"))
      (should-not (chirp-media-prefetch-file "ftp://example.org/a.jpg" "media" "jpg"))
      (should (chirp-media-prefetch-file "https://example.org/a.jpg" "media" "jpg"))
      (should (chirp-media-prefetch-file "http://example.org/b.jpg" "media" "jpg"))
      (accept-process-output nil 0.01)
      (should (= (length commands) 1))
      (let ((cmd (car commands)))
        (should (equal (cadr (member "--proto" cmd)) "=http,https"))
        (should (equal (cadr (member "--proto-redir" cmd)) "=http,https"))
        (should (member "https://example.org/a.jpg" cmd))
        (should (member "http://example.org/b.jpg" cmd))
        (should-not (member "file:///etc/passwd" cmd))
        (should-not (member "ftp://example.org/a.jpg" cmd))))))

(ert-deftest chirp-media-prefetch-handles-nil-command-and-old-curl-fallback ()
  "Prefetching should handle nil command and curl lacking `--no-fail-early'."
  (let (captured-sentinel)
    (let ((chirp-media-prefetch-command nil))
      (cl-letf (((symbol-function 'display-images-p) #'always))
        (should-not (chirp-media-prefetch-file "https://example.org/a.jpg" "media"))
        (should-not chirp-media--prefetch-queue)))
    (let ((chirp-media-prefetch-command (executable-find "curl"))
          (chirp-media-prefetch-concurrency 2) commands)
      (cl-letf (((symbol-function 'display-images-p) #'always)
                ((symbol-function 'make-process)
                 (lambda (&rest args)
                   (push (plist-get args :command) commands)
                   (setq captured-sentinel (plist-get args :sentinel))
                   'fake-proc)))
        (chirp-media-prefetch-file "https://example.org/1.jpg" "media" "jpg")
        (chirp-media-prefetch-file "https://example.org/2.jpg" "media" "jpg")
        (accept-process-output nil 0.01)
        (should (member "--proto" (car commands)))
        (should (member "--no-fail-early" (car commands)))
        (cl-letf (((symbol-function 'process-status) (lambda (_) 'exit))
                  ((symbol-function 'process-exit-status) (lambda (_) 2)))
          (funcall captured-sentinel 'fake-proc "exited"))
        (should-not (chirp-media--batch-capable-p chirp-media-prefetch-command))
        (should-not (member "--parallel" (car commands)))))))

(ert-deftest chirp-media-avatar-image-caches-per-size ()
  "Avatar SVG descriptors should be cached independently for each requested size."
  (let ((file (expand-file-name "avatar.png" chirp-cache-directory)) (builds 0))
    (make-directory chirp-cache-directory t)
    (with-temp-file file
      (set-buffer-multibyte nil)
      (insert (unibyte-string #x89 ?P ?N ?G 13 10 26 10 0 0 0 13)))
    (cl-letf (((symbol-function 'display-images-p) #'always)
              ((symbol-function 'image-type-available-p) #'always)
              ((symbol-function 'chirp-media-cached-file) (lambda (&rest _) file))
              ((symbol-function 'svg-image)
               (lambda (svg &rest props)
                 (cl-incf builds)
                 (apply #'list 'image :type 'svg :width (dom-attr svg 'width)
                        :height (dom-attr svg 'height) props))))
      (let ((chirp-show-avatars t)
            (user '(:name "Alice" :handle "alice" :avatar-url "https://example.org/a.png")))
        (with-temp-buffer
          (dolist (profile '(nil t nil))
            (erase-buffer)
            (chirp-render-insert-user-summary user profile)
            (goto-char (point-min))
            (let* ((pos (text-property-not-all (point-min) (point-max) 'display nil))
                   (avatar (get-text-property pos 'display)))
              (should (= (image-property avatar :width)
                         (if profile (round (* 1.5 chirp-avatar-size)) chirp-avatar-size))))))
        (should (= builds 2))))))

(ert-deftest chirp-media-prune-cache-evicts-oldest-entries-to-budget ()
  "Cache pruner should delete stale partials and oldest cached files, preserving active partials."
  (let* ((sub (expand-file-name "media" chirp-cache-directory))
         (old (expand-file-name "old.jpg" sub))
         (mid (expand-file-name "mid.jpg" sub))
         (new (expand-file-name "new.jpg" sub))
         (active-part (expand-file-name "live.jpg.part-123" sub))
         (stale-part (expand-file-name "dead.jpg.part-999" sub))
         (now (float-time)))
    (make-directory sub t)
    (dolist (spec (list (list old 100 1000) (list mid 100 2000) (list new 100 3000)
                        (list active-part 200 (- now 30)) (list stale-part 100 (- now 7200))))
      (write-region (make-string (nth 1 spec) ?x) nil (nth 0 spec) nil 'silent)
      (set-file-times (nth 0 spec) (seconds-to-time (nth 2 spec))))
    (should (= (chirp-media-prune-cache 150) 3))
    (should-not (file-exists-p old))
    (should-not (file-exists-p mid))
    (should-not (file-exists-p stale-part))
    (should (file-exists-p new))
    (should (file-exists-p active-part))))

;;; chirp-media-test.el ends here
