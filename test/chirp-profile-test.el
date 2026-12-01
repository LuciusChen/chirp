;;; chirp-profile-test.el --- Tests for Chirp profile loading -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'chirp-test-helpers
         (expand-file-name "chirp-test-helpers"
                           (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name))))
(require 'chirp)
(require 'chirp-profile)
(require 'chirp-timeline)

(ert-deftest chirp-profile-open-renders-as-each-request-completes ()
  "Fetch the header and posts concurrently and enable Likes for the owner."
  (dolist (identity-first '(nil t))
    (with-temp-buffer
      (let (user posts whoami)
        (cl-letf (((symbol-function 'chirp-backend-user)
                   (lambda (_handle ok _fail) (setq user ok)))
                  ((symbol-function 'chirp-backend-user-posts)
                   (lambda (_handle ok _fail _limit &optional _cursor) (setq posts ok)))
                  ((symbol-function 'chirp-backend-whoami)
                   (lambda (ok _fail) (setq whoami ok)))
                  ((symbol-function 'chirp-display-buffer) #'ignore)
                  ((symbol-function 'chirp-media-prefetch-user) #'ignore)
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
          (chirp-profile-open "alice" (current-buffer))
          (should (and user posts whoami))
          (should (equal chirp--status-text "Loading profile..."))
          (funcall user '(:kind user :handle "alice" :name "Alice") nil)
          (should (string-match-p "@alice" (buffer-string)))
          (should (string-match-p "Loading posts" (buffer-string)))
          (should (equal chirp--status-text "Profile ready · loading posts..."))
          (when identity-first (funcall whoami '(:handle "Alice") nil))
          (funcall posts '((:kind tweet :id "1" :text "hello")) '((nextCursor . "next")))
          (unless identity-first
            (funcall chirp--rerender-function)
            (should-not chirp--timeline-next-cursor)
            (funcall whoami '(:handle "Alice") nil))
          (goto-char (point-min))
          (dolist (tab '("Posts" "Replies" "Highlights" "Media" "Likes"))
            (search-forward tab))
          (should (search-forward "hello" nil t))
          (should-not chirp--status-text)
          (should (functionp chirp--timeline-load-more-function))
          (should (equal chirp--timeline-next-cursor "next")))))))

(ert-deftest chirp-profile-load-more-appends-to-the-active-tab ()
  "Profile paging should append, report retryable errors, and stop on stale cursors."
  (dolist (tab '((posts chirp-backend-user-posts) (replies chirp-backend-user-replies)))
    (with-temp-buffer
      (let ((chirp-profile-post-limit 5) request callback errback)
        (cl-letf (((symbol-function 'chirp-x-session-key) #'ignore)
                  ((symbol-function (cadr tab))
                   (lambda (handle ok fail limit cursor)
                     (setq request (list handle limit cursor)
                           callback ok
                           errback fail)))
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
          (chirp-profile--render (current-buffer) "@alice" #'ignore '(:kind user :handle "alice")
                                 '((:kind tweet :id "1" :text "first")) (car tab) '(posts replies)
                                 :timeline-ready t :next-cursor "older")
          (call-interactively (key-binding (kbd "N")))
          (should (equal request '("alice" 5 "older")))
          (funcall errback "rate limited")
          (should (string-match-p "N retry" chirp--status-text))
          (should (equal chirp--timeline-next-cursor "older"))
          (call-interactively (key-binding (kbd "N")))
          (funcall callback '((:kind tweet :id "2" :text "second")) '((nextCursor . "next")))
          (should (< (chirp-entry-position-by-id "1") (chirp-entry-position-by-id "2")))
          (should (equal chirp--timeline-next-cursor "next"))
          (chirp-load-more)
          (funcall callback '((:kind tweet :id "2" :text "second")) '((nextCursor . "next")))
          (should-not chirp--timeline-next-cursor)
          (should chirp--timeline-exhausted-p))))))

(ert-deftest chirp-profile-mode-strip-ret-switches-profile-view ()
  "RET on a profile mode label should call the profile switch function."
  (with-temp-buffer
    (chirp-view-mode)
    (let (captured)
      (setq-local chirp--profile-switch-mode-function
                  (lambda (mode)
                    (setq captured mode)))
      (let ((inhibit-read-only t))
        (chirp-render-insert-profile-view-strip 'posts '(posts replies highlights media likes)))
      (goto-char (point-min))
      (search-forward "Likes")
      (backward-char 2)
      (chirp-open-at-point)
      (should (eq captured 'likes)))))

(ert-deftest chirp-profile-tab-cycles-profile-view ()
  "TAB should cycle profile subviews when a profile switch function exists."
  (with-temp-buffer
    (chirp-view-mode)
    (let (captured)
      (setq-local chirp--profile-switch-mode-function
                  (lambda (mode)
                    (setq captured mode)))
      (chirp-cycle-subview)
      (should (eq captured :next)))))

(ert-deftest chirp-me-opens-the-authenticated-profile ()
  "The public Chirp entry point should resolve and open the current profile."
  (let (opened-handle)
    (cl-letf (((symbol-function 'chirp-x-credentials)
               (lambda () '(:auth-token "a" :ct0 "c" :bearer-token "b")))
              ((symbol-function 'chirp-backend-whoami)
               (lambda (callback &optional _errback)
                 (funcall callback '(:kind user :handle "alice") nil)))
              ((symbol-function 'chirp-profile-open)
               (lambda (handle &optional _buffer _mode)
                 (setq opened-handle handle))))
      (chirp-me)
      (should (equal opened-handle "alice")))))

(ert-deftest chirp-followers-append-next-page-and-stop-at-end ()
  (save-window-excursion
    (with-temp-buffer
      (let ((view (current-buffer)) calls)
        (cl-letf (((symbol-function 'chirp-backend-followers)
                   (lambda (_handle cb _err cursor)
                     (push cursor calls)
                     (funcall cb (if cursor '((:kind user :handle "a") (:kind user :handle "b"))
                                   '((:kind user :handle "a")))
                              (unless cursor '(("nextCursor" . "next"))))))
                  ((symbol-function 'chirp-media-prefetch-user) #'ignore))
          (chirp-profile-open-followers "viewer" view)
          (should-not chirp--entry-wrap-navigation)
          (chirp-load-more)
          (should (equal (nreverse calls) '(nil "next")))
          (should (= 1 (how-many "@a" (point-min) (point-max))))
          (should (= 1 (how-many "@b" (point-min) (point-max))))
          (should chirp--timeline-exhausted-p))))))

(ert-deftest chirp-profile-open-reuses-cached-viewer-handle-and-hides-likes-for-others ()
  "Cached viewer handle should skip `whoami' and omit Likes on non-self profiles."
  (dolist (spec '(("alice" t) ("bob" nil)))
    (with-temp-buffer
      (let ((whoami-calls 0)
            (target (car spec))
            (expect-likes (cadr spec)))
        (cl-letf (((symbol-function 'chirp-backend-viewer-handle) (lambda () "alice"))
                  ((symbol-function 'chirp-backend-whoami)
                   (lambda (&rest _) (cl-incf whoami-calls)))
                  ((symbol-function 'chirp-backend-user)
                   (lambda (handle ok _fail)
                     (funcall ok (list :kind 'user :handle handle :name handle) nil)))
                  ((symbol-function 'chirp-backend-user-posts)
                   (lambda (_h ok _fail _limit &optional _cursor)
                     (funcall ok (list (chirp-test-make-tweet :id "1")) nil)))
                  ((symbol-function 'chirp-display-buffer) #'ignore)
                  ((symbol-function 'chirp-media-prefetch-user) #'ignore)
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
          (chirp-profile-open target (current-buffer))
          (should (= whoami-calls 0))
          (should (eq (and (text-property-any (point-min) (point-max)
                                              'chirp-profile-view-mode 'likes)
                           t)
                      expect-likes)))))))

(ert-deftest chirp-profile-rerender-preserves-cursor-after-async-whoami ()
  "Rerendering a profile after async `whoami' completes must keep its next cursor."
  (with-temp-buffer
    (let (finish-whoami)
      (cl-letf (((symbol-function 'chirp-backend-viewer-handle) (lambda () nil))
                ((symbol-function 'chirp-backend-whoami)
                 (lambda (ok _fail) (setq finish-whoami ok)))
                ((symbol-function 'chirp-backend-user)
                 (lambda (handle ok _fail)
                   (funcall ok (list :kind 'user :handle handle :name handle) nil)))
                ((symbol-function 'chirp-backend-user-posts)
                 (lambda (_h ok _fail _limit &optional _cursor)
                   (funcall ok (list (chirp-test-make-tweet :id "1"))
                            '(("nextCursor" . "page-2")))))
                ((symbol-function 'chirp-display-buffer) #'ignore)
                ((symbol-function 'chirp-media-prefetch-user) #'ignore)
                ((symbol-function 'chirp-render-prepare-tweets) #'ignore))
        (chirp-profile-open "bob" (current-buffer))
        (should-not chirp--timeline-next-cursor)
        (funcall finish-whoami '(:kind user :handle "alice") nil)
        (should (equal chirp--timeline-next-cursor "page-2"))
        (funcall chirp--rerender-function)
        (should (equal chirp--timeline-next-cursor "page-2"))))))

;;; chirp-profile-test.el ends here
