;;; chirp-actions-test.el --- Tests for compose actions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'transient)
(require 'chirp-test-helpers
         (expand-file-name "chirp-test-helpers"
                           (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name))))
(require 'chirp-actions)
(require 'chirp-render)

(defun chirp-test--make-compose-buffer (body)
  "Return a cons of compose and source buffers seeded with BODY."
  (let ((compose (generate-new-buffer " *chirp-compose-test*"))
        (source (generate-new-buffer " *chirp-source-test*")))
    (with-current-buffer compose
      (chirp-compose-mode)
      (setq-local chirp-compose-kind 'post)
      (setq-local chirp-compose-source-buffer source)
      (setq-local chirp-compose-attachments nil)
      (setq-local chirp-compose-temp-attachments nil)
      (setq-local chirp-compose-sending nil)
      (erase-buffer)
      (setq-local chirp-compose-body-start-marker (copy-marker (point-min)))
      (insert body)
      (setq-local chirp-compose-body-end-marker (copy-marker (point-max) t)))
    (cons compose source)))

(defun chirp-test--open-compose-from-foreign-current-buffer (kind &optional tweet)
  "Open compose KIND while `current-buffer' is not the displayed source buffer.

Return a list of (compose source foreign)."
  (let ((source (generate-new-buffer " *chirp-source-window*"))
        (foreign (generate-new-buffer " *chirp-transient*"))
        compose)
    (with-current-buffer source
      (chirp-view-mode)
      (setq-local chirp--view-title "For You"))
    (switch-to-buffer source)
    (with-current-buffer foreign
      (chirp-compose-open kind tweet)
      (setq compose (current-buffer)))
    (list compose source foreign)))

(ert-deftest chirp-compose-completes-mention-handles-and-caches-query ()
  "Mention completion should replace only the handle and reuse its lookup."
  (pcase-let ((`(,compose . ,source)
               (chirp-test--make-compose-buffer "hello @em")))
    (let ((request-count 0))
      (unwind-protect
          (cl-letf (((symbol-function 'run-at-time) (lambda (_secs _repeat fn &rest args) (apply fn args)))
                    ((symbol-function 'chirp-backend-search-users)
                     (lambda (query ok _fail &optional max-results)
                       (setq request-count (1+ request-count))
                       (should (equal query "em"))
                       (should-not max-results)
                       (funcall ok '((:handle "emacs") (:handle "emacslife")) nil))))
            (with-current-buffer compose
              (goto-char (marker-position chirp-compose-body-end-marker))
              (let ((point-before (point))
                    (completion (chirp-compose-mention-completion-at-point)))
                (should (equal (buffer-substring-no-properties
                                (nth 0 completion) (nth 1 completion))
                               "em"))
                (should (equal (all-completions "em" (nth 2 completion))
                               '("emacs" "emacslife")))
                (should (= (point) point-before)))
              (chirp-compose-mention-completion-at-point)
              (should (= request-count 1))))
        (when (buffer-live-p compose)
          (kill-buffer compose))
        (when (buffer-live-p source)
          (kill-buffer source))))))

(ert-deftest chirp-compose-mention-delivers-to-the-existing-completion-table ()
  (pcase-let ((`(,draft . ,source) (chirp-test--make-compose-buffer "@em")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer draft)
          (goto-char chirp-compose-body-end-marker)
          (let (timer callback)
            (cl-letf (((symbol-function 'run-at-time)
                       (lambda (_delay _repeat fn &rest args) (setq timer (lambda () (apply fn args)))))
                      ((symbol-function 'chirp-backend-search-users)
                       (lambda (_query ok _err) (setq callback ok)))
                      ((symbol-function 'completion-help-at-point)
                       (lambda () (ert-fail "Background lookup opened a completion window"))))
              (let* ((capf (run-hook-with-args-until-success 'completion-at-point-functions))
                     (table (nth 2 capf)))
                (should-not (all-completions "em" table))
                (funcall timer)
                (funcall callback '((:handle "emacs" :name "GNU Emacs")) nil)
                (should (equal (all-completions "em" table) '("emacs")))
                (should (equal (funcall (plist-get (nthcdr 3 capf) :annotation-function) "emacs")
                               "  GNU Emacs"))
                (should (equal (chirp-compose--current-body) "@em"))
                (insert "a")
                (let ((next (run-hook-with-args-until-success 'completion-at-point-functions)))
                  (should (equal (all-completions "ema" (nth 2 next)) '("emacs"))))
                (call-interactively (key-binding (kbd "M-TAB")))
                (should (equal (chirp-compose--current-body) "@emacs"))))))
      (kill-buffer draft)
      (kill-buffer source))))

(ert-deftest chirp-compose-does-not-complete-email-addresses ()
  "An @ inside an email address should not start user completion."
  (pcase-let ((`(,compose . ,source)
               (chirp-test--make-compose-buffer "mail emacs@example")))
    (unwind-protect
        (with-current-buffer compose
          (goto-char (marker-position chirp-compose-body-end-marker))
          (should-not (chirp-compose-mention-completion-at-point)))
      (when (buffer-live-p compose)
        (kill-buffer compose))
      (when (buffer-live-p source)
        (kill-buffer source)))))

(ert-deftest chirp-compose-send-retains-draft-until-confirmed ()
  "Keep the pending draft until the backend replies."
  (pcase-let ((`(,compose . ,source)
               (chirp-test--make-compose-buffer "hello world")))
    (let (captured-args)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'chirp-backend-compose)
                       (lambda (&rest args)
                         (setq captured-args (list (plist-get args :kind) (plist-get args :target-id) (plist-get args :text))))))
              (with-current-buffer compose
                (chirp-compose-send)))
            (should (equal captured-args '(post nil "hello world")))
            (should (buffer-live-p compose))
            (should (buffer-local-value 'chirp-compose-sending compose)))
        (when (buffer-live-p compose)
          (kill-buffer compose))
        (when (buffer-live-p source)
          (kill-buffer source))))))

(ert-deftest chirp-compose-send-cleans-temp-files-after-success ()
  "Temporary attachments should stay alive until the async send finishes."
  (pcase-let ((`(,compose . ,source)
               (chirp-test--make-compose-buffer "photo post")))
    (let* ((temp-file (make-temp-file "chirp-compose-test-" nil ".png"))
           success-callback)
      (with-temp-file temp-file
        (insert "png"))
      (unwind-protect
          (progn
            (with-current-buffer compose
              (setq-local chirp-compose-attachments (list temp-file))
              (setq-local chirp-compose-temp-attachments (list temp-file)))
            (cl-letf (((symbol-function 'chirp-backend-compose)
                       (lambda (&rest args)
                         (setq success-callback (plist-get args :callback)))))
              (with-current-buffer compose
                (chirp-compose-send)))
            (should (functionp success-callback))
            (should (file-exists-p temp-file))
            (funcall success-callback nil nil)
            (should-not (file-exists-p temp-file)))
        (when (buffer-live-p compose)
          (kill-buffer compose))
        (when (buffer-live-p source)
          (kill-buffer source))
        (when (file-exists-p temp-file)
          (delete-file temp-file))))))

(ert-deftest chirp-compose-failure-restores-body-and-attachment ()
  "A failed submission leaves the same editable draft and its temporary file."
  (pcase-let* ((`(,draft . ,source) (chirp-test--make-compose-buffer "Keep this"))
               (file (make-temp-file "chirp-draft-"))
               (fail nil))
    (unwind-protect
        (with-current-buffer draft
          (setq chirp-compose-attachments (list file)
                chirp-compose-temp-attachments (list file))
          (cl-letf (((symbol-function 'chirp-backend-compose)
                     (lambda (&rest args) (setq fail (plist-get args :errback)))))
            (chirp-compose-send))
          (funcall fail "Connection interrupted")
          (should-not chirp-compose-sending)
          (should-not buffer-read-only)
          (should (equal (chirp-compose--body-text) "Keep this"))
          (should (file-exists-p file)))
      (kill-buffer draft)
      (kill-buffer source)
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest chirp-compose-send-rejects-duplicate-submit ()
  "Sending should reject a second submit while a draft is marked in flight."
  (pcase-let ((`(,compose . ,source)
               (chirp-test--make-compose-buffer "duplicate")))
    (let ((perform-count 0))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'chirp-backend-compose)
                       (lambda (&rest _args)
                         (setq perform-count (1+ perform-count)))))
              (with-current-buffer compose
                (setq-local chirp-compose-sending t)
                (should-error (chirp-compose-send) :type 'user-error)))
            (should (= perform-count 0)))
        (when (buffer-live-p compose)
          (kill-buffer compose))
        (when (buffer-live-p source)
          (kill-buffer source))))))

(ert-deftest chirp-compose-paste-image-uses-chirp-temp-directory ()
  "Paste Windows clipboard bytes into a temporary draft attachment."
  (pcase-let ((`(,compose . ,source)
               (chirp-test--make-compose-buffer "")))
    (let* ((temp-root (make-temp-file "chirp-compose-dir-" t))
           (chirp-compose-temporary-directory temp-root)
           (png (unibyte-string 137 80 78 71 13 10 26 10 0 255)))
      (unwind-protect
          (let ((backend
                 (let ((system-type 'windows-nt))
                   (cl-letf (((symbol-function 'executable-find)
                              (lambda (name) (and (equal name "powershell.exe") name))))
                     (chirp-compose--clipboard-image-backend)))))
            (cl-letf (((symbol-function 'chirp-compose--clipboard-image-backend)
                       (lambda () backend))
                      ((symbol-function 'process-file)
                       (lambda (program _in out _display &rest _args)
                         (should (equal program "powershell.exe"))
                         (should (consp out))
                         (should-not (cadr out))
                         (with-current-buffer (car out) (insert png))
                         0)))
              (with-current-buffer compose
                (call-interactively (key-binding (kbd "C-c C-v")))
                (let ((file (car chirp-compose-attachments)))
                  (should (file-in-directory-p file temp-root))
                  (should (member file chirp-compose-temp-attachments))
                  (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally file)
                    (should (equal (buffer-string) png)))))))
        (when (buffer-live-p compose)
          (kill-buffer compose))
        (when (buffer-live-p source)
          (kill-buffer source))
        (when (file-directory-p temp-root)
          (delete-directory temp-root t))))))

(ert-deftest chirp-compose-empty-body-allows-insert-and-delete ()
  "An empty compose buffer should keep the body editable."
  (let ((buffer (generate-new-buffer " *chirp-compose-empty*")))
    (unwind-protect
        (with-current-buffer buffer
          (chirp-compose-mode)
          (setq-local chirp-compose-kind 'post)
          (setq-local chirp-compose-attachments nil)
          (setq-local chirp-compose-temp-attachments nil)
          (chirp-compose--refresh-display)
          (goto-char (marker-position chirp-compose-body-start-marker))
          (insert "abc")
          (should (equal (chirp-compose--current-body) "abc"))
          (delete-char -1)
          (should (equal (chirp-compose--current-body) "ab")))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-compose-q-self-inserts ()
  "Compose buffers should leave `q' available for normal text insertion."
  (let ((buffer (generate-new-buffer " *chirp-compose-q*")))
    (unwind-protect
        (with-current-buffer buffer
          (chirp-compose-mode)
          (should (eq (key-binding (kbd "q")) #'self-insert-command)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-compose-refresh-keeps-body-editable-at-footer-boundary ()
  "Refreshing compose chrome should not make the body read-only at the end."
  (pcase-let ((`(,compose . ,source)
               (chirp-test--make-compose-buffer "hello")))
    (unwind-protect
        (with-current-buffer compose
          (chirp-compose--refresh-display)
          (goto-char (marker-position chirp-compose-body-end-marker))
          (insert "!")
          (should (equal (chirp-compose--current-body) "hello!"))
          (delete-char -1)
          (should (equal (chirp-compose--current-body) "hello")))
      (when (buffer-live-p compose)
        (kill-buffer compose))
      (when (buffer-live-p source)
        (kill-buffer source)))))

(ert-deftest chirp-compose-open-uses-displayed-source-buffer-for-post-reply-and-quote ()
  "Compose buffers should capture the displayed Chirp view as their source."
  (dolist (case `((post nil)
                  (reply ,(list :kind 'tweet :id "123" :author-handle "alice"))
                  (quote ,(list :kind 'tweet :id "123" :author-handle "alice"))))
    (pcase-let* ((`(,kind ,tweet) case)
                 (`(,compose ,source ,foreign)
                  (chirp-test--open-compose-from-foreign-current-buffer kind tweet)))
      (unwind-protect
          (with-current-buffer compose
            (should (eq chirp-compose-source-buffer source)))
        (dolist (buffer (list compose source foreign))
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))))))

(ert-deftest chirp-compose-source-buffer-prefers-minibuffer-origin-view ()
  "Source buffer lookup should prefer the minibuffer-origin Chirp view."
  (save-window-excursion
    (with-temp-buffer
      (chirp-view-mode)
      (switch-to-buffer (current-buffer))
      (let ((origin (split-window-below)))
        (with-temp-buffer
          (chirp-view-mode)
          (set-window-buffer origin (current-buffer))
          (let ((thread (current-buffer)))
            (with-temp-buffer
              (cl-letf (((symbol-function 'active-minibuffer-window) #'minibuffer-window)
                        ((symbol-function 'minibuffer-selected-window) (lambda () origin)))
                (should (eq (chirp-compose--source-buffer) thread))))))))))

(ert-deftest chirp-quote-send-closes-buffer-and-restores-source-view ()
  "Quote sending should close the compose buffer and return to the source view."
  (pcase-let* ((`(,compose ,source ,foreign)
                (chirp-test--open-compose-from-foreign-current-buffer
                 'quote
                 (list :kind 'tweet
                       :id "123"
                       :author-handle "alice"
                       :url "https://x.com/alice/status/123"))))
    (let (captured-args confirm)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'chirp-backend-compose)
                       (lambda (&rest args)
                         (setq confirm (plist-get args :callback)
                               captured-args
                               (list (plist-get args :kind)
                                     (plist-get args :target-id)
                                     (plist-get args :target-handle)
                                     (plist-get args :text))))))
              (with-current-buffer compose
                (goto-char (marker-position chirp-compose-body-start-marker))
                (insert "hello quote")
                (chirp-compose-send)))
            (should (equal captured-args '(quote "123" "alice" "hello quote")))
            (should (buffer-live-p compose))
            (should (buffer-local-value 'chirp-compose-sending compose))
            (should (eq (window-buffer) source))
            (with-current-buffer source
              (setq-local chirp--refresh-function
                          (lambda () (ert-fail "Quote confirmation refreshed the source")))
              (let ((inhibit-read-only t))
                (insert "First post\nSecond post\nThird post\n"))
              (goto-char (point-min))
              (forward-line 1)
              (set-window-start nil (point))
              (forward-line 1)
              (let ((position (point)) (start (window-start)))
                (funcall confirm '(:id "456") nil)
                (should-not (buffer-live-p compose))
                (should (eq (window-buffer) source))
                (should (= position (point)))
                (should (= start (window-start))))))
        (dolist (buffer (list compose source foreign))
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))))))

(ert-deftest chirp-compose-preserves-other-timeline-windows ()
  "Sending, cancelling and recovering drafts preserve the other timeline."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (chirp-view-mode)
      (switch-to-buffer (current-buffer))
      (let ((source (current-buffer)) (left (selected-window)) (right (split-window-right)))
        (with-temp-buffer
          (chirp-view-mode)
          (let ((inhibit-read-only t)) (dotimes (_ 100) (insert "post\n")))
          (let ((neighbor (current-buffer)) draft confirm fail)
            (set-window-buffer-start-and-point right neighbor 51 66)
            (cl-labels ((check-layout ()
                          (should (eq (window-buffer left) source))
                          (should (eq (window-buffer right) neighbor))
                          (should (= (window-start right) 51))
                          (should (= (window-point right) 66))))
              (cl-letf (((symbol-function 'chirp-backend-compose)
                         (lambda (&rest args)
                           (setq confirm (plist-get args :callback) fail (plist-get args :errback)))))
                (dolist (kind '(post quote))
                  (select-window left)
                  (chirp-compose-open kind '(:kind tweet :id "1" :author-handle "alice"))
                  (setq draft (current-buffer))
                  (check-layout)
                  (insert "Draft")
                  (chirp-compose-send)
                  (check-layout)
                  (should (eq (selected-window) left))
                  (should (= (length (window-list)) 2))
                  (select-window right)
                  (if (eq kind 'post)
                      (funcall confirm '(:id "2") nil)
                    (funcall fail "Offline")
                    (check-layout)
                    (should (eq (selected-window) right))
                    (select-window (get-buffer-window draft))
                    (cl-letf (((symbol-function 'yes-or-no-p) #'always))
                      (chirp-compose-cancel)))
                  (should-not (buffer-live-p draft))
                  (check-layout)
                  (should (= (length (window-list)) 2)))))))))))

(ert-deftest chirp-compose-failed-send-preserves-another-open-draft ()
  (save-window-excursion
    (let (first second fail)
      (unwind-protect
          (cl-letf (((symbol-function 'chirp-backend-compose)
                     (lambda (&rest args) (setq fail (plist-get args :errback)))))
            (chirp-compose-post)
            (setq first (current-buffer))
            (insert "First draft")
            (chirp-compose-send)
            (chirp-compose-post)
            (setq second (current-buffer))
            (insert "Second draft")
            (funcall fail "Offline")
            (should (eq (window-buffer) second))
            (should (equal (chirp-compose--body-text) "Second draft"))
            (with-current-buffer first
              (should-not buffer-read-only)
              (should (equal (chirp-compose--body-text) "First draft"))))
        (dolist (buffer (list first second))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest chirp-compose-restores-a-window-reused-by-display-rules ()
  "An explicit display rule may borrow a window that already shows a timeline."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (chirp-view-mode)
      (switch-to-buffer (current-buffer))
      (let ((source (selected-window)) (other (split-window-right)))
        (with-temp-buffer
          (let ((timeline (current-buffer))
                (display-buffer-alist
                 `(("\\*chirp compose" (display-buffer-use-some-window)
                    (inhibit-same-window . t)))))
            (dotimes (_ 60) (insert "row\n"))
            (set-window-buffer-start-and-point other timeline 41 57)
            (select-window source)
            (chirp-compose-post)
            (should (eq (selected-window) other))
            (chirp-compose-cancel)
            (should (eq (window-buffer other) timeline))
            (should (= (window-start other) 41))
            (should (= (window-point other) 57))
            (should (eq (selected-window) source))))))))

(defun chirp-test--with-entry (entry fn)
  "Call FN in a temporary Chirp buffer with ENTRY at point."
  (with-temp-buffer
    (chirp-view-mode)
    (let ((inhibit-read-only t))
      (insert "entry\n")
      (chirp-render-mark-entry (point-min) (point-max) entry)
      (goto-char (point-min)))
    (funcall fn (current-buffer))))

(ert-deftest chirp-actions-mouse-action-targets-clicked-tweet ()
  "Mouse tweet metrics should dispatch their action for the clicked tweet."
  (let ((buffer (generate-new-buffer " *chirp-mouse-action-test*"))
        (first-tweet '(:kind tweet
                       :id "first"
                       :text "First tweet"
                       :author-name "Alice"
                       :author-handle "alice"
                       :reply-count 1
                       :retweet-count 2
                       :like-count 3
                       :quote-count 4
                       :bookmark-count 5
                       :view-count 6))
        (clicked-tweet '(:kind tweet
                         :id "clicked"
                         :text "Clicked tweet"
                         :author-name "Bob"
                         :author-handle "bob"
                         :reply-count 7
                         :retweet-count 8
                         :like-count 9
                         :quote-count 10
                         :bookmark-count 11
                         :view-count 12))
        dispatched
        event-position)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (chirp-view-mode)
            (cl-letf (((symbol-function 'chirp-media-avatar-image)
                       (lambda (&rest _args) nil)))
              (let ((inhibit-read-only t))
                (chirp-render-insert-tweet first-tweet)
                (chirp-render-insert-tweet clicked-tweet nil "  ")))
            (let (positions)
              (dolist (action '(reply retweet like bookmark))
                (goto-char (point-min))
                (let (position)
                  (while (< (point) (point-max))
                    (when (eq (get-text-property (point) 'chirp-tweet-action)
                              action)
                      (setq position (point)))
                    (goto-char
                     (or (next-single-property-change
                          (point) 'chirp-tweet-action nil (point-max))
                         (point-max))))
                  (push (cons action position) positions)))
              (cl-letf (((symbol-function 'chirp-reply-at-point)
                         (lambda ()
                           (setq dispatched
                                 (list 'reply (chirp-entry-id-at-point)))))
                        ((symbol-function 'chirp-toggle-retweet-at-point)
                         (lambda ()
                           (setq dispatched
                                 (list 'retweet (chirp-entry-id-at-point)))))
                        ((symbol-function 'chirp-toggle-like-at-point)
                         (lambda ()
                           (setq dispatched
                                 (list 'like (chirp-entry-id-at-point)))))
                        ((symbol-function 'chirp-toggle-bookmark-at-point)
                         (lambda ()
                           (setq dispatched
                                 (list 'bookmark (chirp-entry-id-at-point))))))
                (goto-char (point-min))
                (search-forward "Clicked tweet")
                (let ((body (1- (point))))
                  (setq event-position (list (selected-window) body '(0 . 0) nil))
                  (goto-char (point-min))
                  (cl-letf (((symbol-function 'chirp-open-at-point)
                             (lambda () (ert-fail "Plain text opened a view"))))
                    (funcall (key-binding [mouse-1]) (list 'mouse-1 event-position)))
                  (should (= (point) body)))
                (let* ((pos (cdr (assq 'reply positions)))
                       (prefix (get-text-property pos 'line-prefix))
                       (hit (list (selected-window) pos '(0 . 0) nil (cons prefix 0) pos)))
                  (funcall (key-binding [mouse-1]) (list 'mouse-1 hit))
                  (should-not dispatched))
                (dolist (action '(reply retweet like bookmark))
                  (setq event-position
                        (list (selected-window)
                              nil
                              (cons 0 0)
                              nil
                              nil
                              (cdr (assq action positions))
                              nil
                              nil
                              nil
                              nil))
                  (funcall (key-binding [mouse-1]) (list 'mouse-1 event-position))
                  (should (equal dispatched (list action "clicked"))))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chirp-toggle-like-at-point-uses-like-and-unlike-commands ()
  "Toggle like should choose the backend command from the current local state."
  (clrhash chirp-tweet-state-overrides)
  (let (captured-args rerendered)
    (unwind-protect
        (progn
          (chirp-test--with-entry
           '(:kind tweet :id "123" :liked-p nil :like-count 10)
           (lambda (_buffer)
             (cl-letf (((symbol-function 'chirp-backend-request)
                        (lambda (args on-success &optional _on-error)
                          (setq captured-args args)
                          (funcall on-success nil nil)))
                       ((symbol-function 'chirp-request-rerender)
                        (lambda (&optional _buffer _delay _change)
                          (setq rerendered t))))
               (chirp-toggle-like-at-point)
               (should (equal captured-args '("like" "123")))
               (should rerendered)
               (should (plist-get (chirp-entry-at-point) :liked-p))
               (should (= (plist-get (chirp-entry-at-point) :like-count) 11)))))
          (setq captured-args nil
                rerendered nil)
          (chirp-test--with-entry
           '(:kind tweet :id "123" :liked-p t :like-count 10)
           (lambda (_buffer)
             (cl-letf (((symbol-function 'chirp-backend-request)
                        (lambda (args on-success &optional _on-error)
                          (setq captured-args args)
                          (funcall on-success nil nil)))
                       ((symbol-function 'chirp-request-rerender)
                        (lambda (&optional _buffer _delay _change)
                          (setq rerendered t))))
               (chirp-toggle-like-at-point)
               (should (equal captured-args '("unlike" "123")))
               (should rerendered)
               (should-not (plist-get (chirp-entry-at-point) :liked-p))
               (should (= (plist-get (chirp-entry-at-point) :like-count) 9))))))
      (clrhash chirp-tweet-state-overrides))))

(ert-deftest chirp-unlike-keeps-the-reading-position-in-likes ()
  (let ((chirp-tweet-state-overrides (make-hash-table :test #'equal))
        (chirp-pending-tweet-states (make-hash-table :test #'equal))
        (chirp-show-avatars nil)
        (session 'likes-test)
        confirm)
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () session))
              ((symbol-function 'chirp-backend-request)
               (lambda (_args ok _fail) (setq confirm ok))))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (chirp-view-mode)
          (setq chirp-view-session session)
          (chirp-timeline--render
           (current-buffer) "Likes" #'ignore
           (mapcar (lambda (id) (list :kind 'tweet :id id :text (concat "Post " id)))
                   '("1" "2" "3" "4" "5"))
           :kind '(likes "reader"))
          (chirp-goto-entry-id "3")
          (set-window-start nil (chirp-entry-position-by-id "2"))
          (dolist (pair '(("3" . "4") ("4" . "5") ("5" . "2")))
            (call-interactively (key-binding (kbd "l")))
            (funcall confirm nil nil)
            (cancel-timer chirp--rerender-timer)
            (chirp--run-pending-redraw (current-buffer))
            (should-not (chirp-entry-position-by-id (car pair)))
            (should (equal (chirp-entry-id-at-point) (cdr pair)))
            (should (= (window-start) (chirp-entry-position-by-id "2")))))))))

(ert-deftest chirp-follow-tracks-confirmed-and-requested-relationships ()
  (let ((account 'account) args respond)
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () account))
              ((symbol-function 'chirp-request-rerender) #'ignore)
              ((symbol-function 'chirp-backend-request)
               (lambda (request ok &rest _) (setq args request respond ok))))
      (chirp-test--with-entry
       (list :kind 'tweet :id "1" :author-handle "alice" :author-following-p t)
       (lambda (_view)
         (setq-local chirp-view-session account)
         (chirp-toggle-follow-user-at-point)
         (should (equal args '("unfollow" "alice")))
         (funcall respond nil nil)
         (chirp-toggle-follow-user-at-point)
         (should (equal args '("follow" "alice")))
         (funcall respond '((follow_request_sent . t)) nil)
         (should (plist-get (chirp-entry-at-point) :follow-requested-p))
         (should-not (plist-get (chirp-entry-at-point) :author-following-p))
         (chirp-toggle-follow-user-at-point)
         (should (equal args '("unfollow" "alice")))
         (funcall respond nil nil)
         (should-not (plist-get (chirp-entry-at-point) :follow-requested-p)))))))

(ert-deftest chirp-old-account-view-cannot-send-writes-or-open-a-targeted-draft ()
  (chirp-test--with-entry
   '(:kind tweet :id "17" :author-handle "alice" :liked-p t)
   (lambda (_view)
     (setq-local chirp-view-session 'old)
     (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () 'current))
               ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
               ((symbol-function 'chirp-backend-request)
                (lambda (&rest _) (ert-fail "Sent a write from the old view")))
               ((symbol-function 'chirp-request-rerender)
                (lambda (&rest _) (ert-fail "Previewed a change in the old view"))))
       (dolist (command '(chirp-toggle-like-at-point chirp-toggle-retweet-at-point
                          chirp-toggle-bookmark-at-point chirp-toggle-follow-user-at-point
                          chirp-delete-at-point chirp-toggle-block-at-point
                          chirp-add-to-list-at-point chirp-edit-list
                          chirp-reply-at-point chirp-quote-at-point))
         (should-error (call-interactively command) :type 'user-error))))))

(ert-deftest chirp-like-updates-only-the-initiating-accounts-views ()
  (let ((chirp-tweet-state-overrides (make-hash-table :test #'equal))
        (chirp-pending-tweet-states (make-hash-table :test #'equal))
        complete redrawn)
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () 'current))
              ((symbol-function 'chirp-backend-request)
               (lambda (_args ok _fail) (setq complete ok)))
              ((symbol-function 'chirp-request-rerender)
               (lambda (buffer &rest _) (push buffer redrawn))))
      (chirp-test--with-entry
       (list :kind 'tweet :id "17" :like-count 0)
       (lambda (old)
         (setq-local chirp-view-session 'old)
         (chirp-test--with-entry
          (list :kind 'tweet :id "17" :like-count 0)
          (lambda (current)
            (setq-local chirp-view-session 'current)
            (chirp-toggle-like-at-point)
            (with-current-buffer old
              (let ((inhibit-read-only t))
                (goto-char (point-max))
                (chirp-render-insert-tweet (get-text-property (point-min) 'chirp-entry-item))
                (let ((pos (text-property-any (point-min) (point-max) 'chirp-tweet-action 'like)))
                  (should (string-suffix-p " 0" (buffer-substring-no-properties
                                                 pos (next-single-property-change
                                                      pos 'chirp-tweet-action)))))))
            (funcall complete nil nil)
            (should (plist-get (chirp-entry-at-point) :liked-p))
            (should (memq current redrawn))
            (should-not (memq old redrawn))))
         (should-not (plist-get (chirp-entry-at-point) :liked-p)))))))

(ert-deftest chirp-toggle-block-uses-the-same-key-in-both-directions ()
  "Use the quoted author's relationship and suppress duplicate in-flight writes."
  (let ((chirp-actions--block-states (make-hash-table :test #'equal))
        requests complete fail)
    (chirp-test--with-entry
     '(:kind tweet :author-handle "outer" :block-state unblocked)
     (lambda (_buffer)
       (let ((inhibit-read-only t))
         (put-text-property (point-min) (1+ (point-min)) 'chirp-subentry-item
                            '(:kind tweet :author-handle "Quoted" :block-state blocked)))
       (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () 'account))
                 ((symbol-function 'chirp-timeline-reload-primary) #'ignore)
                 ((symbol-function 'chirp-backend-clear-cache) #'ignore)
                 ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                 ((symbol-function 'chirp-x-api-request)
                  (lambda (_service path callback &rest options)
                    (should (eq (plist-get options :method) 'post))
                    (should (equal (plist-get options :form) '(("screen_name" . "quoted"))))
                    (push path requests)
                    (setq complete callback fail (plist-get options :errback)))))
         (let* ((cmd #'chirp-toggle-block-at-point)
                (label (plist-get (chirp-test-transient-suffix-plist 'chirp-dispatch "k")
                                  :description)))
           (should (equal (funcall label) "Unblock on X"))
           (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
             (call-interactively cmd)
             (should-not requests)
             (should (equal (funcall label) "Unblock on X")))
           (call-interactively cmd)
           (call-interactively cmd)
           (should (= (length requests) 1))
           (funcall fail "offline")
           (should (equal (funcall label) "Unblock on X"))
           (call-interactively cmd)
           (funcall complete nil)
           (should (equal (funcall label) "Block on X"))
           (call-interactively cmd)
           (funcall complete nil)
           (should (equal (funcall label) "Unblock on X"))
           (should (equal (nreverse requests)
                          '("1.1/blocks/destroy.json" "1.1/blocks/destroy.json"
                            "1.1/blocks/create.json")))))))))

(ert-deftest chirp-toggle-block-resolves-missing-relationship-before-writing ()
  "Read X for incomplete rows and restore state on quit, cancel, missing data, or switch."
  (let ((chirp-actions--block-states (make-hash-table :test #'equal))
        (session 'account) (confirm t) (lookups 0) lookup deferred writes saw-inhibit-quit)
    (chirp-test--with-entry
     '(:kind user :handle "Alice")
     (lambda (buffer)
       (save-window-excursion
         (switch-to-buffer buffer)
         (setq-local chirp-view-session session)
         (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () session))
                   ((symbol-function 'run-at-time)
                    (lambda (_time _repeat fn &rest args)
                      (setq deferred (lambda () (apply fn args)))
                      nil))
                   ((symbol-function 'y-or-n-p)
                    (lambda (&rest _)
                      (setq saw-inhibit-quit inhibit-quit)
                      (if (eq confirm 'quit)
                          (signal 'quit nil)
                        confirm)))
                   ((symbol-function 'chirp-x-api-request)
                    (lambda (_service path callback &rest options)
                      (if (eq (plist-get options :method) 'post)
                          (push path writes)
                        (should (equal path "1.1/friendships/lookup.json"))
                        (should (equal (plist-get options :query) '(("screen_name" . "alice"))))
                        (cl-incf lookups)
                        (setq lookup callback)))))
           (let ((cmd #'chirp-toggle-block-at-point)
                 (blocked '(((screen_name . "Alice") (connections "blocking")))))
             (cl-flet ((finish-lookup (payload)
                         (setq deferred nil)
                         (let ((inhibit-quit t))
                           (funcall lookup payload))
                         (when deferred (funcall deferred))))
               (call-interactively cmd)
               (finish-lookup nil)
               (should-not writes)
               (call-interactively cmd)
               (setq session 'other)
               (finish-lookup blocked)
               (should-not writes)
               (setq session 'account confirm nil)
               (call-interactively cmd)
               (finish-lookup blocked)
               (should-not writes)
               (should-not saw-inhibit-quit)
               (should-not (gethash (cons 'account "alice") chirp-actions--block-states))
               ;; C-g during deferred confirmation must clear pending so retry works.
               (setq confirm 'quit)
               (call-interactively cmd)
               (finish-lookup blocked)
               (should-not writes)
               (should-not (gethash (cons 'account "alice") chirp-actions--block-states))
               (setq confirm t)
               (call-interactively cmd)
               (should (= lookups 5))
               (finish-lookup blocked)
               (should (equal writes '("1.1/blocks/destroy.json")))))))))))

(ert-deftest chirp-translate-at-point-caches-and-renders-result ()
  "Translation should be stored on the current tweet and trigger a rerender."
  (clrhash chirp-tweet-state-overrides)
  (let ((chirp-translation-language "zh")
        rerendered)
    (unwind-protect
        (chirp-test--with-entry
         '(:kind tweet :id "123" :translation nil :translation-language nil)
         (lambda (_buffer)
           (cl-letf (((symbol-function 'chirp-backend-translate)
                      (lambda (tweet-id language callback &optional _errback)
                        (should (equal tweet-id "123"))
                        (should (equal language "zh"))
                        (funcall callback
                                 '(("translation" . "你好")
                                   ("destinationLanguage" . "zh"))
                                 nil)))
                     ((symbol-function 'chirp-request-rerender)
                      (lambda (_buffer _delay id)
                        (setq rerendered id))))
             (chirp-translate-at-point)
             (should (equal rerendered "123"))
             (should (equal (plist-get (chirp-entry-at-point) :translation)
                            "你好"))
             (should (equal
                      (plist-get (chirp-normalize-tweet '((id . "123") (text . "Hello")))
                                 :translation-language)
                      "zh")))))
      (clrhash chirp-tweet-state-overrides))))

(ert-deftest chirp-list-shortcuts-use-owned-lists-and-save-edited-fields ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (chirp-view-mode)
      (let ((mine '(("id" . "41") ("name" . "Friends") ("description" . "Team")
                    ("mode" . "private") ("sources" . ("owned"))))
            (other '(("id" . "42") ("name" . "Public") ("sources" . ("subscribed"))))
            requests spots)
        (let ((inhibit-read-only t))
          (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                    ((symbol-function 'chirp-render--insert-avatar)
                     (lambda (_url _size) (insert " "))))
            (let ((chirp-show-avatars t))
              (chirp-render-insert-author "Alice" "alice" nil)))
          (insert "\n")
          (chirp-render--insert-mention-handle "bob")
          (put-text-property (point-min) (point) 'chirp-entry-item
                             '(:kind tweet :author-handle "alice"))
          (dolist (label '(" " "Alice" "@alice" "@bob"))
            (goto-char (point-min))
            (search-forward label)
            (push (cons (match-beginning 0) (if (equal label "@bob") "bob" "alice")) spots)))
        (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () 'account))
                  ((symbol-function 'run-at-time)
                   (lambda (_delay _repeat fn &rest args) (apply fn args)))
                  ((symbol-function 'chirp-backend-lists)
                   (lambda (ok &rest _) (funcall ok (list other mine) nil)))
                  ((symbol-function 'completing-read)
                   (lambda (prompt choices &rest args)
                     (if (string-prefix-p "List" prompt)
                         (progn (should (= (length choices) 1)) (caar choices))
                       (should (equal (car (last args)) "private"))
                       "private")))
                  ((symbol-function 'read-string)
                   (lambda (_prompt initial &rest _) (if (equal initial "Team") "" initial)))
                  ((symbol-function 'chirp-x-api-request)
                   (lambda (service path ok &rest options)
                     (should (eq service 'web))
                     (should (eq (plist-get options :method) 'post))
                     (push (cons path (plist-get options :form)) requests)
                     (funcall ok mine))))
          (dolist (spot spots)
            (goto-char (car spot))
            (should (string-match-p "x \\+: list member" (get-text-property (point) 'help-echo)))
            (call-interactively #'chirp-add-to-list-at-point)
            (should (equal (car requests)
                           `("1.1/lists/members/create.json"
                             ("list_id" . "41") ("screen_name" . ,(cdr spot))))))
          (setq chirp--timeline-kind '(list "41" "Friends"))
          (call-interactively #'chirp-edit-list)
          (should (equal (car requests) '("1.1/lists/update.json"
                                           ("list_id" . "41") ("description" . ""))))
          (setq chirp--timeline-kind '(list "42" "Public"))
          (call-interactively #'chirp-edit-list)
          (should (length= requests 5)))))))

(ert-deftest chirp-list-cancellation-leaves-the-view-and-account-untouched ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (chirp-view-mode)
      (let ((origin (current-buffer))
            (item '(("id" . "41") ("name" . "Friends") ("mode" . "private")
                    ("sources" . ("owned"))))
            receive resume prompt)
        (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () 'account))
                  ((symbol-function 'chirp-backend-lists)
                   (lambda (callback &rest _) (setq receive callback)))
                  ((symbol-function 'run-at-time)
                   (lambda (_delay _repeat fn &rest args)
                     (setq resume (lambda () (apply fn args)))))
                  ((symbol-function 'read-string) (lambda (_ initial &rest _) initial))
                  ((symbol-function 'completing-read)
                   (lambda (label &rest _)
                     (should (eq (current-buffer) origin))
                     (setq prompt label)
                     (keyboard-quit)))
                  ((symbol-function 'chirp-backend-request)
                   (lambda (&rest _) (ert-fail "A cancelled edit sent a request"))))
          (dolist (kind '(home (list "41" "Friends")))
            (setq chirp--timeline-kind kind prompt nil resume nil)
            (call-interactively #'chirp-edit-list)
            (with-temp-buffer (funcall receive (list item) nil))
            (should-not prompt)
            (funcall resume)
            (should (string-prefix-p (if (eq kind 'home) "List" "Visibility") prompt))
            (should (eq (current-buffer) origin))))))))

(ert-deftest chirp-auto-translation-is-opt-in-and-quotes-use-their-own-language ()
  (should-not (eval (car (get 'chirp-auto-translate-except 'standard-value)) t))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((chirp-auto-translate-except nil)
             (chirp-translation-language "zh")
             (chirp-tweet-state-overrides (make-hash-table :test #'equal))
             (quote-tweet (list :kind 'tweet :id "18" :author-handle "writer" :language "ja"
                                :text "こんにちは" :translation nil :translation-language nil))
             (tweet (list :kind 'tweet :id "19" :language "zh" :text "看这条"
                          :quoted-tweet quote-tweet))
             requests)
        (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () 'account))
                  ((symbol-function 'window-end) (lambda (&rest _) (point-max)))
                  ((symbol-function 'chirp-request-rerender) #'ignore)
                  ((symbol-function 'chirp-backend-translate)
                   (lambda (id _language ok &optional _fail)
                     (push id requests)
                     (funcall ok '(("translation" . "你好")) nil))))
          (setq chirp-view-session 'account)
          (chirp-timeline--render (current-buffer) "For You" #'ignore (list tweet) :kind 'home)
          (run-hook-with-args 'window-scroll-functions (selected-window) (point-min))
          (should-not chirp-actions--translation-timer)
          (chirp-actions--translate-visible (current-buffer))
          (should-not requests)
          (setq chirp-auto-translate-except '("zh"))
          (chirp-actions--translate-visible (current-buffer))
          (chirp-actions--translate-visible (current-buffer))
          (should (equal requests '("18")))
          (should (equal (plist-get quote-tweet :translation) "你好")))))))

(ert-deftest chirp-auto-translation-follows-visible-languages-and-reuses-requests ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (chirp-view-mode)
      (setq chirp-view-session 'account)
      (let ((chirp-auto-translate-except '("EN" "zh"))
            (chirp-translation-language "zh")
            (chirp-backend--read-cache (make-hash-table :test #'equal))
            (chirp-backend--pending-read-requests (make-hash-table :test #'equal))
            (chirp-tweet-state-overrides (make-hash-table :test #'equal))
            (inhibit-read-only t) visible-end callback sends scheduled)
        (cl-loop for code in '("en-GB" "zh-Hans" "und" nil "ja" "fr")
                 for index from 1
                 for tweet = (chirp-normalize-tweet
                              `(("rest_id" . ,(number-to-string index))
                                ("legacy" . (("lang" . ,code) ("full_text" . "sample")))))
                 do (when (equal code "fr") (setq visible-end (point)))
                 (insert (propertize "p" 'chirp-entry-item tweet 'chirp-entry-start t)
                         (propertize "ost\n" 'chirp-entry-item tweet)))
        (goto-char (point-min))
        (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () 'account))
                  ((symbol-function 'window-end) (lambda (&rest _) visible-end))
                  ((symbol-function 'run-with-idle-timer)
                   (lambda (_delay _repeat fn &rest args)
                     (setq scheduled (lambda () (apply fn args)))))
                  ((symbol-function 'chirp-request-rerender) #'ignore)
                  ((symbol-function 'chirp-x-api-request)
                   (lambda (_service path ok &rest _)
                     (push path sends)
                     (setq callback ok))))
          (run-hook-with-args 'window-scroll-functions (selected-window) (point-min))
          (funcall scheduled)
          (funcall scheduled)
          (should (length= sends 1))
          (should (string-match-p "tweetId=5," (car sends)))
          (goto-char (chirp-entry-position-by-id "5"))
          (call-interactively (key-binding (kbd "t")))
          (should (length= sends 1))
          (funcall callback '(("translation" . "译文") ("destinationLanguage" . "zh")))
          (should (equal (plist-get (chirp-entry-at-point) :translation) "译文"))
          (setq visible-end (point-max))
          (funcall scheduled)
          (should (string-match-p "tweetId=6," (car sends)))
          (push "fr" chirp-auto-translate-except)
          (funcall callback '(("translation" . "过期结果")))
          (should-not (plist-get (chirp-normalize-tweet '((id . "6") (text . "sample")))
                                 :translation)))))))

(ert-deftest chirp-auto-translation-omits-identical-and-exempt-results ()
  "Incorrect post language tags should not produce redundant translations."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((chirp-auto-translate-except '("zh" "en"))
             (chirp-translation-language "zh")
             (chirp-tweet-state-overrides (make-hash-table :test #'equal))
             (posts (cl-loop for (id code text) in '(("1" "ja" "老哥屌啊")
                                                     ("2" "ja" "模特是哪位呢")
                                                     ("3" "zh_TW" "這是中文")
                                                     ("4" "ja" "こんにちは"))
                             collect (chirp-normalize-tweet
                                      `((rest_id . ,id) (legacy . ((lang . ,code)
                                                                   (full_text . ,text)))))))
             requests)
        (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () 'account))
                  ((symbol-function 'window-end) (lambda (&rest _) (point-max)))
                  ((symbol-function 'chirp-backend-translate)
                   (lambda (id _target ok &optional _fail)
                     (push id requests)
                     (pcase-let ((`(,source ,text)
                                  (pcase id
                                    ("1" '("ja" "老哥屌啊"))
                                    ("2" '("zh-CN" "模特是哪一位呢"))
                                    ("4" '("ja" "你好")))))
                       (funcall ok `((sourceLanguage . ,source) (translation . ,text)
                                     (destinationLanguage . "zh-CN")) nil)))))
          (setq chirp-view-session 'account)
          (chirp-timeline--render (current-buffer) "For You" #'ignore posts :kind 'home)
          (chirp-actions--translate-visible (current-buffer))
          (cancel-timer chirp--rerender-timer)
          (chirp--run-pending-redraw (current-buffer))
          (chirp-actions--translate-visible (current-buffer))
          (should (equal (nreverse requests) '("1" "2" "4")))
          (should (= (how-many "^Translation" (point-min) (point-max)) 1))
          (should (string-search "Translation · zh-CN\n你好" (buffer-string)))
          (should-not (string-search "模特是哪一位呢" (buffer-string))))))))

(ert-deftest chirp-dispatch-uses-toggle-actions-for-stateful-tweet-actions ()
  "The Chirp transient should expose organized views, dynamic toggles, and `:inapt-if'."
  (cl-labels ((suffix-props (key)
                (chirp-test-transient-suffix-plist 'chirp-dispatch key)))
    (dolist (binding '(("h" . chirp-switch-timeline)
                       ("s" . chirp-add-timeline)
                       ("i" . chirp-notifications)
                       ("b" . chirp-bookmarks)
                       ("L" . chirp-likes)
                       ("u" . chirp-me)
                       ("@" . chirp-profile)
                       ("M" . chirp-list)
                       ("/" . chirp-search)
                       ("TAB" . chirp-cycle-subview)
                       ("c" . chirp-compose-post)
                       ("r" . chirp-reply-at-point)
                       ("Q" . chirp-quote-at-point)
                       ("v" . chirp-open-last-sent)
                       ("l" . chirp-toggle-like-at-point)
                       ("R" . chirp-toggle-retweet-at-point)
                       ("B" . chirp-toggle-bookmark-at-point)
                       ("t" . chirp-translate-at-point)
                       ("a" . chirp-open-author-at-point)
                       ("f" . chirp-toggle-follow-user-at-point)
                       ("+" . chirp-add-to-list-at-point)
                       ("e" . chirp-edit-list)
                       ("k" . chirp-toggle-block-at-point)
                       ("m" . chirp-open-primary-media)
                       ("D" . chirp-media-download-at-point)
                       ("y" . chirp-copy-url-at-point)
                       ("o" . chirp-browse-at-point)
                       ("S" . chirp-thread-add-spam-rule)
                       ("F" . chirp-thread-edit-spam-rules)
                       ("d" . chirp-delete-at-point)
                       ("I" . chirp-login)
                       ("O" . chirp-logout)))
      (should (eq (plist-get (suffix-props (car binding)) :command)
                  (cdr binding))))
    (should-error (transient-get-suffix 'chirp-dispatch "K"))
    (should-error (transient-get-suffix 'chirp-dispatch "U"))
    (should-error (transient-get-suffix 'chirp-dispatch "T"))
    ;; Dynamic descriptions and context-aware `:inapt-if' predicates.
    (let ((chirp-actions--last-sent nil)
          (chirp-backend--viewer-identity nil)
          (chirp-actions--block-states (make-hash-table :test #'equal)))
      (chirp-test--with-entry
       '(:kind tweet :id "10" :author-handle "alice" :url "https://x.com/alice/status/10"
         :liked-p t :retweeted-p t :bookmarked-p t :author-following-p t
         :media ((:type "photo" :url "https://pbs.twimg.com/media/1.jpg")))
       (lambda (_buf)
         (should (equal (funcall (plist-get (suffix-props "l") :description)) "Unlike"))
         (should (equal (funcall (plist-get (suffix-props "R") :description)) "Undo retweet"))
         (should (equal (funcall (plist-get (suffix-props "B") :description)) "Remove bookmark"))
         (should (equal (funcall (plist-get (suffix-props "f") :description)) "Unfollow"))
         (should-not (funcall (plist-get (suffix-props "l") :inapt-if)))
         (should-not (funcall (plist-get (suffix-props "t") :inapt-if)))
         (should-not (funcall (plist-get (suffix-props "a") :inapt-if)))
         (should-not (funcall (plist-get (suffix-props "f") :inapt-if)))
         (should-not (funcall (plist-get (suffix-props "m") :inapt-if)))
         (should-not (funcall (plist-get (suffix-props "D") :inapt-if)))
         (should-not (funcall (plist-get (suffix-props "y") :inapt-if)))
         (should (funcall (plist-get (suffix-props "v") :inapt-if)))))
      (chirp-test--with-entry
       '(:kind tweet :id "11" :author-handle "me" :author-self-p t)
       (lambda (_buf)
         (should (equal (funcall (plist-get (suffix-props "l") :description)) "Like"))
         (should (equal (funcall (plist-get (suffix-props "B") :description)) "Bookmark"))
         (should (funcall (plist-get (suffix-props "f") :inapt-if)))
         (should (funcall (plist-get (suffix-props "k") :inapt-if)))
         (should (funcall (plist-get (suffix-props "m") :inapt-if)))
         (should (funcall (plist-get (suffix-props "D") :inapt-if)))
         (should-not (funcall (plist-get (suffix-props "d") :inapt-if)))))
      (with-temp-buffer
        (chirp-view-mode)
        (should (funcall (plist-get (suffix-props "l") :inapt-if)))
        (should (funcall (plist-get (suffix-props "t") :inapt-if)))
        (should (funcall (plist-get (suffix-props "a") :inapt-if)))
        (should (funcall (plist-get (suffix-props "f") :inapt-if)))
        (should (funcall (plist-get (suffix-props "+") :inapt-if)))
        (should (funcall (plist-get (suffix-props "k") :inapt-if)))
        (should (funcall (plist-get (suffix-props "m") :inapt-if)))
        (should (funcall (plist-get (suffix-props "y") :inapt-if)))
        (should (funcall (plist-get (suffix-props "o") :inapt-if)))))))

(ert-deftest chirp-copy-url-at-point-copies-canonical-url ()
  "Copy action should copy the canonical x.com URL of the tweet at point."
  (let (captured-url last-message)
    (chirp-test--with-entry
     '(:kind tweet
       :id "123"
       :author-handle "alice"
       :url "https://x.com/alice/status/123")
     (lambda (_buffer)
       (cl-letf (((symbol-function 'kill-new)
                  (lambda (text &optional _replace)
                    (setq captured-url text)))
                 ((symbol-function 'message)
                  (lambda (format-string &rest args)
                    (setq last-message (apply #'format format-string args)))))
         (chirp-copy-url-at-point)
         (should (equal captured-url "https://x.com/alice/status/123"))
         (should (equal last-message
                        "Copied https://x.com/alice/status/123")))))))

(ert-deftest chirp-compose-reuses-count-until-draft-changes ()
  (pcase-let ((`(,draft . ,source) (chirp-test--make-compose-buffer "Hi")))
    (unwind-protect
        (with-current-buffer draft
          (let ((calls 0) (chirp-compose--count-cache nil))
            (cl-letf (((symbol-function 'chirp-backend-tweet-weighted-length)
                       (lambda (text) (cl-incf calls) (length text))))
              (should (equal (chirp-compose--count-label) " 2/280"))
              (goto-char chirp-compose-body-end-marker)
              (chirp-compose--count-label)
              (should (= calls 1))
              (insert "!")
              (should (equal (chirp-compose--count-label) " 3/280"))
              (should (= calls 2)))))
      (kill-buffer draft)
      (kill-buffer source))))

(ert-deftest chirp-toggle-like-previews-and-settles-across-views ()
  (dolist (success '(nil t))
    (let ((chirp-pending-tweet-states (make-hash-table :test #'equal))
          (chirp-tweet-state-overrides (make-hash-table :test #'equal))
          (raw '((id . "321") (text . "Example") (metrics (likes . 10))))
          done fail)
      (cl-labels ((show (buffer)
                    (let ((tweet (chirp-normalize-tweet raw)))
                      (with-current-buffer buffer
                        (setq-local chirp--rerender-function
                                    (lambda ()
                                      (let ((inhibit-read-only t))
                                        (erase-buffer)
                                        (chirp-render-insert-tweet tweet)
                                        (goto-char (point-min)))))
                        (funcall chirp--rerender-function))))
                  (likes (buffer)
                    (with-current-buffer buffer
                      (let ((start (text-property-any (point-min) (point-max) 'chirp-tweet-action 'like)))
                        (buffer-substring-no-properties
                         start (next-single-property-change start 'chirp-tweet-action))))))
        (cl-letf (((symbol-function 'chirp-backend-request)
                   (lambda (_args ok err) (setq done ok fail err)))
                  ((symbol-function 'chirp-request-rerender)
                   (lambda (buf &rest _) (with-current-buffer buf (funcall chirp--rerender-function)))))
          (with-temp-buffer
            (chirp-view-mode)
            (let ((first (current-buffer)))
              (show first)
              (chirp-toggle-like-at-point)
              (should (string-suffix-p " 11" (likes first)))
              (with-temp-buffer
                (chirp-view-mode)
                (show (current-buffer))
                (should (string-suffix-p " 11" (likes (current-buffer))))
                (if success (funcall done nil nil) (funcall fail "Rejected"))
                (dolist (buf (list first (current-buffer)))
                  (should (string-suffix-p (if success " 11" " 10") (likes buf)))
                  (with-current-buffer buf
                    (should (eq (plist-get (chirp-entry-at-point) :liked-p) success))))))))))))

(ert-deftest chirp-view-mode-binds-direct-action-shortcuts ()
  "High-frequency actions should be directly bound, while risky/admin ones stay in `x'."
  (dolist (binding '(("c" . chirp-compose-post)
                     ("r" . chirp-reply-at-point)
                     ("Q" . chirp-quote-at-point)
                     ("R" . chirp-toggle-retweet-at-point)
                     ("l" . chirp-toggle-like-at-point)
                     ("B" . chirp-toggle-bookmark-at-point)
                     ("t" . chirp-translate-at-point)
                     ("a" . chirp-open-author-at-point)
                     ("f" . chirp-toggle-follow-user-at-point)
                     ("m" . chirp-open-primary-media)
                     ("D" . chirp-media-download-at-point)
                     ("y" . chirp-copy-url-at-point)
                     ("i" . chirp-notifications)
                     ("o" . chirp-browse-at-point)
                     ("TAB" . chirp-toggle-expand-at-point)
                     ("<backtab>" . chirp-cycle-subview)
                     ("x" . chirp-dispatch)
                     ("?" . chirp-dispatch)))
    (should (eq (lookup-key chirp-view-mode-map (kbd (car binding)))
                (cdr binding))))
  (dolist (removed '("k" "e" "S" "T" "A"))
    (should-not (lookup-key chirp-view-mode-map (kbd removed)))))

(ert-deftest chirp-tab-toggles-show-more-without-switching-timelines ()
  "TAB should expand and collapse folded posts and quotes instead of picking timelines."
  (let* ((long-body (concat (make-string 285 ?a) " TAIL-OUTER"))
         (long-quote (concat (make-string 145 ?b) " TAIL-QUOTE"))
         (outer (list :kind 'tweet :id "1" :author-name "Alice" :author-handle "alice"
                      :text long-body
                      :quoted-tweet (list :kind 'tweet :id "2" :author-name "Bob"
                                          :author-handle "bob" :text long-quote)))
         (short (list :kind 'tweet :id "3" :author-name "Carol" :author-handle "carol"
                      :text "Short post"))
         (picked nil))
    (with-temp-buffer
      (chirp-view-mode)
      (setq-local chirp--timeline-kind 'home)
      (let ((inhibit-read-only t))
        (chirp-render-insert-tweet-list (list outer short)))
      (cl-letf (((symbol-function 'chirp-timeline-pick) (lambda (&rest _) (setq picked t)))
                ((symbol-function 'chirp-media-prefetch-article-body) #'ignore))
        ;; On the folded outer post body (not directly on "Show more"), TAB expands & collapses it.
        (chirp-goto-entry-id "1")
        (should-not (string-search "TAIL-OUTER" (buffer-string)))
        (call-interactively (key-binding (kbd "TAB")))
        (should (string-search "TAIL-OUTER" (buffer-string)))
        (should-not (string-search "TAIL-QUOTE" (buffer-string)))
        (call-interactively (key-binding (kbd "TAB")))
        (should-not (string-search "TAIL-OUTER" (buffer-string)))
        ;; On the quoted post body, TAB toggles only the quote independently.
        (goto-char (point-min))
        (search-forward "@bob")
        (call-interactively (key-binding (kbd "TAB")))
        (should (string-search "TAIL-QUOTE" (buffer-string)))
        (should-not (string-search "TAIL-OUTER" (buffer-string)))
        (call-interactively (key-binding (kbd "TAB")))
        (should-not (string-search "TAIL-QUOTE" (buffer-string)))
        ;; On an ordinary short post in a timeline, TAB must not open the timeline picker.
        (chirp-goto-entry-id "3")
        (call-interactively (key-binding (kbd "TAB")))
        (should-not picked)))
    ;; In a search view containing only a long post, S-TAB still switches Top <-> Latest.
    (let ((products nil))
      (with-temp-buffer
        (cl-letf (((symbol-function 'chirp-display-buffer) #'ignore)
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                  ((symbol-function 'chirp-media-prefetch-article-body) #'ignore)
                  ((symbol-function 'chirp-backend-search)
                   (lambda (_query ok _fail _limit _cursor &optional product)
                     (push (or product "Top") products)
                     (funcall ok (list outer) nil))))
          (chirp-timeline-open-search "emacs" (current-buffer))
          (should (equal chirp--view-title "Search: emacs"))
          (chirp-goto-entry-id "1")
          ;; TAB toggles the long post without switching Top -> Latest.
          (call-interactively (key-binding (kbd "TAB")))
          (should (string-search "TAIL-OUTER" (buffer-string)))
          (should (equal chirp--view-title "Search: emacs"))
          ;; S-TAB switches Top -> Latest -> Top directly from inside the long post.
          (call-interactively (key-binding (kbd "<backtab>")))
          (should (equal chirp--view-title "Search (Latest): emacs"))
          (call-interactively (key-binding (kbd "<backtab>")))
          (should (equal chirp--view-title "Search: emacs"))
          (should (equal (nreverse products) '("Top" "Latest" "Top"))))))))

(ert-deftest chirp-compose-quote-places-card-below-body ()
  "Quote buffers should leave one editable blank line above the quoted card."
  (pcase-let* ((chirp-show-premium-badges t)
               (`(,compose ,source ,foreign)
                (chirp-test--open-compose-from-foreign-current-buffer
                 'quote
                 (list :kind 'tweet
                       :id "123"
                       :author-name "Alice"
                       :author-handle "alice"
                       :author-blue-verified-p t
                       :text "First line\nSecond line"
                       :url "https://x.com/alice/status/123"
                       :media '((:type "photo") (:type "photo"))))))
    (unwind-protect
        (with-current-buffer compose
          (should (= (point) (point-min)))
          (should (= (marker-position chirp-compose-body-start-marker) (point-min)))
          (should (string-prefix-p "\n\n── Quoting @alice ──\n▎ Alice ✪ @alice · 2 photos\n"
                                   (buffer-string)))
          (should (string-match-p "C-c C-c" (chirp-compose--header-line)))
          (should (string-match-p "▎ First line\n▎ Second line" (buffer-string)))
          (should-not (string-match-p "https://x.com/alice/status/123" (buffer-string)))
          (should-not (string-match-p "No images attached" (buffer-string)))
          ;; Leaving line 1 blank and typing on the blank line above the card should work.
          (forward-line 1)
          (insert "On line 2")
          (should (equal (chirp-compose--body-text) "On line 2"))
          (should (string-prefix-p " 9/280" (chirp-compose--count-label)))
          (goto-char (marker-position chirp-compose-body-end-marker))
          (insert "!")
          (should (equal (chirp-compose--body-text) "On line 2!")))
      (dolist (buffer (list compose source foreign))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest chirp-compose-reply-shows-parent-card-above-editable-body ()
  "Reply buffers should render the parent tweet card above the editable body."
  (pcase-let* ((`(,compose ,source ,foreign)
                (chirp-test--open-compose-from-foreign-current-buffer
                 'reply
                 (list :kind 'tweet
                       :id "456"
                       :author-name "Bob"
                       :author-handle "bob"
                       :text "Hello thread"
                       :url "https://x.com/bob/status/456"))))
    (unwind-protect
        (with-current-buffer compose
          (let ((body-start (marker-position chirp-compose-body-start-marker)))
            (should (> body-start (point-min)))
            (let ((header (buffer-substring-no-properties (point-min) body-start)))
              (should (string-match-p "▎ Bob @bob" header))
              (should (string-match-p "↳ Replying to @bob" header)))
            (insert "Agreed")
            (should (equal (chirp-compose--current-body) "Agreed"))))
      (dolist (buffer (list compose source foreign))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest chirp-compose-attachments-section-is-hidden-when-empty ()
  "Compose buffers should show the Images section only while images are attached."
  (pcase-let ((`(,compose . ,source) (chirp-test--make-compose-buffer ""))
              (file (make-temp-file "chirp-attach-" nil ".png")))
    (with-temp-file file (insert "png"))
    (unwind-protect
        (with-current-buffer compose
          (chirp-compose--refresh-display)
          (should-not (string-match-p "Images" (buffer-string)))
          (chirp-compose--add-attachment file t)
          (should (string-match-p "Images (1/4)" (buffer-string)))
          (should (string-match-p "Clipboard image (PNG)" (buffer-string)))
          (chirp-compose-remove-image)
          (should-not (string-match-p "Images" (buffer-string))))
      (when (buffer-live-p compose) (kill-buffer compose))
      (when (buffer-live-p source) (kill-buffer source))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest chirp-compose-attachments-pad-graphical-thumbnails ()
  "Compose attachment previews should add vertical spacing on graphical displays."
  (let ((chirp-compose-attachments '("/tmp/one.png" "/tmp/two.png"))
        (chirp-compose-temp-attachments nil))
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
              ((symbol-function 'create-image) (lambda (&rest _) nil)))
      (let* ((text (chirp-compose--attachments-string))
             (first-nl (string-match "\n" text))
             (second-nl (string-match "\n" text (1+ first-nl))))
        (should (equal (get-text-property first-nl 'line-spacing text)
                       chirp-render-media-line-spacing))
        (should (equal (get-text-property second-nl 'line-spacing text)
                       chirp-render-media-line-spacing))))
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) nil)))
      (let* ((text (chirp-compose--attachments-string))
             (first-nl (string-match "\n" text)))
        (should-not (get-text-property first-nl 'line-spacing text))))))

(ert-deftest chirp-compose-cancel-confirms-only-for-nonempty-drafts ()
  "Cancelling an empty draft should not prompt, while non-empty drafts should confirm."
  (pcase-let ((`(,empty . ,source-a) (chirp-test--make-compose-buffer "   "))
              (`(,filled . ,source-b) (chirp-test--make-compose-buffer "Unsent thought")))
    (let ((prompted nil))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'yes-or-no-p)
                       (lambda (_prompt) (setq prompted t) nil)))
              (with-current-buffer empty
                (chirp-compose-cancel))
              (should-not prompted)
              (should-not (buffer-live-p empty))
              (with-current-buffer filled
                (chirp-compose-cancel))
              (should prompted)
              (should (buffer-live-p filled)))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t)))
              (with-current-buffer filled
                (chirp-compose-cancel))
              (should-not (buffer-live-p filled))))
        (dolist (buf (list empty source-a filled source-b))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest chirp-compose-clipboard-backend-falls-back-to-osascript-on-macos ()
  "macOS image paste should fall back to built-in osascript when pngpaste is missing."
  (let ((system-type 'darwin))
    (cl-letf (((symbol-function 'executable-find) (lambda (_name) nil)))
      (let ((backend (chirp-compose--clipboard-image-backend)))
        (should (eq (plist-get backend :kind) 'filearg))
        (should (equal (plist-get backend :program) "/usr/bin/osascript"))
        (should (equal (plist-get backend :extension) ".png"))))))

(ert-deftest chirp-compose-does-not-send-old-draft-as-another-session ()
  (save-window-excursion
    (let ((token "first") (csrf "original") draft sent)
      (cl-letf (((symbol-function 'chirp-x-credentials)
                 (lambda () (list :auth-token token :ct0 csrf)))
                ((symbol-function 'chirp-backend-compose)
                 (lambda (&rest _) (setq sent t))))
        (unwind-protect
            (progn
              (chirp-compose-post)
              (setq draft (current-buffer))
              (insert "Private draft")
              (setq token "second")
              (should-error (chirp-compose-send) :type 'user-error)
              (should-not sent)
              (should-not buffer-read-only)
              (should (equal (chirp-compose--body-text) "Private draft"))
              (setq token "first" csrf "renewed")
              (chirp-compose-send)
              (should sent))
          (when (buffer-live-p draft) (kill-buffer draft)))))))

(ert-deftest chirp-compose-success-keeps-the-view-and-opens-the-returned-id ()
  (let ((session 'mine) chirp-actions--last-sent opened)
    (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () session))
              ((symbol-function 'chirp-thread-open) (lambda (id &rest _) (setq opened id)))
              ((symbol-function 'chirp-backend-compose)
               (lambda (&rest args) (funcall (plist-get args :callback) '(:id "52") nil))))
      (dolist (kind '(post reply quote))
        (pcase-let ((`(,draft . ,source) (chirp-test--make-compose-buffer "hello")))
          (unwind-protect
              (progn
                (with-current-buffer source
                  (setq-local chirp--refresh-function (lambda () (ert-fail "Reloaded source"))))
                (with-current-buffer draft
                  (setq chirp-compose-kind kind chirp-compose-target-id "12")
                  (chirp-compose-send))
                (chirp-open-last-sent)
                (should (equal opened "52")))
            (kill-buffer source))))
      (setq session 'other)
      (should-error (chirp-open-last-sent) :type 'user-error))))

(ert-deftest chirp-protected-posts-and-reply-restrictions-disable-relevant-actions ()
  (let* ((author '((screenName . "alice") (name . "Alice") (privacy (protected . t))))
         (post `((rest_id . "17") (legacy (full_text . "test")) (author . ,author)))
         (raw `((tweet . ,post) (limitedActionResults (limited_actions ((action . "Reply"))))))
         (tweet (chirp-normalize-tweet raw)))
    (should (chirp-tweet-like-p raw))
    (should (equal (plist-get tweet :id) "17"))
    (chirp-test--with-entry
     tweet
     (lambda (_)
       (dolist (cmd '(chirp-reply-at-point chirp-quote-at-point chirp-toggle-retweet-at-point))
         (should-error (call-interactively cmd) :type 'user-error))))
    (with-temp-buffer
      (chirp-render-insert-tweet tweet)
      (dolist (action '(reply quote retweet))
        (should-not (text-property-any (point-min) (point-max) 'chirp-tweet-action action)))
      (should (text-property-any (point-min) (point-max) 'chirp-tweet-action 'like)))))

(ert-deftest chirp-confirmed-delete-removes-post-from-open-timelines-and-refresh ()
  (save-window-excursion
    (with-temp-buffer
      (let ((view (current-buffer))
            (chirp-deleted-posts (make-hash-table :test #'equal))
            (page '((:kind tweet :id "1" :author-self-p t)
                    (:kind tweet :id "2" :author-handle "other"
                     :quoted-tweet (:kind tweet :id "1" :text "old quote"))))
            accept fail)
        (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () 'mine))
                  ((symbol-function 'chirp-backend-viewer-handle) (lambda () "me"))
                  ((symbol-function 'chirp-backend-feed)
                   (lambda (ok &rest _) (funcall ok page nil)))
                  ((symbol-function 'chirp-render-prepare-tweets) #'ignore)
                  ((symbol-function 'chirp-request-rerender)
                   (lambda (buffer &rest _) (with-current-buffer buffer (funcall chirp--rerender-function))))
                  ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                  ((symbol-function 'chirp-backend-request)
                   (lambda (args ok err)
                     (should (equal args '("delete" "1")))
                     (setq accept ok fail err))))
          (chirp-timeline--open 'home :buffer view)
          (should (chirp-goto-entry-id "2"))
          (should-error (chirp-delete-at-point) :type 'user-error)
          (should (chirp-goto-entry-id "1"))
          (chirp-delete-at-point)
          (funcall fail "offline")
          (should (chirp-entry-position-by-id "1"))
          (chirp-delete-at-point)
          (funcall accept nil nil)
          (should-not (chirp-entry-position-by-id "1"))
          (should-not (string-match-p "old quote" (buffer-string)))
          (funcall chirp--refresh-function)
          (should-not (chirp-entry-position-by-id "1"))
          (should (chirp-entry-position-by-id "2")))))))

(ert-deftest chirp-bookmark-row-removes-enclosing-post-without-viewer-flag ()
  (let ((chirp-pending-tweet-states (make-hash-table :test #'equal)) write)
    (chirp-test--with-entry
     '(:kind tweet :id "17")
     (lambda (_)
       (setq-local chirp--timeline-kind 'bookmarks)
       (let ((inhibit-read-only t))
         (put-text-property (point) (1+ (point)) 'chirp-subentry-item '(:kind tweet :id "18")))
       (cl-letf (((symbol-function 'chirp-backend-request)
                  (lambda (args &rest _) (setq write args))))
         (call-interactively (key-binding (kbd "B")))
         (should (equal write '("unbookmark" "17"))))))))

(ert-deftest chirp-list-prefix-removes-the-selected-author ()
  (let (write)
    (chirp-test--with-entry
     '(:kind tweet :author-handle "alice")
     (lambda (_)
       (cl-letf (((symbol-function 'chirp-x-session-key) (lambda () 'account))
                 ((symbol-function 'chirp-timeline-select-list)
                  (lambda (ok owned &rest _) (should owned) (funcall ok '((id . "4")))))
                 ((symbol-function 'chirp-x-api-request)
                  (lambda (_ path _ok &rest options) (setq write (cons path (plist-get options :form))))))
         (let ((current-prefix-arg '(4))) (call-interactively #'chirp-add-to-list-at-point))
         (should (equal write '("1.1/lists/members/destroy.json"
                                ("list_id" . "4") ("screen_name" . "alice")))))))))

(ert-deftest chirp-compose-header-uses-shared-card-rail-and-section-labels ()
  "Reply and quote compose buffers should render labeled target cards with shared rail."
  (save-window-excursion
    (let ((target (chirp-test-make-tweet :id "77" :author-name "Alice"
                                         :author-handle "alice" :text "Original note")))
      (with-temp-buffer
        (chirp-view-mode)
        (switch-to-buffer (current-buffer))
        (chirp-compose-open 'reply target)
        (should (string-match-p "── ↳ Replying to @alice ──" (buffer-string)))
        (should (string-match-p "▎" (buffer-string)))
        (should (< (string-search "Original note" (buffer-string))
                   (marker-position chirp-compose-body-start-marker))))
      (with-temp-buffer
        (chirp-view-mode)
        (switch-to-buffer (current-buffer))
        (chirp-compose-open 'quote target)
        (should (string-match-p "── Quoting @alice ──" (buffer-string)))
        (should (string-match-p "▎" (buffer-string)))
        (should (> (string-search "Original note" (buffer-string))
                   (marker-position chirp-compose-body-end-marker)))))))

;;; chirp-actions-test.el ends here
