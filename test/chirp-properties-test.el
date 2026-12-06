;;; chirp-properties-test.el --- Deterministic property tests for Chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'chirp-test-helpers
         (expand-file-name "chirp-test-helpers"
                           (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name))))
(require 'chirp)

(defvar chirp-prop--seed 20261206
  "Current state of the deterministic xorshift29 generator.")

(defun chirp-prop--next ()
  "Advance `chirp-prop--seed' and return a positive 29-bit fixnum."
  (let ((x chirp-prop--seed))
    (setq x (logand (logxor x (ash x 13)) #x1fffffff))
    (setq x (logand (logxor x (ash x -17)) #x1fffffff))
    (setq x (logand (logxor x (ash x 5)) #x1fffffff))
    (when (zerop x) (setq x 1))
    (setq chirp-prop--seed x)))

(defun chirp-prop--int (n)
  "Return a deterministic integer in `[0, N)'."
  (if (<= n 0) 0 (mod (chirp-prop--next) n)))

(defun chirp-prop--bool (&optional num den)
  "Return non-nil with probability NUM/DEN (default 1/2)."
  (< (chirp-prop--int (or den 2)) (or num 1)))

(defun chirp-prop--pick (seq)
  "Return a deterministic element from SEQ."
  (elt seq (chirp-prop--int (length seq))))

(defun chirp-prop--make-tweet (id &rest props)
  "Build a deterministic normalized tweet with ID and override PROPS."
  (let* ((handle (or (plist-get props :author-handle) (format "user_%s" id)))
         (text (or (plist-get props :text) (format "Post %s" id)))
         (tweet (list :kind 'tweet :id id :text text
                      :raw-text (or (plist-get props :raw-text) text)
                      :author-name (or (plist-get props :author-name) (format "User %s" id))
                      :author-handle handle
                      :url (format "https://x.com/%s/status/%s" handle id)
                      :conversation-id (or (plist-get props :conversation-id) "100")
                      :like-count 1 :retweet-count 0 :reply-count 0
                      :quote-count 0 :bookmark-count 0)))
    (while props
      (setq tweet (plist-put tweet (car props) (cadr props))
            props (cddr props)))
    tweet))

(defun chirp-prop--buffer-snapshot (buffer)
  "Return comparable `(TEXT FIT-SEPARATORS OVERLAYS)' for BUFFER."
  (with-current-buffer buffer
    (let* ((text (copy-sequence (buffer-string)))
           (len (length text)) (pos 0) fit-seps)
      (while (< pos len)
        (let ((next (next-single-property-change pos 'chirp-render--fit text len))
              (fit (get-text-property pos 'chirp-render--fit text)))
          (when fit
            (let ((args (nth 3 fit)))
              (push (list pos next (plist-get (car args) :id)
                          (plist-get (cdr args) :separator))
                    fit-seps)))
          (setq pos next)))
      (remove-text-properties 0 len '(chirp-render--fit nil) text)
      (list text (nreverse fit-seps)
            (cl-loop for ov in (sort (copy-sequence (overlays-in (point-min) (point-max)))
                                     (lambda (a b)
                                       (or (< (overlay-start a) (overlay-start b))
                                           (and (= (overlay-start a) (overlay-start b))
                                                (< (overlay-end a) (overlay-end b))))))
                     unless (eq ov chirp--current-entry-overlay)
                     collect (list (overlay-start ov) (overlay-end ov)
                                   (overlay-get ov 'after-string)
                                   (overlay-get ov 'face)))))))

(ert-deftest chirp-property-spam-rules-parse-roundtrip-and-exemptions ()
  (let ((chirp-prop--seed 50505))
    ;; Normalization is idempotent and returns nil for blank/invisible-only text.
    (let ((pieces '("" " " "\t" "\n" "\u200b" "\ufeff" "\u00ad" "\u202e" "\u3000"
                    "Ａ" "ｚ" "１" "foo" "bar" "&&" "/")))
      (dotimes (_ 80)
        (let* ((raw (mapconcat (lambda (_) (chirp-prop--pick pieces))
                               (make-list (1+ (chirp-prop--int 8)) nil) ""))
               (n1 (chirp-spam-rules--normalize-match-text raw))
               (l1 (chirp-spam-rules--normalize-line raw)))
          (should (or (null n1) (not (string-empty-p n1))))
          (should (equal n1 (and n1 (chirp-spam-rules--normalize-match-text n1))))
          (should (equal l1 (and l1 (chirp-spam-rules--normalize-line l1)))))))
    ;; Empty-fragment AND rules are rejected (never match every post).
    (dolist (invalid '(("foo" "") ("foo" "   ") ("" "") ("\u200b" "foo")
                       "foo && \u00ad && bar" "a && \ufeff && b" "\u00ad && \ufeff"))
      (should-not (chirp-spam-rules--parse invalid)))
    (should (equal (plist-get (chirp-spam-rules--parse '("foo" "bar")) :value) '("foo" "bar")))
    (should (equal (plist-get (chirp-spam-rules--parse "foo && bar") :value) '("foo" "bar")))
    ;; Encode/unpack round-trip preserves reply filters and content mutes.
    (let ((pool '("alpha" "Alpha" "Beta" "gamma && delta" "host:spam.example"
                  "/foo[0-9]+/" "中文规则" "a && b && c")))
      (dotimes (_ 40)
        (let* ((defaults (seq-uniq (cl-loop repeat (chirp-prop--int 6) collect (chirp-prop--pick pool))
                                   (lambda (a b) (string-equal-ignore-case a b))))
               (replies (seq-uniq (cl-loop repeat (chirp-prop--int 7) collect (chirp-prop--pick pool))
                                  (lambda (a b) (string-equal-ignore-case a b))))
               (mutes (seq-uniq (cl-loop repeat (chirp-prop--int 5) collect (chirp-prop--pick pool))
                                (lambda (a b) (string-equal-ignore-case a b)))))
          (with-temp-buffer
            (setq-local chirp-spam-rules--defaults defaults)
            (insert chirp-spam-rules--reply-heading "    Suggest keywords online\n# comment\n")
            (dolist (r replies) (insert "  " r " \n"))
            (insert chirp-spam-rules--mute-heading "\n# mute comment\n")
            (dolist (m mutes) (insert m "\n"))
            (chirp-spam-rules--encode (point-min) (point-max) (current-buffer))
            (goto-char (point-min))
            (let* ((unpacked-replies (chirp-spam-rules--unpack defaults))
                   (unpacked-mutes (chirp-spam-rules--lines (point-min) (point-max))))
              (should (= (length unpacked-replies) (length replies)))
              (dolist (r replies) (should (member r unpacked-replies)))
              (should (equal unpacked-mutes mutes)))))))
    ;; Partition hides non-exempt spam while keeping focus, self, and related posts.
    (let* ((rules-file (expand-file-name "prop-spam-exempt.txt" chirp-cache-directory))
           (chirp-thread-spam-rules-file rules-file)
           (chirp-thread-spam-keywords '("spam" "/.*/"))
           (hidden-count 0))
      (make-directory (file-name-directory rules-file) t)
      (with-temp-file rules-file (insert "user_mute\n@me\n"))
      (cl-letf (((symbol-function 'chirp-backend-viewer-handle) (lambda () "me")))
        (dotimes (_ 35)
          (let* ((focus (chirp-prop--make-tweet "1" :author-handle "op" :text "spam user_mute"))
                 (replies
                  (cl-loop for i from 2 to (+ 2 (chirp-prop--int 8))
                           for kind = (chirp-prop--pick '(normal self op following related))
                           collect (chirp-prop--make-tweet
                                    (format "%d" i)
                                    :author-handle (pcase kind ('self "ME") ('op "OP") (_ (format "u%d" i)))
                                    :author-self-p (and (eq kind 'self) (chirp-prop--bool))
                                    :author-following-p (eq kind 'following)
                                    :timeline-context (and (eq kind 'related) 'related)
                                    :text (if (chirp-prop--bool) "spam" "user_mute"))))
                 (all (cons focus replies)))
            (pcase-let* ((`(,vis . ,hid-alist) (chirp-spam-rules-partition-replies all))
                         (hid (mapcar #'car hid-alist)))
              (cl-incf hidden-count (length hid))
              (should (eq (car vis) focus))
              (should (= (+ (length vis) (length hid)) (length all)))
              (dolist (tw hid)
                (should-not (eq (plist-get tw :timeline-context) 'related))
                (should-not (chirp-same-handle-p "me" (plist-get tw :author-handle)))
                (should-not (plist-get tw :author-self-p)))
              (dolist (tw (cdr vis))
                (should (or (eq (plist-get tw :timeline-context) 'related)
                            (chirp-same-handle-p "me" (plist-get tw :author-handle))
                            (plist-get tw :author-self-p)
                            (and (not (string-search "user_mute" (plist-get tw :text)))
                                 (or (plist-get tw :author-following-p)
                                     (chirp-same-handle-p "op" (plist-get tw :author-handle)))))))))))
      (should (> hidden-count 0)))))

(ert-deftest chirp-property-http-redaction-and-cookie-parsing ()
  (let ((chirp-prop--seed 80808))
    (dotimes (i 40)
      (let* ((tok (format "%08x%08x" (chirp-prop--next) i))
             (csrf (format "%08x%08x" (chirp-prop--next) (1+ i)))
             (bearer (format "BEAR%08x" (chirp-prop--next))))
        (dolist (pair (list
                       (cons "HTTP 500"
                             (format "HTTP 500\nAuthorization: Bearer %s\nCookie: auth_token=%s; ct0=%s\nX-Csrf-Token: %s\n100%% %%s"
                                     bearer tok csrf csrf))
                       (cons "Failed:"
                             (format "Failed: auth_token=\"%s\"; ct0='%s' Bearer %s" tok csrf bearer))
                       (cons "COOKIE:"
                             (format "COOKIE: auth_token=%s; CT0=%s" tok csrf))
                       (cons "encoding error"
                             (format "Multibyte text in HTTP request: Cookie: auth_token=%s" tok))))
          (let ((clean (chirp-redact-http-error (cdr pair) "Test")))
            (should (string-search (car pair) clean))
            (should-not (string-search tok clean))
            (should-not (string-search csrf clean))
            (should-not (string-search bearer clean))
            (should-not (string-search "<REDACTED>" clean))))
        (dolist (input (list
                        (format "auth_token=%s; ct0=%s" tok csrf)
                        (format "Cookie: lang=en; auth_token=%s; ct0=%s; twid=u%%3D1" tok csrf)
                        (format "curl 'https://x.com/home' \\\n -H 'cookie: auth_token=%s' \\\n -H 'x-csrf-token: %s'"
                                tok csrf)
                        (format "curl ^\"https://x.com/^\" ^\n -H ^\"cookie: auth_token=%s; ct0=%s^\""
                                tok csrf)))
          (should (equal (chirp-x-parse-cookie-input input) (cons tok csrf))))))))

(ert-deftest chirp-property-thread-incremental-matches-full-redraw ()
  (let ((chirp-prop--seed 10101))
    (dolist (graphic '(nil t))
      (cl-letf (((symbol-function 'chirp-render--graphic-p) (lambda () graphic))
                ((symbol-function 'display-images-p) (lambda () nil))
                ((symbol-function 'chirp-x-session-key) (lambda (&optional _) "sess1")))
        (let ((chirp-show-entry-separators t)
              (chirp-show-avatars nil)
              (chirp-show-tweet-media nil)
              (chirp-thread-spam-keywords '("SPAM_TOKEN")))
          (dotimes (trial 20)
            (clrhash chirp-deleted-posts)
            (let* ((next-id 1) (prev-id nil)
                   (ancestors
                    (cl-loop repeat (chirp-prop--int 3)
                             for aid = (format "a%d" (cl-incf next-id))
                             collect (prog1 (chirp-prop--make-tweet aid :reply-to-id prev-id)
                                       (setq prev-id aid))))
                   (focus (chirp-prop--make-tweet "100" :reply-to-id prev-id))
                   (all-ids (list "100")) (all-replies nil)
                   (show-hidden nil) (prev-ordered nil)
                   (inc-buf (generate-new-buffer " *chirp-prop-thread-inc*"))
                   (ref-buf (generate-new-buffer " *chirp-prop-thread-ref*")))
              (unwind-protect
                  (dotimes (step 6)
                    (let ((op (cond
                               ((= step 0) 'init)
                               ((chirp-prop--bool 4 10) 'load-more)
                               ((chirp-prop--bool 4 10) 'toggle-hidden)
                               ((chirp-prop--bool 5 10) 'refresh-entry)
                               (t 'delete-and-rerender))))
                      (pcase op
                        ((or 'init 'load-more)
                         (dotimes (_ (if (eq op 'init) (chirp-prop--int 4) (1+ (chirp-prop--int 3))))
                           (let* ((rid (format "r%d" (cl-incf next-id)))
                                  (related-p (chirp-prop--bool 1 4))
                                  (spam-p (and (not related-p) (chirp-prop--bool 1 3)))
                                  (reply-to (cond
                                             ((chirp-prop--bool 2 3) (chirp-prop--pick all-ids))
                                             ((chirp-prop--bool) "100")
                                             (t "99999")))
                                  (text (if spam-p (format "SPAM_TOKEN %s" rid) (format "Reply %s" rid))))
                             (setq all-replies
                                   (append all-replies
                                           (list (chirp-prop--make-tweet
                                                  rid :text text :reply-to-id reply-to
                                                  :reply-to-handle (format "user_%s" reply-to)
                                                  :timeline-context (and related-p 'related)))))
                             (push rid all-ids))))
                        ('toggle-hidden (setq show-hidden (not show-hidden)))
                        ('refresh-entry
                         (when all-replies
                           (with-current-buffer inc-buf
                             (chirp-render-refresh-entries
                              (list (plist-get (chirp-prop--pick all-replies) :id))))))
                        ('delete-and-rerender
                         (when all-replies
                           (puthash (plist-get (chirp-prop--pick all-replies) :id)
                                    t chirp-deleted-posts))))
                      (pcase-let ((`(,ordered . ,hidden)
                                   (chirp-spam-rules-partition-replies (cons focus all-replies))))
                        (unless (eq op 'refresh-entry)
                          (chirp-thread--render-view
                           inc-buf "Thread" #'ignore ordered
                           :retained (unless (memq op '(init delete-and-rerender)) prev-ordered)
                           :hidden-entries hidden :show-hidden-p show-hidden
                           :ancestors ancestors
                           :keep-head (not (memq op '(init delete-and-rerender))))
                          (setq prev-ordered ordered))
                        (chirp-thread--render-view
                         ref-buf "Thread" #'ignore ordered
                         :retained nil :hidden-entries hidden :show-hidden-p show-hidden
                         :ancestors ancestors :keep-head nil)
                        (ert-info ((format "graphic=%S trial=%d step=%d op=%S" graphic trial step op))
                          (let ((inc (chirp-prop--buffer-snapshot inc-buf))
                                (ref (chirp-prop--buffer-snapshot ref-buf)))
                            (should (equal-including-properties (nth 0 inc) (nth 0 ref)))
                            (should (equal (nth 1 inc) (nth 1 ref)))
                            (should (equal (nth 2 inc) (nth 2 ref))))))))
                (kill-buffer inc-buf)
                (kill-buffer ref-buf)))))))))

(ert-deftest chirp-property-timeline-merge-and-anchor-restoration ()
  (let* ((chirp-prop--seed 20202)
         (rules-file (expand-file-name "prop-rules.txt" chirp-cache-directory))
         (chirp-thread-spam-keywords '("MUTE_ME"))
         (chirp-thread-spam-rules-file rules-file)
         (muted-filtered 0)
         (bookmarks-kept-muted 0))
    (make-directory (file-name-directory rules-file) t)
    (with-temp-file rules-file (insert "MUTE_ME\n"))
    (dotimes (_ 60)
      (let* ((kind (chirp-prop--pick '(home following bookmarks (search "q"))))
             (pool (cl-loop for i from 1 to 10
                            collect (chirp-prop--make-tweet
                                     (format "p%d" i)
                                     :text (if (chirp-prop--bool 1 3)
                                               (format "MUTE_ME %d" i)
                                             (format "Hello %d" i)))))
             (cur (seq-uniq (cl-loop repeat (chirp-prop--int 7) collect (chirp-prop--pick pool))
                            (lambda (a b) (equal (chirp-tweet-key a) (chirp-tweet-key b)))))
             (fet (cl-loop repeat (chirp-prop--int 8)
                           for base = (chirp-prop--pick pool)
                           collect (if (chirp-prop--bool 1 3)
                                       (plist-put (copy-sequence base) :like-count (1+ (chirp-prop--int 50)))
                                     (copy-sequence base)))))
        (pcase-let* ((`(,all ,visible ,fresh)
                      (chirp-timeline--merge-refreshed-tweets kind cur fet))
                     (all-keys (mapcar #'chirp-tweet-key all))
                     (cur-keys (mapcar #'chirp-tweet-key cur))
                     (expected-keys (delete-dups (append cur-keys (mapcar #'chirp-tweet-key fet))))
                     (expected-visible
                      (if (eq kind 'bookmarks)
                          all
                        (cl-remove-if (lambda (tw) (string-search "MUTE_ME" (plist-get tw :text)))
                                      all))))
          (should (= (length all-keys) (length (delete-dups (copy-sequence all-keys)))))
          (should (= (length all-keys) (length expected-keys)))
          (should (equal visible expected-visible))
          (if (eq kind 'bookmarks)
              (cl-incf bookmarks-kept-muted
                       (cl-count-if (lambda (tw) (string-search "MUTE_ME" (plist-get tw :text)))
                                    visible))
            (cl-incf muted-filtered (- (length all) (length visible))))
          (dolist (item fresh)
            (should-not (member (chirp-tweet-key item) cur-keys))
            (should (member item visible)))
          (when (and (eq kind 'home) (null fresh))
            (should (equal (cl-remove-if-not (lambda (k) (member k cur-keys)) all-keys)
                           cur-keys))))))
    (should (> muted-filtered 0))
    (should (> bookmarks-kept-muted 0)))
  ;; Reading anchor restores exact entry+offset, tabs, and filter toggle even after redraw shifts.
  (cl-letf (((symbol-function 'chirp-render--graphic-p) (lambda () t))
            ((symbol-function 'display-images-p) (lambda () nil))
            ((symbol-function 'chirp-x-session-key) (lambda (&optional _) "sess1")))
    (let ((chirp-show-entry-separators t)
          (chirp-show-avatars nil)
          (chirp-show-tweet-media nil)
          (anc (chirp-prop--make-tweet "a1"))
          (focus (chirp-prop--make-tweet "f1" :reply-to-id "a1"))
          (r1 (chirp-prop--make-tweet "r1" :reply-to-id "f1"))
          (r2 (chirp-prop--make-tweet "r2" :reply-to-id "r1"))
          (h1 (chirp-prop--make-tweet "h1" :reply-to-id "f1" :text "spam"))
          (rel (chirp-prop--make-tweet "rel1" :timeline-context 'related))
          (extra-anc (chirp-prop--make-tweet "a0")))
      (with-temp-buffer
        (chirp-thread--render-view
         (current-buffer) "Thread" #'ignore (list focus r1 r2 rel)
         :ancestors (list anc) :hidden-entries (list (cons h1 "spam")) :show-hidden-p t)
        (cl-loop for pos from (point-min) to (point-max) do
                 (goto-char pos)
                 (let* ((tab (get-text-property pos 'chirp-profile-view-mode))
                        (toggle (get-text-property pos 'chirp-replies-heading))
                        (restored (chirp-point-position-from-anchor (chirp-capture-point-anchor))))
                   (cond
                    (tab (should (eq (get-text-property restored 'chirp-profile-view-mode) tab)))
                    (toggle (should (get-text-property restored 'chirp-replies-heading)))
                    (t (should (= restored (min pos (1- (point-max)))))))))
        (let ((saved
               (cl-loop for id in '("a1" "f1" "r1" "r2" "h1" "rel1")
                        for start = (chirp-entry-position-by-id id)
                        do (goto-char (+ start 3))
                        collect (list id start 3 (chirp-capture-point-anchor)))))
          (chirp-thread--render-view
           (current-buffer) "Thread" #'ignore (list focus r1 r2 rel)
           :ancestors (list extra-anc anc) :hidden-entries (list (cons h1 "spam")) :show-hidden-p t)
          (pcase-dolist (`(,id ,old-start ,offset ,anchor) saved)
            (let ((new-start (chirp-entry-position-by-id id)))
              (should (> new-start old-start))
              (should (= (chirp-point-position-from-anchor anchor)
                         (+ new-start offset))))))))))

(ert-deftest chirp-property-session-isolation-for-caches-and-notifications ()
  (let ((chirp-prop--seed 12121)
        (now 1000.0)
        (session "sess-A")
        (read-inflight nil) (read-deliveries 0) (cache-hits 0)
        (notif-inflight nil) (notif-initialized nil) (notif-seen nil)
        (notif-step-events nil) (total-notified 0)
        (chirp-backend-read-cache-ttl 15)
        (chirp-notifications-mode t))
    (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
              ((symbol-function 'chirp-x-session-key) (lambda (&optional _) session))
              ((symbol-function 'chirp-backend-notifications)
               (lambda (ok fail _max) (push (list session ok fail) notif-inflight)))
              ((symbol-function 'chirp-notifications--notify)
               (lambda (item) (push (cons session (chirp-get item "id")) notif-step-events))))
      (dotimes (step 150)
        (pcase (chirp-prop--pick '(read read read resolve resolve fail expire invalidate
                                        notif-check notif-check notif-ok notif-ok switch))
          ('read
           (let ((key (list :thread (format "id%d" (chirp-prop--int 3)) 20))
                 (req-sess session) (fetched nil))
             (chirp-backend--cached-read
              key
              (lambda (done fail) (setq fetched t) (push (list req-sess done fail) read-inflight))
              (lambda (val _env)
                (unless fetched (cl-incf cache-hits))
                (cl-incf read-deliveries)
                (should (equal (plist-get val :sess) session)))
              #'ignore)))
          ('resolve
           (when read-inflight
             (let ((item (nth (chirp-prop--int (length read-inflight)) read-inflight)))
               (setq read-inflight (delq item read-inflight))
               (funcall (nth 1 item) (list :sess (nth 0 item) :step step) nil))))
          ('fail
           (when read-inflight
             (let ((item (nth (chirp-prop--int (length read-inflight)) read-inflight)))
               (setq read-inflight (delq item read-inflight))
               (funcall (nth 2 item) "error"))))
          ('expire (setq now (+ now 20.0)))
          ('invalidate (chirp-backend-invalidate-thread (format "id%d" (chirp-prop--int 3))))
          ('notif-check (chirp-notifications-check))
          ('notif-ok
           (when notif-inflight
             (let* ((item (pop notif-inflight))
                    (req-sess (nth 0 item))
                    (ids (cl-loop repeat (1+ (chirp-prop--int 4))
                                  collect (format "%s-n%d" req-sess (chirp-prop--int 10))))
                    (rows (mapcar (lambda (id) `(("id" . ,id) ("type" . "like") ("message" . ,id)))
                                  ids))
                    (active (equal req-sess session))
                    (expected
                     (when (and active notif-initialized)
                       (let (fresh seen-batch)
                         (dolist (id ids)
                           (unless (member id seen-batch)
                             (push id seen-batch)
                             (unless (member id notif-seen)
                               (push (cons session id) fresh))))
                         fresh))))
               (setq notif-step-events nil)
               (funcall (nth 1 item) rows nil)
               (should (equal (nreverse notif-step-events) expected))
               (cl-incf total-notified (length expected))
               (when active
                 (setq notif-seen
                       (seq-take (delete-dups (append (delete-dups (copy-sequence ids)) notif-seen))
                                 chirp-notifications--seen-limit)
                       notif-initialized t)))))
          ('switch
           (let ((next (chirp-prop--pick '("sess-A" "sess-B" "sess-C"))))
             (unless (equal next session)
               (setq session next notif-initialized nil notif-seen nil)
               (chirp-backend-clear-cache t)
               (chirp-notifications-reset session)))))))
    (should (> read-deliveries 0))
    (should (> cache-hits 0))
    (should (> total-notified 0))
    (should (<= (length chirp-notifications--seen-ids) chirp-notifications--seen-limit))
    (should (= (length chirp-notifications--seen-ids)
               (length (delete-dups (copy-sequence chirp-notifications--seen-ids)))))))

;;; chirp-properties-test.el ends here
