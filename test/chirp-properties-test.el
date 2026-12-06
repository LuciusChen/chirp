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
         (tweet (list :kind 'tweet
                      :id id
                      :text text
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
           (len (length text))
           (pos 0)
           fit-seps)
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
      (let ((overlays
             (cl-loop for ov in (sort (copy-sequence (overlays-in (point-min) (point-max)))
                                      (lambda (a b)
                                        (or (< (overlay-start a) (overlay-start b))
                                            (and (= (overlay-start a) (overlay-start b))
                                                 (< (overlay-end a) (overlay-end b))))))
                      unless (eq ov chirp--current-entry-overlay)
                      collect (list (overlay-start ov) (overlay-end ov)
                                    (overlay-get ov 'after-string)
                                    (overlay-get ov 'face)))))
        (list text (nreverse fit-seps) overlays)))))

(defun chirp-prop--should-match-snapshot (inc ref)
  "Assert incremental snapshot INC matches full-redraw snapshot REF."
  (should (equal-including-properties (nth 0 inc) (nth 0 ref)))
  (should (equal (nth 1 inc) (nth 1 ref)))
  (should (equal (nth 2 inc) (nth 2 ref))))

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
          (dotimes (trial 30)
            (clrhash chirp-deleted-posts)
            (let* ((conv-id "100")
                   (next-id 1)
                   (prev-id nil)
                   (ancestors
                    (cl-loop repeat (chirp-prop--int 3)
                             for aid = (format "a%d" (cl-incf next-id))
                             collect (prog1 (chirp-prop--make-tweet
                                             aid :conversation-id conv-id :reply-to-id prev-id)
                                       (setq prev-id aid))))
                   (focus (chirp-prop--make-tweet "100" :conversation-id conv-id :reply-to-id prev-id))
                   (all-ids (list "100"))
                   (all-replies nil)
                   (show-hidden nil)
                   (prev-ordered nil)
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
                                  (text (if spam-p (format "SPAM_TOKEN %s" rid) (format "Reply %s" rid)))
                                  (tw (chirp-prop--make-tweet
                                       rid :text text :conversation-id conv-id
                                       :reply-to-id reply-to
                                       :reply-to-handle (format "user_%s" reply-to)
                                       :timeline-context (and related-p 'related))))
                             (setq all-replies (append all-replies (list tw)))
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
                          (chirp-prop--should-match-snapshot
                           (chirp-prop--buffer-snapshot inc-buf)
                           (chirp-prop--buffer-snapshot ref-buf))))))
                (kill-buffer inc-buf)
                (kill-buffer ref-buf)))))))))

(ert-deftest chirp-property-thread-quotes-tab-drops-deleted-posts ()
  (cl-letf (((symbol-function 'chirp-x-session-key) (lambda (&optional _) "sess1"))
            ((symbol-function 'chirp-display-buffer) (lambda (&rest _) nil))
            ((symbol-function 'chirp-media-prefetch-tweet) (lambda (&rest _) nil))
            ((symbol-function 'chirp-backend-search)
             (lambda (_q ok _fail &rest _)
               (funcall ok
                        (list (chirp-prop--make-tweet "q1" :text "My quote" :author-handle "me" :author-self-p t)
                              (chirp-prop--make-tweet "q2" :text "Other quote" :author-handle "bob"))
                        nil))))
    (let ((chirp-show-avatars nil)
          (chirp-show-tweet-media nil)
          (focus (chirp-prop--make-tweet "100" :text "Focus" :quote-count 2)))
      (with-temp-buffer
        (chirp-thread--select-tab focus 'quotes)
        (should (chirp-entry-position-by-id "q1"))
        (should (chirp-entry-position-by-id "q2"))
        (chirp-remove-deleted-post "q1")
        (chirp--run-pending-redraw (current-buffer))
        (should-not (chirp-entry-position-by-id "q1"))
        (should (chirp-entry-position-by-id "q2"))))))

(ert-deftest chirp-property-timeline-append-and-merge-invariants ()
  (let ((chirp-prop--seed 20202))
    ;; Incremental append matches full redraw across cross-page reply chains.
    (dolist (graphic '(nil t))
      (cl-letf (((symbol-function 'chirp-render--graphic-p) (lambda () graphic))
                ((symbol-function 'display-images-p) (lambda () nil)))
        (let ((chirp-show-entry-separators t)
              (chirp-show-avatars nil)
              (chirp-show-tweet-media nil))
          (dotimes (trial 20)
            (let ((inc-buf (generate-new-buffer " *chirp-prop-tl-inc*"))
                  (ref-buf (generate-new-buffer " *chirp-prop-tl-ref*"))
                  (all nil)
                  (next-id 1))
              (unwind-protect
                  (dotimes (page 3)
                    (let ((batch
                           (cl-loop repeat (1+ (chirp-prop--int 4))
                                    for id = (format "t%d" (cl-incf next-id))
                                    for parent = (and all (chirp-prop--bool) (chirp-prop--pick all))
                                    collect (chirp-prop--make-tweet
                                             id
                                             :conversation-id (if parent (plist-get parent :conversation-id) id)
                                             :reply-to-id (and parent (chirp-prop--bool 2 3) (plist-get parent :id))
                                             :reply-to-handle (and parent (plist-get parent :author-handle)))))
                          (prev-last (car (last all))))
                      (setq all (append all batch))
                      (if (= page 0)
                          (chirp-render-into-buffer
                           inc-buf "TL" #'ignore
                           (lambda () (chirp-render-insert-tweet-list all)))
                        (chirp-render-append-tweet-list inc-buf (cons prev-last batch)))
                      (when (chirp-prop--bool)
                        (with-current-buffer inc-buf
                          (chirp-render-refresh-entries (list (plist-get (chirp-prop--pick all) :id)))))
                      (chirp-render-into-buffer
                       ref-buf "TL" #'ignore
                       (lambda () (chirp-render-insert-tweet-list all)))
                      (ert-info ((format "graphic=%S trial=%d page=%d" graphic trial page))
                        (chirp-prop--should-match-snapshot
                         (chirp-prop--buffer-snapshot inc-buf)
                         (chirp-prop--buffer-snapshot ref-buf)))))
                (kill-buffer inc-buf)
                (kill-buffer ref-buf)))))))
    ;; Refresh merge preserves key uniqueness, conservation, filtering, and For You stability.
    (let* ((rules-file (expand-file-name "prop-rules.txt" chirp-cache-directory))
           (chirp-thread-spam-keywords '("MUTE_ME"))
           (chirp-thread-spam-rules-file rules-file))
      (make-directory (file-name-directory rules-file) t)
      (with-temp-file rules-file (insert "MUTE_ME\n"))
      (dotimes (_ 80)
        (let* ((kind (chirp-prop--pick '(home following bookmarks (search "q"))))
               (pool (cl-loop for i from 1 to 10
                              collect (chirp-prop--make-tweet
                                       (format "p%d" i)
                                       :text (if (chirp-prop--bool 1 4)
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
                       (expected-keys (delete-dups (append cur-keys (mapcar #'chirp-tweet-key fet)))))
            (should (= (length all-keys) (length (delete-dups (copy-sequence all-keys)))))
            (should (= (length all-keys) (length expected-keys)))
            (should (equal visible (chirp-timeline--filter-tweets kind all)))
            (dolist (item fresh)
              (should-not (member (chirp-tweet-key item) cur-keys))
              (should (member item visible)))
            (when (and (eq kind 'home) (null fresh))
              (should (equal (cl-remove-if-not (lambda (k) (member k cur-keys)) all-keys)
                             cur-keys)))))))))

(ert-deftest chirp-property-thread-context-acyclic-partition ()
  (let ((chirp-prop--seed 30303))
    (dotimes (_ 120)
      (let* ((n (chirp-prop--int 14))
             (id-pool (cl-loop for i from 0 to n collect (format "n%d" i)))
             (focus (chirp-prop--make-tweet
                     "n0" :reply-to-id (and (chirp-prop--bool 4 5) (chirp-prop--pick id-pool))))
             (tweets (cl-loop repeat n
                              collect (chirp-prop--make-tweet
                                       (if (chirp-prop--bool 1 10) nil (chirp-prop--pick id-pool))
                                       :reply-to-id (and (chirp-prop--bool 4 5)
                                                         (chirp-prop--pick id-pool))))))
        (pcase-let* ((`(,ancestors . ,others) (chirp-thread-context focus tweets))
                     (combined (append ancestors others)))
          (should (= (length combined) (length tweets)))
          (dolist (tw tweets) (should (memq tw combined)))
          (dolist (anc ancestors) (should-not (memq anc others)))
          (when ancestors
            (should (equal (plist-get focus :reply-to-id)
                           (plist-get (car (last ancestors)) :id)))
            (cl-loop for (parent child) on ancestors while child do
                     (should (equal (plist-get child :reply-to-id)
                                    (plist-get parent :id))))))))))

(ert-deftest chirp-property-bounded-cache-matches-fifo-model ()
  (let ((chirp-prop--seed 40404))
    (dolist (test '(equal eq))
      (dotimes (_ 25)
        (let* ((cap (1+ (chirp-prop--int 6)))
               (tbl (make-hash-table :test test))
               (keys (if (eq test 'eq) '(a b c d e f g h)
                       '("k0" "k1" "k2" "k3" "k4" "k5" "k6" "k7")))
               (ref (make-hash-table :test test))
               (order nil))
          (dotimes (step 50)
            (let ((op (chirp-prop--pick '(put put put put-nil remhash sweep clrhash clear))))
              (pcase op
                ((or 'put 'put-nil)
                 (let* ((k (chirp-prop--pick keys))
                        (v (unless (eq op 'put-nil) (list step k)))
                        (present (not (eq (gethash k ref :miss) :miss))))
                   (chirp-cache-put k v tbl cap)
                   (unless present
                     (while (>= (hash-table-count ref) cap)
                       (remhash (pop order) ref))
                     (setq order (append order (list k))))
                   (puthash k v ref)))
                ('remhash
                 (let ((k (chirp-prop--pick keys)))
                   (remhash k tbl)
                   (remhash k ref)
                   (setq order (cl-delete k order :test test))))
                ('sweep
                 (let ((parity (chirp-prop--int 2)) removed)
                   (chirp-cache-sweep tbl (lambda (_ v) (and (consp v) (= (mod (car v) 2) parity))))
                   (maphash (lambda (k v)
                              (when (and (consp v) (= (mod (car v) 2) parity))
                                (push k removed)))
                            ref)
                   (dolist (k removed)
                     (remhash k ref)
                     (setq order (cl-delete k order :test test)))))
                ('clrhash (clrhash tbl) (clrhash ref) (setq order nil))
                ('clear (chirp-cache-clear tbl) (clrhash ref) (setq order nil))))
            (should (<= (hash-table-count tbl) cap))
            (should (= (hash-table-count tbl) (hash-table-count ref)))
            (maphash (lambda (k v) (should (equal (gethash k tbl :miss) v))) ref)
            (should (<= (length (gethash tbl chirp--cache-queues)) (* 2 (max cap 8))))))))))

(ert-deftest chirp-property-spam-rules-parse-roundtrip-and-exemptions ()
  (let ((chirp-prop--seed 50505))
    ;; Normalization idempotence and nil-on-empty contract.
    (let ((pieces '("" " " "\t" "\n" "\u200b" "\ufeff" "\u00ad" "\u202e" "\u3000"
                    "Ａ" "ｚ" "１" "foo" "bar" "&&" "/")))
      (dotimes (_ 120)
        (let* ((raw (mapconcat (lambda (_) (chirp-prop--pick pieces))
                               (make-list (1+ (chirp-prop--int 8)) nil) ""))
               (n1 (chirp-spam-rules--normalize-match-text raw))
               (n2 (and n1 (chirp-spam-rules--normalize-match-text n1)))
               (l1 (chirp-spam-rules--normalize-line raw))
               (l2 (and l1 (chirp-spam-rules--normalize-line l1))))
          (should (or (null n1) (not (string-empty-p n1))))
          (should (equal n1 n2))
          (should (equal l1 l2)))))
    ;; Empty-fragment AND rules are always rejected (never become match-all filters).
    (dolist (invalid '(("foo" "") ("foo" "   ") ("" "") ("\u200b" "foo")
                       "foo && \u00ad && bar" "a && \ufeff && b" "\u00ad && \ufeff"))
      (should-not (chirp-spam-rules--parse invalid)))
    (should (equal (plist-get (chirp-spam-rules--parse '("foo" "bar")) :value) '("foo" "bar")))
    (should (equal (plist-get (chirp-spam-rules--parse "foo && bar") :value) '("foo" "bar")))
    ;; Encode/unpack round-trip preserves effective reply filters and content mutes.
    (let ((pool '("alpha" "Alpha" "Beta" "gamma && delta" "host:spam.example"
                  "/foo[0-9]+/" "中文规则" "a && b && c")))
      (dotimes (_ 60)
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
    ;; Partition conserves all tweets and preserves focus, self, and related exemptions.
    (let* ((rules-file (expand-file-name "prop-spam-exempt.txt" chirp-cache-directory))
           (chirp-thread-spam-rules-file rules-file)
           (chirp-thread-spam-keywords '("spam" "/.*/")))
      (make-directory (file-name-directory rules-file) t)
      (with-temp-file rules-file (insert "user_mute\n@me\n"))
      (cl-letf (((symbol-function 'chirp-backend-viewer-handle) (lambda () "me")))
        (dotimes (_ 40)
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
              (should (eq (car vis) focus))
              (should (= (+ (length vis) (length hid)) (length all)))
              (dolist (tw hid)
                (should-not (eq (plist-get tw :timeline-context) 'related))
                (should-not (chirp-same-handle-p "me" (plist-get tw :author-handle)))
                (should-not (plist-get tw :author-self-p))))))))))

(ert-deftest chirp-property-weighted-length-and-split-post ()
  (let ((chirp-prop--seed 60606)
        (tokens '("Emacs" "Lisp" "thread" "中文测试" "日本語" "🚀" "👨‍👩‍👧‍👦" "1️⃣" "🇺🇸"
                  " " "\n" "\n\n" ". " "! " "? " "。" "！" "？"
                  "https://example.com/article/2026/01/very-long-slug"
                  "https://en.wikipedia.org/wiki/Emacs_(editor)"
                  "http://a.co" "https://a.co.")))
    (dotimes (_ 120)
      (let* ((text (mapconcat (lambda (_) (chirp-prop--pick tokens))
                              (make-list (+ 15 (chirp-prop--int 80)) nil) ""))
             (weight (chirp-backend-tweet-weighted-length text))
             (parts (chirp-backend-split-post text)))
        (should (and (integerp weight) (>= weight 0)))
        (dolist (part parts)
          (should-not (string-empty-p part))
          (should (<= (chirp-backend-tweet-weighted-length part)
                      chirp-backend-standard-post-limit)))
        (should (equal (replace-regexp-in-string "[ \t\n\r\f\v]+" "" (ucs-normalize-NFC-string text))
                       (replace-regexp-in-string "[ \t\n\r\f\v]+" "" (apply #'concat parts))))))))

(ert-deftest chirp-property-fit-range-soundness ()
  (let ((chirp-prop--seed 70707))
    ;; Media single-row fit range: every width inside [low, high] keeps the same layout.
    (dotimes (_ 80)
      (let* ((n (1+ (chirp-prop--int 6)))
             (media-list (cl-loop for i below n
                                  collect (list :type "photo"
                                                :url (format "https://img/%d" i)
                                                :w (+ 30 (chirp-prop--int 220)))))
             (cap (+ 120 (chirp-prop--int 500)))
             (chirp-media-strip-max-width cap)
             (inset (chirp-prop--int 40))
             (w0 (+ 20 (chirp-prop--int (+ cap 100)))))
        (cl-flet ((layout-at (room)
                    (with-temp-buffer
                      (setq-local chirp-render--layout-width (+ room inset))
                      (let ((chirp-render--fit-range (cons 0 most-positive-fixnum)))
                        (cl-letf (((symbol-function 'chirp-render--media-grid-max-width)
                                   (lambda (&rest _) room))
                                  ((symbol-function 'chirp-media-thumbnail-image)
                                   (lambda (m) (list 'image :width (plist-get m :w) :height 100)))
                                  ((symbol-function 'chirp-render--thumbnail-cell)
                                   (lambda (img _)
                                     (list :width (plist-get (cdr img) :width)
                                           :rows '(" ") :padding " "))))
                          (let ((res (chirp-render--fit-media-single-row media-list "" '(20 . 80))))
                            (list (length (car res)) (cdr res)
                                  (- (car chirp-render--fit-range) inset)
                                  (when (< (cdr chirp-render--fit-range) most-positive-fixnum)
                                    (- (cdr chirp-render--fit-range) inset)))))))))
          (pcase-let* ((`(,vis0 ,badge0 ,low ,high) (layout-at w0))
                       (hi (or high (+ cap 80))))
            (dolist (w (delete-dups (delq nil (list low (1+ low) w0 hi (and high (1- high))
                                                    (/ (+ low hi) 2)))))
              (when (and (> w 0) (<= low w hi))
                (pcase-let ((`(,visw ,badgew ,_ ,_) (layout-at w)))
                  (should (= visw vis0))
                  (should (equal badgew badge0)))))))))
    ;; Table fit range: every width inside [low, high] renders the same grid.
    (let ((rows '(("Col A" "Col B" "Col C")
                  ("short" "medium text here" "1234567890123456")
                  ("a" "bb" "ccc"))))
      (dotimes (_ 30)
        (let ((w0 (+ 5 (chirp-prop--int 100))))
          (cl-flet ((render-at (w)
                      (with-temp-buffer
                        (setq-local chirp-render--layout-width w)
                        (let ((chirp-render--fit-range (cons 0 most-positive-fixnum)))
                          (cl-letf (((symbol-function 'chirp-render--media-grid-max-width)
                                     (lambda (&rest _) nil)))
                            (chirp-render--insert-table rows "  ")
                            (list (buffer-string)
                                  (car chirp-render--fit-range)
                                  (cdr chirp-render--fit-range)))))))
            (pcase-let* ((`(,txt0 ,low ,high) (render-at w0))
                         (hi (if (< high most-positive-fixnum) high (+ w0 40))))
              (dolist (w (delete-dups (list low (1+ low) w0 hi (max low (1- hi)) (/ (+ low hi) 2))))
                (when (<= low w hi)
                  (should (equal (car (render-at w)) txt0)))))))))))

(ert-deftest chirp-property-http-redaction-and-cookie-parsing ()
  (let ((chirp-prop--seed 80808))
    (dotimes (i 80)
      (let* ((tok (format "%08x%08x" (chirp-prop--next) i))
             (csrf (format "%08x%08x" (chirp-prop--next) (1+ i)))
             (bearer (format "BEAR%08x" (chirp-prop--next))))
        (dolist (raw (list
                      (format "HTTP 500\nAuthorization: Bearer %s\nCookie: auth_token=%s; ct0=%s\nX-Csrf-Token: %s\n100%% %%s"
                              bearer tok csrf csrf)
                      (format "Failed: auth_token=\"%s\"; ct0='%s' Bearer %s" tok csrf bearer)
                      (format "COOKIE: auth_token=%s; CT0=%s" tok csrf)
                      (format "Multibyte text in HTTP request: Cookie: auth_token=%s" tok)))
          (let ((clean (chirp-redact-http-error raw "Test")))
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

(ert-deftest chirp-property-transaction-animation-and-id-protocol ()
  (let ((chirp-prop--seed 90909))
    ;; Fixed-two values in [0, 1] always terminate in radix-16.
    (dotimes (i 101)
      (should (stringp (chirp-x-transaction--hex
                        (chirp-x-transaction--fixed-two (/ i 100.0))))))
    ;; Random SVG rows produce lowercase hex animation fingerprints.
    (dotimes (_ 100)
      (let* ((row (apply #'vector (cl-loop repeat 11 collect (chirp-prop--int 256))))
             (anim (chirp-x-transaction--animation row (chirp-prop--int 4096))))
        (should (string-match-p "\\`[0-9a-f]+\\'" anim))))
    ;; Transaction IDs decode and XOR-unmask back to the exact 70-byte protocol layout.
    (dotimes (_ 60)
      (let* ((key (apply #'unibyte-string (cl-loop repeat 48 collect (chirp-prop--int 256))))
             (anim (format "%08x" (chirp-prop--next)))
             (method (chirp-prop--pick '("GET" "POST")))
             (path (format "/i/api/graphql/%x/Op" (chirp-prop--next)))
             (unix-time (+ chirp-x-transaction--epoch (chirp-prop--int 200000000)))
             (mask (chirp-prop--int 256))
             (id (chirp-x-transaction-id (list :key key :animation anim) method path unix-time mask)))
        (should (string-match-p "\\`[A-Za-z0-9+/]+\\'" id))
        (let* ((pad (make-string (mod (- 4 (mod (length id) 4)) 4) ?=))
               (raw (base64-decode-string (concat id pad)))
               (unmasked (copy-sequence raw)))
          (should (= (length raw) 70))
          (cl-loop for idx from 1 below 70
                   do (aset unmasked idx (logxor (aref raw 0) (aref raw idx))))
          (should (= (aref unmasked 0) mask))
          (should (equal (substring unmasked 1 49) key))
          (let ((sec (- unix-time chirp-x-transaction--epoch)))
            (should (= (+ (aref unmasked 49)
                          (ash (aref unmasked 50) 8)
                          (ash (aref unmasked 51) 16)
                          (ash (aref unmasked 52) 24))
                       sec))
            (should (equal (substring unmasked 53 69)
                           (substring
                            (secure-hash 'sha256
                                         (encode-coding-string
                                          (format "%s!%s!%dobfiowerehiring%s" method path sec anim)
                                          'utf-8 t)
                                         nil nil t)
                            0 16)))
            (should (= (aref unmasked 69) 3))))))))

(ert-deftest chirp-property-session-isolation-across-caches-and-polls ()
  (let ((chirp-prop--seed 12121)
        (now 1000.0)
        (session "sess-A")
        (inflight nil)
        (notif-inflight nil)
        (notified nil)
        (chirp-backend-read-cache-ttl 15)
        (chirp-notifications-mode t))
    (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
              ((symbol-function 'chirp-x-session-key) (lambda (&optional _) session))
              ((symbol-function 'chirp-backend-notifications)
               (lambda (ok fail _max) (push (list session ok fail) notif-inflight)))
              ((symbol-function 'chirp-notifications--notify)
               (lambda (item) (push (cons session (chirp-get item "id")) notified))))
      (dotimes (step 150)
        (pcase (chirp-prop--pick '(read read resolve fail expire invalidate notif-check notif-ok switch))
          ('read
           (let ((key (list :thread (format "id%d" (chirp-prop--int 4)) 20))
                 (req-sess session))
             (chirp-backend--cached-read
              key
              (lambda (done fail) (push (list req-sess done fail) inflight))
              (lambda (val _env)
                (should (equal (plist-get val :sess) session)))
              #'ignore)))
          ('resolve
           (when inflight
             (let ((item (nth (chirp-prop--int (length inflight)) inflight)))
               (setq inflight (delq item inflight))
               (funcall (nth 1 item) (list :sess (nth 0 item) :step step) nil))))
          ('fail
           (when inflight
             (let ((item (nth (chirp-prop--int (length inflight)) inflight)))
               (setq inflight (delq item inflight))
               (funcall (nth 2 item) "error"))))
          ('expire (setq now (+ now 20.0)))
          ('invalidate (chirp-backend-invalidate-thread (format "id%d" (chirp-prop--int 4))))
          ('notif-check (chirp-notifications-check))
          ('notif-ok
           (when notif-inflight
             (let* ((item (pop notif-inflight))
                    (req-sess (nth 0 item))
                    (rows (cl-loop repeat (1+ (chirp-prop--int 4))
                                   for id = (format "%s-n%d" req-sess (chirp-prop--int 12))
                                   collect `(("id" . ,id) ("type" . "like") ("message" . ,id)))))
               (funcall (nth 1 item) rows nil))))
          ('switch
           (setq session (chirp-prop--pick '("sess-A" "sess-B" "sess-C")))
           (chirp-backend-clear-cache t)))))
    (dolist (pair notified)
      (should (string-prefix-p (concat (car pair) "-") (cdr pair))))
    (should (<= (length chirp-notifications--seen-ids) chirp-notifications--seen-limit))
    (should (= (length chirp-notifications--seen-ids)
               (length (delete-dups (copy-sequence chirp-notifications--seen-ids)))))))

(ert-deftest chirp-property-format-count-and-anchor-bounds ()
  ;; Compact counts never format as 1000K/1000.0K/1000M or trailing .0 units.
  (dolist (n (append (number-sequence 0 1005)
                     (number-sequence 999945 999955)
                     (number-sequence 999995 1000005)
                     (number-sequence 999949995 999950005)
                     (number-sequence 999999995 1000000005)))
    (let ((formatted (chirp-format-count n)))
      (should-not (string-match-p "\\`1000\\(\\.0\\)?[KM]\\'" formatted))
      (should-not (string-match-p "\\.0[KMB]\\'" formatted))))
  ;; Anchor capture/restore stays strictly within [point-min, point-max] at every position.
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
          (rel (chirp-prop--make-tweet "rel1" :timeline-context 'related)))
      (with-temp-buffer
        (chirp-thread--render-view
         (current-buffer) "Thread" #'ignore (list focus r1 r2 rel)
         :ancestors (list anc)
         :hidden-entries (list (cons h1 "spam"))
         :show-hidden-p t)
        (cl-loop for pos from (point-min) to (point-max) do
                 (goto-char pos)
                 (let ((restored (chirp-point-position-from-anchor (chirp-capture-point-anchor))))
                   (should (integerp restored))
                   (should (<= (point-min) restored (point-max)))))))))

;;; chirp-properties-test.el ends here
