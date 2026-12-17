;;; chirp-actions.el --- Compose and interactive actions for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provide Chirp's compose buffer and interactive read/write actions.

;;; Code:

(require 'cl-lib)
(require 'dnd)
(require 'seq)
(require 'subr-x)
(require 'transient)
(require 'chirp-core)
(require 'chirp-backend)

(require 'chirp-x)
(require 'chirp-render)
(require 'chirp-media)
(require 'chirp-spam-rules)
(require 'chirp-timeline)
(require 'chirp-thread)
(require 'chirp-profile)

(declare-function chirp-me "chirp" ())
(declare-function chirp-profile "chirp" (handle))
(declare-function chirp-logout "chirp" ())

(defvar chirp-compose-temporary-directory "compose/"
  "Directory used for temporary clipboard attachments.
Relative paths are resolved under `chirp-cache-directory'.")

(defvar-local chirp-compose-kind nil
  "Compose action kind for the current Chirp compose buffer.")

(defvar-local chirp-compose-target-id nil
  "Reply or quote target id for the current Chirp compose buffer.")

(defvar-local chirp-compose-target-handle nil
  "Target handle shown in the current Chirp compose buffer.")

(defvar-local chirp-compose-target-url nil
  "Target URL shown in the current Chirp compose buffer.")

(defvar-local chirp-compose--recipients nil
  "Overlay for the additional recipients of this reply.")

(defvar-local chirp-compose--continuation nil
  "Cons (ROOT-ID . PARENT-ID) while continuing a partially sent thread.")

(defvar-local chirp-compose--notice nil
  "Transient warning or status notice shown in the compose header line.")

(defvar-local chirp-compose-source-buffer nil
  "Source Chirp view buffer that opened the current compose buffer.")

(defvar-local chirp-compose--session nil
  "Credential session that opened this draft, if already signed in.")

(defvar-local chirp-compose-temp-attachments nil
  "Temporary attachment paths owned by the current compose buffer.")

(defvar-local chirp-compose-body-start-marker nil
  "Marker at the start of the editable compose body.")

(defvar-local chirp-compose-body-end-marker nil
  "Marker at the end of the editable compose body.")

(defvar-local chirp-compose-sending nil
  "Non-nil while the current compose buffer is sending a draft.")

(defvar-local chirp-compose--count-cache nil
  "Cached `(TICK START END LABEL)' for the active post in this draft.")

(defvar-local chirp-compose--mention nil
  "Current completion (QUERY ROWS PENDING).
PENDING is t during lookup, or the completion callback waiting for its result.")

(defvar-local chirp-compose--source-authors nil
  "Completion rows for authors in the view the draft was opened from.")

(defvar-local chirp-compose--header-shortcuts nil
  "Shortcut hints for this draft.")

(defvar chirp-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map text-mode-map)
    (define-key map (kbd "C-c C-c") #'chirp-compose-send)
    (define-key map (kbd "C-c C-o") #'chirp-me)
    (define-key map (kbd "C-c C-k") #'chirp-compose-cancel)
    (define-key map (kbd "C-c C-a") #'chirp-compose-attach-media)
    (define-key map (kbd "C-c C-v") #'chirp-compose-paste-media)
    (define-key map (kbd "C-c C-l") #'chirp-compose-insert-post-link)
    (define-key map (kbd "C-c /") #'chirp-compose-split-post)
    (define-key map (kbd "M-TAB") #'chirp-compose-complete-mention)
    (define-key map [remap completion-at-point] #'chirp-compose-complete-mention)
    (define-key map [remap indent-for-tab-command]
                '(menu-item "" chirp-compose-complete-mention
                            :filter (lambda (command)
                                      (and (eq tab-always-indent 'complete)
                                           (not (use-region-p))
                                           (chirp-compose--mention-query)
                                           command))))
    (define-key map [chirp-mention-ready] #'chirp-compose--complete-current-mention)
    map)
  "Keymap for `chirp-compose-mode'.")

(defvar chirp-compose--target-link-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'chirp-compose-open-target)
    map)
  "Keymap attached to clickable target tweet headers in compose buffers.")

(define-derived-mode chirp-compose-mode text-mode "Chirp-Compose"
  "Major mode for composing Chirp posts and threads."
  (setq-local chirp-compose--header-shortcuts (chirp-compose--format-shortcuts)
              header-line-format '(:eval (chirp-compose--header-line)))
  (let ((table (make-display-table)))
    (when standard-display-table (set-char-table-parent table standard-display-table))
    (aset table ?\f (make-vector 16 (make-glyph-code ?─ 'chirp-reply-rail)))
    (setq-local buffer-display-table table))
  (add-hook 'kill-buffer-hook #'chirp-compose--cleanup-temp-attachments nil t)
  (setq-local require-final-newline nil)
  (setq-local line-spacing 0)
  (setq-local mode-line-process
              '(:eval (chirp-compose--count-label)))
  (setq-local completion-ignore-case t
              completion-category-defaults
              (cons '(chirp-mention (styles basic)) completion-category-defaults))
  (add-hook 'completion-at-point-functions
            #'chirp-compose-mention-completion-at-point nil t)
  (visual-line-mode 1))

(defun chirp-compose--sections ()
  "Return `(START END)' for each post in the editable body."
  (save-excursion
    (save-restriction
      (widen)
      (let* ((body-start (or (and chirp-compose-body-start-marker
                                  (marker-position chirp-compose-body-start-marker))
                             (point-min)))
             (body-end (or (and chirp-compose-body-end-marker
                                (marker-position chirp-compose-body-end-marker))
                           (point-max)))
             (start body-start)
             sections)
        (goto-char body-start)
        (while (search-forward "\f" body-end t)
          (let* ((dpos (1- (point)))
                 (prev-end (if (and (> dpos start) (eq (char-before dpos) ?\n))
                               (1- dpos)
                             dpos)))
            (push (list start prev-end) sections)
            (setq start (if (and (< (point) body-end) (eq (char-after) ?\n))
                            (1+ (point))
                          (point)))
            (goto-char start)))
        (push (list start body-end) sections)
        (nreverse sections)))))

(defun chirp-compose--active-section (&optional sections)
  "Return `(START END INDEX)' for point within SECTIONS."
  (let* ((sections (or sections (chirp-compose--sections)))
         (pt (point))
         (idx (or (cl-position-if (lambda (section) (<= (car section) pt))
                                  sections :from-end t)
                  0)))
    (append (nth idx sections) (list idx))))

;;;###autoload
(defun chirp-compose-split-post ()
  "Split the current post to fit, cut at point, or start a new post."
  (interactive)
  (barf-if-buffer-read-only)
  (pcase-let* ((`(,start ,end ,_) (chirp-compose--active-section))
               (`(,body . ,files) (chirp-compose--content start end))
               (parts (chirp-backend-split-post (string-trim body))))
    (save-restriction
      (widen)
      (atomic-change-group
        (cond
         ((cdr parts)
          (delete-region start end)
          (goto-char start)
          (insert (pop parts))
          (seq-do #'chirp-compose--insert-attachment files)
          (dolist (text parts) (insert "\n\f\n" text))
          (when (and (< (point) chirp-compose-body-end-marker)
                     (not (eq (char-after) ?\n)))
            (save-excursion (insert "\n"))))
         ((and (< start (point)) (< (point) end)
               (let ((before (chirp-compose--content start (point)))
                     (after (chirp-compose--content (point) end)))
                 (and (or (cdr before) (not (string-empty-p (string-trim (car before)))))
                      (or (cdr after) (not (string-empty-p (string-trim (car after))))))))
          (let ((left (save-excursion (skip-chars-backward " \t\n" start) (point)))
                (right (save-excursion (skip-chars-forward " \t\n" end) (point))))
            (delete-region left right)
            (goto-char left)
            (insert "\n\f\n")))
         (t
          (goto-char end)
          (insert (if (and (< start end) (eq (char-before end) ?\n)) "\f\n" "\n\f\n"))
          (when (and (< (point) chirp-compose-body-end-marker)
                     (not (eq (char-after) ?\n)))
            (save-excursion (insert "\n"))))))))
  (setq chirp-compose--count-cache nil)
  (force-mode-line-update))

(defun chirp-compose--count-label ()
  "Return the weighted character count and post index for the mode line."
  (let* ((tick (buffer-chars-modified-tick))
         (cache chirp-compose--count-cache)
         (pt (if (and chirp-compose-body-start-marker chirp-compose-body-end-marker)
                 (max (marker-position chirp-compose-body-start-marker)
                      (min (point) (marker-position chirp-compose-body-end-marker)))
               (point))))
    (unless (and cache
                 (eq tick (nth 0 cache))
                 (<= (nth 1 cache) pt (nth 2 cache)))
      (pcase-let* ((sections (chirp-compose--sections))
                   (`(,start ,end ,idx) (chirp-compose--active-section sections))
                   (multi (consp (cdr sections)))
                   (thread-p (or chirp-compose--continuation multi))
                   (text (string-trim (car (chirp-compose--content start end))))
                   (n (chirp-backend-tweet-weighted-length text))
                   (pos (if multi (format " %d/%d ·" (1+ idx) (length sections)) ""))
                   (label (format "%s %d/%d%s" pos n chirp-backend-standard-post-limit
                                  (cond ((<= n chirp-backend-standard-post-limit) "")
                                        (thread-p " · Split")
                                        (t " · Note")))))
        (setq chirp-compose--count-cache
              (list tick start end
                    (cond ((or (> n chirp-backend-long-post-limit)
                               (and thread-p (> n chirp-backend-standard-post-limit)))
                           (propertize label 'face 'error))
                          ((> n chirp-backend-standard-post-limit)
                           (propertize label 'face 'mode-line-emphasis))
                          ((> n 260) (propertize label 'face 'warning))
                          (t label))))))
    (nth 3 chirp-compose--count-cache)))

(defun chirp-compose--mention-bounds ()
  "Return the bounds of the draft's @mention at or just before point."
  (when-let* ((section (and chirp-compose-body-start-marker
                            (<= chirp-compose-body-start-marker (point)
                                chirp-compose-body-end-marker)
                            (chirp-compose--active-section)))
              ((<= (car section) (point) (cadr section))))
    (save-excursion
      (save-restriction
        (narrow-to-region (car section) (cadr section))
        (when (eq (char-after) ?@) (forward-char))
        (skip-chars-forward "A-Za-z0-9_")
        (save-match-data
          (when (looking-back "\\(?:^\\|[^A-Za-z0-9_@]\\)\\(@[A-Za-z0-9_]+\\)"
                              (line-beginning-position))
            (cons (match-beginning 1) (point))))))))

(defun chirp-compose--mention-query ()
  "Return the handle prefix at point when long enough for an X lookup."
  (when-let* ((bounds (chirp-compose--mention-bounds))
              (start (1+ (car bounds)))
              ((>= (- (point) start) 2)))
    (buffer-substring-no-properties start (point))))

(defun chirp-compose--collect-authors (source target)
  "Collect authors from TARGET and the posts displayed in SOURCE."
  (let (rows)
    (cl-flet ((add (post)
                (when-let* ((handle (plist-get post :author-handle)))
                  (push (list handle (or (plist-get post :author-name) handle)
                              (plist-get post :author-avatar-url)) rows))))
      (when-let* ((window (get-buffer-window source)))
        (with-current-buffer source
          (save-restriction
            (narrow-to-region (window-start window) (window-end window t))
            (add (get-text-property (point-min) 'chirp-entry-item))
            (chirp-map-buffer-entries source (lambda (post)
                                               (add post)
                                               (add (plist-get post :quoted-tweet))) 'tweet))))
      (add target))
    (seq-uniq rows (lambda (a b) (string-equal-ignore-case (car a) (car b))))))

(defun chirp-compose--mention-match-p (input row)
  "Return non-nil if INPUT appears in the handle or name in ROW."
  (let ((case-fold-search t) (pattern (regexp-quote input)))
    (or (string-match-p pattern (car row)) (string-match-p pattern (cadr row)))))

(defun chirp-compose--mention-entry (query &optional immediate)
  "Look up QUERY, skipping the typing delay when IMMEDIATE."
  (let* ((previous chirp-compose--mention)
         (same (equal query (car previous))))
    (if (and same (nth 2 previous)) previous
      (let* ((buffer (current-buffer))
             (local (seq-filter (apply-partially #'chirp-compose--mention-match-p query)
                                chirp-compose--source-authors))
             (entry (if same previous
                      (list query (or (and previous (string-prefix-p (car previous) query t)
                                           (cadr previous)) local) nil))))
        (setq chirp-compose--mention entry)
        (setf (nth 2 entry) t)
        (cl-labels
            ((finish (users _)
               (when (and (buffer-live-p buffer)
                          (eq entry (buffer-local-value 'chirp-compose--mention buffer)))
                 (with-current-buffer buffer
                   (let ((waiter (nth 2 entry)))
                     (setf (cadr entry)
                           (append local (cl-loop for user in users for h = (plist-get user :handle)
                                                  when (and h (not (assoc-string h local t)))
                                                  collect (list h (or (plist-get user :name) h)
                                                                (plist-get user :avatar-url))))
                           (nth 2 entry) nil)
                     (when (functionp waiter) (funcall waiter))))))
             (lookup ()
               (when (and (buffer-live-p buffer)
                          (eq entry (buffer-local-value 'chirp-compose--mention buffer)))
                 (with-current-buffer buffer
                   (if (equal query (chirp-compose--mention-query))
                       (chirp-backend-search-users
                        query #'finish (lambda (reason) (finish nil nil)
                                         (message "Mention lookup: %s" reason)))
                     (setq chirp-compose--mention nil))))))
          (if (or immediate same) (lookup) (run-at-time 0.12 nil #'lookup)))
        entry))))

(defun chirp-compose--complete-current-mention ()
  "Complete the current mention using the results already at hand."
  (interactive)
  (let ((completion-at-point-functions
         (list (apply-partially #'chirp-compose-mention-completion-at-point chirp-compose--mention))))
    (completion-at-point)))

;;;###autoload
(defun chirp-compose-complete-mention ()
  "Complete a visible account at point or wait for X search results."
  (interactive)
  (let* ((query (chirp-compose--mention-query))
         (entry (and query (chirp-compose--mention-entry query t))))
    (cond
     ((not query) (completion-at-point))
     ((or (not (nth 2 entry))
          (seq-some (apply-partially #'chirp-compose--mention-match-p query)
                    chirp-compose--source-authors))
      (chirp-compose--complete-current-mention))
     (t
      (let ((buffer (current-buffer)) (window (selected-window))
            (session (chirp-x-session-key)) (pos (point)) (tick (buffer-chars-modified-tick)))
        (message "Searching X for @%s…" query)
        (setf (nth 2 entry)
              (lambda ()
                (chirp-defer-in-view
                 (lambda ()
                   ;; Completion frontends display their popup after a command.
                   (if (cadr entry)
                       (push '(no-record . chirp-mention-ready) unread-command-events)
                     (message "No matching X accounts for @%s" query)))
                 :window window :buffer buffer :session session
                 :check (lambda () (and (= pos (point)) (= tick (buffer-chars-modified-tick))
                                        (not buffer-read-only)))))))))))

(defun chirp-compose--avatar-ready (success path)
  "Show the downloaded avatar at PATH in visible completion rows on SUCCESS."
  (when (and success chirp-show-avatars)
    (walk-windows
     (lambda (win)
       (chirp-media-map-visible-property
        win 'chirp-mention-avatar
        (lambda (file start end)
          (when-let* (((equal file path))
                      (size (get-text-property start 'chirp-avatar-size))
                      (image (chirp-media-avatar-file-image path size)))
            (with-silent-modifications
              (put-text-property start end 'display image))))))
     'nomini 'visible)))

(defun chirp-compose--mention-avatar (url requested)
  "Return the avatar for URL, sharing REQUESTED paths within one completion."
  (when-let* (url (limit (chirp-render--author-avatar-size)))
    (let* ((size (min limit (frame-char-height) (* 2 (frame-char-width))))
           (chirp-media-render-from-cache-only t)
           (image (chirp-media-avatar-image url size)))
      (concat (if image (propertize "  " 'display image)
                (propertize "  " 'display `(space :width (,size)) 'chirp-avatar-size size
                            'chirp-mention-avatar
                            (with-memoization (gethash url requested)
                              (chirp-media-prefetch-file url "avatars" "jpg" #'chirp-compose--avatar-ready))))
              " "))))

(defun chirp-compose--mention-affix (handle row requested)
  "Format HANDLE with ROW's name and avatar using REQUESTED paths."
  (let ((label (copy-sequence handle)))
    (add-face-text-property 0 (length label) '(:weight normal) nil label)
    (list label "@"
          (when row
            (concat "  " (chirp-compose--mention-avatar (nth 2 row) requested)
                    (propertize (cadr row) 'face '(:inherit chirp-author-face :weight normal)))))))

(defun chirp-compose--mention-table (entry requested)
  "Complete by name or handle in ENTRY, tracking REQUESTED avatars until dismissal."
  (lambda (input pred action)
    (pcase action
      ('metadata `(metadata (category . chirp-mention) (display-sort-function . identity)
                            (affixation-function
                             . ,(lambda (cands)
                                  (cl-loop for handle in cands for row = (assoc-string handle (cadr entry) t)
                                           collect (chirp-compose--mention-affix handle row requested))))))
      ((or 'nil 't 'lambda)
       ;; A frontend keeps its table as the user types or backspaces.
       (when-let* ((query (chirp-compose--mention-query))
                   ((not (string-equal-ignore-case query (car entry)))))
         (setq entry (chirp-compose--mention-entry query)))
       (let* ((from-x (and (not (nth 2 entry)) (string-equal-ignore-case input (car entry))))
              (handles (cl-loop for row in (cadr entry) for handle = (car row)
                                when (and (or from-x (chirp-compose--mention-match-p input row))
                                          (or (not pred) (funcall pred handle)))
                                collect handle)))
         (setq handles (delete-dups handles))
         (cond
          ((eq action t) handles)
          ((eq action 'lambda) (member input handles))
          ((null (cdr handles)) (or (equal input (car handles)) (car handles)))
          (t (let ((prefix (try-completion "" handles)))
               (if (string-prefix-p input prefix t) prefix input)))))))))

(defun chirp-compose-mention-completion-at-point (&optional entry)
  "Offer handles at point, using ENTRY when completing a finished lookup."
  (when-let* ((query (chirp-compose--mention-query))
              (entry (if entry (and (equal query (car entry)) entry)
                       (chirp-compose--mention-entry query))))
    (list (- (point) (length query)) (point)
          (chirp-compose--mention-table entry (make-hash-table :test #'equal))
          :exclusive 'no)))

(defun chirp-compose--post-text (tweet)
  "Return the full locally available text of TWEET for preview."
  (or (chirp-first-nonblank (plist-get tweet :text))
      (chirp-compose--target-media-summary tweet)
      (car (chirp-tweet-candidate-urls tweet))))

(defun chirp-compose--preview-post (choices)
  "Return the highlighted post from minibuffer CHOICES."
  (or (when-let* ((window (get-buffer-window "*Completions*"))
                  ((eq (buffer-local-value 'completion-reference-buffer (window-buffer window))
                       (current-buffer))))
        (get-text-property (window-point window) 'chirp-post (window-buffer window)))
      (cdr (assoc
            (if (and (bound-and-true-p vertico--input) (fboundp 'vertico--candidate))
                (vertico--candidate)
              (car (completion-all-sorted-completions)))
            choices))
      (and (string-empty-p (minibuffer-contents-no-properties)) (cdar choices))))

(defun chirp-compose--pick-post (choices table handle)
  "Read a post from HANDLE using CHOICES and completion TABLE."
  (let (preview last scroll-window)
    (cl-labels
        ((show ()
           (let ((tweet (chirp-compose--preview-post choices)))
             (unless (eq tweet last)
               (setq last tweet)
               (with-current-buffer preview
                 (let ((inhibit-read-only t))
                   (erase-buffer)
                   (when tweet
                     (when-let* ((name (chirp-first-nonblank (plist-get tweet :author-name))))
                       (insert (propertize name 'face 'chirp-author-face) " "))
                     (insert (propertize (concat "@" (plist-get tweet :author-handle))
                                         'face 'chirp-handle-face)
                             "\n\n" (chirp-compose--post-text tweet)))
                   (goto-char (point-min))))
               (when-let* ((win (get-buffer-window preview)))
                 (set-window-start win 1)))))
         (close ()
           (when (buffer-live-p preview)
             (quit-windows-on preview)
             (kill-buffer preview)
             (setq minibuffer-scroll-window scroll-window))
           (setq preview nil last nil))
         (toggle ()
           (interactive)
           (if preview
               (progn (remove-hook 'post-command-hook #'show t) (close))
             (setq preview (generate-new-buffer "*Chirp post preview*"))
             (with-current-buffer preview (special-mode) (visual-line-mode 1))
             (setq scroll-window minibuffer-scroll-window
                   minibuffer-scroll-window
                   (display-buffer-in-side-window preview '((side . right))))
             (add-hook 'post-command-hook #'show 90 t)
             (show))))
      (unwind-protect
          (minibuffer-with-setup-hook
              (lambda ()
                (use-local-map (make-composed-keymap
                                (define-keymap "C-c C-p" #'toggle) (current-local-map))))
            (cdr (assoc (completing-read (format "Choose a post by @%s (C-c C-p toggles preview): " handle)
                                         table nil t)
                        choices)))
        (close)))))

(defun chirp-compose--read-post (handle tweets)
  "Choose one of HANDLE's posts from TWEETS, newest first."
  (let* ((own (seq-filter (lambda (tweet)
                            (chirp-same-handle-p handle (plist-get tweet :author-handle)))
                          tweets))
         (recent (cl-stable-sort own (lambda (a b) (time-less-p b a))
                                 :key (lambda (tweet)
                                        (if-let* ((date (plist-get tweet :created-at)))
                                            (date-to-time date) 0))))
         (choices
          (cl-loop for tweet in recent for n from 1
                   for url = (car (chirp-tweet-candidate-urls tweet))
                   when url collect
                   (cons (propertize
                          (format "%02d  %s  %s" n
                                  (if-let* ((date (plist-get tweet :created-at)))
                                      (chirp-render-timestamp date) "")
                                  (truncate-string-to-width
                                   (string-clean-whitespace (chirp-compose--post-text tweet))
                                   100 nil nil "…"))
                          'chirp-post tweet)
                         tweet))))
    (unless choices (user-error "No recent posts by @%s" handle))
    (chirp-compose--pick-post
     choices (lambda (string pred action)
               (if (eq action 'metadata)
                   '(metadata (display-sort-function . identity))
                 (complete-with-action action choices string pred)))
     handle)))

;;;###autoload
(defun chirp-compose-insert-post-link ()
  "Replace the @mention at point with a link to one of that account's posts."
  (interactive)
  (barf-if-buffer-read-only)
  (let* ((bounds (or (chirp-compose--mention-bounds)
                     (user-error "Place point on an @handle in the draft")))
         (handle (buffer-substring-no-properties (1+ (car bounds)) (cdr bounds)))
         (draft (current-buffer)) (window (selected-window))
         (session (chirp-x-session-key)) (tick (buffer-chars-modified-tick)))
    (message "Loading posts from @%s…" handle)
    (chirp-backend-user-posts
     handle
     (lambda (tweets _envelope)
       (chirp-defer-in-view
        (lambda ()
          (when-let* ((tweet (chirp-compose--read-post handle tweets))
                      ((eq (current-buffer) draft)) ((= tick (buffer-chars-modified-tick))))
            (atomic-change-group
              (delete-region (car bounds) (cdr bounds))
              (goto-char (car bounds))
              (insert (car (chirp-tweet-candidate-urls tweet))))))
        :window window :buffer draft :session session
        :check (lambda () (and (not buffer-read-only) (= tick (buffer-chars-modified-tick))
                               (<= (car bounds) (point) (cdr bounds))))))
     #'chirp-actions--show-error)))

(defun chirp-actions--tweet-at-point (&optional outer)
  "Return the tweet at point, using the enclosing entry when OUTER is non-nil."
  (let ((entry (if outer (chirp--text-property-at-point 'chirp-entry-item)
                 (chirp-entry-at-point))))
    (if (eq (plist-get entry :kind) 'tweet)
        entry
      (user-error "Current entry is not a tweet"))))

(defun chirp-actions--handle-at-point (&optional noerror)
  "Return the current author's handle, or nil if absent and NOERROR is set."
  (let* ((entry (chirp-entry-at-point))
         (handle (or (plist-get entry :handle)
                     (plist-get entry :author-handle)
                     (chirp-author-handle-at-point))))
    (if handle
        (string-remove-prefix "@" handle)
      (unless noerror (user-error "No profile available at point")))))

(defun chirp-actions--show-error (message)
  "Show MESSAGE as a condensed action failure."
  (message "Chirp action failed: %s"
           (replace-regexp-in-string "[\r\n]+" "  " message)))

(defun chirp-actions--format-error (args reason)
  "Format error REASON for backend action ARGS."
  (if (and (equal (car args) "bookmark")
           (string-match-p "(HTTP 404)" reason))
      (format "%s. Open https://x.com/i/status/%s to bookmark on X."
              reason (cadr args))
    reason))

(defun chirp-actions--write-session (&optional require-login)
  "Return the active account if it can act on the current view.
When REQUIRE-LOGIN is non-nil, signal a user error if signed out."
  (let ((session (chirp-x-session-key)))
    (when (and require-login (null session)) (user-error "Sign in to X first"))
    (when (and chirp-view-session (not (equal chirp-view-session session)))
      (user-error "Refresh this view for the current X account first"))
    session))

(cl-defun chirp-actions--perform
    (args on-success &optional on-error (session (chirp-actions--write-session)))
  "Run action ARGS and call ON-SUCCESS with the decoded payload.
ON-ERROR receives failures.  SESSION is the validated initiating account."
  (let ((fail (or on-error
                  (lambda (reason)
                    (chirp-actions--show-error (chirp-actions--format-error args reason))))))
    (chirp-backend-request
     args
     (lambda (data envelope)
       (if (equal session (chirp-x-session-key))
           (progn
             (chirp-backend-clear-cache)
             (funcall on-success data envelope))
         (funcall fail "X account changed")))
     fail)))

(defun chirp-actions--sync-metric
    (session id state-key count-key target confirmed &optional origin-buffer)
  "Redraw the metric for ID in views belonging to SESSION.
When CONFIRMED, commit TARGET to STATE-KEY and adjust COUNT-KEY.
ORIGIN-BUFFER is included even if its `chirp-view-session' is nil."
  (when confirmed (chirp-set-tweet-state-override id state-key target session))
  (chirp-map-session-views
   session
   (lambda (buffer)
     (let ((removes-row
            (and confirmed (not target)
                 (eq state-key
                     (chirp-collection-state-key chirp--timeline-kind
                                                 chirp--profile-view-mode)))))
       (chirp-update-tweet-by-id
        buffer id
        (lambda (tweet)
          (when (and confirmed
                     (not (eq target (chirp-boolean-value (plist-get tweet state-key)))))
            (plist-put tweet state-key target)
            (plist-put tweet count-key
                       (chirp-adjust-count (plist-get tweet count-key) (if target 1 -1)))))
        (if removes-row 'full t))))
   origin-buffer))

(defun chirp-actions--set-state (id state-key command count-key state-value success-message)
  "Set tweet ID's STATE-KEY using COMMAND.

Preview the change in open views until X confirms or rejects it.
COUNT-KEY is adjusted locally to reflect STATE-VALUE.  Display SUCCESS-MESSAGE
when the request succeeds."
  (let* ((session (chirp-actions--write-session))
         (origin (current-buffer))
         (view-session chirp-view-session)
         (override-session (or session view-session))
         (key (list view-session id state-key))
         (generation chirp--session-generation)
         (args (list command id)))
    (if (gethash key chirp-pending-tweet-states)
        (message "%s already in progress…" (capitalize command))
      (cl-labels ((finish (reason)
                    (when (= generation chirp--session-generation)
                      (remhash key chirp-pending-tweet-states)
                      (chirp-actions--sync-metric override-session id state-key count-key
                                                  state-value (null reason) origin)
                      (if reason
                          (chirp-actions--show-error (chirp-actions--format-error args reason))
                        (message "%s" success-message)))))
        (puthash key (if state-value 'on 'off) chirp-pending-tweet-states)
        (chirp-actions--sync-metric override-session id state-key count-key state-value nil origin)
        (message "%s…" (capitalize command))
        (condition-case err
            (chirp-actions--perform args (lambda (_data _envelope) (finish nil)) #'finish session)
          (error (finish (error-message-string err))))))))

(defun chirp-actions--listed-state-p (key)
  "Return non-nil when the current collection establishes state KEY."
  (eq key (chirp-collection-state-key chirp--timeline-kind chirp--profile-view-mode)))

(defun chirp-actions--toggle-state (state-key command-on command-off count-key
                                              success-on success-off)
  "Toggle the current tweet STATE-KEY using COMMAND-ON and COMMAND-OFF.

Adjust COUNT-KEY and display SUCCESS-ON or SUCCESS-OFF for the resulting state."
  (let* ((listed (chirp-actions--listed-state-p state-key))
         (tweet (chirp-actions--tweet-at-point (or listed (eq state-key :liked-p))))
         (id (or (plist-get tweet :id) (user-error "Current tweet has no id")))
         (next-state (not (or listed (chirp-boolean-value (plist-get tweet state-key)))))
         (command (if next-state command-on command-off))
         (success-message (if next-state success-on success-off)))
    (chirp-actions--set-state id state-key command count-key next-state success-message)))

(defun chirp-toggle-like-at-point ()
  "Toggle a like on the enclosing post, even when point is inside a quote."
  (interactive)
  (chirp-actions--toggle-state
   :liked-p
   "like"
   "unlike"
   :like-count
   "Liked."
   "Like removed."))

(defun chirp-toggle-bookmark-at-point ()
  "Toggle bookmark state for the tweet at point."
  (interactive)
  (chirp-actions--toggle-state
   :bookmarked-p
   "bookmark"
   "unbookmark"
   :bookmark-count
   "Bookmarked."
   "Bookmark removed."))

(defun chirp-toggle-retweet-at-point ()
  "Toggle retweet state for the tweet at point."
  (interactive)
  (unless (chirp-post-action-available-p (chirp-actions--tweet-at-point) 'retweet)
    (user-error "This protected post cannot be reposted"))
  (chirp-actions--toggle-state
   :retweeted-p
   "retweet"
   "unretweet"
   :retweet-count
   "Retweeted."
   "Retweet removed."))

(defun chirp-actions--follow-state (entry)
  "Return the relationship to the account represented by ENTRY."
  (cond ((or (plist-get entry :viewer-following-p) (plist-get entry :author-following-p))
         'following)
        ((plist-get entry :follow-requested-p) 'requested)))

(defun chirp-actions--sync-follow (session handle following pending)
  "Show the FOLLOWING and PENDING state for HANDLE in views of SESSION."
  (chirp-map-session-views
   session
   (lambda (buffer)
     (let (visible-change)
       (chirp-map-buffer-entries
        buffer
        (lambda (row)
          (dolist (item (list row (plist-get row :quoted-tweet)))
            (when (and item (string-equal-ignore-case
                             handle (or (plist-get item :author-handle)
                                        (plist-get item :handle) "")))
              (let ((tweet-p (eq (plist-get item :kind) 'tweet)))
                (plist-put item (if tweet-p :author-following-p :viewer-following-p)
                           following)
                (plist-put item :follow-requested-p pending)
                (unless tweet-p (setq visible-change t)))))))
       (when visible-change
         (chirp-request-rerender buffer nil (cons 'user (downcase handle))))))))

(defun chirp-actions--set-follow (follow)
  "Follow the account at point when FOLLOW is non-nil, otherwise unfollow it."
  (let* ((entry (chirp-entry-at-point))
         (handle (chirp-actions--handle-at-point))
         (before (chirp-actions--follow-state entry))
         (session (chirp-actions--write-session)))
    (chirp-actions--perform
     (list (if follow "follow" "unfollow") handle)
     (lambda (data _envelope)
       (let* ((pending (and follow
                            (not (chirp--user-relationship data "following"))
                            (chirp--user-relationship
                             data "follow_request_sent"
                             (or (plist-get entry :protected-p)
                                 (plist-get entry :author-protected-p)))))
              (following (and follow (not pending))))
         (chirp-actions--sync-follow session handle following pending)
         (message (cond (pending "Follow request sent to @%s.")
                        (follow "Now following @%s.")
                        ((eq before 'requested) "Cancelled follow request to @%s.")
                        (t "Unfollowed @%s.")) handle)))
     nil session)))

(defun chirp-toggle-follow-user-at-point ()
  "Toggle the follow relationship for the user at point."
  (interactive)
  (chirp-actions--set-follow (not (chirp-actions--follow-state (chirp-entry-at-point)))))

(defvar chirp-actions--relationship-states (make-hash-table :test #'equal)
  "Confirmed or pending changes keyed by view session and author handle.")

(defvar chirp-actions--last-sent nil
  "Cons of (SESSION . TWEET-ID) for the most recent confirmed post.")

(defun chirp-actions-reset-session ()
  "Clear per-session action and relationship state."
  (chirp-cache-clear chirp-actions--relationship-states)
  (setq chirp-actions--last-sent nil))

(defun chirp-actions--relationship-state (key)
  "Return the cached or displayed relationship state for KEY."
  (gethash key chirp-actions--relationship-states
           (plist-get (chirp-entry-at-point) (nth 2 key))))

(defun chirp-actions--relationship-key (&optional mute)
  "Return the MUTE or block cache key for the author at point."
  (when-let* ((handle (chirp-actions--handle-at-point t)))
    (list chirp-view-session (downcase handle) (if mute :mute-state :block-state))))

;;;###autoload
(defun chirp-toggle-block-at-point ()
  "Toggle the block on the author at point after confirmation."
  (interactive)
  (chirp-actions--toggle-relationship nil))

;;;###autoload
(defun chirp-toggle-mute-at-point ()
  "Toggle the mute on the author at point after confirmation."
  (interactive)
  (chirp-actions--toggle-relationship t))

(defun chirp-actions--toggle-relationship (mute)
  "Toggle account muting when MUTE is non-nil, otherwise blocking."
  (let* ((key (or (chirp-actions--relationship-key mute) (user-error "No author at point")))
         (handle (cadr key))
         (verb (if mute "Mute" "Block"))
         (undo (if mute "Unmute" "Unblock"))
         (on (if mute 'muted 'blocked))
         (off (if mute 'unmuted 'unblocked))
         (session (chirp-actions--write-session))
         (generation chirp--session-generation)
         (buffer (current-buffer))
         (window (selected-window))
         (previous (gethash key chirp-actions--relationship-states))
         (state (chirp-actions--relationship-state key)))
    (if (eq state 'pending)
        (message "Updating %s for @%s…" (downcase verb) handle)
      (cl-labels
          ((restore ()
             (when (= generation chirp--session-generation)
               (if previous
                   (chirp-cache-put key previous chirp-actions--relationship-states)
                 (remhash key chirp-actions--relationship-states))))
           (fail (reason)
             (restore)
             (chirp-actions--show-error reason))
           (submit (unblock)
             (if (not (equal session (chirp-x-session-key)))
                 (progn (fail "X account changed") nil)
               (chirp-cache-put key 'pending chirp-actions--relationship-states)
               (chirp-actions--perform
                (list (downcase (if unblock undo verb)) handle)
                (lambda (_data _envelope)
                  (when (= generation chirp--session-generation)
                    (chirp-cache-put key (if unblock off on)
                                     chirp-actions--relationship-states))
                  (chirp-timeline-reload-primary)
                  (when (and (eq buffer (window-buffer (selected-window)))
                             (not (chirp--persistent-timeline-buffer-p buffer))
                             (buffer-live-p buffer))
                    (with-current-buffer buffer
                      (when chirp--refresh-function (funcall chirp--refresh-function))))
                  (message "%s @%s on X." (capitalize (symbol-name (if unblock off on))) handle))
                #'fail session)
               t))
           (prompt-and-submit (current)
             (let ((unblock (eq current on))
                   submitted)
               (unwind-protect
                   (cond
                    ((not (equal session (chirp-x-session-key)))
                     (chirp-actions--show-error "X account changed"))
                    ((y-or-n-p (format "%s @%s on X? " (if unblock undo verb) handle))
                     (setq submitted (submit unblock))))
                 (unless submitted (restore)))))
           (confirm-and-submit (current &optional async)
             (if async
                 (let ((unblock (eq current on)))
                   (chirp-defer-in-view
                    (lambda () (prompt-and-submit current))
                    :window window :buffer buffer :session session
                    :check (lambda () (equal key (chirp-actions--relationship-key mute)))
                    :on-inactive
                    (lambda ()
                      (if (and (= generation chirp--session-generation)
                               (equal session (chirp-x-session-key)))
                          (progn
                            (chirp-cache-put key current chirp-actions--relationship-states)
                            (when (buffer-live-p buffer)
                              (message "Confirm %s for @%s from the Chirp view."
                                       (downcase (if unblock undo verb)) handle)))
                        (restore)
                        (unless (equal session (chirp-x-session-key))
                          (chirp-actions--show-error "X account changed"))))))
               (prompt-and-submit current))))
        (condition-case err
            (if state
                (confirm-and-submit state)
              (chirp-cache-put key 'pending chirp-actions--relationship-states)
              (chirp-backend-relationship-state
               handle mute
               (lambda (current) (confirm-and-submit current t))
               #'fail))
          (error (fail (error-message-string err))))))))

(defun chirp-actions--post-owner (tweet &optional viewer)
  "Return self, other, or nil for TWEET, using VIEWER when supplied."
  (if (plist-get tweet :author-self-p) 'self
    (when-let* ((author (plist-get tweet :author-handle))
                (handle (or viewer (chirp-backend-viewer-handle))))
      (if (string-equal-ignore-case handle author) 'self 'other))))

(defun chirp-delete-at-point ()
  "Delete your post at point after confirmation."
  (interactive)
  (let* ((session (chirp-actions--write-session))
         (tweet (chirp-actions--tweet-at-point))
         (id (or (plist-get tweet :id) (user-error "Current tweet has no id")))
         (target (if-let* ((text (chirp-first-nonblank (plist-get tweet :article-title)
                                                       (plist-get tweet :text))))
                     (format "post “%s”" (truncate-string-to-width
                                         (string-clean-whitespace (substring-no-properties text))
                                         60 nil nil "…"))
                   (if-let* ((media (chirp-compose--target-media-summary tweet)))
                       (format "this post (%s)" media)
                     "this post")))
         (buffer (current-buffer))
         (window (selected-window)))
    (cl-labels ((confirm ()
                  (when (and (y-or-n-p (format "Delete %s? " target))
                             (equal session (chirp-x-session-key)))
                    (chirp-actions--perform
                     (list "delete" id)
                     (lambda (_data _envelope)
                       (chirp-remove-deleted-post id)
                       (message "Post deleted."))
                     nil session))))
      (pcase (chirp-actions--post-owner tweet)
        ('self (confirm))
        ('other (user-error "You can only delete your own posts"))
        (_ (chirp-backend-whoami
            (lambda (viewer _)
              (if (not (eq (chirp-actions--post-owner tweet (plist-get viewer :handle)) 'self))
                  (message "You can only delete your own posts")
                (chirp-defer-in-view
                 #'confirm
                 :window window :buffer buffer :session session
                 :check (lambda () (equal id (chirp-entry-id-at-point)))
                 :on-inactive
                 (lambda ()
                   (cond
                    ((not (equal session (chirp-x-session-key)))
                     (chirp-actions--show-error "X account changed"))
                    ((buffer-live-p buffer)
                     (message "Return to the Chirp view to delete %s." target)))))))
            #'chirp-actions--show-error))))))

(defun chirp-compose-open-target ()
  "Open the reply or quote target URL in a browser."
  (interactive)
  (if chirp-compose-target-url
      (chirp-browse-externally chirp-compose-target-url)
    (user-error "No target URL for this draft")))

(defun chirp-compose--format-shortcuts ()
  "Return compact compose shortcut hints for the header line."
  (concat
   " "
   (mapconcat
    (lambda (pair)
      (concat (propertize (car pair) 'face 'help-key-binding)
              " "
              (propertize (cdr pair) 'face 'shadow)))
    '(("C-c C-c" . "send") ("C-c C-k" . "cancel") ("C-c /" . "split")
      ("C-c C-a" . "media") ("C-c C-v" . "paste"))
    "  ")))

(defun chirp-compose--header-line ()
  "Return the header-line string for the current compose buffer."
  (cond
   (chirp--send-progress (string-replace "%" "%%" chirp--send-progress))
   (chirp-compose-sending (propertize " Sending draft…" 'face 'mode-line-emphasis))
   (chirp-compose--notice (concat " " (propertize chirp-compose--notice 'face 'warning)))
   (t chirp-compose--header-shortcuts)))

(defun chirp-compose--target-media-summary (tweet)
  "Return a compact media summary for TWEET, or nil."
  (when-let* ((media (plist-get tweet :media)))
    (let ((photos 0) (videos 0) (gifs 0))
      (dolist (item media)
        (pcase (plist-get item :type)
          ("video" (cl-incf videos))
          ("animated_gif" (cl-incf gifs))
          (_ (cl-incf photos))))
      (when-let* ((parts
                   (delq nil
                         (list (when (> photos 0) (format "%d %s" photos (if (= photos 1) "photo" "photos")))
                               (when (> videos 0) (format "%d %s" videos (if (= videos 1) "video" "videos")))
                               (when (> gifs 0) (if (= gifs 1) "GIF" (format "%d GIFs" gifs)))))))
        (string-join parts ", ")))))

(defun chirp-compose--preview-lines (text)
  "Return up to four excerpt lines from TEXT for a compose target card."
  (when text
    (let* ((lines (split-string text "\n" t "[ \t\r]+"))
           (clipped (truncate-string-to-width (string-join (seq-take lines 4) "\n")
                                              260 nil nil "…")))
      (split-string (if (and (nth 4 lines) (not (string-suffix-p "…" clipped)))
                        (concat clipped "…")
                      clipped)
                    "\n"))))

(defun chirp-compose--target-label (handle)
  "Style HANDLE or fall back to the target post ID."
  (if handle
      (propertize (concat "@" handle) 'face 'chirp-handle-face)
    (propertize (or chirp-compose-target-id "post") 'face 'chirp-meta-face)))

(defun chirp-compose--target-card-string (tweet)
  "Return a styled card for TWEET with reply context in quote drafts."
  (let* ((bar (chirp-render-card-rail 'chirp-quote-border 'chirp-quoted-tweet-block-face))
         (name (when-let* ((author (chirp-first-nonblank (plist-get tweet :author-name))))
                 (chirp-render-account-label author 'chirp-author-face
                                             (plist-get tweet :author-blue-verified-p))))
         (handle (chirp-first-nonblank chirp-compose-target-handle))
         (heading
          (concat
           (when name (propertize name 'face 'chirp-quoted-tweet-face))
           (when (and name handle) " ")
           (when (or handle (not name)) (chirp-compose--target-label handle))
           (when-let* ((summary (chirp-compose--target-media-summary tweet)))
             (propertize (format " · %s" summary) 'face 'chirp-meta-face))))
         (header-line
          (if chirp-compose-target-url
              (propertize heading 'pointer 'hand
                          'keymap chirp-compose--target-link-map
                          'help-echo (format "Click to open %s" chirp-compose-target-url))
            heading))
         (context (when-let* (((eq chirp-compose-kind 'quote)) (parent (plist-get tweet :reply-to-handle)))
                    (concat (propertize "Replying to " 'face 'chirp-meta-face)
                            (chirp-compose--target-label parent))))
         (lines (append (delq nil (list header-line context))
                        (chirp-compose--preview-lines (plist-get tweet :text))))
         (card (concat (mapconcat (lambda (line) (propertize (concat bar line) 'wrap-prefix bar))
                                  lines (propertize "\n" 'line-height t))
                       "\n")))
    (add-face-text-property 0 (length card) 'chirp-quoted-tweet-block-face 'append card)
    card))

(defun chirp-compose--reply-recipients (tweet)
  "Show other recipients of TWEET without shifting draft text or undo positions."
  (when-let* ((slot chirp-compose--recipients)
              ((not (overlay-get slot 'before-string)))
              (handles (cons (plist-get tweet :reply-to-handle) (plist-get tweet :reply-mentions)))
              (others (cdr (seq-uniq (cons chirp-compose-target-handle (remq nil handles))
                                     #'chirp-same-handle-p))))
    (chirp-backend-viewer-handle
     (lambda (viewer)
       (let ((names (cl-remove viewer others :test #'chirp-same-handle-p)))
         (overlay-put slot 'before-string
                      (if names (concat (if (cdr names) ", " " and ")
                                        (mapconcat #'chirp-compose--target-label names ", ")) "")))))))

(defun chirp-compose--content (&optional start end)
  "Return (TEXT . FILES) between START and END, defaulting to the active post."
  (save-restriction
    (widen)
    (let* ((active (unless (and start end) (chirp-compose--active-section)))
           (pos (or start (car active)))
           (limit (or end (cadr active)))
           text files)
      (while (< pos limit)
        (if-let* ((file (get-text-property pos 'chirp-image-file)))
            (progn (push file files) (setq pos (1+ pos)))
          (let ((next (next-single-property-change pos 'chirp-image-file nil limit)))
            (push (buffer-substring-no-properties pos next) text)
            (setq pos next))))
      (cons (apply #'concat (nreverse text)) (nreverse files)))))

(defun chirp-compose--init-display (tweet)
  "Insert the reply or quote context for TWEET and mark the editable body."
  (when (memq chirp-compose-kind '(reply quote))
    (let* ((start (point))
           (reply (eq chirp-compose-kind 'reply))
           (card (chirp-compose--target-card-string tweet))
           (rule (propertize "──" 'face 'chirp-reply-rail)))
      (insert (if reply (concat card "\n") "\n\n") rule " "
              (propertize (if reply "↳ Replying to " "Quoting ") 'face 'chirp-thread-reply-context-face)
              (chirp-compose--target-label chirp-compose-target-handle) " ")
      (when reply (setq chirp-compose--recipients (make-overlay (1- (point)) (point))))
      (insert rule (if reply "\n\n" (concat "\n" card)))
      (add-text-properties start (point) '(read-only t rear-nonsticky t field chirp-compose-info))
      (unless reply (goto-char start))))
  (setq-local chirp-compose-body-start-marker (copy-marker (point))
              chirp-compose-body-end-marker (copy-marker (point) t)))

(defun chirp-compose--process-lines (program &rest args)
  "Return PROGRAM output lines for ARGS, or nil on failure."
  (with-temp-buffer
    (let ((status (apply #'process-file program nil (list (current-buffer) nil) nil args)))
      (when (and (numberp status)
                 (zerop status))
        (split-string (buffer-string) "\n" t "[ \t\r]+")))))

(defconst chirp-compose--macos-paste-image-script
  "ObjC.import('AppKit');
function run() {
  var pb = $.NSPasteboard.generalPasteboard;
  var url = pb.stringForType($.NSPasteboardTypeFileURL);
  var img = url && !url.isNil() ? $.NSImage.alloc.initWithContentsOfURL($.NSURL.URLWithString(url))
                                 : $.NSImage.alloc.initWithPasteboard(pb);
  if (!img || img.isNil()) { throw new Error('No clipboard image'); }
  var tiff = img.TIFFRepresentation;
  if (!tiff || tiff.isNil()) { throw new Error('No image data'); }
  var rep = $.NSBitmapImageRep.imageRepWithData(tiff);
  if (!rep || rep.isNil()) { throw new Error('Could not decode image'); }
  var png = rep.representationUsingTypeProperties($.NSBitmapImageFileTypePNG, $());
  if (!png || png.isNil()) { throw new Error('Could not encode image'); }
  $.NSFileHandle.fileHandleWithStandardOutput.writeData(png);
}"
  "JXA script used on macOS to save a clipboard image as PNG.")

(defun chirp-compose--clipboard-source ()
  "Return a copied file path or (EXTENSION PROGRAM ARGS...) for clipboard data."
  (let (program)
    (cond
     ((eq system-type 'darwin)
      (let* ((cmd '("/usr/bin/osascript" "-l" "JavaScript" "-e"))
             (source (car (apply #'chirp-compose--process-lines
                                 (append cmd '("ObjC.import('AppKit');
var pb = $.NSPasteboard.generalPasteboard;
var url = pb.stringForType($.NSPasteboardTypeFileURL);
url && !url.isNil() ? ObjC.unwrap($.NSURL.URLWithString(url).path)
  : ObjC.deepUnwrap(pb.types).join(' ');"))))))
        (or (and source (file-name-absolute-p source) (chirp-x-media-type source) source)
            (cl-loop for type in (and source (not (file-name-absolute-p source)) (split-string source))
                     for mime = (pcase type
                                  ("public.mpeg-4" "video/mp4")
                                  ("com.apple.quicktime-movie" "video/quicktime")
                                  ("org.webmproject.webm" "video/webm")
                                  ("public.mpeg-2-transport-stream" "video/mp2t")
                                  (_ type))
                     for ext = (and (string-prefix-p "video/" mime t) (chirp-mime-extension mime))
                     when ext return (append (list ext) cmd (list "ObjC.import('AppKit');
function run(argv) { $.NSFileHandle.fileHandleWithStandardOutput.writeData(
  $.NSPasteboard.generalPasteboard.dataForType(argv[0])); }" type)))
            (append '(".png") cmd (list chirp-compose--macos-paste-image-script)))))
     ((eq system-type 'windows-nt)
      (when (setq program (executable-find "powershell.exe"))
        (let ((args '("-NoProfile" "-NonInteractive" "-STA" "-Command")))
          (or (car (apply #'chirp-compose--process-lines program
                          (append args '("[Console]::OutputEncoding = [Text.Encoding]::UTF8
(Get-Clipboard -Format FileDropList | Select-Object -First 1).FullName"))))
              (append (list ".png" program) args
                      '("$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.Windows.Forms
$image = [System.Windows.Forms.Clipboard]::GetImage()
if ($null -eq $image) { exit 1 }
$png = New-Object System.IO.MemoryStream
$image.Save($png, [System.Drawing.Imaging.ImageFormat]::Png)
$png.WriteTo([Console]::OpenStandardOutput())"))))))
     ((setq program (or (and (getenv "WAYLAND_DISPLAY") (executable-find "wl-paste"))
                        (and (getenv "DISPLAY") (executable-find "xclip"))))
      (let* ((wl (equal (file-name-nondirectory program) "wl-paste"))
             (args (if wl '("--no-newline" "--type") '("-selection" "clipboard" "-o" "-t")))
             (types (apply #'chirp-compose--process-lines program
                           (if wl '("--list-types") (append args '("TARGETS"))))))
        (or (when (member "text/uri-list" types)
              (when-let* ((uri (cl-find-if
                                (lambda (value) (string-prefix-p "file:///" value))
                                (apply #'chirp-compose--process-lines program
                                       (append args '("text/uri-list"))))))
                (dnd-get-local-file-name uri t)))
            (cl-loop for type in types
                     for ext = (chirp-mime-extension type)
                     when (and ext (not (equal ext ".svg")))
                     return (append (list ext program) args (list type)))))))))

(defun chirp-compose--cleanup-temp-attachments ()
  "Delete all temporary attachments owned by the current compose buffer."
  (dolist (file chirp-compose-temp-attachments)
    (ignore-error file-error (delete-file file)))
  (setq chirp-compose-temp-attachments nil))

(defun chirp-compose--insert-attachment (file)
  "Insert one editable attachment for FILE at point."
  (let* ((video (string-prefix-p "video/" (chirp-x-media-type file)))
         (preview (and (not video) (display-images-p)
                       (create-image file nil nil :max-width 64 :max-height 32
                                     :margin '(1 . 0)))))
    (insert (propertize "￼" 'chirp-image-file file 'rear-nonsticky t
                        'help-echo (file-name-nondirectory file)
                        'display (or preview (format "[%s%s]" (if video "Video · " "")
                                                     (file-name-nondirectory file)))))))

;;;###autoload
(defun chirp-compose-attach-media (file)
  "Insert an image or video FILE at point in the current post."
  (interactive (list (read-file-name "Attach media: " nil nil t)))
  (barf-if-buffer-read-only)
  (setq file (expand-file-name file))
  (chirp-x-media-size file)
  (let* ((section (chirp-compose--active-section))
         (files (cdr (chirp-compose--content (car section) (cadr section)))))
    (when (>= (length files) 4) (user-error "Up to four attachments per post"))
    (when (member file files) (user-error "File already attached"))
    (goto-char (max (car section) (min (point) (cadr section))))
    (chirp-compose--insert-attachment file)))

;;;###autoload
(defun chirp-compose-paste-media ()
  "Attach an image or video from the system clipboard to the current post."
  (interactive)
  (barf-if-buffer-read-only)
  (pcase (chirp-compose--clipboard-source)
    ((and (pred stringp) path) (chirp-compose-attach-media path))
    (`(,ext ,program . ,args)
     (let ((dir (expand-file-name chirp-compose-temporary-directory chirp-cache-directory)))
       (make-directory dir t)
       (let ((file (make-temp-file (expand-file-name "chirp-compose-" dir) nil ext))
             (coding-system-for-write 'binary))
         (unwind-protect
             (let ((status (apply #'process-file program nil (list (list :file file) nil) nil args)))
               (unless (equal status 0) (user-error "No image or video on the clipboard"))
               (chirp-compose-attach-media file)
               (push file chirp-compose-temp-attachments))
           (unless (member file chirp-compose-temp-attachments) (delete-file file))))))
    (_ (user-error "No image or video on the clipboard"))))

;;;###autoload
(defun chirp-open-last-sent ()
  "Open the last post sent from the current X session."
  (interactive)
  (unless (and (cdr chirp-actions--last-sent)
               (equal (car chirp-actions--last-sent) (chirp-x-session-key)))
    (user-error "No post sent from this session"))
  (chirp-thread-open (cdr chirp-actions--last-sent)))

(defconst chirp-compose--display-action
  '((display-buffer-reuse-window display-buffer-in-side-window display-buffer-same-window
     display-buffer-no-window)
    (side . bottom) (window-height . 0.3))
  "Display drafts below the timelines, falling back to the invoking window.")

(defun chirp-compose--discard (draft)
  "Restore windows showing DRAFT and dispose of its attachments and buffer."
  (with-current-buffer draft (set-buffer-modified-p nil))
  (when (get-buffer-window draft t) (quit-windows-on draft))
  (kill-buffer draft))

(defun chirp-compose--draft-posts (&optional sections)
  "Return nonempty posts in SECTIONS as (TEXT FILES START), in sending order."
  (cl-loop for (start end) in (or sections (chirp-compose--sections))
           for (body . files) = (chirp-compose--content start end)
           for text = (string-trim body)
           when (or files (not (string-empty-p text)))
           collect (list text files (copy-marker start))))

(defun chirp-compose--video-progress (draft source)
  "Return a progress callback for DRAFT and its SOURCE view.
Call with a nil stage to clear the display and log the timings."
  (let (stage started timings label)
    (lambda (next &optional sent total)
      (unless (eq stage next)
        (let ((now (float-time)))
          (when stage
            (push (format "%s %.1fs" stage (- now started)) timings))
          (setq stage next started now)))
      (let ((previous label)
            (text (pcase stage
                    ('init "Preparing video")
                    ('upload (format "Uploading video %.1f/%.1f MiB (%d%%)"
                                     (/ sent 1048576.0) (/ total 1048576.0)
                                     (/ (* 100 sent) total)))
                    ('processing "Processing video")
                    ('publish "Publishing"))))
        (setq label (and text (propertize (concat " · " text) 'face 'mode-line-emphasis)))
        (dolist (buffer (list draft source))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (when (or (null chirp--send-progress) (eq previous chirp--send-progress))
                (setq chirp--send-progress label)
                (force-mode-line-update))))))
      (when (and (null stage) timings)
        (message "Chirp video · %s" (string-join (nreverse timings) " · "))))))

(defun chirp-compose-send ()
  "Send this draft and release its attachments after confirmed success."
  (interactive)
  (when chirp-compose-sending (user-error "Draft is already sending"))
  (when (and chirp-compose--session
             (not (equal chirp-compose--session (chirp-x-session-key))))
    (user-error "X session changed.  Open a new draft or restore the original session"))
  (let* ((draft (current-buffer))
         (source chirp-compose-source-buffer)
         (frame (selected-frame))
         (session (chirp-x-session-key))
         (sections (chirp-compose--sections))
         (thread-p (or chirp-compose--continuation (consp (cdr sections))))
         (posts (chirp-compose--draft-posts sections))
         (step 0)
         (total (length posts))
         progress)
    (unless posts (user-error "Add text or attach media"))
    (cl-flet ((fail-section (marker fmt &rest args)
                (let ((pos (marker-position marker)))
                  (unless (<= (point-min) pos (point-max)) (widen))
                  (goto-char pos))
                (apply #'user-error fmt args)))
      (cl-loop for (text files start) in posts
               when (> (length files) 4)
               do (fail-section start "Up to four attachments per post")
               when (and thread-p
                         (> (chirp-backend-tweet-weighted-length text)
                            chirp-backend-standard-post-limit))
               do (fail-section start "Use C-c / to split the long post: %s"
                                (truncate-string-to-width text 40 nil nil "…"))))
    (setq chirp-compose-sending t
          chirp-compose--notice nil
          buffer-read-only t)
    (cl-labels ((restore (reason)
                  (when progress (funcall progress nil))
                  (when (buffer-live-p draft)
                    (with-current-buffer draft
                      (setq chirp-compose-sending nil
                            buffer-read-only nil
                            chirp-compose--notice
                            (cond
                             ((string-match-p "outcome is unknown" reason)
                              "Check your posts with C-c C-o before retrying")
                             (chirp-compose--continuation
                              "Continuing thread · C-c C-c retry · C-c C-k cancel")
                             (t
                              "Draft retained · C-c C-c retry · C-c C-k cancel"))))
                    (unless (or (get-buffer-window draft t)
                                (not (eq frame (selected-frame)))
                                (seq-some (lambda (window)
                                            (with-current-buffer (window-buffer window)
                                              (derived-mode-p 'chirp-compose-mode)))
                                          (window-list)))
                      (display-buffer
                       draft (append chirp-compose--display-action
                                     `((inhibit-same-window . ,(not (eq source (window-buffer))))
                                       (allow-no-window . t))))))
                  (chirp-actions--show-error
                   (if (buffer-live-p draft) (format "%s (%s)" reason (buffer-name draft)) reason)))
                (send-next ()
                  (with-current-buffer draft
                    (let ((cont chirp-compose--continuation)
                          (files (cadar posts)))
                      (setq progress
                            (when (seq-some (lambda (file)
                                              (string-prefix-p "video/" (chirp-x-media-type file)))
                                            files)
                              (chirp-compose--video-progress draft source)))
                      (message "%s" (if (> total 1)
                                        (format "Sending thread %d/%d…" (cl-incf step) total)
                                      "Sending draft…"))
                      (condition-case err
                          (chirp-backend-compose
                           :kind (if cont 'reply chirp-compose-kind)
                           :text (caar posts) :attachments files :progress progress
                           :target-id (if cont (cdr cont) chirp-compose-target-id)
                           :target-handle (unless cont chirp-compose-target-handle)
                           :callback #'sent :errback #'restore)
                        (error (restore (error-message-string err)))))))
                (sent (data _envelope)
                  (when progress (funcall progress nil))
                  (chirp-backend-clear-cache)
                  (let* ((id (plist-get data :id))
                         (same-session (equal session (chirp-x-session-key)))
                         (root-id (or (and (buffer-live-p draft)
                                           (car (buffer-local-value 'chirp-compose--continuation draft)))
                                      id)))
                    (when (and same-session root-id)
                      (setq chirp-actions--last-sent (cons session root-id)))
                    (pop posts)
                    (cond
                     ((null posts)
                      (when (buffer-live-p draft) (chirp-compose--discard draft))
                      (message (if (and same-session root-id) "Sent.  x v to view" "Sent.")))
                     ((buffer-live-p draft)
                      (with-current-buffer draft
                        (save-restriction
                          (widen)
                          (let ((inhibit-read-only t))
                            (delete-region chirp-compose-body-start-marker (nth 2 (car posts)))
                            (when (< (point) chirp-compose-body-start-marker)
                              (goto-char chirp-compose-body-start-marker))
                            (setq chirp-compose--continuation (cons root-id id)
                                  chirp-compose--session session
                                  chirp-compose--count-cache nil
                                  buffer-undo-list nil)))
                        (if same-session (send-next) (restore "X session changed"))))))))
      (send-next)
      (when (and (buffer-live-p draft) (buffer-local-value 'chirp-compose-sending draft))
        (quit-windows-on draft)))))

(defun chirp-compose-cancel ()
  "Cancel the current draft."
  (interactive)
  (when chirp-compose-sending (user-error "Draft is still sending"))
  (when (or (and (null chirp-compose--continuation)
                 (null (chirp-compose--draft-posts)))
            (yes-or-no-p (if chirp-compose--continuation
                             "Discard remaining thread posts? "
                           "Discard this draft? ")))
    (chirp-compose--discard (current-buffer))))

(defun chirp-compose--view-buffer-p (buffer)
  "Return non-nil when BUFFER is a live Chirp view buffer."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (derived-mode-p 'chirp-view-mode))))

(defun chirp-compose--source-buffer ()
  "Return the view buffer that should own a newly opened compose buffer."
  (or (and (chirp-compose--view-buffer-p (current-buffer)) (current-buffer))
      (when-let* (((active-minibuffer-window))
                  (origin (minibuffer-selected-window))
                  ((window-live-p origin))
                  (buffer (window-buffer origin))
                  ((chirp-compose--view-buffer-p buffer)))
        buffer)
      (window-buffer (selected-window))))

(defun chirp-compose-open (kind &optional tweet)
  "Open or resume this account's draft for KIND.

When TWEET is non-nil, use it as the reply or quote target."
  (unless (chirp-post-action-available-p tweet kind)
    (user-error (if (eq kind 'reply) "Replies are restricted on this post"
                  "This protected post cannot be quoted")))
  (let* ((source (chirp-compose--source-buffer))
         (session (with-current-buffer source (chirp-actions--write-session)))
         (id (plist-get tweet :id))
         (draft (seq-find (lambda (buf)
                            (with-current-buffer buf
                              (and (eq chirp-compose-kind kind)
                                   (equal chirp-compose--session session)
                                   (not chirp-compose-sending)
                                   (or (eq kind 'post)
                                       (equal chirp-compose-target-id id)))))
                          (buffer-list)))
         (source-authors (unless draft (chirp-compose--collect-authors source tweet))))
    (pop-to-buffer (or draft (generate-new-buffer "*chirp compose*"))
                   chirp-compose--display-action)
    (unless draft
      (chirp-compose-mode)
      (setq-local chirp-compose--session session
                  chirp-compose-kind kind
                  chirp-compose-target-id id
                  chirp-compose-target-handle (plist-get tweet :author-handle)
                  chirp-compose-target-url (plist-get tweet :url)
                  chirp-compose--source-authors source-authors)
      (rename-buffer (pcase kind
                       ('reply (format "*chirp compose: Reply @%s*" (or chirp-compose-target-handle "?")))
                       ('quote (format "*chirp compose: Quote @%s*" (or chirp-compose-target-handle "?")))
                       (_ "*chirp compose: Post*"))
                     t)
      (chirp-compose--init-display tweet)
      (set-buffer-modified-p nil))
    (setq-local chirp-compose-source-buffer source)
    (chirp-compose--reply-recipients tweet)))

(defun chirp-compose-post ()
  "Open a compose buffer for a new post or thread."
  (interactive)
  (chirp-compose-open 'post))

(defun chirp-reply-at-point ()
  "Open a compose buffer to reply to the tweet at point."
  (interactive)
  (chirp-compose-open 'reply (chirp-actions--tweet-at-point)))

(defun chirp--dispatch-mouse-action (event)
  "Place point at mouse EVENT and activate a clicked control."
  (interactive "e")
  (mouse-set-point event)
  (let ((string (car (posn-string (event-end event)))))
    (unless (and string (or (eq string (get-text-property (point) 'line-prefix))
                            (eq string (get-text-property (point) 'wrap-prefix))))
      (pcase (get-text-property (point) 'chirp-tweet-action)
        ('quote (chirp-quote-at-point))
        ('reply (chirp-reply-at-point))
        ('retweet (chirp-toggle-retweet-at-point))
        ('like (chirp-toggle-like-at-point))
        ('bookmark (chirp-toggle-bookmark-at-point))
        (_ (when (eq (get-text-property (point) 'pointer) 'hand)
             (chirp-open-at-point)))))))

(defun chirp-quote-at-point ()
  "Open a compose buffer to quote the tweet at point."
  (interactive)
  (chirp-compose-open 'quote (chirp-actions--tweet-at-point)))

(defun chirp-copy-url-at-point (&optional link)
  "Copy the current tweet's URL, or the link at point with prefix argument LINK."
  (interactive "P")
  (if-let* ((url (if link
                     (chirp--text-property-at-point 'chirp-link-url)
                   (car (chirp-tweet-candidate-urls (chirp-actions--tweet-at-point))))))
      (progn
        (kill-new url)
        (message "Copied %s" url))
    (user-error (if link "No link at point" "Current tweet has no canonical URL"))))

(defun chirp-actions--list-target-handle ()
  "Return the target handle at point for list membership, or nil."
  (when-let* ((handle (or (chirp--text-property-at-point 'chirp-mention)
                          (chirp-author-handle-at-point)
                          (chirp-actions--handle-at-point t)
                          chirp--profile-handle)))
    (string-remove-prefix "@" handle)))

(defun chirp-actions--list-view-p ()
  "Return non-nil in a list timeline or one of its account lists."
  (memq (car-safe chirp--timeline-kind) '(list members subscribers)))

(defun chirp-actions--owned-members-p ()
  "Return non-nil in a member list owned by the current account."
  (and (eq (car-safe chirp--timeline-kind) 'members)
       (member "owned" (chirp-get (cadr chirp--timeline-kind) "sources"))))

(defun chirp-actions--remove-member ()
  "Remove the member at point from the current owned list."
  (interactive)
  (when-let* (((chirp-actions--owned-members-p))
              (handle (plist-get (chirp-entry-at-point) :handle))
              (item (cadr chirp--timeline-kind))
              (session (chirp-actions--write-session t))
              ((yes-or-no-p (format "Remove @%s from %s? " handle (chirp-get item "name")))))
    (chirp-actions--set-list-member item handle t session)))

(defun chirp-actions--set-list-member (item handle remove session)
  "Add or REMOVE HANDLE in ITEM for SESSION."
  (when (equal session (chirp-actions--write-session t))
    (let ((id (chirp-get item "id")))
      (chirp-actions--perform
       (list (if remove "list-remove-member" "list-add-member") id `(("screen_name" . ,handle)))
       (lambda (data _)
         (chirp-timeline-update-list id data (if remove handle t))
         (message (if remove "Removed @%s from %s." "Added @%s to %s.")
                  handle (chirp-get item "name")))
       nil session))))

;;;###autoload
(defun chirp-add-to-list-at-point (&optional remove)
  "Add the mention or author at point to an owned X list.
With a prefix argument, REMOVE that user from the selected list."
  (interactive "P")
  (let ((handle (or (chirp-actions--list-target-handle)
                    (user-error "No author at point")))
        (session (chirp-actions--write-session t)))
    (chirp-timeline-select-list
     (lambda (item) (chirp-actions--set-list-member item handle remove session))
     t)))

(defun chirp-actions--edit-list-field (key)
  "Edit KEY in the list selected for the current transient."
  (pcase-let* ((`(,session . ,item) (transient-scope))
               (old (chirp-get item key))
               (name (chirp-get item "name"))
               (value (pcase key
                        ("name" (string-trim (read-string "List name: " old)))
                        ("description" (read-string "Description: " old))
                        ("mode" (if (equal old "private") "public" "private")))))
    (when (and (equal key "name") (string-empty-p value)) (user-error "List name must not be empty"))
    (when (and (not (equal old value))
               (or (not (and (equal key "mode") (equal value "public")))
                   (yes-or-no-p (format "Make %s public? " name)))
               (equal session (chirp-actions--write-session t)))
      (let ((id (chirp-get item "id")))
        (chirp-actions--perform
         (list "list-update" id (list (cons key value)))
         (lambda (data _) (chirp-timeline-update-list id data) (message "Updated list %s." (if (equal key "name") value name)))
         nil session)))))

(defun chirp-actions--list-rename ()
  "Edit the selected list's name."
  (interactive)
  (chirp-actions--edit-list-field "name"))

(defun chirp-actions--list-description ()
  "Edit the selected list's description."
  (interactive)
  (chirp-actions--edit-list-field "description"))

(defun chirp-actions--list-visibility ()
  "Edit the selected list's mode."
  (interactive)
  (chirp-actions--edit-list-field "mode"))

(defun chirp-actions--list-members ()
  "Open members for the selected or current list."
  (interactive)
  (chirp-timeline-list-action 'members (and (eq transient-current-command 'chirp-actions--list-menu)
                                           (cdr (transient-scope)))))

(defun chirp-actions--list-followers ()
  "Open followers for the current list."
  (interactive)
  (chirp-timeline-list-action 'subscribers))

(defun chirp-actions--delete-list ()
  "Delete the selected list after confirmation."
  (interactive)
  (pcase-let* ((`(,session . ,item) (transient-scope))
               (id (chirp-get item "id")) (name (chirp-get item "name")))
    (when (and (yes-or-no-p (format "Permanently delete the entire list %s? " name))
               (equal session (chirp-actions--write-session t)))
      (chirp-actions--perform
       (list "list-delete" id)
       (lambda (_ _)
         (chirp-map-session-views
          session (lambda (buffer)
                    (when (and (chirp-actions--list-view-p)
                               (equal (chirp-get (cadr chirp--timeline-kind) "id") id))
                      (kill-buffer buffer))))
         (message "Deleted list %s." name))
       nil session))))

(transient-define-prefix chirp-actions--list-menu ()
  "Manage the settings and members of an X list you own."
  [:description (lambda ()
                  (let ((item (cdr (transient-scope))))
                    (concat (chirp-get item "name")
                            (when-let* ((mode (chirp-first-nonblank (chirp-get item "mode"))))
                              (concat " · " (capitalize mode))))))
   ("n" "Rename" chirp-actions--list-rename)
   ("d" (lambda ()
          (let ((text (chirp-first-nonblank (chirp-get (cdr (transient-scope)) "description"))))
            (concat "Description: " (if text (truncate-string-to-width (string-clean-whitespace text) 40 nil nil "…") "empty"))))
    chirp-actions--list-description)
   ("v" (lambda () (if (equal (chirp-get (cdr (transient-scope)) "mode") "private")
                       "Make public" "Make private"))
    chirp-actions--list-visibility)
   ("m" (lambda () (if-let* ((n (chirp-get (cdr (transient-scope)) "memberCount")))
                       (format "Members (%s)" n) "Members"))
    chirp-actions--list-members)
   ""
   ("D" "Delete list" chirp-actions--delete-list)])

;;;###autoload
(defun chirp-edit-list (&optional id)
  "Choose an owned list to manage, or open its menu directly for ID."
  (interactive)
  (let ((session (chirp-actions--write-session t)))
    (chirp-timeline-select-list
     (lambda (item) (transient-setup 'chirp-actions--list-menu nil nil :scope (cons session item)))
     t id)))

(defvar-local chirp-actions--auto-translation-attempts nil
  "Time of recent pending or failed automatic translations in this view.")
(put 'chirp-actions--auto-translation-attempts 'permanent-local t)

(defun chirp-actions--translate (tweet-id language buffer &optional source-tweet)
  "Translate TWEET-ID into LANGUAGE in BUFFER.
For automatic requests, recheck SOURCE-TWEET against the user's preferences."
  (let ((session (chirp-x-session-key)))
    (chirp-backend-translate
     tweet-id language
     (lambda (data _envelope)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when source-tweet
             (remhash (list session tweet-id language) chirp-actions--auto-translation-attempts))
           (when (and (equal session (chirp-x-session-key))
                      (or (null chirp-view-session) (equal session chirp-view-session))
                      (equal language (string-trim chirp-translation-language))
                      (or (null source-tweet) (chirp-actions--auto-translate-p source-tweet language)))
             (let ((translation (chirp-get data "translation"))
                   (destination (or (chirp-first-nonblank (chirp-get data "destinationLanguage")) language))
                   (source (and source-tweet
                                (chirp-first-nonblank (chirp-get data "sourceLanguage")
                                                      (plist-get source-tweet :language)))))
               (chirp-set-tweet-state-override tweet-id :translation-auto-source source session)
               (chirp-set-tweet-state-override tweet-id :translation translation session)
               (chirp-set-tweet-state-override tweet-id :translation-language destination session)
               (chirp-map-session-views
                session
                (lambda (view)
                  (chirp-update-tweet-by-id
                   view tweet-id
                   (lambda (tweet)
                     (plist-put tweet :translation translation)
                     (plist-put tweet :translation-language destination)
                     (plist-put tweet :translation-auto-source source))
                   t))
                buffer)
               (unless source-tweet (message "Translated to %s." destination)))))))
     (if source-tweet #'ignore #'chirp-actions--show-error))))

(defun chirp-translate-at-point ()
  "Translate the post or profile bio at point and show the result inline."
  (interactive)
  (let ((language (string-trim chirp-translation-language)))
    (when (string-empty-p language)
      (user-error "Translation language must not be empty"))
    (message "Translating to %s..." language)
    (if-let* ((user (chirp-profile-bio-at-point)))
        (chirp-profile-translate-bio user language)
      (chirp-actions--translate (or (plist-get (chirp-actions--tweet-at-point) :id)
                                    (user-error "Current tweet has no id"))
                                language (current-buffer)))))

(defvar-local chirp-actions--translation-timer nil
  "Pending idle scan of this view's visible posts.")
(put 'chirp-actions--translation-timer 'permanent-local t)

(defun chirp-actions--auto-translate-p (tweet target)
  "Return non-nil if TWEET needs automatic translation into TARGET."
  (and (plist-get tweet :id)
       (chirp-first-nonblank (plist-get tweet :text))
       (chirp-auto-translate-language-p (plist-get tweet :language) target)
       (not (and (plist-get tweet :translation)
                 (chirp-language-matches-p (plist-get tweet :translation-language) target)))))

(defun chirp-actions--translate-visible (buffer)
  "Request translations for eligible posts visible in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq chirp-actions--translation-timer nil)
      (when (and chirp-auto-translate-except chirp-view-session
                 (equal chirp-view-session (chirp-x-session-key)))
        (unless chirp-actions--auto-translation-attempts
          (setq chirp-actions--auto-translation-attempts (make-hash-table :test #'equal)))
        (let ((target (string-trim chirp-translation-language))
              (now (float-time)))
          (dolist (window (get-buffer-window-list buffer nil t))
            (let ((pos (window-start window)) (end (window-end window t)))
              (while (and end (< pos end))
                (let* ((tweet (or (get-text-property pos 'chirp-subentry-item)
                                  (get-text-property pos 'chirp-entry-item)))
                       (id (plist-get tweet :id))
                       (key (list chirp-view-session id target)))
                  (when (and (chirp-actions--auto-translate-p tweet target)
                             (> (- now (gethash key chirp-actions--auto-translation-attempts 0)) 60))
                    (chirp-cache-put key now chirp-actions--auto-translation-attempts)
                    (chirp-actions--translate id target buffer tweet)))
                (setq pos (min (next-single-property-change pos 'chirp-entry-item nil end)
                               (next-single-property-change pos 'chirp-subentry-item nil end)))))))))))

(defun chirp-actions--schedule-translation (&rest _)
  "Translate visible posts once scrolling settles."
  (when (and chirp-auto-translate-except (not (timerp chirp-actions--translation-timer)))
    (setq chirp-actions--translation-timer
          (run-with-idle-timer 0.2 nil #'chirp-actions--translate-visible (current-buffer)))))

(defun chirp-actions--watch-translations ()
  "Track the visible posts in this Chirp view."
  (add-hook 'window-scroll-functions #'chirp-actions--schedule-translation nil t)
  (chirp-actions--schedule-translation))

(add-hook 'chirp-view-mode-hook #'chirp-actions--watch-translations)
(add-hook 'chirp--after-render-hook #'chirp-actions--schedule-translation)

(defun chirp-actions--tweet-entry-p (&optional outer)
  "Return non-nil when point is on a tweet entry.
When OUTER is non-nil, check the enclosing entry instead of a quote."
  (let ((entry (if outer (chirp--text-property-at-point 'chirp-entry-item)
                 (chirp-entry-at-point))))
    (eq (plist-get entry :kind) 'tweet)))

(defun chirp-actions--self-author-p (entry)
  "Return non-nil when ENTRY belongs to the signed-in account."
  (or (plist-get entry :self-p)
      (plist-get entry :author-self-p)
      (chirp-same-handle-p (chirp-backend-viewer-handle)
                           (or (plist-get entry :author-handle)
                               (plist-get entry :handle)))))

(transient-define-prefix chirp-dispatch ()
  "Show Chirp views, compose, and entry actions."
  [["Go to" :pad-keys t
    ("h" "Switch timeline" chirp-switch-timeline)
    ("g a" "Pin timeline" chirp-add-timeline)
    ("i" "Notifications" chirp-notifications)
    ("b" "Bookmarks" chirp-bookmarks)
    ("g l" "Likes" chirp-likes)
    ("u" "Me" chirp-me)
    ("@" "Open profile" chirp-profile)
    ("/" "Search" chirp-search)
    ("v" "Last sent post" chirp-open-last-sent
     :inapt-if (lambda () (not (and (cdr chirp-actions--last-sent)
                                    (equal (car chirp-actions--last-sent)
                                           (or chirp-view-session (chirp-x-session-key)))))))
    ("RET" "Open" chirp-open-at-point)
    ("TAB" "Expand / next tab" chirp-toggle-expand-at-point)
    ("<backtab>" chirp-cycle-subview
     :inapt-if (lambda () (not (chirp-subview-tab-p)))
     :description (lambda ()
                    (pcase chirp--timeline-kind
                      (`(search ,_ "Latest") "Top search results")
                      (`(search . ,_) "Latest search results")
                      (`(notifications . ,_) "Next notifications tab")
                      (_ "Next view tab"))))
    ("q" "Close menu" transient-quit-one)]
   ["Post"
    ("c" "New post" chirp-compose-post)
    ("r" "Reply" chirp-reply-at-point
     :inapt-if (lambda () (not (chirp-post-action-available-p (chirp-entry-at-point) 'reply))))
    ("Q" "Quote" chirp-quote-at-point
     :inapt-if (lambda () (not (chirp-post-action-available-p (chirp-entry-at-point) 'quote))))
    ("l" chirp-toggle-like-at-point
     :inapt-if (lambda () (not (chirp-actions--tweet-entry-p t)))
     :description (lambda () (if (or (chirp-actions--listed-state-p :liked-p)
                                     (plist-get (chirp--text-property-at-point 'chirp-entry-item) :liked-p))
                                 "Unlike" "Like")))
    ("R" chirp-toggle-retweet-at-point
     :inapt-if (lambda () (not (chirp-post-action-available-p (chirp-entry-at-point) 'retweet)))
     :description (lambda () (if (plist-get (chirp-entry-at-point) :retweeted-p)
                                 "Undo retweet" "Retweet")))
    ("B" chirp-toggle-bookmark-at-point
     :inapt-if (lambda () (not (chirp-actions--tweet-entry-p (chirp-actions--listed-state-p :bookmarked-p))))
     :description (lambda () (if (or (chirp-actions--listed-state-p :bookmarked-p)
                                     (plist-get (chirp-entry-at-point) :bookmarked-p))
                                 "Remove bookmark" "Bookmark")))
    ("t" "Translate" chirp-translate-at-point
     :inapt-if (lambda () (not (or (chirp-actions--tweet-entry-p) (chirp-profile-bio-at-point)))))
    ("d" "Delete post" chirp-delete-at-point :if-not chirp-actions--owned-members-p
     :inapt-if (lambda () (let ((entry (chirp-entry-at-point)))
                            (or (not (eq (plist-get entry :kind) 'tweet))
                                (eq (chirp-actions--post-owner entry) 'other)))))]
   ["User"
    ("a" "Author profile" chirp-open-author-at-point
     :inapt-if (lambda () (not (chirp-actions--handle-at-point t))))
    ("f" chirp-toggle-follow-user-at-point
     :inapt-if (lambda () (or (not (chirp-actions--handle-at-point t))
                              (chirp-actions--self-author-p (chirp-entry-at-point))))
     :description (lambda ()
                    (pcase (chirp-actions--follow-state (chirp-entry-at-point))
                      ('following "Unfollow") ('requested "Cancel follow request") (_ "Follow"))))
    ("k" chirp-toggle-block-at-point
     :inapt-if (lambda () (or (not (chirp-actions--relationship-key))
                              (chirp-actions--self-author-p (chirp-entry-at-point))))
     :description (lambda ()
                    (pcase (chirp-actions--relationship-state (chirp-actions--relationship-key))
                      ('blocked "Unblock on X") ('unblocked "Block on X")
                      ('pending "Updating block…") (_ "Block / Unblock on X"))))
    ("z" chirp-toggle-mute-at-point
     :inapt-if (lambda () (or (not (chirp-actions--relationship-key))
                              (chirp-actions--self-author-p (chirp-entry-at-point))))
     :description (lambda ()
                    (pcase (chirp-actions--relationship-state (chirp-actions--relationship-key t))
                      ('muted "Unmute on X") ('unmuted "Mute on X")
                      ('pending "Updating mute…") (_ "Mute / Unmute on X"))))
    ("+" "Add to list (C-u removes)" chirp-add-to-list-at-point
     :inapt-if (lambda () (not (chirp-actions--list-target-handle))))
    ("d" chirp-actions--remove-member :if chirp-actions--owned-members-p
     :inapt-if (lambda () (not (plist-get (chirp-entry-at-point) :handle)))
     :description (lambda () (format "Remove from %s" (chirp-get (cadr chirp--timeline-kind) "name"))))]]
  [["Thread" :pad-keys t
    :if (lambda () (eq (car-safe chirp--timeline-kind) 'thread))
    ("g r" "Replies" chirp-view-replies
     :inapt-if (lambda () (eq chirp-thread--tab 'replies)))
    ("g q" "Quote Tweets" chirp-view-quotes
     :inapt-if (lambda () (eq chirp-thread--tab 'quotes)))
    ("g t" "Retweets" chirp-view-reposts
     :inapt-if (lambda () (eq chirp-thread--tab 'reposts)))]
   ["Media & Links"
    ("m" "Open media" chirp-open-primary-media
     :inapt-if (lambda () (not (chirp-media-target-at-point))))
    ("D" "Download media" chirp-media-download-at-point
     :inapt-if (lambda () (not (chirp-media-target-at-point))))
    ("y" "Copy post URL (C-u: link)" chirp-copy-url-at-point
     :inapt-if (lambda () (let ((entry (chirp-entry-at-point)))
                            (not (and (eq (plist-get entry :kind) 'tweet)
                                      (car (chirp-tweet-candidate-urls entry)))))))
    ("o" "Open in browser" chirp-browse-at-point
     :inapt-if (lambda () (not (chirp-browse-url-at-point))))]
   ["Lists" :pad-keys t
    ("g m" "My lists" chirp-list)
    ("g e" "Edit list" chirp-edit-list)
    ("g u" "Members" chirp-actions--list-members
     :if chirp-actions--list-view-p :inapt-if (lambda () (eq (car chirp--timeline-kind) 'members)))
    ("g f" "Followers" chirp-actions--list-followers
     :if chirp-actions--list-view-p :inapt-if (lambda () (eq (car chirp--timeline-kind) 'subscribers)))]
   ["Settings" :pad-keys t
    ("s m" "Add mute rule" chirp-thread-add-spam-rule)
    ("s f" "Edit rules" chirp-thread-edit-spam-rules)
    ("s i" "Sign in" chirp-login)
    ("s o" "Sign out" chirp-logout)]])

(provide 'chirp-actions)

;;; chirp-actions.el ends here
