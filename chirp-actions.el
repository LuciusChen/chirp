;;; chirp-actions.el --- Compose and interactive actions for chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Provide Chirp's compose buffer and interactive read/write actions.

;;; Code:

(require 'cl-lib)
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
(declare-function vertico--candidate "ext:vertico" (&optional hl))

(declare-function chirp-me "chirp" ())
(declare-function chirp-profile "chirp" (handle))
(declare-function chirp-logout "chirp" ())

(defvar chirp-compose-temporary-directory
  (expand-file-name "compose/" (locate-user-emacs-file "chirp/"))
  "Directory used for temporary clipboard image attachments.")

(defvar-local chirp-compose-kind nil
  "Compose action kind for the current Chirp compose buffer.")

(defvar-local chirp-compose-target-id nil
  "Reply or quote target id for the current Chirp compose buffer.")

(defvar-local chirp-compose-target-handle nil
  "Target handle shown in the current Chirp compose buffer.")

(defvar-local chirp-compose--parent-mention nil
  "Styled @handle of the account the target post replied to.")

(defvar-local chirp-compose-target-url nil
  "Target URL shown in the current Chirp compose buffer.")

(defvar-local chirp-compose--target-author-label nil
  "Formatted author name of the reply or quote target.")

(defvar-local chirp-compose--target-preview nil
  "Short excerpt of the reply or quote target.")

(defvar-local chirp-compose--target-media-summary nil
  "Short summary of media attached to the reply or quote target.")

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
  "Modification tick and formatted character count of the current draft.")

(defvar-local chirp-compose--mention nil
  "Current completion (QUERY ROWS PENDING).
PENDING is t during lookup, or the completion callback waiting for its result.")

(defvar-local chirp-compose--source-authors nil
  "Completion rows for authors in the view the draft was opened from.")

(defvar-local chirp-compose--header-shortcuts nil
  "Shortcut hints for this draft.")

(defvar chirp-compose-thread-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-n") #'chirp-compose-add-post)
    (define-key map (kbd "C-c /") #'chirp-compose-split-post)
    map)
  "Additional editing keys in a thread draft.")

(defvar chirp-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map text-mode-map)
    (define-key map (kbd "C-c C-c") #'chirp-compose-send)
    (define-key map (kbd "C-c C-o") #'chirp-me)
    (define-key map (kbd "C-c C-k") #'chirp-compose-cancel)
    (define-key map (kbd "C-c C-a") #'chirp-compose-attach-image)
    (define-key map (kbd "C-c C-v") #'chirp-compose-paste-image)
    (define-key map (kbd "C-c C-l") #'chirp-compose-insert-post-link)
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
  "Major mode for composing Chirp posts."
  (setq-local chirp-compose--header-shortcuts (chirp-compose--format-shortcuts)
              header-line-format '(:eval (chirp-compose--header-line)))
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

(defvar-local chirp-compose--thread-tick nil
  "Modification tick when the active post was last selected.")

(define-derived-mode chirp-compose-thread-mode chirp-compose-mode "Chirp-Thread"
  "Edit the posts of a thread together."
  (setq-local chirp-compose--header-shortcuts (chirp-compose--format-shortcuts t))
  (add-hook 'post-command-hook #'chirp-compose--select-thread-post nil t))

(defconst chirp-compose--divider (propertize "\n────────\n" 'face 'chirp-reply-rail)
  "Separator inserted between posts in a thread draft.")

(defun chirp-compose--thread-sections ()
  "Return (START END) for each post in this draft."
  (save-restriction
    (widen)
    (cl-loop for start = (point-min) then (+ divider (length chirp-compose--divider))
             for divider = (text-property-any start (point-max) 'chirp-thread-divider t)
             collect (list start (or divider (point-max)))
             while divider)))

(defun chirp-compose--select-thread-post ()
  "Point the ordinary compose commands at the active post."
  (unless (eq chirp-compose-kind 'thread) (user-error "Open a thread draft with x n"))
  (unless (and (eq chirp-compose--thread-tick (buffer-chars-modified-tick))
               (<= chirp-compose-body-start-marker (point) chirp-compose-body-end-marker))
    (let* ((sections (chirp-compose--thread-sections))
           (index (cl-position-if (lambda (part) (<= (car part) (point)))
                                  sections :from-end t))
           (active (nth index sections)))
      (setq chirp-compose--thread-tick (buffer-chars-modified-tick)
            chirp-compose--count-cache nil
            mode-line-process
            (list (if (cdr sections) (format " %d/%d ·" (1+ index) (length sections)) "")
                  '(:eval (chirp-compose--count-label))))
      (set-marker chirp-compose-body-start-marker (car active))
      (set-marker chirp-compose-body-end-marker (cadr active))
      (force-mode-line-update))))

(defun chirp-compose--insert-divider ()
  "Insert the visual break between two editable posts."
  (barf-if-buffer-read-only)
  (let ((inhibit-read-only t)
        (text (chirp-compose--locked-string chirp-compose--divider)))
    (put-text-property 0 1 'chirp-thread-divider t text)
    (insert text)))

;;;###autoload
(defun chirp-compose-add-post ()
  "Add an empty post below the current one."
  (interactive)
  (chirp-compose--select-thread-post)
  (save-restriction
    (widen)
    (goto-char chirp-compose-body-end-marker)
    (chirp-compose--insert-divider))
  (chirp-compose--select-thread-post))

;;;###autoload
(defun chirp-compose-split-post ()
  "Split the current post at natural breaks within the standard length limit."
  (interactive)
  (chirp-compose--select-thread-post)
  (let* ((content (chirp-compose--content))
         (parts (chirp-backend-split-post (string-trim (car content)))))
    (unless (cdr parts) (user-error "This post already fits"))
    (save-restriction
      (widen)
      (atomic-change-group
        (delete-region chirp-compose-body-start-marker chirp-compose-body-end-marker)
        (goto-char chirp-compose-body-start-marker)
        (insert (pop parts))
        (seq-do #'chirp-compose--insert-image (cdr content))
        (dolist (text parts)
          (chirp-compose--insert-divider)
          (insert text)))))
  (chirp-compose--select-thread-post))

(defun chirp-compose--count-label ()
  "Return the weighted character count for the mode line."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eq tick (car chirp-compose--count-cache))
      (let* ((n (chirp-backend-tweet-weighted-length (string-trim (chirp-compose--current-body))))
             (label (format " %d/%d%s" n chirp-backend-standard-post-limit
                            (cond ((<= n chirp-backend-standard-post-limit) "")
                                  ((eq chirp-compose-kind 'thread) " · Split")
                                  (t " · Note")))))
        (setq chirp-compose--count-cache
              (cons tick (cond ((> n chirp-backend-long-post-limit) (propertize label 'face 'error))
                               ((> n 280) (propertize label 'face 'mode-line-emphasis))
                               ((> n 260) (propertize label 'face 'warning))
                               (t label))))))
    (cdr chirp-compose--count-cache)))

(defun chirp-compose--mention-bounds ()
  "Return the bounds of the draft's @mention at or just before point."
  (when (and chirp-compose-body-start-marker
             (<= chirp-compose-body-start-marker (point) chirp-compose-body-end-marker))
    (save-excursion
      (save-restriction
        (narrow-to-region chirp-compose-body-start-marker chirp-compose-body-end-marker)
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
                  (push (list handle (or (plist-get post :author-name) handle)) rows))))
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
                                                  collect (list h (or (plist-get user :name) h))))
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

(defun chirp-compose--mention-table (entry)
  "Complete to a handle in ENTRY by account name or handle."
  (lambda (input pred action)
    (pcase action
      ('metadata `(metadata (category . chirp-mention) (display-sort-function . identity)
                            (affixation-function
                             . ,(lambda (cands)
                                  (cl-loop for handle in cands for row = (assoc-string handle (cadr entry) t)
                                           collect (list handle "@"
                                                         (when row (concat "  " (propertize (cadr row) 'face 'chirp-author-face)))))))))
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
    (list (- (point) (length query)) (point) (chirp-compose--mention-table entry)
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

(defun chirp-actions--tweet-at-point (&optional listed)
  "Return the tweet at point, using the enclosing entry when LISTED is non-nil."
  (let ((entry (if listed (chirp--text-property-at-point 'chirp-entry-item)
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
         (tweet (chirp-actions--tweet-at-point listed))
         (id (or (plist-get tweet :id) (user-error "Current tweet has no id")))
         (next-state (not (or listed (chirp-boolean-value (plist-get tweet state-key)))))
         (command (if next-state command-on command-off))
         (success-message (if next-state success-on success-off)))
    (chirp-actions--set-state id state-key command count-key next-state success-message)))

(defun chirp-toggle-like-at-point ()
  "Toggle like state for the tweet at point."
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
       ;; Only profile / user-list buffers render follow buttons visually.
       (when (or visible-change
                 (and chirp--profile-handle
                      (string-equal-ignore-case handle chirp--profile-handle)))
         (chirp-request-rerender buffer))))))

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
         (buffer (current-buffer))
         (window (selected-window)))
    (cl-labels ((confirm ()
                  (when (and (y-or-n-p (format "Delete post %s? " id))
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
                     (message "Confirm deleting post %s from the Chirp view." id)))))))
            #'chirp-actions--show-error))))))

(defun chirp-compose-open-target ()
  "Open the reply or quote target URL in a browser."
  (interactive)
  (if chirp-compose-target-url
      (chirp-browse-externally chirp-compose-target-url)
    (user-error "No target URL for this draft")))

(defun chirp-compose--format-shortcuts (&optional thread)
  "Return compose shortcut hints, using thread actions when THREAD is non-nil."
  (concat
   " "
   (mapconcat
    (lambda (pair)
      (concat (propertize (car pair) 'face 'help-key-binding)
              " "
              (propertize (cdr pair) 'face 'shadow)))
    (if thread
        '(("C-c C-n" . "add post") ("C-c /" . "split post") ("C-c C-a" . "attach image")
          ("C-c C-c" . "send thread"))
      '(("C-c C-c" . "send") ("C-c C-k" . "cancel") ("C-c C-a" . "attach image")
      ("C-c C-v" . "paste image")
      ("C-c C-l" . "link to @handle's post")))
    "  ")))

(defun chirp-compose--header-line ()
  "Return the header-line string for the current compose buffer."
  (cond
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

(defun chirp-compose--target-card-string ()
  "Return a styled read-only card for the reply or quote target, or nil."
  (when (memq chirp-compose-kind '(reply quote))
    (let* ((bar (chirp-render-card-rail 'chirp-quote-border
                                        'chirp-quoted-tweet-block-face))
           (name chirp-compose--target-author-label)
           (handle (chirp-first-nonblank chirp-compose-target-handle))
           (heading
            (concat
             (when name (propertize name 'face 'chirp-quoted-tweet-face))
             (when (and name handle) " ")
             (if handle
                 (propertize (concat "@" handle) 'face 'chirp-handle-face)
               (unless name
                 (propertize (or chirp-compose-target-id "post") 'face 'chirp-handle-face)))
             (when chirp-compose--target-media-summary
               (propertize (format " · %s" chirp-compose--target-media-summary)
                           'face 'chirp-meta-face))))
           (header-line
            (if chirp-compose-target-url
                (propertize heading 'pointer 'hand
                            'keymap chirp-compose--target-link-map
                            'help-echo (format "Click to open %s" chirp-compose-target-url))
              heading))
           (inner-nl (propertize "\n" 'line-height t))
           (context (when (and (eq chirp-compose-kind 'quote) chirp-compose--parent-mention)
                      (concat (propertize "Replying to " 'face 'chirp-meta-face)
                              chirp-compose--parent-mention)))
           (lines (append (delq nil (list header-line context))
                          (and chirp-compose--target-preview (split-string chirp-compose--target-preview "\n"))))
           (card (concat (mapconcat (lambda (line) (propertize (concat bar line) 'wrap-prefix bar))
                                    lines inner-nl)
                         "\n")))
      (add-face-text-property 0 (length card) 'chirp-quoted-tweet-block-face 'append card)
      card)))

(defun chirp-compose--section-label (prefix)
  "Return a divider line with PREFIX and the draft's target handle or ID."
  (let ((rule (propertize "──" 'face 'chirp-reply-rail))
        (target (if chirp-compose-target-handle
                    (propertize (concat "@" chirp-compose-target-handle) 'face 'chirp-handle-face)
                  (propertize (or chirp-compose-target-id "post") 'face 'chirp-meta-face))))
    (concat rule " " (propertize prefix 'face 'chirp-thread-reply-context-face) target
            (when (and (eq chirp-compose-kind 'reply) chirp-compose--parent-mention)
              (concat " and " chirp-compose--parent-mention))
            " " rule)))

(defun chirp-compose--locked-string (text)
  "Return a copy of TEXT marked as read-only compose chrome."
  (let ((locked (copy-sequence text)))
    (add-text-properties 0 (length locked)
                         '(read-only t rear-nonsticky t field chirp-compose-info)
                         locked)
    locked))

(defun chirp-compose--content (&optional start end)
  "Return (TEXT . FILES) between START and END, defaulting to the active post."
  (save-restriction
    (widen)
    (let ((pos (or start chirp-compose-body-start-marker))
          (limit (or end chirp-compose-body-end-marker))
          text files)
      (while (< pos limit)
        (if-let* ((file (get-text-property pos 'chirp-image-file)))
            (progn (push file files) (setq pos (1+ pos)))
          (let ((next (next-single-property-change pos 'chirp-image-file nil limit)))
            (push (buffer-substring-no-properties pos next) text)
            (setq pos next))))
      (cons (apply #'concat (nreverse text)) (nreverse files)))))

(defun chirp-compose--current-body ()
  "Return the editable text of the active post."
  (car (chirp-compose--content)))

(defun chirp-compose--init-display ()
  "Insert compose context around the editable draft body."
  (when (eq chirp-compose-kind 'reply)
    (insert (chirp-compose--locked-string
             (concat (chirp-compose--target-card-string) "\n"
                     (chirp-compose--section-label "↳ Replying to ") "\n\n"))))
  (setq-local chirp-compose-body-start-marker (copy-marker (point)))
  (when (eq chirp-compose-kind 'quote) (insert "\n"))
  (let ((end (point)))
    (when (eq chirp-compose-kind 'quote)
      (insert (chirp-compose--locked-string
               (concat "\n" (chirp-compose--section-label "Quoting ") "\n"
                       (chirp-compose--target-card-string)))))
    (setq-local chirp-compose-body-end-marker (copy-marker end t))))

(defun chirp-compose--check-attachment (&optional file)
  "Check that the current post has room for an image and does not contain FILE."
  (barf-if-buffer-read-only)
  (let ((files (cdr (chirp-compose--content))))
    (when (>= (length files) 4)
      (user-error "Up to 4 attached images are supported"))
    (when (member file files)
      (user-error "Image already attached"))))

(defun chirp-compose--mime-extension (mime-type)
  "Return a file extension for MIME-TYPE."
  (let ((ext (chirp-mime-extension mime-type)))
    (unless (equal ext ".svg") ext)))

(defun chirp-compose--process-lines (program &rest args)
  "Return PROGRAM output lines for ARGS, or nil on failure."
  (with-temp-buffer
    (let ((status (apply #'process-file program nil (current-buffer) nil args)))
      (when (and (numberp status)
                 (zerop status))
        (split-string (buffer-string) "\n" t "[ \t\r]+")))))

(defun chirp-compose--first-image-type (types)
  "Return the first image MIME type in TYPES."
  (cl-find-if #'chirp-compose--mime-extension
              types))

(defconst chirp-compose--macos-paste-image-script
  "ObjC.import('AppKit');
function run(argv) {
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
  if (!png || png.isNil() || !png.writeToFileAtomically(argv[0], true)) {
    throw new Error('Could not write image');
  }
}"
  "JXA script used on macOS to save a clipboard image as PNG.")

(defun chirp-compose--clipboard-image-backend ()
  "Return a plist describing how to paste an image from the clipboard."
  (let (program)
    (cond
     ((eq system-type 'darwin)
      (list :kind 'filearg :program "/usr/bin/osascript" :extension ".png"
            :args (list "-l" "JavaScript" "-e" chirp-compose--macos-paste-image-script "--")))
     ((eq system-type 'windows-nt)
      (when (setq program (executable-find "powershell.exe"))
        (list :kind 'stdout :program program :extension ".png"
              :args '("-NoProfile" "-NonInteractive" "-STA" "-Command"
                      "$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.Windows.Forms
$image = [System.Windows.Forms.Clipboard]::GetImage()
if ($null -eq $image) { exit 1 }
$png = New-Object System.IO.MemoryStream
$image.Save($png, [System.Drawing.Imaging.ImageFormat]::Png)
$png.WriteTo([Console]::OpenStandardOutput())"))))
     ((setq program (and (getenv "WAYLAND_DISPLAY")
                         (executable-find "wl-paste")))
      (when-let* ((mime-type (chirp-compose--first-image-type
                              (chirp-compose--process-lines program "--list-types"))))
        (list :kind 'stdout
              :program program
              :args (list "--no-newline" "--type" mime-type)
              :extension (chirp-compose--mime-extension mime-type))))
     ((setq program (and (getenv "DISPLAY")
                         (executable-find "xclip")))
      (when-let* ((mime-type (chirp-compose--first-image-type
                              (chirp-compose--process-lines
                               program "-selection" "clipboard" "-t" "TARGETS" "-o"))))
        (list :kind 'stdout
              :program program
              :args (list "-selection" "clipboard" "-t" mime-type "-o")
              :extension (chirp-compose--mime-extension mime-type)))))))

(defun chirp-compose--paste-image-to-file (backend file)
  "Paste clipboard image using BACKEND into FILE."
  (pcase (plist-get backend :kind)
    ('stdout
     (let ((coding-system-for-read 'binary)
           (coding-system-for-write 'binary))
       (with-temp-buffer
         (set-buffer-multibyte nil)
         (let ((status (apply #'process-file (plist-get backend :program) nil
                              (list (current-buffer) nil) nil (plist-get backend :args))))
           (when (and (numberp status) (zerop status) (> (buffer-size) 0))
             (write-region nil nil file nil 'silent)
             t)))))
    ('filearg
     (let ((status (apply #'process-file (plist-get backend :program) nil nil nil
                          (append (plist-get backend :args) (list file)))))
       (and (numberp status) (zerop status) (file-exists-p file)
            (> (file-attribute-size (file-attributes file)) 0))))
    (_ nil)))

(defun chirp-compose--cleanup-temp-attachments ()
  "Delete all temporary attachments owned by the current compose buffer."
  (dolist (file chirp-compose-temp-attachments)
    (ignore-error file-error (delete-file file)))
  (setq chirp-compose-temp-attachments nil))

(defun chirp-compose--insert-image (file)
  "Insert an editable thumbnail of FILE at point."
  (insert (propertize "￼" 'chirp-image-file file 'rear-nonsticky t
                      'display (or (and (display-images-p)
                                        (create-image file nil nil :max-width 280 :max-height 144))
                                   (format "[%s]" (file-name-nondirectory file))))))

(defun chirp-compose--attach-file (file)
  "Validate FILE and insert it in the editable body."
  (chirp-x-image-type file)
  (goto-char (max chirp-compose-body-start-marker (min (point) chirp-compose-body-end-marker)))
  (chirp-compose--insert-image file))

(defun chirp-compose-attach-image (path)
  "Attach image PATH to the current draft."
  (interactive (list (read-file-name "Attach image: " nil nil t)))
  (let ((file (expand-file-name path)))
    (chirp-compose--check-attachment file)
    (chirp-compose--attach-file file)
    (message "Attached %s" (file-name-nondirectory file))))

(defun chirp-compose-paste-image ()
  "Paste one image from the clipboard into the current draft."
  (interactive)
  (chirp-compose--check-attachment)
  (let ((backend (or (chirp-compose--clipboard-image-backend)
                     (user-error "No clipboard image available or no supported paste backend")))
        (dir (file-name-as-directory (expand-file-name chirp-compose-temporary-directory)))
        file)
    (make-directory dir t)
    (setq file (make-temp-file (expand-file-name "chirp-compose-" dir)
                               nil (plist-get backend :extension)))
    (unwind-protect
        (progn
          (unless (chirp-compose--paste-image-to-file backend file)
            (user-error "Clipboard does not currently contain an image"))
          (chirp-compose--attach-file file)
          (push file chirp-compose-temp-attachments)
          (message "Pasted %s" (file-name-nondirectory file)))
      (unless (memq file chirp-compose-temp-attachments)
        (ignore-error file-error (delete-file file))))))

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

(defun chirp-compose--draft-posts ()
  "Return nonempty posts as (TEXT FILES START), in sending order."
  (cl-loop for (start end) in
           (if (eq chirp-compose-kind 'thread)
               (chirp-compose--thread-sections)
             (list (list chirp-compose-body-start-marker
                         chirp-compose-body-end-marker)))
           for (body . files) = (chirp-compose--content start end)
           for text = (string-trim body)
           when (or files (not (string-empty-p text)))
           collect (list text files (copy-marker start))))

(defun chirp-compose-send ()
  "Send this draft and release its attachments after confirmed success."
  (interactive)
  (when chirp-compose-sending (user-error "Draft is already sending"))
  (when (and chirp-compose--session
             (not (equal chirp-compose--session (chirp-x-session-key))))
    (user-error "X session changed.  Open a new draft or restore the original session"))
  (let ((draft (current-buffer))
        (source chirp-compose-source-buffer)
        (frame (selected-frame))
        (session (chirp-x-session-key))
        (posts (chirp-compose--draft-posts)))
    (unless posts (user-error "Add text or attach an image"))
    (when (eq chirp-compose-kind 'thread)
      (cl-loop for (text) in posts
               when (> (chirp-backend-tweet-weighted-length text)
                       chirp-backend-standard-post-limit)
               do (user-error "Use C-c / to split the long post: %s"
                              (truncate-string-to-width text 40 nil nil "…"))))
    (setq chirp-compose-sending t
          chirp-compose--notice nil
          buffer-read-only t)
    (message "Sending draft...")
    (cl-labels ((restore (reason)
                  (when (buffer-live-p draft)
                    (with-current-buffer draft
                      (setq chirp-compose-sending nil
                            buffer-read-only nil
                            chirp-compose--notice
                            (if (string-match-p "outcome is unknown" reason)
                                "Check your posts with C-c C-o before retrying"
                              "Draft retained · C-c C-c retry · C-c C-k cancel")))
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
                    (condition-case err
                        (chirp-backend-compose
                         :kind (if (eq chirp-compose-kind 'thread)
                                   (if chirp-compose-target-id 'reply 'post)
                                 chirp-compose-kind)
                         :text (caar posts) :attachments (cadar posts)
                         :target-id chirp-compose-target-id :target-handle chirp-compose-target-handle
                         :callback #'sent :errback #'restore)
                      (error (restore (error-message-string err))))))
                (sent (data _envelope)
                  (chirp-backend-clear-cache)
                  (let ((id (plist-get data :id))
                        (same-session (equal session (chirp-x-session-key))))
                    (when (and same-session id)
                      (setq chirp-actions--last-sent (cons session id)))
                    (pop posts)
                    (cond
                     ((null posts)
                      (when (buffer-live-p draft) (chirp-compose--discard draft))
                      (message (if (and same-session id) "Sent.  x v to view" "Sent.")))
                     ((buffer-live-p draft)
                      (with-current-buffer draft
                        (save-restriction
                          (widen)
                          (let ((inhibit-read-only t))
                            (delete-region (point-min) (nth 2 (car posts)))
                            (goto-char (point-min))
                            (setq chirp-compose-target-id id chirp-compose--session session)
                            (chirp-compose--select-thread-post)
                            (setq buffer-undo-list nil)))
                        (if same-session (send-next) (restore "X session changed"))))))))
      (send-next)
      (when (and (buffer-live-p draft) (buffer-local-value 'chirp-compose-sending draft))
        (quit-windows-on draft)))))

(defun chirp-compose-cancel ()
  "Cancel the current draft."
  (interactive)
  (when chirp-compose-sending (user-error "Draft is still sending"))
  (when (or (null (chirp-compose--draft-posts))
            (yes-or-no-p "Discard this draft? "))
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
                                   (or (memq kind '(post thread))
                                       (equal chirp-compose-target-id id)))))
                          (buffer-list)))
         (source-authors (unless draft (chirp-compose--collect-authors source tweet))))
    (pop-to-buffer (or draft (generate-new-buffer "*chirp compose*"))
                   chirp-compose--display-action)
    (unless draft
      (if (eq kind 'thread) (chirp-compose-thread-mode) (chirp-compose-mode))
      (setq-local chirp-compose--session session
                  chirp-compose-kind kind
                  chirp-compose-target-id id
                  chirp-compose-target-handle (plist-get tweet :author-handle)
                  chirp-compose--parent-mention
                  (when-let* ((parent (plist-get tweet :reply-to-handle)))
                    (unless (and (eq kind 'reply)
                                 (or (chirp-same-handle-p parent chirp-compose-target-handle)
                                     (chirp-same-handle-p parent (chirp-backend-viewer-handle))))
                      (propertize (concat "@" parent) 'face 'chirp-handle-face)))
                  chirp-compose-target-url (plist-get tweet :url)
                  chirp-compose--target-author-label
                  (when-let* ((name (chirp-first-nonblank (plist-get tweet :author-name))))
                    (chirp-render-account-label name 'chirp-author-face
                                                (plist-get tweet :author-blue-verified-p)))
                  chirp-compose--target-preview
                  (when-let* ((body (plist-get tweet :text)))
                    (let* ((lines (cl-loop for line in (split-string (string-trim body) "\n")
                                           for cleaned = (string-trim line)
                                           unless (string-empty-p cleaned) collect cleaned))
                           (clipped (truncate-string-to-width (string-join (seq-take lines 4) "\n")
                                                              260 nil nil "…")))
                      (if (and (> (length lines) 4) (not (string-suffix-p "…" clipped)))
                          (concat clipped "…")
                        clipped)))
                  chirp-compose--target-media-summary (chirp-compose--target-media-summary tweet)
                  chirp-compose--source-authors source-authors)
      (rename-buffer (pcase kind
                       ('reply (format "*chirp compose: Reply @%s*" (or chirp-compose-target-handle "?")))
                       ('quote (format "*chirp compose: Quote @%s*" (or chirp-compose-target-handle "?")))
                       ('thread "*chirp compose: Thread*")
                       (_ "*chirp compose: Post*"))
                     t)
      (chirp-compose--init-display)
      (set-buffer-modified-p nil)
      (goto-char chirp-compose-body-start-marker))
    (setq-local chirp-compose-source-buffer source)))

;;;###autoload
(defun chirp-compose-thread ()
  "Open a draft for a new thread."
  (interactive)
  (chirp-compose-open 'thread))

(defun chirp-compose-post ()
  "Open a compose buffer for a new post."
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

;;;###autoload
(defun chirp-add-to-list-at-point (&optional remove)
  "Add the mention or author at point to an owned X list.
With a prefix argument, REMOVE that user from the selected list."
  (interactive "P")
  (let ((handle (or (chirp-actions--list-target-handle)
                    (user-error "No author at point")))
        (session (chirp-actions--write-session t)))
    (chirp-timeline-select-list
     (lambda (item)
       (when (equal session (chirp-x-session-key))
         (chirp-actions--perform
          (list (if remove "list-remove-member" "list-add-member")
                (chirp-get item "id") `(("screen_name" . ,handle)))
          (lambda (_data _envelope)
            (message (if remove "Removed @%s from %s." "Added @%s to %s.")
                     handle (chirp-get item "name")))
          nil session)))
     t)))

;;;###autoload
(defun chirp-edit-list ()
  "Edit the name, description and visibility of an X list you own.
Edit the current list directly when called from its timeline."
  (interactive)
  (let ((session (chirp-actions--write-session t)))
    (chirp-timeline-select-list
     (lambda (item)
       (let* ((id (chirp-get item "id"))
              (name (string-trim (read-string "List name: " (chirp-get item "name"))))
              (description (read-string "Description: " (chirp-get item "description")))
              (mode (completing-read "Visibility: " '("public" "private") nil t
                                     nil nil (chirp-get item "mode")))
              (changes (cl-remove-if
                        (lambda (field) (equal (cdr field) (chirp-get item (car field))))
                        `(("name" . ,name) ("description" . ,description) ("mode" . ,mode)))))
         (when (string-empty-p name) (user-error "List name must not be empty"))
         (when (and changes (equal session (chirp-x-session-key)))
           (chirp-actions--perform
            (list "list-update" id changes)
            (lambda (_data _envelope)
              (chirp-timeline-update-list-name id name)
              (message "Updated list %s." name))
            nil session))))
     t (and (eq (car-safe chirp--timeline-kind) 'list)
            (chirp-backend-list-id (cadr chirp--timeline-kind))))))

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
             (if-let* ((translation (chirp-first-nonblank (chirp-get data "translation"))))
                 (let ((destination (or (chirp-first-nonblank (chirp-get data "destinationLanguage"))
                                        language))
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
                   (unless source-tweet (message "Translated to %s." destination)))
               (unless source-tweet (chirp-actions--show-error "No translated text returned by X")))))))
     (if source-tweet #'ignore #'chirp-actions--show-error))))

(defun chirp-translate-at-point ()
  "Translate the tweet at point and show the result below its text."
  (interactive)
  (let ((tweet-id (or (plist-get (chirp-actions--tweet-at-point) :id)
                     (user-error "Current tweet has no id")))
        (language (string-trim chirp-translation-language)))
    (when (string-empty-p language)
      (user-error "Translation language must not be empty"))
    (message "Translating to %s..." language)
    (chirp-actions--translate tweet-id language (current-buffer))))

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

(defun chirp-actions--tweet-entry-p (&optional listed)
  "Return non-nil when point is on a tweet entry.
When LISTED is non-nil, check the enclosing entry instead of a quote."
  (let ((entry (if listed (chirp--text-property-at-point 'chirp-entry-item)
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
    ("n" "New thread" chirp-compose-thread)
    ("r" "Reply" chirp-reply-at-point
     :inapt-if (lambda () (not (chirp-post-action-available-p (chirp-entry-at-point) 'reply))))
    ("Q" "Quote" chirp-quote-at-point
     :inapt-if (lambda () (not (chirp-post-action-available-p (chirp-entry-at-point) 'quote))))
    ("l" chirp-toggle-like-at-point
     :inapt-if (lambda () (not (chirp-actions--tweet-entry-p (chirp-actions--listed-state-p :liked-p))))
     :description (lambda () (if (or (chirp-actions--listed-state-p :liked-p)
                                     (plist-get (chirp-entry-at-point) :liked-p))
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
     :inapt-if (lambda () (not (chirp-actions--tweet-entry-p))))
    ("d" "Delete post" chirp-delete-at-point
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
     :inapt-if (lambda () (not (chirp-actions--list-target-handle))))]]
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
    ("g e" "Edit list" chirp-edit-list)]
   ["Settings" :pad-keys t
    ("s m" "Add mute rule" chirp-thread-add-spam-rule)
    ("s f" "Edit rules" chirp-thread-edit-spam-rules)
    ("s i" "Sign in" chirp-login)
    ("s o" "Sign out" chirp-logout)]])

(provide 'chirp-actions)

;;; chirp-actions.el ends here
