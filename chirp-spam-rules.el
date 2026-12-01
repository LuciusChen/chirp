;;; chirp-spam-rules.el --- Content filters for Chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Edit local content filters and match them against normalized posts.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'format)
(require 'button)
(require 'browse-url)
(require 'url-parse)
(require 'chirp-core)

(defconst chirp-spam-rules-default
  '("三网优化专线"
    "刚放个人主页上了"
    "dd看主页"
    "比她好看的没她骚"
    "比我好看的没我骚"
    "我福不黑不信你看"
    "应该没人比我玩的开"
    "應該沒人比我玩得開"
    "应该没人比她玩的更开"
    "线下sao货"
    "有人想锐评一下我的福嘛"
    "返佣"
    ("体制内幼师" "sao的很")
    ("FoxLink" "银狐")
    ("找炮友" "点主页")
    ("同城上门" "线下选妃")
    ("Gate" "Visa卡")
    ("催情" "听话")
    ("只入身体" "不入生活")
    "check my bio asappp"
    "be brave and check my bio"
    "talk to me pleaseee check my bio"
    "dm me or follow back"
    "I offer FREE help, just DM me"
    "no upfront payment is required until after a successful recovery"
    "we don't collect upfront payment until after a successful recovery")
  "Built-in literal rules for filtering likely spam replies.

Each string is matched case-insensitively, and a nested list matches only when
all of its strings occur.")

(defcustom chirp-thread-spam-keywords
  (copy-tree chirp-spam-rules-default)
  "Keywords used to hide replies in thread views.

Each nonempty string is matched case-insensitively against reply text, expanded
URLs, quoted tweet text, author bio, display name, and handle.  Strings also
support `host:example.com' link domain filters, `A && B' combined literal
rules, `/regexp/' patterns, and legacy `@handle' author mutes (for blocking on
X, use `chirp-toggle-block-at-point' instead).  A nested list matches only when
all of its strings are nonempty and occur.  The thread focus tweet, the focus
author's own replies, your own posts, and accounts you follow are exempt from
built-in spam rules.  Set this option to nil to disable both thread reply
filters and timeline mutes."
  :type '(repeat (choice string (repeat string)))
  :group 'chirp)

(defcustom chirp-thread-spam-rules-file
  (locate-user-emacs-file "chirp/spam-rules.txt")
  "File containing persistent user content filters.

Use `chirp-thread-edit-spam-rules' to edit both scopes as plain text.
The file stores content mutes one per line.  Leading # chirp-reply
directives record local changes to the configured reply defaults.
Supported forms are plain literal phrases, `host:domain' URL host filters,
`phrase1 && phrase2' combined rules, and
`/regexp/' regular expressions.  Persistent user rules apply to thread replies
as well as Home, Following, Search, and List timelines.
Existing `@handle' rules continue to match locally."
  :type 'file
  :group 'chirp)

(defun chirp-spam-rules--normalize-line (rule)
  "Return RULE as one trimmed line, or nil when it is empty."
  (when (stringp rule)
    (let ((normalized
           (string-trim
            (replace-regexp-in-string "[[:space:]]+" " " rule))))
      (unless (string-empty-p normalized)
        normalized))))

(defun chirp-spam-rules--normalize-match-text (text)
  "Normalize TEXT to defeat zero-width, fullwidth ASCII, and whitespace evasion."
  (when (stringp text)
    (let* ((stripped (replace-regexp-in-string
                      "[\u200b-\u200f\u202a-\u202e\u2060-\u206f\ufeff\u00ad]+"
                      ""
                      text))
           (folded
            (if (string-match-p "[\u3000\uff01-\uff5e]" stripped)
                (apply #'string
                       (mapcar (lambda (ch)
                                 (cond
                                  ((= ch #x3000) ?\s)
                                  ((<= #xff01 ch #xff5e) (- ch #xfee0))
                                  (t ch)))
                               stripped))
              stripped)))
      (string-trim
       (replace-regexp-in-string "[[:space:]]+" " " folded)))))

(defun chirp-spam-rules--parse (rule)
  "Parse RULE into a normalized matcher plist, or return nil if invalid."
  (cond
   ((and (listp rule) rule)
    (let ((fragments (delq nil (mapcar #'chirp-spam-rules--normalize-match-text rule))))
      (when (and fragments (= (length fragments) (length rule)))
        (list :kind 'and
              :label (string-join (mapcar #'string-trim rule) " && ")
              :value fragments))))
   ((stringp rule)
    (when-let* ((trimmed (chirp-spam-rules--normalize-line rule)))
      (cond
       ((string-match "\\`@\\([^[:space:]]+\\)\\'" trimmed)
        (list :kind 'handle
              :label trimmed
              :value (downcase (match-string 1 trimmed))))
       ((let ((case-fold-search t))
          (string-match "\\`host:\\([^[:space:]/]+\\)\\'" trimmed))
        (list :kind 'host
              :label trimmed
              :value (downcase (match-string 1 trimmed))))
       ((and (>= (length trimmed) 3)
             (string-prefix-p "/" trimmed)
             (string-suffix-p "/" trimmed))
        (let ((pattern (substring trimmed 1 -1)))
          (when (ignore-error invalid-regexp (string-match-p pattern "") t)
            (list :kind 'regexp :label trimmed :value pattern))))
       ((string-match-p " && " trimmed)
        (let* ((parts (split-string trimmed " && "))
               (fragments (delq nil (mapcar #'chirp-spam-rules--normalize-match-text parts))))
          (when (and fragments (= (length fragments) (length parts)))
            (list :kind 'and :label trimmed :value fragments))))
       (t
        (when-let* ((norm (chirp-spam-rules--normalize-match-text trimmed))
                    ((not (string-empty-p norm))))
          (list :kind 'literal :label trimmed :value norm))))))))

(defun chirp-spam-rules--compile (rules)
  "Compile RULES into a fast matcher structure."
  (let ((handles (make-hash-table :test #'equal))
        hosts literals complex)
    (dolist (raw rules)
      (when-let* ((parsed (chirp-spam-rules--parse raw)))
        (pcase (plist-get parsed :kind)
          ('handle (puthash (plist-get parsed :value) (plist-get parsed :label) handles))
          ('host (push (cons (plist-get parsed :value) (plist-get parsed :label)) hosts))
          ('literal (push (cons (plist-get parsed :value) (plist-get parsed :label)) literals))
          (_ (push parsed complex)))))
    (setq literals (nreverse literals))
    (list :handles handles
          :hosts (nreverse hosts)
          :literals literals
          :literal-regexp (when literals
                            (regexp-opt (mapcar #'car literals)))
          :complex (nreverse complex))))

(defconst chirp-spam-rules--reply-heading "# Reply filters")
(defconst chirp-spam-rules--mute-heading "# Content mutes")

(defvar chirp-spam-rules--cache nil
  "Last file signature, configured defaults, and compiled matchers.")

(defvar-local chirp-spam-rules--defaults nil
  "Reply defaults used to open this editor.")
(defvar-local chirp-spam-rules--handles nil
  "Existing local author rules allowed when saving this editor.")
(defvar-local chirp-spam-rules-reapply-function nil
  "Function to reapply saved rules to the posts loaded in this view.")

(defun chirp-spam-rules--reset-render-state ()
  "Clear `chirp-spam-rules-reapply-function' before a full view render."
  (setq-local chirp-spam-rules-reapply-function nil))

(add-hook 'chirp--before-render-hook #'chirp-spam-rules--reset-render-state)

(defun chirp-spam-rules--default-alist ()
  "Pair editable reply labels with their configured Lisp rules."
  (cl-loop for rule in chirp-thread-spam-keywords
           for parsed = (chirp-spam-rules--parse rule)
           when parsed collect (cons (chirp-spam-rules--normalize-line
                                      (plist-get parsed :label)) rule)))

(defun chirp-spam-rules--unpack (defaults)
  "Remove local reply overrides at point and return effective reply DEFAULTS."
  (let (omit add)
    (while (looking-at "^# chirp-reply\\([-+]\\) \\(.*\\)$")
      (if (equal (match-string 1) "-")
          (push (match-string 2) omit)
        (push (match-string 2) add))
      (delete-region (point) (line-beginning-position 2)))
    (append (cl-remove-if (lambda (line) (member line omit)) defaults)
            (nreverse add))))

(defun chirp-spam-rules--lines (beg end)
  "Return distinct rule lines between BEG and END, ignoring comments."
  (let ((seen (make-hash-table :test #'equal)) lines)
    (dolist (raw (split-string (buffer-substring-no-properties beg end) "\n" t))
      (when-let* ((line (chirp-spam-rules--normalize-line raw))
                  ((not (string-prefix-p "#" line)))
                  (key (downcase line))
                  ((not (gethash key seen))))
        (puthash key t seen)
        (push line lines)))
    (nreverse lines)))

(defun chirp-spam-rules--matchers ()
  "Return compiled reply filters and content mutes for the current settings."
  (let* ((file (and chirp-thread-spam-rules-file
                    (expand-file-name chirp-thread-spam-rules-file)))
         (attrs (and file (file-attributes file)))
         (key (list file (file-attribute-modification-time attrs)
                    (file-attribute-size attrs) chirp-thread-spam-keywords)))
    (unless (equal key (car chirp-spam-rules--cache))
      (with-temp-buffer
        (when (and attrs (file-readable-p file) (not (file-directory-p file)))
          (insert-file-contents file))
        (let* ((defaults (chirp-spam-rules--default-alist))
               (replies (cl-loop for line in (chirp-spam-rules--unpack (mapcar #'car defaults))
                                 for original = (assoc line defaults)
                                 if original collect (cdr original)
                                 else unless (string-prefix-p "#" line) collect line))
               (mutes (chirp-spam-rules--lines (point-min) (point-max))))
          (setq chirp-spam-rules--cache
                (cons (copy-tree key)
                      (cons (chirp-spam-rules--compile replies)
                            (and mutes (chirp-spam-rules--compile mutes))))))))
    (cdr chirp-spam-rules--cache)))

(defun chirp-spam-rules--mute-heading-position ()
  "Locate the content mutes heading and return its line beginning."
  (goto-char (point-min))
  (unless (and (looking-at-p (concat (regexp-quote chirp-spam-rules--reply-heading)
                                     "\\(?:[[:blank:]]\\|$\\)"))
               (re-search-forward
                (concat "^" (regexp-quote chirp-spam-rules--mute-heading) "$") nil t))
    (user-error "Keep the Reply filters and Content mutes headings"))
  (line-beginning-position))

(defun chirp-spam-rules--validate ()
  "Check edited rules before writing and leave point on an invalid line."
  (let ((start (point)))
    (chirp-spam-rules--mute-heading-position)
    (goto-char (point-min))
    (while (not (eobp))
      (when-let* ((line (chirp-spam-rules--normalize-line
                         (buffer-substring-no-properties (point) (line-end-position))))
                  ((not (string-prefix-p "#" line))))
        (pcase (plist-get (chirp-spam-rules--parse line) :kind)
          ('nil (user-error "Invalid content rule on line %d" (line-number-at-pos)))
          ('handle (unless (member-ignore-case line chirp-spam-rules--handles)
                     (user-error "Use k on the author's post or profile to block on X")))))
      (forward-line 1))
    (goto-char start))
  nil)

(defun chirp-spam-rules--encode (beg end buffer)
  "Encode the effective rules between BEG and END as overrides for BUFFER."
  (save-restriction
    (narrow-to-region beg end)
    (let* ((defaults (buffer-local-value 'chirp-spam-rules--defaults buffer))
           (heading (chirp-spam-rules--mute-heading-position))
           (mute-start (line-beginning-position 2))
           (lines (chirp-spam-rules--lines
                   (progn (goto-char (point-min)) (line-beginning-position 2))
                   heading)))
      (delete-region (point-min) mute-start)
      (goto-char (point-min))
      (dolist (line defaults)
        (unless (member line lines)
          (insert "# chirp-reply- " line "\n")))
      (dolist (line lines)
        (unless (member line defaults)
          (insert "# chirp-reply+ " line "\n")))
      (point-max))))

(defun chirp-spam-rules--open-form (_button)
  "Open the public keyword submission form for _BUTTON."
  (browse-url "https://github.com/LuciusChen/chirp/issues/new?template=spam-rule.yml"))

(defun chirp-spam-rules--saved ()
  "Apply saved rules to loaded Chirp views."
  (setq chirp-spam-rules--cache nil)
  (dolist (buffer (buffer-list))
    (when (buffer-local-value 'chirp-spam-rules-reapply-function buffer)
      (with-current-buffer buffer (funcall chirp-spam-rules-reapply-function)))))

(define-derived-mode chirp-spam-rules--mode text-mode "Chirp Rules"
  "Edit reply filters and content mutes with ordinary text commands."
  (setq-local comment-start "# " comment-end ""
              header-line-format "Content rules    C-x C-s save"
              format-alist (cons '(chirp-rules "Local reply overrides" nil nil
                                               chirp-spam-rules--encode t)
                                 format-alist)
              buffer-file-format '(chirp-rules))
  (add-hook 'write-contents-functions #'chirp-spam-rules--validate nil t)
  (add-hook 'after-save-hook #'chirp-spam-rules--saved nil t)
  (add-hook 'after-revert-hook #'chirp-spam-rules--expand nil t))

(defun chirp-spam-rules--expand ()
  "Present the visited file as an editable list of effective rules."
  (chirp-spam-rules--mode)
  (setq chirp-spam-rules--defaults (mapcar #'car (chirp-spam-rules--default-alist)))
  (save-restriction
    (widen)
    (let ((buffer-undo-list t)
          (modified (buffer-modified-p)))
      (goto-char (point-min))
      (let ((replies (chirp-spam-rules--unpack chirp-spam-rules--defaults)))
        (insert (propertize chirp-spam-rules--reply-heading 'face 'bold) "    ")
        (insert-text-button "Suggest keywords online" 'action #'chirp-spam-rules--open-form
                            'follow-link t 'help-echo "Open the public GitHub form")
        (insert "\n")
        (dolist (line replies) (insert line "\n"))
        (insert (propertize chirp-spam-rules--mute-heading 'face 'bold) "\n"))
      (setq chirp-spam-rules--handles
            (cl-remove-if-not (lambda (line) (string-prefix-p "@" line))
                              (chirp-spam-rules--lines (point-min) (point-max))))
      (goto-char (point-min))
      (set-buffer-modified-p modified))))

(defun chirp-spam-rules--buffer ()
  "Visit the configured rules file and return its editable buffer."
  (unless (and (stringp chirp-thread-spam-rules-file)
               (not (string-empty-p chirp-thread-spam-rules-file)))
    (user-error "No content rules file is configured"))
  (let ((file (expand-file-name chirp-thread-spam-rules-file)))
    (make-directory (file-name-directory file) t)
    (with-current-buffer (find-file-noselect file)
      (unless (derived-mode-p 'chirp-spam-rules--mode)
        (chirp-spam-rules--expand))
      (current-buffer))))

;;;###autoload
(defun chirp-thread-edit-spam-rules ()
  "Edit reply filters and content mutes together, one rule per line."
  (interactive)
  (pop-to-buffer (chirp-spam-rules--buffer)))

;;;###autoload
(defun chirp-thread-add-spam-rule ()
  "Add a content mute from selected text or the link domain at point."
  (interactive)
  (let* ((initial (if (use-region-p)
                      (chirp-spam-rules--normalize-line
                       (buffer-substring-no-properties (region-beginning) (region-end)))
                    (when-let* ((url (chirp--text-property-at-point 'chirp-link-url))
                                (host (url-host (url-generic-parse-url url))))
                      (concat "host:" host))))
         (rule (chirp-spam-rules--normalize-line
                (read-string "Content mute (phrase, host:domain, A && B, /re/): " initial)))
         (kind (plist-get (chirp-spam-rules--parse rule) :kind)))
    (unless (and kind (not (string-prefix-p "#" rule)))
      (user-error "Enter a valid content rule"))
    (when (eq kind 'handle)
      (user-error "Press k on the author's post or profile to block on X"))
    (with-current-buffer (chirp-spam-rules--buffer)
      (save-restriction
        (widen)
        (save-excursion
          (chirp-spam-rules--mute-heading-position)
          (if (member-ignore-case rule (chirp-spam-rules--lines
                                        (line-beginning-position 2) (point-max)))
              (message "Content mute already exists: %s" rule)
            (let ((pending (buffer-modified-p)))
              (goto-char (point-max))
              (unless (bolp) (insert "\n"))
              (insert rule "\n")
              (if pending
                  (message "Added to your pending rule edits; C-x C-s to apply")
                (save-buffer)
                (message "Added content mute: %s" rule)))))))))

(defun chirp-spam-rules--tweet-urls (tweet)
  "Return expanded URLs from TWEET and its quoted tweet."
  (let ((quoted (plist-get tweet :quoted-tweet)))
    (append (plist-get tweet :urls)
            (and quoted (plist-get quoted :urls)))))

(defun chirp-spam-rules--url-host (url)
  "Return the lowercased host of URL, or nil."
  (when (stringp url)
    (let* ((parsed (ignore-errors (url-generic-parse-url url)))
           (host (and parsed (url-host parsed))))
      (when (and (stringp host) (not (string-empty-p host)))
        (downcase host)))))

(defun chirp-spam-rules--host-matches-p (host target-host)
  "Return non-nil when lowercased HOST matches TARGET-HOST or a subdomain."
  (and host
       (or (equal host target-host)
           (string-suffix-p (concat "." target-host) host))))

(defun chirp-spam-rules--url-host-matches-p (url target-host)
  "Return non-nil when URL belongs to TARGET-HOST or a subdomain."
  (chirp-spam-rules--host-matches-p (chirp-spam-rules--url-host url) target-host))

(defun chirp-spam-rules--tweet-match-content (tweet)
  "Return normalized searchable text for TWEET, its author, and quoted tweet."
  (let ((quoted (plist-get tweet :quoted-tweet)))
    (chirp-spam-rules--normalize-match-text
     (string-join
      (cl-remove-if-not
       #'stringp
       (append (list (plist-get tweet :text)
                     (plist-get tweet :author-name)
                     (plist-get tweet :author-handle)
                     (plist-get tweet :author-bio)
                     (and quoted (plist-get quoted :text))
                     (and quoted (plist-get quoted :author-name))
                     (and quoted (plist-get quoted :author-handle)))
               (chirp-spam-rules--tweet-urls tweet)))
      "\n"))))

(defun chirp-spam-rules--match (tweet compiled)
  "Return the first matching rule label from COMPILED for TWEET, or nil."
  (let ((case-fold-search t)
        (handle (plist-get tweet :author-handle)))
    (or (and (stringp handle)
             (gethash (downcase (string-remove-prefix "@" handle))
                      (plist-get compiled :handles)))
        (when-let* ((hosts (plist-get compiled :hosts))
                    (urls (chirp-spam-rules--tweet-urls tweet))
                    (parsed-hosts (delq nil (mapcar #'chirp-spam-rules--url-host urls))))
          (cl-loop for (target . label) in hosts
                   when (cl-some (lambda (h) (chirp-spam-rules--host-matches-p h target))
                                 parsed-hosts)
                   return label))
        (let ((content (chirp-spam-rules--tweet-match-content tweet)))
          (when (and content (not (string-empty-p content)))
            (or (when-let* ((lit-re (plist-get compiled :literal-regexp))
                            ((string-match-p lit-re content)))
                  (cl-loop for (value . label) in (plist-get compiled :literals)
                           when (string-match-p (regexp-quote value) content)
                           return label))
                (cl-loop for rule in (plist-get compiled :complex)
                         for kind = (plist-get rule :kind)
                         for value = (plist-get rule :value)
                         when (if (eq kind 'and)
                                  (cl-every (lambda (frag)
                                              (string-match-p (regexp-quote frag) content))
                                            value)
                                (ignore-error invalid-regexp (string-match-p value content)))
                         return (plist-get rule :label))))))))

(declare-function chirp-backend-viewer-handle "chirp-backend" ())

(defun chirp-spam-rules--viewer-handle ()
  "Return the verified viewer handle when known in memory, without I/O."
  (when (and (boundp 'chirp-backend--viewer-identity)
             (symbol-value 'chirp-backend--viewer-identity)
             (fboundp 'chirp-backend-viewer-handle))
    (chirp-backend-viewer-handle)))

(defun chirp-spam-rules--self-post-p (tweet &optional viewer-handle)
  "Return non-nil when TWEET was authored by the signed-in VIEWER-HANDLE."
  (or (plist-get tweet :author-self-p)
      (and (stringp viewer-handle)
           (stringp (plist-get tweet :author-handle))
           (string-equal-ignore-case
            (string-remove-prefix "@" viewer-handle)
            (string-remove-prefix "@" (plist-get tweet :author-handle))))))

(defun chirp-spam-rules--reply-exempt-p
    (tweet &optional focus-handle user-only-p viewer-handle)
  "Return non-nil when TWEET should never be hidden by spam filtering.

FOCUS-HANDLE identifies the thread's original author.  When USER-ONLY-P is
non-nil, followed accounts may still match explicit user mute rules.
VIEWER-HANDLE identifies the signed-in account."
  (or (eq (plist-get tweet :timeline-context) 'related)
      (chirp-spam-rules--self-post-p tweet viewer-handle)
      (and (not user-only-p)
           (or (plist-get tweet :author-following-p)
               (and (stringp focus-handle)
                    (stringp (plist-get tweet :author-handle))
                    (string-equal-ignore-case
                     (string-remove-prefix "@" focus-handle)
                     (string-remove-prefix "@" (plist-get tweet :author-handle))))))))

(defun chirp-spam-rules-partition-replies (tweets)
  "Partition TWEETS into `(VISIBLE . HIDDEN-ALIST)' while preserving the focus.

HIDDEN-ALIST holds `(TWEET . MATCHED-RULE)' pairs for filtered replies."
  (if (or (null tweets)
          (null chirp-thread-spam-keywords))
      (cons tweets nil)
    (let* ((focus (car tweets))
           (focus-handle (plist-get focus :author-handle))
           (viewer-handle (chirp-spam-rules--viewer-handle))
           (matchers (chirp-spam-rules--matchers))
           (builtin-compiled (car matchers))
           (user-compiled (cdr matchers))
           kept hidden)
      (dolist (reply (cdr tweets))
        (let ((matched
               (or (and user-compiled
                        (not (chirp-spam-rules--reply-exempt-p
                              reply focus-handle t viewer-handle))
                        (chirp-spam-rules--match reply user-compiled))
                   (and (not (chirp-spam-rules--reply-exempt-p
                              reply focus-handle nil viewer-handle))
                        (chirp-spam-rules--match reply builtin-compiled)))))
          (if matched
              (push (cons reply matched) hidden)
            (push reply kept))))
      (cons (cons focus (nreverse kept))
            (nreverse hidden)))))

(defun chirp-thread-filter-user-tweets (tweets)
  "Filter TWEETS against persistent user rules in `chirp-thread-spam-rules-file'.

Built-in thread spam defaults are not applied to timeline views.  Setting
`chirp-thread-spam-keywords' to nil disables user rules as well."
  (if-let* (tweets chirp-thread-spam-keywords
            (mutes (cdr (chirp-spam-rules--matchers))))
      (let ((viewer-handle (chirp-spam-rules--viewer-handle)))
        (cl-remove-if (lambda (tweet)
                        (and (not (chirp-spam-rules--self-post-p tweet viewer-handle))
                             (chirp-spam-rules--match tweet mutes)))
                      tweets))
    tweets))

(provide 'chirp-spam-rules)

;;; chirp-spam-rules.el ends here
