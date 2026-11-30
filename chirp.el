;;; chirp.el --- Browse X timelines -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;; Author: Lucius Chen <chenyh572@gmail.com>
;; Assisted-by: OpenAI Codex:gpt-6
;; Maintainer: Lucius Chen <chenyh572@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (transient "0.4.3"))
;; Keywords: convenience, comm
;; URL: https://github.com/LuciusChen/chirp

;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:
;;
;; The above copyright notice and this permission notice shall be included in all
;; copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

;;; Commentary:

;; Run M-x chirp to browse For You, Following, and pinned X timelines.
;; Open a post to read its thread, reply, or quote it.  Use M-x chirp-login
;; to connect an X account and M-x chirp-notifications to browse its activity.

;;; Code:

(eval-and-compile
  ;; A source checkout keeps its modules in lisp/.  MELPA installs them
  ;; alongside this file.
  (let* ((file (or load-file-name (buffer-file-name) default-directory))
         (dir (expand-file-name "lisp" (file-name-directory (file-truename file)))))
    (when (file-directory-p dir)
      (add-to-list 'load-path dir))))

(require 'browse-url)
(require 'subr-x)
(require 'chirp-core)
(require 'chirp-backend)
(require 'chirp-x)
(require 'chirp-x-cookies)
(require 'chirp-notifications)
(require 'chirp-media)
(require 'chirp-render)
(require 'chirp-actions)
(require 'chirp-thread)
(require 'chirp-profile)
(require 'chirp-timeline)
(require 'url-parse)
(require 'url-util)

(defvar chirp--login-attempt nil
  "Identity of the current asynchronous login attempt.")

(defun chirp--clear-session-state ()
  "Clear Chirp's in-memory caches and optimistic state."
  (chirp-backend-clear-cache t)
  (chirp-notifications-reset)
  (clrhash chirp-quoted-tweet-cache)
  (clrhash chirp-tweet-state-overrides)
  (setq chirp-pending-tweet-states (make-hash-table :test #'equal)))

(defun chirp--clipboard-cookies ()
  "Return `(AUTH-TOKEN . CT0)' parsed from clipboard cURL or Cookie text, or nil."
  (let ((text (or (and (fboundp 'gui-get-selection)
                       (ignore-errors (gui-get-selection 'CLIPBOARD 'STRING)))
                  (and (fboundp 'current-kill)
                       (ignore-errors (current-kill 0 t))))))
    (and (stringp text)
         (chirp-x-parse-cookie-input text))))

(defun chirp--read-login-cookies (&optional prompt)
  "Prompt for an X Cookie header or `auth_token' and `ct0' pair.

Optional PROMPT overrides the first prompt string."
  (let* ((first (string-trim
                 (read-passwd (or prompt "X Cookie header or auth_token: "))))
         (parsed (chirp-x-parse-cookie-input first)))
    (if parsed
        parsed
      (let* ((auth (string-trim
                    (replace-regexp-in-string "\\`auth_token=" "" first)))
             (ct0-raw (string-trim (read-passwd "X ct0 cookie: ")))
             (ct0 (string-trim
                   (replace-regexp-in-string "\\`ct0=" "" ct0-raw))))
        (cons auth ct0)))))

(defun chirp--acquire-fallback-cookies (&optional diagnostic)
  "Acquire X login cookies from the clipboard or masked manual entry.

Optional DIAGNOSTIC explains why automatic browser import did not succeed."
  (let ((clip (chirp--clipboard-cookies)))
    (if (and clip
             (y-or-n-p (format "%sFound X cookies in clipboard (cURL/Cookie).  Use them? "
                               (if diagnostic (concat diagnostic ". ") ""))))
        (list :auth-token (car clip) :ct0 (cdr clip) :browser "clipboard")
      (let ((prompt (if diagnostic
                        (format "%s.  Paste Cookie header or auth_token: " diagnostic)
                      "No local browser X session found.  Paste Cookie header or auth_token: ")))
        (pcase-let ((`(,auth . ,ct0) (chirp--read-login-cookies prompt)))
          (list :auth-token auth :ct0 ct0))))))

(defun chirp--select-chosen-login-cookies ()
  "Prompt the user to pick a browser profile, clipboard import, or manual paste."
  (let* ((sources (chirp-x-cookies-available-sources))
         (diagnostic (chirp-x-cookies-last-diagnostic))
         (choices (append (mapcar (lambda (src)
                                    (cons (format "Import from %s" (plist-get src :label))
                                          src))
                                  sources)
                          '(("Import from clipboard (Copy as cURL / Cookie)" . clipboard)
                            ("Paste Cookie or token manually" . manual))))
         (prompt (if (and (null sources) diagnostic)
                     (format "Sign in to X (%s): " diagnostic)
                   "Sign in to X: "))
         (selection (cdr (assoc (completing-read prompt choices nil t) choices))))
    (pcase selection
      ('clipboard
       (if-let* ((clip (chirp--clipboard-cookies)))
           (list :auth-token (car clip) :ct0 (cdr clip) :browser "clipboard")
         (user-error
          "No X cookies found in clipboard; copy a request via Copy as cURL or copy the Cookie header")))
      ('manual
       (pcase-let ((`(,auth . ,ct0) (chirp--read-login-cookies)))
         (list :auth-token auth :ct0 ct0)))
      (_
       (or (chirp-x-cookies-import (plist-get selection :browser)
                                   (plist-get selection :profile))
           (user-error "Could not read X cookies from %s%s"
                       (plist-get selection :label)
                       (if-let* ((diag (chirp-x-cookies-last-diagnostic)))
                           (format " (%s)" diag)
                         "")))))))

(defun chirp--verify-and-open (acquired command args &optional on-failure)
  "Verify ACQUIRED X session, save it, and invoke COMMAND with ARGS.

Optional ON-FAILURE receives the failure reason string."
  (let* ((attempt chirp--login-attempt)
         (auth-token (plist-get acquired :auth-token))
         (ct0 (plist-get acquired :ct0))
         (browser (plist-get acquired :browser))
         (credentials (chirp-x-make-credentials auth-token ct0)))
    (message "%s"
             (if browser
                 (format "Verifying X session imported from %s..." browser)
               "Verifying X credentials..."))
    (chirp-backend-verify-credentials
     credentials
     (lambda (user _envelope)
       (when (eq attempt chirp--login-attempt)
         (setq chirp--login-attempt nil)
         (let ((env (chirp-x-environment-cookies)))
           (if (and (or env (plist-get acquired :environment))
                    (not (equal env (cons auth-token ct0))))
               (message "Environment credentials changed during sign-in.  Run M-x chirp-login again.")
             (unless env (chirp-x-save-credentials auth-token ct0))
             (chirp--clear-session-state)
             (message "Signed in%s%s."
                      (if-let* ((handle (plist-get user :handle)))
                          (format " as @%s" handle)
                        " to X")
                      (if browser (format " (imported from %s)" browser) ""))
             (apply command args)))))
     (lambda (reason)
       (when (eq attempt chirp--login-attempt)
         (if on-failure
             (funcall on-failure reason)
           (setq chirp--login-attempt nil)
           (message "X sign-in failed: %s" reason)))))))

(defun chirp--sign-in (command args &optional choose-source-p)
  "Acquire and verify an X session, then run COMMAND with ARGS.
With CHOOSE-SOURCE-P, prompt for the source.  Otherwise try local browser
profiles in turn before offering clipboard or manual entry."
  (let ((attempt (setq chirp--login-attempt (gensym)))
        (env (chirp-x-environment-cookies)))
    (cl-flet ((verify (cookies &optional retry)
                ;; A newer sign-in may have started while reading the minibuffer.
                (when (eq attempt chirp--login-attempt)
                  (chirp--verify-and-open cookies command args retry))))
      (cond
       (env
        (when choose-source-p
          (user-error "Unset TWITTER_AUTH_TOKEN and TWITTER_CT0 to select another account"))
        (verify (list :auth-token (car env) :ct0 (cdr env) :environment t)))
       (choose-source-p (verify (chirp--select-chosen-login-cookies)))
       (t
        (let ((next-candidate (chirp-x-cookies-make-iterator)))
          (cl-labels
              ((retry (reason)
                 (when (eq attempt chirp--login-attempt)
                   (condition-case err
                       (let ((inhibit-quit nil)) (try-next reason))
                     ((quit user-error)
                      (when (eq attempt chirp--login-attempt)
                        (setq chirp--login-attempt nil)
                        (message "%s" (error-message-string err)))))))
               (try-next (last-error)
                 (if-let* ((cand (funcall next-candidate)))
                     (verify cand (lambda (reason)
                                    (run-at-time 0 nil #'retry
                                                 (format "%s: %s" (plist-get cand :browser) reason))))
                   (let ((diagnostic (or last-error (chirp-x-cookies-last-diagnostic))))
                     (if (active-minibuffer-window)
                         (progn
                           (setq chirp--login-attempt nil)
                           (message "X sign-in failed%s.  Run C-u M-x chirp-login to sign in."
                                    (if diagnostic (format " (%s)" diagnostic) "")))
                       (verify (chirp--acquire-fallback-cookies diagnostic)))))))
            (try-next nil))))))))

(defun chirp--open (command &rest args)
  "Call COMMAND with ARGS after obtaining an X session."
  (if (chirp-x-credentials)
      (apply command args)
    (chirp--sign-in command args)))

(defconst chirp--url-host-regexp
  (rx string-start "https://" (optional "www.")
      (or "x.com" "twitter.com" "fixupx.com" "fxtwitter.com" "d.fxtwitter.com"
          "vxtwitter.com" "fixvx.com" "twittpr.com")
      (optional ":443") (or "/" "?" "#" string-end))
  "HTTPS origins whose supported paths Chirp can open.")

;;;###autoload
(defun chirp-url-target (url)
  "Return the Chirp destination for URL, or nil for unsupported links.
Use this predicate with `browse-url-handlers' and `chirp-open-url'."
  (when (let ((case-fold-search t)) (string-match-p chirp--url-host-regexp url))
    (pcase-let* ((`(,path . ,query) (url-path-and-query (url-generic-parse-url url)))
                 (parts (split-string path "/" t))
                 (handle (car parts))
                 (profile (and handle (string-match-p "\\`[a-zA-Z0-9_]+\\'" handle)
                               (not (member (downcase handle)
                                            '("home" "i" "search" "messages" "notifications"
                                              "explore" "settings" "compose" "intent" "login"
                                              "logout" "signup" "share" "tos" "privacy"))))))
      (pcase parts
        ((or 'nil '("home")) '(chirp-timeline-open-home))
        ('("i" "bookmarks") '(chirp-timeline-open-bookmarks))
        ('("notifications") '(chirp-notifications-open))
        ('("notifications" "mentions") '(chirp-notifications-open nil "Mentions"))
        ('("notifications" "verified") '(chirp-notifications-open nil "Verified"))
        ('("search")
         (let* ((params (url-parse-query-string
                         (string-replace ";" "%3B" (string-replace "+" " " (or query "")))))
                (q (cadr (assoc "q" params)))
                (f (cadr (assoc "f" params))))
           (when (and q (not (string-blank-p q)) (member f '(nil "top" "live")))
             (list #'chirp-timeline-open-search (decode-coding-string q 'utf-8)
                   nil (and (equal f "live") "Latest")))))
        ((or `("i" "web" "status" ,id)
             (and (guard (or profile (equal handle "i")))
                  (or `(,_ "status" ,id)
                      `(,_ "status" ,id ,(or "photo" "video") ,(pred (string-match-p "\\`[0-9]+\\'"))))))
         (when (string-match-p "\\`[0-9]+\\'" id) (list #'chirp-thread-open id id)))
        ((and `(,_ "lists" ,id) (guard (or profile (equal handle "i"))))
         (when (string-match-p "\\`[0-9]+\\'" id) (list #'chirp-timeline-open-list id)))
        ((guard profile)
         (pcase (cdr parts)
           ('nil (list #'chirp-profile-open handle))
           ('("followers") (list #'chirp-profile-open-followers handle))
           ('("following") (list #'chirp-profile-open-following-users handle))
           ('("likes") (list #'chirp-timeline-open-likes handle))
           ('("media") (list #'chirp-profile-open handle nil 'media))
           ('("with_replies") (list #'chirp-profile-open handle nil 'replies))
           ('("highlights") (list #'chirp-profile-open handle nil 'highlights))))))))

;;;###autoload
(defun chirp-open-url (url &optional new-window)
  "Open the supported X or Twitter URL in Chirp.
Links from other buffers open in another window.  NEW-WINDOW requests
another window from within a Chirp view as well."
  (interactive (browse-url-interactive-arg "X URL: "))
  (let ((target (or (chirp-url-target url) (user-error "Unsupported X URL: %s" url)))
        (origin (when (or new-window (not (derived-mode-p 'chirp-view-mode)))
                  (cons (selected-window) (window-buffer)))))
    (chirp--open
     (lambda ()
       (let ((chirp--url-origin origin))
         (apply (car target) (cdr target)))))))

(put 'chirp-open-url 'browse-url-browser-kind 'internal)

;;;###autoload
(defun chirp-login (&optional choose-source)
  "Verify the X session and open Home.
Use environment credentials when configured, otherwise import and save a
session to `chirp-x-auth-file'.  With prefix argument CHOOSE-SOURCE, prompt
for the source of the imported session."
  (interactive "P")
  (chirp--sign-in #'chirp-timeline-open-home nil choose-source))

;;;###autoload
(defun chirp-logout ()
  "Remove Chirp's saved X session file and clear in-memory caches."
  (interactive)
  (setq chirp--login-attempt nil)
  (chirp-x-clear-credentials)
  (chirp--clear-session-state)
  (if (chirp-x-credentials)
      (message "Removed saved Chirp auth file (credentials still provided by environment or auth-source).")
    (message "Signed out of Chirp.")))

;;;###autoload
(defun chirp ()
  "Open the home timeline, signing in to X when needed."
  (interactive)
  (chirp--open #'chirp-timeline-open-home))

;;;###autoload
(defun chirp-switch-timeline ()
  "Choose For You, Following or a pinned timeline."
  (interactive)
  (chirp--open #'chirp-timeline-pick nil))

;;;###autoload
(defun chirp-add-timeline ()
  "Choose an available X topic, list or community and pin its timeline."
  (interactive)
  (chirp--open #'chirp-timeline-pick t))

;;;###autoload
(defun chirp-following ()
  "Open the following timeline."
  (interactive)
  (chirp--open #'chirp-timeline-open-following))

;;;###autoload
(defun chirp-notifications ()
  "Open Notifications, including replies, mentions, and account activity."
  (interactive)
  (chirp--open #'chirp-notifications-open))

;;;###autoload
(defun chirp-bookmarks ()
  "Open bookmarks."
  (interactive)
  (chirp--open #'chirp-timeline-open-bookmarks))

;;;###autoload
(defun chirp-likes ()
  "Open liked tweets for the current account."
  (interactive)
  (chirp--open #'chirp-timeline-open-likes))

;;;###autoload
(defun chirp-me ()
  "Open the authenticated account's profile."
  (interactive)
  (chirp--open #'chirp-visit-view 'me
               (lambda (view) (chirp-open-own-profile-view view #'chirp-profile-open))))

;;;###autoload
(defun chirp-list (&optional list-id-or-url)
  "Open a list timeline.

When LIST-ID-OR-URL is nil, prompt from the authenticated account's lists."
  (interactive)
  (chirp--open #'chirp-timeline-open-list list-id-or-url))

;;;###autoload
(defun chirp-search (query)
  "Search X for QUERY."
  (interactive (list (read-string "Search X: " nil 'chirp-search-history)))
  (chirp--open #'chirp-timeline-open-search query))

;;;###autoload
(defun chirp-thread (tweet-or-url)
  "Open a thread for TWEET-OR-URL."
  (interactive "sTweet ID or URL: ")
  (chirp--open #'chirp-thread-open tweet-or-url))

;;;###autoload
(defun chirp-profile (handle)
  "Open HANDLE's profile."
  (interactive "sProfile handle: ")
  (chirp--open #'chirp-profile-open handle))

;;;###autoload
(defun chirp-profile-followers (handle)
  "Open followers for HANDLE."
  (interactive "sProfile handle: ")
  (chirp--open #'chirp-profile-open-followers handle))

;;;###autoload
(defun chirp-profile-following-users (handle)
  "Open followed accounts for HANDLE."
  (interactive "sProfile handle: ")
  (chirp--open #'chirp-profile-open-following-users handle))

(provide 'chirp)

;;; chirp.el ends here
