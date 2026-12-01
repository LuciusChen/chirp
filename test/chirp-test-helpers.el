;;; chirp-test-helpers.el --- Shared sandbox isolation for Chirp tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Isolate every Chirp ERT test from the user's real credentials, spam-rule
;; files, global caches, and timers.

;;; Code:

(require 'auth-source)
(require 'cl-lib)
(require 'ert)
(require 'chirp)

(defun chirp-test--clean-environment ()
  "Return a copy of `process-environment' without Chirp X credential variables."
  (cl-remove-if (lambda (entry)
                  (string-match-p
                   "\\`\\(?:TWITTER_AUTH_TOKEN\\|TWITTER_CT0\\|CHIRP_X_BEARER_TOKEN\\)="
                   entry))
                (copy-sequence process-environment)))

(defvar chirp-test--tracked-timers nil
  "Mutable cell collecting Chirp-owned timers started in the active test.")

(defun chirp-test--chirp-owned-timer-p (fn)
  "Return non-nil when a timer for FN belongs to Chirp or the active test."
  (or (and (symbolp fn) (string-prefix-p "chirp-" (symbol-name fn)))
      (catch 'chirp-test-timer-owner
        (mapbacktrace
         (lambda (_evald frame _args _flags)
           (cond
            ((eq frame 'chirp-test--run-isolated)
             (throw 'chirp-test-timer-owner t))
            ((not (symbolp frame)) nil)
            ((memq frame '(mapbacktrace
                           chirp-test--chirp-owned-timer-p
                           chirp-test--record-timer
                           run-at-time run-with-timer run-with-idle-timer
                           apply funcall handler-bind-1))
             nil)
            ((and (fboundp frame) (special-form-p (symbol-function frame)))
             nil)
            ((string-prefix-p "chirp-" (symbol-name frame))
             (throw 'chirp-test-timer-owner t))
            ((string-prefix-p "ert-" (symbol-name frame))
             nil)
            (t
             (throw 'chirp-test-timer-owner nil)))))
        nil)))

(defun chirp-test--record-timer (orig-fn &rest args)
  "Track Chirp-owned timers created via ORIG-FN with ARGS."
  (let ((timer (apply orig-fn args)))
    (when (and chirp-test--tracked-timers
               (timerp timer)
               (chirp-test--chirp-owned-timer-p (nth 2 args)))
      (cl-pushnew timer (car chirp-test--tracked-timers) :test #'eq))
    timer))

(defun chirp-test--run-isolated (orig-fn test)
  "Run ORIG-FN on TEST inside an isolated Chirp environment."
  (if (not (and (fboundp 'ert-test-name)
                (string-prefix-p "chirp-" (symbol-name (ert-test-name test)))))
      (funcall orig-fn test)
    (let* ((tracked-timers (list nil))
           (chirp-test--tracked-timers tracked-timers)
           (installed-advice
            (not (advice-member-p #'chirp-test--record-timer 'run-at-time)))
           (process-environment (chirp-test--clean-environment))
           (auth-sources nil)
           (chirp-x-auth-file
            (expand-file-name "chirp-test-missing-auth.json"
                              temporary-file-directory))
           (chirp-thread-spam-rules-file nil)
           (chirp-spam-rules--cache nil)
           (chirp-backend--viewer-identity nil)
           (chirp-backend--read-cache (make-hash-table :test #'equal))
           (chirp-backend--pending-read-requests (make-hash-table :test #'equal))
           (chirp-backend--read-session nil)
           (chirp-backend--read-session-generation 0)
           (chirp-x-transaction--cache nil)
           (chirp-x-transaction--pending nil)
           (chirp-tweet-state-overrides (make-hash-table :test #'equal))
           (chirp-pending-tweet-states (make-hash-table :test #'equal))
           (chirp-quoted-tweet-cache (make-hash-table :test #'equal))
           (chirp-deleted-posts (make-hash-table :test #'equal))
           (chirp-actions--block-states (make-hash-table :test #'equal))
           (chirp-actions--last-sent nil)
           (chirp--login-attempt nil))
      (when installed-advice
        (dolist (fn '(run-at-time run-with-timer run-with-idle-timer))
          (advice-add fn :around #'chirp-test--record-timer)))
      (unwind-protect
          (funcall orig-fn test)
        (when installed-advice
          (dolist (fn '(run-at-time run-with-timer run-with-idle-timer))
            (advice-remove fn #'chirp-test--record-timer)))
        (dolist (timer (car tracked-timers))
          (ignore-errors (cancel-timer timer)))))))

(unless (advice-member-p #'chirp-test--run-isolated 'ert-run-test)
  (advice-add 'ert-run-test :around #'chirp-test--run-isolated))

(provide 'chirp-test-helpers)

;;; chirp-test-helpers.el ends here
