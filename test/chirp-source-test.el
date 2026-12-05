;;; chirp-source-test.el --- Check source and distribution contracts -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: MIT

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lisp-mode)
(require 'seq)

(defconst chirp-test--source-root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name)))))

(defun chirp-test--source-forms ()
  "Read the top-level forms of the current Lisp buffer."
  (goto-char (point-min))
  (with-syntax-table emacs-lisp-mode-syntax-table
    (cl-loop do (forward-comment (point-max))
             until (eobp) collect (read (current-buffer)))))

(defun chirp-test--invalid-load-p (tree declared)
  "Return non-nil if TREE bypasses require or needs image-slice outside DECLARED."
  (and (consp tree)
       (not (eq (car tree) 'quote))
       (or (memq (car tree) '(load load-library))
           (and (eq (car tree) 'require) (equal (cadr tree) '(quote image-slice))
                (not (memq 'image-slice declared)))
           (cl-loop for tail = tree then (cdr tail)
                    while (consp tail) thereis (chirp-test--invalid-load-p (car tail) declared)))))

(defun chirp-test--library-contract (file forms declared)
  "Check library FILE's FORMS against its DECLARED package dependencies."
  (goto-char (point-min))
  (should (re-search-forward "^;; Copyright " nil t))
  (should (re-search-forward "^;; SPDX-License-Identifier: " nil t))
  (if (equal file "chirp.el")
      (when (re-search-forward "^;; Assisted-by:" nil t)
        (forward-line -1)
        (should (looking-at "^;; Author:")))
    (goto-char (point-min))
    (should-not (re-search-forward
                 "^;; \\(Package-Requires\\|Version\\|Maintainer\\|Author\\|Assisted-by\\|URL\\):" nil t)))
  (dolist (form forms)
    (should-not (chirp-test--invalid-load-p form declared))
    (when (eq (car-safe form) 'defcustom)
      (should (string-prefix-p "chirp-" (symbol-name (cadr form))))
      (should (plist-member (nthcdr 4 form) :type))
      (should (plist-member (nthcdr 4 form) :group)))
    (pcase form
      (`(declare-function ,name ,(and (pred stringp) owner) ,args . ,_)
       (when (string-prefix-p "chirp" owner)
         (require (intern owner))
         (should (equal (file-name-base (symbol-file name 'defun)) owner))
         (should (equal (func-arity name) (func-arity (list 'lambda args nil))))))
      (`(define-derived-mode ,_ ,_ ,_ . ,body)
       (dolist (item body)
         (when (eq (car-safe item) 'add-hook)
           (should (eq (nth 4 item) t))))))
    (let ((symbols (seq-filter #'symbolp (flatten-tree form))))
      (when (member file '("chirp-timeline.el" "chirp-profile.el" "chirp-thread.el"
                           "chirp-notifications.el" "chirp-render.el"))
        (dolist (sym symbols)
          (should-not (or (memq sym '(url-retrieve url-retrieve-synchronously))
                          (string-prefix-p "chirp-x--" (symbol-name sym))))))
      (dolist (sym symbols)
        (let ((name (symbol-name sym)))
          (when (and (string-match-p "\\`[a-z][a-z0-9-]*--[a-z]" name)
                     (not (string-prefix-p "chirp-" name))
                     (not (string-prefix-p "make-chirp-" name)))
            ;; Vertico has no public API for its highlighted candidate.
            (should (and (equal file "chirp-actions.el")
                         (memq (cadr form) '(chirp-compose--preview-post vertico--candidate))
                         (memq sym '(vertico--candidate vertico--input)))))))))
  (goto-char (point-min))
  (while (re-search-forward "^;;;###autoload[ \t]*$" nil t)
    (let* ((form (read (current-buffer))) (name (symbol-name (cadr form))))
      (should (memq (car form) '(defun cl-defun define-minor-mode)))
      (should (or (equal name "chirp") (string-prefix-p "chirp-" name)))
      (should-not (string-match-p "--" name)))))

(ert-deftest chirp-source-contracts ()
  (let* ((default-directory chirp-test--source-root)
         (declared (with-temp-buffer
                     (insert-file-contents "chirp.el")
                     (re-search-forward "^;; Package-Requires: ")
                     (mapcar #'car (read (current-buffer))))))
    (dolist (file (append (seq-difference (file-expand-wildcards "chirp*.el")
                                          '("chirp-autoloads.el" "chirp-pkg.el"))
                          (file-expand-wildcards "test/*.el")))
      (ert-info (file)
        (with-temp-buffer
          (insert-file-contents file)
          (let* ((filename (file-name-nondirectory file))
                 (feature (intern (file-name-base filename)))
                 (forms (chirp-test--source-forms))
                 (symbols (seq-filter #'symbolp (flatten-tree forms))))
            (goto-char (point-min))
            (should (looking-at (concat ";;; " (regexp-quote filename)
                                        " --- .*lexical-binding: t;")))
            (should (re-search-forward
                     (concat "^;;; " (regexp-quote filename) " ends here\n?\\'") nil t))
            (unless (string-suffix-p "-test.el" filename)
              (should (member `(provide ',feature) forms)))
            (dolist (dep '((cl-lib . "cl-") (seq . "seq-")))
              (when (seq-some (lambda (s) (string-prefix-p (cdr dep) (symbol-name s))) symbols)
                (should (member `(require ',(car dep)) forms))))
            (unless (string-prefix-p "test/" file)
              (chirp-test--library-contract file forms declared))))))))

;;; chirp-source-test.el ends here
