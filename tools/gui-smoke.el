;;; gui-smoke.el --- Exercise actual display geometry -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'chirp-render)

(defun chirp-check-visible-slices ()
  "Check consecutive thumbnail slices in a displayed browsing buffer."
  (unless (display-images-p) (error "A graphical frame is required"))
  (let ((fixture (expand-file-name "screenshots/compose.png"))
        (chirp-show-avatars nil)
        (chirp-media-render-from-cache-only t))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (chirp-view-mode)
        (cl-letf (((symbol-function 'chirp-media-cached-file) (lambda (&rest _) fixture)))
          (let ((inhibit-read-only t))
            (chirp-render-insert-tweet
             '(:kind tweet :id "1" :author-handle "test" :text "Photo"
               :media ((:type "photo" :url "https://example.org/photo.png"))))))
        (goto-char (point-min))
        (redisplay t)
        (let (previous height (count 0))
          (dotimes (offset (buffer-size))
            (let* ((pos (1+ offset))
                   (slice (car-safe (get-text-property pos 'display))))
              (when (eq (car-safe slice) 'slice)
                (let ((xy (posn-x-y (posn-at-point pos))))
                  (unless (and xy (or (null previous)
                                      (and (= (car xy) (car previous))
                                           (= (cdr xy) (+ (cdr previous) height)))))
                    (error "Thumbnail shifted or has a seam at %S after %S" xy previous))
                  (setq previous xy height (nth 4 slice))
                  (cl-incf count)))))
          (unless (> count 1) (error "Expected multiple visible slices, found %d" count)))))))

(defun chirp-run-gui-smoke ()
  "Run the display check after mapping the frame and return its exit status."
  (condition-case err
      (progn
        (chirp-check-visible-slices)
        (let ((result (ert-run-test (ert-get-test 'chirp-thread-paginates-while-reading-filtered-replies))))
          (unless (ert-test-passed-p result) (error "Pagination failed: %S" result)))
        (kill-emacs 0))
    (error (princ (error-message-string err) #'external-debugging-output)
           (kill-emacs 1))))

;;; gui-smoke.el ends here
