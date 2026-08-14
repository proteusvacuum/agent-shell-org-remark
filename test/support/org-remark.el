;;; org-remark.el --- Test double for org-remark  -*- lexical-binding: t; -*-

(require 'org)

(defconst org-remark-prop-id "org-remark-id")
(defvar org-remark-notes-file-name "marginalia.org")
(defvar org-remark-highlights-after-load-functions nil)
(defvar org-remark-highlights-toggle-show-functions nil)
(defvar org-remark-available-pens nil)
(defvar-local org-remark-highlights nil)

(define-minor-mode org-remark-mode
  "Test org-remark mode."
  :lighter " Remark-Test"
  (unless org-remark-mode
    (mapc #'delete-overlay org-remark-highlights)
    (setq org-remark-highlights nil)))

(defun org-remark-notes-get-file-name ()
  (if (functionp org-remark-notes-file-name)
      (funcall org-remark-notes-file-name)
    (if buffer-file-name
        org-remark-notes-file-name
      (expand-file-name org-remark-notes-file-name user-emacs-directory))))

(defun org-remark-find-dwim (&optional point)
  (seq-find (lambda (overlay)
              (and (overlay-buffer overlay)
                   (<= (overlay-start overlay) (or point (point)))
                   (>= (overlay-end overlay) (or point (point)))))
            org-remark-highlights))

(defun org-remark-beg-end (type)
  (if (eq type 'line)
      (list (line-beginning-position) (line-beginning-position))
    (if (use-region-p)
        (list (region-beginning) (region-end))
      (let ((bounds (bounds-of-thing-at-point 'word)))
        (unless bounds (user-error "No region or word at point"))
        (list (car bounds) (cdr bounds))))))

(defun org-remark-highlight-mark
    (beginning end &optional id mode label face properties)
  (ignore mode)
  (let* ((type (plist-get properties 'org-remark-type))
         (overlay (make-overlay beginning end)))
    (overlay-put overlay 'org-remark-id (or id "note-1"))
    (overlay-put overlay 'org-remark-label label)
    (overlay-put overlay 'org-remark-type type)
    (overlay-put overlay 'face
                 (or face (if (eq type 'line)
                              'org-remark-line-highlighter
                            'org-remark-highlighter)))
    (push overlay org-remark-highlights)
    overlay))

(defun org-remark-next () (interactive))
(defun org-remark-prev () (interactive))

(provide 'org-remark)
(provide 'org-remark-global-tracking)
(provide 'org-remark-line)
;;; org-remark.el ends here
