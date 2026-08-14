;;; agent-shell-org-remark-test.el --- Tests  -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'agent-shell-org-remark)

(defmacro agent-shell-org-remark-test--with-project (&rest body)
  "Run BODY in an isolated temporary source project."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "as-org-remark-" t))
          (source-directory (expand-file-name "src/deep" root))
          (source-file (expand-file-name "example.el" source-directory))
          (notes-file (expand-file-name ".agent-shell/org-remark.org" root))
          (agent-shell-org-remark-notes-file ".agent-shell/org-remark.org")
          (agent-shell-test-session-id "new-session")
          (agent-shell-test-insertions nil)
          (agent-shell-test-response nil)
          (agent-shell-test-error nil)
          (agent-shell-test-start-count 0)
          (agent-shell-org-remark--shells (make-hash-table :test #'equal)))
     (make-directory source-directory t)
     (with-temp-file source-file
       (insert "one\ntwo selected\nthree\nfour\n"))
     (make-directory (file-name-directory notes-file) t)
     (with-temp-file notes-file
       (insert "* example.el\n"
               ":PROPERTIES:\n:org-remark-file: ../src/deep/example.el\n:END:\n"
               "** two selected\n"
               ":PROPERTIES:\n:org-remark-id: note-1\n"
               ":org-remark-beg: 5\n:org-remark-end: 17\n:END:\n"))
     (cl-letf (((symbol-function 'vc-root-dir) (lambda () root))
               ((symbol-function 'project-current) (lambda (&rest _) nil)))
       (unwind-protect
           (progn ,@body)
         (dolist (buffer (buffer-list))
           (when (or (string-prefix-p "*agent-shell-test*" (buffer-name buffer))
                     (and (buffer-file-name buffer)
                          (string-prefix-p root (buffer-file-name buffer))))
             (set-buffer-modified-p nil)
             (kill-buffer buffer)))
         (delete-directory root t)))))

(defun agent-shell-org-remark-test--source-buffer (source-file)
  "Return SOURCE-FILE buffer with a test highlight."
  (let ((buffer (find-file-noselect source-file)))
    (with-current-buffer buffer
      (goto-char (point-min))
      (forward-line 1)
      (let ((overlay (make-overlay (line-beginning-position)
                                   (line-end-position))))
        (overlay-put overlay 'org-remark-id "note-1")
        (overlay-put overlay 'face 'org-remark-highlighter)
        (setq org-remark-highlights (list overlay)))
      (setq agent-shell-org-remark-mode t)
      (setq-local org-remark-notes-file-name
                  #'agent-shell-org-remark-resolve-notes-file))
    buffer))

(ert-deftest agent-shell-org-remark-resolves-repository-notes-file ()
  (agent-shell-org-remark-test--with-project
    (let ((default-directory source-directory))
      (should (equal (agent-shell-org-remark-resolve-notes-file) notes-file))
      (should (file-directory-p (file-name-directory notes-file))))))

(ert-deftest agent-shell-org-remark-allows-absolute-notes-file ()
  (agent-shell-org-remark-test--with-project
    (let ((agent-shell-org-remark-notes-file
           (expand-file-name "elsewhere/notes.org" root))
          (default-directory source-directory))
      (should
       (equal (agent-shell-org-remark-resolve-notes-file)
              (expand-file-name "elsewhere/notes.org" root))))))

(ert-deftest agent-shell-org-remark-nil-preserves-native-location ()
  (agent-shell-org-remark-test--with-project
    (let ((agent-shell-org-remark-notes-file nil)
          (org-remark-notes-file-name "native.org")
          (default-directory source-directory)
          (buffer-file-name source-file))
      (should (equal (agent-shell-org-remark--configured-notes-file)
                     (expand-file-name "native.org" source-directory))))))

(ert-deftest agent-shell-org-remark-persists-minimal-metadata ()
  (agent-shell-org-remark-test--with-project
    (agent-shell-org-remark--put-metadata
     notes-file "note-1"
     '(("AGENT_SHELL_CONFIG" . "fake-agent")
       ("AGENT_SHELL_SESSION" . "abc")))
    (let ((metadata (agent-shell-org-remark--metadata notes-file "note-1")))
      (should (equal (plist-get metadata :config) "fake-agent"))
      (should (equal (plist-get metadata :session) "abc")))
    (with-temp-buffer
      (insert-file-contents notes-file)
      (should-not (search-forward "AGENT_BACKEND" nil t)))))

(ert-deftest agent-shell-org-remark-creates-and-seeds-session-once ()
  (agent-shell-org-remark-test--with-project
    (let ((buffer (agent-shell-org-remark-test--source-buffer source-file)))
      (with-current-buffer buffer
        (goto-char (point-min))
        (forward-line 1)
        (agent-shell-org-remark-open))
      ;; A second open from the source must reuse the live shell and never seed.
      (with-current-buffer buffer
        (goto-char (point-min))
        (forward-line 1)
        (agent-shell-org-remark-open))
      (should (= agent-shell-test-start-count 1))
      (should (= (length agent-shell-test-insertions) 1))
      (should (string-match-p "src/deep/example.el"
                              (car agent-shell-test-insertions)))
      (should (string-match-p "two selected"
                              (car agent-shell-test-insertions)))
      (with-current-buffer buffer
        (let ((overlay (car org-remark-highlights)))
          (should (eq (overlay-get overlay 'face) 'org-remark-highlighter))))
      (let ((metadata (agent-shell-org-remark--metadata notes-file "note-1")))
        (should (equal (plist-get metadata :config) "fake-agent"))
        (should (equal (plist-get metadata :session) "new-session"))))))

(ert-deftest agent-shell-org-remark-respects-agent-shell-display-action ()
  (agent-shell-org-remark-test--with-project
    (let ((buffer (agent-shell-org-remark-test--source-buffer source-file))
          (agent-shell-display-action
           '((display-buffer-in-side-window)
             (side . right)
             (window-width . 0.4)))
          displayed-action)
      (cl-letf (((symbol-function 'pop-to-buffer)
                 (lambda (_buffer &optional action _norecord)
                   (setq displayed-action action))))
        (with-current-buffer buffer
          (goto-char (point-min))
          (forward-line 1)
          (agent-shell-org-remark-open)))
      (should (equal displayed-action agent-shell-display-action)))))

(ert-deftest agent-shell-org-remark-one-shot-marks-and-opens ()
  (agent-shell-org-remark-test--with-project
    (let ((buffer (find-file-noselect source-file)))
      (with-current-buffer buffer
        (setq agent-shell-org-remark-mode t)
        (setq-local org-remark-notes-file-name
                    #'agent-shell-org-remark-resolve-notes-file)
        (goto-char (point-min))
        (forward-line 1)
        (set-mark (line-beginning-position))
        (goto-char (line-end-position))
        (activate-mark)
        (agent-shell-org-remark-mark-and-open))
      (with-current-buffer buffer
        (should (= (length org-remark-highlights) 1))
        (let ((overlay (car org-remark-highlights)))
          (should (eq (overlay-get overlay 'face)
                      'org-remark-highlighter))
          (should-not (overlay-get overlay 'org-remark-type))
          (should (equal (buffer-substring-no-properties
                          (overlay-start overlay) (overlay-end overlay))
                         "two selected"))))
      (should (= agent-shell-test-start-count 1))
      (should (= (length agent-shell-test-insertions) 1))
      (should (string-match-p "two selected"
                              (car agent-shell-test-insertions)))
      (should (equal
               (plist-get (agent-shell-org-remark--metadata notes-file "note-1")
                          :config)
               "fake-agent")))))

(ert-deftest agent-shell-org-remark-pen-follows-org-remark-reload ()
  (with-temp-buffer
    (insert "line to annotate\n")
    (let (org-remark-highlights)
      (cl-letf (((symbol-function 'org-remark-highlight-mark)
                 (lambda (beginning end &optional _id _mode _label _face
                                    _properties)
                   (let ((stale (make-overlay beginning end))
                         (live (make-overlay beginning end)))
                     (overlay-put stale 'org-remark-id "reloaded-id")
                     (overlay-put live 'org-remark-id "reloaded-id")
                     (setq org-remark-highlights (list live))
                     (delete-overlay stale)
                     stale))))
        (let ((overlay (org-remark-mark-agent-shell (point-min) (point-min))))
          (should (overlay-buffer overlay))
          (should (eq overlay (car org-remark-highlights))))))))

(ert-deftest agent-shell-org-remark-resumes-without-reseeding ()
  (agent-shell-org-remark-test--with-project
    (agent-shell-org-remark--put-metadata
     notes-file "note-1"
     '(("AGENT_SHELL_CONFIG" . "fake-agent")
       ("AGENT_SHELL_SESSION" . "saved-session")))
    (let ((agent-shell-test-session-id nil)
          (buffer (agent-shell-org-remark-test--source-buffer source-file)))
      (with-current-buffer buffer
        (goto-char (point-min))
        (forward-line 1)
        (agent-shell-org-remark-open))
      (should (= agent-shell-test-start-count 1))
      (should-not agent-shell-test-insertions)
      (should (equal
               (plist-get (agent-shell-org-remark--metadata notes-file "note-1")
                          :session)
               "saved-session")))))

(ert-deftest agent-shell-org-remark-rejects-resume-id-mismatch ()
  (agent-shell-org-remark-test--with-project
    (agent-shell-org-remark--put-metadata
     notes-file "note-1"
     '(("AGENT_SHELL_CONFIG" . "fake-agent")
       ("AGENT_SHELL_SESSION" . "saved-session")))
    (let ((agent-shell-test-session-id "wrong-session")
          (buffer (agent-shell-org-remark-test--source-buffer source-file)))
      (with-current-buffer buffer
        (goto-char (point-min))
        (forward-line 1)
        (agent-shell-org-remark-open))
      (should-not agent-shell-test-insertions)
      (should (equal
               (plist-get (agent-shell-org-remark--metadata notes-file "note-1")
                          :session)
               "saved-session"))
      (should (= (hash-table-count agent-shell-org-remark--shells) 0)))))

(ert-deftest agent-shell-org-remark-initialization-failure-unblocks-callback ()
  (agent-shell-org-remark-test--with-project
    (let* ((agent-shell-test-session-id nil)
           (result 'pending)
           (shell
            (agent-shell-org-remark--open-anchor
             (list :id "note-1" :notes-file notes-file :root root
                   :relative-file "src/deep/example.el"
                   :line-start 2 :line-end 2
                   :selected "two selected" :context "two selected")
             (lambda (buffer) (setq result buffer)))))
      (should (eq result 'pending))
      (agent-shell-test-emit
       shell 'error '((:message . "authentication failed")))
      (should (eq result nil))
      (should (= (hash-table-count agent-shell-org-remark--shells) 0)))))

(ert-deftest agent-shell-org-remark-streams-digest-atomically ()
  (agent-shell-org-remark-test--with-project
    (agent-shell-org-remark--put-metadata
     notes-file "note-1"
     '(("AGENT_SHELL_CONFIG" . "fake-agent")
       ("AGENT_SHELL_SESSION" . "saved-session")))
    (let ((agent-shell-test-session-id nil)
          (agent-shell-test-response '("- First" " conclusion\n- Next step"))
          result)
      (agent-shell-org-remark--digest-anchor
       (list :id "note-1" :notes-file notes-file :root root)
       (lambda (success message) (setq result (list success message))))
      (should (car result))
      (with-temp-buffer
        (insert-file-contents notes-file)
        (should (search-forward ":AGENT_SHELL_GENERATED: digest" nil t))
        (should (search-forward "- First conclusion" nil t))
        (should (search-forward "- Next step" nil t))))))

(ert-deftest agent-shell-org-remark-failed-digest-preserves-old-value ()
  (agent-shell-org-remark-test--with-project
    (agent-shell-org-remark--put-metadata
     notes-file "note-1"
     '(("AGENT_SHELL_CONFIG" . "fake-agent")
       ("AGENT_SHELL_SESSION" . "saved-session")))
    (agent-shell-org-remark--write-digest notes-file "note-1" "- Old digest")
    (let ((agent-shell-test-session-id nil)
          (agent-shell-test-error "network failed") result)
      (agent-shell-org-remark--digest-anchor
       (list :id "note-1" :notes-file notes-file :root root)
       (lambda (success message) (setq result (list success message))))
      (should-not (car result))
      (with-temp-buffer
        (insert-file-contents notes-file)
        (should (search-forward "- Old digest" nil t))))))

(ert-deftest agent-shell-org-remark-digest-prompt-identifies-session-thread ()
  (should (string-match-p "earlier user and assistant messages"
                          agent-shell-org-remark-digest-prompt))
  (should (string-match-p "Ignore earlier automated digest requests"
                          agent-shell-org-remark-digest-prompt))
  (should (string-match-p "do not ask for clarification"
                          agent-shell-org-remark-digest-prompt)))

(ert-deftest agent-shell-org-remark-digest-all-processes-each-binding ()
  (agent-shell-org-remark-test--with-project
    (let ((buffer (find-file-noselect notes-file)))
      (with-current-buffer buffer
        (goto-char (point-max))
        (insert "** another selection\n"
                ":PROPERTIES:\n:org-remark-id: note-2\n:END:\n")
        (save-buffer)))
    (dolist (id '("note-1" "note-2"))
      (agent-shell-org-remark--put-metadata
       notes-file id
       '(("AGENT_SHELL_CONFIG" . "fake-agent")
         ("AGENT_SHELL_SESSION" . "saved-session"))))
    (let ((agent-shell-test-session-id nil)
          (agent-shell-test-response '("- Shared result"))
          (source-buffer
           (agent-shell-org-remark-test--source-buffer source-file)))
      (with-current-buffer source-buffer
        (agent-shell-org-remark-digest-all))
      (with-temp-buffer
        (insert-file-contents notes-file)
        (goto-char (point-min))
        (let ((count 0))
          (while (search-forward ":AGENT_SHELL_GENERATED: digest" nil t)
            (cl-incf count))
          (should (= count 2)))))))

(ert-deftest agent-shell-org-remark-mode-keeps-global-notes-config ()
  (agent-shell-org-remark-test--with-project
    (let ((org-remark-notes-file-name "global-notes.org")
          (buffer (find-file-noselect source-file)))
      (with-current-buffer buffer
        (agent-shell-org-remark-mode 1)
        (should (local-variable-p 'org-remark-notes-file-name))
        (should (eq org-remark-notes-file-name
                    #'agent-shell-org-remark-resolve-notes-file))
        (agent-shell-org-remark-mode -1)
        (should-not (local-variable-p 'org-remark-notes-file-name)))
      (should (equal org-remark-notes-file-name "global-notes.org")))))

(ert-deftest agent-shell-org-remark-compat-rejects-old-version ()
  (let ((agent-shell--version "0.1.0"))
    (should-not (agent-shell-org-remark-compat-supported-p))))

(provide 'agent-shell-org-remark-test)
;;; agent-shell-org-remark-test.el ends here
