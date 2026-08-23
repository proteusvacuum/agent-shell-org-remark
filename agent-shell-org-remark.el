;;; agent-shell-org-remark.el --- Agent-shell threads for org-remark  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 frener

;; Author: frener
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org "9.4") (org-remark "1.3.0") (agent-shell "0.73.1"))
;; Keywords: tools, convenience, outlines

;;; Commentary:

;; Bind an org-remark highlight to an independent, resumable agent-shell
;; session.  The marginal notes file defaults to
;; .agent-shell/org-remark.org at the repository root.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'org)
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'vc)
(require 'org-remark)
(require 'org-remark-global-tracking)
(require 'agent-shell)
(require 'agent-shell-org-remark-compat)

(defgroup agent-shell-org-remark nil
  "Agent-shell sessions attached to org-remark highlights."
  :group 'org-remark
  :group 'agent-shell
  :prefix "agent-shell-org-remark-")

(defcustom agent-shell-org-remark-notes-file ".agent-shell/org-remark.org"
  "Org file used for repository annotations.

A relative name is resolved from the version-control or project root.  An
absolute name is used as-is.  A function is called with no arguments and
must return an absolute file name, or nil to disable annotations for the
current buffer.  Nil leaves `org-remark-notes-file-name' unchanged."
  :type '(choice (const :tag "Use org-remark configuration" nil)
                 (file :tag "Repository-relative or absolute file")
                 (function :tag "Function returning an absolute file"))
  :safe (lambda (value) (or (null value) (stringp value)))
  :group 'agent-shell-org-remark)

(defcustom agent-shell-org-remark-context-lines 12
  "Number of source lines to include on each side of a selection."
  :type 'natnum
  :group 'agent-shell-org-remark)

(defcustom agent-shell-org-remark-seed-template
  (concat "This conversation is attached to a highlighted source selection.\n\n"
          "Repository-relative file: %s\nLines: %d-%d\n\n"
          "Selected text:\n```\n%s\n```\n\n"
          "Surrounding context:\n```\n%s\n```\n\n"
          "Treat the selection as the subject of this thread. "
          "Acknowledge the context briefly, then wait for my question.")
  "Format string used for the first message in a new session.

Arguments are relative file, starting line, ending line, selected text, and
surrounding context, in that order."
  :type 'string
  :group 'agent-shell-org-remark)

(defcustom agent-shell-org-remark-digest-prompt
  (concat
   "This is an automated maintenance request from the annotation UI.  "
   "The annotation thread means all earlier user and assistant messages in "
   "this current session, beginning with the highlighted source context.  "
   "Summarize those earlier messages in at most five concise bullets.  "
   "Capture conclusions, unresolved questions, code changes, and follow-up "
   "work.  Ignore earlier automated digest requests and their replies.  "
   "Do not search for a separate thread and do not ask for clarification.  "
   "If there has been no substantive discussion, return exactly: "
   "- No substantive discussion yet.  Otherwise, return only the bullets.")
  "Prompt submitted when updating an annotation digest."
  :type 'string
  :group 'agent-shell-org-remark)

(defcustom agent-shell-org-remark-digest-heading "Digest"
  "Heading used for generated thread digests."
  :type 'string
  :group 'agent-shell-org-remark)

(defvar agent-shell-org-remark-mode-map)
(defvar agent-shell-org-remark-command-map)

(defun agent-shell-org-remark--set-key-prefix (symbol value)
  "Set SYMBOL to key prefix VALUE and refresh the package keymap."
  (let ((old-value (and (boundp symbol) (default-value symbol))))
    (when (and old-value (boundp 'agent-shell-org-remark-mode-map))
      (define-key agent-shell-org-remark-mode-map old-value nil))
    (set-default symbol value)
    (when (boundp 'agent-shell-org-remark-mode-map)
      (define-key agent-shell-org-remark-mode-map value
                  agent-shell-org-remark-command-map))))

(defcustom agent-shell-org-remark-key-prefix (kbd "C-c C-a")
  "Prefix key for `agent-shell-org-remark-mode-map'."
  :type 'key-sequence
  :set #'agent-shell-org-remark--set-key-prefix
  :group 'agent-shell-org-remark)

(defcustom agent-shell-org-remark-auto-save-notes t
  "When non-nil, save the notes file after metadata or digest changes."
  :type 'boolean
  :group 'agent-shell-org-remark)

(defconst agent-shell-org-remark--property-config "AGENT_SHELL_CONFIG")
(defconst agent-shell-org-remark--property-session "AGENT_SHELL_SESSION")
(defconst agent-shell-org-remark--property-created "AGENT_SHELL_CREATED")
(defconst agent-shell-org-remark--property-last-opened "AGENT_SHELL_LAST_OPENED")
(defconst agent-shell-org-remark--property-generated "AGENT_SHELL_GENERATED")

(defvar agent-shell-org-remark--shells (make-hash-table :test #'equal)
  "Map annotation keys to live agent-shell buffers.")

(defvar-local agent-shell-org-remark--original-notes-value nil)
(defvar-local agent-shell-org-remark--original-notes-local-p nil)
(defvar-local agent-shell-org-remark--org-remark-was-active nil)
(defvar-local agent-shell-org-remark--anchor-key nil)
(defvar-local agent-shell-org-remark--ready nil)
(defvar-local agent-shell-org-remark--initialization-error nil)
(defvar-local agent-shell-org-remark--ready-callbacks nil)

(defun agent-shell-org-remark--project-root (&optional directory)
  "Return the VC or project root for DIRECTORY, or nil when outside both."
  (let ((default-directory
         (file-name-as-directory
          (expand-file-name
           (or directory
               (and buffer-file-name (file-name-directory buffer-file-name))
               default-directory)))))
    (when-let ((root (or (ignore-errors (vc-root-dir))
                         (when-let ((project (ignore-errors
                                               (project-current nil default-directory))))
                           (project-root project)))))
      (file-name-as-directory (expand-file-name root)))))

(defun agent-shell-org-remark-root (&optional directory)
  "Return the repository or project root for DIRECTORY.

Fall back to DIRECTORY, `default-directory', or the directory containing the
current buffer's file."
  (or (agent-shell-org-remark--project-root directory)
      (file-name-as-directory
       (expand-file-name
        (or directory
            (and buffer-file-name (file-name-directory buffer-file-name))
            default-directory)))))

(defun agent-shell-org-remark-resolve-notes-file ()
  "Return the absolute notes file for the current source buffer.

Return nil when `agent-shell-org-remark-notes-file' is relative and the
buffer is outside any VC repository or project: review threads are
repository-local, so no notes file or directory is created elsewhere."
  (when agent-shell-org-remark-notes-file
    (let ((file (cond
                 ((functionp agent-shell-org-remark-notes-file)
                  (funcall agent-shell-org-remark-notes-file))
                 ((file-name-absolute-p agent-shell-org-remark-notes-file)
                  agent-shell-org-remark-notes-file)
                 (t
                  (when-let ((root (agent-shell-org-remark--project-root)))
                    (expand-file-name agent-shell-org-remark-notes-file root))))))
      (when file
        (make-directory (file-name-directory file) t)
        file))))

(defun agent-shell-org-remark--configured-notes-file ()
  "Resolve notes according to package or native org-remark configuration."
  (or (agent-shell-org-remark-resolve-notes-file)
      (expand-file-name (org-remark-notes-get-file-name))))

(defun agent-shell-org-remark--timestamp ()
  "Return an ISO-like timestamp suitable for an Org property."
  (format-time-string "%Y-%m-%dT%H:%M:%S%z"))

(defun agent-shell-org-remark--annotation-key (notes-file id)
  "Return a stable in-process key for NOTES-FILE and annotation ID."
  (cons (expand-file-name notes-file) id))

(defun agent-shell-org-remark--heading-position (notes-buffer id)
  "Return the heading position for ID in NOTES-BUFFER."
  (with-current-buffer notes-buffer
    (org-with-wide-buffer
     (goto-char (point-min))
     (org-find-property org-remark-prop-id id))))

(defun agent-shell-org-remark--metadata (notes-file id)
  "Return agent-shell metadata for ID in NOTES-FILE."
  (let ((buffer (find-file-noselect notes-file)))
    (with-current-buffer buffer
      (org-with-wide-buffer
       (when-let ((position
                   (agent-shell-org-remark--heading-position buffer id)))
         (goto-char position)
         (list :config (org-entry-get nil agent-shell-org-remark--property-config)
               :session (org-entry-get nil agent-shell-org-remark--property-session)
               :created (org-entry-get nil agent-shell-org-remark--property-created)
               :last-opened
               (org-entry-get nil agent-shell-org-remark--property-last-opened)))))))

(defun agent-shell-org-remark--put-metadata (notes-file id properties)
  "Set PROPERTIES on annotation ID in NOTES-FILE.

PROPERTIES is a list of property-name/value cons cells."
  (let ((buffer (find-file-noselect notes-file)))
    (with-current-buffer buffer
      (org-with-wide-buffer
       (let ((position
              (agent-shell-org-remark--heading-position buffer id)))
         (unless position
           (error "Cannot find org-remark annotation %s" id))
         (goto-char position))
       (dolist (property properties)
         (if (cdr property)
             (org-entry-put nil (car property) (format "%s" (cdr property)))
           (org-entry-delete nil (car property))))
       (when agent-shell-org-remark-auto-save-notes
         (save-buffer))))))

(defun agent-shell-org-remark--resolved-configs ()
  "Return realized entries from public `agent-shell-agent-configs'."
  (mapcar (lambda (entry) (if (functionp entry) (funcall entry) entry))
          (if (functionp agent-shell-agent-configs)
              (funcall agent-shell-agent-configs)
            agent-shell-agent-configs)))

(defun agent-shell-org-remark--config-id (config)
  "Return CONFIG's identifier as a string."
  (when-let ((identifier (map-elt config :identifier)))
    (if (symbolp identifier) (symbol-name identifier) (format "%s" identifier))))

(defun agent-shell-org-remark--config-by-id (identifier)
  "Return the registered agent-shell configuration for IDENTIFIER."
  (seq-find
   (lambda (config)
     (equal identifier (agent-shell-org-remark--config-id config)))
   (agent-shell-org-remark--resolved-configs)))

(defun agent-shell-org-remark--new-config ()
  "Resolve the agent-shell configuration for a new annotation."
  (let ((preferred agent-shell-preferred-agent-config))
    (cond
     ((and (consp preferred) (eq (car preferred) 'preselect))
      (agent-shell-select-config :prompt "Agent for annotation: "))
     ((and (consp preferred) (eq (car preferred) 'auto))
      (or (agent-shell-org-remark--config-by-id (format "%s" (cdr preferred)))
          (user-error "Unknown preferred agent-shell config: %s" (cdr preferred))))
     ((symbolp preferred)
      (if preferred
          (or (agent-shell-org-remark--config-by-id (symbol-name preferred))
              (user-error "Unknown preferred agent-shell config: %s" preferred))
        (agent-shell-select-config :prompt "Agent for annotation: ")))
     ((and (listp preferred) (map-elt preferred :identifier)) preferred)
     (t (agent-shell-select-config :prompt "Agent for annotation: ")))))

(defun agent-shell-org-remark--selection-context (overlay root notes-file)
  "Build an annotation descriptor for OVERLAY under ROOT and NOTES-FILE."
  (let* ((beginning (overlay-start overlay))
         (end (overlay-end overlay))
         (id (overlay-get overlay 'org-remark-id))
         (file (or buffer-file-name
                   (user-error "Annotation source does not visit a file")))
         selected context line-start line-end)
    (save-restriction
      (widen)
      (setq selected (buffer-substring-no-properties beginning end)
            line-start (line-number-at-pos beginning t)
            line-end (line-number-at-pos (max beginning (1- end)) t))
      (save-excursion
        (goto-char beginning)
        (forward-line (- agent-shell-org-remark-context-lines))
        (let ((context-start (point)))
          (goto-char end)
          (forward-line (1+ agent-shell-org-remark-context-lines))
          (setq context
                (buffer-substring-no-properties context-start (point))))))
    (list :id id :notes-file notes-file :root root :file file
          :source-buffer (current-buffer)
          :relative-file (file-relative-name file root)
          :line-start line-start :line-end line-end
          :selected selected :context context)))

(defun agent-shell-org-remark--anchor-at-point ()
  "Return a descriptor for the org-remark highlight at point."
  (unless agent-shell-org-remark-mode
    (user-error "Agent-shell Org Remark mode is not enabled"))
  (let ((overlay (org-remark-find-dwim)))
    (unless overlay (user-error "No org-remark highlight at point"))
    (agent-shell-org-remark--selection-context
     overlay (agent-shell-org-remark-root)
     (agent-shell-org-remark--configured-notes-file))))

(defun org-remark-mark-agent-shell (beg end &optional id mode)
  "Create an agent-shell org-remark range anchor between BEG and END.

ID and MODE have the same meaning as in `org-remark-highlight-mark'.  This
function delegates its appearance to Org-remark's range-highlighter settings."
  (interactive (org-remark-beg-end nil))
  (let* ((overlay
          (org-remark-highlight-mark
           beg end id mode "agent-shell" nil
           '(CATEGORY "agent-shell")))
         (highlight-id (and (overlayp overlay)
                            (overlay-get overlay 'org-remark-id))))
    ;; Saving the notes file can synchronously reload source highlights,
    ;; replacing the overlay returned by `org-remark-highlight-mark'.
    (or (and (overlayp overlay) (overlay-buffer overlay) overlay)
        (and highlight-id
             (seq-find
              (lambda (candidate)
                (and (overlayp candidate)
                     (overlay-buffer candidate)
                     (equal (overlay-get candidate 'org-remark-id)
                            highlight-id)))
              org-remark-highlights)))))

(add-to-list 'org-remark-available-pens #'org-remark-mark-agent-shell)
(function-put #'org-remark-mark-agent-shell 'org-remark-type nil)

(defun agent-shell-org-remark--seed (anchor)
  "Return the initial context message for ANCHOR."
  (format agent-shell-org-remark-seed-template
          (plist-get anchor :relative-file)
          (plist-get anchor :line-start)
          (plist-get anchor :line-end)
          (plist-get anchor :selected)
          (plist-get anchor :context)))

(defun agent-shell-org-remark--forget-shell ()
  "Remove the current shell buffer from the annotation map."
  (when (and agent-shell-org-remark--anchor-key
             (eq (gethash agent-shell-org-remark--anchor-key
                          agent-shell-org-remark--shells)
                 (current-buffer)))
    (remhash agent-shell-org-remark--anchor-key
             agent-shell-org-remark--shells)))

(defun agent-shell-org-remark--mark-ready (shell-buffer)
  "Mark SHELL-BUFFER ready and run its queued callbacks."
  (when (buffer-live-p shell-buffer)
    (let (callbacks)
      (with-current-buffer shell-buffer
        (setq agent-shell-org-remark--ready t
              callbacks (nreverse agent-shell-org-remark--ready-callbacks)
              agent-shell-org-remark--ready-callbacks nil))
      (dolist (callback callbacks)
        (funcall callback shell-buffer)))))

(defun agent-shell-org-remark--mark-failed (shell-buffer message-text)
  "Mark SHELL-BUFFER failed and notify callbacks with MESSAGE-TEXT."
  (when (buffer-live-p shell-buffer)
    (let (callbacks)
      (with-current-buffer shell-buffer
        (setq agent-shell-org-remark--initialization-error message-text
              callbacks (nreverse agent-shell-org-remark--ready-callbacks)
              agent-shell-org-remark--ready-callbacks nil))
      (dolist (callback callbacks)
        (funcall callback nil)))))

(defun agent-shell-org-remark--when-ready (shell-buffer callback)
  "Run CALLBACK with SHELL-BUFFER when its session is ready."
  (cond
   ((buffer-local-value 'agent-shell-org-remark--ready shell-buffer)
    (funcall callback shell-buffer))
   ((buffer-local-value 'agent-shell-org-remark--initialization-error
                        shell-buffer)
    (funcall callback nil))
   (t
    (with-current-buffer shell-buffer
      (push callback agent-shell-org-remark--ready-callbacks)))))

(defun agent-shell-org-remark--unsubscribe (shell-buffer subscriptions)
  "Remove SUBSCRIPTIONS from SHELL-BUFFER."
  (when (buffer-live-p shell-buffer)
    (with-current-buffer shell-buffer
      (dolist (subscription subscriptions)
        (ignore-errors
          (agent-shell-unsubscribe :subscription subscription))))))

(defun agent-shell-org-remark--watch-initialization
    (shell-buffer anchor config-id resume-session)
  "Bind SHELL-BUFFER to ANCHOR after initialization.

CONFIG-ID identifies its agent.  RESUME-SESSION is the expected existing ID,
or nil for a new session."
  (let ((subscriptions nil)
        (finished nil))
    (cl-labels
        ((clean-up ()
           (agent-shell-org-remark--unsubscribe shell-buffer subscriptions))
         (fail (message-text)
           (unless finished
             (setq finished t)
             (clean-up)
             (when (buffer-live-p shell-buffer)
               (with-current-buffer shell-buffer
                 (agent-shell-org-remark--forget-shell)))
             (agent-shell-org-remark--mark-failed shell-buffer message-text)
             (message "agent-shell-org-remark: %s" message-text)))
         (finish (_event)
           (unless finished
             (condition-case err
                 (let ((session-id
                        (agent-shell-org-remark-compat-session-id shell-buffer)))
                   (unless session-id
                     (error "Agent-shell initialized without a session ID"))
                   (when (and resume-session
                              (not (equal resume-session session-id)))
                     (error "Expected session %s, agent resumed %s"
                            resume-session session-id))
                   (agent-shell-org-remark--put-metadata
                    (plist-get anchor :notes-file) (plist-get anchor :id)
                    (append
                     (unless resume-session
                       (list
                        (cons agent-shell-org-remark--property-config config-id)
                        (cons agent-shell-org-remark--property-session session-id)
                        (cons agent-shell-org-remark--property-created
                              (agent-shell-org-remark--timestamp))))
                     (list
                      (cons agent-shell-org-remark--property-last-opened
                            (agent-shell-org-remark--timestamp)))))
                   (unless resume-session
                     (agent-shell-insert
                      :text (agent-shell-org-remark--seed anchor)
                      :submit t :no-focus t :shell-buffer shell-buffer))
                   (setq finished t)
                   (clean-up)
                   (when-let ((source-buffer (plist-get anchor :source-buffer)))
                     (when (buffer-live-p source-buffer)
                       (with-current-buffer source-buffer
                         (dolist (overlay org-remark-highlights)
                           (overlay-put overlay
                                        'agent-shell-org-remark-checked nil))
                         (agent-shell-org-remark--decorate-overlays))))
                   (agent-shell-org-remark--mark-ready shell-buffer))
               (error (fail (error-message-string err))))))
         (on-error (event)
           (let ((data (map-elt event :data)))
             (fail (or (map-elt data :message) "agent-shell initialization failed")))))
      (push (agent-shell-subscribe-to
             :shell-buffer shell-buffer :event 'init-finished :on-event #'finish)
            subscriptions)
      (push (agent-shell-subscribe-to
             :shell-buffer shell-buffer :event 'error :on-event #'on-error)
            subscriptions)
      ;; Accommodate an implementation that completed synchronously.
      (when (ignore-errors
              (agent-shell-org-remark-compat-session-id shell-buffer))
        (finish nil)))))

(defun agent-shell-org-remark--open-anchor (anchor &optional callback display)
  "Open ANCHOR and call CALLBACK when ready.

When DISPLAY is non-nil, select the shell buffer.  Return the shell buffer."
  (let* ((notes-file (plist-get anchor :notes-file))
         (id (plist-get anchor :id))
         (key (agent-shell-org-remark--annotation-key notes-file id))
         (known (gethash key agent-shell-org-remark--shells)))
    (if (buffer-live-p known)
        (progn
          (when callback
            (agent-shell-org-remark--when-ready known callback))
          (when display
            (pop-to-buffer known agent-shell-display-action))
          known)
      (remhash key agent-shell-org-remark--shells)
      (let* ((metadata (agent-shell-org-remark--metadata notes-file id))
             (resume-session (plist-get metadata :session))
             (stored-config (plist-get metadata :config))
             (config (if resume-session
                         (or (and stored-config
                                  (agent-shell-org-remark--config-by-id
                                   stored-config))
                             (user-error "Unavailable agent-shell config: %s"
                                         stored-config))
                       (agent-shell-org-remark--new-config)))
             (config-id (or (agent-shell-org-remark--config-id config)
                            (user-error "Agent-shell config has no identifier")))
             (default-directory (plist-get anchor :root))
             (agent-shell-session-strategy
              (if resume-session agent-shell-session-strategy 'new))
             (shell-buffer
              (agent-shell-start :config config :session-id resume-session)))
        (puthash key shell-buffer agent-shell-org-remark--shells)
        (with-current-buffer shell-buffer
          (setq-local agent-shell-org-remark--anchor-key key)
          (setq-local agent-shell-org-remark--ready nil)
          (setq-local agent-shell-org-remark--initialization-error nil)
          (add-hook 'kill-buffer-hook
                    #'agent-shell-org-remark--forget-shell nil t))
        (when callback
          (agent-shell-org-remark--when-ready shell-buffer callback))
        (agent-shell-org-remark--watch-initialization
         shell-buffer anchor config-id resume-session)
        (when display
          (pop-to-buffer shell-buffer agent-shell-display-action))
        shell-buffer))))

;;;###autoload
(defun agent-shell-org-remark-open ()
  "Open, create, or resume the agent-shell session at point."
  (interactive)
  (agent-shell-org-remark--open-anchor
   (agent-shell-org-remark--anchor-at-point) nil t))

;;;###autoload
(defun agent-shell-org-remark-mark-and-open ()
  "Open the agent thread at point, or create its anchor and open it.

When point is not already on an org-remark highlight, mark the active region
or the word at point with `org-remark-mark-agent-shell'."
  (interactive)
  (if (org-remark-find-dwim)
      (agent-shell-org-remark-open)
    (pcase-let* ((`(,beginning ,end) (org-remark-beg-end nil))
                 (overlay
                  (org-remark-mark-agent-shell beginning end)))
      (unless (overlayp overlay)
        (user-error "Org-remark did not create an anchor"))
      (agent-shell-org-remark--open-anchor
       (agent-shell-org-remark--selection-context
        overlay (agent-shell-org-remark-root)
        (agent-shell-org-remark--configured-notes-file))
       nil t))))

;;;###autoload
(defun agent-shell-org-remark-change-mode ()
  "Choose an agent-shell session mode for the annotation at point."
  (interactive)
  (agent-shell-org-remark--open-anchor
   (agent-shell-org-remark--anchor-at-point)
   (lambda (shell-buffer)
     (if (not shell-buffer)
         (message "agent-shell-org-remark: session initialization failed")
       (run-at-time
        0 nil
        (lambda (buffer)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (call-interactively #'agent-shell-set-session-mode))))
        shell-buffer)))
   t))

(defun agent-shell-org-remark--generated-digest-position (notes-buffer id)
  "Return generated digest heading position for ID in NOTES-BUFFER."
  (with-current-buffer notes-buffer
    (org-with-wide-buffer
     (when-let ((anchor
                 (agent-shell-org-remark--heading-position notes-buffer id)))
       (goto-char anchor)
       (let ((anchor-level (org-outline-level)) found)
         (org-map-entries
          (lambda ()
            (when (and (= (org-outline-level) (1+ anchor-level))
                       (equal (org-entry-get
                               nil agent-shell-org-remark--property-generated)
                              "digest"))
              (setq found (point))))
          nil 'tree)
         found)))))

(defun agent-shell-org-remark--write-digest (notes-file id digest)
  "Replace the generated DIGEST for ID in NOTES-FILE."
  (let ((buffer (find-file-noselect notes-file)))
    (with-current-buffer buffer
      (org-with-wide-buffer
       (let ((anchor (agent-shell-org-remark--heading-position buffer id)))
         (unless anchor (error "Cannot find org-remark annotation %s" id))
         (if-let ((digest-position
                   (agent-shell-org-remark--generated-digest-position buffer id)))
             (progn
               (goto-char digest-position)
               (let ((body-start (progn (org-end-of-meta-data t) (point)))
                     (body-end (progn (org-end-of-subtree t t) (point))))
                 (delete-region body-start body-end)
                 (goto-char body-start)
                 (insert "\n" (string-trim digest) "\n")))
           (goto-char anchor)
           (let ((level (1+ (org-outline-level))))
             (org-end-of-subtree t t)
             (unless (bolp) (insert "\n"))
             (insert (make-string level ?*) " "
                     agent-shell-org-remark-digest-heading "\n")
             (org-entry-put nil agent-shell-org-remark--property-generated
                            "digest")
             (org-end-of-meta-data t)
             (insert "\n" (string-trim digest) "\n")))
         (when agent-shell-org-remark-auto-save-notes
           (save-buffer)))))))

(defun agent-shell-org-remark--digest-anchor (anchor done)
  "Update ANCHOR's digest, then call DONE with success and a message."
  (let* ((metadata
          (agent-shell-org-remark--metadata
           (plist-get anchor :notes-file) (plist-get anchor :id)))
         (session (plist-get metadata :session)))
    (if (not session)
        (funcall done nil "Annotation has no agent-shell session; open it first")
      (agent-shell-org-remark--open-anchor
       anchor
       (lambda (shell-buffer)
         (if (not shell-buffer)
             (funcall done nil "Session initialization failed")
           (let ((chunks nil) (subscriptions nil) (finished nil)
                 (submitted nil))
           (cl-labels
               ((clean-up ()
                  (agent-shell-org-remark--unsubscribe
                   shell-buffer subscriptions))
                (complete (success message-text)
                  (unless finished
                    (setq finished t)
                    (clean-up)
                    (funcall done success message-text)))
                (on-chunk (event)
                  (when submitted
                    (when-let ((text
                                (map-nested-elt event '(:data :text-chunk))))
                      (push text chunks))))
                (on-submitted (event)
                  (when (equal (map-nested-elt event '(:data :prompt))
                               agent-shell-org-remark-digest-prompt)
                    (setq submitted t)))
                (on-complete (_event)
                  (when submitted
                    (condition-case err
                        (let ((digest (string-trim (apply #'concat
                                                          (nreverse chunks)))))
                          (if (string-empty-p digest)
                              (complete nil "Agent returned an empty digest")
                            (agent-shell-org-remark--write-digest
                             (plist-get anchor :notes-file)
                             (plist-get anchor :id) digest)
                            (complete t "Digest updated")))
                      (error (complete nil (error-message-string err))))))
                (on-error (event)
                  (complete
                   nil (or (map-nested-elt event '(:data :message))
                           "Agent failed while generating digest"))))
             (push (agent-shell-subscribe-to
                    :shell-buffer shell-buffer :event 'input-submitted
                    :on-event #'on-submitted)
                   subscriptions)
             (push (agent-shell-subscribe-to
                    :shell-buffer shell-buffer :event 'agent-message-chunk
                    :on-event #'on-chunk)
                   subscriptions)
             (push (agent-shell-subscribe-to
                    :shell-buffer shell-buffer :event 'turn-complete
                    :on-event #'on-complete)
                   subscriptions)
             (push (agent-shell-subscribe-to
                    :shell-buffer shell-buffer :event 'error
                    :on-event #'on-error)
                   subscriptions)
             (condition-case err
                 (agent-shell-insert
                  :text agent-shell-org-remark-digest-prompt
                  :submit t :no-focus t :shell-buffer shell-buffer)
               (error (complete nil (error-message-string err))))))))))))

;;;###autoload
(defun agent-shell-org-remark-digest ()
  "Update the generated digest for the annotation at point."
  (interactive)
  (agent-shell-org-remark--digest-anchor
   (agent-shell-org-remark--anchor-at-point)
   (lambda (success message-text)
     (if success
         (progn
           (agent-shell-org-remark--decorate-overlays)
           (message "agent-shell-org-remark: %s" message-text))
       (message "agent-shell-org-remark: %s" message-text)))))

(defun agent-shell-org-remark--git-ignored-p (file root)
  "Return non-nil when Git reports FILE ignored below ROOT."
  (and (executable-find "git")
       (file-directory-p (expand-file-name ".git" root))
       (let ((default-directory root))
         (zerop (process-file "git" nil nil nil
                              "check-ignore" "-q" "--"
                              (file-relative-name file root))))))

(defun agent-shell-org-remark--bound-ids (notes-file)
  "Return IDs with agent-shell sessions in NOTES-FILE."
  (let ((buffer (find-file-noselect notes-file)) ids)
    (with-current-buffer buffer
      (org-with-wide-buffer
       (org-map-entries
        (lambda ()
          (when (and (org-entry-get nil agent-shell-org-remark--property-session)
                     (org-entry-get nil org-remark-prop-id))
            (push (org-entry-get nil org-remark-prop-id) ids)))
        nil 'file)))
    (nreverse (delete-dups ids))))

;;;###autoload
(defun agent-shell-org-remark-digest-all ()
  "Update all agent-bound digests in the current repository notes file."
  (interactive)
  (let* ((notes-file (agent-shell-org-remark--configured-notes-file))
         (root (agent-shell-org-remark-root))
         (ids (agent-shell-org-remark--bound-ids notes-file))
         (total (length ids))
         (updated 0)
         (failed 0))
    (if (null ids)
        (message "agent-shell-org-remark: no bound annotations")
      (cl-labels
          ((next ()
             (if-let ((id (pop ids)))
                 (agent-shell-org-remark--digest-anchor
                  (list :id id :notes-file notes-file :root root)
                  (lambda (success _message)
                    (if success (cl-incf updated) (cl-incf failed))
                    (next)))
               (agent-shell-org-remark--decorate-overlays)
               (message
                "agent-shell-org-remark: updated %d/%d digest%s%s"
                updated total (if (= total 1) "" "s")
                (if (> failed 0) (format "; %d failed" failed) "")))))
        (next)))))

(defvar agent-shell-org-remark--overlay-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'agent-shell-org-remark-open)
    map)
  "Keymap added to bound org-remark highlights.")

(defun agent-shell-org-remark--remove-decoration (overlay)
  "Remove this package's interaction map from OVERLAY."
  (when (overlay-get overlay 'agent-shell-org-remark-decorated)
    (overlay-put overlay 'local-map
                 (overlay-get overlay
                              'agent-shell-org-remark-original-local-map)))
  (overlay-put overlay 'agent-shell-org-remark-decorated nil))

(defun agent-shell-org-remark--decorate-overlay (overlay notes-file)
  "Decorate OVERLAY when it is bound in NOTES-FILE."
  (let* ((id (overlay-get overlay 'org-remark-id))
         (metadata (and id (agent-shell-org-remark--metadata notes-file id))))
    (agent-shell-org-remark--remove-decoration overlay)
    (when (plist-get metadata :session)
      (overlay-put overlay 'agent-shell-org-remark-original-local-map
                   (overlay-get overlay 'local-map))
      (overlay-put
       overlay 'local-map
       (make-composed-keymap
        (delq nil (list agent-shell-org-remark--overlay-map
                        (overlay-get overlay 'local-map)))))
      (overlay-put overlay 'agent-shell-org-remark-decorated t))
    (overlay-put overlay 'agent-shell-org-remark-checked t)))

(defun agent-shell-org-remark--decorate-overlays (&optional overlays notes-buffer)
  "Decorate bound OVERLAYS using NOTES-BUFFER.

With no arguments, inspect all org-remark highlights in the current buffer."
  (when agent-shell-org-remark-mode
    (let ((notes-file
           (if (buffer-live-p notes-buffer)
               (buffer-file-name notes-buffer)
             (agent-shell-org-remark--configured-notes-file))))
      (dolist (overlay (or overlays org-remark-highlights))
        (when (overlayp overlay)
          (agent-shell-org-remark--decorate-overlay overlay notes-file))))))

(defun agent-shell-org-remark--post-command-decorate ()
  "Update decorations after commands."
  (when (seq-some
         (lambda (overlay)
           (not (overlay-get overlay 'agent-shell-org-remark-checked)))
         org-remark-highlights)
    (agent-shell-org-remark--decorate-overlays)))

(defun agent-shell-org-remark--clear-decorations ()
  "Clear package decorations in the current source buffer."
  (dolist (overlay org-remark-highlights)
    (when (overlayp overlay)
      (agent-shell-org-remark--remove-decoration overlay))))

;;;###autoload
(defun agent-shell-org-remark-doctor ()
  "Display package, repository, notes, and agent configuration diagnostics."
  (interactive)
  (let ((root (agent-shell-org-remark-root))
        (notes (ignore-errors
                 (agent-shell-org-remark--configured-notes-file)))
        (version (agent-shell-org-remark-compat-version))
        (compatible (agent-shell-org-remark-compat-supported-p))
        (configs (condition-case err
                     (agent-shell-org-remark--resolved-configs)
                   (error (list (format "ERROR: %s"
                                        (error-message-string err)))))))
    (with-help-window "*agent-shell-org-remark doctor*"
      (princ "agent-shell-org-remark doctor\n\n")
      (princ (format "Emacs:          %s\n" emacs-version))
      (princ (format "agent-shell:    %s (%s)\n"
                     (or version "unknown")
                     (if compatible "compatible" "unsupported")))
      (princ (format "Repository root: %s\n" root))
      (princ (format "Notes file:      %s\n" (or notes "org-remark default")))
      (princ (format "Notes ignored:   %s\n"
                     (if (and notes
                              (ignore-errors
                                (agent-shell-org-remark--git-ignored-p
                                 notes root)))
                         "yes" "no or not under VC")))
      (princ "\nRegistered agent-shell configurations:\n")
      (dolist (config configs)
        (princ
         (format "  %s\n"
                 (if (stringp config) config
                   (or (agent-shell-org-remark--config-id config)
                       "<missing identifier>"))))))))

(defvar agent-shell-org-remark-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'agent-shell-org-remark-mark-and-open)
    (define-key map (kbd "o") #'agent-shell-org-remark-open)
    (define-key map (kbd "m") #'agent-shell-org-remark-change-mode)
    (define-key map (kbd "d") #'agent-shell-org-remark-digest)
    (define-key map (kbd "D") #'agent-shell-org-remark-digest-all)
    (define-key map (kbd "n") #'org-remark-next)
    (define-key map (kbd "p") #'org-remark-prev)
    (define-key map (kbd "?") #'agent-shell-org-remark-doctor)
    map)
  "Commands available below `agent-shell-org-remark-key-prefix'.")

(defvar agent-shell-org-remark-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map agent-shell-org-remark-key-prefix
                agent-shell-org-remark-command-map)
    map)
  "Keymap for `agent-shell-org-remark-mode'.")

;;;###autoload
(define-minor-mode agent-shell-org-remark-mode
  "Attach agent-shell sessions to org-remark highlights in this buffer."
  :lighter " AS-Remark"
  :keymap agent-shell-org-remark-mode-map
  :group 'agent-shell-org-remark
  (if agent-shell-org-remark-mode
      (progn
        (unless buffer-file-name
          (setq agent-shell-org-remark-mode nil)
          (user-error "This mode requires a file-visiting source buffer"))
        (when (equal (file-truename buffer-file-name)
                     (file-truename
                      (or (agent-shell-org-remark-resolve-notes-file)
                          (expand-file-name
                           (org-remark-notes-get-file-name)))))
          (setq agent-shell-org-remark-mode nil)
          (user-error "The configured notes file cannot annotate itself"))
        (setq agent-shell-org-remark--original-notes-local-p
              (local-variable-p 'org-remark-notes-file-name)
              agent-shell-org-remark--original-notes-value
              org-remark-notes-file-name
              agent-shell-org-remark--org-remark-was-active org-remark-mode)
        (when org-remark-mode (org-remark-mode -1))
        (when agent-shell-org-remark-notes-file
          (setq-local org-remark-notes-file-name
                      #'agent-shell-org-remark-resolve-notes-file))
        (add-hook 'org-remark-highlights-after-load-functions
                  #'agent-shell-org-remark--decorate-overlays nil t)
        (add-hook 'post-command-hook
                  #'agent-shell-org-remark--post-command-decorate nil t)
        (org-remark-mode 1)
        (agent-shell-org-remark--decorate-overlays))
    (remove-hook 'org-remark-highlights-after-load-functions
                 #'agent-shell-org-remark--decorate-overlays t)
    (remove-hook 'post-command-hook
                 #'agent-shell-org-remark--post-command-decorate t)
    (agent-shell-org-remark--clear-decorations)
    (when org-remark-mode (org-remark-mode -1))
    (if agent-shell-org-remark--original-notes-local-p
        (setq-local org-remark-notes-file-name
                    agent-shell-org-remark--original-notes-value)
      (kill-local-variable 'org-remark-notes-file-name))
    (when agent-shell-org-remark--org-remark-was-active
      (org-remark-mode 1))))

(defun agent-shell-org-remark--turn-on ()
  "Enable `agent-shell-org-remark-mode' in suitable file buffers.
When a relative notes file is configured but the buffer is outside any
repository or project, the mode stays off."
  (when (and buffer-file-name
             (not (minibufferp)))
    (let ((notes (and agent-shell-org-remark-notes-file
                      (agent-shell-org-remark-resolve-notes-file))))
      (when (and (or (null agent-shell-org-remark-notes-file) notes)
                 (not (and notes
                           (equal (file-truename buffer-file-name)
                                  (file-truename notes)))))
        (agent-shell-org-remark-mode 1)))))

;;;###autoload
(define-globalized-minor-mode agent-shell-org-remark-global-mode
  agent-shell-org-remark-mode agent-shell-org-remark--turn-on
  :group 'agent-shell-org-remark)

(provide 'agent-shell-org-remark)
;;; agent-shell-org-remark.el ends here
