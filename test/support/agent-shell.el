;;; agent-shell.el --- Test double for agent-shell  -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'map)

(defconst agent-shell--version "0.73.1")
(defvar agent-shell-agent-configs '(((:identifier . fake-agent))))
(defvar agent-shell-preferred-agent-config 'fake-agent)
(defvar agent-shell-session-strategy 'prompt)
(defvar agent-shell-display-action '(display-buffer-same-window))
(defvar agent-shell-test-session-id "new-session")
(defvar agent-shell-test-insertions nil)
(defvar agent-shell-test-response nil)
(defvar agent-shell-test-error nil)
(defvar agent-shell-test-start-count 0)
(defvar agent-shell-test-subscription-counter 0)
(defvar-local agent-shell--state nil)

(define-derived-mode agent-shell-mode fundamental-mode "Agent-Shell-Test")

(cl-defun agent-shell-start (&key config session-id outgoing-request-decorator)
  (ignore outgoing-request-decorator)
  (cl-incf agent-shell-test-start-count)
  (let ((buffer (generate-new-buffer "*agent-shell-test*")))
    (with-current-buffer buffer
      (agent-shell-mode)
      (setq agent-shell--state
            `((:session . ((:id . ,(or agent-shell-test-session-id session-id))))
              (:agent-config . ,config)
              (:event-subscriptions . nil))))
    buffer))

(cl-defun agent-shell-select-config (&key prompt)
  (ignore prompt)
  (let ((entry (car agent-shell-agent-configs)))
    (if (functionp entry) (funcall entry) entry)))

(cl-defun agent-shell-subscribe-to (&key shell-buffer event on-event)
  (let ((token (cl-incf agent-shell-test-subscription-counter)))
    (with-current-buffer shell-buffer
      (push `((:token . ,token) (:event . ,event) (:on-event . ,on-event))
            (map-elt agent-shell--state :event-subscriptions)))
    token))

(cl-defun agent-shell-unsubscribe (&key subscription)
  (map-put! agent-shell--state :event-subscriptions
            (seq-remove
             (lambda (entry) (equal subscription (map-elt entry :token)))
             (map-elt agent-shell--state :event-subscriptions))))

(defun agent-shell-test-emit (buffer event &optional data)
  (with-current-buffer buffer
    (dolist (subscription
             (copy-sequence (map-elt agent-shell--state :event-subscriptions)))
      (when (or (null (map-elt subscription :event))
                (eq event (map-elt subscription :event)))
        (funcall (map-elt subscription :on-event)
                 `((:event . ,event) (:data . ,data)))))))

(cl-defun agent-shell-insert (&key text submit no-focus shell-buffer)
  (ignore submit no-focus)
  (push text agent-shell-test-insertions)
  (agent-shell-test-emit
   shell-buffer 'input-submitted `((:prompt . ,text)))
  (when agent-shell-test-error
    (agent-shell-test-emit
     shell-buffer 'error `((:message . ,agent-shell-test-error))))
  (when agent-shell-test-response
    (dolist (chunk agent-shell-test-response)
      (agent-shell-test-emit
       shell-buffer 'agent-message-chunk `((:text-chunk . ,chunk))))
    (agent-shell-test-emit shell-buffer 'turn-complete nil))
  `((:buffer . ,shell-buffer)))

(defun agent-shell-set-session-mode (&optional on-success)
  (interactive)
  (when on-success (funcall on-success)))

(provide 'agent-shell)
;;; agent-shell.el ends here
