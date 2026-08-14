;;; agent-shell-org-remark-compat.el --- Compatibility helpers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 frener

;; Author: frener
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (agent-shell "0.73.1"))
;; Keywords: tools, convenience

;;; Commentary:

;; This file contains the deliberately small compatibility surface between
;; `agent-shell-org-remark' and non-public `agent-shell' state.  Remove the
;; state lookup when agent-shell grows a public session ID accessor.

;;; Code:

(require 'map)
(require 'agent-shell)

(defconst agent-shell-org-remark-compat-minimum-version "0.73.1"
  "Oldest agent-shell version supported by this package.")

(defun agent-shell-org-remark-compat-version ()
  "Return the loaded agent-shell version, or nil when unavailable."
  (and (boundp 'agent-shell--version)
       (stringp agent-shell--version)
       agent-shell--version))

(defun agent-shell-org-remark-compat-supported-p ()
  "Return non-nil when the loaded agent-shell state is supported."
  (let ((version (agent-shell-org-remark-compat-version)))
    (and version
         (version<= agent-shell-org-remark-compat-minimum-version version)
         (boundp 'agent-shell--state))))

(defun agent-shell-org-remark-compat-session-id (buffer)
  "Return the active agent-shell session ID in BUFFER.

Signal an error when the loaded agent-shell version or BUFFER state layout is
not compatible.  Return nil while a compatible shell is still initializing."
  (unless (agent-shell-org-remark-compat-supported-p)
    (error "Unsupported agent-shell; need version %s or newer"
           agent-shell-org-remark-compat-minimum-version))
  (unless (buffer-live-p buffer)
    (error "Agent-shell buffer is no longer live"))
  (with-current-buffer buffer
    (unless (derived-mode-p 'agent-shell-mode)
      (error "Buffer %s is not an agent-shell buffer" (buffer-name buffer)))
    (unless (and (boundp 'agent-shell--state)
                 (listp agent-shell--state))
      (error "Incompatible agent-shell state in %s" (buffer-name buffer)))
    (map-nested-elt agent-shell--state '(:session :id))))

(provide 'agent-shell-org-remark-compat)
;;; agent-shell-org-remark-compat.el ends here
