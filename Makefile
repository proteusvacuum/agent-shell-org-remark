EMACS ?= emacs

.PHONY: test check

test:
	$(EMACS) -Q --batch -L test/support -L . -L test \
	  -l agent-shell-org-remark-test.el \
	  -f ert-run-tests-batch-and-exit

check: test
	$(EMACS) -Q --batch -L test/support -L . \
	  --eval "(unwind-protect (progn (require 'agent-shell-org-remark) (byte-compile-file \"agent-shell-org-remark-compat.el\") (byte-compile-file \"agent-shell-org-remark.el\")) (dolist (file '(\"agent-shell-org-remark-compat.elc\" \"agent-shell-org-remark.elc\")) (when (file-exists-p file) (delete-file file))))"
