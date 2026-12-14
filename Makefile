EMACS ?= emacs
# Load installed ELPA packages (websocket, treemacs) for compilation/tests.
BATCH = $(EMACS) -Q --batch -L . \
	--eval "(progn (require 'package) (package-initialize))"

SRCS = rockmacs.el rockmacs-auth.el rockmacs-http.el rockmacs-store.el \
       rockmacs-ddp.el rockmacs-render.el rockmacs-room.el rockmacs-tree.el \
       rockmacs-treemacs.el rockmacs-notify.el rockmacs-diag.el rockmacs-image.el rockmacs-avatar.el rockmacs-emoji-data.el rockmacs-emoji.el

.PHONY: all compile native test clean autoloads

all: compile test

compile:
	$(BATCH) --eval "(setq byte-compile-error-on-warn t)" \
	  -f batch-byte-compile $(SRCS)

native:
	$(BATCH) --eval "(dolist (f '($(patsubst %,\"%\",$(SRCS)))) (native-compile f))"

autoloads:
	$(BATCH) --eval "(loaddefs-generate \".\" \"rockmacs-autoloads.el\")"

test:
	$(BATCH) -L test -l test/rockmacs-test.el -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc rockmacs-autoloads.el
