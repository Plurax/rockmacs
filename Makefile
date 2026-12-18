EMACS ?= emacs
# Put installed ELPA packages (websocket, treemacs) on the load path, but
# load none of their autoloads: like the async native compiler, so a
# missing `require' shows up as a warning here too.
BATCH = $(EMACS) -Q --batch -L . \
	--eval "(progn (require 'package) (package-initialize t) \
	          (dolist (p package-alist) \
	            (add-to-list 'load-path (package-desc-dir (cadr p)))))"

SRCS = rockmacs.el rockmacs-auth.el rockmacs-http.el rockmacs-store.el \
       rockmacs-ddp.el rockmacs-render.el rockmacs-room.el rockmacs-tree.el \
       rockmacs-treemacs.el rockmacs-notify.el rockmacs-diag.el rockmacs-image.el rockmacs-avatar.el rockmacs-emoji-data.el rockmacs-emoji.el

.PHONY: all compile native test clean autoloads

all: autoloads compile test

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
