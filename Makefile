# -*- mode: makefile -*-
# Emacs >= 30 を前提
# ----------------------------------------------------------------------------
EMACS		?= emacs
NATIVE_COMP	?= $(shell $(EMACS) -Q --batch --eval '(princ (if (native-comp-available-p) "yes" "no"))')
EL		= early-init.el
LOAD		?= -l early-init.el -l init.el
# ----------------------------------------------------------------------------
# check: Wanderlust Debian package
ifneq (,$(wildcard /etc/emacs/site-start.d/65wl-beta.el))
EL		+= init-wl.el
endif
# ----------------------------------------------------------------------------
# native compile が使えなければ byte compile
ifeq ($(NATIVE_COMP),yes)
all: $(EL)
else
ELC		= $(EL:%.el=%.elc)
all: $(ELC) init.elc
%.elc: %.el
	$(EMACS) $(LOAD) -batch -f batch-byte-compile $<
endif
# ----------------------------------------------------------------------------
$(EL): init.el
init.el: README.org
	@mkdir -p elpa
	$(EMACS) --no-site-file --batch --eval \
	   "(progn \
		  (require 'ob-tangle) \
		  (org-babel-tangle-file \"$<\" \"$@\" \"emacs-lisp\"))"
	@if [ ! -f tree-sitter/libtree-sitter-elisp.so ] ; then \
		$(EMACS) --batch --eval \
		  "(progn \
			(setq treesit-language-source-alist \
			  '((elisp \"https://github.com/Wilfred/tree-sitter-elisp\"))) \
			(treesit-install-language-grammar 'elisp \"$(CURDIR)/tree-sitter\")))" ;\
	fi
	$(EMACS) $(LOAD) --no-site-file --batch --eval '(kill-emacs)'
# ----------------------------------------------------------------------------
# create subdirectory symlink
README.org: tree-sitter
tree-sitter:
	@if [ ! -d ~/.cache/emacs/tree-sitter ]; then \
		echo ";; mkdir -p ~/.cache/emacs/tree-sitter"; mkdir -p ~/.cache/emacs/tree-sitter ;\
	fi
	@if [ ! -L tree-sitter ]; then \
		echo ";; ln -sf ~/.cache/emacs/tree-sitter . "; ln -sf ~/.cache/emacs/tree-sitter . ;\
	fi
# ----------------------------------------------------------------------------
clean:
	rm -fr auto-save-list *.el *.elc *~
distclean: clean
	rm -fr elpa
	rm -fr eln-cache/*
	rm -f eln-cache
	rm -fr tree-sitter/*
	rm -f tree-sitter
	rm -f ~/.cache/emacs/package-quickstart.*
# ----------------------------------------------------------------------------
skk-jisyo:
	mkdir -p ~/.cache/emacs/skk-jisyo
	wget "https://raw.githubusercontent.com/uasi/skk-emoji-jisyo/master/SKK-JISYO.emoji.utf8" \
		-O ~/.cache/emacs/skk-jisyo/SKK-JISYO.emoji.utf8
	wget "https://raw.githubusercontent.com/ymrl/SKK-JISYO.emoji-ja/master/SKK-JISYO.emoji-ja.utf8" \
		-O ~/.cache/emacs/skk-jisyo/SKK-JISYO.emoji-ja.utf8
