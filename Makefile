LISP     ?= sbcl
PREFIX   ?= $(HOME)/.local
ASDF_DIR ?= $(HOME)/common-lisp

SOURCES := lox.asd build.lisp src/*.lisp

lox: $(SOURCES)
	$(LISP) --load build.lisp
