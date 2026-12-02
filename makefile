LISP ?= sbcl
LISPFLAGS := --noinform --no-userinit --non-interactive
PDFLATEX ?= pdflatex
MAKEINDEX ?= makeindex

SRC_DIR := src
TEST_DIR := test
TOOLS_DIR := tools
DOC_DIR := doc

ASD := character-classes.asd
TABLES := $(SRC_DIR)/generated-tables.lisp
SPEC_NAME := character-classes-spec
SPEC_TEX := $(DOC_DIR)/$(SPEC_NAME).tex
SPEC_PDF := $(DOC_DIR)/$(SPEC_NAME).pdf
SPEC_AUX_EXTS := aux idx ilg ind log out toc

ASDF_SETUP := --eval '(require :asdf)' --eval '(asdf:load-asd (truename "$(ASD)"))'

.PHONY: all lib build generator generate test doc clean distclean

all: lib doc

generator: $(ASD) $(SRC_DIR)/package.lisp $(TOOLS_DIR)/generator.lisp
	$(LISP) $(LISPFLAGS) $(ASDF_SETUP) \
		--eval '(asdf:load-system :character-classes/generator)'

generate: $(ASD) $(SRC_DIR)/package.lisp $(TOOLS_DIR)/generator.lisp
	$(LISP) $(LISPFLAGS) $(ASDF_SETUP) \
		--eval '(asdf:load-system :character-classes/generator)' \
		--eval '(character-classes-gen:generate-file #p"$(TABLES)")'

lib: $(ASD) $(SRC_DIR)/package.lisp $(TABLES) $(SRC_DIR)/character-classes.lisp
	$(LISP) $(LISPFLAGS) $(ASDF_SETUP) \
		--eval '(asdf:load-system :character-classes)'

build: lib

test: $(ASD) $(SRC_DIR)/package.lisp $(TABLES) $(SRC_DIR)/character-classes.lisp $(TEST_DIR)/tests.lisp
	$(LISP) $(LISPFLAGS) $(ASDF_SETUP) \
		--eval '(asdf:test-system :character-classes)'

doc: $(SPEC_PDF)

$(SPEC_PDF): $(SPEC_TEX)
	cd $(DOC_DIR) && \
		$(PDFLATEX) -interaction=nonstopmode $(SPEC_NAME).tex && \
		$(MAKEINDEX) $(SPEC_NAME).idx && \
		$(PDFLATEX) -interaction=nonstopmode $(SPEC_NAME).tex && \
		$(PDFLATEX) -interaction=nonstopmode $(SPEC_NAME).tex && \
		rm -f $(addprefix $(SPEC_NAME).,$(SPEC_AUX_EXTS))

clean:
	rm -f *.fasl $(SRC_DIR)/*.fasl $(TOOLS_DIR)/*.fasl \
		$(addprefix $(DOC_DIR)/$(SPEC_NAME).,$(SPEC_AUX_EXTS))

distclean: clean
	rm -f $(SPEC_PDF)
