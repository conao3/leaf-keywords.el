## Makefile

all:

REPO_USER    := conao3
PACKAGE_NAME := leaf-keywords
REPO_NAME    := leaf-keywords.el

EMACS        ?= emacs
ELS          := leaf-keywords.el

GIT_HOOKS    := pre-commit

LEAF_REPO    := https://github.com/conao3/leaf.el.git
LEAF_REF     := 1e363fe114310a6af5f3f770be795657307ad3d1
DEPS_DIR     := .deps
LEAF_DIR     := $(DEPS_DIR)/leaf
LINT_DIR     := $(DEPS_DIR)/package-lint
LINT_REF     := 1865be780a16098f972fef50a52b21ca6ee04df9
LINT_ARCHIVE := $(DEPS_DIR)/lint-elpa/archives/melpa/archive-contents

BATCH        := $(EMACS) -Q --batch -L . -L $(LEAF_DIR)

##################################################

.PHONY: all build lint test clean

all: git-hook help

git-hook: $(GIT_HOOKS:%=.git/hooks/%)

.git/hooks/%: git-hooks/%
	cp -a $< $@

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Install git-hook to your local .git folder)
	$(info   - make build    # Byte-compile $(PACKAGE_NAME))
	$(info   - make lint     # Run package-lint and checkdoc)
	$(info   - make test     # Test $(PACKAGE_NAME))
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files and fetched dependencies)
	$(info )

##############################

$(LEAF_DIR):
	git clone $(LEAF_REPO) $(LEAF_DIR)
	git -C $(LEAF_DIR) checkout --quiet $(LEAF_REF)

$(LINT_DIR):
	git clone https://github.com/purcell/package-lint.git $(LINT_DIR)
	git -C $(LINT_DIR) checkout --quiet $(LINT_REF)

$(LINT_ARCHIVE):
	mkdir -p $(@D)
	curl --fail --silent --show-error --location https://melpa.org/packages/archive-contents -o $@.tmp
	mv $@.tmp $@

%.elc: %.el $(LEAF_DIR)
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<

##############################

build: $(ELS:%.el=%.elc)

lint: build $(LINT_DIR) $(LINT_ARCHIVE)
	$(BATCH) -L $(LINT_DIR) -l test/lint.el

test: build
	$(BATCH) -l leaf-keywords-tests.el -f cort-test-run

clean:
	rm -rf $(ELS:%.el=%.elc) $(DEPS_DIR)
