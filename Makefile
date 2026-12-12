EMACS ?= emacs
CARGO ?= cargo
RUST := --manifest-path native/Cargo.toml --release --locked
ERT := $(foreach f,$(wildcard tests/*-tests.el),-l $(f))
LISP := codediff-core.el codediff-view.el codediff-scroll.el codediff-actions.el \
        codediff-comment.el codediff.el codediff-ediff.el

.PHONY: all build compile test test-native test-lisp test-gui test-tty demo

all: build
build: compile
	$(CARGO) build $(RUST)

# Recompile together because the session accessors are expanded inline.
compile:
	$(EMACS) -Q --batch -L . --eval '(setq load-prefer-newer t)' -f batch-byte-compile $(LISP)

test: test-native test-lisp

test-native:
	$(CARGO) test $(RUST)

test-lisp: build
	$(EMACS) -Q --batch --module-assertions -L . $(ERT) -f ert-run-tests-batch-and-exit

test-gui test-tty: build
	@log=$$(mktemp); status=0; \
	CODEDIFF_LOG="$$log" $(EMACS) -Q $(if $(filter test-tty,$@),-nw) $(EMACSFLAGS) -L "$(CURDIR)" -l "$(CURDIR)/tests/display.el" || status=$$?; \
	cat "$$log"; grep -q '^PASS' "$$log" || status=1; rm -f "$$log"; exit $$status

demo: build
	$(EMACS) -Q -L "$(CURDIR)" -l "$(CURDIR)/examples/demo.el"
