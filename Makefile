EMACS ?= emacs
CARGO ?= cargo
NPM ?= npm
RUST := --manifest-path native/Cargo.toml --release --locked
ERT := $(foreach f,$(wildcard tests/*-tests.el),-l $(f))
LISP := codediff-core.el codediff-view.el codediff-scroll.el codediff-actions.el \
        codediff-comment.el codediff.el codediff-merge.el codediff-ediff.el

.PHONY: all build compile test test-native test-lisp test-gui test-tty test-scroll test-short-scroll test-direct-scroll oracle bench bench-scroll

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

test-gui test-tty: SCRIPT = display
test-scroll: SCRIPT = scroll-latency
test-short-scroll: SCRIPT = short-scroll
test-direct-scroll: SCRIPT = direct-scroll
test-gui test-tty test-scroll test-short-scroll test-direct-scroll: build
	@log=$$(mktemp); status=0; \
	CODEDIFF_LOG="$$log" $(EMACS) -Q $(if $(filter test-tty,$@),-nw) $(EMACSFLAGS) -L "$(CURDIR)" -l "$(CURDIR)/tests/$(SCRIPT).el" || status=$$?; \
	cat "$$log"; grep -q '^PASS' "$$log" || status=1; rm -f "$$log"; exit $$status

bench-scroll: build
	@log=$$(mktemp); status=0; \
	CODEDIFF_LOG="$$log" $(EMACS) -Q -L "$(CURDIR)" -l "$(CURDIR)/tests/scroll-bench.el" || status=$$?; \
	cat "$$log"; rm -f "$$log"; exit $$status

oracle: build
	cd tests/oracle && $(NPM) ci --ignore-scripts
	cd tests/oracle && if [ -z "$$VSCODE_SRC" ]; then $(NPM) run fetch; fi
	cd tests/oracle && $(NPM) test -- --module
	cd tests/oracle && $(NPM) test -- --module --timeout-sample
	cd tests/oracle && $(NPM) test -- --module --editor
	cd tests/oracle && $(NPM) test -- --module --regressions
	cd tests/oracle && $(NPM) test -- --module --editor --regressions

bench: build
	$(EMACS) -Q --batch -L . -l tests/bench.el
	$(EMACS) -Q --batch -L . -l tests/state-bench.el
	$(EMACS) -Q --batch -L . -l tests/inline-bench.el
	$(EMACS) -Q --batch -L . -l tests/move-bench.el

.PHONY: demo
demo: build
	$(EMACS) -Q -L "$(CURDIR)" -l "$(CURDIR)/examples/demo.el"
