LISP ?= sbcl
# The SBCL heap (MB), declared once (RealityEngine_LSP#191). `make build` bakes
# it into bin/reality-engine-lsp, so the image carries it however it is
# launched: SBCL's default heap cannot hold the full corpus's catalog, and an
# image launched without start.sh died minutes later in a background thread
# ("Heap exhausted, game over"). start.sh reads its default from this line, and
# --dynamic-space-size on the command line still overrides the baked value
# (:accept-runtime-options). History of the number: start.sh, above its use.
SBCL_DYNAMIC_SPACE_SIZE ?= 8192
# Resolve Quicklisp like start.sh: repo-local first, then $HOME. Override on the
# command line (QUICKLISP=/path/to/setup.lisp) or via the environment if needed.
QUICKLISP ?= $(firstword $(wildcard $(CURDIR)/quicklisp/setup.lisp $(HOME)/quicklisp/setup.lisp))

.PHONY: deps-check test build r1 reality perception e2e-healthkit-spezi clean

deps-check:
	@test -x "$$(command -v $(LISP))" || (echo "Missing Common Lisp runtime: $(LISP)" >&2; exit 1)
	@test -n "$(QUICKLISP)" && test -f "$(QUICKLISP)" || (echo "Missing Quicklisp setup: expected $(CURDIR)/quicklisp/setup.lisp or $(HOME)/quicklisp/setup.lisp" >&2; exit 1)

test: deps-check
	$(LISP) --noinform --disable-debugger --load "$(QUICKLISP)" \
	  --eval '(pushnew (truename ".") ql:*local-project-directories*)' \
	  --eval '(ql:register-local-projects)' \
	  --eval '(ql:quickload :reality-engine-lsp/tests :force t)' \
	  --eval '(asdf:test-system :reality-engine-lsp/tests)' \
	  --quit

build: deps-check
	mkdir -p bin
	$(LISP) --dynamic-space-size $(SBCL_DYNAMIC_SPACE_SIZE) --noinform --disable-debugger --load "$(QUICKLISP)" \
	  --eval '(pushnew (truename ".") ql:*local-project-directories*)' \
	  --eval '(ql:register-local-projects)' \
	  --eval '(ql:quickload :reality-engine-lsp :force t)' \
	  --eval '(sb-ext:save-lisp-and-die "bin/reality-engine-lsp" :toplevel #'\''reality-engine-lsp:main :executable t :save-runtime-options :accept-runtime-options)' \
	  --quit

r1: build
	python3 scripts/r1-corpus-replay.py --self-test
	python3 scripts/r1-corpus-replay.py

# reality/perception are service-launch targets, so they load without :force t.
# Forcing a recompile is a build intent and stays in `build` and `test`.
reality: deps-check
	$(LISP) --dynamic-space-size $(SBCL_DYNAMIC_SPACE_SIZE) --noinform --disable-debugger --load "$(QUICKLISP)" \
	  --eval '(pushnew (truename ".") ql:*local-project-directories*)' \
	  --eval '(ql:register-local-projects)' \
	  --eval '(ql:quickload :reality-engine-lsp)' \
	  --eval '(reality-engine-lsp:start-reality-from-environment)' \
	  --eval '(loop (sleep 3600))'

perception: deps-check
	$(LISP) --dynamic-space-size $(SBCL_DYNAMIC_SPACE_SIZE) --noinform --disable-debugger --load "$(QUICKLISP)" \
	  --eval '(pushnew (truename ".") ql:*local-project-directories*)' \
	  --eval '(ql:register-local-projects)' \
	  --eval '(ql:quickload :reality-engine-lsp)' \
	  --eval '(reality-engine-lsp:start-perception-from-environment)' \
	  --eval '(loop (sleep 3600))'

e2e-healthkit-spezi: build
	tests/e2e_healthkit_spezi.sh

clean:
	rm -rf bin logs run
