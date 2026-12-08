# Every target runs a blank `emacs -Q'; nothing from the user's init is loaded.
EMACS ?= emacs
# Extra load-path entries for optional dependencies (yasnippet, edit-indirect),
# colon-separated.  Empty by default: optional layers must cope without them.
EXTRA_LOAD_PATH ?=

LAYERS = odoo odoo-core odoo-mode odoo-js odoo-imenu odoo-run odoo-test odoo-xref \
         odoo-find odoo-ls odoo-lint odoo-templates odoo-sql odoo-js-xml odoo-dispatch
TESTS  = $(wildcard test/*-test.el)

LOAD_PATH = -L . $(foreach d,$(subst :, ,$(EXTRA_LOAD_PATH)),-L $(d))
# -Q still loads natively compiled files from ~/.emacs.d/eln-cache, which
# the user's own Emacs may have built against other library versions
# (a newer transient, say): keep only Emacs's own, and compile none.
NO_ELN    = --eval '(setq native-comp-eln-load-path (last (bound-and-true-p native-comp-eln-load-path)) native-comp-jit-compilation nil)'
BATCH     = $(EMACS) -Q --batch $(NO_ELN) $(LOAD_PATH)

.PHONY: all check compile load test lint clean

all: check

check: compile load test

compile: clean
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(addsuffix .el,$(LAYERS))

# Each layer must load on its own in a fresh Emacs.
load:
	@for f in $(LAYERS); do \
	  $(BATCH) -l $$f.el || { echo "FAILED to load $$f in isolation"; exit 1; }; \
	  echo "loaded $$f in isolation"; \
	done

test:
	$(BATCH) -L test -l ert $(addprefix -l ,$(TESTS)) \
	  -f ert-run-tests-batch-and-exit

lint:
	$(BATCH) --eval '(dolist (f command-line-args-left) (checkdoc-file f))' \
	  $(addsuffix .el,$(LAYERS))

clean:
	rm -f *.elc test/*.elc

# odoo-ls for development and the integration test only: the package
# itself never downloads anything.  The release publishes no checksums;
# these are those of the files first downloaded on 2026-11-19.
ODOO_LS_VERSION = 1.6.2
ODOO_LS_URL     = https://github.com/odoo/odoo-ls/releases/download/$(ODOO_LS_VERSION)
ODOO_LS_TARBALL = odoo-linux-x86_64-$(ODOO_LS_VERSION).tar.gz
ODOO_LS_SHA256  = e30e34fb5da6c34417d8eeedcfc219693c7d7758e082ab53adfd9b0782a30a35
TYPESHED_SHA256 = 5663999aad033c50c032ae933e3d44ca165191dcefac548472f3ad772d271197
ODOO_LS_CACHE   = .cache/odoo-ls
ODOO_LS_BIN     = $(ODOO_LS_CACHE)/bin

.PHONY: odoo-ls test-ls
odoo-ls: $(ODOO_LS_BIN)/odoo_ls_server $(ODOO_LS_BIN)/typeshed/stdlib/builtins.pyi

# Against the real server (run `make odoo-ls' first) and a real checkout,
# $ODOO_LS_TEST_ROOT or ../odoo: ~25 s and 3.4 GiB, so not part of `check'.
test-ls: compile
	$(BATCH) -L test -l ert -l test/odoo-ls-integration.el \
	  -f ert-run-tests-batch-and-exit

$(ODOO_LS_CACHE)/download/%:
	mkdir -p $(@D)
	curl -fsSL -o $@ $(ODOO_LS_URL)/$*

$(ODOO_LS_BIN)/odoo_ls_server: $(ODOO_LS_CACHE)/download/$(ODOO_LS_TARBALL)
	echo "$(ODOO_LS_SHA256)  $<" | sha256sum -c -
	mkdir -p $(@D)
	tar -xzf $< -C $(@D) ./odoo_ls_server
	touch $@

$(ODOO_LS_BIN)/typeshed/stdlib/builtins.pyi: $(ODOO_LS_CACHE)/download/typeshed.zip
	echo "$(TYPESHED_SHA256)  $<" | sha256sum -c -
	rm -rf $(ODOO_LS_BIN)/typeshed
	mkdir -p $(ODOO_LS_BIN)/typeshed
	unzip -q $< -d $(ODOO_LS_BIN)/typeshed
	touch $@
