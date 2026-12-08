EMACS ?= emacs
TESTS := $(sort $(shell find src -type f -name '*-test.el' -print))
# eas.el, the chart engine, is a separate package: a checkout of it beside
# this one by default, overridable (make test EAS=/path/to/eas.el).
EAS ?= ../../Personal/emacs/eas.el
SRC_DIRS := src src/core src/indicators src/detectors src/charts src/integrations src/examples
LOAD_PATHS := -L $(EAS)/src $(foreach dir,$(SRC_DIRS),-L $(dir))
SOURCES := $(shell find src -type f -name '*.el' ! -name '*-test.el' ! -path '*/.elsa/*' -print)
SOURCES_3D := $(filter src/financial-chart-3d%.el,$(SOURCES))
# The setups file extends the markup registry populated by markups.  Keep
# it last when testcover reloads source files: otherwise markups is later
# re-evaluated and resets the two setup entries before ERT runs.
SOURCES_2D := $(filter-out src/integrations/financial-chart-eas-setups.el,$(filter-out $(SOURCES_3D),$(SOURCES))) src/integrations/financial-chart-eas-setups.el
PACKAGE_LOAD_PATHS := $(foreach dir,$(wildcard .deps/elpa/*),-L $(dir))

ERT = $(EMACS) -Q --batch $(LOAD_PATHS) -L test $(foreach t,$(1),-l $(t)) \
	--eval '(ert-run-tests-batch-and-exit (quote $(2)))'

.PHONY: test compile melpa-check clean coverage branch-coverage types contracts check-all

test:
	$(call ERT,$(TESTS),t)

compile:
	$(EMACS) -Q --batch $(LOAD_PATHS) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(SOURCES)
	@find src -name '*.elc' -delete

# The recipe's files copied flat (as MELPA installs them), compiled,
# rendered and package-linted: scripts/melpa-layout-check.
melpa-check:
	EAS=$(EAS) EMACS=$(EMACS) scripts/melpa-layout-check

clean:
	find src -name '*.elc' -delete

# One line per test file. Keep this before COVERAGE_TESTS, which is an
# immediate assignment.
TESTS_3D := test/financial-chart-3d-test.el
TESTS_3D += $(sort $(filter-out test/financial-chart-3d-test.el,$(wildcard test/financial-chart-3d*-test.el)))

# Coverage and static-analysis gates.  Keep the file set aligned with the
# package sources and ERT suite above.
coverage: deps-3d
	mkdir -p coverage
	UNDERCOVER_FORCE=1 $(EMACS) -Q --batch $(PACKAGE_LOAD_PATHS) -L test $(LOAD_PATHS) -L $(GRAPHICS_DIR)/lisp \
	  --eval '(require (quote undercover))' \
	  --eval '(undercover "src/*.el" "src/**/*.el" (:exclude "src/*-test.el" "src/**/*-test.el" "../eas-el/src/*.el" "../eas-el/src/**/*.el") (:report-format (quote text)) (:report-file "coverage/undercover.txt") (:send-report nil))' \
	  --eval '(add-hook (quote kill-emacs-hook) (lambda () (let ((undercover--report-file-path "coverage/lcov.info") (undercover--merge-report nil)) (let ((report (undercover-lcov--create-report))) (when report (with-temp-file "coverage/lcov.info" (insert report)))))) t)' \
	  $(foreach t,$(COVERAGE_TESTS),-l $(t)) --eval '(ert-run-tests-batch-and-exit (quote $(COVERAGE_ERT_SELECTOR)))'
	awk 'NF && $$1 != "==" { n++; if ($$4 != "100%") { print; bad=1 } } END { if (n == 0 || bad) exit 1 }' coverage/undercover.txt

branch-coverage: deps-3d
	FINANCIAL_CHART_BRANCH_COVERAGE=1 $(EMACS) -Q --batch $(LOAD_PATHS) -L test -L $(GRAPHICS_DIR)/lisp \
	  --eval '(require (quote testcover))' \
	  -l lint/elisp-branch-coverage.el \
	  -f elisp-branch-coverage-batch --min 100 --missing \
	  --selector '$(COVERAGE_ERT_SELECTOR)' --src $(SOURCES_2D) --test $(TESTS)
	FINANCIAL_CHART_BRANCH_COVERAGE=1 $(EMACS) -Q --batch $(LOAD_PATHS) -L test -L $(GRAPHICS_DIR)/lisp \
	  --eval '(require (quote testcover))' \
	  -l lint/elisp-branch-coverage.el \
	  -f elisp-branch-coverage-batch --min 100 --missing \
	  --selector '$(COVERAGE_ERT_SELECTOR)' --src $(SOURCES_3D) --test $(TESTS_3D)

# elsa-files isolates owned files when Emacs 30 dependency workers fail.
types:
	$(EMACS) -Q --batch -l lint/elisp-type-coverage.el \
	  -f elisp-type-coverage-batch --min 100 $(SOURCES)
	lint/elsa-files -L . $(LOAD_PATHS) -L test/deps/graphics-el/lisp \
	  -L $(EAS)/src $(SOURCES)

contracts:
	$(EMACS) -Q --batch -l lint/elisp-contract-coverage.el \
	  -f elisp-contract-coverage-batch --min 100 $(SOURCES)

check-all: coverage branch-coverage types contracts

# 3D variants (templates3d/, src/financial-chart-3d.el) need graphics.el
# and eas.el: `make deps-3d' clones both into test/deps/ (git@gitlab.com,
# read access to davidawad/graphics-el and davidawad/eas-el) and builds
# graphics.el's Rust module.  EAS_REV pins eas.el here rather than taking
# graphics.el's own EAS_REV (0.2.7, which lacks eas-output and predates
# the template goldens), so `make test EAS=test/deps/eas-el' and the 3D
# suite run against one eas; `make deps-3d EAS_REV=' takes graphics.el's
# pin.  `make test-3d' runs every test/financial-chart-3d*-test.el
# against them; `make golden-3d' rewrites test/golden/3d/ and docs/3d.md.
GRAPHICS_REPO ?= git@gitlab.com:davidawad/graphics-el.git
GRAPHICS_REV ?= 6a374eadd25096ad4cba835a2da9f98f049c2774
EAS_REPO ?= git@gitlab.com:davidawad/eas-el.git
EAS_REV ?= 1cf6f83d632c41e70068f7a49c1266049304af96
DEPS := test/deps
GRAPHICS_DIR := $(DEPS)/graphics-el
EAS3D_DIR := $(DEPS)/eas-el
LOAD_PATHS_3D := -L $(EAS3D_DIR)/src $(foreach dir,$(SRC_DIRS),-L $(dir)) -L $(GRAPHICS_DIR)/lisp -L test
BATCH_3D = $(EMACS) -Q --batch $(LOAD_PATHS_3D)

.PHONY: deps-3d test-3d golden-3d templates3d examples-3d

deps-3d:
	@mkdir -p $(DEPS)
	@if [ ! -d $(GRAPHICS_DIR)/.git ]; then git clone $(GRAPHICS_REPO) $(GRAPHICS_DIR); fi
	@git -C $(GRAPHICS_DIR) cat-file -e $(GRAPHICS_REV)^{commit} 2>/dev/null || git -C $(GRAPHICS_DIR) fetch origin
	git -C $(GRAPHICS_DIR) checkout -q --detach $(GRAPHICS_REV)
	@rev='$(EAS_REV)'; from='financial-chart.el'"'"'s EAS_REV'; \
	  if [ -z "$$rev" ]; then rev=$$(sed -n 's/^EAS_REV := *//p' $(GRAPHICS_DIR)/Makefile); from='graphics.el'"'"'s EAS_REV'; fi; \
	  if [ ! -d $(EAS3D_DIR)/.git ]; then git clone --filter=blob:none $(EAS_REPO) $(EAS3D_DIR); fi; \
	  git -C $(EAS3D_DIR) cat-file -e $$rev^{commit} 2>/dev/null || git -C $(EAS3D_DIR) fetch origin; \
	  echo "eas.el at $$rev ($$from)"; \
	  git -C $(EAS3D_DIR) checkout -q --detach $$rev
	$(MAKE) -C $(GRAPHICS_DIR) module EAS_DIR=$(CURDIR)/$(EAS3D_DIR)/src

COVERAGE_TESTS := $(TESTS) $(TESTS_3D)
COVERAGE_ERT_SELECTOR := (not (member financial-chart-harness-events-are-event-v1 financial-chart-harness-no-look-ahead financial-chart-harness-price-invariance financial-chart-harness-determinism financial-chart-harness-talib-oracle financial-chart-presets-every-shipped-preset-expands-and-renders))

test-3d: deps-3d
	$(BATCH_3D) $(foreach t,$(TESTS_3D),-l $(t)) -f ert-run-tests-batch-and-exit

templates3d:
	python3 scripts/templates3d.py

examples-3d: deps-3d
	$(BATCH_3D) -l financial-chart-3d -f financial-chart-3d-write-examples

golden-3d: deps-3d
	$(BATCH_3D) -l financial-chart-3d --eval '(progn (financial-chart-3d-write-goldens) (financial-chart-3d-write-gallery))'
