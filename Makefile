# Konbini
#
# On a Guix host, run targets through the container:
#   scripts/guix-env make <target>
# Batch them, since each entry takes seconds:
#   scripts/guix-env sh -c 'make lint && make test'
#
# Every target that starts SBCL goes through scripts/sbcl-sealed.sh
# (ADR 0002). Nothing here calls sbcl directly.

SBCL ?= sbcl
export SBCL

# The one SBCL version the project supports (ADR 0015). manifest.scm is what
# pins it in the container; `make doctor` fails if the two disagree, and
# `make check` starts with it, so that no gate passes on another compiler.
SBCL_VERSION := 2.7.0

# The ASDF that SBCL release carries in contrib/asdf. CI and the image build
# SBCL from its source and so get this one; manifest.scm keeps Guix from
# putting its own newer ASDF in the container's SBCL. `make doctor` fails on
# any other: the two have differed in what they record about a system
# (FL-BLD-03), and a gate that passes on one ASDF says nothing about the other.
ASDF_VERSION := 3.3.1

# The one SQLite release the project runs on (ADR 0005; the Phase 1 plan,
# decision 9). channels.scm is what pins it in the container; CI and the
# image build it with ci/install-sqlite.sh; `make doctor` fails if the
# loaded library is another version. SQLITE_YEAR is the directory of
# sqlite.org that holds the release's source.
SQLITE_VERSION := 3.53.1
SQLITE_YEAR    := 2026

# The one libargon2 release the project runs on (ADR 0015; the Phase 3 plan,
# decision 12): the tag of P-H-C/phc-winner-argon2 that Guix's argon2 package
# builds. channels.scm is what pins it in the container; CI and the image build
# it with ci/install-argon2.sh; `make doctor` fails if the loaded library is
# another version.
ARGON2_VERSION := 20190702

# The container's ocicl, pinned by tag AND commit. `make ocicl` refuses a tag
# that has moved. Outside Guix, use your own ocicl of this version: nothing
# else in this Makefile names .guix-env/.
OCICL_TAG    := v2.9.0
OCICL_COMMIT := f5faca8070c5ef04c6eac9b324c060519c5379d0
OCICL_URL    := https://github.com/ocicl/ocicl
STATE_DIR    := .guix-env
OCICL_SRC    := $(STATE_DIR)/src/ocicl-$(OCICL_TAG)

# A sealed, non-interactive SBCL. The wrapper sets the development compiler
# policy as well as the seal.
SEALED := scripts/sbcl-sealed.sh
LISP   := $(SEALED) --non-interactive

# `make test-system SYSTEM=...`, `make spike NAME=...`, `make build
# PROFILE=... REVISION=...` and `make repl PROFILE=...` never paste their
# value into a recipe: Make would expand it before the shell parsed the
# line, and a quote in it would end the quoting. The recipes read it from
# the environment instead, and scripts/checked-name.sh refuses anything
# that is not a plain name before it is used. It reaches Lisp as a
# command-line argument, never inside a Lisp form.
SYSTEM   ?=
NAME     ?=
PROFILE  ?=
REVISION ?=
export SYSTEM NAME PROFILE REVISION

# The OpenAPI source documents (ADR 0008): the application's base and one
# fragment for each provider. `make openapi-sources` reads each and writes its
# JSON under build/openapi/, and the systems compile that JSON in
# (konbini.lib.openapi:embedded-document): no build profile holds the YAML
# reader. Every target that compiles a system has it as a prerequisite. A
# source that is not named here fails the compilation of the file that asks
# for it.
OPENAPI_SOURCES := apps/konbini/openapi/base.yaml \
                   services/koseki/openapi.yaml \
                   services/koseki/administration.yaml \
                   apps/konbini/tests/fixtures/spine-store/openapi.yaml \
                   apps/konbini/tests/fixtures/spine-echo/openapi.yaml \
                   apps/konbini/tests/fixtures/fake-akaibu/openapi.yaml \
                   apps/konbini/tests/fixtures/fake-akaibu/administration.yaml \
                   apps/konbini/tests/fixtures/fake-shimbun/openapi.yaml \
                   apps/konbini/tests/fixtures/fake-tenki/openapi.yaml
OPENAPI_STAMP   := build/openapi/.stamp

# One SBCL at a time compiles into a fasl cache: two at once fail, loudly,
# on each other's half-written files.
.NOTPARALLEL:

.PHONY: help check-help doctor ocicl deps test test-verbose test-system test-production repl build check-executable check-serve check-full check-runtime check-operator readme check-worker-storage docker-smoke lint verify-sealed check-boundaries openapi check-openapi check-profile-names check-repl check-standalone check-process-build process-build-spine process-build-full check-scripts check-openapi-sources check-openapi-command check-test-fails check check-tests check-processes check-guix check-guix-inside spike openapi-sources

# The name column is as wide as the longest target's name.
help: ## Show this help message
	@awk 'BEGIN {FS = ":.*?## "} /^[a-zA-Z0-9_.-]+:.*?## / \
	  { n++; name[n] = $$1; text[n] = $$2; if (length($$1) > width) width = length($$1) } \
	  END { format = "  \033[36m%-" width "s\033[0m %s\n"; \
	        for (i = 1; i <= n; i++) printf format, name[i], text[i]; \
	        print ""; \
	        print "  Variables: SYSTEM (test-system), PROFILE (build, repl, openapi, docker-smoke), REVISION (build), NAME (spike), SBCL (the binary to run)" }' $(MAKEFILE_LIST)

check-help: ## Fail if a .PHONY target has no help text, or a target with help text is not in .PHONY
	@missing=0; \
	targets=$$(awk '/^\.PHONY:/ { $$1 = ""; print }' Makefile); \
	for t in $$targets; do \
	  grep -qE "^$$t:.*## " Makefile || { \
	    echo "check-help: target '$$t' has no '## ' description on its own line" >&2; \
	    missing=1; \
	  }; \
	done; \
	documented=$$(grep -oE '^[a-zA-Z0-9_.-]+:.*## ' Makefile | sed -E 's/:.*//'); \
	for t in $$documented; do \
	  case " $$targets " in \
	    *" $$t "*) ;; \
	    *) echo "check-help: target '$$t' has a '## ' description but is not in .PHONY" >&2; \
	       missing=1 ;; \
	  esac; \
	done; \
	exit $$missing

doctor: ## Verify the local tools: SBCL, ocicl, the native libraries and the restored dependencies
	@SBCL_VERSION=$(SBCL_VERSION) ASDF_VERSION=$(ASDF_VERSION) SQLITE_VERSION=$(SQLITE_VERSION) ARGON2_VERSION=$(ARGON2_VERSION) OCICL_TAG=$(OCICL_TAG) sh scripts/doctor.sh

ocicl: ## Build the pinned ocicl from source into .guix-env/bin
	@set -eu; \
	if [ ! -d "$(OCICL_SRC)/.git" ]; then \
	  git clone --quiet --depth 1 --branch $(OCICL_TAG) $(OCICL_URL) "$(OCICL_SRC)"; \
	fi; \
	got=$$(git -C "$(OCICL_SRC)" rev-parse HEAD); \
	if [ "$$got" != "$(OCICL_COMMIT)" ]; then \
	  echo "ocicl: $(OCICL_TAG) is $$got, pinned $(OCICL_COMMIT). Refusing to build." >&2; \
	  exit 1; \
	fi; \
	cd "$(OCICL_SRC)" && "$(CURDIR)/$(SEALED)" --non-interactive --load setup.lisp </dev/null

deps: ## Restore the Lisp libraries pinned in ocicl.csv into ocicl/
	@command -v ocicl >/dev/null || { echo "deps: no ocicl on PATH (in the container: make ocicl)" >&2; exit 1; }
	@ocicl install </dev/null

openapi-sources: $(OPENAPI_STAMP) ## Read the OpenAPI source documents and write their JSON under build/openapi/

$(OPENAPI_STAMP): $(OPENAPI_SOURCES) scripts/openapi-sources.lisp Makefile \
		$(wildcard libraries/openapi/src/*.lisp libraries/openapi/source/*.lisp libraries/json/src/*.lisp)
	@$(LISP) --load scripts/openapi-sources.lisp --end-toplevel-options $(OPENAPI_SOURCES) </dev/null
	@mkdir -p $(dir $@) && touch $@

test: openapi-sources ## Run the product test suite with a concise report
	@$(LISP) --load scripts/run-tests.lisp --end-toplevel-options concise konbini.product </dev/null

test-verbose: openapi-sources ## Run the product test suite with a line for every assertion
	@$(LISP) --load scripts/run-tests.lisp --end-toplevel-options verbose konbini.product </dev/null

test-system: openapi-sources ## Run one system's tests (make test-system SYSTEM=konbini.lib.test-support)
	@sh scripts/checked-name.sh system "$$SYSTEM"
	@$(LISP) --load scripts/run-tests.lisp --end-toplevel-options concise "$$SYSTEM" </dev/null

# The JSON tests run here as well as in `make test`: SBCL 2.6.4 at speed 3
# miscompiled Jzon's number reader, so that 0.1 was read as 0.0625
# (FL-JSN-02). SBCL 2.6.11 does not, and these tests fail if a later
# compiler or a later Jzon does again. The OpenAPI library's canonical writer,
# which formats doubles itself, is in the binary at speed 3 too.
test-production: openapi-sources ## Run the deep-recursion, JSON and OpenAPI tests compiled under the production policy
	@SEALED_EXPECTED_POLICY=production $(SEALED) --production --non-interactive --load scripts/run-tests.lisp --end-toplevel-options concise konbini.lib.test-support/tail-calls </dev/null
	@SEALED_EXPECTED_POLICY=production $(SEALED) --production --non-interactive --load scripts/run-tests.lisp --end-toplevel-options concise konbini.lib.json/tests </dev/null
	@SEALED_EXPECTED_POLICY=production $(SEALED) --production --non-interactive --load scripts/run-tests.lisp --end-toplevel-options concise konbini.lib.openapi/tests </dev/null

repl: openapi-sources ## Start a sealed REPL with a profile loaded (make repl PROFILE=spine)
	@sh scripts/checked-name.sh profile "$$PROFILE"
	@$(SEALED) --load scripts/repl.lisp --end-toplevel-options "$$PROFILE"

build: openapi-sources ## Build a profile's standalone executable into build/ (make build PROFILE=spine [REVISION=commit])
	@sh scripts/checked-name.sh profile "$$PROFILE"
	@sh scripts/checked-name.sh revision "$$REVISION"
	@$(SEALED) --production --non-interactive --load scripts/build.lisp --end-toplevel-options "$$PROFILE" $${REVISION:+"$$REVISION"} </dev/null

openapi: openapi-sources ## Write a profile's composed document and its digest to build/openapi/ (make openapi PROFILE=spine)
	@sh scripts/checked-name.sh profile "$$PROFILE"
	@$(LISP) --load scripts/openapi.lisp --end-toplevel-options "$$PROFILE" </dev/null

check-openapi: openapi-sources ## Fail on a profile whose document, under any legal enablement, does not compose or breaks a publication rule
	@$(LISP) --load scripts/check-openapi.lisp </dev/null

# The executables of the process tests are built once each, in a copy of the
# tree that is removed afterwards (scripts/process-build.sh), so that every
# check-* target that runs one shows it without its sources. Make runs a
# target once in a run, whatever asks for it. `make build` still builds in the
# tree.
process-build-spine: openapi-sources ## Build the spine executable of the process tests, where no source tree remains
	@MAKE="$(MAKE)" sh scripts/process-build.sh spine

process-build-full: openapi-sources ## Build the full executable of the process tests, where no source tree remains
	@MAKE="$(MAKE)" sh scripts/process-build.sh full

check-executable: process-build-spine ## Run the process tests against the spine executable
	@MAKE="$(MAKE)" SEALED="$(SEALED)" sh scripts/tests/executable-test.sh build/konbini-spine

check-serve: check-executable ## Run the built spine executable's serve command under real signals and requests
	@PROFILE=spine $(MAKE) --no-print-directory openapi
	@SEALED="$(SEALED)" sh scripts/tests/serve-test.sh build/konbini-spine

check-full: process-build-full ## Run the process tests against the full executable
	@PROFILE=full $(MAKE) --no-print-directory openapi
	@SEALED="$(SEALED)" sh scripts/tests/full-test.sh build/konbini-full
	@SEALED="$(SEALED)" sh scripts/tests/deletion-test.sh build/konbini-full
	@sh scripts/tests/executable-test.sh --reader-search build/konbini-full

check-runtime: check-executable ## Run the built spine executable's runtime safety: heap check, exhaustion, failed threads, collections
	@SEALED="$(SEALED)" sh scripts/tests/runtime-test.sh build/konbini-spine

check-operator: check-executable ## Run the built spine executable's operator commands: migrate, verify-db, backup, restore, under a running serve and real signals
	@SEALED="$(SEALED)" sh scripts/tests/operator-test.sh build/konbini-spine

readme: openapi-sources ## Regenerate the list of KONBINI_* variables in README.org from the declarations
	@$(SEALED) --non-interactive --load scripts/readme-variables.lisp

check-repl: openapi-sources ## Run `make repl` for every profile, with no terminal, and refuse a name that is none
	@MAKE="$(MAKE)" sh scripts/tests/repl-test.sh

check-standalone: process-build-spine process-build-full ## Run every profile's executable where reading a source would hang it
	@SEALED="$(SEALED)" sh scripts/tests/standalone-test.sh

check-process-build: ## Run the tests of scripts/process-build.sh: a kept cache never gives an executable of older sources
	@sh scripts/tests/process-build-test.sh

check-worker-storage: openapi-sources ## Prove a storage condition in a worker thread ends the process, nonzero and with no prompt
	@SEALED="$(SEALED)" sh scripts/tests/worker-storage-test.sh

lint: check-help openapi-sources ## Fail on a keyword loop, an nlet self-call outside tail position, a Makefile target without help, or a finding of the model, traceability or conformance lint
	@sh scripts/tests/model-lint-test.sh
	@sh scripts/tests/conformance-lint-test.sh
	@$(LISP) --load scripts/lint-closures.lisp </dev/null
	@$(LISP) --load scripts/lint.lisp </dev/null

verify-sealed: openapi-sources ## Prove SBCL starts sealed and every dependency resolves inside the allowed roots
	@sh scripts/tests/sbcl-sealed-test.sh
	@$(LISP) --load scripts/verify-sealed.lisp </dev/null

check-boundaries: openapi-sources ## Fail on a system that breaks a layout, dependency or load rule of ADR 0002
	@$(LISP) --load scripts/check-boundaries.lisp </dev/null

check-profile-names: ## Fail when the two allowlists of profile names differ
	@SEALED="$(SEALED)" sh scripts/tests/profile-names-test.sh

check-scripts: ## Run the tests of the shell scripts that need no SBCL
	@sh scripts/tests/guix-env-launcher.sh
	@sh scripts/tests/docker-env-launcher.sh
	@sh scripts/tests/doctor-test.sh
	@sh scripts/tests/install-argon2-test.sh
	@sh scripts/tests/checked-name-test.sh
	@sh scripts/tests/ci-paths-test.sh
	@sh scripts/tests/ci-gate-test.sh
	@sh scripts/tests/ci-workflow-test.sh
	@sh scripts/tests/gates-test.sh
	@MAKE="$(MAKE)" sh scripts/tests/gate-seconds-test.sh
	@sh scripts/tests/serve-lib-test.sh

# Not part of check-scripts, which needs no SBCL.
check-openapi-sources: ## Run the tests of scripts/openapi-sources.lisp
	@sh scripts/tests/openapi-sources-test.sh

check-openapi-command: ## Run the tests of `make openapi`
	@MAKE="$(MAKE)" sh scripts/tests/openapi-test.sh

check-test-fails: openapi-sources ## Prove the test commands can fail: a failing fixture must fail them, by name
	@MAKE="$(MAKE)" sh scripts/tests/check-test-fails.sh

# The two halves of `check`, which CI runs as jobs of their own (ADR 0015):
# check-processes has the gates that build an executable or start processes of
# their own, check-tests the others. They share the doctor alone.
# scripts/tests/gates-test.sh holds the three lists together.
check-tests: doctor lint check-scripts check-openapi-sources check-openapi-command check-openapi check-profile-names test test-production check-test-fails verify-sealed ## Run the half of `make check` that lints and tests in the tree
	@echo "check-tests: ALL GATES PASSED"

check-processes: doctor check-boundaries check-process-build check-executable check-serve check-full check-runtime check-operator check-standalone check-repl check-worker-storage ## Run the half of `make check` that builds the executables and runs processes
	@echo "check-processes: ALL GATES PASSED"

# The gates are named here too: what `check` promises is this list, and a gate
# that is in neither half fails. Make runs each once.
check: doctor check-tests check-processes lint check-scripts check-openapi-sources check-openapi-command check-openapi check-profile-names check-process-build test test-production check-test-fails verify-sealed check-boundaries check-executable check-serve check-full check-runtime check-operator check-standalone check-repl check-worker-storage ## Run every gate required before a commit
	@echo "check: ALL GATES PASSED"

# Under these three, and for all they run, a recipe line goes through
# scripts/gate-seconds.sh, which prints the seconds of each gate.
check check-tests check-processes: .SHELLFLAGS = scripts/gate-seconds.sh $@ -c

# Docker runs on the host, not in the Guix container, so this is not part of
# `make check`. CI runs both (ADR 0015, "Continuous integration").
docker-smoke: ## Build a profile's image and test it with Docker, on the host (make docker-smoke [PROFILE=spine|full])
	@sh scripts/checked-name.sh image-profile "$${PROFILE:-spine}"
	@sh scripts/docker-image.sh build "$${PROFILE:-spine}"
	@sh scripts/tests/docker-smoke.sh "$${PROFILE:-spine}" "konbini-$${PROFILE:-spine}:smoke" "$$(sh scripts/docker-image.sh revision)"

check-guix: ## Test scripts/guix-env on the host, then run the checks inside the container
	@sh scripts/tests/guix-env-launcher.sh
	@scripts/guix-env make check-guix-inside

check-guix-inside: ## (inside the container) Assert the pinned toolchain and isolation
	@SBCL_VERSION=$(SBCL_VERSION) OCICL_TAG=$(OCICL_TAG) sh scripts/guix-env-selftest

spike: ## Run one spike (make spike NAME=platform-facts): loads spikes/NAME/run.lisp
	@sh scripts/checked-name.sh spike "$$NAME"
	@[ -f "spikes/$$NAME/run.lisp" ] || { \
	  printf 'spike: no spikes/%s/run.lisp\n' "$$NAME" >&2; exit 2; }
	@$(LISP) --load "spikes/$$NAME/run.lisp" </dev/null
