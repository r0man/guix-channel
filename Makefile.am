bin_SCRIPTS =
noinst_SCRIPTS = \
  scripts/github-actions-vm-smoke-test \
  scripts/guix-dev

# Handle substitution of fully-expanded Autoconf variables.
do_subst = $(SED)					\
  -e 's,[@]GUILE[@],$(GUILE),g'				\
  -e 's,[@]guilemoduledir[@],$(guilemoduledir),g'	\
  -e 's,[@]guileobjectdir[@],$(guileobjectdir),g'	\
  -e 's,[@]localedir[@],$(localedir),g'

nodist_noinst_SCRIPTS = \
  pre-inst-env

GOBJECTS = $(SOURCES:%.scm=%.go)

moddir=$(prefix)/share/guile/site/$(GUILE_EFFECTIVE_VERSION)
godir=$(libdir)/guile/$(GUILE_EFFECTIVE_VERSION)/site-ccache
ccachedir=$(libdir)/guile/$(GUILE_EFFECTIVE_VERSION)/site-ccache

nobase_mod_DATA = $(SOURCES) $(NOCOMP_SOURCES)
nobase_go_DATA = $(GOBJECTS)

# Make sure source files are installed first, so that the mtime of
# installed compiled files is greater than that of installed source
# files.  See
# <http://lists.gnu.org/archive/html/guile-devel/2010-07/msg00125.html>
# for details.
guile_install_go_files = install-nobase_goDATA
$(guile_install_go_files): install-nobase_modDATA

GUILE_WARNINGS = -Wunbound-variable -Warity-mismatch -Wformat
SUFFIXES = .scm .go
.scm.go:
	$(AM_V_GEN)$(top_builddir)/pre-inst-env $(GUILE_TOOLS) compile $(GUILE_WARNINGS) -L "$(top_srcdir)/modules" -o "$@" "$<"

NOCOMP_SOURCES = \
  modules/r0man/guix/files/gnu-head.svg

SOURCES = \
  modules/r0man/guix/github-api.scm \
  modules/r0man/guix/github-app.scm \
  modules/r0man/guix/home/services/gascity.scm \
  modules/r0man/guix/home/services/github-actions.scm \
  modules/r0man/guix/packages/bootloader.scm \
  modules/r0man/guix/packages/claude.scm \
  modules/r0man/guix/packages/clojure.scm \
  modules/r0man/guix/packages/container.scm \
  modules/r0man/guix/packages/cpp.scm \
  modules/r0man/guix/packages/curl.scm \
  modules/r0man/guix/packages/display-managers.scm \
  modules/r0man/guix/packages/emacs.scm \
  modules/r0man/guix/packages/golang-charm.scm \
  modules/r0man/guix/packages/golang-dolthub.scm \
  modules/r0man/guix/packages/golang-maths.scm \
  modules/r0man/guix/packages/golang-web.scm \
  modules/r0man/guix/packages/golang-xyz.scm \
  modules/r0man/guix/packages/herdr.scm \
  modules/r0man/guix/packages/java.scm \
  modules/r0man/guix/packages/lisp.scm \
  modules/r0man/guix/packages/node.scm \
  modules/r0man/guix/packages/opencode.scm \
  modules/r0man/guix/packages/pi.scm \
  modules/r0man/guix/packages/task-management.scm \
  modules/r0man/guix/packages/terminals.scm \
  modules/r0man/guix/packages/wm.scm \
  modules/r0man/guix/services/gascity.scm \
  modules/r0man/guix/services/gascity/records.scm \
  modules/r0man/guix/services/gascity/script.scm \
  modules/r0man/guix/services/github-actions.scm \
  modules/r0man/guix/services/github-actions-vm.scm \
  modules/r0man/guix/services/github-actions-vm-mint.scm \
  modules/r0man/guix/services/github-app-token.scm \
  modules/r0man/guix/services/github-token.scm \
  modules/r0man/guix/toml.scm

# Regular, fast SRFI-64 tests — run by `make check`.
UNIT_TESTS = \
  tests/r0man/guix/github-app.scm \
  tests/r0man/guix/packages/smoke.scm \
  tests/r0man/guix/services/github-actions-vm.scm \
  tests/r0man/guix/services/runner-script.scm \
  tests/r0man/guix/services/github-actions-token-mint.scm \
  tests/r0man/guix/services/github-actions.scm \
  tests/r0man/guix/services/github-app-token.scm \
  tests/r0man/guix/services/github-token.scm \
  tests/r0man/guix/services/gascity.scm \
  tests/r0man/guix/services/gascity-activation.scm \
  tests/r0man/guix/services/gascity-files.scm \
  tests/r0man/guix/services/gascity-lifecycle.scm \
  tests/r0man/guix/services/gascity-home.scm \
  tests/r0man/guix/services/gascity-records.scm \
  tests/r0man/guix/services/gascity-toml.scm \
  tests/r0man/guix/services/smoke.scm

# VM-based tests — run by `make check-system`.  Each file is loaded by
# build-aux/run-system-tests.scm, and every `system-test' object it
# defines is built and run.
SYSTEM_TEST_FILES = \
  tests/r0man/guix/services/gascity-system.scm \
  tests/r0man/guix/services/github-actions-system.scm \
  tests/r0man/guix/services/github-actions-vm-system.scm

TESTS = $(UNIT_TESTS)

# `make check' also guards the generated record module against schema drift:
# `records.scm' is a pure function of docs/reference/schema/*.json, and a
# stale copy would silently expose fields the service no longer has (or miss
# new ones).  The check is cheap (no build, no network).
check-local: check-gascity-records

TEST_EXTENSIONS = .scm
SCM_LOG_DRIVER =                                                \
  $(top_builddir)/pre-inst-env                                  \
  $(GUILE) --no-auto-compile -e main                            \
      $(top_srcdir)/build-aux/test-driver.scm

# Tell 'build-aux/test-driver.scm' to display only source file names,
# not individual test names.
AM_SCM_LOG_DRIVER_FLAGS = --brief=yes

AM_SCM_LOG_FLAGS = --no-auto-compile -L "$(top_srcdir)"

AM_TESTS_ENVIRONMENT = abs_top_srcdir="$(abs_top_srcdir)"

ACLOCAL_AMFLAGS = -I m4

EXTRA_DIST =					\
  bootstrap					\
  examples/gascity/bright-lights-home.scm	\
  examples/gascity/bright-lights-system.scm	\
  examples/gascity/github-app.scm		\
  examples/gascity/github-machine-user.scm	\
  examples/gascity/home.scm			\
  examples/gascity/system.scm			\
  scripts/gascity-container-smoke-test		\
  tests/r0man/guix/services/gascity-container.scm	\
  tests/r0man/guix/services/gascity-parity-home.scm	\
  scripts/gascity-home-container			\
  scripts/gascity-system-container		\
  scripts/github-actions-vm-smoke-test		\
  scripts/guix-dev				\
  scripts/install-guix-ci.sh			\
  scripts/generate-gascity-records.scm		\
  docs/gascity-service.org				\
  docs/reference/schema/city-schema.json		\
  docs/reference/schema/pack-schema.json		\
  pre-inst-env.in				\
  build-aux/test-driver.scm			\
  m4/guile.m4					\
  .guix-channel					\
  .guix/channels.scm				\
  .guix-authorizations				\
  .gitignore					\
  README.org					\
  $(SOURCES)					\
  $(NOCOMP_SOURCES)				\
  $(UNIT_TESTS)					\
  $(SYSTEM_TEST_FILES)

# No-op when no system tests are defined.  The recipe is kept so the
# target exists and matches the convention used in other channels.
check-system:
	@if test -z "$(SYSTEM_TEST_FILES)"; then				\
	  echo "make check-system: no system tests defined; skipping.";		\
	else									\
	  $(top_builddir)/pre-inst-env $(GUILE) --no-auto-compile		\
	    -L "$(top_srcdir)" -L "$(top_srcdir)/modules"			\
	    "$(top_srcdir)/build-aux/run-system-tests.scm"			\
	    $(SYSTEM_TEST_FILES);				\
	fi
.PHONY: check-system

# Regenerate the committed module of Gas City leaf records from the JSON
# schemas under docs/reference/schema/.  The generator resolves its own
# location, so the default output is the committed module in the source tree.
generate-gascity-records:
	$(AM_V_GEN)$(GUILE) --no-auto-compile \
	  "$(top_srcdir)/scripts/generate-gascity-records.scm"
.PHONY: generate-gascity-records

# CI regeneration check: regenerate to a temporary file and fail when the
# committed module has drifted from the schemas.
check-gascity-records:
	$(AM_V_GEN)tmp="$$(mktemp)";					\
	trap 'rm -f "$$tmp"' EXIT;					\
	$(GUILE) --no-auto-compile					\
	  "$(top_srcdir)/scripts/generate-gascity-records.scm" "$$tmp";	\
	if diff -u "$(top_srcdir)/modules/r0man/guix/services/gascity/records.scm" "$$tmp"; then \
	  echo "check-gascity-records: committed module is up to date";	\
	else									\
	  echo "check-gascity-records: DRIFT; run 'make generate-gascity-records'";\
	  exit 1;							\
	fi
.PHONY: check-gascity-records

# Opt-in container smoke test for the Home Gas City service.  It builds and
# runs examples/gascity/home.scm with `guix home container', which needs the
# Guix daemon and unprivileged user namespaces, so it is deliberately NOT part
# of `make check'.
check-gascity-home-container:
	@echo "Running the Home Gas City container smoke test (needs the Guix daemon and user namespaces)..."
	$(top_srcdir)/scripts/gascity-container-smoke-test home
.PHONY: check-gascity-home-container

# Opt-in interactive demo: boot the ephemeral bright-lights city in a
# `guix home container' and drop into a login shell where the supervisor is
# already up.  Deliberately NOT part of `make check': it needs the Guix
# daemon, unprivileged user namespaces and the network.
run-gascity-home-container:
	@echo "Running the interactive bright-lights Home container demo..."
	$(top_srcdir)/scripts/gascity-home-container
.PHONY: run-gascity-home-container

# Opt-in interactive demo: boot the ephemeral bright-lights city in a rootless
# `guix system vm' (or, with `--container', a `sudo guix system container')
# with the host Claude Code state exposed read-only.  Deliberately NOT part of
# `make check': it builds and boots a full system image and needs the Guix
# daemon (and QEMU).
run-gascity-system-container:
	@echo "Running the interactive bright-lights system demo..."
	$(top_srcdir)/scripts/gascity-system-container
.PHONY: run-gascity-system-container

# Opt-in smoke test for the machine-wide Gas City service.  It builds
# tests/r0man/guix/services/gascity-container.scm and boots it, first as a
# container and, where the host cannot map a uid range, as a QEMU VM.  Like the
# Home target it is deliberately NOT part of `make check', as it needs the Guix
# daemon (and, for the VM fallback, QEMU).
check-gascity-system-container:
	@echo "Running the system Gas City container smoke test (needs the Guix daemon; falls back to a VM)..."
	$(top_srcdir)/scripts/gascity-container-smoke-test system
.PHONY: check-gascity-system-container

# Run both Gas City smoke tests: the Home container, then the system
# container/VM.
check-gascity-containers:
	@echo "Running all Gas City container smoke tests (needs the Guix daemon; falls back to a VM)..."
	$(top_srcdir)/scripts/gascity-container-smoke-test all
.PHONY: check-gascity-containers

clean-go:
	-$(RM) $(GOBJECTS)
.PHONY: clean-go

CLEANFILES =					\
  $(GOBJECTS)					\
  $(UNIT_TESTS:tests/%.scm=%.log)		\
  $(UNIT_TESTS:tests/%.scm=%.trs)		\
  $(SYSTEM_TEST_FILES:tests/%.scm=%.log)	\
  $(SYSTEM_TEST_FILES:tests/%.scm=%.trs)
