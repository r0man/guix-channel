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

# The suffix rule rebuilds a module when its own source changes.  Guile also
# inlines small procedures and expands macros of the modules a module
# imports, so a compiled Gas City module is stale when one of those changes
# (a helper of fields.scm lives on, in its old form, in records.go).  These
# prerequisites follow the `#:use-module' graph of the Gas City modules.
gascity_dir = modules/r0man/guix/services/gascity

$(gascity_dir)/fields.go: modules/r0man/guix/toml.scm

$(gascity_dir)/records/operations.go $(gascity_dir)/records/services.go: \
  modules/r0man/guix/toml.scm $(gascity_dir)/fields.scm

$(gascity_dir)/records.go: \
  modules/r0man/guix/toml.scm $(gascity_dir)/fields.scm \
  $(gascity_dir)/records/operations.scm

modules/r0man/guix/services/gascity.go: \
  modules/r0man/guix/toml.scm $(gascity_dir)/fields.scm \
  $(gascity_dir)/records.scm $(gascity_dir)/records/operations.scm \
  $(gascity_dir)/records/services.scm $(gascity_dir)/script.scm

modules/r0man/guix/home/services/gascity.go: \
  modules/r0man/guix/services/gascity.scm modules/r0man/guix/toml.scm \
  $(gascity_dir)/fields.scm $(gascity_dir)/records.scm \
  $(gascity_dir)/records/operations.scm $(gascity_dir)/records/services.scm \
  $(gascity_dir)/script.scm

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
  modules/r0man/guix/services/gascity/fields.scm \
  modules/r0man/guix/services/gascity/records.scm \
  modules/r0man/guix/services/gascity/records/operations.scm \
  modules/r0man/guix/services/gascity/records/services.scm \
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
  tests/r0man/guix/services/gascity-records-operations.scm \
  tests/r0man/guix/services/gascity-records-services.scm \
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
  examples/gascity/bright-lights-common.scm	\
  examples/gascity/bright-lights-home.scm	\
  examples/gascity/bright-lights-system.scm	\
  examples/gascity/github-app.scm		\
  examples/gascity/github-machine-user.scm	\
  examples/gascity/home.scm			\
  examples/gascity/system.scm			\
  scripts/gascity-container-smoke-test		\
  tests/r0man/guix/services/gascity-container.scm	\
  tests/r0man/guix/services/gascity-home-system-container.scm	\
  tests/r0man/guix/services/gascity-parity-home.scm	\
  scripts/gascity-demo-lib.sh			\
  scripts/gascity-home-container			\
  scripts/gascity-system-container		\
  scripts/github-actions-vm-smoke-test		\
  scripts/guix-dev				\
  scripts/install-guix-ci.sh			\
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

# The Gas City JSON schemas under docs/reference/schema/ are copies of the ones
# in the source of the service's default `gc' package (the `package' default of
# <gascity-supervisor-configuration>); the records test checks the hand-written
# records against them.  Both targets build that source with `guix build -S',
# which needs the Guix daemon, so they are deliberately NOT part of
# `make check'.
GASCITY_SCHEMA_PACKAGE = gascity-next
GASCITY_SCHEMAS = city-schema.json pack-schema.json
gascity_schema_dir = docs/reference/schema

# A GASCITY_SOURCE from the environment is used as it is, for the reason
# `check-gascity-gc' takes GASCITY_GC (see below): the `guix' of the
# development shell may be another revision than the one that knows the
# channel's packages.  Resolve it with the outer guix:
#
#   GASCITY_SOURCE="$(guix build -L modules -S gascity-next)" \
#     guix shell -D -f ./guix.scm -- make check-gascity-schemas
gascity_schema_source =							\
  source="$${GASCITY_SOURCE:-}";					\
  if test -z "$$source"; then						\
    source="$$(guix build -L "$(abs_top_srcdir)/modules"		\
                 -S $(GASCITY_SCHEMA_PACKAGE))" || exit 1;		\
  fi;									\
  test -d "$$source/$(gascity_schema_dir)" || {				\
    echo "$$source: no $(gascity_schema_dir) directory" >&2; exit 1; }

check-gascity-schemas:
	@$(gascity_schema_source);					\
	status=0;							\
	for schema in $(GASCITY_SCHEMAS); do				\
	  diff -u "$(top_srcdir)/$(gascity_schema_dir)/$$schema"	\
	    "$$source/$(gascity_schema_dir)/$$schema" || status=1;	\
	done;								\
	if test $$status -eq 0; then					\
	  echo "check-gascity-schemas: the schemas match $(GASCITY_SCHEMA_PACKAGE)"; \
	else								\
	  echo "check-gascity-schemas: DRIFT from $(GASCITY_SCHEMA_PACKAGE);" \
	       "run 'make update-gascity-schemas'" >&2;			\
	fi;								\
	exit $$status
.PHONY: check-gascity-schemas

# The records test loads a maximal city in the real `gc', but only in the gc
# the records model; with another gc on PATH, or none, it skips those tests.
# This target builds that gc and runs the test with it, and fails when the
# tests cannot run (GASCITY_GC_REQUIRED turns the skip into a failure).  Like
# the schema targets it needs the Guix daemon, so it is not part of
# `make check'.
#
# The `guix' of the development shell is the one ./guix.scm provides, which
# may be another revision than the one that built the channel's packages and
# would then build gc from scratch.  So a GASCITY_GC from the environment is
# used as it is; build it with the outer guix:
#
#   GASCITY_GC="$(guix build -L modules gascity-next)/bin/gc" \
#     guix shell -D -f ./guix.scm -- make check-gascity-gc
check-gascity-gc:
	@gc="$${GASCITY_GC:-}";						\
	if test -z "$$gc"; then						\
	  gc="$$(guix build -L "$(abs_top_srcdir)/modules"		\
	           $(GASCITY_SCHEMA_PACKAGE))/bin/gc" || exit 1;	\
	fi;								\
	test -x "$$gc" || { echo "$$gc: not executable" >&2; exit 1; };	\
	echo "check-gascity-gc: validating with $$gc";			\
	GASCITY_GC="$$gc" GASCITY_GC_REQUIRED=1				\
	  $(MAKE) $(AM_MAKEFLAGS) check					\
	    TESTS=tests/r0man/guix/services/gascity-records.scm
.PHONY: check-gascity-gc

update-gascity-schemas:
	@$(gascity_schema_source);					\
	for schema in $(GASCITY_SCHEMAS); do				\
	  install -m 644 "$$source/$(gascity_schema_dir)/$$schema"	\
	    "$(top_srcdir)/$(gascity_schema_dir)/$$schema" || exit 1;	\
	done;								\
	echo "update-gascity-schemas: copied the schemas of $(GASCITY_SCHEMA_PACKAGE)"
.PHONY: update-gascity-schemas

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

# Opt-in interactive demo: boot the ephemeral bright-lights city in a
# `sudo guix system container' (or, with `--vm', a rootless `guix system vm')
# with the host's ~/.claude, ~/.claude.json and ~/.pi shared read-write.
# Deliberately NOT part of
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

# Opt-in smoke test for the Home Gas City service in a home that another
# account builds (guix-channel-qpb.12): boots
# tests/r0man/guix/services/gascity-home-system-container.scm, whose user
# alice gets the Home service through guix-home-service-type, and checks
# that her supervisor uses her own paths.  Not part of `make check'.
check-gascity-home-system-container:
	@echo "Running the Home-in-system Gas City smoke test (needs the Guix daemon; falls back to a VM)..."
	$(top_srcdir)/scripts/gascity-container-smoke-test home-system
.PHONY: check-gascity-home-system-container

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
