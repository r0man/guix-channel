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
  modules/r0man/guix/home/services/gascity.scm \
  modules/r0man/guix/home/services/github.scm \
  modules/r0man/guix/packages/bootloader.scm \
  modules/r0man/guix/packages/claude.scm \
  modules/r0man/guix/packages/clojure.scm \
  modules/r0man/guix/packages/container.scm \
  modules/r0man/guix/packages/cpp.scm \
  modules/r0man/guix/packages/curl.scm \
  modules/r0man/guix/packages/display-managers.scm \
  modules/r0man/guix/packages/emacs.scm \
  modules/r0man/guix/packages/github-actions.scm \
  modules/r0man/guix/packages/golang-charm.scm \
  modules/r0man/guix/packages/golang-dolthub.scm \
  modules/r0man/guix/packages/golang-maths.scm \
  modules/r0man/guix/packages/golang-web.scm \
  modules/r0man/guix/packages/golang-xyz.scm \
  modules/r0man/guix/packages/herdr.scm \
  modules/r0man/guix/packages/hex.scm \
  modules/r0man/guix/packages/java.scm \
  modules/r0man/guix/packages/lisp.scm \
  modules/r0man/guix/packages/node.scm \
  modules/r0man/guix/packages/opencode.scm \
  modules/r0man/guix/packages/pi.scm \
  modules/r0man/guix/packages/rust-crates.scm \
  modules/r0man/guix/packages/rust-sources.scm \
  modules/r0man/guix/packages/task-management.scm \
  modules/r0man/guix/packages/terminals.scm \
  modules/r0man/guix/packages/wm.scm \
  modules/r0man/guix/services/gascity.scm \
  modules/r0man/guix/services/gascity/activation.scm \
  modules/r0man/guix/services/gascity/dolt-config.scm \
  modules/r0man/guix/services/gascity/fields.scm \
  modules/r0man/guix/services/gascity/provision.scm \
  modules/r0man/guix/services/gascity/records.scm \
  modules/r0man/guix/services/gascity/records/agents.scm \
  modules/r0man/guix/services/gascity/records/operations.scm \
  modules/r0man/guix/services/gascity/records/pack.scm \
  modules/r0man/guix/services/gascity/records/providers.scm \
  modules/r0man/guix/services/gascity/records/rigs.scm \
  modules/r0man/guix/services/gascity/records/root.scm \
  modules/r0man/guix/services/gascity/records/services.scm \
  modules/r0man/guix/services/gascity/records/storage.scm \
  modules/r0man/guix/services/gascity/runner.scm \
  modules/r0man/guix/services/gascity/script.scm \
  modules/r0man/guix/services/github.scm \
  modules/r0man/guix/services/github/actions.scm \
  modules/r0man/guix/services/github/actions/api.scm \
  modules/r0man/guix/services/github/actions/registration-token.scm \
  modules/r0man/guix/services/github/actions/vm.scm \
  modules/r0man/guix/services/github/api.scm \
  modules/r0man/guix/services/github/app.scm \
  modules/r0man/guix/services/github/app/api.scm \
  modules/r0man/guix/services/github/token.scm \
  modules/r0man/guix/toml.scm \
  modules/r0man/guix/toml/configuration.scm

# Guile inlines procedures and expands macros across modules, so the Gas
# City modules are compiled together: a change to any of them rebuilds all of
# them, instead of maintaining an import graph by hand.
gascity_sources = \
  modules/r0man/guix/toml.scm \
  modules/r0man/guix/toml/configuration.scm \
  modules/r0man/guix/home/services/gascity.scm \
  modules/r0man/guix/services/gascity.scm \
  modules/r0man/guix/services/gascity/activation.scm \
  modules/r0man/guix/services/gascity/dolt-config.scm \
  modules/r0man/guix/services/gascity/fields.scm \
  modules/r0man/guix/services/gascity/provision.scm \
  modules/r0man/guix/services/gascity/records.scm \
  modules/r0man/guix/services/gascity/runner.scm \
  modules/r0man/guix/services/gascity/script.scm \
  modules/r0man/guix/services/gascity/records/agents.scm \
  modules/r0man/guix/services/gascity/records/operations.scm \
  modules/r0man/guix/services/gascity/records/pack.scm \
  modules/r0man/guix/services/gascity/records/providers.scm \
  modules/r0man/guix/services/gascity/records/rigs.scm \
  modules/r0man/guix/services/gascity/records/root.scm \
  modules/r0man/guix/services/gascity/records/services.scm \
  modules/r0man/guix/services/gascity/records/storage.scm

$(gascity_sources:.scm=.go): $(gascity_sources)

# Likewise for the GitHub modules.
github_sources = \
  modules/r0man/guix/home/services/github.scm \
  modules/r0man/guix/services/github.scm \
  modules/r0man/guix/services/github/actions.scm \
  modules/r0man/guix/services/github/actions/api.scm \
  modules/r0man/guix/services/github/actions/registration-token.scm \
  modules/r0man/guix/services/github/actions/vm.scm \
  modules/r0man/guix/services/github/api.scm \
  modules/r0man/guix/services/github/app.scm \
  modules/r0man/guix/services/github/app/api.scm \
  modules/r0man/guix/services/github/token.scm

$(github_sources:.scm=.go): $(github_sources)

# Regular, fast SRFI-64 tests — run by `make check`.
UNIT_TESTS = \
  tests/r0man/guix/packages/smoke.scm \
  tests/r0man/guix/services/gascity.scm \
  tests/r0man/guix/services/gascity/activation.scm \
  tests/r0man/guix/services/gascity/files.scm \
  tests/r0man/guix/services/gascity/lifecycle.scm \
  tests/r0man/guix/services/gascity/home.scm \
  tests/r0man/guix/services/gascity/records.scm \
  tests/r0man/guix/services/gascity/records/operations.scm \
  tests/r0man/guix/services/gascity/records/services.scm \
  tests/r0man/guix/services/github/actions.scm \
  tests/r0man/guix/services/github/actions/api.scm \
  tests/r0man/guix/services/github/actions/registration-token.scm \
  tests/r0man/guix/services/github/actions/runner-script.scm \
  tests/r0man/guix/services/github/actions/vm.scm \
  tests/r0man/guix/services/github/app.scm \
  tests/r0man/guix/services/github/app/api.scm \
  tests/r0man/guix/services/github/home.scm \
  tests/r0man/guix/services/github/token.scm \
  tests/r0man/guix/services/smoke.scm \
  tests/r0man/guix/toml.scm \
  tests/r0man/guix/toml/configuration.scm

# VM-based tests — run by `make check-system`.  Each file is loaded by
# build-aux/run-system-tests.scm, and every `system-test' object it
# defines is built and run.
SYSTEM_TEST_FILES = \
  tests/r0man/guix/services/gascity/system.scm \
  tests/r0man/guix/services/gascity/home-system.scm \
  tests/r0man/guix/services/github/actions/system.scm \
  tests/r0man/guix/services/github/actions/vm-system.scm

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
  examples/gascity/common.scm			\
  examples/gascity/bright-lights-system.scm	\
  examples/gascity/github-app.scm		\
  examples/gascity/github-machine-user.scm	\
  examples/gascity/home.scm			\
  examples/gascity/home-split.scm		\
  examples/gascity/system.scm			\
  scripts/gascity/container-smoke-test		\
  tests/r0man/guix/services/gascity/container.scm	\
  tests/r0man/guix/services/gascity/parity-home.scm	\
  tests/r0man/guix/services/gascity/stop-home.scm	\
  tests/r0man/guix/services/gascity/system-support.scm	\
  tests/r0man/guix/services/gascity/test-support.scm	\
  tests/r0man/guix/services/github/test-support.scm	\
  tests/r0man/guix/toml/support.scm			\
  scripts/gascity/demo-lib.sh			\
  scripts/gascity/home-container			\
  scripts/gascity/system-container		\
  scripts/github-actions-vm-smoke-test		\
  scripts/guix-dev				\
  scripts/install-guix-ci.sh			\
  docs/gascity-service.org				\
  docs/toml.org						\
  build-aux/update-gascity-field-reference.scm		\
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

# The Gas City targets below (schema maintenance, container and VM smoke
# tests, demos) need the Guix daemon, and some QEMU, so they are not part of
# `make check'.
#
# docs/reference/schema/ holds copies of the JSON schemas in the source of
# the service's default gc package.  The targets build that source unless
# GASCITY_SOURCE is set; set it with the outer guix when the development
# shell's guix is another revision:
#
#   GASCITY_SOURCE="$(guix build -L modules -S gascity)" \
#     guix shell -D -f ./guix.scm -- make check-gascity-schemas
GASCITY_SCHEMA_PACKAGE = gascity
GASCITY_SCHEMAS = city-schema.json pack-schema.json
gascity_schema_dir = docs/reference/schema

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

update-gascity-schemas:
	@$(gascity_schema_source);					\
	for schema in $(GASCITY_SCHEMAS); do				\
	  install -m 644 "$$source/$(gascity_schema_dir)/$$schema"	\
	    "$(top_srcdir)/$(gascity_schema_dir)/$$schema" || exit 1;	\
	done;								\
	echo "update-gascity-schemas: copied the schemas of $(GASCITY_SCHEMA_PACKAGE)"
.PHONY: update-gascity-schemas

check-gascity-home-container:
	@echo "Running the Home Gas City container smoke test (needs the Guix daemon and user namespaces)..."
	$(top_srcdir)/scripts/gascity/container-smoke-test home
.PHONY: check-gascity-home-container

run-gascity-home-container:
	@echo "Running the interactive bright-lights Home container demo..."
	$(top_srcdir)/scripts/gascity/home-container
.PHONY: run-gascity-home-container

run-gascity-system-container:
	@echo "Running the interactive bright-lights system demo..."
	$(top_srcdir)/scripts/gascity/system-container
.PHONY: run-gascity-system-container

check-gascity-system-container:
	@echo "Running the system Gas City container smoke test (needs the Guix daemon; falls back to a VM)..."
	$(top_srcdir)/scripts/gascity/container-smoke-test system
.PHONY: check-gascity-system-container

check-gascity-containers:
	@echo "Running all Gas City container smoke tests (needs the Guix daemon; falls back to a VM)..."
	$(top_srcdir)/scripts/gascity/container-smoke-test all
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
