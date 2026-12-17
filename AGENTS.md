# Agent Instructions

r0man's GNU Guix channel: packages under `modules/r0man/guix/packages`,
system services under `modules/r0man/guix/services` and Home services under
`modules/r0man/guix/home/services`.  Issues are tracked with Beads; see the
generated section below.

## Running the Tests

Run the tests from the development environment of `./guix.scm`, using the
pinned Guix and nonguix channels in `.guix/channels.scm`.  `scripts/guix-dev`
enters that environment and exposes the pinned channel modules (such as
`nonguix`) to Guile inside it; plain `guix shell -D -f ./guix.scm` does not
automatically put those modules on the shell's `GUILE_LOAD_PATH`.

```bash
# Once, in a fresh checkout:
./scripts/guix-dev -- sh -c './bootstrap && ./configure'

# Unit tests (UNIT_TESTS in Makefile.am):
./scripts/guix-dev -- make check

# Some unit test files only:
./scripts/guix-dev -- make check TESTS="tests/r0man/guix/services/gascity.scm tests/r0man/guix/services/gascity/home.scm"
```

System tests boot the service in a VM; they need the Guix daemon and QEMU, so
`make check` does not run them.

```bash
# Every system test (SYSTEM_TEST_FILES in Makefile.am):
./scripts/guix-dev -- make check-system

# The system tests of one file:
./scripts/guix-dev -- make check-system SYSTEM_TEST_FILES=tests/r0man/guix/services/gascity/system.scm
```

The Gas City services also have container smoke tests (Home and system; they
fall back to a VM) and a schema drift check.  Home inside a system is covered
by the VM test `tests/r0man/guix/services/gascity/home-system.scm` of
`make check-system`.

```bash
make check-gascity-containers   # or check-gascity-home-container,
                                # check-gascity-system-container
make check-gascity-schemas
```

**Before committing a change to a Guix Home or system service** (its module,
its records, the programs it generates, or its tests), run BOTH the unit tests
and the system tests that cover it (`make check-system` for its
`SYSTEM_TEST_FILES` entry, plus `make check-gascity-containers` for Gas City),
and commit only when they pass.  Report the commands and their results.

<!-- BEGIN BEADS INTEGRATION v:1 profile:minimal hash:46cd31e7 -->
## Beads Issue Tracker

This project uses **bd (beads)** for issue tracking. Run `bd prime` to see full workflow context and commands.

### Quick Reference

```bash
bd ready              # Find available work
bd show <id>          # View issue details
bd update <id> --claim  # Claim work
bd close <id>         # Complete work
```

### Rules

- Use `bd` for ALL task tracking — do NOT use TodoWrite, TaskCreate, or markdown TODO lists
- Run `bd prime` for detailed command reference and session close protocol
- Use `bd remember` for persistent knowledge — do NOT use MEMORY.md files

**Architecture in one line:** issues live in a local Dolt DB; sync uses `refs/dolt/data` on your git remote; `.beads/issues.jsonl` is a passive export. See https://github.com/gastownhall/beads/blob/main/docs/core-concepts/sync-concepts.md for details and anti-patterns.

## Agent Context Profiles

The managed Beads block is task-tracking guidance, not permission to override repository, user, or orchestrator instructions.

- **Conservative (default)**: Use `bd` for task tracking. Do not run git commits, git pushes, or Dolt remote sync unless explicitly asked. At handoff, report changed files, validation, and suggested next commands.
- **Minimal**: Keep tool instruction files as pointers to `bd prime`; use the same conservative git policy unless active instructions say otherwise.
- **Team-maintainer**: Only when the repository explicitly opts in, agents may close beads, run quality gates, commit, and push as part of session close. A current "do not commit" or "do not push" instruction still wins.

## Session Completion

This protocol applies when ending a Beads implementation workflow. It is subordinate to explicit user, repository, and orchestrator instructions.

1. **File issues for remaining work** - Create beads for anything that needs follow-up
2. **Run quality gates** (if code changed) - Tests, linters, builds
3. **Update issue status** - Close finished work, update in-progress items
4. **Handle git/sync by active profile**:
   ```bash
   # Conservative/minimal/default: report status and proposed commands; wait for approval.
   git status

   # Team-maintainer opt-in only, unless current instructions forbid it:
   git pull --rebase
   bd dolt push
   git push
   git status
   ```
5. **Hand off** - Summarize changes, validation, issue status, and any blocked sync/commit/push step

**Critical rules:**
- Explicit user or orchestrator instructions override this Beads block.
- Do not commit or push without clear authority from the active profile or the current user request.
- If a required sync or push is blocked, stop and report the exact command and error.
<!-- END BEADS INTEGRATION -->

