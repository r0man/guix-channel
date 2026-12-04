# Plan: a complete TOML library and `define-configuration` for Gas City

Status: done, 2026-12-04, on branch `gascity-service` (not committed). Results are at the bottom.

## Goal

1. `(r0man guix toml)` can express every TOML document a Guix service
   practically needs, and never emits invalid TOML.
2. `(r0man guix toml configuration)` works with Guix's `define-configuration`,
   so a TOML-configured service is written the way the Guix blog post
   [Demystifying complex configurations][blog] describes.
3. The Gas City records use `define-configuration`.
4. A second TOML-configured service (planned) can be built on the same
   library from its first commit.

[blog]: https://guix.gnu.org/en/blog/2026/demystifying-complex-configurations/

## Where things stand

| Piece | File | State |
|---|---|---|
| TOML tree and emitter | `modules/r0man/guix/toml.scm` | Generic, no Gas City dependency |
| Field serializers, error context, `extra-config` merge | `modules/r0man/guix/toml/configuration.scm` | Generic; service name, field-name map and identity fields are parameters |
| Gas City field helpers | `modules/r0man/guix/services/gascity/fields.scm` | `gascity-serialize-*` are thin wrappers over the generic ones; validators, Go durations and the secret guard are Gas City specific |
| Gas City records | `gascity/records.scm`, `records/operations.scm`, `records/services.scm`, `services/gascity.scm` | 80 records with `define-record-type*`, each with a hand-written `->toml` |
| Tests | `tests/r0man/guix/toml.scm`, `tests/r0man/guix/toml/configuration.scm`, `tests/r0man/guix/services/gascity/**` | 1452 pass, 8 skip |

Sizes that drive the estimate: about 590 fields, about 90 hand-written
cross-field checks, about 7,400 lines of record code, about 4,500 lines of
record tests, and a hand-written field reference of about 3,000 lines in
`docs/gascity-service.org`.

Run the tests with:

```bash
guix shell -D -f ./guix.scm -- make check
```

Always build and test inside that shell. It uses Guile 3.0.11; the home
profile has 3.0.9, and under it the tests that evaluate gexps fail for an
environment reason.

## Decisions needed before phase 4

These do not block phases 1 to 3.

1. **Error messages.** With `define-configuration`, a wrong field type is
   reported when the record is constructed, with Guix's standard message.
   Today it is reported at serialization, with a path such as
   `gascity: city 'c': rigs[0] 'app': field …`. Either accept Guix's messages
   for type errors (mechanical migration, many test expectations change), or
   keep today's messages by giving every field a custom sanitizer (more code,
   less benefit). Recommended: accept Guix's messages for type errors and
   keep the path-style messages for the checks that stay in serialization
   (enums, ranges, durations, cross-field rules).
2. **Unset marker.** Fields default to the symbol `unset` today;
   `define-configuration` `maybe-` fields default to `%unset-value`. The
   serializers accept both. Recommended: switch defaults to `%unset-value`,
   keep accepting `'unset` in user input.
3. **Documentation.** Either generate the field reference from the field
   docstrings, or keep `docs/gascity-service.org` hand-written. Recommended:
   generate it, since each field needs a docstring anyway.

## Phase 1: close the TOML gaps

Scope: `modules/r0man/guix/toml.scm` and `tests/r0man/guix/toml.scm`. No
change to Gas City. Tracked as `guix-channel-i9ys`.

- **Datetimes.** Add a value for the four TOML kinds: offset date-time, local
  date-time, local date, local time. Accept SRFI-19 dates and times, and a
  validated RFC 3339 string for the cases SRFI-19 cannot express.
- **Special floats.** Emit `inf`, `-inf` and `nan` rather than Guile's
  `+inf.0`, `-inf.0` and `+nan.0`.
- **Gexp values.** Today a gexp is always wrapped in quotes and not escaped,
  so it can only be a string without `"` or `\`. Escape gexp strings at build
  time, and add an explicit raw-value wrapper for a gexp that produces a
  number or boolean.
- **Validity checks.** Raise on a field and a table (or array of tables) with
  the same key in one table, on a table declared twice, on an integer outside
  the signed 64-bit range, and on anything in a node list that is not a node.
  The last one is silently dropped today.
- **Errors.** Raise `formatted-message` conditions instead of plain `error`,
  so Guix reports them like any other configuration error.
- **Nodes as records.** Replace the tagged lists with records, so a malformed
  node is caught where it is built.

Out of scope, because they change spelling and not meaning: comments, literal
and multi-line strings, hexadecimal, octal and binary integers, dotted keys.

Done when: the TOML tests cover each item above, every emitted document in
the test suite parses with a real TOML parser (add a round-trip check using
Python's `tomllib`, skipped when Python is missing), and the Gas City golden
tests still pass unchanged.

## Phase 2: `define-configuration` support

Scope: `modules/r0man/guix/toml/configuration.scm` and its tests.

- **`serialize-toml-configuration CONFIG FIELDS`.** Walk the generated
  `*-fields` list, call each field's serializer with the TOML key and the
  value, and append the node lists. Guix's `serialize-configuration` cannot
  be used: it concatenates strings.
- **Key naming.** Derive the TOML key from the field name: `-` becomes `_`,
  a trailing `?` is dropped. Exceptions come from an override table, which
  replaces today's `%toml-field-names`. Examples from Gas City: `agents` is
  `agent`, `replace?` is `_replace`.
- **Type serializers.** Provide the serializers under the names
  `define-configuration` looks for, given a prefix: `serialize-string`,
  `serialize-maybe-string`, `serialize-boolean`, `serialize-integer`,
  `serialize-list-of-strings`, and so on, with the matching `maybe-`
  predicates.
- **Nested records.** A macro that, for a child configuration, defines the
  predicate and serializer for it as a table, as a list (array of tables)
  and as an alist of named tables.
- **Parameterized types.** Helpers that define a field type for an
  enumeration and for a bounded integer, so the allowed values live in the
  type and not in each record's serializer.
- **Escape hatch.** A standard `extra-config` field type that is merged with
  `toml-merge-extra-config` and skipped by the per-field walk.

Done when: a test defines a small three-level service with
`define-configuration` only, with no hand-written `->toml`, and gets the
expected TOML, the expected error paths, and working `extra-config`.

## Phase 3: pilot on `records/operations.scm`

Scope: 15 records, 886 lines, and their 633 lines of tests. Chosen because it
is the smallest record module and has every kind of field.

- Rewrite the 15 records with `define-configuration`, with a type and a
  docstring per field. Lift the docstrings from `docs/gascity-service.org`.
- Move cross-field checks into one validation procedure per record, called
  from serialization so they keep their error path.
- Keep the exported names (`gascity-…-configuration`, accessors, `->toml`)
  so `records.scm` and the service modules compile unchanged.

Measure, then decide on phase 4:

- compile time and `.go` size of the module, before and after;
- lines of record code, before and after;
- number of test expectations that had to change, and why;
- whether the generated TOML is byte-identical. It must be.

Done when: `make check` passes, and the four measurements are written at the
bottom of this file.

## Phase 4: migrate the remaining 65 records

Order: `records/services.scm` (18 records), then `records.scm` (42), then
the five records in `services/gascity.scm`. One module per commit, with
`make check` passing after each.

Known special cases to handle by hand:

- records that serialize differently depending on where they appear:
  rigs (`gascity-rig-configuration->city-toml`), patches and overrides;
- the 110 or so fields with an enum, a range or a Go duration;
- the literal-secret guard, which walks the finished node tree and is not
  affected.

Then remove what the migration made redundant: the `gascity-serialize-*`
wrappers and the `define-gascity-procedures` macro in `fields.scm`.

Done when: no `define-record-type*` and no hand-written `->toml` remain in
the Gas City record modules except the special cases listed above, the
golden TOML tests pass unchanged, and the example configurations in
`examples/gascity/` build.

## Phase 5: documentation

- Generate the field reference from the field docstrings, or update the
  hand-written one, per decision 3.
- Document the TOML library for the author of the next service: the node
  constructors, the serializers, the conventions parameters, `extra-config`,
  and a complete small example.

## Risks

- **Compile time.** `records.go` is 7.4 MB and already slow to build;
  `define-configuration` expands to more code per record. If the pilot shows
  an unacceptable increase, split `records.scm` into smaller modules before
  phase 4.
- **Test churn.** Many tests assert on error text. Decision 1 determines
  whether that is a few dozen expectations or a few hundred.
- **Behaviour drift.** The migration must not change emitted TOML. The golden
  tests are the guard; do not edit an expected TOML string to make a test
  pass.
- **Upstream API.** `define-configuration` is unhygienic and resolves
  serializers by name, so a missing serializer is an unbound-variable error
  at expansion time. Expect to read macro expansions with `,expand`.

## Order of work

Phases 1 and 2 are independent of Gas City and unblock the second service;
do them first. Phase 3 is the decision point for phase 4. Phase 5 follows
whichever of 3 and 4 is carried out.

## Results (2026-12-04)

All five phases are done. `make check`: 1498 tests, 1490 pass, 8 skip (the
same 8 as before), 0 fail. The seven configurations in `examples/gascity/`
lower with `guix home build -n` and `guix system build -n`.

Decisions taken, as recommended: Guix's messages for type errors and the
path-style messages for everything checked at serialization; defaults are
`%unset-value` and `'unset` is still accepted; the field reference is
generated.

### Phase 3 pilot, `records/operations.scm`

| Measurement | Before | After |
|---|---|---|
| Compile time | 6.6 s | 8.8 s |
| `.go` size | 1.62 MB | 2.49 MB |
| Lines in the module | 886 | 677 |
| Test expectations changed | | 0 |
| Generated TOML | | byte-identical |

The schema test harness in `tests/…/gascity/records.scm` needed two changes:
it found required fields through the `define-record-type*` syntax error, and
it did not expect the `%location` field `define-configuration` adds.

### Phase 4

| Module | Lines before | Lines after | `.go` before | `.go` after |
|---|---|---|---|---|
| `records/services.scm` | 1078 | 956 | | 2.65 MB |
| `records.scm` | 3416 | 2955 | 7.4 MB | 11.3 MB |
| `services/gascity.scm` | 3328 | 3406 | | 3.07 MB |

`records.scm` compiles in 71 s. It was not split.

- 53 of the 60 records of the two record modules were converted by a script;
  7 by hand, and the 5 of `services/gascity.scm` by hand.
- Three records keep a hand-written `->toml`: the supervisor settings and
  the pack (flat fields grouped into tables) and nothing else; the rig keeps
  `gascity-rig-configuration->city-toml` next to the generated one.
- Records are defined innermost first now: `define-configuration` looks up
  the serializer of a nested record when the outer one is defined.
- Test expectations changed: 8, all of them type errors that Guix now
  reports when the record is built (`invalid value … for field '…'`). No
  expected TOML string was edited.
- Behaviour change to know about: a field typed `maybe-string` now refuses a
  gexp when the record is built. Before, any value went through unchecked.
  The fields meant for store paths have a `-or-gexp` type, and the
  command-line lists (`args`, `pre-start`, `session-setup`, `command`, …)
  accept gexps.
- The supervisor record's fields are typed `anything` where the service
  validates them itself with its own messages.

### Phase 5

- `docs/gascity-service.org`: the key, field, type and description columns
  of the 75 record tables are generated by
  `build-aux/update-gascity-field-reference.scm`; the validation column is
  kept by hand.
- `docs/toml.org`: the library, for the author of the next service.
