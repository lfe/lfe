---
slice: slice01-utf8-readers
arc: arc01-unicode-file-io
project: project100-native-unicode
version: "1.1"
date: 2026-11-29
status: planned-draft
implementation-authorized: false
---

# Slice01 — UTF-8 readers and explicit Latin-1 selection

## User result

A library caller can read an ordinary UTF-8 LFE file without pre-opening a
UTF-8 device, read an explicitly selected Latin-1 file without changing its
meaning, and receive usable decoding errors instead of mojibake or partial
success. The increment includes reader tests and public API documentation.

This is a plan/ledger draft, not an opened implementation assignment. No current
CC assignment exists. Duncan explicitly held implementation. Before execution,
CDC resolves Arc01 D01–D03 with Duncan, refreshes source/caller/tests, completes
implementation-prompt author readiness and the required-reading manifest, and
creates `cc-prompt.md`. Do not infer authorization from these acceptance rows.

## Source baseline and intended change

Baseline: `develop` at `0aa820e93bb592a821fe0a50b1db7e8926e56b30`.
Current [lfe_io.erl](../../../../../src/lfe_io.erl) opens pathnames with `[read]`,
then asks `lfe_scan` for Unicode tokens. Correctly decoded character lists
already pass through the scanner. The intended change is encoding selection at
the owned file-open boundary and narrowly shared setup, not a parser rewrite.

`read_file` must continue returning raw forms; `parse_file` must continue returning
`{Form,Line}` pairs. Existing `/2` starting-line behavior, including pathname
versus descriptor behavior, must not be accidentally redefined by an options API.
The current supplied-descriptor path closes the descriptor; preserve that
contract unless Duncan explicitly approves a change rather than silently
bundling an ownership cleanup into Unicode work.

## In scope and delivery home

- `src/lfe_io.erl` and the smallest shared policy helper justified by its actual
  consumers. Reuse OTP decoding and existing scanner/parser implementations.
- Select UTF-8 for owned pathname inputs by default and Latin-1 explicitly using
  the resolved options/declaration contract. Cover BOM and declaration handling.
- Preserve raw-form/annotated-form shapes, ordering, list-valued forms, empty-file
  behavior, source line attribution and existing ASCII use.
- Return decoding failures consistently with the reader's normal error surface;
  do not catch arbitrary internal errors or return a successful prefix.
- Add behavior tests/fixtures in `test/` using existing CT/EUnit patterns and
  document the public reader/migration behavior in `doc/src/lfe_io.3.md`.

The first source task branch/worktree will be chosen when implementation is
authorized; none is created now. Its intended integration home is LFE `develop`
after independent acceptance and the Operator's integration decision.

## Out of scope and dependencies

No printer/formatter changes, complete compiler/include integration, launcher/
REPL changes, changes to rebar3_lfe, global Unicode normalization, atom-table
redesign, or broader support-matrix claims. Compiler calls through the reader
may benefit automatically; this slice does not claim the full compiler toolchain
accepted. It needs D01–D03 resolved and current source only; later output,
compiler-option and CLI decisions are not blanket blockers.

## Proposed implementation shape, to finalize before handoff

1. Preserve the existing public arities and return conventions. Finalize a narrow
   separate options entry point rather than overload the integer line argument.
2. Centralize deterministic selection of explicit option/declaration/default,
   bounded declaration/BOM inspection and correctly positioned device setup.
   Use OTP file/I/O facilities for decoding instead of hand-decoding UTF-8.
3. Feed decoded character data into the existing token/parser path. Keep line
   accounting stable when consuming BOM/declaration/script-related prefixes;
   this slice must not add script execution.
4. Preserve configured descriptor behavior and close owned files on all outcomes;
   handle the existing supplied-descriptor lifecycle as resolved in D03.
5. Add byte-level regression fixtures, negative cases and public documentation,
   then run focused and relevant native gates from the isolated source worktree.

This is a design outline, not an implementation-ready CC prompt. Exact helper
signatures, error tuples, declaration grammar and commands for the chosen test
module must be supplied after the held choices are resolved and source refreshed.

## Verification and exit criteria

Use the sibling [ledger](ledger.md) as the acceptance contract. Assertions must
check exact code points/terms and file bytes, not only rendered glyphs.

- UTF-8 files with accented Latin, Greek/CJK and non-BMP characters, in strings,
  symbols, comments and existing escape forms, decode correctly. Include quoted
  symbols and UTF-8 text-binary literals; opaque byte/bits terms are unchanged.
- Explicit Latin-1 fixtures decode to the same intended values; no implicit
  fallback accepts malformed/truncated UTF-8. Include a Latin-1-range character
  encoded differently in UTF-8 to catch silent byte reinterpretation.
- Options/declarations/BOM conflicts and unsupported declarations/encodings have
  the exact documented behavior. A BOM is not treated as part of the first atom.
- Multiple forms and list-valued forms remain intact; read_file/parse_file shapes,
  line positions, empty input and ordinary ASCII cases remain stable.
- Supplied device encoding/lifecycle and error-path file cleanup match D03.
  Test actual file/device calls, not just read_string on pre-decoded characters.
- Documentation shows the accepted legacy escape hatch and source/data examples.

At execution, use a test fixture written from explicit bytes and first reproduce
UTF-8 lambda: correct decoding yields atom code points `[955]`, while Latin-1
interpretation of the same bytes yields `[206,187]`. This probe is a regression
oracle, not the entire acceptance population. Use established native commands
(`rebar3 compile`, `make eunit`, `make ct`, and other gates relevant to touched
paths); record the exact targeted command once the actual test home is chosen.
The final project owns the full OTP27/28/29 matrix and installed-tool composition.

No tests are added/run for this planning draft. CC will provide proposed-done
per-row evidence; CDC independently reviews/reproduces it and records
`cdc-verification.md` at actual acceptance. Findings bubble up to Arc01 and the
project without silently relaxing the UTF-8/default/Latin-1 contract.

## Evidence home and assignment history

Supporting evidence, if needed for failure reproduction/review, belongs in this
slice's `artifacts/`. Create it when there is actual evidence to preserve, not
as an empty placeholder. Source fixtures/tests and deliverable docs belong in
the implementation repository rather than the planning evidence directory.

Current assignment: **none**. No initial or iteration prompt has been issued.
No closing, verification or retrospective record is pre-created.

## Version History

- **v1.0 — 2026-11-29:** Planning-only first increment with explicit design
  dependencies and observable acceptance rows; implementation held by Duncan.
- **v1.1 — 2026-11-29:** Updated the owning project identity to Project100
  at Duncan's direction; scope, open ledger obligations and implementation hold
  are unchanged.
