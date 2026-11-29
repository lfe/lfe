---
arc: arc01-unicode-file-io
project: project100-native-unicode
version: "1.1"
date: 2026-11-29
status: planned
implementation-authorized: false
depends-on: []
---

# Arc01 — Unicode file I/O

## Capability and delivery

A library user can read an unmarked UTF-8 LFE data file correctly, select Latin-1
explicitly for legacy data, and print/reread Unicode forms through an explicitly
encoded text device. Existing form shapes and binary values survive the round
trip. Deliver in `src/lfe_io*.erl`, a narrowly shared policy helper only if needed,
`test/`, and `doc/src/lfe_io.3.md`. Tests and public documentation land with each
slice. This is useful independently of the executable/compiler integrations.

Current state: planning only. Slice01 has a draft plan/ledger; no CC assignment
is issued. Slice02 remains a scoped roadmap entry. The sibling [ledger](ledger.md)
tracks future child acceptance and composition. The shared design proposals in
this document require resolution before affected implementation.

## Source basis and limitations

Baseline: LFE `develop` at `0aa820e93bb592a821fe0a50b1db7e8926e56b30`.

| Source | Current observation | Planning consequence |
| --- | --- | --- |
| [lfe_io.erl](../../../../src/lfe_io.erl), with_token_file/3 and with_token_file_fd/3 | Pathnames open with `[read]`; the scanner request asks for Unicode characters without selecting the file's byte encoding. Supplied PID descriptors take a separate path and are closed afterward. | Decode at the actual byte boundary; preserve existing arity/line/ownership contracts unless an amendment is approved. |
| [lfe_scan.erl](../../../../src/lfe_scan.erl), symbol/string rules | Already accepts decoded Unicode symbols; text-binary tokens use Unicode conversion. | Reuse it; test scalar validity/escapes/limits without inventing a second scanner. |
| [lfe_io_write.erl](../../../../src/lfe_io_write.erl) and [lfe_io_pretty.erl](../../../../src/lfe_io_pretty.erl) | Symbol output can contain Unicode code points; the pretty-printer recognizes Unicode lists and UTF-8 text binaries. | Preserve character-data results and raw binary distinctions. |
| [lfe_io.erl](../../../../src/lfe_io.erl), print/2 versus prettyprint/2 | print uses io:put_chars; prettyprint converts to UTF-8 and calls file:write. | Reconcile text-device behavior; do not bypass a declared Latin-1 device by writing raw UTF-8. |
| [lfe_io_format.erl](../../../../src/lfe_io_format.erl), scan/2 | Binary format strings currently use binary_to_list; the ~s argument path already uses Unicode conversion. | Decide/document text-format binary encoding and check failures, without changing arbitrary binary values. |

The preceding conversation's isolated OTP28 probe reported symbol code points
`[955]` from decoded input, `[206,187]` from a default-opened UTF-8 file, and
`[955]` from that file opened explicitly as UTF-8; symbol printing returned
`[955]`. This is prior doer-attested reconnaissance, not independent acceptance
or a compiler/shell compatibility claim. Reproduce it from the task revision
when executing; the current planning turn rechecked the relevant source paths.

OTP supplies the needed decoding/encoding facilities. See
[Using Unicode in Erlang](https://www.erlang.org/doc/apps/stdlib/unicode_usage.html)
for character data versus byte I/O, and
[Erlang character sets](https://www.erlang.org/doc/system/character_set.html)
for the remaining name restrictions. LFE needs its own semicolon-comment
handling; do not assume Erlang-specific declaration readers accept LFE syntax.

## Shared design contract

The first two items are Duncan's selected policy; remaining interface details
are proposals for review before implementation, not additional approvals.

1. **Default:** LFE-owned source/textual-data pathname readers decode UTF-8.
2. **Compatibility:** Latin-1 decoding is explicitly selectable. No automatic
   fallback from failed UTF-8 to Latin-1 and no replacement-character success.
3. **One policy:** Share encoding selection and safe open/setup logic across
   consumers. Keep scanning, parsing and formatting in their current modules.
   Do not add an encoding server, a generic conversion framework, or parallel
   scanner/parser implementations.
4. **Representation:** Existing reader results remain Erlang terms. Character
   lists contain code points; UTF-8 text binaries contain bytes; other binaries
   and bitstrings remain opaque values. APIs returning deep character lists
   continue to return character data, not unconditionally encoded binaries.
5. **Interfaces:** Preserve `read_file/1,2` and `parse_file/1,2`, especially the
   integer starting-line argument and raw-form versus `{Form,Line}` distinction.
   A candidate extension is `/3` with a separate options argument; do not reuse
   `/2`'s line position for an incompatible options-only interface. Exact arities,
   supported device arguments and option names remain decision D01.
6. **Declarations:** A candidate legacy escape hatch is
   `;; -*- coding: latin-1 -*-` in the first two physical lines, including a
   shebang as a physical line. Define ASCII-only recognition, supported spelling,
   precedence and error behavior before coding (D02). Declaration scanning must
   not evaluate forms, read arbitrarily far, or disturb the initial position.
7. **BOMs and errors:** Proposed behavior is to accept/consume a UTF-8 BOM only
   at byte offset zero, preserve source line numbers, and reject UTF-16/32 BOMs
   or contradictory encoding requests. Malformed/truncated UTF-8 yields a normal
   reader/compiler error with usable file/line context, not a successful prefix
   of the file. Finalize edge cases and error vocabulary in D02/D03.
8. **Device boundary:** UTF-8 defaults concern file handles LFE opens itself.
   A caller-supplied decoded I/O device retains its declared encoding; do not
   change global I/O settings during a library call. Preserve the existing
   descriptor-closing contract unless Duncan approves a distinct change (D03).
9. **Output:** LFE-owned textual outputs use UTF-8; APIs writing an explicit
   device honor its encoding. Raw byte APIs remain raw. Explicit Latin-1 output
   must correctly encode representable terms and report impossible output
   without silently emitting UTF-8 bytes. No all-or-nothing publication guarantee
   is implied for existing streaming APIs. Settle exact errors in D04.
10. **Language identity:** Preserve atom spelling and existing symbol/escape
    syntax. Do not normalize/case-fold identifiers or add grapheme-width rules.
    Keep current atom limits and OTP module/application/node-name restrictions.
    Source reading still interns atoms; Unicode support adds no sandbox.

## Decisions before affected work

| ID | Decision and proposal | Owner / when needed |
| --- | --- | --- |
| D01 | Public options API for pathname/descriptor inputs; `/3` is the candidate, keeping existing `/2` line semantics. Choose the narrow shared policy home after checking callers. | CDC + Duncan before Slice01 assignment. |
| D02 | Declaration grammar and selection precedence. Candidate: explicit pathname option, then declaration, then UTF-8 default; contradictory BOM/effective encoding is an error. Decide unknown declarations explicitly. | CDC + Duncan before Slice01 assignment. |
| D03 | BOM/error context and device lifetime contract. Default proposal preserves current arities' ownership behavior and respects preconfigured devices; any lifecycle change needs explicit approval. | CDC + Duncan before Slice01 assignment. |
| D04 | Output-device failures and binary format-string contract. Candidate: UTF-8 for format-text binaries, preserve existing ~s text treatment, and reject invalid text at the documented API boundary. | CDC + Duncan before Slice02 is detailed. |
| D05 | Compiler option and nested-include encoding propagation; each include needs an explicit deterministic rule so mixed encodings work. Do not blindly force a root-file override onto every include. | CDC + Duncan while detailing Arc02; not a prerequisite for the library increment. |
| D06 | Script/CLI selectors, declaration position with shebangs, and shell-owned stream setup. Reuse the same policy while preserving launcher argument/exit semantics. | CDC + Duncan while detailing Arc03. |

These are decisions to resolve through ordinary design discussion, not separate
investigation slices. If evidence requires a distinct investigation, agree its
scope/resources with Duncan first. D04–D06 need not block unrelated Slice01 work.

## Slice breakdown and dependencies

| Slice | Mergeable result | Required input / downstream use |
| --- | --- | --- |
| 01 — [UTF-8 readers](slice01-utf8-readers/slice-plan.md) | UTF-8-default public file reading, explicit Latin-1 selection, correct forms/lines, decoding failures, tests and reader documentation. | Resolve D01–D03; current source. Supplies shared file input to Arc02 and Arc03. |
| 02 — Unicode text output | Print/prettyprint/format agree on character-data and encoded-device behavior; Unicode round trips and invalid-output tests/documentation. | Accepted Slice01 input revision for round trips; resolve D04. Supplies compiler listing and shell-output integration. |

No full Slice02 plan or CC prompt is opened now. At assignment time, each slice
must fit one implementation/review context with correction headroom; split it
if source inspection shows otherwise, preserving every original obligation.

## Verification and composition

Slice01 proves decoding and compatibility using byte-authored fixtures and exact
code-point/term assertions; decoded strings alone do not exercise the bug.
Slice02 proves both pure character-data results and actual encoded-device bytes,
including Latin-1 failure paths. Maintain ASCII, multiple/list-valued forms,
line numbers, quoted symbols, text-binary and opaque binary/bitstring coverage.

Arc composition independently writes and reads the same representative term
set through real UTF-8 files, verifies structural equality/bytes, exercises an
explicit Latin-1 file, and rejects malformed input and unrepresentable requested
Latin-1 output. Attribute the reviewer and pin the composed source revision.
Passing children do not automatically discharge the composition row.

Support evidence, when needed for reproducibility or review, belongs in the
owning slice's `artifacts/`. Do not create logs or success/close records in
advance. Future close must reconcile the [arc ledger](ledger.md), bubble up
policy/API changes to the project, and retain separate independent verification.

## Version History

- **v1.0 — 2026-11-29:** Planning-only file-I/O arc and shared encoding contract;
  two useful increments, first-slice draft, explicit interface decisions and
  composition obligations. No implementation opened.
- **v1.1 — 2026-11-29:** Updated the owning project identity to Project100
  at Duncan's direction; scope, open ledger obligations and implementation hold
  are unchanged.
