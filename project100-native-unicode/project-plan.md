---
project: project100-native-unicode
title: Native Unicode support in LFE
version: "1.3"
date: 2026-11-29
status: planned
depends-on: []
blocks: []
related:
  - https://github.com/lfe/lfe/issues/529
  - project099-site-ia
  - /Users/oubiwann/lab/lfe/rebar3_lfe/.worktrees/planning/project03-release-quality
workflow: two-contributor
mode: planning-only
implementation-authorized: false
source-repository: /Users/oubiwann/lab/lfe/lfe
source-branch: develop
source-baseline: 0aa820e93bb592a821fe0a50b1db7e8926e56b30
---

# Project 100 — Native Unicode support

## Purpose and current state

Make ordinary UTF-8 LFE source and textual data work consistently through file
reading, compilation, includes, executable scripts, printing and the REPL.
Provide an explicit, documented route for existing Latin-1 files.

Duncan approved **UTF-8 by default, explicit Latin-1 compatibility** and requested
this plan on 29 November 2026. Implementation remains held. The detailed interface
and compatibility proposals below have not been separately approved. No source
changes, new tests, implementation assignment, or acceptance claim are made here.

The [epic tracking issue, lfe/lfe#529](https://github.com/lfe/lfe/issues/529),
was filed on 29 November 2026 with Duncan's explicit authorization. The
[local authoring copy](issues/01-epic-native-unicode.md) retains the exact public
body and filing metadata. The reproduction/source references and public plan
link were checked before filing; GitHub's title, body and labels were read back
and matched the approved copy. Implementation remains held pending Robert's
response to the epic. The next action is to discuss his feedback with Duncan.

The source checkout is clean at the baseline above. Planning reuses the existing
orphan `planning` worktree; Project099's website work remains separate. There is
no dependency on finishing the website or rebar3_lfe's release-quality project.
The latter exposed the motivation; its decision to retain native Latin-1 behavior
in a plugin repair does not constrain this future language change.

## Confirmed direction and design boundaries

- LFE-owned source and textual-data file readers default to UTF-8.
- Latin-1 remains available by explicit selection, with documented migration.
- Preserve existing character-list and binary representations, form shapes,
  identifier spelling, and ordinary ASCII behavior. Arbitrary binaries remain
  bytes; they do not acquire an implicit text interpretation.
- Reuse OTP's encoding facilities and the existing LFE scanner/printers. Share
  encoding policy across entry points rather than add parallel reader frameworks.
- Keep the existing Erlang restrictions on module/application/node names.
  Unicode atoms and function names are within scope; lifting OTP restrictions is not.
- No implicit Unicode normalization, identifier case folding, new string type,
  grapheme-based sequence semantics, or general UTF-16/UTF-32 support.
- No general compiler rewrite, unrelated I/O refactoring, changes to external
  projects, or publication/release execution are authorized by this plan.

The shared design contract, source map and unresolved choices live in
[Arc01's plan](arc01-unicode-file-io/arc-plan.md#shared-design-contract).
They govern subsequent arcs, which must bubble up any necessary changes.

## First useful result and delivery home

The first increment is correct pathname-based `lfe_io:read_file` and
`lfe_io:parse_file` reading of an unmarked UTF-8 file, alongside an explicit
Latin-1 route, stable return shapes and actionable decoding errors. It ships in
`src/lfe_io.erl` and the necessary shared policy code, with tests in `test/` and
public guidance in `doc/src/lfe_io.3.md`. It needs no script, website or plugin
rewrite to be useful. Later increments complete output and toolchain coverage.

Delivery should proceed through useful, self-contained PRs that each make sense
as a contribution to LFE. Later PRs may build on already merged work; avoid a
long pending PR chain that must be reviewed and merged as one batch. Every PR
should advance the promised Unicode capability, with its own relevant tests and
documentation. Keep scope limited to that experience; unrelated cleanups and new
text-processing features need a separate proposal.

The intended integration destination is LFE `develop`, after independent review
and separately authorized integration. A candidate branch alone does not fulfill
the project; accepted integration and publication are distinct states. CDC and
Duncan own the integration decision. Release version, support claims beyond the
current matrix, and remote actions remain later Operator decisions.

## Arc roadmap

| Arc | Capability and destination | Required input | Planned slices |
| --- | --- | --- | --- |
| 01 — [Unicode file I/O](arc01-unicode-file-io/arc-plan.md) | Public file readers and text output preserve Unicode and offer explicit Latin-1 compatibility. `src/lfe_io*.erl`, shared policy if needed, `test/`, `doc/src/lfe_io.3.md`. | Current reader/scanner/printer source; approved interface contract before execution. | 01 UTF-8 readers and Latin-1 selection; 02 Unicode printing, formatting and encoded-device round trips. |
| 02 — Unicode compilation and includes | UTF-8 source, mixed explicitly encoded includes, Unicode function/atom/string data, metadata and textual compiler listings work together. `src/lfe_comp.erl`, `src/lfe_macro_include.erl`, affected compiler/doc paths, tests and compiler/language manuals. | Accepted Arc01 reader/policy revision for input work; accepted output revision for listing work. | 01 Compiler and include integration; 02 Listings, diagnostics and BEAM metadata preservation. |
| 03 — Unicode scripts and interactive tools | Executable scripts, shell-loaded files, REPL input/output and redirected streams follow the same contract. `src/lfescript.erl`, `src/lfe_shell.erl`, affected launch/init paths, tests and tool manuals. | Accepted Arc01 policy/I/O revisions; accepted Arc02 compiler behavior for compiled scripts. | 01 Script and shell-file loading, including shebangs; 02 REPL, command-line and installed-tool composition. |

Only Arc01 and its first slice are detailed now. Arc02/03 names and slice scopes
are roadmap proposals, not issued assignments; create their plans/ledgers when
next, after checking the upstream accepted revision. Keep tests, documentation,
negative cases and integration checks with each increment. Arc03's final slice
also demonstrates the assembled installed tools; it does not absorb earlier
slices' unfinished quality work. Arc03 file-loading work can consume an accepted
Arc01 input revision without waiting for unrelated compiler-output work.

## Definition of done

The sibling [project ledger](ledger.md) makes these obligations checkable:

1. Unmarked UTF-8 source and data files decode correctly through every owned
   entry point; explicit Latin-1 files retain their intended values.
2. All forms returned by readers are preserved, including multiple top-level
   forms and list-valued data; `read_file` versus `parse_file` shapes remain stable.
3. Unicode terms survive read/print/read round trips on supported encoded devices;
   binary data and UTF-8 text-binary literals retain their distinct meanings.
4. Compilation and nested includes preserve Unicode values and supported names
   through executable BEAM code, listings, source locations and documentation.
5. Scripts, shell file loading, command-line evaluation, interactive use and pipes
   agree with the same encoding/device policy, with correct diagnostics/status.
6. Malformed/truncated input and unrepresentable requested output have observable
   failures; there is no silent Latin-1 fallback or replacement-character success.
7. Existing ASCII use, explicit Latin-1 use and caller-device contracts have
   regression coverage; migration and public interfaces are documented.
8. Repository-native checks and clean temporary install/use checks demonstrate
   the integrated result on the supported OTP matrix, with independent acceptance
   at slice, arc and project scales and Duncan's final acceptance.

## Validation and compatibility coverage

Use focused automated tests in `test/`, preserving existing Common Test/EUnit/
PropEr conventions. Cover Latin-1-range non-ASCII characters as well as characters
outside that range: ASCII-only tests cannot detect this bug. Assert code points
and encoded bytes, not only terminal appearance or exit status.

Required cases include accented Latin text, Greek/CJK symbols, non-BMP characters,
combining sequences preserved without normalization, quoted symbols, strings,
comments, character escapes, UTF-8 text binaries, opaque binary/bitstring terms,
multiple/list-valued forms, empty files, BOMs, encoding declarations, malformed
and truncated UTF-8, shebang line offsets, and non-ASCII filenames. Preserve atom
limits and existing compiler name restrictions rather than changing them silently.

Use the actual `.github/workflows/cicd.yml` matrix: OTP 27/28/29 on Ubuntu 24.04.
The existing gate commands are `rebar3 compile`, `make eunit`, `make proper`,
`make ct`, `make compile`, and a temporary-prefix install smoke. Record exact
revisions, environments, commands and results when run; none are claimed run for
this planning task. `make tests` starts with `clean`, so do not run it against
another owner's checkout. Isolate builds/installs in the authorized source
worktree and temporary prefix. macOS smoke is relevant to this workspace, but
Windows and older OTP support are not established by the current CI matrix.

At project scale, run one composed journey: read UTF-8 data, compile source with
an explicitly encoded nested include, call a Unicode-named function, inspect
Unicode metadata/listings, execute a script, and print/reread through a UTF-8
stream. Repeat the relevant paths with explicit Latin-1, plus rejected malformed
input and unsupported Latin-1 output. Run installed launchers as well as direct
module calls; child test success alone does not demonstrate composition.

## Authority, readiness and review

Duncan is Operator; this session performs CDC planning. Future CC implementation
and independent CDC review follow the default two-contributor workflow. No CC
context, execution model, source task branch, Autonomous Mode or Expedited Mode
is assigned or inherited. Implementation starts only after Duncan lifts the hold.

Before issuing the first prompt, CDC resolves the affected proposal decisions,
refreshes the source baseline, creates the complete slice open set and authors
an implementation-ready recipe under the framework's prompt-authoring guidance.
The prepared slice draft is not that handoff. No `cc-prompt.md` or closing files
are created in this planning-only phase.

CC completion is proposed-done until independently reproduced. Slice acceptance
uses `cdc-verification.md`; arc composition requires a fresh independent context
or the Operator, and project completion requires Operator plus independent
review. A reviewer who makes a repair needs a separate verifier for that repair.
Bubble up findings slice → arc → project with dated version-history entries;
keep every ledger obligation or record an explicitly approved disposition.

## Risks and decisions still owned by the Operator

- Unmarked non-ASCII Latin-1 files change interpretation. Migration must precede
  adoption of the new default; an explicit declaration/option is the escape hatch.
- Exact encoding-option arities, declaration syntax/precedence, BOM conflicts,
  include inheritance and caller-device behavior need the bounded decisions
  listed in Arc01, with compiler-specific choices detailed before Arc02.
- Terminal locales and binary-format inputs can expose additional boundaries.
  Scope repairs to the promised behavior, preserving opaque byte APIs.
- Native Unicode support does not make reading arbitrary LFE safe: parsing still
  interns symbols, and evaluating/compiling forms retains existing trust semantics.
  This project does not replace atoms with strings or add a sandbox.
- Baseline inspection is routine planning evidence, not a commissioned research
  project. If a separate investigation becomes necessary, agree its usefulness,
  applicability, consumer, resource limit and stop condition with Duncan first.

## Version History

- **v1.0 — 2026-11-29:** Initial planning-only roadmap from Duncan's selected
  UTF-8-default/explicit-Latin-1 direction. Reused the canonical orphan planning
  worktree, separated language work from Project099, detailed the first arc and
  first slice draft, and retained implementation/review gates.
- **v1.1 — 2026-11-29:** Renumbered to Project100 at Duncan's direction,
  following Project099. Added the unpublished epic draft and clarified useful,
  independently reviewable PRs with tightly bounded scope. Implementation and
  all remote actions remain held; the intended GitHub plan URL is not yet live.
- **v1.2 — 2026-11-29:** Filed the approved epic as lfe/lfe#529 after fresh
  reproduction, source-reference, duplicate and public-plan checks. GitHub
  read-back matched the approved body exactly. Recorded the issue link and
  filing state; implementation and further remote actions remain held.
- **v1.3 — 2026-11-29:** Duncan authorized pushing the planning updates.
  Explicitly recorded the implementation hold pending Robert's response to
  issue #529; no implementation assignment or source change is authorized.
