# Project 100 ledger

Status: all rows open; planning establishes future obligations, not delivery.
Evidence is empty until checks actually occur. `done` requires independent
`reproduced` or `reconciled` evidence; implementer `attested` evidence is
proposed-done. Deferrals need a reason, owner and re-entry condition approved
without silently weakening the definition of done.

| ID | Criterion | Verify | Significance | Origin | Status | Evidence | Notes |
| --- | --- | --- | --- | --- | --- | --- | --- |
| UNI-P01 | Arc01 children are accepted and file I/O composes. | Arc01 row walk and independently witnessed UTF-8/Latin-1 read-write demonstration on its accepted revision. | correctness-grade | Roadmap Arc01 | open | | Child acceptance alone is insufficient. |
| UNI-P02 | Arc02 children are accepted and compilation/includes/listings compose. | Arc02 row walk and independent compiled mixed-encoding include/metadata/listing demonstration. | correctness-grade | Roadmap Arc02 | open | | Open the arc ledger when next. |
| UNI-P03 | Arc03 children are accepted and scripts/REPL/pipes compose. | Arc03 row walk and independent installed-tool journey. | correctness-grade | Roadmap Arc03 | open | | Include actual launchers and status/diagnostics. |
| UNI-P04 | Owned file entry points default to UTF-8 without silent fallback. | Integrated matrix tests assert decoded code points and reject malformed/truncated bytes through each entry point. | serious | Confirmed encoding direction | open | | Library device contracts are separately specified. |
| UNI-P05 | Explicit Latin-1 compatibility works through the promised file/tool routes. | Read, compile and execute legacy fixtures using the accepted declaration/API/CLI mechanisms. | serious | Confirmed compatibility direction | open | | Include accented bytes that differ from UTF-8. |
| UNI-P06 | Reader return shapes and every top-level form survive decoding. | Compare read_file/parse_file results for multiple forms, list-valued forms and line annotations. | correctness-grade | DoD 2 | open | | No automatic unwrap or shape migration. |
| UNI-P07 | Unicode terms round-trip and opaque binary values are unchanged. | Read/print/read structural equality on encoded devices; byte equality for text-binary and opaque binary/bitstring fixtures. | serious | DoD 3 | open | | Cover quoted symbols and non-BMP values. |
| UNI-P08 | Compilation preserves supported names, values, locations and metadata. | Invoke compiled Unicode-named functions; inspect applicable BEAM/doc/debug data and decode textual listings. | correctness-grade | DoD 4 | open | | Retain OTP module-name restrictions. |
| UNI-P09 | Nested include encoding is per the documented inheritance contract. | Compile mixed explicitly encoded nested LFE includes; preserve native .hrl epp behavior and line/path attribution. | correctness-grade | DoD 4 | open | | Decide propagation before Arc02 implementation. |
| UNI-P10 | Scripts, REPL and redirected streams use the same contract. | Installed lfescript/lfe processes, shell file loading, piped stdin/stdout and interactive-device checks assert values and bytes. | correctness-grade | DoD 5 | open | | Include BOM/shebang offsets and non-ASCII filenames. |
| UNI-P11 | Invalid decoding and impossible requested encoding fail observably. | Negative tests assert structured reader/compiler errors or documented output errors, no partial-success forms, no replacement success and failure status where applicable. | serious | DoD 6 | open | | Do not infer all-or-nothing writes from error reporting. |
| UNI-P12 | Existing data, spelling and device contracts remain explicit and tested. | ASCII/Latin-1 regressions, caller-device lifecycle checks, canonically distinct spelling checks and negative name-limit tests. | correctness-grade | Design boundaries | open | | Any ownership-contract change needs an approved amendment. |
| UNI-P13 | Documentation and migration guidance ship with the behavior. | Review doc/src interfaces, compiler/includes and script/shell manuals, examples and version history against actual exported interfaces. | correctness-grade | DoD 7 | open | | Generated man/text docs follow repository workflow. |
| UNI-P14 | Native build/test/install gates pass on the accepted integration revision. | CI matrix OTP27/28/29 plus rebar3/Make build, EUnit, PropEr, CT and temporary-prefix installed-tool checks; record environments. | correctness-grade | DoD 8 | open | | No current run or remote action implied. |
| UNI-P15 | All arcs compose into one usable integrated language capability. | Independently reproduce the project-plan composed journey on the integration revision; reconcile it with accepted child revisions. | serious | Project composition | open | | Candidate-only work does not satisfy integration. |
| UNI-P16 | Findings, independent gates and Operator acceptance are reconciled. | Per-row project close, child bubble-up dispositions, attributed independent review and Duncan's explicit acceptance. | correctness-grade | Framework closure | open | | Remote release/publication remains separate. |
