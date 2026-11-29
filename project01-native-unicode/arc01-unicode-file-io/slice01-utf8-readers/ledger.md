# Slice01 ledger

All rows are open. Exact interface choices D01–D03 must be resolved before the
initial implementation prompt is issued. Acceptance requires independent
reproduction, not the existence of this plan or the earlier probe.

| ID | Criterion | Verify | Significance | Origin | Status | Evidence | Notes |
| --- | --- | --- | --- | --- | --- | --- | --- |
| UNI-A01-S01-01 | Owned pathname readers default to UTF-8. | Byte-authored fixtures through read_file and parse_file assert exact non-ASCII code points, including UTF-8 lambda decoding to 955. | serious | Selected default | open | | Include Latin-1-range and non-BMP text. |
| UNI-A01-S01-02 | Explicit Latin-1 selection preserves legacy values. | API/declaration fixtures exercise resolved D01/D02 and assert intended terms from Latin-1 bytes. | serious | Selected compatibility | open | | No automatic fallback. |
| UNI-A01-S01-03 | Selection, declarations and BOM handling are deterministic. | Tests cover resolved precedence, supported/unsupported declarations, initial UTF-8 BOM, conflicting requests and unsupported BOMs. | correctness-grade | Arc01 D01/D02/D03 | open | | Test first two physical lines and preserve position. |
| UNI-A01-S01-04 | Malformed/truncated input reports failure rather than partial success. | Negative byte fixtures, including failure after a valid form, assert the documented error and usable context. | serious | Shared contract errors | open | | No replacement-character success or blanket catch fallback. |
| UNI-A01-S01-05 | Every top-level form and existing reader result shape survives. | Compare multiple/list-valued forms, raw read_file and annotated parse_file returns, order and empty input. | correctness-grade | Reader API contract | open | | Preserve existing /2 line argument. |
| UNI-A01-S01-06 | Unicode syntax and binary distinctions are preserved. | Symbols, quoted symbols, strings, comments, escapes, UTF-8 text binaries and opaque binary/bitstring cases assert exact results. | correctness-grade | Representation contract | open | | Do not normalize identifiers or implicitly decode opaque bytes. |
| UNI-A01-S01-07 | Source line and file/device contracts match the resolved design. | Newline/BOM/error fixtures plus configured device tests assert line annotations, encoding, lifecycle and cleanup on success/error. | correctness-grade | Arc01 D03 | open | | Existing descriptor-closing behavior changes only by explicit amendment. |
| UNI-A01-S01-08 | Existing ASCII behavior and limits remain intact. | Existing reader/scanner tests plus ASCII and symbol-limit negative regressions pass on the candidate revision. | correctness-grade | Compatibility boundary | open | | Preserve atom limits and language semantics. |
| UNI-A01-S01-09 | Public reader documentation matches exported behavior. | Review doc/src/lfe_io.3.md examples, arities, encoding selection, errors, migration and device contract against source/tests. | correctness-grade | Useful increment | open | | Documentation ships with implementation. |
| UNI-A01-S01-10 | Native checks pass with attributable source/environment evidence. | Focused test invocation plus relevant rebar3/Make gates; record commands, source SHA, OTP and outputs in actual return evidence. | correctness-grade | Validation | open | | No implementation validation claimed during planning. |
| UNI-A01-S01-11 | Scope, independent acceptance and bubble-up are complete. | Source diff/row walk; independent CDC reruns; actual closing-report and verification record link policy/API findings to Arc01/project updates. | correctness-grade | Framework closure | open | | Self-review is attested; no prompt issued yet. |
