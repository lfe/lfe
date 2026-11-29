# Arc01 ledger

All rows are open. This ledger describes future delivery and independent arc
composition; source reconnaissance does not close a capability row.

| ID | Criterion | Verify | Significance | Origin | Status | Evidence | Notes |
| --- | --- | --- | --- | --- | --- | --- | --- |
| UNI-A01-01 | Slice01's UTF-8/Latin-1 reader increment is independently accepted. | Slice01 row walk, accepted revision and cdc-verification.md when actually reviewed. | correctness-grade | Arc slice breakdown | open | | Draft plan is not an assignment. |
| UNI-A01-02 | Slice02's text-output increment is independently accepted. | Future Slice02 ledger, checks and reviewer record on its actual revision. | correctness-grade | Arc slice breakdown | open | | Plan/open only when next. |
| UNI-A01-03 | The shared encoding contract is consistent across readers and output devices. | Compare landed APIs/options/docs and tests with resolved D01–D04; inspect callers for divergent policy. | serious | Shared design contract | open | | One policy; preserve raw-byte APIs. |
| UNI-A01-04 | UTF-8 read/print/read composes through actual files. | Independent representative-term round trip on a source revision containing both accepted slices; assert structural equality and UTF-8 bytes. | serious | Arc capability | open | | Includes Unicode symbols/strings and opaque binaries. |
| UNI-A01-05 | Explicit Latin-1 compatibility and negative cases compose. | Independent Latin-1 file/device round trip plus malformed UTF-8 and unrepresentable-output rejection. | serious | Compatibility contract | open | | Do not equate failure reporting with atomic streaming output. |
| UNI-A01-06 | Existing API shapes, spelling and caller-device contracts are preserved/documented. | Regression checks for read_file/parse_file shapes, starting lines, multiple/list-valued forms and lifecycle; compare any approved amendments. | correctness-grade | Shared design contract | open | | No implicit normalization or unwrap. |
| UNI-A01-07 | Documentation/tests are delivered in the source repository and native gates pass. | Diff doc/src/lfe_io.3.md and source tests; run relevant focused and repository-native checks on the candidate revision. | correctness-grade | Delivery and validation | open | | Generated documentation follows doc/README.md. |
| UNI-A01-08 | Findings and remaining cross-arc decisions are bubbled up without loss. | Arc row walk and closing report link dispositions, D05/D06 owners and project version-history/ledger updates. | correctness-grade | Framework close | open | | Later decisions need not hold accepted library functionality. |
| UNI-A01-09 | An independent arc composition gate is attributed. | Fresh reviewer/Operator records actual integrated revision, demonstrations, unresolved findings and verdict in arc close. | correctness-grade | Framework independence | open | | Self-checks stay attested. |
