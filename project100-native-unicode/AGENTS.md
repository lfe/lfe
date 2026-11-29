# Project 100 local conventions

- Planning lives on the existing orphan `planning` branch at
  `/Users/oubiwann/lab/lfe/lfe/.worktrees/planning/project100-native-unicode/`.
  Reuse the established `.worktrees/planning` layout. Duncan explicitly selected
  Project100 to follow the existing Project099; use this ID in all new records.
  Project numbering does not establish dependencies.
- Duncan requested this project plan on 29 November 2026 and selected UTF-8 by
  default with explicit Latin-1 compatibility. Planning is authorized;
  implementation is explicitly held. Do not inherit Autonomous or Expedited
  Mode, model assignments, or permissions from Project099 or rebar3_lfe.
- Use the collaboration-framework and Erlang guidelines. The default intended
  execution workflow is CDC + CC, with Duncan as Operator. This session is CDC
  planning; no CC assignment or independent acceptance has occurred.
- Use `project-plan.md`, `arcNN-<slug>/arc-plan.md`, and
  `sliceNN-<slug>/slice-plan.md`, with sibling `ledger.md` at each created scale.
  Supporting slice evidence defaults to the owning slice's `artifacts/`.
- Plan later arcs when near. The first slice plan is a planning draft, not an
  opened assignment. Before implementation, resolve its design decisions,
  complete the required-reading/readiness contract, and issue `cc-prompt.md`.
  Preserve issued prompts; follow-ups use `cc-prompt-iterationNN.md`.
- Write close and verification records only when those activities occur.
  Attested implementation remains proposed-done until independently reproduced;
  child acceptance does not prove arc/project composition.
- Implementation belongs in the LFE repository, based on a freshly checked
  `develop` revision, on a dedicated source branch/worktree when authorized.
  Product docs belong in `doc/src/`; generated text/man pages follow `doc/README.md`.
  This project does not authorize modifications to rebar3_lfe or the website.
- The local epic draft lives in `issues/01-epic-native-unicode.md`, as requested
  by Duncan on 29 November 2026. Future related local ticket drafts use this
  project's `issues/NN-<kind>-<slug>.md` convention. Keep the blockquote operator
  header above the `---` tracker paste boundary. Drafting does not authorize
  filing, pushing planning, assigning labels or publishing comments.
- Duncan explicitly authorized filing this epic on 29 November 2026. It is
  now https://github.com/lfe/lfe/issues/529, with `epic`/`enhancement` labels and
  verified public-body read-back. That authorization does not lift the
  implementation hold or authorize subsequent remote comments or planning pushes.
- Duncan subsequently authorized pushing the planning updates on 29 November
  2026. Implementation remains held pending Robert's response to issue #529;
  the next step is to discuss that feedback with Duncan, not start source work.
