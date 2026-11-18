# docs/phase

Purpose: engineering work management.

Current phase state:

- No Phase is active. `phase-15.md` retains its ordinary `IN PROGRESS` ledger,
  whose historical review slot could not be safely rewritten; its operational
  baseline is instead the exception-recorded force release
  `34d27df6b8516951d2f664bc60e5be1f556f2901`.
- Planned phase: `phase-16.md`: Cozy BoK Consumer Acceptance. It owns DEV-006,
  the actual Cozy-built BoK fixture proof for the unchanged direct DoxSite
  projection. It has not started, and no Cozy source or fixture is changed by
  its registration.
- Planned phase: [Phase 17](phase-17.md): Numbered Figure and Table
  Cross-References. It owns DEV-007 and its [checklist](phase-17-checklist.md).
  It has not started; registration does not activate Phase 16 or change its scope.
- Planned phase: [Phase 18](phase-18.md): SmartDox Stabilization. It owns
  DEV-009 and the admitted PDF reader-lifetime finding under its
  [checklist](phase-18-checklist.md); inventory and repairs are unstarted.
  Additional technical-guide parser candidates STAB18-C01/C02 are registered
  for batch-admission and URL-incident overlap review, not implementation.
- Phase 14 is closed through its final release boundary; no successor phase is
  created or activated by that closure or by this Phase 15 status update.
- Most recently closed phase: `phase-14.md`: PublishMetadata Responsibility
  Decomposition. It preserves the `PublishMetadata` facade and nested public
  model identities while separating internal loading, article-media, registry,
  catalog, video, and RDF responsibilities.
- Phase 7 was accepted in the `TAG7-01` Step commit
  `496fa8c1af8ef2e75d473f4b05c25061397fb5d8` (`Phase 7: complete generic
  inline open-tag grammar`). Its mandatory full Phase review found one bounded
  parser blocker, which the accepted focused closure review closed. The final
  full-suite validation passed before this release commit.
- Phase 8's accepted implementation Step commit is
  `b84e7959011d1989a0d5ad660cf808eebb85268b` (`Phase 8: project deterministic
  RDF literal labels`). Its mandatory Terra/high Phase full review returned
  only `CB-P8-FULL-001`; one authorized documentation-only closure correction
  and focused closure re-review resolved it with `SEALED_LEDGER PASS`.
  The frozen final suite uses logical argv `["--batch", "test"]` and must pass
  before this release commit. Phase 8 is closed; Phase 9 was its accepted
  successor. This closure becomes authoritative only if that suite passes and
  the release commit succeeds.

Belongs:

- current phase or stage status;
- completion criteria;
- checklist ledger;
- remaining work; and
- handoff position.

Not allowed:

- exploratory design notes;
- speculative requirements;
- historical diary-style records; or
- normative design or specification text.

This directory is the work ledger layer. See
`ai/directive/core/document-lifecycle.md`.

For provisional execution, select one Phase only and plan it to reach its
implementation, executable-specification, and focused-validation outcome in
roughly two hours. If that outcome will not fit, split the Phase before source
mutation; an internal Step is not a provisional stopping point.

Phase 9 is closed through its release boundary. Its canonical ledger is
`phase-9.md` plus `phase-9-checklist.md`; the accepted handoff fixes the
PDF-role contract and single-document locale selector. Phase 9.1 is closed
through its release boundary; its authority is `phase-9.1.md` plus
`phase-9.1-checklist.md`. SmartDox owns the registry and article/Notice
consumer boundaries; Cozy generation and registration remain downstream.

Phase 10 is closed through its release boundary. Its authority is
`phase-10.md` plus `phase-10-checklist.md`; it admitted Markdown image syntax
to the common SmartDox image model and PDF path without a Cozy preprocessor or
PDF receipt format. Phase 11 is closed through its final release boundary. Its
authority is `phase-11.md` plus `phase-11-checklist.md`; it completes the
DoxSite consumer follow-up with explicit physical, virtual, and absent
source-root semantics without a current-directory fallback.

Phase 12 is closed through this final release boundary in `phase-12.md` plus
`phase-12-checklist.md`. It adds structured source-located syntax diagnostics,
distinct parse/locale/diagram/typesetting stage evidence, and terminal
non-retryable semantics for deterministic input failures. Cozy retry
orchestration and Cozy launcher/local-wrapper resolution remain outside the
SmartDox Phase boundary.

Phase 13 is closed through its final release boundary in `phase-13.md` plus
`phase-13-checklist.md`. It preserves the parser, PDF operation, and Document
Project effective-content compatibility contracts without starting the separate
PublishMetadata work.

Phase 14 is closed through its final release boundary in `phase-14.md` plus
`phase-14-checklist.md`. It preserves the established PublishMetadata facade,
loading, realm, catalog, article-media, video, and RDF behavior through
internal responsibility extraction. The three retained hygiene records are
separate maintenance work; Phase 15 is now in progress under its own bounded
closure contract.
