# SmartDox Development Strategy

Date: 2026-08-16

Status: active

## Direction

SmartDox evolves the structured-document and site-generation foundation used
by direct sites such as SimpleModeling.org and by Cozy-built BoKs. It owns
provider-neutral document, publication-metadata, and site-projection behavior;
it does not own site-specific widget styling, external video hosting, or BoK
artifact storage.

## Phase Roadmap

### Phase 1: Article Media Publication and Site Projection

Status: closed.

Purpose:

- define a provider-neutral article/media publication input that associates an
  article and locale with a detailed infographic and a video presentation;
- project that association consistently into SmartDox article pages and Notice
  metadata for global and category pages;
- preserve `VideoPublication` as a compatible existing input; and
- provide the metadata boundary consumed by SimpleModeling.org widgets and by
  Cozy BoK site builds.

Primary reference:

- `docs/phase/phase-1.md`
- `docs/phase/phase-1-checklist.md`
- `docs/notes/article-media-publication-and-site-projection.md`

### Phase 2: RDF Term Syntax and Resolution

Status: closed.

Purpose:

- implement the parser, AST, CURIE/IRI normalization, and deterministic
  resolution foundation for RDF term forms; and
- prove accepted and rejected source forms through focused executable
  specifications.

Primary reference:

- `docs/phase/phase-2.md`
- `docs/phase/phase-2-checklist.md`

### Phase 3: RDF Term Display and Occurrence Metadata

Status: closed.

Purpose:

- render a resolved concept as locale-aware visible and spoken forms; and
- retain its RDF identity in stable HTML occurrence metadata.

Primary reference:

- `docs/phase/phase-3.md`
- `docs/phase/phase-3-checklist.md`

### Phase 4: RDF Term Knowledge-Graph Projection

Status: closed.

Purpose:

- emit the resolved concept IRI through RDF/JSON-LD and BoK-ready occurrence
  records without label-based identity reconstruction.

Primary reference:

- `docs/phase/phase-4.md`
- `docs/phase/phase-4-checklist.md`

### Phase 5: RDF Term Compatibility

Status: closed.

Purpose:

- preserve existing supported glossary behavior while introducing precise RDF
  term controls and executable compatibility evidence.

Primary reference:

- `docs/phase/phase-5.md`
- `docs/phase/phase-5-checklist.md`

### Phase 6: SimpleModeling.org RDF Term Acceptance

Status: closed.

Purpose:

- prove the bounded external terminology fixtures and record the downstream
  BoK/MCP handoff without implementing those services.

Primary reference:

- `docs/phase/phase-6.md`
- `docs/phase/phase-6-checklist.md`

### Phase 7: Generic Inline Open-Tag Grammar

Status: closed.

Purpose:

- complete generic boolean-attribute and self-closing inline open-tag parsing
  deferred from Phase 2; and
- preserve established quoted-attribute and RDF terminology behavior.

Primary reference:

- `docs/phase/phase-7.md`
- `docs/phase/phase-7-checklist.md`

### Phase 8: RDF Graph Literal Label Projection

Status: closed.

Purpose:

- ensure every generated `metadata/rdf/graph.json` node has a deterministic,
  non-empty display label;
- define and implement SmartDox fallback display semantics for language-tagged,
  typed, and plain literal nodes whose lexical values are empty; and
- preserve RDF node identity, triples, JSON-LD/Turtle semantics, ordinary
  nonempty literal labels, and graph ordering while correcting the projection.

Observed consumer evidence:

- SimpleModeling.org generated empty labels for `literal::en` and
  `literal::ja` nodes, and Cozy public finalization rejected those empty
  labels. This phase keeps the correction in SmartDox and does not relax Cozy
  validation.

Primary reference:

- `docs/phase/phase-8.md`
- `docs/phase/phase-8-checklist.md`

### Phase 9: Localized PDF Contract and Source-Document Selection

Status: closed through the final release boundary.

Purpose:

- define the public article-PDF and summary-slides-PDF role contract; and
- select one exact locale from a bilingual SmartDox source document while
  preserving locale-neutral content and reporting invalid selections
  deterministically.

Primary reference:

- `docs/phase/phase-9.md`
- `docs/phase/phase-9-checklist.md`

### Phase 9.1: Localized PDF Registry and Article/Notice Projection

Status: closed through the final release boundary.

Purpose:

- implement the accepted PDF roles in publication metadata; and
- project the exact-locale references to ordinary articles and global and
  category-local Notices without changing existing media behavior.

Primary reference:

- `docs/phase/phase-9.1.md`
- `docs/phase/phase-9.1-checklist.md`

### Phase 10: Markdown Image Admission and PDF Image Semantics

Status: closed through the final release boundary.

Purpose:

- admit ordinary Markdown `![alt](path)` and established SmartDox image forms
  into one common image model; and
- preserve Japanese alt text and source-relative resources through PDF
  conversion without source punctuation leakage or a Cozy workaround.

Primary reference:

- `docs/phase/phase-10.md`
- `docs/phase/phase-10-checklist.md`

### Phase 11: DoxSite Source-Root Semantics for Local Resources

Status: closed through the final release boundary.

Purpose:

- give origin-backed and virtual DoxSite Markdown pages an explicit source-root
  context for local resources; and
- preserve deterministic containment without host-filesystem access for virtual
  pages or a Cozy workaround; root-absent pages reject Markdown images with the
  stable unsupported-resource diagnostic without a process-current-directory
  fallback.

Primary reference:

- `docs/phase/phase-11.md`
- `docs/phase/phase-11-checklist.md`
- `docs/spec/doxsite-source-root-semantics.md`

### Phase 12: Structured Rendering Diagnostics and Terminal Failure Semantics

Status: closed through the final release boundary.

Purpose:

- expose source-located `document.syntax.invalid` diagnostics instead of
  parser-internal terminal-state dumps;
- distinguish parse, locale-selection, diagram-generation, and typesetting
  failures through one typed rendering-stage contract; and
- mark deterministic input failures terminal and non-retryable before external
  process startup, while leaving caller-side retry orchestration to Cozy.

Primary reference:

- `docs/phase/phase-12.md`
- `docs/phase/phase-12-checklist.md`
- `docs/design/structured-rendering-diagnostics.md`
- `docs/spec/structured-rendering-diagnostics.md`

### Phase 13: Parser and PDF Operation Responsibility Decomposition

Status: closed through the final release boundary.

Purpose:

- separate cohesive internal responsibilities from the SmartDox inline and
  document parser facades; and
- separate PDF input/workspace, locale/site projection, and renderer invocation
  behind the existing PDF operation contract without changing observable
  behavior; and
- preserve the established Document Project public URL by making its effective
  `xxx.dox` identity available consistently to DoxSite links and Antora while
  retaining physical `index.dox` source/package semantics.

Primary reference:

- `docs/phase/phase-13.md`
- `docs/phase/phase-13-checklist.md`
- `docs/design/parser-pdf-responsibility-decomposition.md`
- `docs/spec/parser-pdf-decomposition-compatibility.md`

### Phase 14: PublishMetadata Responsibility Decomposition

Status: closed through the final release boundary.

Purpose:

- separate `PublishMetadata` loading, article-media, registry, catalog-page,
  video-publication, and RDF-artifact responsibilities behind its existing
  facade; and
- preserve all established public methods, nested public model identities, and
  compatibility behavior with deterministic executable evidence.

Primary reference:

- `docs/phase/phase-14.md`
- `docs/phase/phase-14-checklist.md`
- `docs/design/publish-metadata-responsibility-decomposition.md`
- `docs/spec/publish-metadata-decomposition-compatibility.md`

### Phase 15: Article Header Metadata and Media Actions

Status: force released with exceptions recorded.

Scheduling note: Phase 15 established its operational baseline through the
exception-recorded force-release commit
`34d27df6b8516951d2f664bc60e5be1f556f2901`. Its ordinary Phase ledger is
intentionally not rewritten to claim normal review closure. Actual Cozy BoK
fixture acceptance is owned by planned Phase 16 as `DEV-006`.

Purpose:

- introduce a title-adjacent metadata strip and button-style media action group
  for available video, summary-slides PDF, article PDF, and infographic roles;
- render the registered infographic immediately below the effective LEAD with
  an accessible deterministic no-LEAD fallback; and
- expose the same provider-neutral DoxSite projection to direct SmartDox sites
  and Cozy-built BoKs without a Cozy-only HTML or registry contract.

Primary reference:

- `docs/phase/phase-15.md`
- `docs/phase/phase-15-checklist.md`
- `docs/notes/article-header-metadata-and-media-actions.md`

### Phase 16: Cozy BoK Consumer Acceptance

Status: planned.

Purpose:

- prove, with an actual Cozy-built BoK fixture, that the unchanged direct
  DoxSite article-header projection is consumed under the established virtual
  source-root semantics; and
- preserve the SmartDox-owned projection without a Cozy-only HTML rewrite,
  preprocessor, registry schema, or product mutation responsibility.

Primary reference:

- `docs/phase/phase-16.md`
- `docs/phase/phase-16-checklist.md`
- `docs/journal/2026/09/2026-09-09-phase-16-cozy-bok-consumer-acceptance-registration.md`

### Phase 17: Numbered Figure and Table Cross-References

Status: planned.

Purpose:

- resolve stable labels to localized figure/table numbers and links in the
  common SmartDox HTML and native LaTeX PDF paths;
- make existing caption kind names follow the selected locale (ja: 図/表;
  en: Figure/Table), even without numbered-reference syntax or target labels; and
- verify automatic reference updates after target insertion/reordering through
  native fixtures and an isolated Cozy consumer article.

Primary reference:

- [Phase 17](../phase/phase-17.md)
- [Phase 17 checklist](../phase/phase-17-checklist.md)
- [Registration journal](../journal/2026/11/2026-11-09-numbered-cross-reference-phase-registration.md)
- [Caption locale requirement](../journal/2026/11/2026-11-09-figure-table-caption-locale-plan.md)

### Phase 18: SmartDox Stabilization

Status: planned.

Purpose:

- reconcile accumulated defects and freeze one bounded stabilization batch, retaining original finding identities and already-repaired regression baselines;
- disposition the registered technical-guide parser candidates STAB18-C01/C02, including overlap with the existing URL incident and explicit Goldenport scope before any repair admission;
- close PDF input readers deterministically on successful and exceptional paths (HYG-PDF-INPUT-SOURCE-CLOSE-001);
- accept valid hyperlink destinations containing literal `~` without requiring author-side URL rewriting;
- preserve destinations through the common parser/model, HTML and native LaTeX PDF while retaining ordinary inline markup and malformed-link diagnostics; and
- prove the original KnowledgeHub reference-link case through an actual Cozy PDF consumer fixture.

Primary reference:

- [Phase 18](../phase/phase-18.md)
- [Phase 18 checklist](../phase/phase-18-checklist.md)
- [Stabilization scope and inventory](../journal/2026/11/2026-11-18-phase18-stabilization-scope.md)
- [Incident and registration](../journal/2026/11/2026-11-18-literal-url-tilde-phase-registration.md)

## Current Priority

DEV-007/DEV-008 remain registered as PLANNED Phase 17; DEV-009 is registered
as PLANNED Phase 18. This registration activates no Phase and changes no
existing priority; Phase 16 retains its independent consumer-acceptance scope.

Phase 7 is closed by Step commit
`496fa8c1af8ef2e75d473f4b05c25061397fb5d8` (`Phase 7: complete generic
inline open-tag grammar`), its mandatory Phase-full review, the accepted
focused closure review for `CB-P7-FULL-001`, and final mandatory full-suite
invocation `49720-20260821T020637Z` with logical argv `["--batch", "test"]`
(261 succeeded / 0 failed across 32 suites; `sbt_exit=0`, `wrapper_exit=0`,
`lock=released`). Phase 8 is closed by release commit
`1ba56ec` (`Phase 8: close RDF graph literal label projection`).

Phase 9 closes through this release boundary after its PDF-role contract and
strict single-document locale selector were accepted in Step commits
`fe23fc82936821d2da5c76250be6f1e9d353db10` and
`834823b3118a6e08cf2eae5b4987111382f2dd67`. The mandatory Phase review
findings `CB-P9-FULL-001` and `CB-P9-FULL-002` converged through focused
re-review; the frozen final release suite with logical argv `["--batch",
"test"]` must pass before the distinct release commit succeeds. No successor
is automatically activated.

Phase 9.1 closes through this release boundary after its localized PDF registry
and article/Notice projections were accepted in Step commits
`5f479beda29355de3a728a4bd145d322547e5181` and
`ec0a119b16f1ed95c83ae93c619760e09408903f`. The mandatory Phase full review
found `CPB-APDF91-001`; focused repair validation passed 36/36 and the
independent focused closure re-review returned `SEALED_LEDGER PASS`. The frozen
final release suite with logical argv `["--batch", "test"]` must pass before
the distinct release commit succeeds. No Cozy implementation or downstream
consumer acceptance is activated by this closure.

Phase 10 closes through this release boundary after Markdown-image grammar and
model documentation Step commit `64c8d895e86167dff1af69db16bd97175c907a91`,
parser/PDF admission Step commit
`413d0f501ab4e1d3bd5fc13fd7bd315bcce4a235`, and deterministic conversion
acceptance Step commit `9e00eaad9710dd6ba3dcdc8a5d9064843dcb0405`. The
mandatory Phase full review found only `CPB-P10-01`, which the accepted M0
closure correction resolved. The frozen final release suite with logical argv
`["--batch", "test"]` must pass before the distinct release commit succeeds.
No Cozy preprocessor or PDF receipt contract is introduced, and no successor
Phase is activated by this closure.

Phase 11 closes through this release boundary after its accepted DSROOT11-01
parser-context Step commit `e07a73549afc00ce6e7864fe252a44898cebc2d8` and
DSROOT11-02 DoxSite-propagation Step commit
`b6faf1735964a1d7cafa273aa1733fd1becee6d7`. It completes the DoxSite consumer
follow-up: explicit physical, virtual, and absent source-root semantics for
Markdown images. Root-absent pages reject Markdown images with the stable
unsupported-resource diagnostic without a process-current-directory fallback.
It does not alter Phase 10's grammar or PDF contract. The Phase review is
sealed; its authoritative closure requires the final full SmartDox suite and
the distinct release commit. No publication, push, deployment, or downstream
consumer acceptance is claimed.

Phase 12 closes through this release boundary after its diagnostic vocabulary,
parser/PDF propagation, and executable-acceptance Steps were committed in
`feeacbd9a36ed7a0fab73ff1498295f292f931c7`,
`67390bc6c39a821c4c2f54f8acaf370c5e3c4f6e`,
`8fd5a4e04d5dd6358b09e45c64021db38a7d2739`, and
`ba012304db7d0458898c5f493000965107449ea1`. The independent Phase review
findings converged through two bounded repair cycles; the focused closure
re-review is clean and `P12-FULL-REPAIR-VAL-013` passed 111 focused tests.
The final full SmartDox suite and this distinct release commit make the closure
authoritative. The phase retains the SmartDox diagnostic and retryability
contract only; Cozy workflow retries and Cozy launcher/local-wrapper resolution
remain outside its boundary. No successor Phase is activated by this closure.

Phase 13 is closed through its final release boundary after its accepted parser,
PDF-operation, and effective-content compatibility Steps. Its final release
does not activate either the PublishMetadata decomposition or Phase 15.

Phase 14 is closed through its final release boundary after compatibility
coverage commit `e0c7c0d130a276f8cffc18da215844eadf503223`, article-media
extraction commit `dfa589c848209e3971416079c18bdbf7f9de99b1`, and registry,
catalog, video, and RDF extraction commits
`a64dafecdeadc4c1016e3a865e1ae82df84d0804`,
`b20bdf21a97b034cd4f19826d9b07343614f3ff4`, and
`728b495088faa416b3b6ea95472a8e3679c1f07c`. The mandatory full review found
no Current Phase Blocker. Its retained hygiene records remain separate
maintenance work. Phase 15 is force released with the auditable exceptions in
`2026-09-09-phase-15-force-release.md`; it does not claim ordinary ledger
closure. DEV-006 is registered as planned Phase 16 and has not begun consumer
fixture execution.

## 9. Development Item Status

| ID | Source | Development item | Disposition | Target | Status |
| --- | --- | --- | --- | --- | --- |
| DEV-001 | `docs/journal/2026/08/2026-08-18-phase-2-deferred-work.md` (`P2-DFW-001`) | Complete the deferred generic boolean-attribute and self-closing inline open-tag grammar paths. | NEW_PHASE | [Phase 7](../phase/phase-7.md) | CLOSED |
| DEV-002 | SimpleModeling.org generated RDF graph evidence and Cozy public finalization feedback | Ensure generated RDF graph literal nodes have deterministic non-empty labels through SmartDox projection fallback semantics, then separately verify regenerated-site finalization and consumer acceptance. | NEW_PHASE | [Phase 8](../phase/phase-8.md) | CLOSED |
| DEV-003 | Cozy Phase 39 scope decision on 2026-08-29 | Admit Markdown image syntax into the common SmartDox image model and preserve alt text, source-relative paths, and deterministic PDF-path behavior without a Cozy-local preprocessor. | NEW_PHASE | [Phase 10](../phase/phase-10.md) | CLOSED |
| DEV-P10-01 | Phase 10 full review | Define explicit physical/virtual DoxSite source-root semantics for Markdown-image consumers instead of relying on a current-directory fallback. | ADOPTED | [Phase 11](../phase/phase-11.md) | CLOSED |
| DEV-004 | KnowledgeHub weekly-report PDF incident on 2026-09-07 | Replace parser-internal failure dumps with source-located structured rendering diagnostics, preserve stage identity through PDF generation, and expose deterministic failures as terminal/non-retryable. | NEW_PHASE | [Phase 12](../phase/phase-12.md) | CLOSED THROUGH FINAL RELEASE BOUNDARY |
| HYG-P10-02 | Phase 10 full review | Separate the remaining inline/document parser and PDF-operation responsibilities while preserving their existing facades and executable behavior. | ADOPTED | [Phase 13](../phase/phase-13.md) | CLOSED THROUGH FINAL RELEASE BOUNDARY |
| HYG-APDF91-001 | Phase 9.1 full review | Separate the PublishMetadata responsibilities while preserving the established facade and executable behavior. | ADOPTED | [Phase 14](../phase/phase-14.md) | CLOSED THROUGH FINAL RELEASE BOUNDARY |
| DEV-005 | `docs/journal/2026/09/2026-09-08-article-header-media-discoverability-decision.md` | Add an extensible title-adjacent metadata strip and discoverable media actions, render the registered infographic below the effective LEAD, and reuse the common projection in Cozy-built BoKs. | NEW_PHASE | [Phase 15](../phase/phase-15.md) | FORCE RELEASED — EXCEPTIONS RECORDED |
| DEV-006 | `docs/journal/2026/09/2026-09-09-phase-15-cozy-consumer-acceptance-deferral.md` | Prove actual Cozy BoK fixture consumption of the unchanged direct DoxSite projection, with SmartDox and Cozy initially frozen for an explicitly invoked cross-repository acceptance Phase. | ADOPTED | [Phase 16](../phase/phase-16.md) | PLANNED |
| DEV-007 | [2026-11-09 registration](../journal/2026/11/2026-11-09-numbered-cross-reference-phase-registration.md) | Add same-article numbered figure/table references with shared resolution, locale-driven caption/reference kind names (including caption-only figures/tables), HTML/LaTeX projection and actual Cozy consumer acceptance. | NEW_PHASE | [Phase 17](../phase/phase-17.md) | PLANNED |
| DEV-008 | [2026-11-11 appendix request](../journal/2026/11/2026-11-11-appendix-numbering-development-candidate.md) | Add semantic appendix designation, automatic appendix numbering and consistent HTML/LaTeX headings, contents and references through Cozy. | ADOPTED | [Phase 17](../phase/phase-17.md) | PLANNED |
| DEV-009 | [URL incident](../journal/2026/11/2026-11-18-literal-url-tilde-phase-registration.md); [stabilization scope](../journal/2026/11/2026-11-18-phase18-stabilization-scope.md) | Stabilize existing SmartDox behavior through a frozen accumulated-defect batch; initially preserve literal/encoded hyperlink URLs through native HTML/PDF and actual Cozy acceptance. | NEW_PHASE | [Phase 18](../phase/phase-18.md) | PLANNED |
| HYG-PDF-INPUT-SOURCE-CLOSE-001 | [Phase 13 PDF input finding](../journal/2026/09/2026-09-08-pdf-input-source-hygiene.md); [current inventory](../journal/2026/11/2026-11-18-phase18-stabilization-scope.md) | Close PDF input readers deterministically on success and failure while retaining UTF-8, parser and diagnostic behavior; tracked as STAB18-B02. | ADOPTED | [Phase 18](../phase/phase-18.md) | PLANNED — REPAIR UNSTARTED |
| STAB18-C01 | [Technical-guide parser investigation](../journal/2026/11/2026-11-18-technical-guide-parser-phase18-candidates.md) | Preserve the prose/inline-macro boundary for colon-space followed by an Org-style link; shared CBD/Executable Specification candidate, compared with STAB18-B01 before repair admission. | CANDIDATE | [Phase 18](../phase/phase-18.md) | REGISTERED — BATCH ADMISSION PENDING |
| STAB18-C02 | [Technical-guide parser investigation](../journal/2026/11/2026-11-18-technical-guide-parser-phase18-candidates.md) | Preserve literal source-block content including Scala `<-`; reconcile verbatim registration/property-line precedence and explicitly freeze SmartDox/Goldenport dependency ownership. | CANDIDATE | [Phase 18](../phase/phase-18.md) | REGISTERED — BATCH ADMISSION PENDING |
