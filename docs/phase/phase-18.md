# Phase 18: SmartDox Stabilization

Status: PLANNED

Plan date: 2026-11-18

## Goal

Resolve accumulated SmartDox defects in existing parser, site and native PDF
behavior through reproducible, bounded repairs and shared regression acceptance.
The initial worklist contains literal-URL preservation and deterministic closure
of PDF input readers. Preserve existing capabilities and consumer contracts.

## Origin

This Phase adopts `DEV-009` from the [KnowledgeHub PDF incident
record](../journal/2026/11/2026-11-18-literal-url-tilde-phase-registration.md).
The observed Cozy PDF invocation rejected a labeled SmartDox reference URL at
the parse stage. The exact parser cause and installed producer baseline must
be established during execution; the incident does not prove that the tilde
was interpreted specifically as strikethrough.

The user subsequently selected Phase 18 as a stabilization Phase on
2026-11-18. The [scope and inventory record](../journal/2026/11/2026-11-18-phase18-stabilization-scope.md)
extends that original URL item without starting implementation.

## Stabilization Worklist

| Phase item | Source record | Current evidence | Planned disposition |
| --- | --- | --- | --- |
| STAB18-B01 | DEV-009; original KnowledgeHub URL incident | Actual Cozy PDF invocation rejects the literal-tilde URL at parse time; exact producer baseline/cause still requires reproduction. | Reproduce and repair the SmartDox URL/markup boundary, preserving HTML/PDF destinations. |
| STAB18-B02 | HYG-PDF-INPUT-SOURCE-CLOSE-001 | Current `PdfOperationInputWorkspace.parse` still reads `Source.fromFile(...).mkString` without deterministic close. | Repair reader lifetime on success and failure, preserving UTF-8 input and diagnostic behavior. |

STAB18-00 reconciles retained incidents against current code, commits and
acceptance evidence before implementation. Admit another defect only with its
source/evidence, current reproduction or explicit reproduction task, affected
contract, owned repair boundary and validation target recorded in this worklist
and checklist. Freeze the admitted batch before repairs; later discoveries need
explicit disposition rather than recursive scope expansion. A stale OPEN record
alone is not evidence that a repaired defect remains present.

## Registered Additional Candidates

The following are registered candidates, not yet members of the frozen repair
batch. Phase and stages remain PLANNED. STAB18-00 must reconcile their installed
artifact evidence with current producer/dependency baselines, decide overlap and
freeze owned paths and acceptance before implementation. See the
[technical-guide investigation and overlap record](../journal/2026/11/2026-11-18-technical-guide-parser-phase18-candidates.md).

| Candidate | Evidence and affected contract | Proposed ownership and validation |
| --- | --- | --- |
| STAB18-C01 | CBD and Executable Specification guides; `See: [[target.dox][Label]]` fails without any tilde. Whitespace after an ordinary colon must separate prose from an inline macro. | SmartDox `DoxInlineParser` link/macro boundary; preserve genuine macros, link labels/destinations, localized/table contexts, and verify both guides through Cozy. Compare with STAB18-B01 before deciding shared repair ownership. |
| STAB18-C02 | Executable Specification guide; `#+begin_src scala` containing `<-` reaches XML parsing. Verbatim registration and property-line precedence are implicated. | SmartDox `Dox2Parser.Config` plus candidate Goldenport `LogicalBlocks`/`LogicalLines` boundary. Freeze any Goldenport repository/dependency scope explicitly; verify code-text preservation, ordinary annotations, parser regressions and actual Cozy PDF consumption. |

C01 is one shared defect candidate for both guides. C02 is a separate earlier
lexing blocker in the Executable Specification guide; repairing it alone does
not close C01. B01 retains its original literal-URL incident and destination
acceptance. Similar symptoms or a shared parser file do not establish duplicate
causes; retain all incident identities if a shared repair is later established.

## Scope

In scope:

- inventory unresolved defect reports and reconcile completed repairs before freezing the stabilization batch;
- close PDF input readers deterministically on successful reads and failures, retaining decoding, parser input and exception/diagnostic contracts;
- reproduce the original `[[https://www.iiia.csic.es/~enric/papers/Aamodt_1994_Case.pdf][Case-Based Reasoning, 1994]]` link in an isolated fixture;
- distinguish hyperlink destinations from ordinary inline markup while
  preserving existing supported link forms, labels and source modes;
- preserve literal and already-percent-encoded destinations through the common
  hyperlink model, HTML output and native LaTeX PDF;
- cover localized spans, Japanese-adjacent prose and table-cell contexts;
- retain existing tilde and other markup behavior outside URL destinations,
  plus structured diagnostics for genuinely malformed links; and
- verify the repaired producer through an actual Cozy PDF invocation using an
  isolated copy of the failing source fragment without a source preprocessor.

Out of scope:

- new features, general cleanup or architecture expansion without a defect-specific admission;
- a general URI grammar redesign or a new Markdown dialect;
- a Cozy-only URL rewrite, mandatory author-side percent encoding, PDF
  postprocessing, or changes to production manuscripts;
- unrelated parser refactoring, Phase 17 numbering/appendix work, and changes
  to other Phase states or priorities; and
- publication, deployment, upload or push.

## Stages

### STAB18-00: Accumulated Defect Inventory and Batch Admission

Stage Status:
- Current status: PLANNED
- Owner: SmartDox stabilization worklist
- Update rule: Accept after retained reports are reconciled with the current
  baseline and the exact defect batch and validation obligations are frozen.

Review incident/handoff and unresolved review records. Separate reproducible
defects, reproduction candidates, already-repaired items, unrelated maintenance
and planned features. Resolve the registered C01/C02 candidates and compare
C01 with B01 using separate colon-context and literal/encoded-URL controls.
Record admission, shared-repair linkage or deferral without losing incident IDs. Preserve original IDs and history. Existing private-source
isolation and generic closing-tag repairs remain regression baselines; old
unamended journals do not reopen them. Keep Phase 16/17 features and ordinary
naming/header/source-size cleanup under their existing ownership.

### URL18-01: Reproduction and Behavior Contract

Stage Status:
- Current status: PLANNED
- Owner: SmartDox hyperlink grammar and diagnostics
- Update rule: Accept after the installed producer and source mode are known,
  the original failure is reproduced, and expected behavior is specified.

Record the exact Cozy/SmartDox baseline, minimize the incident to a local
fixture, and establish where URL characters enter markup parsing. Confirm the
supported URL forms and delimiter/escape boundaries in the existing spec and
design before changing implementation. Keep raw `~` and `%7E` as separate
fixtures and preserve their respective destination representations.

### URL18-02: Parser and Projection Repair

Stage Status:
- Current status: PLANNED
- Owner: SmartDox parser, hyperlink model and native projections
- Update rule: Accept with behavioral executable specifications and focused
  validation of destination preservation and existing markup compatibility.

Repair the producer-owned boundary identified in URL18-01. Cover labeled and
unlabeled links where supported, localized/Japanese/table contexts, existing
query and fragment handling, and malformed delimiters. Verify HTML hyperlink
targets and LaTeX/PDF destinations without dropping, double-encoding or
reinterpreting the URL. Preserve the existing public parser/model contracts.

### RES18-01: PDF Input Reader Lifetime

Stage Status:
- Current status: PLANNED
- Owner: SmartDox PDF input/workspace resource lifecycle
- Update rule: Accept with deterministic reader closure and executable evidence
  for success/failure paths while preserving input and failure contracts.

Adopt HYG-PDF-INPUT-SOURCE-CLOSE-001 as STAB18-B02. Bound the repair to reader
acquisition/use/closure in the existing PDF input path. Cover successful reading
and exceptional reading/parsing paths with appropriate observable lifecycle
evidence, without relying solely on nondeterministic operating-system descriptor
counts or introducing a new public input API.

### URL18-03: Stabilization Acceptance and Closure

Stage Status:
- Current status: PLANNED
- Owner: SmartDox Phase acceptance and Cozy consumer evidence
- Update rule: Close only after native consumer acceptance, independent review,
  required final validation and the distinct release boundary succeed.

Validate each admitted defect through its focused executable specifications,
then run shared parser/site/PDF regression and the final repository gate once
the batch is stable. Retain regression coverage for previously repaired private
source isolation and generic closing tags.

Generate HTML and a native PDF from self-contained fixtures and exercise the
original literal URL through Cozy with the repaired SmartDox producer. Record
the actual link destinations and successful output, then complete independent
review, admitted repairs, final SmartDox validation and release bookkeeping.
Freeze any Cozy fixture repository scope explicitly before that acceptance;
this registration starts no Cozy implementation or validation.

## Completion Criteria

Every item in the [authoritative checklist](phase-18-checklist.md) is closed.
The original literal URL parses and reaches HTML and native PDF unchanged in
meaning without author-side rewriting; existing markup and malformed-link
diagnostics retain their contracts; PDF readers close on success and failure;
all other admitted defects meet their recorded acceptance, and the actual Cozy
consumer succeeds. Phase
registration alone is neither implementation nor acceptance.

## References

- [Stabilization scope and inventory](../journal/2026/11/2026-11-18-phase18-stabilization-scope.md)
- [Technical-guide candidates and overlap](../journal/2026/11/2026-11-18-technical-guide-parser-phase18-candidates.md)
- [PDF resource lifecycle finding](../journal/2026/09/2026-09-08-pdf-input-source-hygiene.md)
- [Checklist](phase-18-checklist.md)
- [Incident and registration record](../journal/2026/11/2026-11-18-literal-url-tilde-phase-registration.md)
