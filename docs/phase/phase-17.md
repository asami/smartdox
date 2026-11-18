# Phase 17: Numbered Figure/Table References and Appendices

Status: CLOSED

Closed on: 2026-11-19

Plan date: 2026-11-09

## Goal

Let authors refer to figures and tables by stable labels while SmartDox generates
their numbers, localized reference text and target links in HTML and native
LaTeX PDF. Inserting, deleting or reordering targets must update references
without manual number edits. The same Phase also provides semantic appendix designation, automatic appendix section numbering, contents and section references in both outputs.

## Origin

This Phase adopts `DEV-008` for appendix designation and numbering, as recorded in the [appendix journal](../journal/2026/11/2026-11-11-appendix-numbering-development-candidate.md), together with `DEV-007` from the
[registration journal](../journal/2026/11/2026-11-09-numbered-cross-reference-phase-registration.md),
following the Knowledge Harness article's need for automatic figure/table references.
Phase 16 remains independently PLANNED; this registration neither starts it nor
substitutes for its Cozy BoK consumer acceptance.

## Scope

In scope:

- semantic appendix designation, A/B appendix and A.1 subsection numbering, localized labels, contents and same-article appendix section references;

- same-article references in SmartDox `.dox` and the common Document model;
- shared reference resolution after existing include expansion and locale selection;
- parser/model behavior, HTML/DoxSite projection, and native LaTeX PDF;
- Japanese/English numbering and caption/reference kind names, including existing
  captioned figures/tables without numbered-reference syntax or target labels;
- structured source diagnostics, compatibility tests, and actual Cozy consumer
  acceptance using an isolated article copy; and
- Chrome PDF following the common HTML projection without a separate reference engine.

Out of scope:

- cross-document or page-number references, general chapter-based counters and lists of figures/tables (appendix behavior is explicitly in scope);
- Markdown-specific reference syntax or automatic changes to Pure Markdown parsing;
- a new include engine, consumer-only preprocessing, production article edits,
  publication, deployment or push; and
- discarding or reverting the existing Phase 17 parser, table-layout or article-media changes.

## Execution Entry

On 2026-11-16, the user selected normal sm-workflow Goal execution for the
complete Phase. The roughly two-hour provisional-execution condition does not
apply to this run. Every original implementation, executable-specification,
native ja/en HTML/PDF, actual Cozy consumer acceptance, independent review and
full SmartDox validation obligation remains required. The user confirmed that
the current uncommitted changes belong to Phase 17 and directed continuation
in this original checkout, preserving and using those changes as they stand.
The accepted Step commits, completed checks, and remaining release gates are recorded in the authoritative checklist.

## Stages

### NXR17-01: Grammar and Contract Confirmation

Stage Status:
- Current status: DONE
- Owner: SmartDox grammar and reference contract
- Update rule: Accept only after the proposed grammar, behavior and diagnostics are confirmed and the implementation design is promoted from notes to design.

- Confirm the planned grammar in docs/spec, numbering, locale, label validity, and compatibility with existing links and source modes.
- Confirm that the existing selected output locale controls caption and reference kind names together: Japanese 図/表 and English Figure/Table. Preserve the existing absent/invalid-locale contract; do not infer language from caption prose or the host environment.
- Confirm the planned implementation specification in docs/notes; record the stable design in docs/design before implementation.
- Specify structured diagnostic codes and their existing-stage classification; update the diagnostics specification and usage guide.
- Confirm explicit appendix designation, A/B appendix and A.1 subsection numbering, localized Appendix/付録 labels, contents and section-reference behavior. Decide figure/table counter behavior inside appendices and record the grammar before implementation.

### NXR17-02: Parser, Typed Model and Common Resolution

Stage Status:
- Current status: DONE
- Owner: SmartDox parser and document model
- Update rule: Accept only with source-located parser and resolution specifications for the confirmed contract.

- Retain figure labels alongside captions, preserve table labels, and resolve the existing label-only image behavior against the confirmed grammar.
- Add a typed numbered-reference node distinct from ordinary Hyperlink while preserving public constructors and visitor compatibility.
- Build an immutable per-document index after existing include expansion and locale selection; resolve forward, backward and repeated references.
- Verify independent figure/table sequences, unlabeled captioned targets, excluded hidden/decorative content, and terminal source diagnostics.
- Cover Japanese-adjacent text, table cells, localized spans, annotation order, escapes, document isolation, and existing inline macros.
- Retain appendix semantics through parsing, include expansion and locale selection; index appendix sections and references without requiring hand-written numbers in titles.

### NXR17-03: HTML Numbering and Reference Links

Stage Status:
- Current status: DONE
- Owner: Common SmartDox HTML projection
- Update rule: Accept only when captions, reference text and actual target IDs agree through the shared HTML path.

- Emit numbered captions, safe IDs and matching reference links as DOM text for Japanese and English.
- Verify standalone HTML, direct DoxSite and the common Cozy consumer route without consumer-only rewrites.
- Preserve ordinary links, media, source-root handling, locale selection and accessibility.
- Render appendix headings, contents entries and section-reference links with shared A/B and A.1 numbering and selected-locale labels.

### NXR17-04: LaTeX Numbered References and Typesetting

Stage Status:
- Current status: DONE
- Owner: SmartDox LaTeX converter and PDF operation
- Update rule: Accept only with real resolved forward references and the existing bounded process and error contracts intact.

- Emit native caption/label/ref pairs, including table labels after captions, with safe label encoding and the same numbering policy as HTML.
- Carry the selected PDF locale into native LaTeX caption names and reference kind names for both LuaLaTeX/UpLaTeX and standard/business formats. Existing captioned figures/tables must localize even without xref syntax or target labels; counters and target identifiers remain unchanged.
- Retain local latexmk and implement bounded Docker reruns for LuaLaTeX and UpLaTeX, performing DVI conversion last.
- Reject unresolved target references without treating literal prose question marks as failures; preserve finite timeouts and failure reporting.
- Verify that source-reference errors stop before external rendering and that existing table rules, wrapping and page orientation remain valid.
- Emit native \appendix at the appendix boundary and use native section/subsection numbering and labels; keep HTML and LaTeX appendix references consistent without article-specific TeX injection.

### NXR17-05: Native Acceptance, Review and Closure

Stage Status:
- Current status: CLOSED
- Owner: Phase 17 acceptance ledger
- Update rule: Close only after all checklist items, independent Phase review, admitted repairs, final full validation and the distinct release boundary succeed.

- Generate real Japanese/English HTML and LaTeX PDFs from self-contained fixtures and inspect all output pages and links.
- Verify `--locale en` emits Figure/Table and `--locale ja` emits 図/表 for both captions and numbered references. Include a caption-only fixture without xref syntax or labels, alternate locales in one process, and retain absent/invalid-locale behavior.
- Prove the native Cozy-to-SmartDox path needs no article-specific typesetting bridge, injected TeX settings, PDF rewriting or hand-written kind names; use the isolated Knowledge Harness fixture to verify captions and references together.
- Prove insertion, deletion and reordering update both outputs, unreferenced targets count, repeated references do not increment, and target identity is stable.
- Use an isolated copy of the Knowledge Harness article through the normal Cozy path; replace manual references and verify insertion/reordering without editing production sources.
- Document supported and unsupported output behavior; unsupported renderers must not silently discard the new reference node.
- Complete independent Phase review and any admitted focused repairs, run the final full SmartDox suite, and close through a distinct release commit.
- Use an isolated Live Prototyping fixture through Cozy to verify ja/en appendices, A/B and A.1 numbering, contents and section references after insertion/reordering, plus unchanged numbering for documents without appendices.

### Implemented output support

The shared HTML projection supports numbered figure and table captions and references, appendix headings, contents, and section references. This projection is used by native HTML and Cozy site output, and by the Chrome PDF route. The native LaTeX PDF route supports the same numbering and localized names with LuaLaTeX and UpLaTeX. The AsciiDoc visitor rejects numbered references and appendix nodes explicitly as unsupported; it does not silently discard them. The release evidence is recorded below.

## Completion Criteria

Every checklist item is closed against the confirmed contract. Appendix numbering, localized headings, contents and section references agree across HTML and native LaTeX; appendix insertion/reordering updates both outputs and documents without appendices retain their numbering. HTML and native
LaTeX PDF agree on localized figure/table references after target changes;
invalid references fail with source diagnostics; caption and reference kind names
follow the selected locale even without new reference syntax; existing links and
rendering contracts remain valid; real Cozy consumer acceptance, independent review,
final validation and the distinct release boundary succeed.

Each stage includes its behavioral executable specifications and focused checks.
The final full SmartDox validation is a closure gate, not a substitute for these
checks. SBT and Cozy/Dox execution must follow the required execution skills and
the repository's serialization rules. Evidence belongs in a verified ignored
`target/evidence/<run-id>/` or task-private external directory and is never staged.

## Local release result

SmartDox Phase 17 closed on 2026-11-19 in sm-workflow session
`20f34dedecda3f1af81df1c0e40e5cdf`. The distinct local release commit is
`5cbce8dea78cbe3defe105483eccc21abc040173`. The final compile and test passed, with 563 passing tests
across 53 suites and four previously ignored. The independent re-review
resolved the two documentation findings. See the
[authoritative checklist](phase-17-checklist.md) for the retained verification
scope.

## References

- [Authoritative checklist](phase-17-checklist.md)
- [Reference grammar](../spec/figure-table-cross-reference-grammar.md)
- [Planned implementation specification](../notes/figure-table-cross-references.md)
- [Registration and investigation record](../journal/2026/11/2026-11-09-numbered-cross-reference-phase-registration.md)
- [Caption locale requirement registration](../journal/2026/11/2026-11-09-figure-table-caption-locale-plan.md)

<!-- sm-workflow completion 20f34dedecda3f1af81df1c0e40e5cdf phase phase-17 -->
Accepted phase phase-17.
Evidence: 20f34dedecda3f1af81df1c0e40e5cdf:ordered-validation:474:validation
Evidence: file:///Users/asami/src/dev2025/cozy/target/smartdox-phase17-entry-20261116/resume-qualified-20261118/s05-candidate-revise-20261119/phase-final-review-result.json
Phase source accepted; normal local record/commit closure follows. No later synchronization outcome is inferred.
Source revision: b94be1660f01e5296e534b29dbacb80b5bb90ed7/df1d504bbdf3c2a0b2c0b31fac87bc03da44cedf. Source physical lines: start=34471; end=36352; net=1881. Cohort smartdox-phase17-20261116:unclassified (Step, class=unclassified, source=df1d504bbdf3c2a0b2c0b31fac87bc03da44cedf, window=2026-11-16T02:17:11.191344Z..2026-11-18T23:11:45.620789Z): eventual=5/5 (1); first-pass=0/5 (0); unknown first-pass=0; pending=0; outcomes=(accepted,5); profiles=standard@1/standard-2026-11-01; mixed=. NXR17-01 completion-ms=unavailable elapsed-ms=unavailable; NXR17-02 completion-ms=unavailable elapsed-ms=unavailable; NXR17-03 completion-ms=unavailable elapsed-ms=unavailable; NXR17-04 completion-ms=unavailable elapsed-ms=unavailable; NXR17-05 completion-ms=unavailable elapsed-ms=unavailable. codex tokens=unavailable unavailable; local tokens=unavailable unavailable. Ordinary-work observations do not establish model causality; missing resources are unavailable Issued profiles=standard@1. codex tokens=N/A (unavailable); tokens/net source line=N/A; N/A: attributable input/output usage is unavailable. local tokens=N/A (unavailable); tokens/net source line=N/A; N/A: attributable input/output usage is unavailable
Profile standard@1; mapping=caller-standard@standard-2026-11-01; logical dispatch=Capture(standard-2026-11-01,ordinary,Vector(ordinary, difficult, hardest),DELEGATED,None,HashMap(sol-medium -> difficult, ordinary -> difficult, small -> sol-medium, difficult -> hardest, mechanical -> small)); configured=unknown; selected=caller-retained or unknown; provider observations are retained separately per execution
Profile standard@1; mapping=caller-standard@standard-2026-11-01; logical dispatch=Capture(standard-2026-11-01,difficult,Vector(difficult, hardest),DELEGATED,None,HashMap(sol-medium -> difficult, ordinary -> difficult, small -> sol-medium, difficult -> hardest, mechanical -> small)); configured=unknown; selected=caller-retained or unknown; provider observations are retained separately per execution

No benchmark or model-causality claim. Missing original endpoints, usage, timestamps and launch observations remain unavailable.

Local record/commit closure is runtime-owned; later publication, return and synchronization outcomes are recorded separately.
