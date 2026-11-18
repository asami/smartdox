# Phase 17 Checklist: Numbered Figure/Table References and Appendices

This checklist is the authoritative progress ledger, not the normative grammar
or implementation design. Registration does not satisfy any acceptance item.

Phase Status: CLOSED

Closed on: 2026-11-19

## Execution Entry

- [x] Preserve and identify existing uncommitted work and exact repository baselines.
- [x] Apply the user’s 2026-11-16 direction to execute the complete Phase without the provisional two-hour condition; all original obligations remain. No estimate or split is claimed.
- [x] Select separate product-fixture, deliverable, management-record and ignored/task-private evidence destinations; never stage execution evidence.

## NXR17-01: Grammar and Contract Confirmation

Stage Status:
- Current status: DONE
- Owner: SmartDox grammar and reference contract
- Update rule: Accept only after the proposed grammar, behavior and diagnostics are confirmed and the implementation design is promoted from notes to design.

- [x] Confirm the planned grammar in docs/spec, numbering, locale, label validity, and compatibility with existing links and source modes.
- [x] Confirm one selected-locale contract for caption and reference kind names (ja: 図/表; en: Figure/Table), including unchanged absent/invalid-locale behavior and no language inference from prose or host settings.
- [x] Confirm the planned implementation specification in docs/notes; record the stable design in docs/design before implementation.
- [x] Specify structured diagnostic codes and their existing-stage classification; update the diagnostics specification and usage guide.
- [x] Confirm explicit appendix designation, A/B appendix and A.1 subsection numbering, localized Appendix/付録 labels, contents and section-reference behavior. Decide figure/table counter behavior inside appendices and record the grammar before implementation.

## NXR17-02: Parser, Typed Model and Common Resolution

Stage Status:
- Current status: DONE
- Owner: SmartDox parser and document model
- Update rule: Accept only with source-located parser and resolution specifications for the confirmed contract.

- [x] Retain figure labels alongside captions, preserve table labels, and resolve the existing label-only image behavior against the confirmed grammar.
- [x] Add a typed numbered-reference node distinct from ordinary Hyperlink while preserving public constructors and visitor compatibility.
- [x] Build an immutable per-document index after existing include expansion and locale selection; resolve forward, backward and repeated references.
- [x] Verify independent figure/table sequences, unlabeled captioned targets, excluded hidden/decorative content, and terminal source diagnostics.
- [x] Cover Japanese-adjacent text, table cells, localized spans, annotation order, escapes, document isolation, and existing inline macros.
- [x] Retain appendix semantics through parsing, include expansion and locale selection; index appendix sections and references without requiring hand-written numbers in titles.

## NXR17-03: HTML Numbering and Reference Links

Stage Status:
- Current status: DONE
- Owner: Common SmartDox HTML projection
- Update rule: Accept only when captions, reference text and actual target IDs agree through the shared HTML path.

- [x] Emit numbered captions, safe IDs and matching reference links as DOM text for Japanese and English.
- [x] Verify standalone HTML, direct DoxSite and the common Cozy consumer route without consumer-only rewrites.
- [x] Preserve ordinary links, media, source-root handling, locale selection and accessibility.
- [x] Render appendix headings, contents entries and section-reference links with shared A/B and A.1 numbering and selected-locale labels.

## NXR17-04: LaTeX Numbered References and Typesetting

Stage Status:
- Current status: DONE
- Owner: SmartDox LaTeX converter and PDF operation
- Update rule: Accept only with real resolved forward references and the existing bounded process and error contracts intact.

- [x] Emit native caption/label/ref pairs, including table labels after captions, with safe label encoding and the same numbering policy as HTML.
- [x] Pass the selected PDF locale into LuaLaTeX/UpLaTeX caption and reference kind names for standard/business formats, including captioned targets without xref syntax or labels; preserve counters and identifiers.
- [x] Retain local latexmk and implement bounded Docker reruns for LuaLaTeX and UpLaTeX, performing DVI conversion last.
- [x] Reject unresolved target references without treating literal prose question marks as failures; preserve finite timeouts and failure reporting.
- [x] Verify that source-reference errors stop before external rendering and that existing table rules, wrapping and page orientation remain valid.
- [x] Emit native \appendix at the appendix boundary and use native section/subsection numbering and labels; keep HTML and LaTeX appendix references consistent without article-specific TeX injection.

## NXR17-05: Native Acceptance, Review and Closure

Stage Status:
- Current status: CLOSED
- Owner: Phase 17 acceptance ledger
- Update rule: Close only after all checklist items, independent Phase review, admitted repairs, final full validation and the distinct release boundary succeed.

- [x] Generate real Japanese/English HTML and LaTeX PDFs from self-contained fixtures and inspect all output pages and links.
- [x] Verify native ja/en caption and reference names, a caption-only fixture without xref/labels, sequential locale isolation, and unchanged absent/invalid-locale behavior.
- [x] Verify the isolated Knowledge Harness fixture through Cozy without an article-specific typesetting bridge, injected TeX settings, PDF rewriting or hand-written kind names.
- [x] Prove insertion, deletion and reordering update both outputs, unreferenced targets count, repeated references do not increment, and target identity is stable.
- [x] Use an isolated copy of the Knowledge Harness article through the normal Cozy path; replace manual references and verify insertion/reordering without editing production sources.
- [x] Document supported and unsupported output behavior; unsupported renderers must not silently discard the new reference node.
- [x] Complete the initial independent integrated Phase review; its two documentation findings are subject to the current repair.
- [x] Run Phase compile and test before this documentation repair (563 passed in 53 suites, four previously ignored).
- [x] Complete independent release re-review and adoption of admitted repairs.
- [x] Run the final full SmartDox suite for the release candidate.
- [x] Close through a distinct release commit.
- [x] Use an isolated Live Prototyping fixture through Cozy to verify ja/en appendices, A/B and A.1 numbering, contents and section references after insertion/reordering, plus unchanged numbering for documents without appendices.

## Execution and verification evidence

The original baseline was `6e9685106cd9b1dfd7ec72599a5c1ff248f12ddc`;
the inherited work was preserved in non-acceptance checkpoint
`202107a41d810a3226ca27493335ca5094fc12bc`. The accepted NXR17-01 through
NXR17-05 Step commits, respectively, are `4992ec1510607749abb04743f0e23826e11252cb`,
`a39ec4671ebe4bd862e9416aebcf8c04c0936cb7`,
`e3135c1976c562826157844bbc69e0d23c854249`,
`6e265c1217bd655690c55d5dea12d7f590db04c6`, and
`c6adc147c5d7a99e075eb7fcc317fc1c3d9cf5ec`.

The retained Phase compile and test passed; the test reported 563 passing tests
in 53 suites and four previously ignored. Native matrix inspection covers ja/en
HTML and LuaLaTeX/UpLaTeX PDFs, including baseline, insertion, deletion,
reordering, caption-only and no-appendix cases; the appendix PDFs include
valid links and destinations through BA. Isolated normal Cozy runs cover both
Knowledge Harness figure/table references and Live Prototyping appendices.
The original articles were not modified. The private English Live fixture alone
normalized a legacy bracket phrase for its parser. The retained evidence index is
`/Users/asami/src/dev2025/cozy/target/smartdox-phase17-entry-20261116/resume-qualified-20261118/integrated-phase17-evidence-20261119.md`;
its linked artifacts and the integrated review record provide detailed receipts.

The independent release re-review resolved both findings from the integrated
review. The final Phase compile and test passed after those repairs
(`20f34dedecda3f1af81df1c0e40e5cdf:ordered-validation:474:validation`).
The suite reported 563 passed tests in 53 suites and four previously ignored.
sm-workflow recorded local completion in the same session after the distinct
release commit `5cbce8dea78cbe3defe105483eccc21abc040173`.

## References

- [Phase plan](phase-17.md)
- [Reference grammar](../spec/figure-table-cross-reference-grammar.md)
- [Planned implementation specification](../notes/figure-table-cross-references.md)
