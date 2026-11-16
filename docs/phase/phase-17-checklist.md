# Phase 17 Checklist: Numbered Figure/Table References and Appendices

This checklist is the authoritative progress ledger, not the normative grammar
or implementation design. Registration does not satisfy any acceptance item.

Phase Status: PLANNED

## Execution Entry

- [ ] Preserve and identify existing uncommitted work and exact repository baselines.
- [ ] Estimate and, if necessary, split the Phase before source mutation under the provisional Phase convention.
- [ ] Select separate product-fixture, deliverable, management-record and ignored/task-private evidence destinations; never stage execution evidence.

## NXR17-01: Grammar and Contract Confirmation

Stage Status:
- Current status: PLANNED
- Owner: SmartDox grammar and reference contract
- Update rule: Accept only after the proposed grammar, behavior and diagnostics are confirmed and the implementation design is promoted from notes to design.

- [ ] Confirm the planned grammar in docs/spec, numbering, locale, label validity, and compatibility with existing links and source modes.
- [ ] Confirm one selected-locale contract for caption and reference kind names (ja: 図/表; en: Figure/Table), including unchanged absent/invalid-locale behavior and no language inference from prose or host settings.
- [ ] Confirm the planned implementation specification in docs/notes; record the stable design in docs/design before implementation.
- [ ] Specify structured diagnostic codes and their existing-stage classification; update the diagnostics specification and usage guide.
- [ ] Confirm explicit appendix designation, A/B appendix and A.1 subsection numbering, localized Appendix/付録 labels, contents and section-reference behavior. Decide figure/table counter behavior inside appendices and record the grammar before implementation.

## NXR17-02: Parser, Typed Model and Common Resolution

Stage Status:
- Current status: PLANNED
- Owner: SmartDox parser and document model
- Update rule: Accept only with source-located parser and resolution specifications for the confirmed contract.

- [ ] Retain figure labels alongside captions, preserve table labels, and resolve the existing label-only image behavior against the confirmed grammar.
- [ ] Add a typed numbered-reference node distinct from ordinary Hyperlink while preserving public constructors and visitor compatibility.
- [ ] Build an immutable per-document index after existing include expansion and locale selection; resolve forward, backward and repeated references.
- [ ] Verify independent figure/table sequences, unlabeled captioned targets, excluded hidden/decorative content, and terminal source diagnostics.
- [ ] Cover Japanese-adjacent text, table cells, localized spans, annotation order, escapes, document isolation, and existing inline macros.
- [ ] Retain appendix semantics through parsing, include expansion and locale selection; index appendix sections and references without requiring hand-written numbers in titles.

## NXR17-03: HTML Numbering and Reference Links

Stage Status:
- Current status: PLANNED
- Owner: Common SmartDox HTML projection
- Update rule: Accept only when captions, reference text and actual target IDs agree through the shared HTML path.

- [ ] Emit numbered captions, safe IDs and matching reference links as DOM text for Japanese and English.
- [ ] Verify standalone HTML, direct DoxSite and the common Cozy consumer route without consumer-only rewrites.
- [ ] Preserve ordinary links, media, source-root handling, locale selection and accessibility.
- [ ] Render appendix headings, contents entries and section-reference links with shared A/B and A.1 numbering and selected-locale labels.

## NXR17-04: LaTeX Numbered References and Typesetting

Stage Status:
- Current status: PLANNED
- Owner: SmartDox LaTeX converter and PDF operation
- Update rule: Accept only with real resolved forward references and the existing bounded process and error contracts intact.

- [ ] Emit native caption/label/ref pairs, including table labels after captions, with safe label encoding and the same numbering policy as HTML.
- [ ] Pass the selected PDF locale into LuaLaTeX/UpLaTeX caption and reference kind names for standard/business formats, including captioned targets without xref syntax or labels; preserve counters and identifiers.
- [ ] Retain local latexmk and implement bounded Docker reruns for LuaLaTeX and UpLaTeX, performing DVI conversion last.
- [ ] Reject unresolved target references without treating literal prose question marks as failures; preserve finite timeouts and failure reporting.
- [ ] Verify that source-reference errors stop before external rendering and that existing table rules, wrapping and page orientation remain valid.
- [ ] Emit native \appendix at the appendix boundary and use native section/subsection numbering and labels; keep HTML and LaTeX appendix references consistent without article-specific TeX injection.

## NXR17-05: Native Acceptance, Review and Closure

Stage Status:
- Current status: PLANNED
- Owner: Phase 17 acceptance ledger
- Update rule: Close only after all checklist items, independent Phase review, admitted repairs, final full validation and the distinct release boundary succeed.

- [ ] Generate real Japanese/English HTML and LaTeX PDFs from self-contained fixtures and inspect all output pages and links.
- [ ] Verify native ja/en caption and reference names, a caption-only fixture without xref/labels, sequential locale isolation, and unchanged absent/invalid-locale behavior.
- [ ] Verify the isolated Knowledge Harness fixture through Cozy without an article-specific typesetting bridge, injected TeX settings, PDF rewriting or hand-written kind names.
- [ ] Prove insertion, deletion and reordering update both outputs, unreferenced targets count, repeated references do not increment, and target identity is stable.
- [ ] Use an isolated copy of the Knowledge Harness article through the normal Cozy path; replace manual references and verify insertion/reordering without editing production sources.
- [ ] Document supported and unsupported output behavior; unsupported renderers must not silently discard the new reference node.
- [ ] Complete independent Phase review and any admitted focused repairs, run the final full SmartDox suite, and close through a distinct release commit.
- [ ] Use an isolated Live Prototyping fixture through Cozy to verify ja/en appendices, A/B and A.1 numbering, contents and section references after insertion/reordering, plus unchanged numbering for documents without appendices.

## References

- [Phase plan](phase-17.md)
- [Planned grammar](../spec/figure-table-cross-reference-grammar.md)
- [Planned implementation specification](../notes/figure-table-cross-references.md)
