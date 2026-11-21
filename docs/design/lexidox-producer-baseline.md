# LexiDox producer baseline and Cozy handoff

Status: contract for future implementation, updated 2026-11-21. This document and the
[version 1 specification](../spec/lexidox-knowledge-space.md) define the
SmartDox producer boundary; they do not deliver a built producer or close Cozy
Phase 92 or 93.

## Sources and authority

The adopted conceptual proposal is SimpleModeling.org
[`docs/notes/lexidox-knowledge-space-context-schema.md` at
`25a87f783a358556ed3ddf7d97cc43a41b5efafb`](https://github.com/asami/simplemodelingorg/blob/25a87f783a358556ed3ddf7d97cc43a41b5efafb/docs/notes/lexidox-knowledge-space-context-schema.md).
It supplies the Space, Term, Concept, form and section distinctions; its
examples and open questions are proposals, not implemented grammar. The joint
Phase 92/93 requirements and order are separately pinned to Cozy
[`docs/notes/lexidox-phase92-93-integration.md` at
`8b6c7588961bb09d8c90944d384b1f960d3cff9c`](https://github.com/asami/cozy/blob/8b6c7588961bb09d8c90944d384b1f960d3cff9c/docs/notes/lexidox-phase92-93-integration.md)
(LX-J01–08). The originating task request is
`codex-app-user-message:01a1f686-1d63-77e2-b663-a7a4770befb8`, revision 1.
These pins are distinct: the joint plan assigns delivery; it does not amend the
committed proposal. This contract makes concrete choices at the producer
boundary. Any later refinement needs its own revision and compatibility review.

## Boundary and current state

SmartDox owns parsing through the existing Dox parser, semantic validation,
resolution, source spans and canonical serialization. DoxSite continues to
admit and parse its existing physical/virtual sources and project the resulting
content; the LexiDox profile adds a semantic layer without replacing the build,
rewriting documents or creating a parallel parser. Cozy consumes the built,
versioned producer result and passes it through its Core/Document route; it
must not reconstruct identities or invent a hand-built substitute. SimpleModeling
owns the meaning proposal and profile content; Cozy owns downstream integration
and output evidence.

The current [RDF terminology specification](../spec/rdf-grounded-terminology.md)
describes shipped parser-backed explicit `<term ref>`, `<dfn about>`, `noterm`,
source-located resolution, display and RDF occurrence projection. The existing
[SmartDox grammar](../spec/smartdox-grammar.md) also documents glossary Markdown
and common metadata, and `Glossary` collects titles and aliases; the dashboard
currently reads `term_type`. Those capabilities are not evidence of v1
Space-aware lexical lookup, v1 sections, the new interchange, or its RDF graph.
In particular the existing explicit RDF resolver has no label fallback. The
new `<lexiref>` scope lookup is a separate opt-in semantic operation, leaving
that invariant intact. Existing `term_type` is reused by normalization rather
than introducing a second classification; the new `concept_type` is canonical
for v1 and `knowledge_form` remains independent.

The old RDF contract identifies a concept with a supplied or established
path-shaped IRI. V1 retains that exact IRI as a Concept when explicitly supplied;
it adds separate Term and page identities and never assumes equal labels imply
identity. Existing non-v1 data and output are untouched. A registry supplies
Space IRIs, while each page supplies Term, Concept and page IRIs and the build
supplies a source-document IRI. All are stable across file moves. The profile
specifies a bounded section vocabulary and source-located errors; extensions
are registered profiles, not arbitrary uppercase headings. Preserving original
headings and ordered body nodes makes legacy `SimpleModeling` normalization
non-destructive.

## Implementation sequence and admission

1. Implement and specify parser integration and typed v1 metadata using the
   existing AST and source locations; support v1 profile registration, section
   validation and compatibility without changing the default legacy route.
2. Implement registry validation, explicit lexical resolution and structured
   diagnostics, followed by the ordered interchange and RDF/JSON-LD projection.
   Retain explicit RDF terminology resolution and existing DoxSite behavior.
3. Build a uniquely identified SmartDox producer revision/artifact and run the
   producer fixture matrix below, including legacy regression. Record the
   artifact coordinate, source revision, fixture inputs and actual outputs.
4. Only then start Cozy P92-02 consumption of that built producer. Record its
   exact producer coordinate and revision and exercise the same portable source
   fixtures through both Cozy routes. Acceptance requires actual generated
   records, links and RDF, not manually constructed metadata or rendering alone.
5. Implement the specified compatible Phase 93 extension in the same schema and
   parser lineage. Re-run baseline cases with presentation metadata and then
   demonstrate actual PDF and HTML outputs and reader switching. Phase 92
   baseline acceptance does not establish Phase 93 output acceptance.

## Required portable fixture family

The implementer must check in source, Space configuration, expected diagnostics,
ordered canonical records and graph assertions as executable specifications.
The following names identify required cases and observable outcomes, not
existing files or passing tests.

| Fixture | Source and action | Required result |
| --- | --- | --- |
| `spaces-same-label` | Sales and literary-history Spaces each define `作品`, one lexical Term and distinct explicit Concepts and page IRIs. | Two page records and two Concept resources; scoped references link to their own pages. Unscoped lexical reference reports `LEX_REFERENCE_AMBIGUOUS`, its span and both sorted candidate tuples. |
| `shared-concept` | Two Space pages explicitly share one Concept but have distinct pages and declared Term identities. | Two page/Space links and one shared Concept identity; no page is collapsed. |
| `scope` | Document Space A, explicit reference Space B, unqualified reference and unknown reference. | Explicit B wins, unqualified selects A; unknown gives `LEX_REFERENCE_UNDEFINED` at the occurrence with no link or broader retry. Unknown explicit Space gives `LEX_SPACE`. |
| `pattern` | `concept_type=process`, `knowledge_form=pattern`, required sections, SOURCE and REFERENCES, CONTEXT and SIMPLEMODELING, plus `Implementation Notes`. | Independent classification/form, distinct ordered standard sections and retained free content. Missing required section errors; absent CONSEQUENCES warns; duplicate/empty standard and unknown uppercase sections error at specified locations. |
| `legacy` | Existing non-opt-in glossary, aliases, multilingual title, publication metadata, `RELATIONS`, `SimpleModeling`, explicit RDF term and legacy `<dfn>`; v1 migrated variant with explicit identities. | Existing DoxSite links/content and RDF behavior match baseline; migrated variant normalizes only the exact legacy heading while preserving spelling/content and aliases. Conflicting `term_type`/`concept_type` errors. |
| `identity-and-wire` | Invalid/duplicate identities and Space registry; valid page with source span, all section kinds and an explicit old path-shaped Concept IRI. | Deterministic diagnostics; ordered `lexidox-knowledge/1` record retaining each page’s registered source profile; missing or unknown profile yields `LEX_PROFILE`; separate Space/Term/Concept/page/source resources, section provenance and equivalent RDF/JSON-LD triples; old Concept IRI unchanged. Unsupported major version is rejected. |
| `presentation-extension` | Add original and translated labels and accepted preferences to the same semantic cases using the specified Phase 93 mapping. | Baseline reader retains baseline meaning and ignores optional additions; producer round-trip retains extensions. All three agreed PDF/HTML selections and HTML reader switching preserve identities, page links, definitions, relations, RDF and intact prose/code. |

For each source-caused failure assert code, severity, span and relevant value;
for ambiguity assert the complete candidate identities. Assert no resolved link
on error. Test source-order preservation, free section markup and language tags,
not merely JSON string equality. The producer output must include the actual
versioned interchange and RDF/JSON-LD, diagnostics and generated DoxSite pages.
The consumer must show those same semantic values at its Core and Document
boundaries and in generated pages and knowledge export. Producer and consumer
results must identify exact source and dependency revisions and retain fixture
inputs, outputs and test receipts. Physical and virtual DoxSite source routes
must continue to pass their established regressions.

## Delivery gates

This source revision is the reviewable contract deliverable. Independent review
and local source revision are required for its delivery; neither implies an
implementation artifact. Before P92-02, an implemented producer must satisfy
steps 1–3 and provide the actual built coordinate and evidence above. Cozy
Phase 92 acceptance additionally requires its two real integration routes and
fixture outputs. Phase 93 requires the accepted extension mapping, the same
semantic regression suite and real output evidence for three presentation
selections and switching. Until those separate gates pass, report the baseline,
producer implementation, Cozy consumption and presentation as distinct states.

## Phase 93 contract and evidence boundary

The [presentation extension](../spec/lexidox-knowledge-space.md#presentation-extension-version-1)
selects existing v1 title and alias labels with semantic keys, adds optional
versioned wire metadata, and preserves baseline identity, graph and reader
behavior. Its fixture matrix covers separate established and canonical Japanese
labels, source errors and downstream handoff. The accepted Phase 92 baseline is
`f8a3847c8717ebe5fe479d79553e741c5e6604cc`; its contract ancestor is
`7207fa191cd32bd383684ca4b278ff402ddbc096`.

The Cozy presentation proposal `docs/spec/term-pattern-presentation.md` was an
uncommitted working proposal when captured (SHA-256
`38e0f9c4a4ef810eea6646143484a4929fe90276582ae58d62f8a5c75e4f0d00`).
The working copy of Cozy's joint plan `docs/notes/lexidox-phase92-93-integration.md`
had SHA-256 `dafdc1a58212f745ed826fb443d1fc8cf85500977aa319258fd3540566e653b4`;
the earlier committed plan remains pinned above. The SimpleModeling.org working
draft `docs/notes/lexidox-knowledge-space-context-schema.md` had SHA-256
`3b60af088ce7035e644722b2c83611c1104fe44dedb8daf31abfcbb7a8385d77`;
the adopted earlier proposal is pinned above. These snapshots are evidence of
requirements and proposals, not claims of acceptance of their working changes.
The producer, Cozy Core/Document and renderers, and public manuscript policy
remain separate implementation and ownership boundaries described in the spec.

The untracked SimpleModeling.org policy proposal
`docs/notes/lexidox-term-presentation-policy.md` was captured with SHA-256
`e33d878f724ef1e44a924f9f4169789bafad324d96bec33c0a1d7c781709d107`.
It is a proposal, not normative policy. If its final editorial evidence
requirements or optional-original fallback differ from this contract, the
respective owners must reconcile and revise the contract before applying them.
An upstream publication default supplied as the effective profile takes
precedence over the no-profile named-pattern default. This extension requires
an original binding and keeps baseline behavior when the extension is invalid.
