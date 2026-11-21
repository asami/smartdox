# LexiDox Knowledge Space producer contract v1

Status: design contract for implementation; not a claim of shipped support.
This specification governs the SmartDox producer and its portable handoff to
Cozy Phase 92. [Design and delivery gates](../design/lexidox-producer-baseline.md)
identify the adopted sources, existing capabilities and required evidence.

## Source and profile

LexiDox v1 is an opt-in semantic profile over the existing SmartDox document
parser and DoxSite pipeline, not a second parser. A glossary document has its
normal title, `# HEAD` HOCON metadata and body sections. Existing SmartDox
inline and section grammar remains authoritative. The following keys are in
`HEAD`; strings are HOCON strings and arrays preserve authored order:

```dox
# HEAD

lexidox {
  version = 1
  profile = "simplemodeling-v1"
  space = "software-architecture"
  term_iri = "https://example.org/term/retry"
  concept_iri = "https://example.org/concept/backoff"
  page_iri = "https://example.org/glossary/software-architecture/retry.html"
  concept_type = "process"
  knowledge_form = "pattern"
}
```

`version`, `profile`, `space`, `term_iri`, `concept_iri`, and `page_iri` are
required on a v1 glossary page. The three IRIs are absolute HTTP(S), supplied
by the author or deployment configuration, never inferred from the title,
label, order, directory, or category. A document containing references may
independently declare `lexidox { version = 1, space = "..." }` in its HEAD;
its Space is optional. The existing document title and alias metadata supply
labels; they are not duplicate identity fields. `concept_type` and
`knowledge_form` are independent optional nonempty lowercase identifier
strings; `term_type` is the legacy alias of `concept_type`. If both are present
and differ after trimming and lowercase normalization, report a conflict; if
equal retain one canonical `concept_type`. Missing `knowledge_form` selects the
ordinary profile; it does not imply a classification. Missing `concept_type`
remains absent. Version 1 rejects unsupported versions and unknown forms.

Space is a case-sensitive stable identifier matching `[a-z0-9]+(?:-[a-z0-9]+)*`.
The producer configuration supplies a one-to-one registry of Space IDs to
absolute HTTP(S) Space IRIs. Unknown IDs, duplicate IDs or IRIs and invalid
identities are errors. A Term IRI identifies a lexical term, a Concept IRI its
meaning, and a page IRI one Space-specific presentation. Pages may share a Term
and use different Concepts, or explicitly share a Concept across Spaces. Each
page IRI is unique, and each `(Space ID, Term IRI)` has at most one page; no
identity follows from equal labels. Source document identity is a separately
supplied absolute HTTP(S) IRI, distinct from the semantic identities and page.
Identity changes require explicit author migration; a move or rename does not
change a supplied identity.

### Sections

Body sections use the existing top-level SmartDox heading form `# NAME`; their
body is normal Dox content, including markup and links. Parser-recognized metadata
sections such as `HEAD` are excluded before body-section validation and are not
standard-section attempts or entries in the ordered sections array. A heading whose letters are
all uppercase (and contains at least one letter) is a standard-section attempt.
Non-uppercase headings are free sections preserved in source order and rendered
and indexed as content. Exactly `SimpleModeling` is a legacy spelling of
`SIMPLEMODELING` for this profile; retain its original heading in the source
representation while assigning the standard semantic name. Other mixed-case
headings remain free. Unknown uppercase names are errors at the heading.

The `simplemodeling-v1` registry admits `DEFINITION`, `SOURCE`, `CONTEXT`,
`RELATIONS`, `SIMPLEMODELING`, `EXTENSION`, `CONSTRAINTS`, and `REFERENCES`;
`pattern` additionally admits `PROBLEM`, `SOLUTION`, and `CONSEQUENCES`.
`SOURCE` is attribution; `REFERENCES` is supporting reading. `CONTEXT` states
Space applicability; `SIMPLEMODELING` states connection to the methodology.
Each standard section occurs at most once and has nonempty content. Ordinary
entries require `DEFINITION`; pattern entries require `DEFINITION`, `CONTEXT`,
`PROBLEM`, and `SOLUTION`; `CONSEQUENCES` is recommended and its absence is a
warning. All other admitted sections are optional. Order is unrestricted.
Other BoKs register a named versioned profile explicitly; registration changes
allowed sections and form rules, not parser semantics. An unknown profile is an
error. No unregistered uppercase heading is silently interpreted as an extension.

## References and diagnostics

The new explicit lexical reference is `<lexiref term="label" space="id">visible
text</lexiref>`; `space` is optional, `term` and visible text are nonempty, and
attribute quoting/escaping follows the existing inline XML-like grammar. It is
separate from `<term ref="IRI-or-CURIE">`, whose existing explicit RDF identity
resolution and diagnostics remain unchanged. The `term` matches a page title or
alias exactly after Unicode NFC normalization and trimming; matching is
case-sensitive and locale-independent. One page matching multiple aliases counts
once. Use the reference Space if present, otherwise document Space, otherwise all
Spaces. A supplied unknown Space is an error. Exactly one page resolves to its
Term, Concept, Space and page IRIs; zero is undefined and multiple are ambiguous.
No wider-scope retry or registry-order choice is permitted. Search interfaces
may return multiple pages and must show their Spaces. Display language selection
occurs after resolution and cannot change identity or target.

For each source-caused error the producer returns a stable code, severity,
source URI/path and start/end line and column, offending value and message.
Ambiguity additionally returns all candidate `(space, term_iri, concept_iri,
page_iri)` tuples in deterministic Space/page order. Codes are
`LEX_VERSION`, `LEX_PROFILE`, `LEX_SPACE`, `LEX_IDENTITY`, `LEX_DUPLICATE`,
`LEX_METADATA_CONFLICT`, `LEX_FORM`, `LEX_SECTION_UNKNOWN`,
`LEX_SECTION_DUPLICATE`, `LEX_SECTION_REQUIRED`, `LEX_SECTION_EMPTY`,
`LEX_REFERENCE_UNDEFINED`, and `LEX_REFERENCE_AMBIGUOUS`;
`LEX_SECTION_RECOMMENDED` is a warning. Missing required sections point to the
document title; duplicate declarations identify the later location and the
first as related location. Registry-only failures identify the configuration
location when available. Errors prevent publication of a resolved record/link
for the affected entry or occurrence; warnings do not.

## Typed interchange and RDF

### JSON wire schema

The UTF-8 JSON envelope is the normative `lexidox-knowledge/1` interchange.
Object member names below are exact and case-sensitive; arrays retain source
order unless another order is specified. Required members are present even when
an array is empty. Optional members are omitted when absent; JSON null is not a
substitute. Duplicate JSON object names are invalid. Unknown optional members
in a known version may be ignored by consumers and must be retained by producers
on round trip. A consumer rejects an unsupported major version. Fields below
are required unless marked `?`; `T[]` means zero or more ordered values and
`T+` means one or more. Strings are JSON strings; IRIs are absolute HTTP(S).

* Envelope: `schema` (literal `lexidox-knowledge/1`), `spaces` (Space[]),
  `pages` (Page[]), `references` (Reference[]), `diagnostics` (Diagnostic[]).
* Space: `id` (Space ID), `iri` (IRI). Registry order is retained.
* Page: `profile` (registered versioned profile name from the page’s
  `HEAD.lexidox.profile`), `space` (Space ID), `space_iri`, `term_iri`, `concept_iri`, `page_iri`,
  `source_document_iri` (IRIs), `titles` (Label+), `aliases` (Label[]),
  `concept_type?` and `knowledge_form?` (strings), `sections` (Section[]),
  `metadata` (Property[]). Page order follows input document order.
* Label: `text` (nonempty string), `language?` (valid BCP-47 string).
* Section: `kind` (literal `standard` or `free`), `name` (canonical registered
  name for standard, original heading for free), `original_heading` (string),
  `content` (Content), `span` (Span). `content` has `format` (literal
  `smartdox-source/1`), `source` (exact UTF-8 decoded Dox body fragment as a
  string, excluding the heading), and `text` (plain-text projection string).
  The source fragment preserves markup, links, whitespace and order; `text` is
  the producer's rendered textual projection for RDF, not a replacement for
  the source. It may be empty only for a free section.
* Span: `source` (source URI or path string), `start` and `end` (Position).
  Position contains `line` and `column` (positive integers, one-based Unicode
  code-point positions); start is inclusive and end exclusive. A zero-length
  span has identical positions. Source locations refer to the original input.
* Property: `name` (string) and `values` (Value[]). Value is a tagged object:
  `kind` is `string`, `number`, `boolean`, `null`, `array`, or `object`;
  `value` is respectively a string, JSON number, boolean, JSON null, Value[],
  or Property[]. The Property array preserves metadata order and repeated names,
  including publication and unknown non-LexiDox metadata. Values preserve
  their order. LexiDox fields use the dedicated Page fields above.
* Reference: `label` (authored string), `span` (Span), `scope` (Scope), and
  `resolution` (Resolution). Scope is `{"kind":"all"}` or
  `{"kind":"space","space":"id"}`. Resolution is
  `{"status":"resolved","space":"id","term_iri":"IRI",`
  `"concept_iri":"IRI","page_iri":"IRI"}` or
  `{"status":"failed","diagnostic_indexes":[integer,...]}`. Indexes are
  zero-based into the envelope diagnostics and nonempty for failure. A failed
  reference contains no resolved identities or link.
* Diagnostic: `code` (one of the codes above), `severity` (`error` or
  `warning`), `message` (string), `span?` (Span), `value?` (string),
  `related` (Span[]), `candidates` (Candidate[]). A Candidate contains `space`,
  `term_iri`, `concept_iri`, `page_iri`; ambiguity has at least two candidates
  in Space/page order, while other diagnostics use an empty candidates array.
  Source-caused diagnostics require span and value; registry-only failures use
  a configuration span when available. The error and warning codes have the
  severities specified above.

Each resolved reference identifies an emitted page with matching four identities.
Page Space ID and IRI match an emitted Space. Each Page retains its exact
registered profile name from `HEAD.lexidox.profile`, so consumers can identify
the section and form rules applied to that page. The name is a nonempty,
case-sensitive string and must identify a registered profile; a missing or
unknown profile is invalid and produces `LEX_PROFILE` at the source declaration
or, when missing, at the document title. Identity and profile constraints
above apply to the whole envelope; invalid entries do not produce resolved page
records. Section spans and diagnostic locations remain available to the consumer.

The following compact valid record illustrates the wire shape (the source body
contains a link, retained independently of its text projection):

```json
{"schema":"lexidox-knowledge/1","spaces":[{"id":"sales","iri":"https://example.org/space/sales"}],"pages":[{"profile":"simplemodeling-v1","space":"sales","space_iri":"https://example.org/space/sales","term_iri":"https://example.org/term/work","concept_iri":"https://example.org/concept/work","page_iri":"https://example.org/page/work#sales","source_document_iri":"https://example.org/source/work","titles":[{"text":"Work","language":"en"}],"aliases":[],"sections":[{"kind":"standard","name":"DEFINITION","original_heading":"DEFINITION","content":{"format":"smartdox-source/1","source":"See [work](https://example.org/work).\n","text":"See work."},"span":{"source":"work.dox","start":{"line":8,"column":1},"end":{"line":10,"column":1}}}],"metadata":[]}],"references":[],"diagnostics":[]}
```

For example, `{"schema":"lexidox-knowledge/2","spaces":[],"pages":[],
"references":[],"diagnostics":[]}` is invalid for a v1 reader (unsupported
major). A Page with `sections` as an object instead of an array, or a failed
Reference with an empty `diagnostic_indexes`, or a Page with a missing or
unregistered `profile`, is also invalid. A duplicate page
IRI or a section resource collision described below invalidates the affected
entry and produces a diagnostic rather than an ambiguous graph.

The v1 graph uses distinct absolute resources. With `lx:` denoting the versioned
vocabulary `https://www.simplemodeling.org/lexidox/ontology/1#`, emit page
`rdf:type lx:TermPage`, `lx:inSpace` Space, `lx:term` Term,
`lx:concept` Concept, and `prov:wasDerivedFrom` source document. Emit Space as
`lx:KnowledgeSpace`, Term as `lx:Term`, and Concept as `skos:Concept`.
Emit language-tagged title/alias literals on the Term using `skos:prefLabel` and
`skos:altLabel` respectively, only when language is known; untagged literals
remain untagged. A page's classification/form use `lx:conceptType` and
`lx:knowledgeForm` string literals. Each section is a distinct deterministic resource linked by `lx:section`. Its
IRI is `https://www.simplemodeling.org/lexidox/section/1/` followed by the
base64url encoding without padding of the UTF-8 bytes of the complete page IRI,
then `/` and the one-based decimal section position (no leading zero). Encoding
the complete IRI includes any existing fragment and is injective; no fragment
is appended to the page. This namespace is reserved for generated section IRIs:
all declared Space, Term, Concept, page and source-document IRIs must be outside
it. A violation produces `LEX_IDENTITY` at the declaration and prevents the
affected entry or registry from producing a resolved graph. Unique page IRIs
and positions then make section IRIs unique across the result. Each section has
`lx:sectionName`,
`rdf:value` textual content, and `prov:wasDerivedFrom` source document. Thus
SOURCE, CONTEXT, EXTENSION and CONSTRAINTS retain their distinct meanings and
provenance rather than inventing RDF assertions from prose. The source span is
also included in interchange; RDF section resources carry `lx:startLine`,
`lx:startColumn`, `lx:endLine`, `lx:endColumn` integer literals. Serialize the
same graph as RDF and JSON-LD; do not merge Concept and Term or treat the page as
a concept. Existing explicit RDF occurrence projection remains intact.

## Compatibility and extension

Without `lexidox.version`, existing documents keep existing parsing, glossary,
linking and output behavior; no v1 identity or mandatory section is inferred.
Opting in does not rewrite source or alter legacy `<dfn>`, `<term>` or `noterm`
semantics. Existing legacy title, aliases, definition, relations, publication
metadata and multilingual content survive. The existing path-based canonical
concept IRI remains valid when explicitly supplied as `concept_iri`; it is not
reinterpreted as a Term or page IRI. Migration must provide the other explicit
identities and must not manufacture semantic equivalence from identical labels.

## Presentation extension version 1

This optional extension specifies future producer behavior within the existing
`lexidox-knowledge/1` lineage. It does not assert implementation or establish
SimpleModeling.org's public writing policy. It reuses the v1 page's emitted
`titles` and `aliases`; it does not add another label or attribution store.

### Source and binding

In `HEAD.lexidox`, `presentation` is an optional HOCON object. If present it
requires integer `version = 1`, `original`, and `role`. The role is exactly
`ordinary-term` or `named-pattern`, explicitly authored and independent of
`concept_type` and `knowledge_form`. Optional `canonical` and `preferences`
are ordered arrays; optional `established_japanese` is one selector. A selector
has exactly `collection`, `language`, and `text`: collection is `titles` or
`aliases`; language is an explicit valid BCP-47 tag; text is nonempty and
matches the emitted Label text exactly. It must match exactly one Label in that
collection with the same complete language tag, compared case-insensitively.
Untagged labels cannot match. These selectors are semantic keys, not array
positions, lexical lookup aliases, or inferred translations. Duplicate matching
labels make the selector ambiguous. Source order is preserved even though
selection never resolves a conflict by order. Unknown keys and duplicate
declarations in the source presentation object or its nested objects are errors,
including declarations that HOCON would otherwise merge. Detect repeated
`presentation` blocks and repeated members of that block or any nested selector
or preference object before HOCON merges declarations. Each later declaration
is an error with its key location as the diagnostic span and the first
declaration key location as a related span. Optional absence is valid; an
explicit null is invalid for every extension field.

`original` selects the original-language name. `canonical` contains at most
one selector per complete language tag, compared case-insensitively.
`established_japanese` selects a label whose primary language subtag is `ja`;
it may differ from the canonical Japanese label and need not be canonical.
Each preference has `document_language` and `label` (a selector); there is at
most one preference per complete document-language tag, compared
case-insensitively. The document language is the output document's configured
language; it is not the selected label's source language. No implicit regional
to base-language fallback applies. An explicit preference may select any
available language, including a regional tag.

The following future fixture uses the existing multilingual title and alias
syntax. The two Japanese labels have different roles, so established-Japanese
and Japanese profiles produce different text.

```dox
Retry｜再試行
=========

# HEAD

aliases { ja = ["リトライ", "再試行パターン"] }
lexidox {
  version = 1
  profile = "simplemodeling-v1"
  space = "software-architecture"
  term_iri = "https://example.org/term/retry"
  concept_iri = "https://example.org/concept/retry"
  page_iri = "https://example.org/page/retry"
  concept_type = "process"
  knowledge_form = "pattern"
  presentation {
    version = 1
    original = { collection = "titles", language = "en", text = "Retry" }
    canonical = [ { collection = "titles", language = "ja", text = "再試行" } ]
    established_japanese = { collection = "aliases", language = "ja", text = "リトライ" }
    preferences = [ { document_language = "en", label = { collection = "aliases", language = "ja", text = "再試行パターン" } } ]
    role = "named-pattern"
  }
}

# DEFINITION

Retry a failed operation.

# CONTEXT

A transient failure may succeed on retry.

# PROBLEM

A single attempt can fail transiently.

# SOLUTION

Repeat the operation under a bounded policy.

# CONSEQUENCES

Retries add load.
```

For this fixture, save the source as `presentation/retry.dox` relative to the
fixture root. Supply its Space and source-document identity in `site.conf` using
the existing portable configuration structure:

```hocon
lexidox {
  spaces = [
    { id = "software-architecture", iri = "https://example.org/space/software-architecture" }
  ]
  source_documents = [
    { path = "presentation/retry.dox", iri = "https://example.org/source/retry" }
  ]
}
```

The configuration supplies the registered Space and source-document IRIs
separately, as required by v1. The title and alias parser must actually
emit the tags shown by the selectors; a producer must not guess a tag from the
spelling. Existing title and alias metadata syntax and normalization remain
under the baseline parser contract.

### Selection after resolution

Resolve Space, Term, Concept and page first using the v1 rules. Undefined or
ambiguous references receive their existing diagnostics and no presentation
selection, link, or broader retry. Selection uses only the resolved page's
labels. The table defines the stable output profile IDs and ordered candidates.

| Profile ID | First usable candidate to last |
| --- | --- |
| `original` | original; preference for document language; canonical for document language |
| `established-japanese` | established Japanese; original; preference for document language; canonical for document language |
| `japanese` | canonical for exact `ja`; preference for document language; original; canonical for document language |

A candidate is usable only when its selector binds successfully. The Japanese
profile specifically requests neutral `ja`, not an arbitrary `ja-*` label.
An explicitly selected output profile, including an upstream publication-policy
default supplied as the effective profile, wins over the named-pattern default,
and earlier candidates in that profile win over entry preferences. With a
valid extension and no explicit profile, `named-pattern` uses the `original`
chain; `ordinary-term` keeps prior output behavior. Without the extension,
legacy output remains unchanged regardless of role inference. A configured
selection with no usable candidate preserves the parsed authored visible text
and emits `LEX_PRESENTATION_LABEL_MISSING`; a valid v1 extension necessarily
has a usable original, so this is a defensive consumer condition, not a warning
for legacy input. A malformed or unsupported extension is an error, not a
missing-label warning. Renderers never invent a translation. Label selection
cannot change the binding, definition, relation, provenance, classification,
form, canonical RDF, or surrounding prose and code.

### Wire and diagnostics

`Page.presentation?` is an optional object with required `version` (integer
1), `original` (Selector), `role` (enum above), `span` (Span), and optional
`canonical` (Selector[]), `established_japanese` (Selector), and `preferences`
(Preference[]). A Selector has required `collection`, `language`, `text` and
`span` (Span at its source declaration). A Preference has required
`document_language`, `label` (Selector), and `span` (Span at its declaration).
Arrays retain authored order; omitted optional fields are absent, not JSON null.
Selector spans attribute the metadata declaration; they do not establish evidence
of original naming or established usage. Publication requires author evidence
under the separately owned policy; retain existing SOURCE, REFERENCES and
source provenance without adding a parallel provenance field.

The source binding and uniqueness rules apply to the wire data as well. The
semantic keys continue to bind the same labels if the baseline arrays reorder;
a changed label must be explicitly rebound rather than silently retargeted.
Fields of the wrong type, duplicate canonical or preference languages, and
duplicate selector matches are invalid. As required by the baseline JSON rule,
duplicate object names anywhere in the wire document are structural errors:
reject the document before constructing a typed envelope, without fabricating
a Dox source span or a presentation source diagnostic.

For every resolved reference to a page with a valid presentation extension,
`Reference.visible_text` is present and contains the parsed plain authored
visible text used for fallback. It is optional on all other references. `Reference.label` remains the
lexical lookup input; it is never reinterpreted as visible text. Preserve the
host's authored inline content as well where the host representation supports
it. The optional field does not alter baseline resolution or diagnostics.

The envelope may include `presentation_diagnostics` (Diagnostic[]) with the
same shape, source spans, severities, offending values, related spans and empty
candidates rules as baseline diagnostics. It is separate from `diagnostics`:
existing failed-reference diagnostic indexes are unchanged. Source errors use
`LEX_PRESENTATION_VERSION`, `LEX_PRESENTATION_METADATA`,
`LEX_PRESENTATION_LABEL`, `LEX_PRESENTATION_DUPLICATE`, or
`LEX_PRESENTATION_PREFERENCE`; each is severity `error` and identifies the
invalid declaration, with the earlier declaration as related span for a
duplicate. Unsupported version uses `LEX_PRESENTATION_VERSION`; incomplete or
invalid fields/role/language use `LEX_PRESENTATION_METADATA`; absent or
ambiguous selector targets and non-Japanese established labels use
`LEX_PRESENTATION_LABEL`; duplicate source declarations of the same
`presentation` block or member, including nested selector and preference
members, use `LEX_PRESENTATION_DUPLICATE` at each later key with the first key
as related span. Separately, duplicate canonical language or preference language
uses `LEX_PRESENTATION_DUPLICATE`; a preference whose label is absent or
ambiguous uses `LEX_PRESENTATION_PREFERENCE`. The defensive no-candidate
condition uses `LEX_PRESENTATION_LABEL_MISSING`, severity `warning`, at the
reference. Errors block use of presentation for the affected page. For source-invalid
extension metadata, the emitted baseline Page omits typed `presentation` and
retains its resolved links. For a missing required member, the diagnostic span
points to the present `presentation` block declaration; the value identifies
the missing member. Consumers must not silently
use an unsupported extension version: report the version error and preserve the
baseline and opaque extension. A v1 baseline reader may ignore the optional
fields; a producer round trip retains unknown optional wire fields and
unsupported extension data unchanged, including fields nested in known
extension objects. This wire preservation rule is distinct from fail-closed
source validation. Baseline schema major-version rejection remains in
force. Presentation fields add no canonical RDF triples and do not alter the v1
graph, including its title and alias projection. Compare graph equality across
display choices and against the baseline projection of the same authored
revision. Inserting lines across revisions can legitimately shift existing
source-location literals. A paired control may replace the presentation block
with equivalent blank lines when asserting byte equality; presentation metadata
itself has no semantic or RDF effect.

### Portable fixture and downstream boundary

The producer's future executable fixture family must include the complete
source above and assert the emitted labels and spans. With document language
`en`, the three explicit profiles yield `Retry`, `リトライ`, and `再試行`;
removing the established selector makes the second yield `Retry`. For a fallback variant remove canonical neutral `ja` and add the preference
`{ document_language = "ja-JP", label = { collection = "aliases", language =
"ja", text = "再試行パターン" } }`. With explicit `japanese` and document
language `ja-JP`, the preference yields `再試行パターン` before original. With
document language `ja`, that preference does not match and the same profile
yields original `Retry`. Explicit `japanese` overrides the named-pattern
default, while ordinary-term without a profile and legacy input preserve prior
behavior. The same cases must run with Space ambiguity and undefined references,
which have no selected label or link, and against the baseline graph and links.

Negative fixtures cover unsupported extension version; missing original or
role; invalid role, tag or field type; selector to an absent, untagged or
multiple matching label; duplicate canonical and preference language with case
variants; established non-Japanese; and dangling preference. Include repeated
`presentation` blocks, repeated `version` and `original` members, repeated
selector fields and repeated preference members, including a selector nested in
a preference. For each later repeated source key, assert
`LEX_PRESENTATION_DUPLICATE`, severity `error`, the repeated member as value,
its key span and the first key span as related span; exercise three occurrences
to verify both later keys refer to the first. Assert exact diagnostic code,
severity, value, span and related span for the other source failures, preserved
baseline Page/link where applicable, and no selected presentation. Separate
wire fixtures repeat a JSON member at the envelope and nested presentation
levels and assert structural rejection before typed envelope construction,
without a fabricated Dox span or presentation source diagnostic.
Reorder baseline labels and verify stable semantic binding; round-trip unknown
optional data; verify baseline-reader acceptance and unsupported-extension
refusal. Test titles/aliases and existing metadata preservation, unchanged RDF
and JSON-LD graph, plus source and wire arrays in authored order.

SmartDox owns parser integration, typed producer metadata, resolution, spans,
diagnostics and serialization. Cozy must consume actual producer output through
its versioned Core and localized Document representations, carrying the four
resolved identities, page target, labels, original and established designations,
canonical and preference selectors, configured document language, selected or
default profile, role and style/emphasis intent. HTML and LaTeX receive these
resolved inputs; HTML switching and PDF profile selection preserve identity,
links, surrounding content and canonical knowledge. Styling, accessibility and
actual output evidence belong to Cozy's implementation. SimpleModeling.org
owns public manuscript policy and its application; this contract does not make
that decision. Producer implementation, consumer schema and real outputs remain
subsequent work.
