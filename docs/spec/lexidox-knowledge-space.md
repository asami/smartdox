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

Phase 93 extends this same versioned envelope and parsed source model with
optional, typed localized original-language and translation labels and entry
presentation preferences. New optional fields must preserve all v1 fields and
identity; incompatible semantics require a major version. Its accepted mapping
must specify source syntax, language tags, precedence among document profile,
entry and pattern, and behavior for missing labels before implementation. The
extension cannot change `knowledge_form`, section validation, lookup or RDF
identity; renderer selection is downstream of resolution. A baseline reader
ignores unknown optional extension fields, while a producer preserves them on
round trip. This boundary is not evidence that Phase 93 fields or outputs exist.
