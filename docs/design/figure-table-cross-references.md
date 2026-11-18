# Numbered References and Appendices: Design

Status: confirmed design; implemented; Phase release in progress

## Boundary and model

The selected effective document owns numbering and target identity. Expand
existing includes and apply the existing locale selection before building one
immutable per-document index. Traverse visible content in output order, assign
independent document-wide figure and table numbers to captioned targets, and
index unique labeled figures, tables and appendix sections. Hidden or
decorative content and uncaptioned targets do not consume numbers. References
are resolved against the complete index, so forward, backward and repeated
references have the same result; no counter or locale is shared between runs.

Keep numbered references as typed inline nodes distinct from ordinary
Hyperlink. Preserve existing public constructors and visitor compatibility.
Preserve caption and label together, including table labels; a label-only image
keeps its existing ordinary-image behavior and is not a numbered figure.
Preserve appendix designation and source locations through include expansion
and locale filtering. A fragment without its document context cannot resolve
numbered references by searching other documents or generated files.

## Output and locale

HTML captions, headings, contents and references derive text and target links
from the common index. Encode identifiers safely and consistently for both id
and href; put numbers in DOM text. LaTeX uses native caption/label/ref and
section numbering, places table labels after captions, and emits `\appendix`
at the boundary. Figure and table counters continue through appendices.
Encode source labels to safe, collision-free output identifiers without
changing their case-sensitive source identity.

### Appendix numbers beyond Z

The common index represents a top-level appendix ordinal as bijective base 26:
1–26 become A–Z, 27 becomes AA, 28 AB, 52 AZ and 53 BA. For a
positive ordinal, repeatedly subtract one, take the remainder modulo 26 as
A–Z, divide by 26 and prepend the resulting letter. Descendant ordinals remain
decimal and are appended to the parent number with a dot. HTML headings,
contents entries and references use this representation from the index.

At the `\appendix` boundary, LaTeX retains native section counters, labels,
references and contents machinery, but installs a producer-owned expandable bijective-base-26 formatter
for `\thesection` in place of the standard single-letter alphabetic formatter.
The formatter requires no new TeX package and must support the same positive
ordinals as the common index;
`\thesubsection` and deeper section formats compose their parent number with
their decimal counter. Thus native `\label`/`\ref` and contents entries
receive AA, AA.1 and subsequent numbers from the same counter value used for
headings. The appendix heading and top-level reference add the selected locale's
Appendix/付録 name; descendant references use the composed number. Apply the
formatter only after the appendix boundary so documents without appendices and
main-body numbering retain their existing behavior. It does not change figure
or table counters. The producer supplies it without consumer TeX injection, PDF
rewriting or handwritten article numbers. Later executable and native-output acceptance must cover at
least A, Z, AA, AB, AZ and BA, including headings, contents and references in
both HTML and LaTeX, and a descendant such as AA.1.

Pass the already selected locale as per-conversion context into both caption
names and reference names; do not alter existing public converter entry points.
The ja names are 図/表 and 付録; en names are Figure/Table and Appendix.
Caption-only documents receive the same locale setting. Omitted or invalid
locale selection retains the existing operation contract, with no inference
from prose or host. Existing source-mode, ordinary link, media and document
behavior remain in force. Unsupported renderers must explicitly diagnose a
numbered-reference node rather than discard it.

## Diagnostics and process boundary

Validate labels and resolve all references before external rendering. Produce
the source-located typed codes in [structured diagnostics](../spec/structured-rendering-diagnostics.md),
including definition location for duplicates when known. Do not start external
rendering on deterministic input errors. Local LaTeX retains latexmk; Docker
uses bounded reruns in the same workspace, with DVI conversion last. Check
actual target references for unresolved results without rejecting literal
question marks. Keep the existing deadline and process-failure contracts.

The [grammar contract](../spec/figure-table-cross-reference-grammar.md) defines
the author-visible syntax, appendix numbering and compatibility. Executable
specifications and native output evidence are recorded in the Phase 17 checklist;
independent release re-review and closure remain outstanding.
