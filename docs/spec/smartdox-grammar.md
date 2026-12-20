# SmartDox Grammar

Status: draft specification
Date: 2026-08-25

This document describes the SmartDox grammar implemented by the current parser
and covered by the parser tests. It is normative only for stable, parser-backed
syntax. Planned grammar contracts also belong in `docs/spec`, with proposed and
unimplemented status explicitly distinguished from current parser support.
Investigation and decision history belongs in `docs/journal`.

## Scope

The mixed grammar in this document governs SmartDox `.dox` sources and explicit
Enhanced Markdown (`Config.MarkdownMode.Enhanced`). Default Pure `.md` and
`.markdown` sources instead follow [Markdown source AST](markdown-source-ast.md):
CommonMark plus GFM tables is projected into the shared SmartDox AST without
Dox grammar over source or AST leaves. Source admission precedes parser
selection, and source contents never select a mode.

SmartDox is a document grammar that combines:

- Org-style section and annotation syntax
- Markdown-style headings, links, and lists
- SmartDox-specific site links, includes, metadata, and literate blocks

The parser produces a Dox document tree containing document head metadata,
sections, paragraphs, lists, tables, figures, programs, links, and inline
markup.

Descriptive metadata effective semantics are defined in `docs/design/descriptive-effective-semantics.md`.

RDF-grounded terminology syntax and resolver semantics are parser-backed stable
Phase 2 grammar. The normative contract is
`docs/spec/rdf-grounded-terminology.md`; rationale and boundaries are in
`docs/design/rdf-grounded-terminology.md`. Display and speech projection,
RDF/JSON-LD and BoK occurrence output, and compatibility proof remain later
Phase 3–5 work.

## Document

A document is a sequence of block elements.

```ebnf
document     ::= block*
block        ::= section
               | paragraph
               | list
               | table
               | image
               | figure
               | program
               | annotation
               | block-macro
               | horizontal-rule
               | quotation
               | comment
```

Blank lines separate paragraphs. Consecutive non-special text lines are
normalized into paragraph text.

## Sections

SmartDox accepts both Org-style and Markdown-style section headings.

```ebnf
org-section      ::= "*"+" " inline-text line-end block*
markdown-section ::= "#"+ " " inline-text line-end block*
setext-section   ::= inline-text line-end "="+" line-end block*
```

Examples:

```dox
* First
** Second
```

```markdown
# First
## Second
```

```markdown
First
=====
```

The visible section title is parsed as inline content.

### Section Title Termination

In SmartDox `.dox` and explicit Enhanced Markdown, a blank line terminates the
section title. This rule is intentional: these profiles allow a section title
to span multiple adjacent non-blank lines. Therefore, when a section title is
meant to be one line, the heading line must be followed by a blank line before
body content or child sections. Default Pure Markdown follows CommonMark
heading termination and does not require that blank line.

Correct one-line title:

```dox
# Overview

This is body text.
```

Correct multi-line title:

```dox
# Long section title
continued title line

This is body text.
```

Incorrect when the second line is intended as body content:

```dox
# Overview
This is body text.
```

In SmartDox `.dox` and explicit Enhanced Markdown, reserved metadata section
names such as `HEAD`, `HEADLINE`, `BRIEF`, `SUMMARY`, and `DESCRIPTION` are
single-line names. Their metadata body must start after a blank line. In
default Pure Markdown these names are ordinary body headings.

## Metadata Head

In SmartDox `.dox` and explicit Enhanced Markdown, a top-level section named
`HEAD` is treated as document metadata. In default Pure Markdown, `HEAD` and its
contents remain ordinary body content; only the existing static YAML
front-matter API supplies document metadata.

```dox
# HEAD

status=work-in-progress
published_at=2026-04-06
```

Metadata text inside `HEAD` is normalized into HOCON metadata and merged into
the document head. Regular HOCON remains valid, including simple unquoted string
values such as `xxx = a b c`.

`key=value` lines are a SmartDox HEAD-only shorthand for common metadata
authoring. SmartDox treats the whole right-hand side as a string value, quotes
it, and then converts the result to HOCON before storing it in
`DocumentMetaData.properties`. This intentionally differs from raw HOCON for
HEAD authoring convenience. The shorthand exists to prevent common SmartDox
metadata errors, especially unquoted URL values such as
`title_image=https://example.com/image.jpg?q=80&w=1200`, which raw HOCON rejects
at `https:` unless the value is quoted. For this HEAD-specific layer, SmartDox
chooses authoring safety and convenience over strict HOCON textual
compatibility. The canonical internal representation remains HOCON.

The scanner must therefore distinguish the property separator from `=`
characters inside a URL value.

This shorthand is not a Java `.properties` compatibility contract;
Java-specific forms such as `key:value`, space-separated entries, continuation
lines, and Java escape semantics are not part of the stable HEAD grammar. Use
regular HOCON when nested objects, lists, or typed values are needed.

This rule applies in SmartDox `.dox` authoring and explicit Enhanced Markdown;
`.md` / `.markdown` sources in Enhanced may use `# HEAD` for SmartDox operational
metadata when YAML front matter is not enough. In those profiles, the leading
properties paragraph inside `HEAD` is metadata-only and is not parsed as body
text. In default Pure Markdown, that paragraph remains ordinary body content.

Terminology grammar additionally defines a stable HOCON object named
`term_namespaces` for an explicit CURIE context, for example:

```dox
term_namespaces {
  smterm = "https://www.simplemodeling.org/glossary/"
}
```
`RdfTermResolver` reads this `HEAD` metadata to expand declared CURIEs and
HTTP(S) IRIs. A terminology reference accepts only an absolute HTTP(S) IRI or a
declared CURIE; a non-HTTP(S) scheme is diagnostic. Its complete resolution and
diagnostic semantics are specified in `docs/spec/rdf-grounded-terminology.md`.

## Summary And Lead

Top-level `SUMMARY` and `LEAD` sections are document-level descriptive sections.

```dox
## SUMMARY

Short summary.

## LEAD

Introductory lead text.
```

The parser and site pipeline may use these sections to populate document
metadata and generated page content.

## Paragraphs

A paragraph is one or more adjacent text lines that are not recognized as a
special block.

```ebnf
paragraph ::= inline-line+
```

Example:

```dox
Hello
SmartDox
```

This is rendered as one paragraph with normalized whitespace.

## Lists

Unordered lists use `-`.

```ebnf
ul-item ::= indent "- " inline-text line-end continuation*
```

Ordered lists use a decimal number followed by `.`.

```ebnf
ol-item ::= indent digit+ ". " inline-text line-end continuation*
```

Definition lists use `- term :: description`.

```ebnf
dl-item ::= indent "- " inline-text " :: " inline-text line-end continuation*
```

Indentation defines nesting.

```dox
- One
 - Two
 Two continuation
```

## Tables

Pipe tables are supported.

```ebnf
table          ::= annotation* table-line+
table-line     ::= table-row | table-separator
table-row      ::= "|" table-cell ("|" table-cell)* "|"?
table-cell     ::= inline-text
table-separator ::= "|" ("-" | "|" | "+" | ":" | " ")+
```

Header, body, footer, and column alignment are inferred from separator rows.

```dox
#+CAPTION: Title
#+LABEL: tablelabel
| h1 | h2 |
|----|----|
| a  | b  |
```

CSV-backed table inclusion is supported by:

```dox
#+table: "test.csv" src
```

## Images And Figures

Image references use double brackets.

```ebnf
image ::= "[[" image-uri "]]"
```

This `[[image-uri]]` form remains the established SmartDox image grammar.
Ordinary Markdown inline image semantics, including the admitted
`![alt](path)` form, are specified normatively in
[`docs/spec/markdown-image-admission.md`](markdown-image-admission.md), with
the stable design boundary in
[`docs/design/markdown-image-admission.md`](../design/markdown-image-admission.md).
This delegation does not broaden the bracket/link grammar below or elsewhere
in this document.

Supported image suffixes include `png`, `jpeg`, `jpg`, `gif`, and `pdf`.

```dox
[[image/simple.png]]
```

A caption annotation immediately preceding an image makes it a figure. A
label without a caption currently leaves the image as an ordinary image; it
does not create a numbered figure.

```dox
#+CAPTION: Figure
#+LABEL: fig
[[image/simple.png]]
```

A captioned image can be wrapped in one language-specific span. The span
must contain just the image. Locale selection excludes the whole figure
before numbering, so localized variants may use distinct labels and refer
to the label for the selected locale.

```dox
#+CAPTION: 予約処理
#+LABEL: booking-ja
<span lang="ja">[[images/booking-ja.png]]</span>

#+CAPTION: Booking
#+LABEL: booking-en
<span lang="en">[[images/booking-en.png]]</span>
```

In LaTeX PDF output, figure and table captions are centered. Figures remain
captioned below the image, and tables retain the caption above their rows.
The renderer leaves vertical space between the surrounding text and each
figure or table.

Generated image blocks are supported for `dot`, `ditaa`, `sm_org`, and
`sm_csv`.

```dox
#+begin_dot image/simple.png
DOT source
#+end_dot
```

## Programs And Verbatim Blocks

Source blocks use Org-style begin/end annotations.

```ebnf
program ::= "#+begin_src" parameters line-end verbatim-text "#+end_src"
```

Example:

```dox
#+begin_src scala
object Example {}
#+end_src
```

`#+begin_example` and generic `#+begin_NAME` blocks are parsed as verbatim
program blocks. The block kind is carried as program metadata when available.

## Comments

Line comments begin with `#`.

```dox
visible
# hidden
also visible
```

Comment sections start with `COMMENT`.

```dox
* COMMENT Hidden
```

Comment blocks are also supported.

```dox
#+begin_comment
hidden
#+end_comment
```

## Numbered Cross-References

The parser supports the [numbered reference and appendix grammar](figure-table-cross-reference-grammar.md)
for Dox and explicitly selected Enhanced Markdown. The inline numbered reference
is distinct from the existing ordinary block-macro hyperlink.

## Block Macros

Block macros use Asciidoc-style syntax.

```ebnf
block-macro ::= name "::" target "[" attributes? "]"
```

Supported names:

- `include`
- `link`
- `xref`

Examples:

```dox
include::src/test/resources/abc.dox[]
link::target.dox[label="Target"]
xref::target.dox[Target]
```

`include` produces an include node. `link` and `xref` produce hyperlinks.

## Horizontal Rules And Quotations

Horizontal rules are `---` or `----`.

```dox
---
```

A simple quotation starts with `> `.

```dox
> quoted text
```

## Inline Markup

Inline text supports the following forms.

```ebnf
bold       ::= "*" inline-text "*"
italic     ::= "/" inline-text "/"
underline  ::= "_" inline-text "_"
code       ::= "=" raw-text "="
pre        ::= "~" raw-text "~"
delete     ::= "+" inline-text "+"
```

Examples:

```dox
*bold* /italic/ _underline_ =code= ~pre~ +deleted+
```

XML-style inline tags are supported for known inline elements such as `b`, `i`,
`u`, `code`, `pre`, `del`, `tt`, and `span`. The generic tag productions
describe the parser structure without claiming general HTML5 support.

```dox
<span>*span*</span>
```

Generic inline tags use these productions:

```ebnf
generic-open-tag         ::= "<" tag-name attributes? ">"
generic-closing-tag      ::= "</" tag-name ">"
generic-self-closing-tag ::= "<" tag-name attributes? "/>"
generic-element          ::= generic-open-tag inline-content generic-closing-tag
tag-name                 ::= name-character+
```

`tag-name` is non-empty. The slash in `generic-closing-tag` is structural at
the empty tag-name position and is never a self-closing marker. The slash in
`generic-self-closing-tag` is valid only after a non-empty tag name and its
accepted attributes, immediately before `>`; paired opening and closing tags
must have equal names.

When Dox2Parser enables `LogicalLines.Config.useDoubleQuote`, a quoted
attribute value such as `href="https://example.com/modeling/path"` is consumed
as part of the opening tag. Slashes inside that URL are therefore protected
from self-closing recognition.

Generic inline open tags also support a terminal boolean attribute and an
immediate self-closing form:

```dox
<span enabled>text</span>
<span lang="ja" enabled>text</span>
<span/>
<span enabled/>
```

The parser stores a boolean attribute as `(name, "")` and preserves quoted
and boolean attributes in source order. A self-closing tag creates the
supported tagged Dox node with empty contents and does not require a child or
close-tag state. Its slash must be immediately followed by `>`; for example,
`<span enabled/ >` remains on the deterministic malformed-input failure path.

The goldenport `LogicalLines.Config.easyHtml` grammar groups a paired generic
element across physical lines before inline parsing, so the opening tag,
content, and closing tag may occupy separate physical lines while LogicalLines
groups them into one logical line. Backquoted code
protects its contents from inline-tag parsing, including angle brackets inside
the code span.

`<term ref="…" form="…">`, `<dfn about="…" id="…">`, and
`<noterm>…</noterm>` are supported parser-backed terminology forms. They produce
the stable Phase 2 terminology AST and use the resolver semantics specified in
`docs/spec/rdf-grounded-terminology.md`: `ref` and `about` accept only an
absolute HTTP(S) IRI or a declared CURIE, and a non-HTTP(S) scheme is diagnostic.
They do not imply display, extraction, RDF/JSON-LD, or BoK output behavior.

Literal inline text can be written with:

```dox
<[literal]>
<t>*not parsed*</t>
```

## Links

Org-style links:

```ebnf
org-link ::= "[[" uri "]]" | "[[" uri "][" label "]]"
```

Markdown links:

```ebnf
markdown-link ::= "[" label "](" uri ")"
```

Automatic URL links are recognized for plain URLs.

```dox
[[http://example.com/][Example]]
[Example](http://example.com/)
http://example.com/
```

## SmartDox Site Links

Site links use an explicit inline macro:

```dox
site:[target.dox]
```

Within a DoxSite context, the target is resolved as a site-local document. The
generated link points to the target HTML page and uses the target document title
as the visible label.

The legacy shorthand remains accepted for migration:

```dox
[target.dox]
```

Legacy shorthand emits a deprecation warning and is normalized to the same
internal hyperlink form.

Legacy automatic glossary links classify each candidate by the candidate text
itself before applying lexical boundary checks. A Katakana candidate MUST NOT
match inside a longer Katakana word, and a Kanji candidate MUST NOT match inside
a longer Kanji word; standalone uses remain eligible for automatic glossary
links. This legacy rule does not alter the explicit RDF `<term>` contract.

## Inline Macros

General inline macros use:

```ebnf
inline-macro ::= name ":[" raw-contents "]"
```

Known forms:

- `pass:[raw]` preserves raw inline contents.
- `site:[target.dox]` creates a site-local hyperlink.

Unknown inline macros are preserved as inline macro nodes.

## Markdown Modes

`.md`/`.markdown` defaults to Pure CommonMark plus GFM tables, projected into
the shared AST under [Markdown source AST](markdown-source-ast.md). Pure never
interprets Dox HEAD, macros, includes or definition-list syntax. YAML metadata
uses the existing static parser boundary; direct parsing remains body-oriented.
Explicit `Config.MarkdownMode.Enhanced` retains the legacy grammar described
below. Source admission precedes mode selection and content never selects mode.

Enhanced Markdown parsing supports:

- ATX headings: `# Heading`
- Setext headings: `Heading` followed by `==`
- Pipe tables with optional alignment row
- Unordered lists
- Ordered lists
- Definition lists using `- term :: definition`

Markdown mode shares the SmartDox document tree with the Org-style parser.
YAML front matter is accepted as document metadata. SmartDox operational
metadata sections such as `# HEAD`, `## HEADLINE`, `## BRIEF`, `## SUMMARY`, and
`## DESCRIPTION` are also accepted in explicit Enhanced Markdown mode and are normalized into the
same Dox metadata IR.

Glossary term sources may also use Markdown. The term title is resolved from the
SmartDox document title (Enhanced) or Markdown front matter `title`; metadata properties
such as `reading`, `brief`, `summary`, `status`, and `published_at` are resolved
through the same Dox metadata path. The generated glossary metadata is therefore
independent of whether the source file is `.dox`, `.md`, or `.markdown`.

Multilingual authoring remains a SmartDox authoring feature, not a Markdown-mode
feature.

## Stability

Only stable syntax in this file is backed by parser implementation and tests.
RDF-grounded terminology syntax, AST, and resolver semantics are stable Phase 2
grammar. Display and speech projection remain Phase 3 work; RDF/JSON-LD and BoK
occurrence output remain Phase 4 work; compatibility proof remains Phase 5 work.

## Phase 17 numbered references and appendices

The implemented [numbered-reference and appendix contract](figure-table-cross-reference-grammar.md)
defines `xref:[#label]` and the `#+APPENDIX:` boundary. These forms preserve
ordinary links and the existing Pure Markdown source mode. Shared HTML and
native LaTeX PDF support their numbered output; Phase release remains in progress.
