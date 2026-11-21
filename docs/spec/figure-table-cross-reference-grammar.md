# Numbered Figure and Table Cross-Reference Grammar

Status: CONFIRMED CONTRACT — IMPLEMENTED; PHASE RELEASE IN PROGRESS

Plan date: 2026-11-09

This document defines the Phase 17 source-language contract. The Dox parser and
explicitly selected Enhanced Markdown support these forms; the shared HTML and
native LaTeX PDF projections implement the behavior described below.
The [main grammar](smartdox-grammar.md) describes current parser-backed syntax.

## Inline Reference

The inline form identifies a same-document target; the renderer supplies
the kind and number rather than taking author-written reference text.

```ebnf
numbered-reference = "xref:[#", label, "]" ;
label = label-char, { label-char } ;
```

A `label-char` is a Unicode character other than whitespace, control
characters, `#`, `[` or `]`. Labels are case-sensitive, with no implicit Unicode
normalization. The leading `#` is required and is not part of the target label.
Empty labels and custom display-text arguments are not admitted. These
restrictions apply to numbered-reference targets and references only;
they do not redefine legacy labels used by unrelated links.

## Target Definition and Example

Figure and table targets use existing caption and label annotations. Numbered
references require a captioned figure or table, or an appendix section, with a
unique label in the effective article.
Unlabeled captioned figures and tables still participate in their counters.
The authoring form is:

```dox
#+CAPTION: BoKから要求・設計へ展開する流れ
#+LABEL: fig-knowledge-flow
[[images/knowledge-flow.png]]

開発の流れは xref:[#fig-knowledge-flow] に示します。

#+CAPTION: BoKの定義と要求・設計の対応
#+LABEL: tab-knowledge-constraints
| BoKの定義 | 要求への制約 | 設計への制約 |
| --- | --- | --- |
| 全数引当後に出荷する | 全数引当を出荷条件にする | 出荷操作の前提条件にする |

制約の対応を xref:[#tab-knowledge-constraints] に示します。
```

This example displays `図1` and `表1` in Japanese, or `Figure 1` and `Table 1`
in English. Figure and table counters are separate. References may precede
their target or refer to it more than once. Authors do not write the number.
ASCII identifiers such as `fig-knowledge-flow` and `tab-knowledge-constraints`
are recommended examples, not restrictions excluding Unicode identifiers.

## Caption and Reference Locale Contract

The existing selected output locale controls the display kind name in both
captions and numbered references: `ja` uses `図`/`表`; `en` uses
`Figure`/`Table`. This is distinct from the stable target `label`, which is
neither translated nor changed. Caption prose and automatic counter values
remain unchanged.

This behavior also applies to existing captioned figures/tables without
`xref:[#label]` or target labels; localization must not depend on opting into
the new reference grammar. The native PDF `--locale en` path must therefore
localize automatic caption names even for a caption-only document.

HTML numbers captions by default. A consumer such as Cozy can retain authored
figure and table captions without generated prefixes by using
`Dox2HtmlTransformer.Rule.default.copy(captionNumbering = Dox2HtmlTransformer.CaptionNumbering.AuthoredOnly)`.
This setting affects caption display only. Counters, anchors and explicitly
numbered references remain unchanged. It can be combined with the normal
`termPresentation` and `termRegistry` rule options. It does not change PDF.

By default, HTML and native LaTeX PDF use the same selected-locale policy. LuaLaTeX and
UpLaTeX, standard and business formats, and local and Docker typesetting must
agree. When the PDF selector is absent, document locale filtering remains absent
and existing rendering behavior is retained. Invalid, unsupported, and
unavailable selectors keep their existing diagnostics; no new locale option,
prose-based inference or environment-dependent fallback is introduced. Success
must not require consumer-specific TeX injection, a PDF rewrite or manually
written kind names. Phase release review and closure remain in progress.

## Compatibility and Failure Behavior

The existing block macro `xref::target[label]` remains an ordinary hyperlink;
it is distinct from the inline numbered reference. Existing URL,
site, anchor, term and image syntax retains its meaning. Pure Markdown keeps
its current CommonMark/GFM path. Explicit Enhanced Markdown consumption of Dox
grammar must retain source-mode selection and receive compatibility coverage;
no Markdown-specific shorthand is introduced here.

Empty or invalid labels, duplicate labels, missing targets, and references to
non-numbered or uncaptioned targets produce source-located input diagnostics.
No fallback to literal target text or an unrelated counter is allowed. The
[diagnostic specification](structured-rendering-diagnostics.md) defines the codes
and stage.

## Related Documents

- [Phase 17 plan](../phase/phase-17.md)
- [Structured rendering diagnostics](structured-rendering-diagnostics.md)

## Appendix designation and section references

A standalone `#+APPENDIX:` line immediately before the first top-level
appendix heading starts the appendix region. It occurs at most once in the
effective document; it requires a following top-level heading and applies to
that heading and all subsequent top-level headings. A label annotation may
follow the marker and immediately precede its heading. Subsequent appendix
headings may likewise have a preceding `#+LABEL:` annotation. The heading
syntax and blank-line title termination follow the existing source mode.

```dox
#+APPENDIX:
#+LABEL: app-method
* Method

** Details

See xref:[#app-method].
```

The top-level appendices are numbered A, B, ... (after Z, AA, AB, ...);
descendants use their parent number and decimal child ordinal, e.g. A.1.
The top-level heading and contents entry display `Appendix A: Method` in
English and `付録A: Method` in Japanese. Descendant headings and contents
entries display `A.1 Details`. A reference to the labeled top-level appendix
displays `Appendix A` or `付録A`; a reference to a labeled descendant displays
`A.1`. A section label follows the same validity and uniqueness rules as a
numbered figure/table label. Labels designate targets; authors do not type
numbers into titles. Ordinary non-appendix section references remain ordinary
links and are not admitted as numbered references by this contract.

Figure and table counters continue independently across the appendix boundary;
they do not reset or acquire an appendix prefix. Captioned targets in
appendices therefore participate in the same document-wide sequences as those
in the main body. Documents without the marker retain their existing section
numbering. Pure Markdown keeps its existing path; this grammar applies to Dox
and explicitly selected Enhanced Markdown.
