# Numbered Figure and Table Cross-Reference Grammar

Status: PROPOSED — NOT IMPLEMENTED

Plan date: 2026-11-09

This document holds the planned source-language contract for Phase 17. It does
not claim current parser support. Confirm this contract in NXR17-01 before
implementation and distinguish implemented syntax explicitly when updating status.
The [main grammar](smartdox-grammar.md) describes current parser-backed syntax.

## Inline Reference

The proposed inline form identifies a same-document target; the renderer supplies
the kind and number rather than taking author-written reference text.

```ebnf
numbered-reference = "xref:[#", label, "]" ;
label = label-char, { label-char } ;
```

The proposed `label-char` is a Unicode character other than whitespace, control
characters, `#`, `[` or `]`. Labels are case-sensitive, with no implicit Unicode
normalization. The leading `#` is required and is not part of the target label.
Empty labels and custom display-text arguments are not admitted. Confirm these
identifier restrictions and their compatibility in NXR17-01; they must not
silently redefine legacy labels used by unrelated links.

## Target Definition and Example

Targets use existing caption and label annotations. Numbered references require
a captioned figure or table, with a unique label in the effective article.
Unlabeled captioned figures and tables still participate in their counters.
The proposed authoring form is:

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

## Planned Caption and Reference Locale Contract

The existing selected output locale controls the display kind name in both
captions and numbered references: `ja` uses `図`/`表`; `en` uses
`Figure`/`Table`. This is distinct from the stable target `label`, which is
neither translated nor changed. Caption prose and automatic counter values
remain unchanged.

This planned behavior also applies to existing captioned figures/tables without
`xref:[#label]` or target labels; localization must not depend on opting into
the new reference grammar. The native PDF `--locale en` path must therefore
localize automatic caption names even for a caption-only document.

HTML and native LaTeX PDF use the same selected-locale policy. LuaLaTeX and
UpLaTeX, standard and business formats, and local and Docker typesetting must
agree. Existing absent/invalid-locale behavior is preserved and confirmed in
NXR17-01; no new locale option, prose-based inference or environment-dependent
fallback is introduced. Success must not require consumer-specific TeX injection,
a PDF rewrite or manually written kind names. This is a proposed Phase 17
contract, not a claim that current rendering already provides it.

## Compatibility and Failure Behavior

The existing block macro `xref::target[label]` remains an ordinary hyperlink;
it is distinct from the proposed inline numbered reference. Existing URL,
site, anchor, term and image syntax retains its meaning. Pure Markdown keeps
its current CommonMark/GFM path. Explicit Enhanced Markdown consumption of Dox
grammar must retain source-mode selection and receive compatibility coverage;
no Markdown-specific shorthand is introduced here.

Empty, duplicate or missing labels and references to non-figure/table or
uncaptioned targets produce source-located input diagnostics. No fallback to
literal target text or an unrelated counter is allowed. The planned behavior
and diagnostic classification are developed in the
[implementation specification](../notes/figure-table-cross-references.md);
confirmed public diagnostic codes belong in the diagnostic specification.

## Related Documents

- [Phase 17 plan](../phase/phase-17.md)
- [Structured rendering diagnostics](structured-rendering-diagnostics.md)
