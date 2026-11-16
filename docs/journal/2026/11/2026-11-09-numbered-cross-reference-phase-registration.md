# 図・表の番号付き相互参照：調査とPhase 17登録

2026年11月9日

## 背景と記録範囲

知識ハーネス記事の図番号・図タイトルを整える中で、図表の番号を本文へ手書きせず相互参照する機能が必要になった。本記録は現行ソースの読取りと計画登録の記録であり、機能実装・試験合格・Phase開始の記録ではない。

## 現行実装の調査結果


既存機能を修復する部分と、新たに追加する部分を分けます。

| 境界 | 確認した現状 | 対応 |
| --- | --- | --- |
| 図のラベル読込み | `AnnotationState`は画像を`Figure(img, caption)`へ変換し、`LabelAnnotation`を渡していない | キャプションとラベルを共にFigureへ保持する。ラベルだけの画像も既存文法の扱いと整合させる |
| 表のラベル読込み | `TableState`は`Table.label`を保持する | 既存の取得を維持し、共通の参照先索引へ渡す |
| 本文参照 | 既存のブロックマクロ`xref::target[label]`は通常の`Hyperlink`になる | 番号付き参照を表す型と、文中の`xref:[#label]`を追加する |
| HTML | DOM変換の`_figure`・`_table`はラベル由来の`id`と図表番号を出していない | 図表キャプションの番号とアンカー、番号付きの参照リンクを出す |
| LaTeX | Figureはcaptionとlabelの出力を持つ。Tableはcaptionを持つがlabelを出さない。本文に番号参照を出す経路がない | 表のlabelと、図表への`\ref`出力を実装する |
| 組版 | ローカルはlatexmk。DockerのLuaLaTeX／UpLaTeX経路はTeX処理が1回 | ローカルのlatexmkを維持し、Dockerでも前方参照を解決してから成功にする |

確認根拠は次の現行ソースです。

- [画像の注釈処理](../../../../src/main/scala/org/smartdox/parser/DoxLinesParser.scala)：`AnnotationState.get_Image_Transition`。
- [既存xrefと表の注釈処理](../../../../src/main/scala/org/smartdox/parser/DoxLinesParser.scala)：`_xref`、`TableState.close_state`。
- [インラインマクロの拡張点](../../../../src/main/scala/org/smartdox/parser/DoxInlineParserInlineMacro.scala)：`create`。
- [FigureとTableの内部モデル](../../../../src/main/scala/org/smartdox/DoxI18NAndMediaElements.scala)、[Tableモデル](../../../../src/main/scala/org/smartdox/DoxListAndTableElements.scala)。
- [HTML出力](../../../../src/main/scala/org/smartdox/transformers/Dox2DomHtmlTransformer.scala)：`_figure`、`_table`、`_caption`。
- [LaTeX出力](../../../../src/main/scala/org/smartdox/converters/Dox2LatexConverter.scala)：`enter_Figure`、`enter_Table`、`enter_Hyperlink`。
- [LaTeX組版の実行](../../../../src/main/scala/org/smartdox/service/operations/PdfRendererInvocation.scala)：`runLatexPdf`、`_run_latex_pdf_in_docker`。


include展開は既存の`parser/Dox2Parser.scala`のResolverとDoxResolverが担う。新たなinclude機構を作らず、展開とロケール選択を終えた有効Documentで参照を解決する方向とした。

既存の構造化診断のstageは`parse`、`locale-selection`、`diagram-generation`、`typesetting`の閉じた語彙である。参照の意味検査を既存stageのどこへ分類するかは、診断コードと共に最初の仕様確定工程で明記する。新stageが既に利用可能とは扱わない。

## 文書の配置に関する指示と対応

当初、開発計画を`docs/notes/figure-table-numbered-cross-references-plan.md`へまとめた。利用者から次の配置指示を受けたため、内容を分離して配置し直した。

- 開発計画とチェックリストは、既存コンベンションに従い`docs/phase`へ置く。
- 調査・判断などの記録は`docs/journal`へ置く。
- 未確定の実装予定仕様は`docs/notes`へ置き、確定後は`docs/design`へ移す。
- 文法などの言語仕様は`docs/spec`へ置く。

配置先は次の対応とした。

| 内容 | 配置先 |
| --- | --- |
| 開発計画・完了条件 | [Phase 17](../../../phase/phase-17.md) |
| 開発段階ごとの進捗 | [Phase 17 checklist](../../../phase/phase-17-checklist.md) |
| 実装予定の文法 | [文法spec](../../../spec/figure-table-cross-reference-grammar.md) |
| 未確定の実装予定仕様 | [実装予定notes](../../../notes/figure-table-cross-references.md) |
| 現行調査・配置判断 | 本journal |

元のnotesの計画書は上記へ分割して移動し、独立した開発計画としては残さない。文法は未実装の提案として明記し、現在のパーサー対応と混同しないようにした。確定前のdesignは新設していない。

## 登録状態と保持する境界

Strategyの`DEV-007`をPhase 17へ登録し、Phase本体とチェックリストをともにPLANNEDとした。Phase 16は既存の独立した計画として維持し、既存Phaseの開始・完了状態は変更していない。実装開始前に規定のPhase規模を評価し、必要ならソース変更前に分割する。

調査時点でLaTeXの表レイアウト、画像解析、記事メディアに既存の未コミット変更があった。特に`DoxLinesParser.scala`と`Dox2LatexConverter.scala`は将来の実装と変更境界が重なるため、開始時に状態と所有を確認する。今回の文書整理ではそれらのソース・試験・既存仕様を変更していない。

知識ハーネス記事は既にLaTeXのネイティブキャプションで図1〜4を採番しているが、これは本文の番号付き相互参照を実装済みとする根拠ではない。将来の受け入れでは記事の隔離コピーをCozy経由で生成し、図表の追加・移動後もHTMLとPDFの本文参照が追随することを確認する。
