# URL内のチルダによるPDF生成失敗とPhase 18登録

2026年11月18日（Asia/Tokyo）

## 観測した事象

KnowledgeHubの知識部品レポートを `cozy pdf`、`--renderer latex`、
`--locale ja`、`--latex-format business` でPDFにする際、参考資料の
次のリンクを含む原稿がparse段階で拒否された。

```text
[[https://www.iiia.csic.es/~enric/papers/Aamodt_1994_Case.pdf][Case-Based Reasoning, 1994]]
```

元原稿は
`bok-knowledgehub/docs/reports/research/2026/11/knowledge-components-2026-11-18.dox/index.dox`。
実行記録の終了コードは1で、標準エラーは次の診断を報告している。

```text
document.syntax.invalid stage=parse source=Users/asami/src/Project2026/bok-knowledgehub/docs/reports/research/2026/11/knowledge-components-2026-11-18.dox/index.dox line=150 column=26 token=~enric/papers/Aamodt_1994_Case.pdf
```

元の実行IDは `2e5640244a679761800f41ffb2e040e5`、参照したローカル記録は
`/Users/asami/src/Project2026/bok-knowledgehub/.codex-workflow/disposable/a-51fb6592-0ffe-4d3c-a085-0385f64a2710/stderr.log`。
ログは実行証拠であり、このJournalへ複製した診断だけで修正済みとは扱わない。

## 調査と暫定対応の位置付け

原稿側ではURLの `~` を `%7E` に置き換える暫定対応が行われている。
本登録では、その置換によるPDF生成成功は検証していない。
有効なURL文字を本文装飾と区別できることを製品側の対応事項にする。

現行 `DoxInlineParser.scala` にはチルダを含むインライン記法の分岐と、
リンク先を `InlineState` へ渡す経路がある。ただし、観測された失敗の
厳密な原因、実行時に使われたSmartDoxの版、および適用されたソースモードは
実装開始時に再現して確定する。Markdownの打ち消し線との関連を、
この診断だけから原因として断定しない。

## 登録した対応

利用者の「Cozy/SmartDoxのバグと言えるので対応を開発phaseに入れて」という
依頼に基づき、Strategyの `DEV-009` として
[Phase 18](../../../phase/phase-18.md) と
[チェックリスト](../../../phase/phase-18-checklist.md) を登録した。

SmartDoxがURLの解析と共通リンク表現を担当し、Cozyは実際のPDF生成経路の
受入確認を担当する計画とする。元URLのまま解析・生成できること、HTML/PDFの
リンク先を保持すること、URL外の既存装飾と不正リンク診断を維持することを
確認対象にした。Cozy専用のURL書換えは解決策にしない。

Phaseと全チェック項目はPLANNED・未着手。今回の変更は計画文書4ファイルだけで、
既存Phaseの状態・優先順位、未コミットの実装、親チャットのPDF生成処理は
変更していない。実装、試験、公開、コミットは実施していない。

## 安定化フェーズへの再編（2026年11月18日）

利用者の追加指示により、Phase 18をSmartDox Stabilizationへ変更した。
このURL問題はSTAB18-B01として維持し、他の積み残し不具合も現状確認・範囲確定の上で
収容する。[再編・棚卸し記録](2026-11-18-phase18-stabilization-scope.md)を参照。
元の観測・登録経緯は上記のまま保持し、実装は開始していない。
