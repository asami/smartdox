# 技術ガイドの解析エラー：Phase 18追加候補と既存URL不具合との重複整理

Date: 2026-11-18 (Asia/Tokyo)
Status: CANDIDATES REGISTERED — REPAIR BATCH ADMISSION PENDING

## 依頼と登録結果

利用者の「この2件をSmartDoxのPhase 18の追加候補として登録して。既存のURL不具合との重複も整理して」
に基づく計画文書の更新。2026-11-17の技術ガイドPDF生成失敗と、その後の解析API調査を根拠に、
[Phase 18](../../../phase/phase-18.md)、[チェックリスト](../../../phase/phase-18-checklist.md)、
[Strategy](../../../strategy/smartdox-development-strategy.md)へ2件を登録した。
Phaseと全StageはPLANNEDを維持する。候補登録は、実装対象バッチへの採用・凍結や実装修正の開始を意味しない。

| ID | 候補 | 発生文書・段階 | 登録状態 |
| --- | --- | --- | --- |
| STAB18-C01 | コロン・空白直後のOrg形式リンクをインラインマクロと誤認する | CBDの英語関連ガイド段落、動く仕様書の参考資料セル。インライン解析 | CANDIDATE、STAB18-00で採否・所有範囲を確定 |
| STAB18-C02 | Org形式コードブロックがverbatimとして保護されず、Scalaの矢印をXMLとして解析する | 動く仕様書のScalaCheck例。LogicalLinesの字句解析 | CANDIDATE、SmartDoxとGoldenportの境界を確定してから採否判断 |

## 証拠とその限界

元原稿はtextus-technical-documentationリポジトリの次の2本。

- `src/main/smartdox/technical-guide/cbd/textus-cncf-component-based-development.dox/index.dox`
- `src/main/smartdox/technical-guide/executable-specification/textus-cncf-executable-specification.dox/index.dox`

既存Cozy PDF実行の失敗は、同リポジトリの
`docs/journal/2026/11/2026-11-17-technical-guide-pdf-drive-refresh-2.md`と
`target/drive-pdf-20261117-update2/failed-guides.json`に記録されている。
CBDはexit 1、`Not implemented yet`、動く仕様書はexit 1、`XmlOpenState#newline_List_State`。
いずれもPDFの組版前に解析が失敗した。

調査で参照したCozy開発runtimeは`/Users/asami/src/dev2025/cozy/target/cozy.d/runtime-classpath.txt`。
読み込まれたjarはSmartDox `2.4.19-SNAPSHOT`とgoldenport-scala-lib `2.3.32-SNAPSHOT`のローカル成果物。
SNAPSHOT座標のみでは現在のソースとの一致を証明できないため、STAB18-00で採用producer baselineを再確認する。

検査結果は次のディレクトリに保持されている。

`/Users/asami/src/dev2026/textus-technical-documentation/target/pdf-parser-investigation/`

- `focused-report.txt`、`native-focused-evidence.json`：全文への診断用入力変更とverbatim設定の比較。
- `link-boundary-report.txt`、`native-link-evidence.json`：リンク前後の本文・言語spanの比較。
- `label-report.txt`、`native-label-evidence.json`：実際の関連リンクの日英・表示名の比較。
- `colon-report.txt`、`native-colon-evidence.json`：コロン境界の最小再現と全文への診断用対照。

上記4本の追加検査は終了コード0の実行記録を保持する。各検査内の例外は調査対象の結果であり、
製品の試験合格やPDF生成成功を意味しない。最初の広い検査は`probe-report.txt`を残したが、
担当runnerが終端poll結果を保持できず、`native-evidence.json`からプロセスの正常終了を検証できない。
その欠落を追加検査の記録で上書きせず、初回検査を正常完了の証拠には使わない。
原稿・製品コードを書き換えた再現ではなく、検査プログラム内の入力・設定だけを変えた対照を含む。

## STAB18-C01：コロン・リンク境界

最小の観測例は、言語span内などの本文にある次の形。

```dox
<span lang="en">See: [[target.dox][Label]]</span>
```

| 診断用入力・対照 | 観測結果 |
| --- | --- |
| `See: [[target.dox][Label]]`、空白を複数にした形 | `DoxInlineParser.close_Bracket_State`の未実装例外 |
| `See [[target.dox][Label]]` | ParseSuccess |
| `See: word [[target.dox][Label]]` | ParseSuccess |
| `See: [Label](target.dox)` | ParseSuccess |
| 全角コロンを使う`See： [[target.dox][Label]]` | ParseSuccess |
| CBD全文から英語導入句`Related guides:`のコロンだけを検査中に除く | ParseSuccess |

日本語・英語のリンク先と表示名は、それぞれ単独の本文ではすべて解析できた。表示名に空白があること
自体は原因ではない。`DoxInlineParser.NormalState.open_Bracket_State`は蓄積文字の末尾がコロンなら
マクロへ分岐し、空白の存在を示す状態を判定していない。空白を挟む通常本文と実際の`name:[...]`の境界が
候補の修正対象。現時点の実装箇所は`src/main/scala/org/smartdox/parser/DoxInlineParser.scala`。

採用する場合の検証は、コロン後の空白の有無・個数、Org/Markdownリンク、言語span、表セル、日本語隣接、
正規のインラインマクロ、ラベルとリンク先の保持を含む。両ガイドに現れた同一候補は1件として管理する。

## STAB18-C02：source blockの字句解析

短い再現入力は次の形。

```dox
#+begin_src scala
val gen = for {
  x <- values
} yield x
#+end_src
```

通常設定では`<-`からXML開始状態に入り、`XmlOpenState#newline_List_State`で失敗する。
矢印を含まない単純なOrgコードブロックと、矢印を含むbackquote fenceの対照は解析できた。
SmartDoxの`Dox2Parser.Config`は`addVerbatims`の後に`withLinesConfig`を呼び、行解析側の登録を置き換えている。
加えてGoldenportの`LogicalLines`は改行時にproperty-lineをverbatim開始より先に判定する。
verbatimを再登録しただけでは失敗が残り、再登録とproperty-line無効化を組み合わせた検査中の設定で
この最小例は解析できた。

property-line全体の無効化は診断用の対照であり、製品の修正方針ではない。採用時には、登録の保持と
source block開始の判定順序を、通常の注釈・プロパティと両立させる境界として定める。
候補の所有箇所はSmartDoxの`Dox2Parser.Config`、およびGoldenportの
`LogicalBlocks.Config.addVerbatims/withLinesConfig`・`LogicalLines`の該当分岐。
Goldenport側を変更する場合は、そのリポジトリ、仕様、対象ファイル、依存版の供給と検証範囲を
明示してから対処バッチへ採用する。本登録でGoldenportへの編集・publishを許可しない。

C02だけを診断中に避けた動く仕様書全文には、C01のリンク例外が残った。
コードの保護とコロン・リンク境界の両方を検査中だけ調整すると全文を解析できた。
コードブロックの字句保持、`<-`・XML風文字・引用符・空行、通常注釈、既存fenceとソースモードの回帰を
検証候補とし、採用後は書換えのない原稿で実際のCozy PDF生成まで確認する。

## 既存URL不具合との重複判定

| 項目 | 根拠・入力 | 原因・検証の関係 | 登録時の扱い |
| --- | --- | --- | --- |
| STAB18-B01 / DEV-009 | KnowledgeHubのliteral `~`を含むURL。`document.syntax.invalid`と`token=~enric/...` | 実行時baselineと厳密な原因は未確定。URL内部の文字・リンク先保持が受入対象 | 元IDと原URLを維持。C01と同一原因とは断定しない |
| STAB18-C01 | チルダを含まない`See: [[target.dox][Label]]`でも再現 | URLの前にある本文とマクロの境界。B01と解析器・下流リンク検証が重なる可能性 | 独立候補として記録し、同一baselineの比較で修正共有・統合可否を決める |
| STAB18-C02 | URLを含まないsource blockでも再現 | リンク処理より前の字句解析。C01/B01のURL保持とは別の契約 | 独立候補。動く仕様書の受入ではC01との両方を確認する |

STAB18-B02のreader lifetimeとも別の契約であり、資源解放の修正でC01/C02を閉じない。
比較はSTAB18-00で次の順に行う。

1. B01の元URLを、コロン直後・コロンなし・コロン後に本文を置く各文脈で再現する。
2. 同じ文脈でliteral `~`と`%7E`を分け、C01のチルダなし最小入力とも比較する。ソースモード・実際のproducerを揃える。
3. 同じ修正で解消する場合は修正と共通検証を共有する。ただしB01のリンク先保存とC01の本文・マクロ境界の条件を両方残し、元ID・観測記録は消さない。
4. 別原因なら独立した修正範囲を凍結し、共通のHTML/PDF・Cozy受入だけをまとめる。C02は別に採否・所有を決める。

B01の原URL自体を今回再現したわけではなく、チルダを打ち消し線として誤解したという仮説の確定も行っていない。
本文のコロン削除、URLの置換、コードfenceの置換など、診断用の変更を製品原稿の恒久対応として採用しない。

## 今回の変更と次の境界

今回の変更はPhase、チェックリスト、Strategy、Phase索引、既存棚卸し記録への追記、本Journalの6文書。
既存の未コミット実装は保持する。新たな再現検査・runtime実行、SBT、PDF生成、独立レビュー、実装、コミット、
公開・アップロード・pushは行っていない。過去の検査を記録したことと、新たなPhase受入を区別する。
次の作業はSTAB18-00でのbaseline照合、B01との比較、C01/C02の採否と所有・検証範囲の凍結である。
