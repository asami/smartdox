# Phase 18の安定化フェーズ化と積み残し不具合の確認

2026年11月18日（Asia/Tokyo）

## 決定と変更範囲

利用者の「phase 18は安定化フェーズにしよう。他にも積み残しバグがあるならここで対処したい」
という依頼に基づき、[Phase 18](../../../phase/phase-18.md)をSmartDox Stabilizationへ変更した。
既存機能の不具合をまとめて対処する計画とし、当初のURL修正の工程IDと完了条件は維持する。
Phase・チェックリストはPLANNEDのまま。今回の作業は計画更新と読み取りによる棚卸しであり、
コード変更、再現試験、PDF生成、独立レビュー、コミットを行っていない。

## 初期の対処対象

| Phase項目 | 元の記録 | 現状確認 | 計画 |
| --- | --- | --- | --- |
| STAB18-B01 | DEV-009、[URL失敗記録](2026-11-18-literal-url-tilde-phase-registration.md) | CozyのPDF生成で生のチルダを含むURLがparse段階で失敗した実行証拠がある。実行時の版と厳密な原因の再現は未実施。 | 元URLの受理、リンク先保持、既存装飾との互換性、実際のCozy経路を検証する。 |
| STAB18-B02 | [HYG-PDF-INPUT-SOURCE-CLOSE-001](../09/2026-09-08-pdf-input-source-hygiene.md) | 現行 `PdfOperationInputWorkspace.scala` の `parse` に `Source.fromFile(...).mkString` が残り、closeされていない。 | 成功・例外経路の読取り資源を確実に解放し、UTF-8、入力、診断を保つ。 |

STAB18-B02は元のHygiene IDを維持して採用する。繰り返しPDF生成時の資源管理に関わるため
今回の安定化へ収容したが、実行時のファイル記述子枯渇を再現したとは主張しない。

## 過去の報告と現状の照合

- [Document Project私的文書の入力分離](../09/2026-09-14-document-project-private-source-isolation-handoff.md)
  はJournal上で未実装のままだが、現在は修正コミット `134e621` と
  `DoxSiteBuilder` の解析前 `isPublicDocument` 判定、`DoxSiteSpec` の不正な私的文書を含む
  fixtureがある。未修正バグとして再登録せず、Phase内では既存回帰確認を維持する。
  この読み取りだけで、新たな試験合格や下流受入完了を宣言しない。
- [generic closing-tagの回帰修正](../08/2026-08-24-generic-closing-tag-regression-repair-handoff.md)
  は修正・検証・consumer受入が記録済み。再修正対象にしない。
- 既存の命名、ヘッダー、重複依存宣言、ソースサイズのHygieneは、今回確認した範囲では
  追加の実行時不具合を示していない。一般清掃として一括採用しない。
- Phase 16のconsumer受入とPhase 17の番号付き参照・付録機能は、既存の計画境界を維持する。

今回の棚卸しは保持されたJournal・Phase/Strategyと関連コード・履歴の読み取りである。
網羅的なバグ探索や全試験は実施していない。STAB18-00で現状と再現性を最終確認し、
元ID、証拠、契約、修正範囲、検証対象をそろえて対処バッチを凍結する。
追加の不具合を見つけた場合も、この記録とPhase・チェックリストへ帰属を明示してから採用する。


## 同日追記：技術ガイド解析エラーの追加候補

利用者の追加依頼により、STAB18-C01（コロン後のリンク）とSTAB18-C02（コードブロック）を
Phase 18の追加候補へ登録した。[証拠・重複整理・候補の境界](2026-11-18-technical-guide-parser-phase18-candidates.md)を参照。
既存のSTAB18-B01/B02は維持し、C01をチルダ問題と同一原因とはまだ扱わない。
C01はCBDと動く仕様書の共有候補、C02は動く仕様書の別の解析段階の候補とする。
候補登録・比較計画の追記であり、対処バッチへの採用・凍結、Phase開始、実装、試験の実行、
公開やコミットは行っていない。過去の検査記録の登録を、新たな受入完了とは扱わない。
