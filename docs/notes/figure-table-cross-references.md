# 図・表の番号付き相互参照：実装予定仕様

状態：検討時の実装予定仕様。確定した契約と設計は spec と design を参照してください。

2026年11月9日

## 目的と文書の位置づけ

図・表のラベルから表示番号と参照先を解決し、挿入・削除・並べ替えに追随するHTML／LaTeX PDFを生成します。原稿の文法は[spec](../spec/figure-table-cross-reference-grammar.md)、開発順と進捗は[Phase 17](../phase/phase-17.md)、調査・判断の記録は[journal](../journal/2026/11/2026-11-09-numbered-cross-reference-phase-registration.md)を参照します。

この文書は実装予定の仕組みを記述します。NXR17-01で確定した設計は`docs/design/figure-table-cross-references.md`へ移し、文法・外部契約は`docs/spec`で管理します。確定設計は [design](../design/figure-table-cross-references.md) に記録しています。

## モデルと互換性

既存のFigure/Table公開モデル・生成APIを維持し、新しい参照型やvisitor拡張で既存利用者へ不要なコンストラクタ変更・抽象メソッド実装を要求しない設計にします。番号付き参照を通常のHyperlinkとは別に扱います。初期対象は同一記事の共通DocumentからのHTMLとLaTeX PDFです。未対応出力では参照ノードを無言で落とさず、明示的に診断します。

## 共通の参照先解決と採番

レンダラーがそれぞれラベルを探す実装にせず、出力直前の共通の純粋な解決処理で、不変の参照先索引と表示番号を作ります。

1. 既存のinclude展開とロケール選択を終え、有効な記事のDocumentを確定する。include機構自体の追加・再実装はこの計画に含めない。
2. 表示順にFigure/Tableを走査し、キャプションがある対象を種類別に採番する。
3. ラベルから、対象種別・番号・出力先識別子へ対応付ける。
4. 番号付き参照を解決し、すべての入力上の不整合を確認してからレンダリングへ進む。

採番では、ラベルのないキャプション付き図表も数えます。キャプションなしの画像・表、非表示部分、装飾用の画像やメディアウィジェットは数えません。番号付き参照の宛先がキャプションを持たない場合はエラーとし、直前の番号を誤って表示させません。

ラベルは記事内で一意にし、大文字小文字・Unicodeを勝手に正規化しません。空ラベル・重複・未定義・図表以外への番号参照を診断します。ラベルの有効文字範囲とHTML／LaTeXへのエスケープ規則は仕様化し、日本語や特殊文字の試験を含めます。公開例では`fig-...`・`tab-...`の安定した識別子を推奨します。

内部モデルには、通常のHyperlinkと区別する番号付き参照ノード、対象種別、ラベル、解決済みの参照先情報を持たせます。具体的な型名・配置は設計工程で確定します。解決結果をグローバル状態や文書をまたぐ可変カウンターへ保存しません。

## HTML出力

HTMLでは参照先の`id`、図表番号付きの`figcaption`／`caption`、本文のリンクを共通の解決結果から生成します。表示番号はCSSやJavaScriptだけに依存させず、DOMのテキストへ含めます。

`xref:[#fig-knowledge-flow]`は、たとえば`<a href="#fig-knowledge-flow">図1</a>`になります。ラベルのエスケープを行い、生成されるidとhrefを一致させます。通常HTML、直接DoxSite、Cozyが消費するSmartDox HTMLを共通の経路で処理します。

HTMLのキャプションへ番号が付くことは意図した表示変更です。既存リンク、ロケール選択、装飾画像・メディア挿入、見出し番号は別の契約として保持します。

## LaTeX PDF出力

図は既存のfigure/caption/label出力を生かし、表はcaptionに対応する位置へlabelを出します。本文は対象種別に応じた「図／表」と`\ref{...}`を出し、ネイティブなLaTeX採番で解決します。HTML用の計算結果を本文へ固定文字列として埋め込む方式にはしません。

HTMLとLaTeXの採番規則を同じ仕様にし、日本語／英語の種別名も明示します。未参照のキャプション付き図表を途中へ挿入しても、両出力で同じ番号へ更新されることを試験します。

ローカル経路は既存のlatexmkの依存関係解決・再組版を使います。Docker経路は同じ作業領域で参照解決に必要な再組版を行い、UpLaTeXのDVI変換は最後に行います。実行回数は有界にし、既存の有限タイムアウトと終了証跡を維持します。組版後に対象参照が未解決のままの成果物を成功にせず、未解決参照の検査は対象ラベルに基づいて行います。本文に正当に書かれた`??`を一律にエラー扱いしません。

## キャプションと参照の表示種別名のロケール連動

英語PDFの自動番号に「図」「表」が残る事象を、Phase 17の明示的な対応対象に追加します。キャプション内の表示種別名と、本文の番号付き参照の表示種別名を、既存の出力ロケール選択に合わせます。日本語は「図／表」、英語は「Figure／Table」です。対象を識別するlabel自体の翻訳・変更ではありません。

新しい`xref:[#label]`を使わない、キャプションだけを持つ既存の図表にも適用します。ラベル未指定の図表も対象とし、ネイティブな自動採番、番号順、対象識別子、キャプション本文を変えません。

実装予定の境界は、PDF Operationで確定したロケールをLaTeX変換へ引き継ぎ、生成するプリアンブルの`\figurename`・`\tablename`と参照テキストの種別名に反映することです。HTMLのキャプション・参照も同じ表示方針を使います。既存の公開コンバーターAPIとの互換性を保つ具体的な引渡し方法はNXR17-01で確定します。新しい原稿文法や記事ごとのラベル設定は追加しません。

LuaLaTeX／UpLaTeX、standard／business、ローカル／Dockerの生成経路で同じ意味になります。ロケール未指定・不正指定は既存の選択契約に従い、暗黙の新しいフォールバックを追加しません。ホストOS、TeX環境、キャプション本文の文字種から表示言語を推測せず、同一プロセスでen→ja→enと生成しても設定が漏れないようにします。

受入は、参照文法もlabelもない図表のja/en PDFと、番号付き参照があるHTML／PDFの両方で行います。知識ハーネス記事の隔離コピーをCozy経由で生成し、キャプションと参照の言語が一致することを確認します。記事側の組版ブリッジ、追加TeX注入、PDF後加工、手書きの種別名を前提にした成功は、SmartDoxの実装完了とは扱いません。

## 診断と生成境界

未定義・重複・無番号の対象への参照は、外部組版プロセスを起動する前の入力検証で検出します。位置情報、対象ラベル、参照元・定義元、安定したコードを持つ構造化診断にし、決定的な入力不備を再試行で直そうとしません。

診断コード案は`document.reference.undefined`、`document.reference.duplicate-label`、`document.reference.unnumbered-target`、`document.reference.invalid-target`です。既存の閉じたstage語彙を増やさず、入力検証として`parse`に分類する案を推奨します。ロケール選択後の意味検査をこの分類へ含めることを、[既存診断仕様](../spec/structured-rendering-diagnostics.md)に明記します。公開コード・stage・既存エラーの扱いは最初の仕様工程で確定します。

解決処理は完全なDocumentを基準にします。参照を含む断片を単独変換する場合の文書コンテキスト不足も明示的に扱い、他文書のラベルや出力済みファイルから推測しません。

## Appendix integration (DEV-008; Phase 17, 2026-11-11)

The Phase also owns semantic appendix designation, A/B appendix and A.1 subsection numbering, localized headings, contents and same-article appendix section references. Preserve the designation through the common model and locale selection, render the same numbering in HTML, and emit native `\appendix` in LaTeX. Authors must not write appendix numbers into titles. Confirm the source grammar and the policy for figure/table counters within appendices in NXR17-01 before implementation; no new syntax is claimed implemented here. Use an isolated Live Prototyping document for Cozy acceptance and preserve ordinary numbering in documents without appendices.
