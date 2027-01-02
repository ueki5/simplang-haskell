# ドキュメント目次

## 現在の仕様（常に main の最新の状態と一致させる）

| ファイル | 内容 |
|---|---|
| [language.md](language.md) | 言語仕様（構文・型・意味論・main の出力） |
| [architecture.md](architecture.md) | 実装の全体像（パイプライン・モジュール・型検査・コード生成・ドライバ・テスト） |
| [cli.md](cli.md) | コマンドラインとビルドの仕様 |
| [backlog.md](backlog.md) | 将来の課題（step を追加するたびに更新する） |

## 各 step の設計記録

その step で何を決めたか・なぜそうしたかの記録。マージ後は書き換えない（撤回したときだけ追記する）。
現在の仕様と食い違う箇所は、後の step で変更されたものなので上記の文書を正とする。

| step | 内容 |
|---|---|
| [step000](step000.md) | 初期仕様（四則演算のみのコンパイラ） |
| [step001](step001.md) | 変数・代入 |
| [step002](step002.md) | i32 型 |
| [step003](step003.md) | bool 型と等価/非等価/否定演算子 |
| [step004](step004.md) | to_i64/to_i32 単項演算子（**step017 で撤回**） |
| [step005](step005.md) | コードブロック `{}`（変数スコープ） |
| [step006](step006.md) | if/else if/else |
| [step007](step007.md) | while/break/continue |
| [step008](step008.md) | 比較演算子（`<`, `<=`, `>`, `>=`） |
| [step009](step009.md) | 関数定義（fn） |
| [step010](step010.md) | リファクタリング（関数名見直し） |
| [step011](step011.md) | リファクタリング（モジュール構成見直し） |
| [step012](step012.md) | ポインタ型（`&`/`*`） |
| [step013](step013.md) | 数値リテラルの型サフィックス（i32/i64） |
| [step014](step014.md) | 変数宣言の型注釈省略と型推論 |
| [step015](step015.md) | 関数の仮引数・戻り値型注釈省略と型推論（**step023 で撤回**） |
| [step016](step016.md) | 整数型（i32/i64）の暗黙の型変換（**step017 で撤回**） |
| [step017](step017.md) | 暗黙の型変換の撤回とキャスト（`as i32`/`as i64`） |
| [step018](step018.md) | 符号なし整数型（u32/u64） |
| [step019](step019.md) | 配列型（`[T; N]`）と usize 型 |
| [step020](step020.md) | 配列へのポインタ（`&[T; N]`）と関数での受け渡し |
| [step021](step021.md) | ユニット型（`()`）と式文 |
| [step022](step022.md) | 暗黙の main の廃止と `fn main()` の明示的な定義 |
| [step023](step023.md) | 関数シグネチャの型注釈の必須化（step015 の撤回） |
| [step024](step024.md) | 複数ソースファイルからのビルド（`import`・`-S`/`-c`/リンク） |
| [step025](step025.md) | ドキュメント構成の見直し（全体像を docs へ移し、CLAUDE.md を作業規約に限定） |
| [step026](step026.md) | GitHub Actions による CI の導入 |
| [step027](step027.md) | ormolu によるコード整形の導入（エディタ・Claude Code・CI で版を揃える） |
| [step028](step028.md) | 定数（`const`）とグローバル変数（`static`） |
| [step029](step029.md) | ポインタ型の static（アドレスの定数による初期化） |
| [step030](step030.md) | 公開範囲の制御（`pub`） |
| [step031](step031.md) | 引数の個数の上限（6個）の撤廃（7個目以降のスタック渡し） |
| [step032](step032.md) | スライス `&[T]` と複数スロットの値 |
| [step033](step033.md) | テスト用ラッパーの移動と `compile`/`codegen` の名前の整理 |
| [step034](step034.md) | codegen の入力の出力（`-i` と中間ファイル `.sli`） |
| [step035](step035.md) | パース結果の出力（`-p` と中間ファイル `.slp`） |
| [step036](step036.md) | 値を返すブロック（ブロック式） |
| [step037](step037.md) | 値を返す if・while（if 式・while 式） |
| [step038](step038.md) | Haskell の言語の版を GHC2024 にする |
| [step039](step039.md) | 名前マングリング（モジュール名を含むシンボル名） |
| [step040](step040.md) | C の関数の呼び出し（`extern "C"` ブロック） |
| [step041](step041.md) | 配列の長さへの const の使用（`[i64; N]`、`[0; N]`） |
| [step042](step042.md) | ソースの文字コードの UTF-8 への固定と、ASCII の識別子 |
| [step043](step043.md) | u8 型 |
| [step044](step044.md) | 文字列リテラルと &str |
| [step045](step045.md) | 配列の比較（`==`・`!=`） |
| [step046](step046.md) | 配列のコピー（`let b = a;`・`a = b;`・`*p = *q;`） |
| [step047](step047.md) | 場所式への代入の評価順（右辺を先に評価する） |
| [step048](step048.md) | 配列を返すブロック・if |
| [step049](step049.md) | 型の決まらない配列リテラルの型推論 |
| [step050](step050.md) | 関数の引数としての配列の値渡し |
| [step051](step051.md) | 配列の値返し（`-> [T; N]`） |
| [step052](step052.md) | 配列の配列（`[[T; N]; M]`） |
| [step053](step053.md) | 構造体の定義・フィールドの読み書き・コピー |
| [step054](step054.md) | 構造体の値渡し・値返し |
| [step055](step055.md) | 構造体の static |
| [step056](step056.md) | ソースをまたぐ構造体（`pub struct`） |
| [step057](step057.md) | 一時値への直接のフィールドの参照・添字（`f().x`・`f()[0]`） |
| [step058](step058.md) | スライス・`&str` を配列の要素・フィールド・ポインタの指す先に置く |
| [step059](step059.md) | スライス・`&str` の static |
| [step060](step060.md) | for 文と範囲（`for i in 0..n`・`0..=n`） |
| [step061](step061.md) | 部分スライス（`&a[1..3]`・`&a[1..]`） |
| [step062](step062.md) | `&str` の部分スライス（`&s[0..3]`） |
| [step063](step063.md) | 値を捨てる with-block 式の文（`{ 1 };`・`if c { 1 } else { 2 };`） |
| [step064](step064.md) | 要素を順に取り出す for（`for x in &a`） |
| [step065](step065.md) | ビット演算・シフト（`&` `\|` `^` `!` `<<` `>>`） |
| [step066](step066.md) | 短絡評価の論理演算子（`&&`・`\|\|`） |
| [step067](step067.md) | 整数リテラルの範囲の検査 |
| [step068](step068.md) | 16進・2進・8進の整数リテラルと桁区切り（`0xff`・`0b1010`・`1_000`） |
| [step069](step069.md) | 剰余演算子 `%` |
| [step070](step070.md) | 改行を含む文字列リテラルと、行末の `\` による行の継続 |
| [step071](step071.md) | `&str` の `as_bytes()`・`is_char_boundary()` |
| [step072](step072.md) | バイト文字列 `b"..."` |
| [step073](step073.md) | `char` 型と文字リテラル `'a'` |
| [step074](step074.md) | 文字を順に取り出す for（`for c in s.chars()`） |
| [step075](step075.md) | 配列・構造体の初期化（`[e; N]`）・コピー・比較を要素ごとに展開しない |
| [step076](step076.md) | 配列の長さ・型の大きさ・スタックフレーム・static の大きさの上限の検査 |
| [step077](step077.md) | `&str`・スライスの比較（`==`・`!=`・`&str` の大小比較） |
| [step078](step078.md) | `String` の導入（コピーで中身を複製するヒープ上の文字列） |
| [step079](step079.md) | `String` の追記（`push_str`・`push`）と連結（`+`） |
| [step080](step080.md) | `String` の自動解放と、Valgrind による検査 |
| [step081](step081.md) | `String` を構造体のフィールド・配列の要素に置く |
| [step082](step082.md) | 発散型（`return` などで必ず抜けるブロック・if を、どの型の場所にも書けるようにする） |
| [step083](step083.md) | 値を持たない enum と `match`（網羅性の検査） |
| [step084](step084.md) | 値を持つ enum と、`match` での取り出し |
| [step085](step085.md) | 組み込みの `Option<T>`（`Some`・`None`） |
| [step086](step086.md) | `Option` のメソッドと、`Option` を返す文字列のメソッド（`pop`・`find`・`get`） |
| [step087](step087.md) | 可変長の配列 `Vec<T>`（ヒープを持たない要素）と、配列・スライスの `get` |
| [step088](step088.md) | ヒープを持つ要素の `Vec`（`Vec<String>`・`Vec<Vec<T>>`）と、自分自身を含む構造体（木） |
