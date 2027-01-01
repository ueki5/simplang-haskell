# `char` 型と文字リテラルにおける設計上の考慮点

1文字を表す型 `char` と、文字リテラル `'a'` を加える（backlog 1.3）。値は Unicode のスカラー値（U+0000〜U+10FFFF からサロゲート U+D800〜U+DFFF を除いたもの）1つ。

これまで文字を値として扱う手段は、ASCII に限ったバイトリテラル `b'a'`（u8）だけだった。次に入れる `s.chars()` が文字を取り出すときの型にもなる。

```
static VOWELS: [char; 5] = ['a', 'e', 'i', 'o', 'u'];

fn is_vowel(c: char) -> bool {
    for v in &VOWELS { if *v == c { return true; } }
    false
}

fn to_upper(c: char) -> char {
    if 'a' <= c && c <= 'z' { (c as u8 - 32) as char } else { c }
}

fn main() -> char {
    if is_vowel('e') && 'あ' as u32 == 0x3042 { to_upper('e') } else { '?' }   // E
}
```

（`//` は説明用。simplang のソースにコメントは書けない）

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| 型 | `char`。整数型とは別の型で、暗黙に変換しない。`char` は予約語にせず、変数名にも使える（`bool` などと同じ） |
| 大きさ | 4 バイト（アラインメントも 4） |
| 文字リテラル | `'` の中に、コードポイント1つかエスケープ1つ。エスケープは文字列リテラルと同じ（`\x` は `\x7F` まで、`\u{…}` も可） |
| 比較 | `==` `!=` `<` `<=` `>` `>=`。コードポイントの大小で比べる |
| 算術・ビット演算・シフト・単項演算 | 不可。整数にキャストして計算する |
| `char` からのキャスト | すべての整数型へ（`'あ' as u8` は下位 8bit）。`char as char` も可 |
| `char` へのキャスト | `u8` からだけ（1.3） |
| main の戻り値 | 文字そのものを UTF-8 で表示する（1.4） |
| 使える場所 | 変数・仮引数・戻り値・const・static・配列とスライスの要素・構造体のフィールド・ポインタの指す先 |
| extern の仮引数・戻り値 | 不可（1.5） |

extern を除き、Rust と同じ（rustc 1.98.1 で確認した）。

## 1. 考慮点

### 1.1 型の表現

| 選択肢 | 評価 |
|---|---|
| **型の構成子 `TChar` を新設する（採用）** | `intRepr` が `Nothing` を返すので、整数専用の演算はこれまでの分岐でそのままエラーになる。比較・格納・受け渡しは、型を問わない既存の処理に乗る |
| `TyInt Unsigned W32` の別名にする | u32 と区別できず、`'a' + 1` や `let n: u32 = 'a';` が通る |
| `TUsize` のように `intRepr` を返す別の構成子にする | 整数リテラルや算術を受け付けてしまい、char だけを除く条件が各所に要る |

格納幅は `W32`。値は最大 0x10FFFF で符号ビットが立たないので、符号拡張で読む `Load W32` の後にゼロ拡張（u32 の `IZext32`）は要らない。大小比較も符号付きの命令のままで正しい。

### 1.2 文字リテラルの判定

開きの `'` の後からコードポイント（かエスケープ）を1つ読み、次が閉じる `'` でなければエラーにする。ソースは読み込み時に UTF-8 から解読済みなので、字句解析はコードポイントの列を見るだけでよい。

見た目の1文字が、複数のコードポイントからなることがある。

| リテラル | コードポイント | 結果 |
|---|---|---|
| `'が'`（合成済み） | `U+304C` | 可 |
| `'が'`（か + 結合用の濁点） | `U+304B U+3099` | エラー |
| 家族の絵文字（人の絵文字を ZWJ でつないだもの） | `U+1F468 U+200D …` | エラー |

どれも `'ab'` と同じ理由でエラーになり、Unicode の表は要らない。見た目が1文字なので理由が分かるよう、閉じる `'` が同じ行にあれば Rust と同じ `character literal may only contain one codepoint` とし、無ければ閉じ忘れの `unterminated character literal` とする。こうした文字は `&str` で書く。合成済みの形への自動の変換（Unicode 正規化）は行わない。

`'`・改行・タブ・CR をそのまま書くことは、Rust と同じくエラーにする（`'\''`・`'\n'` などと書く）。画面で見分けにくく、`'''` は閉じ忘れとも紛らわしいためである。

`'` は今は字句に使っていない（`b'…'` の中だけ）ので、受け付けていたソースの意味は変わらない。

### 1.3 `char` へのキャスト

どんな整数からも許すと、サロゲートや 0x10FFFF を超える値の char を作れ、「char は必ず正しいスカラー値」という前提が崩れる。前提が崩れると、UTF-8 への符号化で壊れたバイト列が出る。

| 選択肢 | 評価 |
|---|---|
| **`u8` だけを許す（採用）** | 0〜255 はすべて正しいスカラー値。検査が要らず、Rust と同じ |
| `u32` も許し、実行時に検査する | `as` は失敗しない変換という規則が崩れる |
| `u32` も許し、検査しない | 不正な char ができる |

`u8 as char` は、値をコードポイントとして読む。`0xe3u8 as char` は `ã`（U+00E3）で、UTF-8 の1バイト目ではない。UTF-8 のバイト列から文字を得るのは、次の `chars()` の役割である。

計算で ASCII 以外の文字を作る手段（Rust の `char::from_u32`）は、失敗を表す型が要るので見送る。

**型の決まらないリテラル**：`65 as char` の `65` は u8 とみなす。今の `as` は被演算子の型が決まらなければ i64 とみなすが、そのままでは `65 as char` が必ずエラーになる。キャスト先が char なら被演算子は u8 しかありえないので、u8 に決める（Rust も同じ）。`300 as char` は `literal out of range for u8: 300`。ほかのキャストの規則は変えない。

### 1.4 main の戻り値の表示

| 選択肢 | 評価 |
|---|---|
| **UTF-8 に符号化して、`&str` と同じ書式（`%.*s`）で表示する（採用）** | Rust の `println!("{}", c)` と同じ。ロケールによらない |
| コードポイントの数を表示する | 文字の型なのに文字が見えない。数は `c as u32` で表示できる |
| C の `putwchar`・`%lc` を使う | `setlocale` が要り、実行環境のロケールで結果が変わる |

符号化は main のエピローグだけで使うので、`epilogue TChar` に直接書き、中間命令は加えない。スタックに 4 バイトの領域を取り、コードポイントの範囲（0x80・0x800・0x10000 が境目）で分岐して 1〜4 バイトを書き込み、先頭アドレスと長さを `printf` に渡す。

`'\0'` は `%.*s` が NUL で止まるので、改行だけが出る。`&str` の NUL と同じ既存の制限で、ここでは扱わない。

### 1.5 extern の関数

`extern "C"` の仮引数・戻り値に `char` は書けないことにする（`type not allowed in extern function signature: char (toupper)`）。Rust では書けるが、次の理由で許さない。

- C の `char` は 1 バイトで、simplang の `u8` に当たる。C の宣言を写して `fn putchar(c: char)` のように書く誤りは起きやすく、許すと黙って幅の違う型で呼ぶことになる
- C から返った値が正しいスカラー値とは限らず、1.3 の前提が崩れる

C の `char32_t`・`uint32_t` には `c as u32` で渡せる。`&char` などのポインタは、ほかのポインタと同じく書ける。

### 1.6 範囲の for

Rust では `for c in 'a'..='z'` と書けるが、今回は含めない（従来どおり `range bounds must be integers, found char`）。1 を足すとサロゲートに入る箇所（U+D7FF の次は U+E000）を飛ばす処理が要るためである。ASCII の範囲なら `for b in b'a'..=b'z'` と `b as char` で書ける。

## 2. 字句・構文・AST

| 箇所 | 変更 |
|---|---|
| `Token` | `TCharLit Char` を加える |
| `tokenize` | `'` で始まる字句を `charLiteral` で読む。`b'` は従来どおり先に見る |
| `charLiteral`（新設） | 1.2 の判定。エスケープの読み取りは、`stringLiteral` の中の `escape`（`\u{…}` と、`\x7F` までの検査）を取り出して共用する |
| `TypeOf` | `TChar` を加える |
| `parseType` | `char` を `TChar` にする。これにより `struct char` は `cannot redefine built-in type: char` になる |
| `parseCastRest` | キャスト先に `TChar` を許す |
| `Expr`・`parsePrimary` | `CharLit Char` を加える |

## 3. コンパイラ・コード生成

| 箇所 | 変更 |
|---|---|
| `storageWidth`・`typeName` | `W32`・`char` |
| `isScalar` | char を加える（const に書けるようになる） |
| `inferTyOf` | `CharLit` は `TChar`。`!'a'` は既存の `cannot apply !` のエラー |
| `compileExprTyped` の `CharLit` | `Push コードポイント`。期待型が違えば型エラー |
| `compileExprTyped` の `Cast` | char からは u32 と同じ変換（`castInstrs Unsigned W32`）。char へは u8 からだけで、値が変わらないので命令は無い。被演算子の型が決まらなければ u8 とみなす |
| `isConstExprShape`・`mayHaveEffects` | `CharLit` を定数式に加える・副作用なし |
| `epilogue`（`CodeGen.hs`） | `TChar` の表示（1.4） |

中間命令・VM は変更なし。比較・配列・スライス・構造体・static の配置は、格納幅から決まる既存の処理のまま動く。

## 4. エラーメッセージ

| 状況 | エラー |
|---|---|
| 空の `''` | `empty character literal` |
| `'` の中に2つ以上のコードポイント | `character literal may only contain one codepoint` |
| 同じ行に閉じる `'` が無い | `unterminated character literal` |
| `'''`・改行・タブ・CR をそのまま書く | `character must be escaped in character literal: \'`（`\n`・`\t`・`\r`） |
| `'\x80'`・`'\u{D800}'`・`'\q'` | 文字列リテラルと同じ（`out of range hex escape`・`invalid unicode escape`・`unknown escape sequence: \q`） |
| 整数・`&str` との取り違え | `type mismatch: expected char, found integer literal`・`type mismatch: expected &str, found char` |
| `'a' + 1` | `type mismatch: expected char, found arithmetic expression`（bool の算術と同じ） |
| u8 以外の整数から char へ | `invalid cast: cannot cast u32 to char (only u8 can be cast to char)` |
| bool・ポインタから char へ | `invalid cast: cannot cast bool to char` |
| 整数型・char 以外へのキャスト（`'a' as bool` など） | `invalid cast target: only integer types and char are allowed`（今の文言は u8 が抜けているので、型の列挙をやめる） |

## 5. テスト・移行

- 受け付けていたソースのうち、`struct char` を定義したものだけがエラーになる（ほかの組み込みの型名と同じ。サンプルには無い）。生成コードは変わらない（全サンプルの `.s` を main の版と比べて確かめる）
- 既存のテストのうち、`invalid cast target` の文言を確かめる4件を新しい文言に直す
- 追加するテスト
  - 字句・構文：ASCII・日本語・絵文字・各エスケープ、`'"'`、結合文字と ZWJ の絵文字を含む 4 の表のエラー、型名と変数名の `char`
  - compile：リテラル・キャスト・比較の命令列、static の配置
  - 意味論エラー：4 の表の型エラー・キャスト、extern の宣言、範囲の for
  - 結合
    - 表示：UTF-8 が 1〜4 バイトになる文字と、その境目（U+007F・U+0080・U+07FF・U+0800・U+FFFF・U+10000・U+10FFFF）
    - 比較・キャスト（各整数型へ、u8 から。0xFF を含む）
    - const・static・配列・スライスの for・構造体のフィールド・ポインタ・引数・戻り値・if 式の値・配列どうしの比較
- サンプル `sample/samp073-0.sl`（冒頭の例）を追加する

## 6. ドキュメントの更新

- `docs/language.md`：字句の表、3 の型の表、4.1 の比較と `as`、4.5 のキャスト、main の戻り値の表、定数式に書けるもの、extern の型
- `docs/architecture.md`：型・トークン・AST、字句解析、格納幅、キャスト、main の表示
- `docs/backlog.md`：この課題を実現済みへ移し、7 を追記する
- `docs/README.md`：step の一覧

## 7. スコープ外（将来の課題）

- `s.chars()`（次の step）
- 整数から文字への検査付きの変換（Rust の `char::from_u32`。失敗を表す型が要る）
- 文字の範囲の for（`for c in 'a'..='z'`）
- 文字のメソッド（`c.is_ascii_digit()`・`c.len_utf8()`・`c.to_ascii_uppercase()` など）
- 見た目の1文字（書記素クラスタ）の単位の処理と Unicode 正規化は、大きな表が要り、Rust でも標準ライブラリに無いので、言語の機能としては扱わない
