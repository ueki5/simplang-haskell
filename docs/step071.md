# 文字列のバイトの取り出しと文字の境界の判定における設計上の考慮点

`&str` に2つのメソッドを加える（backlog 1.3）。

- **`s.as_bytes()`**：文字列のバイト列を指すスライス `&[u8]` を返す
- **`s.is_char_boundary(i)`**：バイト位置 i が文字の境界かどうか（bool）を返す

これまでは文字列の中身を調べる手段が無く、step062 の部分文字列も、切ってよい位置かを事前に確かめられなかった。

```
fn count_chars(s: &str) -> i64 {
    let n = 0;
    for b in s.as_bytes() { if *b & 0xc0 != 0x80 { n = n + 1; } }   // 継続バイトを数えない
    n
}

fn truncate(s: &str, max: usize) -> &str {
    if max >= s.len() { return s; }
    let i = max;
    while !s.is_char_boundary(i) { i = i - 1; }
    &s[..i]
}

fn main() -> &str {
    let s = "こんにちは、abc";
    if count_chars(s) == 9 && s.as_bytes()[18] == b'a' { truncate(s, 10) } else { "?" }   // "こんに"
}
```

（`//` は説明用。simplang のソースにコメントは書けない）

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| `as_bytes()` の型 | `&[u8]`。写しは作らず、元の文字列と同じ領域を指す。長さは `s.len()` と同じ |
| `as_bytes()` を通した書き込み | 型検査では防がない。実行時に Segmentation fault になることを仕様に書く（1.1） |
| `is_char_boundary(i)` の型 | 引数は `usize`、戻り値は `bool` |
| `is_char_boundary` の範囲外 | i が長さより大きければ false。実行時エラーにしない |
| 0 と長さ | どちらも true（空文字列の 0 も） |
| 受け手 | `&str` と、`&str` へのポインタ `&&str`（1段だけ自動で参照外しする。`len()`・`as_ptr()` と同じ） |
| static の初期値・定数式 | 書けない（1.4） |

書き込みと定数式の扱いを除き、Rust と同じ。

## 1. 考慮点

### 1.1 読み取り専用の領域への書き込み

文字列リテラルは `.rodata` に置くので、書き込むと Segmentation fault になる。simplang には `&` と `&mut` の区別が無く、`&[u8]` を返すと `s.as_bytes()[0] = 65;` が型検査を通る。

| 選択肢 | 評価 |
|---|---|
| **許し、注意を仕様に書く（採用）** | `as_ptr()`（step044）と同じ扱い。根本の解決は `&` と `&mut` の区別（backlog 1.3）で、それを入れるときに `as_ptr()` とまとめて解消する |
| `s.as_bytes()[0] = v` の形だけをコンパイルエラーにする | `let b = s.as_bytes(); b[0] = v;` や、関数に渡した先での書き込みは防げない。防げるように見えるほうが紛らわしい |
| 書き込める領域（`.data`）にリテラルを置く | 同じ内容のリテラルは1つにまとめているので、1か所の書き換えが他の文字列に及ぶ。UTF-8 として正しくない `&str` も作れてしまう |
| `&` と `&mut` の区別を先に入れる | 言語全体に及ぶ変更で、既存のソースの多くに影響する |

`as_ptr()` で書けるのは先頭の1バイトだけだったが、`as_bytes()` ではどの位置にも書ける。それでも、書き込めば必ず異常終了し、黙って別のデータを壊すことは無い（今の `&str` はすべてリテラルの中を指すため）。

### 1.2 `as_bytes()` の実装

`&str` と `&[u8]` は、どちらも先頭アドレスと長さの2スロットで、長さの単位も同じ（バイト）である。受け手を評価した2スロットをそのまま結果とし、命令は増やさない。

結果は普通のスライスなので、添字・部分スライス・`for`・`len()`・関数の引数は、既存の仕組みのまま動く（スライスを返す関数の戻り値で確かめた）。添字の範囲外も、従来どおり実行時に検出する。

指す先はローカル変数の領域ではないので、fn から返したり static に代入したりできる。

`&str` から `&[u8]` への暗黙の変換は、Rust と同じく行わない。逆向き（`&[u8]` から `&str`）は UTF-8 として正しいかの検査と失敗を表す型が要るので、扱わない。

### 1.3 `is_char_boundary` の実装

判定は step062 1.1 と同じで、範囲外の場合だけを加える。

1. i が長さと等しければ true
2. i が長さより大きければ false（バイトは読まない）
3. それ以外は、i のバイトが継続バイト（`0b10xxxxxx`）でなければ true

| 選択肢 | 評価 |
|---|---|
| **命令 `IStrBoundary` を加える（採用）** | 先頭アドレス・長さ・位置の3スロットを取り、bool を1つ積む。受け手と引数は1回ずつ評価すればよい |
| 既存の命令の組み合わせに展開する | 受け手と位置を2回以上使うので、一時変数の領域と分岐が要る |
| `ISliceRange` の境界検査を使う | 違反すると終了する作りなので、値を返す用途には合わない |

評価順は、受け手 → 引数。

### 1.4 static の初期値・定数式

Rust では `static B: &[u8] = "abc".as_bytes();` と書ける（`const fn` のため）。simplang では `"abc".len()` も初期値に書けない（`initializer of B is not a constant expression`）ので、これに揃える。バイト列の static は、`[u8; N]` の配列か、次に入れるバイト文字列で書く。

### 1.5 `s.bytes()` は入れない

Rust の `s.bytes()` は u8 の値を順に取り出すイテレータで、`for b in s.bytes()` の b は `u8` になる。simplang では `for b in s.as_bytes()` と `*b` で同じことが書けるので、入れない。

## 2. 変更箇所

| 箇所 | 変更 |
|---|---|
| `methodRecvType`（`Compiler.hs`） | `&str`（と `&&str`）の `as_bytes`・`is_char_boundary` を受け付け、引数の個数を検査する |
| `methodResultType` | `as_bytes` は `&[u8]`、`is_char_boundary` は `bool` |
| `compileExprTyped` の `MethodCall` | `as_bytes` は受け手の2スロットをそのまま返す。`is_char_boundary` は受け手・引数・`IStrBoundary` の順 |
| `inferType` の `MethodCall` | 変更なし（引数の型は、`compileExprTyped` が `usize` を期待して検査する） |
| `Instr`・`CodeGen.hs` | `IStrBoundary` を加える。継続バイトの判定は、`ISliceRange` と同じ比較（`cmpb $-64`）を使う |

字句・構文・AST は変更なし（メソッド呼び出しは引数を取れる）。

## 3. エラーメッセージ

| 状況 | エラー |
|---|---|
| 引数の個数 | `wrong number of arguments for as_bytes: expected 0, found 1`・`wrong number of arguments for is_char_boundary: expected 1, found 0` |
| 引数の型 | `type mismatch: expected usize, found i64` |
| `&str` 以外の受け手 | 従来どおり `no method named as_bytes for type &[i64]` |
| `&str` をそのまま `&[u8]` として渡す | 従来どおり `type mismatch: expected &[u8], found &str` |

## 4. テスト・移行

- 受け付けていたソースの意味と生成コードは変わらない（全サンプルの `.s` を main の版と比べて確かめる）
- 追加するテスト
  - compile：`as_bytes()` が命令を増やさないこと、`is_char_boundary` の命令列
  - 意味論エラー：3 の表、static の初期値
  - 結合
    - `as_bytes()`：添字・部分スライス・`for`・`len()`・引数・戻り値・static への代入、添字の範囲外
    - `is_char_boundary`：1〜4バイトの文字のすべての位置、0・長さ・長さより大きい値（usize の最大値を含む）、空文字列、部分文字列（元のリテラルでは続きがある位置）
    - 受け手：変数・リテラル・static・`&&str`・`names[i]`・`s.x`・関数の戻り値。1回だけ評価すること
- サンプル `sample/samp071-0.sl`（冒頭の例）を追加する

## 5. ドキュメントの更新

- `docs/language.md`：6.2 に2つのメソッドと、書き込みの注意を加える。4.7 のメソッドの説明を改める
- `docs/architecture.md`：命令の一覧と `&str` のメソッドの説明
- `docs/backlog.md`：この課題を実現済みへ移す。「`&` と `&mut` の区別」に `as_bytes()` を加える

## 6. スコープ外（将来の課題）

- `&[u8]` から `&str` への変換（Rust の `str::from_utf8`。失敗を表す型が要る）
- 定数式でのメソッド呼び出し（`"abc".len()`・`"abc".as_bytes()`）
- スライス・配列の `as_ptr()`（`s.as_bytes().as_ptr()`。先頭の要素のアドレスは `&b[0]` で得られる）
