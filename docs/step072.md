# バイト文字列における設計上の考慮点

任意のバイト列を書けるリテラル `b"..."` を加える（backlog 1.3）。型は Rust と同じ `&[u8; N]`（長さ N の u8 の配列へのポインタ）。

文字列リテラル `"..."` は UTF-8 のテキストで、`\x80` 以上のバイトを自由に並べられない。SJIS の文字列やファイルの先頭の識別子のような、文字とは限らないデータは、これまで `[0x82u8, 0xa0]` のように配列で書くしかなかった。

```
static MAGIC: &[u8] = b"\x89PNG\r\n\x1a\n";

fn starts_with(data: &[u8], prefix: &[u8]) -> bool {
    if data.len() < prefix.len() { return false; }
    for i in 0..prefix.len() { if data[i] != prefix[i] { return false; } }
    true
}

fn main() -> &str {
    let sjis = b"\x82\xa0";                       // &[u8; 2]（SJIS の「あ」）
    let file = b"\x89PNG\r\n\x1a\n\0\0\0\rIHDR";
    if sjis.len() == 2 && starts_with(file, MAGIC) { "png" } else { "unknown" }
}
```

（`//` は説明用。simplang のソースにコメントは書けない）

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| 型 | `&[u8; N]`。N はバイト数。`&[u8]` が要る箇所では、従来の規則でスライスになる |
| 書ける文字 | ASCII の文字。それ以外はエラー（1.1） |
| エスケープ | バイトリテラル `b'a'` と同じ。`\x00`〜`\xFF` のすべてを書ける。`\u{…}` は書けない |
| 改行・行末の `\`・CRLF・CR | 文字列リテラルと同じ（step070） |
| 空の `b""` | エラー（1.2） |
| 置き場所 | 文字列リテラルと同じ `.rodata`。書き込むと実行時に Segmentation fault（step071 1.1 と同じ扱い） |
| static の初期値 | `&[u8; N]` と `&[u8]` の static（とその配列の要素・構造体のフィールド）に書ける（1.3） |
| 使える場所 | 式の位置。import のパスと extern の ABI には書けない |

空の `b""` を除き、Rust と同じ（rustc 1.98.1 で確認した）。

## 1. 考慮点

### 1.1 ASCII 以外の文字をエラーにする

`b"あ"` を、ソースの文字コードである UTF-8 の3バイトとして受け付けることもできるが、エラーにする。

- バイト文字列は文字コードを決めない。`あ` は UTF-8 なら `E3 81 82`、SJIS なら `82 A0` で、書いた見た目からバイト列が決まらない。SJIS のつもりで書いた誤りに気づけない
- 長さが型に出る。1文字に見えて `&[u8; 3]` になると、N を見た目から数えられない
- `b'あ'` はすでにエラー（step043）で、Rust も同じ

UTF-8 のバイト列が欲しければ `"あ".as_bytes()`（step071）、特定のバイト列なら `b"\x82\xa0"` と書く。`\u{…}` を受け付けないのも同じ理由である。

### 1.2 空の `b""`

Rust では `&[u8; 0]` になる。simplang には長さ0の配列型が無い（`[T; 0]` は `array length must be at least 1`、`[]` は `empty array literal is not supported`）。

| 選択肢 | 評価 |
|---|---|
| **エラーにする（採用）** | 長さ0の配列型を認めないという今の規則に合う。後から許しても既存のソースは壊れない |
| `b""` だけ `&[u8; 0]` にする | 型注釈には書けない型の値ができる。`*b""` のコピーや比較など、長さ0を想定していない処理にも届く |
| `b""` だけ `&[u8]` にする | 中身の長さで型の種類が変わる |

空のバイト列は `"".as_bytes()` か `&b"x"[..0]` で得られる。許すときは、長さ0の配列型（backlog 1.4）とまとめて行う。

### 1.3 static の初期値

ポインタ・スライスの static の初期値は、同じソースの static を指す `&X` に限っていた。バイト文字列は名前が無いが、`.rodata` に置く仕組み（`SStr`）が `&str` の static のためにすでにあるので、そのまま使える。

- `static P: &[u8; 3] = b"abc";` は先頭アドレスだけ、`static S: &[u8] = b"abc";` は先頭アドレスと長さ
- `"abc".as_bytes()` は static の初期値に書けない（step071 1.4）ので、バイト列の static はバイト文字列で書く

### 1.4 AST と命令

| 選択肢 | 評価 |
|---|---|
| **AST に `ByteStrLit [Int]` を加え、命令は `PushStr` を使う（採用）** | 値は先頭アドレスの1スロットで、`PushStr バイト列` がちょうどそれに当たる。命令・コード生成は変わらない |
| `&[b'a', …]` へ脱糖する | 一時値のアドレスは取れない（step057）。取れるようにしても、スタックに作ることになり fn から返せない |
| `StrLit` と兼ねる | 型も、持つ値（文字かバイトか）も違う |

型が `&[u8; N]` に決まるので、添字・`len()`・部分スライス・`for`・`*b"abc"` のコピー・`&[u8]` への変換は、配列へのポインタの既存の仕組みのまま動く。指す先はローカル変数の領域ではないので、fn から返したり static に代入したりできる。

同じバイト列のリテラルは、文字列リテラルとも1つにまとめられる（`"abc"` と `b"abc"`）。どちらも書き換えられない領域なので、影響は無い。末尾には文字列リテラルと同じく NUL が付くが、C に NUL 終端の文字列として渡すための書き方は `"...".as_ptr()` なので、バイト文字列では仕様として保証しない。必要なら `\0` を書く。

### 1.5 比較

`b"abc" == p` は、ポインタの比較の既存の規則でアドレスを比べる（Rust は中身を比べる）。中身は `*p == *q` で比べる。ポインタの比較全体の規則なので、この step では変えない。

### 1.6 字句解析

`b"` を、`b'` と同じく識別子より先に見る。`b` の直後に `"` が続く並びは、これまで必ず構文エラーだったので、受け付けていたソースの意味は変わらない。`ab"..."` の `b` は識別子の途中なので、バイト文字列にはならない。

文字列リテラルとは、文字とエスケープの読み方だけが違い、閉じる `"`・改行・行の継続・CR の扱いは同じである。その共通部分を `quotedLiteral` にまとめ、`stringLiteral` と `byteStringLiteral` の両方から使う。

## 2. 変更箇所

| 箇所 | 変更 |
|---|---|
| `Token`・`tokenize`（`Parser.hs`） | `TByteString [Int]` を加える。`quotedLiteral`・`byteStringLiteral` を加え、`stringLiteral` を `quotedLiteral` で書き直す |
| `Expr`・`parsePrimary` | `ByteStrLit [Int]` を加える。空ならエラー |
| `inferTyOf`（`Compiler.hs`） | `&[u8; N]` |
| `compileExprTyped` | `PushStr バイト列`。型が合わなければ型エラー |
| `evalAddrConst`・`evalSliceConst` | `ByteStrLit` を受け付け、先頭アドレスを `SStr バイト列` にする |
| `mayHaveEffects` | 副作用なし |

命令・コード生成は変更なし。

## 3. エラーメッセージ

| 状況 | エラー |
|---|---|
| ASCII 以外の文字 | `non-ASCII character in byte string literal` |
| `\u{…}` など知らないエスケープ | `unknown escape sequence: \u`（`b'…'` と同じ） |
| 閉じる `"` が無い | `unterminated byte string literal` |
| LF を伴わない CR | `bare CR not allowed in byte string literal` |
| 空の `b""` | `empty byte string literal is not supported` |
| 型が合わない | `type mismatch: expected &str, found &[u8; 3]` |

## 4. テスト・移行

- 受け付けていたソースの意味と生成コードは変わらない（全サンプルの `.s` を main の版と比べて確かめる）
- 追加するテスト
  - 字句：エスケープ、`\x80` 以上、改行と行の継続、識別子の末尾の `b`、3 の表のエラー
  - 構文：式の位置、空の `b""`、import・extern の ABI に書けないこと
  - compile：`PushStr` だけになること、スライスへの変換、static の初期値
  - 意味論エラー：型の不一致（let・引数・static）
  - 結合：添字・`len()`・部分スライス・`for`・コピー・配列の比較、関数の引数と戻り値、static（ポインタ・スライス・配列の要素・構造体のフィールド）、NUL と `\xff` を含むバイト列、添字の範囲外
- サンプル `sample/samp072-0.sl`（冒頭の例）を追加する

## 5. ドキュメントの更新

- `docs/language.md`：字句の表、6.2 のバイト文字列の説明、7 の static の初期値
- `docs/architecture.md`：トークン・AST・字句解析・static の初期値の説明
- `docs/backlog.md`：この課題を実現済みへ移す

## 6. スコープ外（将来の課題）

- 空の `b""`（長さ0の配列型とあわせて検討する）
- エスケープを解釈しないバイト文字列（Rust の `br"..."`）
- バイト文字列からの配列の static の初期化（`static A: [u8; 3] = *b"abc";`）
