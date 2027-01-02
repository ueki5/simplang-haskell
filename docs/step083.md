# 値を持たない enum と match における設計上の考慮点

決まった選択肢のどれか1つを表す型 `enum` と、値によって処理を分ける `match` 式を加える（backlog 0 の「文字列の比較・`String`・enum・`Vec<T>`」の6番目）。この step の enum は値（ペイロード）を持たない。値を持つ enum は step084 で加える。

```
enum Light { Red, Yellow, Green }

fn next(l: Light) -> Light {
    match l {
        Light::Red => Light::Green,
        Light::Green => Light::Yellow,
        Light::Yellow => Light::Red,
    }
}

fn wait(l: &Light) -> i64 {
    match l {                                  // &Light は自動で1段だけ参照外しする
        Light::Red => 60,
        Light::Yellow | Light::Green => {
            let base = 5;
            base * (*l as i64)                 // Red は 0、Yellow は 1、Green は 2
        }
    }
}

fn main() -> i64 {
    let lights = [Light::Red, Light::Green];
    let total = 0;
    for l in &lights {
        *l = next(*l);
        total = total + wait(l);
    }
    total                                      // 15
}
```

（`//` は説明用。simplang のソースにコメントは書けない）

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| 定義 | `enum Color { Red, Green, Blue }`。列挙子（variant）は1つ以上で、末尾の `,` を書ける。`pub enum` も可 |
| 値 | `Color::Red`。`Red` だけでは書けない |
| 表現 | 列挙子を見分ける番号（タグ。宣言順に 0 から振る）を、4 バイトのスカラー値として扱う（1.1） |
| 置ける場所 | `bool`・`char` と同じ（変数・引数・戻り値・フィールド・要素・ポインタの先・static・const）。extern の型と main の戻り値には書けない |
| 比較 | `==`・`!=` を使える。大小比較はできない（1.2） |
| 変換 | `c as i64` など、整数への `as` だけ。整数から enum へは変換できない（1.2） |
| `match` の対象 | enum と、enum への1段のポインタ。整数・`bool`・`char`・文字列は後の step（1.3） |
| パターン | `Color::Red`、`_`、`A \| B`。変数の束縛・ガードは入れない（1.3） |
| 網羅性 | 足りない列挙子があればエラー（1.4） |
| 到達しないパターン | エラー（Rust は警告。1.4） |
| 実装 | `match` を、隠し変数と if へ置き換えてコンパイルする（1.5） |

## 1. 考慮点

### 1.1 enum の表現

列挙子を見分ける番号を**タグ**と呼ぶ。宣言順に 0 から振り、メモリにもこの値をそのまま置く。タグは enum の定義ごとに振るので、別の enum とは重なる（`Light::Red` も `Color::Red` も 0）。どの enum の値かは、コンパイル時に型で区別する。

| 選択肢 | 評価 |
|---|---|
| **4 バイトのスカラー（採用）** | `bool`・`char` と同じ大きさなので、読み書き・引数・戻り値・比較の既存の命令をそのまま使える。C（gcc）の enum の大きさとも一致し、`&Point` で C に渡す構造体のフィールドにも使える |
| 1 バイト | Rust の既定と同じで配列が小さくなる。`u8` の経路を使えば作れるが、利点は大きさだけ |
| はじめからメモリ上で扱う型にする | step084 の値を持つ enum と扱いが揃うが、値を持たない enum まで遅くなり、変更も大きい |

step084 の値を持つ enum は、先頭に同じ 4 バイトのタグを置き、後ろに値を並べる、メモリ上で扱う型にする見込み。値を持たない enum は、その後もスカラーのままとする。

### 1.2 比較と変換

- Rust では `==` に `#[derive(PartialEq)]` が要る。simplang に `derive` は無く、構造体も「`Copy` を付けた Rust の構造体」と同じ扱いにしているので、enum も `Copy` と `PartialEq` を付けたものとみなす。`[Color; N]` の比較も、整数の配列と同じくできる
- 大小比較はエラーにする（宣言順に意味があるとは限らない。必要なら `as` で整数にして比べる）
- `as` の変換先は整数型すべて（Rust と同じ）。逆向きは、対応する列挙子の無い値を作れてしまい、1.4 の網羅性の前提が崩れるので書けない
- extern の戻り値に enum を書けないのも同じ理由。仮引数にも書けないことにし、`c as i32` で渡す
- タグの値の指定（`Red = 10`）は入れない。1.5 の仕組みの変更は要らないので、必要になったら加える

### 1.3 `match` の対象とパターンの範囲

| 対象 | この step | 理由 |
|---|---|---|
| enum・`&enum` | 入れる | 主題 |
| 整数・`bool`・`char`・`&str` | 見送る | リテラルのパターンと、型ごとの網羅性の規則（`bool` は2値、整数は範囲）が要り、enum とは別の論点になる。当面は if で書ける |

- **`&enum` の自動の参照外し**：`for c in &colors { match c { ... } }` を書けるようにする。Rust でも書ける。`s.x` と同じく1段だけで、`&&Color` はエラー
- **`A | B`**：同じ処理を列挙子ごとに繰り返し書かずに済むので入れる
- **`_`**：パターンの中だけで使える。`let _ = e;`・`for _ in` は従来どおり書けない
- **変数の束縛**：`match c { Red => 1, Blue => 2 }` の `Red` は、Rust では「何にでも一致する変数」になり、間違いのもとになる。束縛が要るのは値を取り出す step084 からなので、この step では裸の名前をエラーにし、書き方を示す：`expected pattern (Enum::Variant or _), got: Red`
- **ガード**（`Color::Red if x > 0 =>`）：腕の中の if で書けるので見送る

### 1.4 網羅性と到達しないパターン

腕を上から順に見て、残っている列挙子の集合から、パターンに書かれたものを除いていく。

| 状態 | エラー |
|---|---|
| 最後まで残った列挙子がある | `non-exhaustive patterns: Color::Green, Color::Blue not covered` |
| 既に除かれた列挙子を書いた、`_` の後に腕がある、残りが無いのに `_` を書いた | `unreachable pattern: Color::Red` |
| 対象と違う enum の列挙子を書いた | `type mismatch: expected Color, found Light` |
| 無い列挙子を書いた（式でも同じ） | `no variant named Purple for enum Color` |

到達しないパターンは、Rust では警告になる。simplang には警告の仕組みが無く、黙って通すと書き間違いを見逃すので、エラーにする（設計の規約「誤りはできるだけコンパイル時に検出する」）。

### 1.5 `match` のコンパイル

| 選択肢 | 評価 |
|---|---|
| **隠し変数と if への置き換え（採用）** | 値を返す if で使っている仕組み（期待型の伝播・配列や `String` を返す分岐・解放・抜け道の検査）がそのまま働く |
| 専用のコンパイル処理 | 式の種類を見分ける箇所（型推論・複製と移動・参照の検査など）のすべてに、if と同じ内容の処理を書くことになる |
| ジャンプ表 | 列挙子が多いときに速いが、間接ジャンプの命令が要る。後から最適化として加えられる |

```
match e { A => x, B | C => y, D => z }
// 次と同じ（$m はソースに書けない名前）
{ let $m = e; if $m == A { x } else if $m == B || $m == C { y } else { z } }
```

- 対象 e は1回だけ評価する。1.4 の検査を通れば必ずどれかに一致するので、最後の腕は比べない
- 網羅性の検査には e の型が要るので、置き換えはパーサではなくコンパイラで行う。型推論とコード生成の両方が、同じ関数 `lowerMatch` を通る
- 対象が `&Color` なら、`let $m = *e;` とする
- step084 では、値の取り出しを腕の先頭の `let` として加えられる見込み。ただし、対象を隠し変数に写すと、中身が `String` のときに `match` のたびに複製が起きる。値を持つ enum では、対象が変数などの場所なら、写さずに元の場所を指す形にする必要がある（step084 で設計する）

### 1.6 腕の書き方

- 腕は `パターン => 式`。複数の腕は `,` で区切り、最後の `,` は省略できる。式が `{`・`if`・`while`・`for`・`match` で始まるときは、途中の `,` も省略できる（Rust と同じ）
- 代入・`return`・`break`・`continue` は、simplang では式でなく文なので、`Color::Red => { x = 1; }` のように `{ }` で囲む。Rust の `=> return 1,` は書けない
- `{ return 1; }` の型は発散型 `!`（step082）なので、ほかの腕が値を返す `match` にも書ける
- 対象の式は if の条件式と同じ扱いで、括弧の外に構造体リテラルを書けない
- 文の位置の `match` は、if と同じ規則（`;` を省略でき、値は `()`）に従う

### 1.7 名前と公開範囲

- enum は構造体と同じ型の名前空間に置く。同名の構造体・enum があればエラー。fn・変数とは同名でもよい
- `pub enum` は import したソースから使える。列挙子は enum と同じ公開範囲になる（Rust と同じ）
- pub の fn・static・フィールドの型に、非公開の enum は書けない（`private enum in public interface: Secret (f)`）
- ほかのソースの enum は、構造体と同じく `geom::Color` と表示し、別々のソースの同名の enum は別の型になる

## 2. 構文・AST

```
item        ::= 'pub'? (fn-decl | const-decl | static-decl | struct-decl | enum-decl) | extern-block
enum-decl   ::= 'enum' IDENT '{' IDENT (',' IDENT)* ','? '}'
primary     ::= ... | IDENT '::' IDENT
match-expr  ::= 'match' cond '{' (arm (',' arm)* ','?)? '}'      -- with-block の式の後の ',' は省略できる
arm         ::= pattern ('|' pattern)* '=>' expr
pattern     ::= IDENT '::' IDENT | '_'
```

- 字句：キーワード `enum`・`match`、記号 `=>`・`_` を加える。`enum`・`match` は変数名などに使えなくなる（既存のサンプルとテストでは使っていない）
- `data EnumDecl = EnumDecl Visibility String [String]` と `progEnums`
- `Expr` に `PathVar String String`（`Color::Red`）と `Match Expr [([Pattern], Body)]` を加える。腕が `{ }` でなければ `([], 式)` とする
- `data Pattern = PVariant String String | PWild`

## 3. コンパイラ・コード生成

| 箇所 | 変更 |
|---|---|
| `TypeOf` | `TEnum String [String]`（名前と列挙子）を加える。パース時は構造体と区別できないので `TStruct` のままとし、型の解決（`resolveKnownType`）で `TEnum` にする |
| `structScope`・`Imports`・`Decls`・Driver | 型の名前の対応表（構造体名 → 名前）を、構造体・enum の名前 → 解決済みの型、に改める。列挙子は型が持つので、enum だけの表は要らない |
| `storageWidth`・`isScalar`・比較・`as` | `TEnum` を加える。`as` は `char` と同じく `u32` の表現から変換する |
| 定数式 | 列挙子を `Color::Red` という名前の const として表に加え、タグの値として評価する（const・static の初期値・`as` を使った配列の長さ） |
| `lowerMatch` | 1.4 の検査と 1.5 の置き換え |
| `compileExprTyped`・`inferTyOf`・`compileUnitExpr`・`compileAggregateMoving`・`isBlockOrIf`・`mayExit` など、if を見分ける箇所 | `Match` を `lowerMatch` に通す |

中間命令と `CodeGen.hs` の命令の変換は変更なし。

## 4. テスト・移行

- enum と `match` を使わないソースの生成コードは変わらない。サンプルの `.s` を main の版と比べて確かめる
- parse：定義、`Color::Red`、腕の `,` の有無、`|`、文の位置の `match`、誤った構文
- compile・型推論：対象を1回だけ評価すること、最後の腕を比べないこと
- 意味論エラー：1.2〜1.4・1.7 の各エラー、腕の型の不一致、`&&Color`、extern・main の型、重複した列挙子・型名
- 結合テスト：冒頭の例、入れ子の `match`、ループの中の `break`・`return`、配列・構造体・`String` を返す `match`（Valgrind で誤りと漏れが 0 件）、フィールド・要素・static・const、`pub enum` と別々のソースの同名の enum
- サンプル `sample/samp083-0.sl`（冒頭の例）を追加する

## 5. ドキュメントの更新

- `docs/language.md`：1（プログラムの構成）・2（字句）・3（型）・4.1・4.5・4.7（`match`）・7・8・9、enum の節を 6 に追加
- `docs/architecture.md`：型・AST・`lowerMatch`
- `docs/backlog.md`：0 の順序の 6 を実現済みにし、6 を追記する
- `docs/README.md`：step の一覧

## 6. スコープ外（将来の課題）

- 値を持つ enum と、`match` での取り出し（step084）
- 整数・`bool`・`char`・`&str` を対象とする `match`（リテラル・範囲のパターン。1.3）
- ガードと、対象全体の変数への束縛（1.3）
- タグの値の指定（`Red = 10`。1.2）
- 整数から enum への検査付きの変換（`Option<T>` が要る）
- 列挙子の取り込み（Rust の `use Color::*;`）
- ジャンプ表による最適化（1.5）
