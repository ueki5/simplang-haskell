# 構造体の定義・フィールドの読み書き・コピーにおける設計上の考慮点

**名前の付いたフィールドを持つ型（構造体）を定義できるようにする**。構造体の対応は3つに分けて行い（backlog「対応の順序」）、この step では定義・リテラル・フィールドの読み書き・コピーまでを扱う。関数へは `&Point` で渡す（値渡し・値返しは構造体②、static と `pub struct` は構造体③）。

```
struct Point { x: i64, y: i64 }

struct Rect {
    min: Point,          // 構造体を入れ子にできる
    max: Point,
    tag: u8,
}

fn area(r: &Rect) -> i64 { (r.max.x - r.min.x) * (r.max.y - r.min.y) }
fn shift(p: &Point, d: i64) { p.x = p.x + d; }

fn main() -> i64 {
    let a = Point { x: 1, y: 2 };
    let r = Rect { min: a, max: Point { x: 4, y: 6 }, tag: b'R' };   // a は写される
    r.max.x = 5;
    shift(&r.min, 1);                // r.min.x は 2。a.x は 1 のまま
    let rs = [r, r];                 // 構造体の配列
    rs[1].min = rs[0].max;           // フィールドのコピー
    area(&rs[0]) * 10 + area(&rs[1]) + a.x   // 12 * 10 + 0 + 1 = 121
}
```

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| 定義 | トップレベルの `struct 名前 { フィールド: 型, ... }`。宣言順によらず参照できる。末尾の `,` を書ける。フィールドは1つ以上 |
| フィールドの型 | 整数・bool・`()`・ポインタ・配列・構造体。スライス・`&str` は書けない（2スロットの値の間接読み書きが要る） |
| メモリの配置 | 宣言順に、C と同じ規則でパディングを入れて並べる（1.2） |
| リテラル | `Point { x: 1, y: 2 }`。すべてのフィールドを1回ずつ書く（順序は自由。書いた順に評価する）。`Point { x, y }` は `Point { x: x, y: y }` と同じ |
| フィールドの参照 | `s.x`（s は構造体がある場所：変数・`*p`・`a[i]`・`s.f`）と、`p.x`（p は `&Point` 型の任意の式。自動で参照外しする） |
| 代入・コピー | `s.x = e;`、`s = t;`、`*p = e;`、`a[i] = e;`、`s.f = e;`。常に写す（1.3） |
| 使える型 | `Point`・`&Point`・`[Point; N]`・`&[Point]`・`&[Point; N]` と、その組み合わせ |
| 比較 | `==`・`!=` は書けない（Rust で `#[derive(PartialEq)]` を付けない構造体と同じ）。構造体を要素に持つ配列も同じ |
| 名前空間 | 構造体名は型の名前空間に置き、fn・変数の名前とは衝突しない（Rust と同じ） |
| この step で書けないもの | 値渡し・値返し、static・const、`pub struct`、`pub` の fn のシグネチャでの使用（1.6） |

## 1. 考慮点

### 1.1 型の表現

型に、構造体の名前だけを持つ `TStruct String` を足し、フィールドの一覧と配置は別の表（`Structs`）で引く。

| 選択肢 | 評価 |
|---|---|
| 型の中にフィールドの一覧を埋め込む | 表を引かずに済むが、`struct Node { next: &Node }` のような自分を指すポインタを持つ型が無限に大きくなり、等値比較・表示ができない |
| **名前だけを持ち、表で引く（採用）** | 型が有限で、名前の一致で比べられる。大きさを求める関数（`stackBytes`・`leaves`）に表を渡す必要がある |

表は fn のシグネチャの表（`FnSigs`）と同じく、コンパイル中は変わらず、ほぼ同じ箇所で使う。引数を増やさないよう、2つを `Decls` にまとめて渡す。

### 1.2 メモリの配置

| 選択肢 | 評価 |
|---|---|
| 隙間なく並べる | 小さいが、フィールドが揃わない位置に置かれる。C の構造体と配置が合わない |
| 並べ替えて隙間を減らす（Rust の既定） | Rust は順序を保証しない。規則が複雑で、`.s` を読むときに分かりにくい |
| **宣言順に、アラインメントに揃えて並べる（採用）** | C の規則（Rust の `#[repr(C)]`）。規則が単純で、将来 C の関数と構造体を受け渡すときの土台になる |

- アラインメントは、スカラー・ポインタは格納サイズ（u8 は 1、i32・u32・bool・`()` は 4、それ以外は 8）、配列は要素と同じ、構造体はフィールドの最大値
- フィールドは、直前のフィールドの終わりをアラインメントに切り上げた位置に置く。全体の大きさは、構造体のアラインメントの倍数に切り上げる（配列に並べても各要素が揃う）
- 上の例の `Rect` は、min が 0、max が 16、tag が 32 で、大きさは 40 バイト
- bool は simplang では 4 バイトなので、bool を含む構造体の配置は C の `_Bool` とは一致しない（C との受け渡しを扱うときに検討する）
- ローカル変数そのものの位置は、従来どおり揃えずに詰める（x86-64 は揃っていないアドレスも読み書きできる）

### 1.3 コピー（Rust との違い）

Rust では、`#[derive(Clone, Copy)]` を付けない構造体の `let b = a;` は**ムーブ**で、以後 a を使うとエラーになる。simplang には所有権の仕組みが無く、解放が必要な値も無いので、構造体は常にコピーとする（Rust で `Copy` を付けた構造体と同じ動き）。所有権を持つ型（`Box<T>` など）を入れるときに見直す。

コピーは step052 の `leaves`（末端の（オフセット, 型）の並び）の単位で行う。`leaves` を構造体に広げれば、配列のコピーの仕組みがそのまま働く。パディングは末端に含まれないので写さない。

### 1.4 条件式の中のリテラル

`if p == Point { ... }` のように、if・while の条件式に `名前 {` が現れると、リテラルの始まりか本体の始まりかを区別できない（`if x { y }` は `x { y }` というリテラルとも読める）。

Rust と同じく、**条件式には括弧の外に構造体リテラルを書けない**とする。括弧 `( )`・添字 `[ ]`・実引数・ブロックの中では書ける。式のパーサに「リテラルを許すか」の引数を足し、条件式では許さず、括弧などの中に入ったら許すに戻す。

条件式で `名前 { 名前 :` と続いたときは、リテラルの書き誤りと分かるので、専用のエラーで括弧を促す。

条件式の外では、`名前 {` は従来必ず構文エラーだったので、既存のソースの意味は変わらない。

### 1.5 場所の式

step052 で「配列がある場所」に広げた仕組みに、フィールドを足す。`s.x` のアドレスは、s のアドレスにフィールドのオフセットを足したものになる。`addressOf` が再帰するので、`rs[i].min.x`・`p.items[j]`・`s.pos.x` のような組み合わせは、個別の対応なしに動く。

- `p.x`（p が `&Point`）は、p の値を構造体のアドレスとする。自動の参照外しは、添字（`p[i]`）・`p.len()` と同じく1段だけ。`&&Point` は `(*pp).x` と書く
- アドレスを持たない構造体の値（リテラル・ブロック・if）への直接の参照（`Point { x: 1, y: 2 }.x`）は、`f()[0]` と同じくエラー（backlog「配列の値への直接の添字」）
- `s.x` がローカルの構造体のフィールドなら、`&s.x` を返す・static に入れる形をダングリングの簡易検査で検出する
- 優先順位は添字・メソッド呼び出しと同じ（`&s.x` は `&(s.x)`、`*s.p` は `*(s.p)`、`-s.x` は `-(s.x)`）。`.名前` の直後が `(` ならメソッド呼び出し、そうでなければフィールド

### 1.6 この step でエラーにするもの

- **値渡し・値返し**：シグネチャに構造体・構造体を要素に持つ配列を値で書くとエラー。構造体②で対応する
- **static・const**：static の初期値（`StaticData`）は、すべての値が同じ幅であることを前提にしている。構造体③で対応する
- **`pub struct` と、`pub` の fn のシグネチャでの使用**：構造体は、この step では定義したソースの中だけで使える。型を名前だけで区別するので、`pub fn f(p: &Point)` を別のソースから呼べると、呼び出し側にある同名の別の `Point` と取り違える。extern の `pub` の宣言も同じ。構造体③で、ソースをまたぐ名前の扱いと合わせて対応する
- **自分自身を値として含む型**（`struct A { a: A }`、A → B → A の循環、配列を経由するもの）：大きさが決まらない。`&A` のようにポインタを経由すれば書ける

## 2. 構文・AST

```
item        ::= ... | struct-decl
struct-decl ::= 'struct' IDENT '{' field (',' field)* ','? '}'
field       ::= IDENT ':' type
type        ::= ... | IDENT                      （組み込みの型名でなければ構造体名）
postfix     ::= primary ('[' expr ']' | '.' IDENT '(' args ')' | '.' IDENT)*
primary     ::= ... | IDENT '{' init (',' init)* ','? '}'   （条件式の括弧の外では不可）
init        ::= IDENT ':' expr | IDENT
```

- `struct` を予約語にする
- `Expr` に `StructLit String [(String, Expr)]` と `Field Expr String` を足す。`Point { x }` は `x: Var "x"` に脱糖する
- `TypeOf` に `TStruct String` を足す。`Program` に構造体の定義の列 `progStructs` を足す
- 未知の型名のエラー（`unsupported type: foo`）は、構造体の表を引く compile 側で出す

## 3. コンパイラ・コード生成

| 箇所 | 変更 |
|---|---|
| `buildStructs`（新規） | 定義から構造体の表（フィールドの名前・オフセット・型、全体の大きさ、アラインメント）を作る。配列の長さは同じソースの const で解決する。重複・循環・使えない型を検査する |
| `Decls`（新規） | `FnSigs` と構造体の表をまとめる。型推論・コンパイルの関数に渡していた `FnSigs` を置き換える |
| `stackBytes`・`leaves` | 構造体の表を受け取り、構造体に対応する |
| `resolveType` | 構造体名が表にあるかを検査する |
| `addressOf`・`placeType`・`inferTyOf` | `Field` を足す |
| `compileExprTyped` | `Field`（末端の値の読み出し）を足す |
| `compileArrayInto` ほか、値を書き込み先へ直接作る関数 | 配列だけでなく構造体も扱う（要素・フィールドの書き込みは `writeValue` で共用する）。`TArray` で分けていた箇所は「メモリ上で扱う型か」（`isAggregate`：配列・構造体）で分け、関数名も `compileAggregate…` に改める |
| `compileStructLit`（新規） | フィールドを書いた順に、書き込み先＋オフセットへ書き込む。`compileArrayLit` と同じ形 |
| `compileCompare` | 構造体（を含む配列）をエラーにする |
| `arrayRoot`・`isLocalRef`・`mayHaveEffects` | `Field` をたどる |
| `buildFnSigs`・`buildGlobals`・`compile` | 1.6 のエラー |

CodeGen・VM の命令は増やさない。

## 4. エラーメッセージ

| 状況 | エラー |
|---|---|
| 未定義の型名 | `unsupported type: Foo`（従来と同じ） |
| 構造体名・フィールド名の重複 | `struct already declared: Point` / `field already declared: x (Point)` |
| フィールドが無い | `empty struct is not supported: E` |
| 自分自身を含む | `recursive struct has infinite size: A` |
| スライス・`&str` のフィールド | `struct field of type &str is not supported: name (Person)` |
| リテラルのフィールドの不足・重複・未知 | `missing field in Point: y` / `field specified more than once: x (Point)` / `no field named z in Point` |
| フィールドの参照 | `no field named z in Point` / `no field named x for type i64` |
| 条件式の中のリテラル | `struct literal is not allowed in condition (surround it with parentheses)` |
| アドレスを持たない構造体の値への参照 | `cannot access field of a temporary struct value: x` |
| リテラルの構造体が未定義 | `undeclared struct: Foo` |
| 組み込みの型名の定義 | `cannot redefine built-in type: i64` |
| 比較 | `cannot compare structs` |
| 値渡し・値返し | `struct type is not allowed in function signature (pass &Point instead)` |
| static・const | `invalid type for static: S` / `invalid type for constant: C`（従来と同じ） |
| `pub struct` | `pub struct is not supported` |
| `pub` の fn のシグネチャ | `struct type is not allowed in pub function signature: Point (f)` |

## 5. テスト・移行

- `struct` という名前の変数・fn・フィールドは使えなくなる。それ以外の既存のソースの意味と生成コードは変わらない（全サンプルの `.s` を main の版と比べて確かめる）
- 未知の型名のエラーを parse で期待している既存のテストは、compile での検査に移す
- parse・compile・意味論エラー・結合テストを追加する。結合テストには、幅の混在とパディング、入れ子、構造体の配列とスライス、配列のフィールド、自分を指すポインタ（連結リスト）、ブロック・if が返す構造体、評価順を含める
- サンプル `sample/samp053-0.sl` を追加する

## 6. スコープ外（将来の課題）

- 値渡し・値返し（構造体②）、static・`pub struct`（構造体③）
- 比較（`#[derive(PartialEq)]` に当たる仕組み）、メソッド（`impl`）、ジェネリクス
- スライス・`&str` のフィールド（2スロットの値の間接読み書き）
- 構造体の値への直接のフィールドの参照（`Point { x: 1, y: 2 }.x`）
- 何も指さないポインタ（`Option<&T>` に当たる仕組み）。`struct Node { next: &Node }` の終端は、`extern "C"` の `malloc` などで番兵を用意する
- タプル構造体 `struct P(i64, i64);`・空の構造体・更新構文 `Point { x: 1, ..p }`
