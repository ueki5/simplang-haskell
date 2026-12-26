# ソースをまたぐ構造体（pub struct）における設計上の考慮点

**構造体に `pub` を付けて、import したソースから使えるようにする**。これまで構造体は定義したソースの中だけで使え、`pub struct` と、pub の fn・extern・static の型での構造体の使用はエラーだった（step053 1.6、step055 1.7）。構造体③の残りで、これで構造体の対応（①〜③）が揃う。

```
// lib/geom.sl
pub struct Point { pub x: i64, pub y: i64 }
pub struct Counter { n: i64, pub step: i64 }      // n は geom.sl の中だけで使える

pub fn add(a: Point, b: Point) -> Point { Point { x: a.x + b.x, y: a.y + b.y } }
pub fn counter(step: i64) -> Counter { Counter { n: 0, step } }
pub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }
```

```
// main.sl
import "lib/geom.sl";

struct Rect { min: Point, max: Point }             // import した構造体をフィールドにできる
static ORIGIN: Point = Point { x: 1, y: 2 };

fn main() -> i64 {
    let r = Rect { min: ORIGIN, max: add(ORIGIN, Point { x: 10, y: 20 }) };
    let c = counter(5);
    next(&c);                                      // 5
    c.step = 7;
    r.max.x * 100 + r.max.y + next(&c)             // 1100 + 22 + 12 = 1134
}
```

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| 構文 | `'pub'? 'struct' 名前 '{' 'pub'? フィールド: 型, ... '}'` |
| 使える範囲 | **直接** import したソースの `pub struct` を、自分のソースの構造体と同じように使える（型・リテラル・フィールド・static）。非公開の構造体の名前は見えない（`unsupported type: P`） |
| フィールドの公開範囲 | Rust と同じく既定は非公開で、フィールドごとに `pub` を付ける。非公開のフィールドは、定義したソースの外では読み書きもリテラルでの指定もできない（1.2） |
| 公開する定義の型 | pub の fn・extern・static のシグネチャと、`pub struct` の pub のフィールドの型には、公開されている構造体だけを書ける（1.3） |
| 構造体の区別 | 定義したソースのモジュール名と名前の組で区別する。別のソースの同名の構造体は、別の型になる（1.1） |
| 名前の衝突 | 自分のソースの構造体と import した `pub struct`、import 先どうしの `pub struct` が同名ならエラー（fn・static と同じ規則） |
| 再エクスポート | 無い。名前を書くには、定義したソースを直接 import する。名前を書かなければ、直接 import していないソースの構造体の値も使える（1.4） |

## 1. 考慮点

### 1.1 構造体の区別

現在の型 `TStruct String` は名前だけを持つので、a.sl の `Point` と b.sl の `Point` を区別できない。

| 選択肢 | 評価 |
|---|---|
| 名前だけで区別し、プログラム全体で構造体名の重複を禁じる | 変更は小さいが、非公開の構造体まで他のソースと名前が衝突する。`pub` を付けない定義は外に影響しないという step030 の規則に反する |
| フィールドの並びが同じなら同じ型とみなす | Rust と異なる。意味の違う型（`Point` と `Size`）を取り違える |
| **モジュール名と名前の組で区別する（採用）** | Rust と同じく、定義ごとに別の型になる。モジュール名はシンボル名（step039）で既に使っている |

コンパイル中のソースから見た構造体の名前を、次のように決める。

- 自分のソースの構造体は `Point`、ほかのソースの構造体は `geom::Point` とする（`TStruct "geom::Point"`）。`::` は識別子に使えないので、混ざらない
- ソースに書かれた名前からこの名前への対応表（自分の構造体と、直接 import した `pub struct`）を作り、型を解決するとき（`resolveKnownType`）と構造体リテラルで引く。それより後の処理は、これまでどおり名前の一致で型を比べる
- エラーメッセージにもこの名前が出る（`type mismatch: expected Point, found geom::Point`）。ソースに `geom::Point` と書けるようになるわけではない

同名のソース（`x/a.sl` と `y/a.sl`）は、一括処理では中間ファイル名の衝突で既にエラーになる。`-c` では両方の構造体が見えることがあるので、同じ名前になる構造体があればエラーにする。

### 1.2 フィールドの公開範囲

| 選択肢 | 評価 |
|---|---|
| `pub struct` ならすべてのフィールドを公開する | 書く量が少なく、検査も要らない。内部の状態を隠せず、後から Rust に合わせると既存のソースが壊れる |
| **フィールドごとに `pub` を付ける（採用）** | Rust と同じ。`Counter` の `n` のように、決まった fn を通してだけ変えられる状態を作れる |

- 同じソースの中では、公開・非公開を問わず使える
- 定義したソースの外では、非公開のフィールドを `c.n` と書くとエラー。非公開のフィールドを1つでも持つ構造体はリテラルで作れないので、`counter(5)` のような pub の fn を用意する
- コピー・値渡し・値返しは、非公開のフィールドを含んでいてもできる
- `pub` の無い構造体のフィールドに `pub` を付けてもよい（効果は無い。Rust と同じ）

### 1.3 公開する定義に非公開の構造体を書いたとき

`pub fn f(p: &Secret)` の `Secret` が非公開なら、呼び出し側はその型の値を作れない。現在の Rust は警告にするが、simplang には警告の仕組みが無いので、書き誤りとしてエラーにする。

対象は pub の fn・extern・static の型と、`pub struct` の pub のフィールドの型。`pub struct` の非公開のフィールドには、非公開の構造体を書ける。

### 1.4 直接 import していないソースの構造体

b.sl が a.sl を import し、`pub fn make() -> Point`（a.sl の `Point`）を定義しているとき、main.sl が b.sl だけを import しても、Rust と同じく次のように使えるようにする。

```
let p = make();     // 型は a::Point。型の名前を書かなければ使える
p.x                 // pub のフィールドも読める
```

`let p: Point = make();` と名前を書くには、a.sl も import する。

このため、構造体の配置を決めるには、import を再帰的にたどった先のソースまで読む必要がある。`pub struct` の中に、さらに別のソースの構造体が入ることもあるので、直接 import したソースだけでは足りない。

### 1.5 循環する import と配置の計算

import の循環は許されるので、a.sl と b.sl の構造体が互いを参照することがある。ソースごとに順に配置を決めることはできない。そこで、次の2段階に分ける。

1. ソースごとに、フィールドの型を解決する（名前 → 1.1 の名前、配列の長さ → そのソースの const）。ほかのソースの配置は要らない
2. すべてのソースの構造体を1つの表にまとめ、既存の深さ優先の処理で配置を決める

ポインタで互いを指すのは問題なく、値として互いを含めば、ソースをまたいでも `recursive struct has infinite size` として検出される。

### 1.6 `-c`・`-S` への影響

1つのソースだけを処理する `-S`・`-c`・`-i` でも、import を再帰的にたどって読む。そのため、直接 import していないソースに構文エラーがあるときや、ファイルが無いときも、エラーになる（これまでは気付かず成功していた。一括処理では従来からエラー）。

`pub struct` のフィールドを変えたときは、それを使うすべてのソースをコンパイルし直す必要がある。`-c` で作った古い .o と混ぜてリンクしても検出されない（C のヘッダを変えたときと同じ）。

## 2. 構文・AST

```
item        ::= 'pub'? (fn-decl | const-decl | static-decl | struct-decl) | extern-block
struct-decl ::= 'struct' IDENT '{' field (',' field)* ','? '}'
field       ::= 'pub'? IDENT ':' type
```

- `StructDecl` に公開範囲を足す：`StructDecl Visibility String [(Visibility, String, TypeExpr)]`
- `.slp`（`-p` の出力）の構造体の部分の形が変わる

## 3. コンパイラ・ドライバ

| 箇所 | 変更 |
|---|---|
| `StructDef` | フィールドごとの公開範囲を持たせる |
| 名前の対応表（新規） | ソースに書かれた構造体名 → 1.1 の名前。`Decls` に持たせ、`checkKnownTypes` に渡していた名前の一覧を置き換える |
| `buildStructs` | フィールドの型の解決と、配置の計算に分ける（1.5） |
| `buildGlobals`・`buildFnSigs`・`compile` | import した構造体と名前の対応表を受け取る |
| `checkNoPubStruct` | 非公開の構造体だけをエラーにする（1.3）。`pub static`・pub のフィールドにも使う |
| `fieldOfType`・`structLitPlaces` | ほかのソースの構造体なら、フィールドの公開範囲を検査する |
| `Driver` | import を再帰的にたどって構造体を集める。import したソースのシグネチャは、そのソースから見える名前で解決する。`pub struct` の名前の衝突を検査する |

CodeGen・VM・中間命令は変更なし（構造体はシンボルを持たない）。

## 4. エラーメッセージ

| 状況 | エラー |
|---|---|
| 非公開のフィールドの参照 | `field n of struct geom::Counter is private` |
| 非公開のフィールドを持つ構造体のリテラル | `cannot construct geom::Counter: field n is private` |
| 公開する定義に非公開の構造体 | `private struct in public interface: Secret (f)`（従来の `struct type is not allowed in pub …` を置き換える） |
| 自分の構造体と import した構造体が同名 | `struct already declared in imported file: Point` |
| import 先どうしの同名 | `struct Point is defined in both a.sl and b.sl` |
| 同名の別の構造体を渡す | `type mismatch: expected Point, found geom::Point` |
| ソースをまたぐ循環 | `recursive struct has infinite size: geom::A` |

## 5. テスト・移行

- `pub struct`・pub の fn での使用がエラーではなくなる。これらを期待する既存のテストを書き換える（非公開の構造体なら引き続きエラー）
- 既存のソースの意味と生成コードは変わらない（全サンプルの `.s` を main の版と比べて確かめる）
- parse・compile・意味論エラー・Driver のテストを追加する。Driver のテストには、別のソースの同名の構造体、直接 import していないソースの構造体、循環する import、非公開のフィールド、フィールドに別のソースの構造体を含む構造体、`-c` での分割コンパイルとリンクを含める
- サンプル `sample/samp056-0.sl` と `sample/lib/samp056lib.sl` を追加する

## 6. スコープ外（将来の課題）

- 修飾名（`geom::Point`）をソースに書くこと、再エクスポート（`pub import`）
- 非公開の構造体の名前を使ったときに、非公開であることを伝えるエラー（fn・static と同じ。step030 1.2）
- 構造体のメソッド（`impl`）・比較・ジェネリクス
- 変更されたソースに依存するソースだけの再コンパイル（差分ビルド）
