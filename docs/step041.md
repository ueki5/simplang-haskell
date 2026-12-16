# 配列の長さへの const の使用における設計上の考慮点

step019 で配列を導入して以来、配列型 `[T; N]` と繰り返し配列リテラル `[e; N]` の長さ `N` には整数リテラルしか書けなかった。長さはパース時に数値として確定し、AST の型 `TArray Type Int` にそのまま入れていた。step028 で const を導入した後も、`const N: usize = 4;` を配列の長さに使うことはできず、同じ数を何か所にも書く必要があった（backlog「配列の長さへの const の使用（`[i64; N]`、`[0; N]`）」、出典 step028）。

今回、長さに **usize 型の定数式**を書けるようにする。長さは式のまま AST に持ち、const を評価した後で型を解決する。

```
const N: usize = 4;

static BUF: [i64; N + 1] = [0; N + 1];

fn sum(p: &[i64; N]) -> i64 {
    let t = 0;
    let i = 0usize;
    while i < N {
        t = t + p[i];
        i = i + 1;
    }
    t
}

fn main() -> i64 {
    let a: [i64; N] = [1; N];
    sum(&a) + BUF.len() as i64   // 4 + 5 = 9
}
```

import したソースの pub const は、fn 本体の中の長さでは使えるが、fn のシグネチャと static の型では使えない。

```
// util.sl
pub const SIZE: usize = 8;
pub fn total(p: &[i64; SIZE]) -> i64 { ... }   // 自分のソースの const なので使える
```

```
// main.sl
import "util.sl";

fn main() -> i64 {
    let a: [i64; SIZE] = [1; SIZE];   // fn 本体では import した const を使える
    total(&a)                          // 型はどちらも &[i64; 8]
}
```

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| 書ける場所 | 配列型 `[T; N]`（`&[T; N]` を含む）と繰り返し配列リテラル `[e; N]` の長さ。let の型注釈、fn の仮引数・戻り値、extern 宣言、static の型と初期値のすべて |
| 長さに書ける式 | usize 型の定数式（リテラル・const・単項 `-`/`!`・`+ - * /`・比較・`as`・括弧。step028 の定数式と同じ形）。`N`、`N + 1`、`2 * N - 1`、`K as usize` など |
| 長さの型 | usize。無型の整数リテラルは usize になる。usize 以外の const は `type mismatch: expected usize, found i64`（Rust と同じ） |
| 長さの値 | 1 以上。0 は `array length must be at least 1`（従来と同じ） |
| 参照できる const（fn 本体） | let の型注釈・`[e; N]` では、fn 本体の式と同じく、同じソースの const と、import したソースの pub const |
| 参照できる const（シグネチャ・static） | fn の仮引数・戻り値、extern 宣言、static の型と初期値では、定数式と同じく同じソースの const だけ |
| 参照できないもの | ローカル変数・仮引数・static（`array length must be a constant expression`）、fn の呼び出しやブロックなど定数式でない式（同じエラー） |
| 型の同一性 | 長さは評価後の値で比べる。`N = 4` なら `[i64; N]` と `[i64; 4]` は同じ型 |
| 評価 | step028 の const の評価（命令列にして VM で実行する `evalConstExpr`）を使う。ラップアラウンド・ゼロ除算の扱いも定数式と同じ |
| AST の表現 | 型を長さの表現でパラメータ化した `TypeOf n` にし、ソース上の型を `TypeExpr = TypeOf Expr`、解決済みの型を `Type = TypeOf Int` とする。`ArrayRepeat` の長さは `Expr` |

## 1. 考慮点

### 1.1 長さをいつ確定するか

長さに const を書くには、const を評価した後で長さを確定する必要がある。一方、パーサは const の値を知らない。そこで、パーサは長さを式のまま AST に入れ、コンパイラが const の値が分かった時点で型を解決する。

const の型（スカラーだけ）は長さを含み得ないので、const の評価が配列の長さに依存することはない。したがって「const を評価する → 型を解決する」の順で、循環なく決まる。

### 1.2 AST の型の表現

| 選択肢 | 評価 |
|---|---|
| **型を長さの型でパラメータ化する（採用）** | `data TypeOf n = … \| TArray (TypeOf n) n \| …` に `Functor`・`Foldable`・`Traversable` を導出する。ソース上の型 `TypeOf Expr` から解決済みの型 `TypeOf Int` への変換は、長さを評価する関数を `traverse` に渡すだけで書ける。コンパイラの内部は解決済みの `Type` だけを扱うので、既存の `TArray t n`（n は Int）へのマッチはそのまま使える |
| `Type` に未解決の長さを持つ構成子を足す（`TArrayExpr Type Expr`） | 型は1つで済むが、コンパイラが扱うすべての型に未解決の構成子が残り得る。`storageWidth`・`typeName` など全域のマッチに「ここには来ない」ケースを書く必要があり、解決し忘れを型で防げない |
| AST 全体をソース用と解決済み用の2種類にする | 最も厳密だが、Stmt・Expr・FnDecl などをすべて2重にすることになり、変更量が大きい |

キャストの型（`Cast Expr Type`）は整数型に限られ、長さを含まないので、解決済みの `Type` のまま持つ。パーサは、読んだ型が長さを含まないことを `traverse (const Nothing)` で確かめて変換する。

### 1.3 長さの式の範囲

`N` だけでなく `N + 1` のような式も書けるようにする（Rust と同じ）。長さの評価には step028 の定数式の評価をそのまま使うので、const の名前だけに限っても実装の手間はほとんど変わらない。式を許さないと、`N + 1` の長さが必要なたびに `const N1: usize = N + 1;` を別に定義することになる。

### 1.4 import した const を使える範囲

fn 本体の中では、fn 本体の式（`let n = SIZE;`）と同じく、import した pub const を長さに使えるようにする。fn 本体のコンパイルで使う Env には、import した const が評価済みの値として入っているので、その Env で長さを評価すれば自然にそうなる。

fn のシグネチャと static の型では、定数式と同じく同じソースの const だけを使える。別のソースがこのソースを import すると、ドライバはこのソースの fn のシグネチャと static の型を、このソースの宣言だけから作る（`importedSigs`）。シグネチャの長さに import した const を使ってよいとすると、それを解決するためにさらにその先の import を読む必要がある。これは backlog「定数式から import したソースの const を参照する」と同じ問題なので、今回は扱わない。

シグネチャ側の長さは同じソースの const で決まり、呼ぶ側は解決済みの型（`&[i64; 8]`）でシグネチャを受け取る。そのため、呼ぶ側では長さを書いた const の名前に関係なく、値が同じなら型が一致する。

### 1.5 長さ 0 の検査

従来どおり、長さは 1 以上でなければならない。リテラルの 0 はパース時に検出する（従来と同じエラー）。式の値が 0 になる場合（`N - 4` など）は、コンパイル時に長さを評価した時点で同じメッセージのエラーにする。

usize のラップアラウンドで巨大な値になる場合（`0 - 1`）の上限の検査は行わない。リテラルの長さでも、今は上限を検査していないためである（6. スコープ外）。

## 2. 構文・AST

```
type   ::= … | '&' '[' type ';' expr ']' | '[' type ';' expr ']'
primary ::= … | '[' expr ';' expr ']'
```

長さは `parseExpr` で読む。長さの位置の `]` が無ければ `expected ']'` 系のエラーになる。

```haskell
data TypeOf n = TyInt Signedness Width | TUsize | TBool | TUnit | TPtr (TypeOf n)
              | TArray (TypeOf n) n | TSlice (TypeOf n)
  deriving (Show, Eq, Functor, Foldable, Traversable)
type Type = TypeOf Int        -- 解決済みの型（コンパイラ内部・キャスト）
type TypeExpr = TypeOf Expr   -- ソース上の型（長さが式）
```

| AST | 変更 |
|---|---|
| `SLet String Type Expr` | `SLet String TypeExpr Expr` |
| `FnDecl` の仮引数・戻り値 | `TypeExpr` |
| `ExternFn` の仮引数・戻り値 | `TypeExpr` |
| `GlobalDecl` の型 | `TypeExpr` |
| `ArrayRepeat Expr Int` | `ArrayRepeat Expr Expr` |
| `Cast Expr Type` | 変更なし |

## 3. コンパイラ

- `evalArrayLen :: Env -> Expr -> Either String Int`：長さの式を評価する
  - 定数式の形でなければ `array length must be a constant expression`
  - 式中の名前を `lookupVar` で引く。const（`LConst`）でなければ（ローカル・static）`array length must be a constant expression`、未宣言なら `undeclared variable: X`
  - 参照した const だけを集めて、`evalConstExpr` で usize として評価する
  - 値が 0 なら `array length must be at least 1`
- `resolveType :: Env -> TypeExpr -> Either String Type`：`traverse (evalArrayLen env)`
- 解決する箇所と、評価に使う Env

| 箇所 | Env |
|---|---|
| let の型注釈（`compileStmtsFrom`、`blockEnv`） | 文を置いた位置の Env（import した const を含む） |
| fn 本体の `[e; N]`（`compileArrayInit`、`inferMaybeType`） | 同上 |
| fn の仮引数・戻り値（`buildFnSigs`）、extern 宣言（`validateExterns`） | 同じソースの const だけ |
| static の型と初期値の `[e; N]`（`buildGlobals`・`evalStatic`） | 同じソースの const だけ |

- `buildFnSigs` は、同じソースのグローバルの表を引数に取り、先に型を解決してから、従来の検査（仮引数・戻り値に配列を使えないことなど）を行う
- `compileFnDecl` は、仮引数・戻り値の型を AST ではなく `FnSigs`（解決済み）から取る
- `buildGlobals` は、const を評価した後に static の型を解決する。const の型は長さを含まないことを形で確かめてから変換する（配列やポインタの const は従来どおり `invalid type for constant: X`）
- `compile` は `buildGlobals` を `buildFnSigs` より先に呼ぶ
- ドライバの `importedSigs` も、import 先ごとに `buildGlobals` を先に行い、その表を `buildFnSigs` に渡す

コード生成（`CodeGen.hs`）は解決済みの型と命令列だけを扱うので、変更しない。

## 4. エラーメッセージ

| 状況 | エラー |
|---|---|
| 長さの型が usize でない（`const K: i64 = 3;` で `[i64; K]`） | `type mismatch: expected usize, found i64` |
| ローカル変数・static・fn の呼び出しを長さに使う | `array length must be a constant expression` |
| 長さの値が 0 | `array length must be at least 1` |
| 長さの定数式でゼロ除算 | `division by zero in constant expression: …`（定数式と同じ） |
| シグネチャ・static の型で import した const を使う | `undeclared variable: SIZE` |
| 長さの後に `]` が無い | `expected ']' …` |

## 5. 移行

- 既存のソース・サンプルは、リテラルの長さがそのまま式（`Lit n`）として読まれるので、挙動は変わらない
- テスト：パース結果を比べるテストの `TArray t 3` を `TArray t (Lit 3)` に、`ArrayRepeat e 5` を `ArrayRepeat e (Lit 5)` に改める
- `-p` の出力（`.slp`）は、配列の長さが `Lit 3` のような式の形で表示される

## 6. スコープ外（将来の課題）

- fn のシグネチャ・static の型での import した const の使用（backlog「定数式から import したソースの const を参照する」に含まれる）
- 長さの上限の検査（巨大な長さ、usize のラップアラウンドによる巨大な値）。リテラルの長さでも検査していない
- const ジェネリクス（`fn f<const N: usize>(a: &[i64; N])`）
