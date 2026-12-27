# スライス・`&str` の static における設計上の考慮点

step058 で、スライス `&[T]` と `&str` を配列の要素・構造体のフィールド・ポインタの指す先に置けるようにした。残っている static（`invalid type for static: NAMES`）にも置けるようにする（backlog「対応の順序」の7番目）。これで、文字列の表・長さの違う配列の表を、プログラムの初めから用意しておける。

```
struct Token { text: &str, kind: i64 }

static GREETING: &str = "hello";
static NAMES: [&str; 2] = ["a", "bc"];
static TABLE: [[i64; 2]; 2] = [[1, 2], [3, 4]];
static ROWS: [&[i64]; 2] = [&TABLE[0], &WIDE];     // 長さの違う配列を並べられる
static WIDE: [i64; 3] = [5, 6, 7];
static KEYWORDS: [Token; 3] = [
    Token { text: "if", kind: 1 },
    Token { text: "while", kind: 2 },
    Token { text: "fn", kind: 3 }
];

fn find(n: usize) -> i64 {                         // 長さが n のキーワードの種類
    let i: usize = 0;
    while i < KEYWORDS.len() {
        if KEYWORDS[i].text.len() == n { return KEYWORDS[i].kind; }
        i = i + 1;
    }
    0
}

fn main() -> i64 {
    NAMES[0] = GREETING;
    find(5) * 1000 + NAMES[0].len() as i64 * 100 + ROWS[0][1] * 10 + ROWS[1].len() as i64
    // 2000 + 500 + 20 + 3 = 2523（同じ内容の Rust のプログラムの出力と一致する）
}
```

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| 書けるようになる型 | スライス・`&str` の static と、それらを要素・フィールドに含む配列・構造体の static。これで、すべての型を static に書ける |
| `&str` の初期値 | 文字列リテラル |
| スライスの初期値 | 同じソースの static の配列のアドレス：`&T`・`&T[i]`・`&S.x`（場所の型が `[T; N]`）。長さは型の `N` から決まる |
| 初期値の置き方 | `.data` に、アドレスと長さの2つの `.quad` を並べる（1.1） |
| 読み書き | step058 の `LoadIndSlots`・`StoreIndSlots` を使う（1.2） |
| ローカルを指すスライスの代入 | `S = &a;`（a はローカルの配列）はエラー。ポインタの static と同じ検査（1.4） |
| 別の static の値のコピー（`static T: &str = S;`） | 書けない。ほかの型の static と同じ（1.3） |
| `&[1, 2, 3]` を指す初期値 | 書けない。別の課題とする（1.3） |
| `&str` の const | 含めない（1.5） |

## 1. 考慮点

### 1.1 初期値の置き方

static の初期値は、値の列（`StaticItem`）として `.data` に並べている（step055）。スライス・`&str` は、アドレスと長さの2つの 64bit の値にする。

```
_SL4main5NAMES:
    .quad .LstrLit0, 1, .LstrLit1, 2
_SL4main4ROWS:
    .quad _SL4main5TABLE, 2, _SL4main4WIDE, 3
```

配列のアドレスは、ポインタの static で使っている `SAddr`（シンボル名とオフセット）をそのまま使える。文字列リテラルには名前が無いので、バイト列そのものを持つ `SStr` を足し、ラベルは codegen が決める。

| 選択肢 | 評価 |
|---|---|
| **`StaticInit` に `SStr バイト列` を足し、codegen が関数の中の文字列リテラルと同じ表からラベルを引く（採用）** | `PushStr`（step044）と同じ形。同じ内容の文字列は、関数の中のものとも1つにまとまる |
| コンパイラが文字列ごとに名前を付け、別の static として出力する | 名前の付け方と、公開範囲の扱いを決める必要がある。関数の中の文字列リテラルとは共有できない |

ラベルの番号は、関数の中の文字列リテラルを先に、static のものを後に付ける。既存のソースの生成コードは変わらない。

文字列の本体は、これまでどおり読み取り専用の領域（`.rodata`）に置く。書き換えられるのは static に置いたアドレスと長さだけである（`NAMES[0] = "x";` は書ける）。

### 1.2 読み書き

static の値の読み書きは `LoadGlobal`・`StoreGlobal`（1スロット）を使っている。

| 選択肢 | 評価 |
|---|---|
| **`LoadGlobalAddr S; LoadIndSlots 2`・`LoadGlobalAddr S; StoreIndSlots 2`（採用）** | 命令を増やさずに済む |
| `LoadGlobal`・`StoreGlobal` を複数スロットに対応させる | アドレスを積む命令が1つ減るだけで、命令の種類か引数が増える |

配列・構造体の static の要素・フィールドは、step058 の仕組みがそのまま使える。

### 1.3 初期値に書けるもの

Rust では次の形も書ける。

| 形 | 決定 |
|---|---|
| `static T: &str = S;`（S は static） | 書けない。定数式から static を参照できない規則（step028）を保つ。`static U: [i64; 2] = T;`（backlog 1.4）と同じ課題 |
| `static V: &[i64] = &[1, 2, 3];` | 書けない。名前の無い static を作り、そのアドレスを使う仕組みが要る。関数の中の `&[1, 2, 3]`（step057 で見送った、一時値のアドレスの取得）と合わせて考える。配列に名前を付ければ書ける |

2つ目は、長さの違う行を並べる表で欲しくなるので、backlog に残す。

### 1.4 ダングリング

static はプログラムの終わりまで残るので、ローカルの配列を指すスライスを入れると、関数から戻ったあとに壊れる。ポインタの static への代入の検査（step029・046）を、そのままスライスにも当てはめる。

```
static VIEW: &[i64] = &TABLE;
fn f() { let a = [1, 2]; VIEW = &a; }   // cannot store reference to local variable in static: VIEW
```

中間変数を経由する形（`let s: &[i64] = &a; VIEW = s;`）と、リテラルの中に入れる形（`T = Row { cells: &a };`）は、ポインタの場合と同じく検出しない（backlog 1.5）。

### 1.5 `&str` の const

`const NAME: &str = "x";` は Rust ではよく使うが、この step には含めない。const はメモリを持たず、評価済みの整数を1つ持つ作り（`LConst Int`）になっている。`&str` に対応するには、const の値の表現、定数式の評価、ほかのソースからの取り込みを変える必要があり、static とは作業が重ならない。それまでは `static NAME: &str = "x";` で代替できる。従来どおり `invalid type for constant: NAME` とする。

### 1.6 自分自身のスライスを持つ構造体

step058 で「値を作る手段が無い」とした `struct Tree { v: i64, kids: &[Tree] }` が、自分自身を指す static を番兵にして作れるようになる（Rust でも書ける）。

```
static LEAF: [Tree; 1] = [Tree { v: 0, kids: &LEAF }];
```

`LEAF` を指しているかどうかで終端を判定する（`t.kids[0].kids` をたどり続けると終わらない）。空のスライスが書けるようになれば、番兵は要らなくなる。

## 2. 構文・AST

変更なし。

## 3. コンパイラ

| 箇所 | 変更 |
|---|---|
| `StaticInit` | `SStr [Int]`（文字列リテラルの UTF-8 のバイト列）を足す |
| `buildGlobals` | static の型の検査（`isStaticType`・`containsSlots`）を取り除く。すべての型を書けるようになるため |
| `evalStatic` の `evalInit` | `&str` は `SStr` と長さ、スライスは `SAddr` と長さの、2つの値にする |
| `evalAddrConst` | 場所の評価（static の名前・オフセット・型）を、ポインタとスライスで共用する。スライスでは、場所の型が `[T; N]` で要素の型が一致することを検査し、長さ N を返す |
| `compileExprTyped` の `Var`・`SAssign` | スライス・`&str` の static を 1.2 の命令列で読み書きする |

## 4. コード生成

| 箇所 | 変更 |
|---|---|
| `codegen` の文字列リテラルの収集 | static の初期値の `SStr` も集める（関数の中のものの後に並べる） |
| `dataSection` | `SStr` をラベルとして出力する |

中間命令・VM は変更なし。`.sli`（`-i` の出力）の static の初期値に `SStr` が現れるようになる。

## 5. エラーメッセージ

| 状況 | エラー |
|---|---|
| `&str` の初期値が文字列リテラルでない | `type mismatch: expected &str, found integer literal` / `initializer of S is not a constant expression` |
| スライスの初期値が static の配列のアドレスでない | `initializer of S is not a constant expression` |
| 配列の要素の型が違う・配列でない場所のアドレス | `type mismatch: expected &[i64], found &[u8; 3]` / `… found &i64` |
| ローカルの配列のアドレスの代入 | `cannot store reference to local variable in static: S` |
| const の型 | 従来どおり `invalid type for constant: S` |

`invalid type for static: S` は使わなくなる。

## 6. テスト・移行

- `invalid type for static` を期待する既存のテストを書き換える
- 既存のソースの意味と生成コードは変わらない（全サンプルの `.s` を main の版と比べて確かめる）
- compile（初期値の列）・codegen（`.data` の出力）・意味論エラー・結合テストを追加する。結合テストに次を含める
  - `&str`・スライスの static の読み書き、`.len()`・`.as_ptr()`・添字・`&S`（`&&str`）
  - 配列・構造体の要素・フィールド（幅の混在とパディング、入れ子、`["-"; 3]`）、後で定義する static を指すもの
  - 関数の中の文字列リテラルと同じ内容の共有、ASCII 以外の文字と空文字列
  - `Tree` の番兵、配列・構造体ごとのコピーと値渡し
  - 別のソースの `pub static`（`&str`・スライス・それを含む構造体）
- サンプル `sample/samp059-0.sl` を追加する

## 7. スコープ外（将来の課題）

- `&str` の const
- 名前の無い配列を指すスライス（`static V: &[i64] = &[1, 2, 3];`）
- 別の static の値を写す初期値、定数式の中の `S.len()`
- 中間変数・リテラルを経由して、ローカルを指すスライスを static に入れる形の検出
