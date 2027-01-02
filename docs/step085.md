# 組み込みの `Option<T>` における設計上の考慮点

「値がある」か「無い」かを表す型 `Option<T>` を、組み込みの型として導入する（backlog 0 の「文字列の比較・`String`・enum・`Vec<T>`」の8番目）。失敗しうる処理の戻り値と、何も指さないポインタ（`Option<&T>`）に使う。

```
struct Node { value: i64, next: Option<&Node> }

fn find(head: &Node, v: i64) -> Option<&Node> {
    let cur = head;
    while true {
        if cur.value == v { return Some(cur); }
        cur = match cur.next { Some(n) => n, None => { return None; } };
    }
    None
}

fn main() -> i64 {
    let c = Node { value: 3, next: None };
    let b = Node { value: 20, next: Some(&c) };
    let a = Node { value: 1, next: Some(&b) };
    let x = match find(&a, 20) { Some(n) => n.value * 2, None => 0 };
    let y = match find(&a, 99) { Some(_) => 100, None => 2 };
    x + y                                          // 42
}
```

（`//` は説明用。simplang のソースにコメントは書けない）

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| 型 | `Option<T>`。T は構造体のフィールドに書ける型すべて（`Option` の入れ子も可） |
| 値 | `Some(e)`・`None`。`Option::Some(e)`・`Option::None` とも書ける（1.2） |
| パターン | `Some(x)`・`Some(_)`・`None`・`_`。規則は値を持つ enum と同じ（step084） |
| 表現 | 「タグ 0 の `None` と、タグ 1 で値を持つ `Some(T)`」の enum と同じ（1.3） |
| 型の決定 | 前後の型から決める。決まらない `None` はエラー（1.4） |
| `==`・`as`・const など | 値を持つ enum と同じく使えない（1.5） |
| メソッドと、`Option` を返す関数 | この step には入れず、次の step とする（1.6） |

## 1. 考慮点

### 1.1 組み込みの型とする

| 選択肢 | 評価 |
|---|---|
| **`Option` だけを組み込みにする（採用。step077 で決めた方針）** | `<T>` の構文は `Option` だけが受け付ける。後の `Vec<T>` も同じ方法で加えられる |
| 利用者が `enum Option<T> { ... }` を定義できるようにする（ジェネリクス） | 型引数の推論、型ごとの関数の生成、定義の検査が要り、1つの step に収まらない。後で導入しても、`Option<T>` の書き方と意味は変わらない（`TOption` は、型引数を持つ一般の enum に置き換える） |

型は `TOption T` として、配列と同じように中の型を直接持つ。名前で表を引く `TDataEnum` と違い、`Option<i64>`・`Option<String>` などを使うたびに表へ登録しなくてよい。

### 1.2 `Some`・`None` の書き方

- Rust と同じく、enum 名を付けずに書ける。`Option::Some(1)`・`Option::None` も同じ意味で、値にもパターンにも書ける。自作の enum の `Light::Red` と同じ形なので、これだけをエラーにする理由は無い
- ドキュメントとサンプルでは、短い `Some`・`None` を使う
- `Some`・`None` は組み込みの名前とし、fn・変数・const・static の名前には使えない（`cannot redefine built-in name: None`）。`Option` は組み込みの型名になり、同名の構造体・enum は定義できない
- 自作の enum の列挙子の名前には使える（`enum Level { None, Low }`。`Level::None` と書くので紛れない）

### 1.3 表現

| 選択肢 | 評価 |
|---|---|
| **すべて「タグと値」にする（採用）** | step084 の配置・コピー・解放の仕組みをそのまま使える。`Option<i64>`・`Option<&T>` は 16 バイト、`Option<String>` は 32 バイト |
| `Option<&T>` だけ、アドレス 0 を `None` とする8バイトの値にする（Rust と同じ） | 小さく速いが、メモリ上で扱うものとレジスタで扱うものの2種類の処理が要る |

- 後者は、ソースの意味を変えずに後から導入できるので、最適化として見送る
- `None` をタグ 0 にする（Rust の定義順と同じ）。一時値の領域を埋める 0 が、そのまま「解放するものの無い `None`」になる
- `struct A { x: Option<A> }` は、大きさが決まらないので今と同じエラー（`recursive struct has infinite size: A`）。`Option<&A>` なら書ける

### 1.4 型の決定

`Some(1)` の整数の型と、`None` の T は、式だけでは決まらない。

| 書き方 | 型 |
|---|---|
| `let x: Option<u8> = Some(1);`・実引数・戻り値・フィールド | 期待型から `Option<u8>` |
| `if c { Some(1u8) } else { None }` | もう一方の分岐から `Option<u8>` |
| `let x = Some(1);` | 整数リテラルの既定の型を使い、`Option<i64>` |
| `let x = None;` | エラー：`cannot infer type of None (add a type annotation)` |

- 要素の型の決まらない配列リテラル（`ITArray`。step049）と同じ方法で、推論の途中の型に「中の型の決まらない `Option`」を加える
- Rust は、後の `x = Some(5);` から `let x = None;` の型を決められる。simplang は宣言の時点で変数の型を決めるので、型注釈を求める
- 中の値の変換は、期待型があるときだけ行う（`let x: Option<&str> = Some(&s);` は `&String` から `&str` へ変換する）

### 1.5 比較・取り出しなど

- `x == None` は、値を持つ enum と同じくエラー（`cannot compare Option<i64>`）。`match` で調べる。比較は、構造体・値を持つ enum とまとめて検討する（backlog 1.3）
- 対象が `Option<T>` なら値の複製を、`&Option<T>` なら `&T` を取り出す（step084 1.3）。`Option<&T>` から取り出すのはポインタの複製なので、中身は複製しない
- `as`・const・main の戻り値・extern の型には使えない。static には使える（`static P: Option<&Node> = Some(&HEAD);`）
- **ダングリングの検査**：`return Some(&x);` は `return &x;` と同じ誤りで、`Option` を返す関数で起きやすい。`Some(...)` の中を1段たどって、同じエラーにする。変数を経由する形は、今と同じく検出しない

### 1.6 ステップの分け方

`Option` があると、次のものを作れるようになる。

- `Option` のメソッド：`is_some()`・`is_none()`・`unwrap()`・`unwrap_or(v)`
- 失敗を返す処理：`String` の `pop()`、`&str` の `find()`・`get(a..b)`、`char::from_u32(n)` など

これらは型の導入とは論点が別なので（`unwrap` が失敗したときの終了の仕方、文字列の処理のランタイム関数など）、次の step086 に分ける。`Vec<T>` は step087 以降に1つずつずれる。この step だけでも、`match` を使えばすべての処理を書ける。

## 2. 構文・AST

```
type     ::= ... | 'Option' '<' type '>'
primary  ::= ... | ('Option' '::')? ('Some' '(' expr ')' | 'None')
pattern  ::= ... | ('Option' '::')? ('Some' '(' binding ')' | 'None')
```

- `Option<Option<i64>>` の `>>` と、`let x: Option<i64>= e;` の `>=` は、字句では1つの記号になる。型を読む位置では `>` を1つだけ読み、残りを戻す（型の位置の `&&` を `&` 2つに分けるのと同じ。step066 1.2）
- `Some`・`None`・`Option` は予約語にせず、パーサが名前で判定する。AST では `PathCall "Option" "Some" [e]`・`PathVar "Option" "None"` とし、`Option::` の有無を区別しない
- `<T>` を読む処理は、後の `Vec<T>` にも使えるよう、組み込みの型の名前と型の対応の表を引く形にする

## 3. コンパイラ・コード生成

| 箇所 | 変更 |
|---|---|
| 型の大きさ・配置・`ownsHeap`・`isAggregate` など | `TOption` を加える。値の位置は T のアラインメントから計算する |
| 型推論（`InferTy`） | 中の型の決まらない `Option` を加える（1.4） |
| 値の作成・static の初期値・`lowerMatch`・`glueBody` | step084 の処理を、`Option` の2つの列挙子にも使えるようにする |
| `refTarget` | `Some(...)` の中をたどる（1.5） |

中間命令と、`CodeGen.hs` の命令の変換は変更しない。

## 4. テスト・移行

- 既存のサンプル・テストに `Some`・`None`・`Option` という名前を使うものは無く、生成コードは変わらない（サンプルの `.s` を main の版と比べる）
- parse・compile・意味論エラー：1.2〜1.5 の各項目
- 結合テスト：冒頭の例、いろいろな T、入れ子、値渡し・値返し、フィールド・要素・static、別のソースの型を T にしたもの
- Valgrind：`Option<String>` と、`String` を含む構造体の `Option` の、コピー・代入・取り出し・途中で抜ける形
- step084 の乱数による検査に `Option` を加え、手元で1回実行する
- サンプル `sample/samp085-0.sl`（冒頭の例）を追加する

## 5. スコープ外（将来の課題）

- `Option` のメソッドと、`Option` を返す関数（step086。1.6）
- `Option<&T>` を8バイトにする最適化（1.3）
- `Option` の比較（1.5）
- `if let Some(x) = e { ... }`・`e?`。`match` で書ける。使う場面が多ければ、後の step で検討する
- `Result<T, E>`、利用者が定義するジェネリクス（1.1）
