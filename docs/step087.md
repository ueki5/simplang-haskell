# 可変長の配列 `Vec<T>` における設計上の考慮点

実行時に長さを変えられる配列 `Vec<T>` を、組み込みの型として導入する（backlog 0 の「文字列の比較・`String`・enum・`Vec<T>`」の10番目）。この step では、T を「ヒープを持たない型」に限る。`Vec<String>` などは step088 で扱う。

```
fn primes(n: usize) -> Vec<usize> {
    let v: Vec<usize> = Vec::new();
    for i in 2..n {
        let ok = true;
        for p in &v { if i % *p == 0 { ok = false; break; } }
        if ok { v.push(i); }
    }
    v                                              // 複製せずに返す
}

fn sum(a: &[usize]) -> usize {
    let s = 0usize;
    for x in a { s = s + *x; }
    s
}

fn main() -> usize {
    let v = primes(20);                            // 2, 3, 5, 7, 11, 13, 17, 19
    let last = v.pop().unwrap();                   // 19
    v[0] = 1;
    let x = if v.get(100).is_none() { *v.get(3).unwrap() } else { 0 };   // 7
    last + sum(&v[..3]) + v.len() + x              // 19 + 9 + 7 + 7 = 42
}                                                  // v を自動で解放する
```

（`//` は説明用。simplang のソースにコメントは書けない）

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| 型 | `Vec<T>`。T はヒープを持たない型（1.1） |
| 作り方 | `Vec::new()`・`Vec::from(e)`（e は配列かスライス）。`vec![...]` は入れない（1.2） |
| コピー・解放 | `String` と同じ。コピーで中身を複製し、使い終わると自動で解放する（1.3） |
| メソッド | `len()`・`push(x)`・`pop()`・`get(i)`・`get(a..b)`・`as_slice()`（1.4） |
| 要素の読み書き | `v[i]`・`v[i] = x`・`&v[i]`・`&v[a..b]`・`for x in &v`。配列と同じ（1.5） |
| `&Vec<T>` から `&[T]` への変換 | 期待型が `&[T]` の箇所で自動的に行う（1.5） |
| 配列・スライスの `get` | `Vec<T>` と同じ規則で加える（1.4） |
| 比較 | `Vec<T>` どうしの `==` `!=`。要素の型の条件はスライスと同じ（1.6） |
| 置ける場所 | 変数・引数・戻り値・フィールド・配列の要素・enum と `Option` の値・static（1.7） |

## 1. 考慮点

### 1.1 要素の型の制限

| 選択肢 | 評価 |
|---|---|
| **この step では、ヒープを持たない型に限る（採用）** | 中身の複製は領域をまとめて写すだけ、解放は領域を1つ解放するだけで、`String` のランタイム関数をそのまま使える |
| 最初からすべての型を許す | 要素ごとの複製・解放の関数と、自分自身を含む型（`struct Tree { kids: Vec<Tree> }`）の扱いが要り、1つの step には大きい |

- 使えるのは、整数・bool・char・`()`・ポインタ・スライス・`&str`・値を持たない enum と、それらだけからなる配列・構造体・enum・`Option`
- `Vec<String>`・`Vec<Vec<i64>>`・`String` を含む構造体の `Vec` は、コンパイル時のエラーにする（`Vec of heap-owning type is not supported: Vec<String>`）
- 逆向きの、`Vec<i64>` を含む構造体・配列・`Option` は使える

### 1.2 作り方と型の決定

| 書き方 | 意味 |
|---|---|
| `Vec::new()` | 空の `Vec`。領域は確保しない |
| `Vec::from([1, 2, 3])` | 配列の要素を写した `Vec` |
| `Vec::from(s)`（s は `&[T]`・`&[T; N]`） | スライスの要素を写した `Vec` |

- Rust でよく使う `vec![1, 2, 3]` はマクロで、simplang にはマクロが無い。`Vec::from([1, 2, 3])` は Rust でも同じ意味なので、これを使う
- 要素の型は、`None` と同じ方法で決める（step085 1.4）。型注釈・引数・戻り値などの期待型か、if・match のほかの分岐から決まる
- `let v = Vec::new();` は決まらないのでエラー（`cannot infer element type of Vec (add a type annotation)`）。Rust は後の `v.push(1u8)` から決められるが、simplang は宣言の時点で変数の型を決める
- `Vec::from([1, 2])` は `Vec<i64>`。期待型が `Vec<u8>` なら `Vec<u8>` になる

### 1.3 表現と、コピー・解放

- `String` と同じ 24 バイト（先頭アドレス・長さ・容量）。長さと容量は要素の個数で持つ
- 複製・追記・解放は、`String` のランタイム関数 `.Lbuf_clone`・`.Lbuf_append`・`.Lbuf_drop` をそのまま使う。要素の大きさは、初めから引数で渡す形にしてある
- 確保する領域には、`String` のための末尾の1バイトの NUL が付く。`Vec` では使わないが、関数を分けるほどの無駄ではない
- 複製しない場合（一時値の受け取り、ローカル変数を返すとき）も、`String` と同じ規則になる

### 1.4 メソッド

| メソッド | 値 | 備考 |
|---|---|---|
| `v.len()` | usize | |
| `v.push(x)` | `()` | 末尾に加える。領域が足りなければ2倍に広げる |
| `v.pop()` | `Option<T>` | 最後の要素を取り除いて返す。空なら `None` |
| `v.get(i)` | `Option<&T>` | 範囲外なら `None` |
| `v.get(a..b)` | `Option<&[T]>` | `&v[a..b]` が実行時エラーになる範囲なら `None` |
| `v.as_slice()` | `&[T]` | 期待型が無い箇所でスライスにする（`String` の `as_str()` に当たる） |

- `push`・`pop` の受け手は、`String` の `push` と同じく、`Vec` のある場所か `&Vec<T>`。一時値には使えない（`cannot modify a temporary value`）
- `get(i)` が値でなくポインタを返すのは、大きな要素を写さずに済み（step088 の `Vec<String>` では、値を返すと文字列の中身まで複製することになる）、要素をその場で書き換えられ、`for x in &v`・Rust とも揃うため。値だけが要るなら `v[i]` と書く。`pop()` は、取り除いた要素の場所がもう無いので、値を返す
- `get(i)`・`get(a..b)` は、配列・スライスにも同じ規則で加える（step086 で見送ったもの）。`get(i)` が返すのは要素へのポインタなので、値は `*v.get(i).unwrap()` と書く。step086 の `get expects a range` のエラーは、`&str`・`String` だけに残す
- 一時値の配列の `[1, 2].get(0)` は、今の `&[1, 2][0]` と同じくエラーにする（`cannot take address of a temporary value`）。`Vec` の一時値は文の終わりまで残るので、`f().get(0)` と書ける
- `insert`・`remove`・`clear`・`extend_from_slice` などは見送る。空にするには `v = Vec::new();` と書く

### 1.5 添字・スライス・for

- 添字・部分スライス・`for x in &v` は、`Vec` をスライスとして扱って、今の処理に合流させる。範囲外は今と同じ実行時エラー（`index out of bounds`）
- `for x in v`（`&` 無し）は、配列と同じエラーにする（`use & to iterate over references`）
- **式の途中での追記**：1つの式の途中で v に追記すると、領域が移ることがある（Rust では借用の検査でエラーになる）。v の中の場所のアドレスを最後に求めることで、移った後の領域を正しく使う

  | 形 | 扱い |
  |---|---|
  | `v[add(&v)]`・`&v[add(&v)..]` | v の先頭アドレスと長さを、添字・範囲の端の評価の後に読む |
  | `v[0][add(&v)]`・`v[i].a[add(&v)] = x`・`v[0].get(add(&v))` | 場所の中の添字とポインタを左から順に評価して取っておき、残りの添字・引数も評価してから、アドレスを求める |
  | `v == { add(&v); w }`・`v[0] == { add(&v); [1, 2] }` | 右辺を評価してから、左辺のアドレスを求める（左辺の中の添字は先に評価する） |
  | `s == grow(&s)`・`s.find(grow(&s))`・`&s[..grow(&s)]` | `String` にも同じ問題があったので、同じ処理にする |
  | `f(&v[0], add(&v))`・`v.as_slice()[add(&v)]` | 対象外。式の中で自分で作ったポインタ・スライスは、1.8 の「検出しない」形に当たる |

  - 評価の順は変わらない。変わるのは、添字の範囲検査が残りの式の評価より後になることだけ。`v[i] = e` は、今の規則どおり e が先
  - この扱いにするのは、残りの式に副作用がありうるときに限る。ほかの生成コードは変わらない

### 1.6 比較

- `Vec<T>` どうしの `==`・`!=` は、長さと中身を比べる。T の条件は、スライスの比較と同じ
- `Vec` とスライス・配列の比較は、スライスに揃えて `v.as_slice() == &a` と書く（a は配列の変数）か、`v == Vec::from([1, 2])` と書く

### 1.7 置ける場所

- `String` と同じ。const・extern の型・main の戻り値には使えない（`String` は main から返せるが、`Vec` には表示の形式が無い）
- static の初期値は `Vec::new()` だけとする（Rust と同じ）。関数の中で `push` すれば使える

### 1.8 無効になるポインタ

`push` で領域が移ると、それより前に作った `&v[i]`・`&v[1..]`・`v.get(i)` は、解放した領域を指す。扱いは `String` と同じにする。

| 形 | 扱い |
|---|---|
| `for x in &v { v.push(1); }`（`pop`・`v = ...` も） | エラー（`cannot modify v while iterating over it`）。要素への代入 `v[0] = 1;` はできる |
| 要素の中の配列をたどる `for x in &v[0] { v.push([3, 4]); }`（`&v[0][1..]`・`v.get(0).unwrap()` も） | 同じエラー |
| ローカルの `v` を指す `&v[0]`・`v.as_slice()`・`v.get(0)` を返す、ブロックの外へ出す | エラー（`String` と同じメッセージ） |
| 一時値を指すものを変数に入れる（`let s = f().as_slice();`） | エラー（`cannot keep reference to a temporary value`） |
| `let p = &v[0]; v.push(1); *p`、関数を経由する形 | 検出しない。仕様に明記する |

配列の要素へのポインタは、配列がある間ずっと有効だが、`Vec` ではそうではない。長く使うなら、ポインタでなく添字を持つようにする。

## 2. 構文・AST

```
type ::= ... | 'Vec' '<' type '>'
```

- `Option` のために作った `<T>` を読む処理（`genericType` の表）に `Vec` を加える。`Vec` は組み込みの型名になり、同名の構造体・enum は定義できない
- 型は `TVec T` とし、`TOption T` と同じように中の型を直接持つ
- 値の構文は、今の `PathCall "Vec" "new" []`・`MethodCall` で足りる。`get` の範囲は step086 の `GetRange` を使う

## 3. コンパイラ・コード生成

| 箇所 | 変更 |
|---|---|
| `ownsHeap`・`isAggregate`・`stackBytes`・`clearTemp`・`cloneValue`・`dropValue` | `TVec` を加える。`String` と同じ処理に、要素の大きさを渡す |
| 型推論（`InferTy`） | 要素の型の決まらない `Vec` を加える（1.2） |
| `arrayBase`・`slicedType`・`elementSteps`・スライスへの変換 | `Vec` をスライスとして読む |
| `indexAddr`・`rangeOperands`・`compileCompare`・文字列のメソッド | 式の途中で領域が移りうるときは、場所の中の添字とポインタを隠し変数に取っておき（`pinnedPlace`）、アドレスを最後に求める（1.5） |
| `push` | 値を一時領域に作り、`.Lbuf_append` に1要素として渡す |
| `pop`・`get(i)` | step086 と同じく、隠し変数と if の式に置き換える（`lowerMethod`）。`pop` は長さを1減らし、最後の要素を写す。要素がヒープを持たないので、領域の操作は要らない |
| `get(a..b)` | step086 の命令 `IStrGet` を、要素の大きさも扱う `ISliceGet` に広げる |
| `refTarget`・`viewedString`・`checkNotIterating` | `String` に限っていた判定を `Vec` にも広げる（1.8） |

ランタイムの関数は増やさない。

## 4. テスト・移行

- 名前 `Vec` を構造体・enum に使っている既存のソースは無く、既存のサンプルの `.s` が変わらないことを確かめる
- parse・compile・意味論エラー：1.1〜1.8 の各項目
- 結合テスト：冒頭の例、いろいろな大きさの T（u8・構造体・配列・`Option<&T>`）、伸長をまたぐ `push`、自分の要素の `push`（`v.push(v[0])`）、`get` の端の場合、添字・範囲・比較の右辺・引数の中での追記（1.5 の各形）、フィールド・配列の要素・`Option` の中の `Vec`、別のソースの型の `Vec`
- Valgrind：コピー・代入・値渡し・値返し・途中で抜ける形・一時値
- 乱数による検査：`push`・`pop`・`get`・添字・部分スライス・コピーの列を、Python のリストの結果と比べる（手元で1回）
- サンプル `sample/samp087-0.sl`（冒頭の例）を追加する

## 5. スコープ外（将来の課題）

- `Vec<String>`・`Vec<Vec<T>>`・自分自身を含む構造体（step088。1.1）
- `vec![...]`、`Vec::with_capacity(n)`（1.2）
- `insert`・`remove`・`clear`・`truncate`・`extend_from_slice`（1.4）
- `Vec` とスライス・配列の直接の比較（1.6）
- `Vec<u8>` と `String` の変換
- 後の `push` から要素の型を決めること（1.2）
