# ヒープを持つ要素の `Vec` と、自分自身を含む構造体における設計上の考慮点

step087 の `Vec<T>` は、T を「ヒープを持たない型」に限っていた。この制限を外し、`Vec<String>`・`Vec<Vec<T>>` と、`Vec` を経由して自分自身を含む構造体・enum（木構造）を使えるようにする（backlog 0 の「文字列の比較・`String`・enum・`Vec<T>`」の11番目。この並びの最後）。

```
struct Dir { name: String, size: i64, subs: Vec<Dir> }

fn split(s: &str, sep: &str) -> Vec<String> {
    let out: Vec<String> = Vec::new();
    let rest = s;
    while rest.find(sep).is_some() {
        let i = rest.find(sep).unwrap();
        out.push(rest[..i].to_string());
        rest = &rest[i + sep.len()..];
    }
    out.push(rest.to_string());
    out
}

fn total(d: &Dir) -> i64 {
    let sum = d.size;
    for sub in &d.subs { sum = sum + total(sub); }
    sum
}

fn main() -> i64 {
    let words = split("usr,home,tmp", ",");
    let root = Dir { name: "/".to_string(), size: 2, subs: Vec::new() };
    for w in &words { root.subs.push(Dir { name: *w, size: w.len() as i64, subs: Vec::new() }); }
    root.subs[1].subs.push(Dir { name: words.pop().unwrap(), size: 30, subs: Vec::new() });
    let copy = root;                               // 木の全体を複製する
    copy.subs.pop();                               // root は変わらない
    total(&root)                                   // 2 + 3 + 4 + 3 + 30 = 42
}                                                  // 木の全体を自動で解放する
```

（`//` は説明用。simplang のソースにコメントは書けない）

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| 要素の型 | 制限を無くす。構造体のフィールドに書ける型なら、すべて書ける（1.1） |
| 自分自身を含む型 | `Vec` を経由すれば書ける。新しい構文は要らない（1.1） |
| 複製・解放 | 要素ごとに行う関数を、要素の型ごとにコンパイラが生成する（1.2） |
| `push`・`pop`・`Vec::from([...])` | 一時値は複製せず、ビットのまま移す（1.3） |
| 要素を値として読む `let s = v[0];` | 中身を複製する（1.4） |
| 要素の中をたどる途中での追記 | step087 1.5 の処理を、この step で書けるようになる形（`v[0].push_str(name(&v))` など）にも広げる（1.5） |
| 比較 | `Vec<String>` などの `==` は入れない（1.6） |

## 1. 考慮点

### 1.1 書ける型

- `Vec<String>`・`Vec<Vec<i64>>`・`Vec<Option<String>>`・`Vec<[String; 2]>`・`Vec<構造体>` など。step087 のエラー `Vec of heap-owning type is not supported` は無くなる
- `Vec` は要素の大きさによらず 24 バイトなので、`struct Tree { kids: Vec<Tree> }` の大きさは決まる。enum でも `enum Expr { Num(i64), Add(Vec<Expr>) }` のように書ける。互いに含み合う型も同じ
- `struct A { x: Option<A> }`・`struct A { x: [A; 2] }` は、今までどおりエラー（`recursive struct has infinite size: A`）。子を1つだけ持つ場合も `Vec` で表す（Rust の `Box<T>` は無い。5）
- 値はいつも複製されるので、木が輪になることは無い（`t.kids.push(t)` は、その時点の t の写しを加える）。必ず全体を解放できる

### 1.2 複製・解放

| 選択肢 | 評価 |
|---|---|
| **要素の型ごとに関数を生成する（採用）** | 配列・構造体・enum の `String` のために作った仕組み（step081 1.1）に、`Vec` の場合を加えるだけで済む。関数どうしが呼び合うので、自分自身を含む型もそのまま扱える |
| ランタイムの関数に、要素の複製・解放の関数のアドレスを渡す | 関数は1つで済むが、関数のアドレスを扱う命令が要る |

- 解放：容量が 0 なら何もしない。そうでなければ、要素を前から順に解放し、最後に領域を解放する
- 複製：領域をまとめて写してから、要素を1つずつ複製で置き換える
- 要素がヒープを持たない `Vec` は、今までどおりランタイムの関数だけで済ませる（生成コードは変わらない）
- 深い木の複製・解放は、深さの分だけ関数の呼び出しを重ねる。数万段になるとスタックがあふれる（Rust の `Vec` の木も同じ）

### 1.3 一時値を移す

| 形 | 扱い |
|---|---|
| `v.push(x)` | x の写し（一時値なら x そのもの）を、ビットのまま領域へ移す。伸長で領域が移るときも、要素はビットのまま写す |
| `v.pop()` | 長さを1減らし、最後の要素をビットのまま取り出す。複製すると、元の要素がどこからも解放されなくなる |
| `Vec::from([a, b])` | 配列を一時領域に作り、ビットのまま領域へ移す |
| `Vec::from(x)`（x は配列の変数・スライス） | 要素を1つずつ複製する。x は変わらない |

`String`・`Vec` のヘッダ（24 バイト）は自分自身のアドレスを含まないので、ビットのまま移せる。

### 1.4 要素の読み書き

- `let s = v[0];` は、要素の中身を複製する（`String` の配列と同じ）。Rust では `cannot move out of index` のエラーになるが、simplang はヒープを持つ値を C++ と同じ扱いにしている（step078 1.1）
- 複製を避けるには `&v[0]`・`v.get(0)`・`for s in &v` で、要素を指すポインタを使う
- `v[0] = x;` は、元の要素を解放してから書き込む。`v[0].push_str("x")`・`v[0].push(1)`（`Vec<Vec<i64>>`）・`t.kids[0].name = ...` のように、要素をその場で書き換えられる
- `f()[0]`（`f()` は `Vec<String>`）は、要素を複製して受け取り、`f()` の値は文の終わりで丸ごと解放する（step081 1.4 と同じ）

### 1.5 要素の中をたどる途中での追記

1つの式の途中で v に追記すると、v の要素の置き場所が移ることがある。step087 1.5 で、添字・範囲・比較・`get` の引数については、場所の中の添字とポインタを先に取っておき、アドレスを最後に求めるようにした。要素がヒープを持つと、**要素を書き換えるメソッドの受け手**も v の領域の中に来るので、同じ処理を広げる。

| 形 | 扱い |
|---|---|
| `v[0].push_str(name(&v))`・`v[0].push({ add(&v); 'a' })`（`Vec<String>`） | 受け手の中の添字 → 実引数 → 受け手のアドレスの順に求める |
| `vs[0].push(add(&vs))`（`Vec<Vec<i64>>`）・`t.kids[0].kids.push(grow(&t))` | 同じ |
| `vs[0][add(&vs)]`・`vs[0].get(add(&vs))`・`vs[0] == { add(&vs); w }` | 添字・比較は step087 の処理で足りる。`get` は、受け手が `Vec` のときも受け手の中の添字を取っておくようにする |
| `f(&v[0], add(&v))`・`v[0].as_str().find(grow(&v))` | 対象外。式の中で自分で作ったポインタ・スライスは、step087 1.8 のとおり検出しない |

- 評価の順は変わらない。この扱いにするのは、受け手が `Vec` の領域の中にあり、実引数に副作用がありうるときに限る

### 1.6 比較

- `Vec<String>`・`Vec<Vec<T>>` の `==` は、`[String; N]`・`&[&str]` と同じ理由（要素ごとの比較の関数が要る）でエラーのまま（`cannot compare Vec<String> (elements of type String cannot be compared)`）。backlog の課題にまとめる

### 1.7 無効になる値の検査

step087 1.8・step081 1.6 の検査を、そのまま当てはめる。`Vec` の中の `String` を指すものも、ローカルの `Vec` を指すものとして扱う。

| 形 | 扱い |
|---|---|
| `fn f() -> &str { let v = ...; v[0].as_str() }` | エラー（`cannot return reference to local variable: v`） |
| `let s = f()[0].as_str();` | エラー（`cannot keep reference to a temporary value`） |
| `for s in &v { s.push('!'); }` | できる（要素の書き換え。v の領域は移らない） |
| `for s in &v { v[0] = String::new(); }`・`v[0].push('a')` | エラー（`cannot modify v[_] while iterating over v`）。step087 の `Vec<i64>` では `v[0] = 1;` を書けるが、ヒープを持つ値の変更には下の2つと同じ規則を当てはめる。領域は移らないので、許すこともできる（5） |
| `for x in &v[0] { v[1].push(1); }` | エラー（`cannot modify v[_] while iterating over it`）。添字は区別しない（step081 1.5） |
| `for c in &t.kids { t.kids[0].kids.push(...); }` | エラー。たどっている場所の中の変更になる |

## 2. 構文・AST

変更は無い。

## 3. コンパイラ・コード生成

| 箇所 | 変更 |
|---|---|
| `checkVecElem` | 無くす |
| `dropValue` と、それを使う `withTemps` など | 要素がヒープを持つかを調べるため、構造体の配置の表（`Structs`）を渡す |
| `cloneValue`・`dropValue` | 要素がヒープを持つ `Vec` では、生成する関数（`.Lclone_tyN`・`.Ldrop_tyN`）を呼ぶ |
| `glueBody` | `Vec` の場合を加える。要素を順に処理する繰り返しは、配列と共用する |
| `compileNewVec` | 1.3 の移す・複製するの使い分け。スライスからの複製には、`Vec` の複製の関数を使う（先頭の2つの値の表現が同じ） |
| `lowerMethod` の `pop` | 最後の要素をビットのまま取り出す内部のメソッドを使う |
| `compileModify` | 受け手が `Vec` の領域の中にあるときは、step087 の `pinPlace` で添字を取っておき、受け手のアドレスを実引数の後で求める（1.5） |
| `lowerMethod` の `get` | 受け手が `Vec` の中の `Vec` のときも、`pinnedPlace` を使う（1.5） |

ランタイムの関数は増やさない。

## 4. テスト・移行

- 既存のサンプルの `.s` が変わらないことを確かめる
- compile・意味論エラー：1.1・1.6・1.7 の各項目。step087 の「ヒープを持つ要素」のエラーのテストは、書ける形のテストに置き換える
- 結合テスト：冒頭の例、いろいろな要素（`String`・`Vec<i64>`・`Option<String>`・`[String; 2]`・構造体・enum）、木の複製・書き換え・代入（`t = t.kids[0];`）、互いに含み合う型、static の `Vec<String>`、別のソースの型
- Valgrind：伸長をまたぐ `push`、`pop`、上書き、途中で抜ける形（`v.push({ if c { return 1; } ... })`）、一時値、1.5 の各形
- 乱数による検査：`Vec<String>`・`Vec<Vec<i64>>`・木への操作の列を、Python の結果と比べる（手元で1回）
- サンプル `sample/samp088-0.sl`（冒頭の例）を追加する

## 5. スコープ外（将来の課題）

- `Vec<String>`・構造体などの要素ごとの比較（1.6。backlog の既存の課題に含める）
- `for x in &v` の本体での、ヒープを持つ要素への代入・追記（1.7）
- `Box<T>`（子を必ず1つ持つ木を、`Vec` を使わずに書く。1.1）
- 深い木の複製・解放でスタックがあふれること（1.2。backlog の「スタックあふれの検出」）
