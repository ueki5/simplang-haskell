# `Option` のメソッドと、`Option` を返す文字列のメソッドにおける設計上の考慮点

step085 で入れた `Option<T>` に、値を短く取り出すメソッドを加える。あわせて、失敗することがあるために見送っていた文字列のメソッド（`pop`・`find`・`get`）を、`Option` を返す形で加える（backlog 0 の「文字列の比較・`String`・enum・`Vec<T>`」の9番目）。

```
fn host(url: &str) -> Option<&str> {
    let start = match url.find("://") { Some(i) => i + 3, None => { return None; } };
    let rest = &url[start..];
    let end = rest.find("/").unwrap_or(rest.len());
    rest.get(..end)
}

fn main() -> i64 {
    let s = String::from("https://example.com/あ");
    let h = host(&s).unwrap();                     // "example.com"
    let c = s.pop().unwrap();                      // 'あ'。s は "https://example.com/"
    let n = if s.get(0..100).is_none() && c == 'あ' { 11 } else { 0 };
    h.len() as i64 + s.len() as i64 + n            // 11 + 20 + 11 = 42
}
```

（`//` は説明用。simplang のソースにコメントは書けない）

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| `Option` のメソッド | `is_some()`・`is_none()`・`unwrap()`・`unwrap_or(v)`（1.1） |
| 受け手 | `Option<T>` と `&Option<T>`。どちらでも、取り出すのは T の値（1.2） |
| `None` への `unwrap()` | `called unwrap() on a None value` を出力して終了コード 1 で終わる（1.3） |
| `unwrap_or(v)` の v | `Some` のときも必ず評価する（1.4） |
| `s.pop()` | `Option<char>`。`String` の最後の文字を取り除いて返す（1.5） |
| `s.find(t)` | `Option<usize>`。最初に現れるバイト位置。t は `&str` だけ（1.6） |
| `s.get(a..b)` | `Option<&str>`。`&s[a..b]` が実行時エラーになる範囲なら `None`（1.7） |
| step の分け方 | 1つの step で行う（1.8） |

## 1. 考慮点

### 1.1 入れるメソッド

| メソッド | 値 |
|---|---|
| `o.is_some()`・`o.is_none()` | bool |
| `o.unwrap()` | 中の値。`None` なら実行時エラー |
| `o.unwrap_or(v)` | 中の値。`None` なら v |

- どれも `match` で書けるので、`match` へ置き換えて実現する。例えば `o.unwrap()` は `match o { Some(v) => v, None => （実行時エラー） }` と同じになる
- `map`・`unwrap_or_else` などは、関数を値として渡す仕組み（クロージャ）が要るので入れない。`expect("...")` は、メッセージを実行時に出力する処理が要るので見送る

### 1.2 取り出す値

`unwrap()`・`unwrap_or(v)` は、受け手（`o.unwrap()` の `o`）が `Option<T>` でも `&Option<T>` でも、常に T の値を返す。受け手の `Option` は変わらず中身を持ったままなので、中の値は複製になる（`Option<String>` なら文字列の中身も複製する）。`f().unwrap()` のような一時値の受け手も、今の `match` と同じく、中の値を複製し、元の一時値は後で解放する。

受け手が `&Option<T>` のときに何を返すかは、次の2つを比べて決めた。

| 選択肢 | 評価 |
|---|---|
| **T の値を返す（採用）** | `s.x` がポインタを1段参照外しして値を返すのと揃う。Rust でも、T が i64 のようなコピーできる型なら同じ結果になる |
| `&T` を返す | 複製しないが、`r.unwrap() + 1` が書けず、Rust とも違う |

複製を避けたいときは `match` を使い、対象を `&Option<T>` 型にする。`match` は、対象がポインタなら、中の値を指す `&T` を取り出す（step084 1.3）。

```
fn f(o: Option<String>, r: &Option<String>) {
    let a = o.unwrap();                            // 複製する（a は String）
    let b = r.unwrap();                            // 複製する（b は String）
    match o { Some(v) => ..., None => ... }        // 複製する（v は String）
    match &o { Some(v) => ..., None => ... }       // 複製しない（v は &String）
    match r { Some(v) => ..., None => ... }        // 複製しない（v は &String）。r はすでにポインタなので & は要らない
}
```

### 1.3 `None` への `unwrap()`

- ゼロ除算・添字の範囲外と同じく、メッセージを出力して終了コード 1 で終わる。文言は、既存のメッセージに合わせて `called unwrap() on a None value` とする
- 内部では、値を返さない型 `!`（step082）の式として扱う。そのため、`match` のもう一方の腕の型に影響しない
- `None.unwrap()` は T が決まらないので、今と同じエラー（`cannot infer type of None (add a type annotation)`）

### 1.4 `unwrap_or(v)` の評価

Rust では、v は関数の引数なので、受け手が `Some` でも評価する。`match` へそのまま置き換えると `None` のときだけ評価することになり、v に副作用や実行時エラーがあると結果が変わる。

- 受け手 → v の順に必ず評価し、その後で選ぶ
- v がリテラルや変数など、評価しても何も起きない式なら、`None` の腕に直接置く。結果は同じで、余分な複製が無くなる
- v の型は T。`Some` のときに使わなかった v が `String` を持つなら、自動で解放する
- `None` のときだけ評価したい処理は `match` で書く

### 1.5 `pop()`

- 受け手は `push` と同じく、`String` のある場所（変数・フィールドなど）か `&String`。一時値には使えず（`cannot modify a temporary value`）、`for c in s.chars()` の本体では、たどっている s に使えない（`cannot modify s while iterating over it`）
- 空なら `None`。そうでなければ、末尾から継続バイトを戻って文字の先頭を見つけ、その文字を返す。長さだけを減らし、容量は変えない
- **末尾の NUL**：`String` は中身の後に必ず NUL を置く（step078）ので、縮めた位置に NUL を書き込む。static の初期値は読み取り専用の領域を指していて書き込めないので、容量 0 のときは、縮めた中身をヒープへ写してから使う
- `s.pop();` のように値を捨ててもよい
- **注意**：`pop` の前に作った、s の中身を指す `&str` は、末尾の部分が変わって見えることがある。`push` と同じ種類の問題として仕様に明記し、検出しない

### 1.6 `find(t)`

- 受け手は `&str`・`String`・`&String`（`is_char_boundary` と同じ）。t の型は `&str` で、`&String` も渡せる
- 位置は文字数でなくバイト。見つかった位置は必ず文字の境界なので、そのまま `&s[i..]` に使える
- t が空なら `Some(0)`（Rust と同じ）。t が s より長ければ `None`
- Rust は文字 `s.find('a')` も受け付けるが、引数の型が2通りあるメソッドは今まで無いので見送る。文字が決まっていれば `s.find("a")` と書ける
- 実装は、先頭から1バイトずつずらして比べる単純な方法とする（最悪の場合の時間は、2つの長さの積に比例する）

### 1.7 `get(a..b)`

- 範囲の書き方は部分文字列と同じ（`a..b`・`a..=b`・`a..`・`..b`・`..=b`・`..`）。次のときに `None` を返す：開始が終了より大きい、終了が長さを超える、開始か終了が文字の途中にある
- 範囲 `a..b` は、`get` の引数の位置でだけ書ける。範囲を値として扱う型は作らない
- 部分文字列の命令 `ISliceRange` と同じ検査をし、エラーで終わる代わりにタグ 0 を積む命令を加える。`len()`・`is_char_boundary` と `if` に置き換える方法では、受け手を隠し変数に入れるので、`f().get(0..1).is_none()` のような一時値の受け手が、一時値を指す変数の検査でエラーになってしまう
- 配列・スライスの `a.get(i)` は、`Vec<T>` の `get` と規則を揃えるため、step087 で扱う
- **ダングリングの検査**：`s.get(0..3)` は s の中を指すので、`s.as_str()` と同じ検査をする。`unwrap()`・`unwrap_or(v)` は受け手の中をたどる（ローカルの `String` s について、`return s.get(0..3);`・`return s.get(0..3).unwrap();` はどちらも `cannot return reference to local variable: s`）

### 1.8 ステップの分け方

`Option` のメソッドと文字列のメソッドは別の機能だが、前者は `match` への置き換えだけで済み、後者もランタイム関数を2つ加えるだけである。文字列のメソッドの結合テストは `unwrap()` があると短く書けるので、まとめて1つの step にする。

`char::from_u32(n)` は数値の変換なので、`try_from`・`checked_sub` と一緒に扱うことにし、この step には入れない（step085 1.6 では候補に挙げていた）。

## 2. 構文・AST

```
postfix  ::= ... | postfix '.' 'get' '(' range ')'
range    ::= expr? '..' expr? | expr? '..=' expr
```

- `get` の呼び出しは、部分文字列の `SliceRange` と同じ項目を持つ新しい式 `GetRange` にする。ほかのメソッドは、今の `MethodCall` のまま
- `get` の引数が範囲でなければ、`get expects a range: s.get(a..b)` とする
- メソッドの名前は予約語ではない。同じ名前の関数・変数・フィールドはこれまでどおり使える

## 3. コンパイラ・コード生成

| 箇所 | 変更 |
|---|---|
| `Option` のメソッド | `lowerMatch` と同じように、コンパイルの前に隠し変数と if の式へ置き換える。型の推論は置き換えずに行う |
| `GetRange` | 範囲と文字の境界を検査して、タグと `&str` を積む命令 `IStrGet` を加える（1.7） |
| 隠し変数の初期化式の一時値 | 外側の文の終わりまで残す。`f(mk().as_str()).unwrap().len()` の途中で、`mk()` の文字列を解放しないため。`match` の隠し変数も同じ扱いにする |
| 実行時エラーの式 | 型が `!` の内部の式を加える。メッセージを出力して終わる処理へ、既存の命令 `Jmp` で飛ぶ |
| `pop` | ランタイムの関数 `.Lstr_pop`（`String` のアドレス）。文字を返し、空なら文字にならない値を返す。それを `Option<char>` に直す |
| `find` | ランタイムの関数 `.Lstr_find`（2つの `&str`）。位置を返し、無ければ usize の最大値を返す。それを `Option<usize>` に直す |
| `mayHaveEffects`・`checkNotIterating`・`refTarget` | `pop` を副作用のあるものとし、`get`・`unwrap` をたどる（1.5・1.7） |

ランタイムの関数と、`unwrap()` のエラーの処理は、使うファイルにだけ出力する。

## 4. テスト・移行

- 新しいメソッドと同じ名前を、ほかの意味で使っている既存のソースは、そのまま動く。既存のサンプルの `.s` が変わらないことを確かめる
- parse・compile・意味論エラー：1.1〜1.7 の各項目
- 結合テスト：冒頭の例、いろいろな T と受け手、`unwrap` の失敗、`unwrap_or` の評価順、1〜4バイトの文字の `pop`、static の `String` の `pop`、`pop` の後の NUL、`find` の端の場合、`get` の範囲と境界
- Valgrind：`Option<String>` の `unwrap`・`unwrap_or`、`pop` と `push` の繰り返し
- `pop`・`find`・`get` を、乱数で作った文字列について Python の結果と比べる（手元で1回）
- サンプル `sample/samp086-0.sl`（冒頭の例）を追加する

## 5. スコープ外（将来の課題）

- `expect("...")`、クロージャが要る `map`・`unwrap_or_else` など（1.1）
- 文字を探す `s.find('a')`（1.6）、末尾から探す `rfind`、`contains`・`starts_with`・`split` など
- 配列・スライスの `get(i)`・`get(a..b)`（step087）
- `char::from_u32`・`checked_sub`・`try_from`・`str::from_utf8`（1.8）
- `if let`・`?`（step085 の 5）
