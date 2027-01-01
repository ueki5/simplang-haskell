# String の導入における設計上の考慮点

ヒープ上の文字列を所有する型 `String` を加える（backlog 0 の「文字列の比較・`String`・enum・`Vec<T>`」の2番目）。

この step で作るのは、`String` を**作る・写す・読む**ところまでである。追記・連結は step079、自動解放は step080、構造体のフィールド・配列の要素に置くことは step081 で扱う。

```
fn label(n: i64) -> String {
    if n < 0 { "負".to_string() } else { String::from("0以上") }
}

fn width(s: &str) -> i64 {
    let n = 0;
    for c in s.chars() { n = n + 1; }
    n
}

fn main() -> String {
    let a = label(-5);
    let b = a;                         // 中身を複製する。a もそのまま使える
    a = label(5);                      // b は変わらない
    if b == "負" && a != b && width(&a) == 3 { a } else { String::new() }   // 0以上
}
```

（`//` は説明用。simplang のソースにコメントは書けない）

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| コピーの意味 | 代入・`let`・値渡し・値返しで、中身ごと複製する（C++ の `std::string` と同じ。1.1） |
| 表現 | `{先頭アドレス, 長さ, 容量}` の 24 バイト。配列・構造体と同じ「メモリ上で扱う型」とする（1.2） |
| 作り方 | `String::new()`・`String::from(s)`・`s.to_string()`（s は `&str`） |
| `"abc"` から `String` への暗黙の変換 | しない（`let s: String = "abc";` は型エラー。Rust と同じ） |
| `&String` から `&str` への変換 | 期待型が `&str` の箇所で行う（1.4） |
| メソッド | `as_str()` と、`&str` のメソッド（`len`・`as_ptr`・`as_bytes`・`is_char_boundary`・`chars`）。部分文字列 `&s[1..3]` は `&str` |
| `clone()` | 入れない。`let b = a;` が同じ意味になる |
| 比較 | `String` どうし・`String` と `&str` で、6つの演算子が使える（1.5） |
| 文字列の終わり | 長さ `len` で決まる。加えて、C へ渡すときのために、中身の後に NUL を1バイト置く（1.3） |
| 置ける場所 | ローカル変数・仮引数・戻り値（main を含む）・一時値・static。ポインタ `&String` はどこにでも置ける（1.6） |
| 解放 | しない。プログラムの終了まで残る（step080 で自動解放を入れる） |
| 確保の失敗 | `memory allocation failed` を出力して終了コード 1 |

## 1. 考慮点

### 1.1 コピーで中身を複製する

| 選択肢 | 評価 |
|---|---|
| **コピーで中身を複製する（採用。C++ の `std::string`）** | 構造体・配列を常にコピーする今の規則と揃う。写した後は互いに影響しない。確保と複製が暗黙に起きるので、大きな文字列は `&String`・`&str` で渡す |
| ムーブ（Rust） | 確保は明示的になるが、分岐・ループをまたぐ「ムーブ済み」の検査が要る。`String` を含む構造体だけ、コピーできない例外になる |
| 24 バイトだけを写し、中身は共有する | 追記で再確保すると、もう一方が古い領域を指す。自動解放を入れると二重解放になる |

CLAUDE.md の「言語仕様に迷ったら Rust の仕様に合わせる」の例外である。この step で CLAUDE.md に「ヒープを持つ値は C++ と同じく、コピーで中身を複製し、自動で解放する」と書き添える。

後からムーブへ変えるのは難しい（コピーした後の元の変数を使うソースがエラーになる）ことを承知で決める。

**複製する場合・しない場合**は、コピー元が場所か一時値かで決まる。

| コピー元 | 扱い |
|---|---|
| 場所（変数・`*p`） | 中身を複製する |
| 一時値（関数の戻り値・`String::from` など） | 書き込み先へ直接作る。いったん一時領域に作ったもの（代入の右辺）は 24 バイトだけを写す。一時値はほかから使われないので、複製は要らない |

値渡しでは、呼び出し側が一時領域に作った値（変数なら複製）を、呼ばれる側が 24 バイトだけ写して受け取る。今の配列・構造体の値渡しの2回の写し（step050）のうち、複製は1回で済む。

代入 `a = b;` は、右辺を複製し終えてから a に書き込むので、`a = a;` も正しく動く。

返すローカル変数（`fn f() -> String { let s = …; s }`）は、この step では複製する。関数を抜ける変数なので複製は省けるが、利用者からは見えない違いであり、変数の寿命を扱う step080 で行う。

### 1.2 表現

`{ptr, len, cap}` の順に置く。配列・構造体と同じく `isAggregate` とすると、一時領域への作成・値渡し・sret・ブロックや if の値が、既存の仕組みのまま使える。先頭の2つは `&str` と同じ並びなので、`&String` から `&str` への変換は、アドレスの先の2スロットを読む `LoadIndSlots 2` だけでよい。

| 選択肢 | 評価 |
|---|---|
| **専用の型 `TOwnedStr` を加える（採用）** | コピーの意味・比較・メソッドが構造体と異なるので、型で区別する |
| 組み込みの構造体 `TStruct "String"` とする | 配置は流用できるが、コピー・比較・フィールドの参照のそれぞれで名前を見て分けることになる |
| 操作スタックに3スロットで積む | 値の途中の状態がメモリに無く、step080 で解放する対象を追いにくい |

### 1.3 確保と複製

複製は、ファイルごとに1つだけ出力するランタイムの関数 `.Lbuf_clone(元のアドレス, 要素数, 書き込み先, 要素の大きさ)` で行う。`malloc` で確保し、中身を写し、書き込み先に3つの値を入れる。`String::from`・`to_string` と、変数のコピーの両方に使う。

- 要素の大きさを引数に取るのは、`Vec<T>`（step085 の予定）と共用するため。`String` では 1
- 呼び出しは既存の `ICall` で行う。スタックの 16 バイト境界への調整を、そのまま使える
- 使うファイルにだけ出力するので、`String` を使わないソースの生成コードは変わらない
- 長さ 0 なら確保しない。先頭アドレスは読み取り専用の領域にある空文字列を指し、容量は 0 とする。**容量 0 は「解放するものが無い」ことを表す**（step080 で使う）

**末尾の NUL**：1バイト多く確保し、末尾に NUL を置く（長さ・容量には含めない）。C の「NUL までが文字列」という意味ではない。`len()`・比較・複製・`for` はすべて長さを使い、途中に `\0` を含む文字列も正しく扱う。NUL が意味を持つのは、`as_ptr()` を C の関数へ渡すときだけである。文字列リテラル（step044）と同じ形。

| 選択肢 | 評価 |
|---|---|
| **常に NUL を付ける（採用。C++ の `std::string` と同じ）** | `puts(s.as_ptr())` が、文字列リテラルと同じように動く。付けないと、コンパイルは通るのに確保した領域の外まで読む |
| 付けない（Rust と同じ） | C に渡すには別の手段（`CString`）が要る |

部分文字列 `&s[..3]` が NUL 終端でないことは、リテラルの場合と同じ。

要素の大きさ 1・4・8・24 バイト、要素数 0〜39 の乱数の列10万回で、中身・末尾の NUL・確保した範囲の外を読み書きしないことを AddressSanitizer で確かめた。

### 1.4 `&String` から `&str` への変換

`&[T; N]` から `&[T]` への変換（step032）と同じ仕組みにする。期待型が `&str` の箇所（型注釈のある let・代入・実引数・戻り値など）と、`&str` との比較で行う。変換しないと、`&str` を受け取る関数に `f(s.as_str())` と書く必要がある。

`&[u8]` への変換はしない（`s.as_bytes()` と書く。`&str` と同じ）。

メソッドの受け手は、`String`・`&String` のどちらでもよい（1段だけ自動で参照外しする）。

### 1.5 比較

どちらか一方が `String` か `&str` で、他方が `String`・`&String`・`&str` なら、両辺を `&str` として step077 の命令で比べる。ただし `&String` どうしは、ほかのポインタと同じくアドレスの比較とする（スライスと配列へのポインタの関係と同じ）。

| 左辺と右辺 | 比較の内容 |
|---|---|
| `String` と `String`・`&str` | 中身 |
| `&String` と `&str` | 中身 |
| `&String` と `&String` | アドレス |
| `String` と `&String` | 型エラー（`s == *p` と書く。Rust と同じ） |

`String` と `&str` の大小比較は Rust では書けないが、意味がはっきりしているので許す。

### 1.6 置ける場所

配列の要素・構造体のフィールドに置くと、`IMemCopy` で写す今の配列・構造体のコピーでは中身が共有されてしまう。要素ごとの複製は step081 で扱うので、それまではエラーにする。スライス `&[String]` も、指す先の配列を作れないので同じくエラーにする。

**static** には置ける。中身は実行時に確保するものだが、初期値は、リテラルを直接指す容量 0 の値として実行ファイルに埋め込む（容量 0 は「解放するものが無い」ことを表す。1.3）。

```
static NAME: String = String::from("abc");   // ptr = リテラルのアドレス、len = 3、cap = 0
```

- 初期値に書けるのは、`String::new()`・`String::from("…")`・`"…".to_string()`（実引数・受け手は文字列リテラル）だけ
- 読み出してコピーすればヒープに複製され、代入すればヒープの値に置き換わる。プログラムの終了時には解放しない
- 初期値のままの中身へ書き込むと（`NAME.as_bytes()[0] = 65;`）、文字列リテラルと同じく異常終了する
- `&NAME`・`NAME.as_str()` は fn から返せる。ただし後で `NAME` へ代入すると、（step080 から）解放済みの領域を指すことがある

const は整数の値を1つ持つ作りなので、`&str` と同じく書けない（従来の `invalid type for constant: S`）。extern の仮引数・戻り値の型にも書けない。

`&String` は普通のポインタなので、フィールド・要素にも置ける。

**main の戻り値**は `String` を許し、`&str` と同じ書式で表示する。`main -> &str` でローカルの `String` を指す `&str` を返すと、step080 で解放した後に表示することになるため、代わりの書き方として先に用意しておく。

### 1.7 指す先が無くなる `&str`

これまで `&str` は、文字列リテラルの中だけを指していたので、fn から返しても static に入れても安全だった。`String` の中を指す `&str` は、元の `String` が解放されると無効になる。step080 で解放を入れたときに受け付けるソースが変わらないよう、検査はこの step で入れる。

1. **ローカルの `String` を指す値を返す・static に入れる**：`&s`・`&s[1..]`・`s.as_str()`・`s.as_bytes()`・`s.as_ptr()`（s はローカル変数・仮引数の `String`）を直接返すと、従来の `cannot return reference to local variable: s` とする。static への代入も同じ
2. **一時値を指す値を変数に入れる・返す**：`let t = label(1).as_str();` は `cannot keep reference to a temporary value` とする（let・代入・return・fn の末尾式）。式の途中で使い切る `label(1).len()`・`puts(label(1).as_ptr());`・`label(1).as_str() == "x"`・`width(label(1).as_str())` は書ける（Rust・C++ と同じ）

どちらも、式の形だけを見る簡易検査である。中間変数や関数を経由した場合（`let t = s.as_str(); t` を返す、`let t = id(label(1).as_str());`）は検出しない（backlog 1.5 と同じ）。

**main も 1 の検査の対象にする**。従来の検査は main を除いているが、`String` を指す `&str` を返すと step080 で解放後の表示になるので、`String` の場合だけ対象とする。

`&f()`（一時値のアドレス）・`&f()[1..]`（一時値の部分文字列）は、配列・構造体と同じく従来どおりエラー。

### 1.8 `::` の構文

字句に `::` を加え、式 `型名::名前(実引数)` を `PathCall 型名 名前 実引数` とする。この step で使えるのは `String::new`・`String::from` だけで、それ以外はコンパイル時のエラーにする。`Vec::new()` も同じ形で加えられる。実引数の無い `Color::Red`（enum）は、step082 で構文を1つ足す。

モジュールの修飾名（`util::add`）は扱わない（backlog 1.2）。

`String` は予約語ではなく、`str`・`char` と同じく変数名・関数名には使える。型としては組み込みになるので、`struct String` は `cannot redefine built-in type: String` になる。

### 1.9 中身の書き換え

`s.as_bytes()[0] = b'X';` のような書き込みは、文字列リテラルと違って `String` では実際に書き換わる（ヒープは書き込めるため）。UTF-8 として正しくないバイト列も作れてしまう。`&` と `&mut` の区別が無いことによる問題なので防がず（step071 1.1 と同じ）、仕様に書く。

## 2. 変更箇所

| 箇所 | 変更 |
|---|---|
| 字句・構文（`Parser.hs`） | `::`（`TPathSep`）、`PathCall`、型 `TOwnedStr`（名前は `String`。`TString` は文字列リテラルのトークンの名前なので避ける） |
| 型の基本（`Compiler.hs`） | `stackBytes` 24・`alignOf` 8・`isAggregate`・`typeName` |
| 置ける場所の検査 | 配列・スライスの要素（型注釈と、型注釈の無いリテラル）、フィールド |
| `evalStatic` | `String` の初期値（1.6） |
| `compileAggregateCopy` | `String` のコピー元が場所なら `.Lbuf_clone`、一時値なら `IMemCopy` |
| `compileAggregateInto`・`aggregateOperand` | `String` を返す `PathCall`・`to_string()` を、関数呼び出しと同じく一時値として扱う |
| `compileExprTyped` の入口 | 期待型が `&str` のときの `&String` からの変換 |
| `operandType`・`compileCompare` | 1.5 の組み合わせ |
| メソッド・部分文字列・`chars()` の受け手 | `String`・`&String` を `&str` として読む |
| `isLocalRef` など | 1.7 の検査 |
| main の戻り値 | `String` を作ってから先頭の2スロットを読み、`&str` と同じエピローグで表示する |
| `CodeGen.hs` | `.Lbuf_clone`・空文字列・確保の失敗のエラー処理（使うファイルにだけ出力） |

中間命令は増やさない（`ICall`・`LoadIndSlots`・`IMemCopy` で足りる）。

## 3. エラーメッセージ

| 状況 | エラー |
|---|---|
| `let s: String = "abc";` | `type mismatch: expected String, found &str` |
| 配列・スライスの要素 | `String cannot be used as an array element` |
| 構造体のフィールド | `String cannot be used as a struct field: name` |
| static の初期値がリテラルから作った `String` でない | `initializer of S is not a constant expression`（従来と同じ形） |
| const | 従来の `invalid type for constant: S` |
| extern の仮引数・戻り値 | 従来の `type not allowed in extern function signature: String (f)` |
| 一時値を指す値を変数に入れる | `cannot keep reference to a temporary value` |
| ローカルの `String` を指す値を返す | `cannot return reference to local variable: s` |
| 未知の関数・型 | `no function named foo for type String`・`no associated function: Foo::new` |
| 実引数の個数 | `wrong number of arguments for String::from: expected 1, found 0` |
| `struct String` | `cannot redefine built-in type: String` |
| 確保の失敗（実行時） | `memory allocation failed`（終了コード 1） |

## 4. テスト・移行

- 型名 `String` の構造体を定義しているソースだけがエラーになる（サンプルには無い）。それ以外は意味も生成コードも変わらない（全サンプルの `.s` を main の版と比べて確かめる）
- 追加するテスト
  - 字句・構文：`::`、`PathCall`
  - compile・codegen：場所からのコピーは `.Lbuf_clone`、一時値からは複製しないこと、`String` を使わないファイルに出力しないこと
  - 意味論エラー：3 の表、1.7 の書ける形・書けない形
  - 結合
    - コピーの独立性：let・代入（`a = a;` を含む）・値渡し・値返し・`*p = s;`・ブロック・if の後、一方を `as_bytes()` で書き換えても他方が変わらないこと
    - 複製の回数：`malloc` の回数で、一時値を複製していないことを確かめる
    - static：初期値・コピー・代入・fn からの書き換え
    - 空文字列、ASCII 以外、途中に NUL を含む文字列、`puts(s.as_ptr())`
    - 変換・比較（1.5 の表）・メソッド・部分文字列・`for`、左から1回ずつ評価すること
    - 7個以上の引数、再帰、別のソースの pub fn との受け渡し、main の戻り値
    - 確保の失敗：使えるメモリを制限して実行する
- サンプル `sample/samp078-0.sl`（冒頭の例）を追加する

## 5. ドキュメントの更新

- `CLAUDE.md`：設計の規約に、Rust に合わせない例外を書き添える（1.1）
- `docs/language.md`：3 の型の表、4.7 の `PathCall`、5.4 の main の戻り値、6.2 に `String` の節、9 の C への渡し方
- `docs/architecture.md`：型・AST、`String` のコピー、`.Lbuf_clone`
- `docs/backlog.md`：0 の順序の 2 を実現済みにし、6 を追記する

## 6. スコープ外（将来の課題）

- 追記・連結（step079）、自動解放と、返すローカル変数の複製を省くこと（step080）、フィールド・要素に置くこと（step081）
- `String` を含む配列・構造体の static（step081 とあわせて）
- 数値などから文字列への変換（Rust の `5.to_string()`・`format!`）
- 短い文字列をヒープに置かない最適化（C++ の SSO）
