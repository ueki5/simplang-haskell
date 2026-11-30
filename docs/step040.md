# C の関数の呼び出し（`extern "C"` ブロック）における設計上の考慮点

これまで、simplang から C の関数（libc の `putchar`・`labs` など）を呼ぶ方法が無かった。ランタイムのエラー処理と main の結果表示がコンパイラの生成コードの中で `puts`・`exit`・`printf` を呼ぶだけで、ユーザーのソースからは呼べなかった。そのため、7個以上の引数のスタック渡し（step031）が、C でコンパイルされた関数を呼ぶ側として ABI 互換であることも確かめられていなかった（backlog「C の関数の呼び出し（`extern "C"` 相当の宣言）」、出典 step031）。

step039 で fn のシグネチャが呼び出すシンボル名を持つようになったので、今回、Rust と同じ `extern "C"` ブロックで C の関数を宣言し、**マングリングしない C の名前で呼び出せる**ようにする。

```
extern "C" {
    fn putchar(c: i32) -> i32;
    pub fn labs(x: i64) -> i64;
}

fn main() -> i64 {
    putchar(72);
    putchar(105);
    putchar(10);
    labs(-5)
}
```

```
$ ./prog
Hi
5
```

生成するアセンブリでは、宣言した名前のまま `call  putchar` となり、リンク時に libc の関数に解決される。

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| 構文 | `extern "C" { … }` のブロックの中に、本体の無い fn の宣言（`fn putchar(c: i32) -> i32;`）を並べる（Rust と同じ）。トップレベルに何個でも書け、ほかの定義と混ぜてよい。空のブロックも可 |
| ABI の文字列 | `"C"` だけを受け付ける。ほかの文字列は `unsupported ABI: "Rust"`、省略は `expected ABI string after extern` |
| `pub` | ブロックの中の宣言ごとに付けられ、pub の宣言は import したソースからも呼べる（fn と同じ規則）。ブロック全体への `pub extern "C" { … }` はエラー（Rust と同じ） |
| シンボル名 | 宣言した名前そのまま（マングリングしない）。`.globl` は出さず、未定義の外部参照としてリンカが解決する |
| 名前空間 | fn・const・static と共有する。同じソースの fn・const・static との同名、同じ名前の二重の宣言はエラー。`main` は宣言できない（`cannot declare main in extern block`） |
| 使える型 | 仮引数：整数型（i32・i64・u32・u64・usize）・bool・ポインタ。戻り値：それらと `()`。スライス・配列・`()` の仮引数はエラー（`type not allowed in extern function signature: &[i64] (f)`） |
| 引数の渡し方 | simplang の fn の呼び出しと同じ（SysV AMD64 ABI。7個目以降はスタック渡し、call の時点で 16 バイト境界） |
| 戻り値の正規化 | call の直後に 64bit の正規形へ揃える：i32 は符号拡張、u32 はゼロ拡張、bool は下位 8bit のゼロ拡張、`()` は値を捨てて 0 を積む。64bit の型（i64・u64・usize・ポインタ）はそのまま |
| unsafe | 書かない（simplang に unsafe が無い。1.2） |
| 可変長引数 | 対象外（`printf` などは宣言できない） |
| リンク | 従来どおり gcc の既定のライブラリ（libc）だけ。宣言した関数が見つからなければリンカのエラー（`gcc failed: …undefined reference to 'f'`） |
| 逆方向 | simplang の fn をマングリングしない名前で C へ公開すること（Rust の `#[no_mangle] extern "C" fn`）は行わない。C からは従来どおり `_SL…` の名前で呼ぶ |

## 1. 考慮点

### 1.1 extern ブロックか、1つずつの宣言か

| 選択肢 | 評価 |
|---|---|
| **extern ブロック（採用）** | Rust と同じ形（`extern "C" { fn f(); fn g(); }`）。同じライブラリの関数をまとめて宣言できる |
| 1つずつの宣言（`extern "C" fn f();`） | パーサの変更は少し小さい。しかし Rust では `extern "C" fn f() { … }` は「C の呼び出し規約で定義する fn」（逆方向）を意味し、本体の無い形は書けない。同じ見た目で意味が変わるのを避ける |

### 1.2 unsafe を要求しない

Rust では、extern ブロックの関数の呼び出しは `unsafe` の中でしか書けない（Rust 2024 ではブロックにも `unsafe extern "C"` と書く）。C の関数は Rust の型や借用の規則を守る保証が無いためである。

simplang には unsafe の概念が無く、ポインタの読み書きもすでに検査なしで行える（step012・020）。extern の呼び出しだけに unsafe を要求しても一貫しない。unsafe を入れるなら、ポインタの操作も含めた言語全体の論点として扱うべきなので、今回は要求しない。

### 1.3 ABI の文字列を必須にする

Rust では `extern { … }` と文字列を省略すると `"C"` になる。simplang では、呼び出し規約が C であることを読み手に明示させるため、省略をエラーにする。`"C"` 以外（`"Rust"`・`"system"` など）は、対応する呼び出し規約が無いのでエラーにする。

### 1.4 戻り値の上位ビットを揃える

simplang の操作スタックの値は、常に 64bit の正規形（i32 は符号拡張、u32 はゼロ拡張、bool は 0/1）である前提で、比較・算術の命令を選んでいる（step017・018）。simplang の fn どうしなら、呼ばれた側が正規形を返すので問題が無い。

一方 SysV AMD64 ABI では、C の関数の戻り値は型の幅の分しか意味を持たない。

| C の戻り値の型 | 意味を持つ部分 | %rax の上位ビット |
|---|---|---|
| `int`・`unsigned int` | `%eax` | 不定 |
| `_Bool` | `%al` | 不定 |
| `long`・ポインタ | `%rax` | — |
| `void` | なし | 不定 |

そのため、extern の関数を呼んだ直後に正規形へ揃える。

| simplang の戻り値の型 | 揃える命令 |
|---|---|
| i32 | 符号拡張（既存の `ISext32`。`cltq`） |
| u32 | ゼロ拡張（既存の `IZext32`） |
| bool | 下位 8bit のゼロ拡張（新しい命令 `IZext8`。`movzbl %al, %eax`） |
| `()` | 値を捨てて 0 を積む（`IPop`・`Push 0`） |
| i64・u64・usize・ポインタ | 不要 |

引数の側は、C の関数が型の幅の分しか見ないので、正規形のまま渡してよい（i32 の値は `%edi` の下位 32bit として正しく読まれる）。

### 1.5 使える型

C に対応する型が無いものは、宣言できないようにする。

- スライス `&[T]`：simplang では2スロット（先頭のポインタと長さ）の値で、C に対応する型が無い。ポインタ（`&T`・`&[T; N]`）と長さを別々の引数で渡せばよい
- 配列：simplang の fn と同じく値として渡せない（既存の規則）
- `()` の仮引数：C に対応する型が無い。戻り値の `()` は C の `void` に当たるので使える

bool は C の `_Bool`（`<stdbool.h>` の `bool`）に当たる。

### 1.6 名前空間と import

extern の宣言は、fn・const・static と同じ名前空間に置く。呼び出しの書き方は simplang の fn と同じで、名前解決・型検査もシグネチャの表（`FnSigs`）をそのまま使う。

- pub の宣言は、fn と同じく import したソースから呼べる。ライブラリのソースで C の関数をまとめて宣言し、使う側はそれを import できる
- 2つの import 先が同じ名前の pub の extern を宣言すると、既存の規則どおり同名の衝突エラーになる。同じシグネチャなら共存させる案もあるが、規則が複雑になるので見送る
- ランタイムが呼ぶ `puts`・`exit` を extern で宣言して呼んでもよい。同じ libc の関数を指すだけである。ユーザーの fn は step039 でマングリングされるので、ランタイムと衝突することもない
- `main` は C のランタイムから呼ばれる入口なので、extern として宣言できない

### 1.7 見送った事項

- 可変長引数（`fn printf(fmt: &u8, ...) -> i32;`）：可変長引数の関数を呼ぶときは `%al` にベクトルレジスタの個数を入れる必要がある。また、文字列（`u8` や文字列リテラル）が無いので、`printf` や `puts` に渡す値をまだ作れない
- 自作の C のコードとの一括処理（`simplang main.sl util.o -o prog`）と、`-lm` のようなライブラリの指定：今回は入力の規則を変えない。自作の C は、`-c` で作った .o と gcc で手動でリンクする
- 逆方向（simplang の fn をマングリングしない名前で C へ公開する）：行わない

## 2. 構文・AST

```
item         ::= 'pub'? (fn-decl | const-decl | static-decl) | extern-block
extern-block ::= 'extern' STRING '{' extern-fn* '}'
extern-fn    ::= 'pub'? 'fn' IDENT '(' (IDENT ':' type (',' IDENT ':' type)*)? ')' ('->' type)? ';'
```

- キーワード `extern` を追加する（トークン `TExtern`）
- AST に `data ExternFn = ExternFn Visibility String [(String, Type)] Type`（公開範囲, 名前, 仮引数, 戻り値の型）を加え、`Program` にフィールド `progExterns :: [ExternFn]` を追加する
- 仮引数の列と戻り値の型は、fn の定義と同じパーサを使う（`->` の省略は `()`）
- 本体（`{`）を書くと `expected ';' after extern function declaration`

## 3. コンパイラ・コード生成

- `FnSig` にフィールド `fsExtern :: Bool` を加える。extern の宣言は `fsSymbol` が宣言した名前そのまま、`fsExtern = True`
- `buildFnSigs` は fn の定義と extern の宣言の両方から `FnSigs` を作り、名前の重複・`main`・型の制限を検査する
- 呼び出し（`Call`）は、`fsExtern` なら `ICall` の直後に戻り値を揃える命令を付ける（1.4）
- 新しい命令 `IZext8`（最上段の値の下位 8bit をゼロ拡張する）を追加する。テスト用のスタック VM（`run`）にも追加する
- extern の宣言は fn の本体を持たないので、`cmFns` にも `cmPublic`（`.globl`）にも入れない
- import したソースの pub の extern は、`publicNames` を通して fn と同じく取り込む

## 4. 移行

- `Program` にフィールドが増えるので、`Program` を位置引数で組み立てている既存のテストに `[]` を足す。`-p`（`.slp`）の出力に `progExterns` が加わる
- 既存のソースの意味は変わらない。`extern` がキーワードになるので、`extern` という名前の変数・fn は書けなくなる（既存のサンプル・テストには無い）
- 新機能のサンプルとして `sample/samp040-0.sl`（冒頭の例）を追加する

## 5. テスト

- 字句・パース：`extern` のトークン、複数の宣言・`pub`・空のブロック・ほかの定義との混在、各種のパースエラー
- compile：マングリングしない `ICall`、戻り値の型ごとの正規化の命令、`cmFns`・`cmPublic` に入らないこと
- 意味論エラー：使えない型、`main` の宣言、同名の定義、引数の型・個数の誤り
- ドライバ：pub の extern の import、非公開の extern は import 先から使えないこと、未定義の関数のリンクエラー
- 結合テスト（gcc で実行）：
  - libc の `putchar`・`labs`・`abs`（負の値の符号拡張）
  - 自作の C の関数（`gcc -c` で作った .o を、`-c` で作った simplang の .o と gcc でリンク）：9個の引数のスタック渡し（step031 で確かめられていなかった、呼び出し側の ABI 互換）、上位ビットが不定になる `int`・`unsigned int`・`_Bool` の戻り値の正規化

## 6. スコープ外（将来の課題）

- 可変長引数の C の関数（`printf` など）
- 文字列（`u8`・文字列リテラル）。C の文字列を受け取る関数（`puts` など）に渡す値が作れない
- 一括処理での .sl と .o（自作の C のコード）の混在、`-l` によるライブラリの指定
- `unsafe`（extern の呼び出しやポインタの操作を unsafe の中に限る）
- 同じ C の関数を pub で宣言した import 先どうしの共存
- simplang の fn をマングリングしない名前で C へ公開すること（行わない）
