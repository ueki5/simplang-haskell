# 構造体の static における設計上の考慮点

**static の型に、構造体・構造体を要素に持つ配列・構造体へのポインタを書けるようにする**。これまでは `invalid type for static: S` のエラーだった（step053 1.6）。backlog の構造体③（static・ソースをまたぐ `pub struct`）のうち static だけを扱い、`pub struct` は次の step に分ける（1.1）。

```
struct Point { x: i64, y: i64 }
struct Item { id: u8, pos: Point, next: &Item }

static ORIGIN: Point = Point { x: 1, y: 2 };
static PX: &i64 = &ORIGIN.x;                     // フィールドのアドレスの定数
static ITEMS: [Item; 2] = [
    Item { id: 1, pos: Point { x: 3, y: 4 }, next: &ITEMS[1] },
    Item { id: 2, pos: Point { x: 5, y: 6 }, next: &ITEMS[1] }    // 自分を指して終端とする
];

fn sum(p: &Item) -> i64 {
    let s = p.pos.x;
    while p != p.next { p = p.next; s = s + p.pos.x; }
    s
}

fn main() -> i64 {
    *PX = 10;                        // ORIGIN.x が 10 になる
    ORIGIN.y = ITEMS[0].pos.y;       // 4
    let o = ORIGIN;                  // 写し
    sum(&ITEMS[0]) * 100 + o.x + o.y   // 8 * 100 + 10 + 4 = 814
}
```

## 0. 方針として確定した事項

| 項目 | 決定内容 |
|---|---|
| static の型 | 従来の型に、構造体 `Point`、構造体を要素に持つ配列 `[Point; N]`、構造体へのポインタ `&Point` を加える |
| 初期値 | 構造体リテラル。各フィールドの値は、その型の static の初期値に書けるもの（定数式・アドレスの定数・配列リテラル・構造体リテラル） |
| フィールドの過不足 | fn の中のリテラルと同じ検査・同じエラー |
| アドレスの定数 | `&X`・`&T[i]` に加え、`&S.x`・`&T[i].pos.x`・`&S.items[i]` のようにフィールドをたどれる。自分自身や、後で定義する static も指せる |
| 読み書き | ローカルの構造体と同じ（`S.x`、`S = e;`、`&S`、コピー、値渡し・値返し） |
| const | 構造体は従来どおり書けない（const はメモリを持たないスカラーの値） |
| pub static | 型に構造体を含むものはエラー。`pub struct` の step で対応する |

## 1. 考慮点

### 1.1 `pub struct` と分ける理由

| | static | `pub struct` |
|---|---|---|
| 変える場所 | 初期値の評価（`evalStatic`）、`StaticData`、`.data` の出力 | パーサ、import の処理（Driver）、型の名前の解決 |
| 主な論点 | 幅の異なる値とパディングをどう出力するか | 別のソースにある同名の構造体をどう区別するか、非公開の型を pub の fn に書いたときの扱い |

変更箇所がほとんど重ならず、互いに依存もしない。まとめると論点の多い大きな step になるので、変更の小さい static を先に行う。

### 1.2 初期値の表現

現在の `StaticData` は「シンボル名・要素の幅・値の列」で、すべての値が同じ幅であることを前提にしている。構造体では幅の異なる値が並び、間にパディングが入る。

| 選択肢 | 評価 |
|---|---|
| **値ごとに幅を持たせ、パディングも列の要素にする（採用）** | `.data` の並びをそのまま表す。codegen は構造体を知らなくてよく、順に出力するだけで済む |
| 構造体の型と値の木を codegen へ渡す | codegen が構造体の表を引いて配置を計算する必要があり、配置の知識が2か所に分かれる |
| すべてバイト列にする | アドレスの定数（リンク時に決まる）を表せない |

`StaticData` は（シンボル名, アラインメント, 値の列）とし、列の要素は「幅つきの値」か「n バイトのパディング」とする。評価では、まず末端の値を（先頭からのオフセット, 幅, 値）の列として求め、最後にオフセットの隙間をパディングで埋める。末尾のパディングも、構造体の大きさまで埋める。

codegen は、同じ幅の値が続く間は1行にまとめて出力する（`.quad 1, 2`）。こうすると、従来の static の出力は1文字も変わらない。

```
    .balign 8
_SL4main5ITEMS:
    .byte 1
    .zero 7
    .quad 3, 4, _SL4main5ITEMS+32
    .byte 2
    ...
```

### 1.3 評価の順序

static の評価には構造体の配置が要り、構造体の配置には const が要る（フィールドの配列の長さ）。const は構造体に依存しないので、**const → 構造体の配置 → static** の順なら循環しない。現在は `buildGlobals` が const と static を続けて評価した後に `buildStructs` を呼んでいるので、`buildGlobals` の中で const の評価の後に `buildStructs` を呼ぶ形に改める。

import 先のソースの処理（Driver の `importedSigs`）も同じ関数を使うので、非公開の構造体の static を持つソースも、そのまま import できる。

### 1.4 フィールドの順序

構造体リテラルのフィールドは任意の順に書ける。fn の中では書いた順に評価するが、static の初期値は定数式で副作用が無いので、順序は結果に影響しない。`.data` には宣言順（オフセットの順）に並べる。

### 1.5 自分や互いを指す static

アドレスの定数はシンボル名とオフセットで表し、値を評価しないので、`&ITEMS[1]` のように自分自身を指しても、2つの static が互いを指しても循環にならない。

これで、`struct Node { next: &Node }` の最初の1個（step053 では `extern "C"` の `malloc` で用意していた）を static で作れる。「何も指さない」ことを表す値が無いのは変わらず、終端は上の例のように自分を指すか、番兵の static を指して表す。

### 1.6 fn の中での読み書き

`S.x` の読み書き・コピー・値渡しは、場所の式とコピーの仕組み（step052〜054）が static の先頭アドレスを扱えるので、追加の対応は要らない見込み。結合テストで確かめる。`S.p = &ローカル;` は、既存の検査（左辺をたどって static に行き着く代入）で `cannot store reference to local variable in static: S` になる。

### 1.7 pub static

`pub static S: Point` を別のソースから参照すると、型の名前 `Point` だけが渡り、参照する側の同名の別の構造体と取り違える（step053 1.6 の pub の fn と同じ問題）。`&Point` も含めてエラーにし、`pub struct` の step でまとめて許す。

## 2. 構文・AST

変更なし。

## 3. コンパイラ・コード生成

| 箇所 | 変更 |
|---|---|
| `StaticInit`・`StaticData` | 値ごとの幅とパディングを持たせる（1.2） |
| `buildGlobals` | 構造体の定義を受け取り、const → `buildStructs` → static の順に評価して、構造体の表も返す（1.3）。static の型に構造体を許し、pub static では拒否する |
| `evalStatic` | 末端の値をオフセット付きで求める。構造体リテラルに対応し、最後にパディングを埋める |
| `evalAddrConst` | 場所に `Field` を足し、要素の大きさを構造体の表から求める |
| `compileStructLit` | フィールドの過不足・重複の検査を関数に切り出し、`evalStatic` と共用する |
| `compile`、`Driver.importedSigs` | `buildGlobals` の新しい引数・戻り値に合わせる |
| `CodeGen.dataSection` | 幅の同じ値をまとめて出力し、パディングを `.zero` で出力する |

中間命令・VM は変更なし。

## 4. エラーメッセージ

| 状況 | エラー |
|---|---|
| フィールドの不足・重複・未知 | fn の中と同じ（`missing field in Point: y` など） |
| 別の構造体のリテラル | `type mismatch: expected Point, found Size` |
| 構造体の static に、リテラル以外（別の static など）を書く | `initializer of S is not a constant expression` |
| フィールドの値が定数式でない | `initializer of S is not a constant expression` |
| アドレスの定数で未知のフィールドを参照 | `no field named z in Point` |
| 構造体を含む型の pub static | `struct type is not allowed in pub static: Point (S)` |
| const の構造体 | 従来どおり `invalid type for constant: C` |

## 5. テスト・移行

- 構造体の static がエラーではなくなる。このエラーを期待する step053 のテストを書き換える
- `StaticData` の形が変わるので、static の初期値を検査する既存のテストと、`-i` の出力（`.sli`）の static の部分が変わる
- 既存のソースの意味と生成コードは変わらない（全サンプルの `.s` を main の版と比べて確かめる）
- compile・意味論エラー・codegen・結合テスト・Driver のテストを追加する。結合テストには、幅の混在とパディング（末尾を含む）、入れ子、配列のフィールド、構造体の配列と `[e; N]`、アドレスの定数（フィールド・自分自身・互いを指すもの）、コピー・値渡し・値返し、フィールドへの書き込みを含める
- サンプル `sample/samp055-0.sl` を追加する

## 6. スコープ外（将来の課題）

- ソースをまたぐ `pub struct` と、pub の fn・pub static での構造体の使用（次の step）
- 構造体の const
- 何も指さないポインタ（`Option<&T>` に当たる仕組み）
- スライス・`&str` のフィールドと static（2スロットの値の間接読み書き）
