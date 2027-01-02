# simplang-haskell 実装の全体像

コンパイラ本体の**現時点の**設計をまとめたもの。実装を変更したら必ず更新する。
言語仕様は `docs/language.md`、コマンドラインとビルドの仕様は `docs/cli.md`、各機能を導入した経緯は `docs/stepNNN.md` を参照。

## 1. パイプライン

```
ソース (.sl)
  → tokenize       (src/Parser.hs)    字句解析                     String → [Token]
  → parse          (src/Parser.hs)    再帰下降パーサ                [Token] → Program
  → compile        (src/Compiler.hs)  型検査 + 定数式の評価 + 中間命令列への変換    Program → [Instr]（fn ごと）+ static の初期値
  → codegen        (src/CodeGen.hs)   x86-64 AT&T 構文アセンブリ    [Instr] → String
  → gcc -c         (src/Driver.hs)    アセンブル                    .s → .o
  → gcc            (src/Driver.hs)    リンク（libc の printf/puts/exit と、extern "C" で宣言した関数を使う）  .o... → 実行ファイル
```

コンパイルはソースファイル単位で行い、他のソースの fn はシグネチャ（定義したソースのモジュール名でマングリングしたシンボル名を含む）だけを使って呼び出す（本体はリンク時に解決される）。他のソースの static は型とシンボル名だけを使って参照し、const は評価済みの値を取り込む。

## 2. モジュール

| ファイル | 責務 |
|---|---|
| `src/Parser.hs` | トークン・AST・型（`TypeOf`（`Type`/`TypeExpr`）/`Width`/`Signedness`）・構造体の定義（`StructDecl`）の定義、`tokenize`、`parse` |
| `src/Compiler.hs` | 中間命令 `Instr` の定義、シグネチャ表・グローバルの表・構造体の表の構築（定数式の評価を含む）、名前マングリング（`mangle`・`moduleName`）、型検査とIR生成（`compile`）、スタックVM（`run`） |
| `src/CodeGen.hs` | `Instr` → x86-64 アセンブリ（`codegen`） |
| `src/Driver.hs` | 入力の種類の判定、import の解決、各段階の実行と gcc 呼び出し、中間ファイルの管理（`build`） |
| `app/Main.hs` | コマンドライン引数の解析（optparse-applicative）と `build` の呼び出し |
| `test/Spec.hs` | Hspec のテストスイート（→ 9） |

依存は `Parser ← Compiler ← CodeGen ← Driver ← Main` の一方向。

## 3. 主要な型

```haskell
-- AST（src/Parser.hs）
data Program    = Program { progImports :: [FilePath], progGlobals :: [GlobalDecl], progFns :: [FnDecl], progExterns :: [ExternFn], progStructs :: [StructDecl], progEnums :: [EnumDecl] }
data FnDecl     = FnDecl Visibility String [(String, TypeExpr)] TypeExpr Body   -- 公開範囲, 名前, 仮引数, 戻り値型, 本体
data ExternFn   = ExternFn Visibility String [(String, TypeExpr)] TypeExpr      -- extern "C" の宣言：公開範囲, 名前, 仮引数, 戻り値型（本体なし）
type Body       = ([Stmt], Expr)                                        -- 文の列 + 末尾式（fn 本体・ブロック・if/while/for の本体）
-- Expr の with-block 式：Block Body（ブロック式）、If [(Expr, Body)] (Maybe Body)（if 式）、While Expr Body（while 式）、
-- For String ForIter Body（for 式：ループ変数, 取り出すもの, 本体。data ForIter = ForRange Expr RangeEnd Expr | ForEach Expr、
-- data RangeEnd = ExclusiveEnd | InclusiveEnd）
-- 部分スライスの範囲は SliceRange Expr (Maybe Expr) (Maybe (RangeEnd, Expr))（基底, 開始, 終了）で、`&a[1..3]` は AddrOf (SliceRange ..)
-- Stmt の SExprWithBlock Expr は、with-block 式を ';' 無しで文の位置に置いたもの（値は () でなければならない）
-- 型注釈は TypeExpr（SLet String TypeExpr Expr など）。繰り返し配列リテラルは ArrayRepeat Expr Expr（長さが定数式）
-- キャストの型（Cast Expr Type）は整数型だけなので、解決済みの Type で持つ
data StructDecl = StructDecl Visibility String [(Visibility, String, TypeExpr)]  -- 構造体の定義：公開範囲, 名前, フィールド（公開範囲, 名前, 型）
data EnumDecl   = EnumDecl Visibility String [(String, [TypeExpr])]     -- enum の定義：公開範囲, 名前, 列挙子（名前, 持つ値の型。宣言順。位置がタグ）
data Pattern    = PVariant String String [Maybe String] | PWild         -- match のパターン（enum 名, 列挙子名, 取り出す変数。_ は Nothing）。match 式は Match Expr [([Pattern], Body)]、enum の値 Color::Red は PathVar String String
-- String::from(e) と、値を持つ列挙子 Shape::Rect(3, 4) は PathCall String String [Expr]（型名, 関数・列挙子の名前, 実引数）
-- 構造体リテラルは StructLit String [(String, Expr)]、フィールドの参照は Field Expr String
data GlobalDecl = GlobalDecl Visibility GlobalKind String TypeExpr Expr -- 公開範囲, const/static, 名前, 型, 初期値
data GlobalKind = GConst | GStatic
data Visibility = Private | Public                                      -- pub の有無

-- 型
data Width      = W8 | W32 | W64            -- 整数のビット幅 = codegen のレジスタ幅（W8 は u8 の格納幅とシフト量の切り詰めにだけ使い、演算は 32bit）
data Signedness = Signed | Unsigned
data TypeOf n = TyInt Signedness Width      -- i32 / i64 / u8 / u32 / u64
          | TUsize | TBool | TChar | TUnit
          | TPtr (TypeOf n)                 -- &T（再帰的）
          | TArray (TypeOf n) n             -- [T; N]（長さの表現 n でパラメータ化。Functor/Foldable/Traversable を導出）
          | TSlice (TypeOf n)               -- &[T]（スライス。[T] 単独の型は持たない）
          | TStr                            -- &str（UTF-8 のバイト列への参照。&[u8] と同じ表現の別の型。str 単独の型は持たない）
          | TOwnedStr                       -- String（ヒープ上の文字列。メモリ上で扱う型）
          | TStruct String                  -- 構造体（名前だけを持ち、配置は Structs で引く。未知の型名もパース時はこれになる）
          | TEnum String [String]           -- enum（名前と、宣言順の列挙子。パース時は TStruct で、型の解決のときにこれになる）
          | TDataEnum String [String]       -- 値を持つ列挙子のある enum（中身は TEnum と同じ。メモリ上で扱い、配置は Structs で引く）
          | TOption (TypeOf n)              -- Option<T>（中の型を直接持ち、配置は中の型から計算する）
          | TVec (TypeOf n)                 -- Vec<T>（TOption と同じく中の型を直接持つ。メモリ上で扱う）
type Type     = TypeOf Int                  -- 長さを解決済みの型（コンパイラの内部・キャスト・サフィックス付きリテラル）
type TypeExpr = TypeOf Expr                 -- ソース上の型（長さが定数式。AST の型注釈）

-- コンパイラ（src/Compiler.hs）
data Loc     = LLocal Int | LStatic String | LConst Int   -- %rbp 相対オフセット / static のシンボル名 / const の値
type Env     = [Map String (Loc, Type)]     -- 変数名 → (場所, 型)。スコープのスタック（先頭が最内側、末尾がグローバル）
data StructDef = StructDef { sdFields :: [(String, Int, Type)], sdSize :: Int, sdAlign :: Int, sdPrivate :: [String], sdOwnsHeap :: Bool, sdVariants :: [(String, [(Int, Type)])] }  -- 構造体・値を持つ enum の配置：フィールドの (名前, オフセット, 型), 大きさ, アラインメント, 使えない（ほかのソースの非公開の）フィールド, String を含むか, 列挙子ごとの値の (オフセット, 型)（構造体では空）
type Structs = Map String StructDef         -- 構造体・値を持つ enum の名前（structKey）→ 配置
type StructFields = Map String TypeFields   -- 配置を決める前の、型を解決済みの中身
data TypeFields   = FieldsOfStruct [(Visibility, String, Type)] | FieldsOfEnum [(String, [Type])]  -- 構造体のフィールド / enum の列挙子と値の型
type TypeNames    = Map String Type         -- ソースに書かれた構造体・enum の名前 → 解決済みの型（TStruct・TEnum・TDataEnum。名前は structKey）
data StructScope  = StructScope { scNames :: TypeNames, scPrivate :: [String] }  -- あるソースから見える構造体・enum と、その中の自分の非公開のもの
data Decls   = Decls { dclSigs :: FnSigs, dclStructs :: Structs, dclTypeNames :: TypeNames }  -- 型推論・コンパイルで参照する宣言の表
data Imports = Imports { impSigs :: FnSigs, impGlobals :: Globals, impTypeNames :: TypeNames, impStructFields :: StructFields }  -- ほかのソースから取り込む定義
data Ctx     = Ctx { ctxDecls :: Decls, ctxEnv :: Env, ctxCursor :: Int, ctxLoop :: LoopCtx, ctxReturn :: ReturnCtx, ctxIterating :: [PlacePath] }  -- 文・式のコンパイルの文脈（ctxIterating は、外側の for がたどっている `String` の場所。LoopCtx は continue・break のラベルと、本体の外側のスコープの数・一時値の数。ReturnCtx は fn 名・戻り値の型・末尾ラベル・メモリ上で扱う戻り値の書き込み先）
data FnSig   = FnSig { fsParams :: [Type], fsRet :: Type, fsSymbol :: String, fsExtern :: Bool }  -- 仮引数の型, 戻り値型, 呼び出すシンボル名, extern "C" の宣言か
type FnSigs  = Map String FnSig             -- fn 名 → シグネチャ
type Globals = Map String (Loc, Type)       -- const/static 名 → (LConst 値 / LStatic 名, 型)
data StaticInit = SInt Int | SAddr String Int | SStr [Int]   -- static の初期値の要素：整数 / アドレスの定数（シンボル名, バイトオフセット） / 文字列リテラル（UTF-8 のバイト列）・バイト文字列リテラルの先頭アドレス
data StaticItem = SVal Width StaticInit | SPad Int | SRepeat Int [StaticItem]   -- 静的領域に並べるもの：格納幅を持つ値 / 構造体のパディング（バイト数） / [e; N] の要素1つ分の並びの N 回の繰り返し
type StaticData = (String, Int, [StaticItem])    -- static の初期値（シンボル名, アラインメント, 値とパディングの列）
data CompiledModule = CompiledModule { cmStatics :: [StaticData], cmFns :: [(String, Type, [Instr])], cmMain :: Maybe (Type, [Instr]) }  -- fn は (名前, 戻り値の型, 命令列)
data Instr   = Push Int | IAdd Width | ... | ISext32 | IZext32 | IZext8 | ... | Jmp String | JmpDrop String | ICall String Int Int | PushStr [Int] | IPop | LoadGlobal Width String | ...   -- スタックマシンの中間命令（ICall は 名前・引数のスロット数・戻り値のスロット数。JmpDrop は操作スタックを飛び先の深さまで捨ててから飛ぶ。PushStr は文字列リテラル・バイト文字列リテラルのバイト列の先頭アドレスを積む。IDecodeChar はアドレスを取り、次の文字のアドレスと復号した文字を積む。IMemCopy n・IMemEq n は2つのアドレスを取り、n バイトをまとめて写す・比べる。ISliceEq n・IStrCmp は先頭アドレスと長さの組を2つ取り、等しいか（1・0）・辞書式順序の大小（-1・0・1）を積む）
```

## 4. パーサ

- 左再帰を除去した反復ループで左結合を実現する：`parseExpr` → `parseEquality` → `parseComparison` → `parseAdditive` → `parseMultiplicative` → `parseCast` → `parseFactor`（前置の単項演算子）→ `parsePostfixRest`（添字・範囲 `e[b..e]`・メソッド呼び出し `e.name(args)`・フィールドの参照 `e.name`）→ `parsePrimary`
- `parseEquality` から `parsePrimary` までは、構造体リテラルを許すか（`StructLits`）を引数に持つ。if・while の条件式と for の範囲の端（`parseCond`）では許さず、`名前 {` の `{` を本体の始まりとして残す。括弧・添字・実引数・ブロックの中は `parseExpr` で読むので許す
- 組み込みの型名でない型名は `TStruct 名前` にする（`parseType`）。定義の有無は compile 側の `checkKnownTypes` が検査する（`unsupported type: Foo`）
- 型引数を取る組み込みの型は `genericType` の表で引く（`Option`・`Vec`）。`closeTypeArg` は、`>>`・`>=` から `>` を1つだけ読み、残りを戻す
- `Some`・`None` は予約語ではなく、`qualifyOption` が `Option::` を補ってから読む。AST では `PathCall "Option" "Some" [e]`・`PathVar "Option" "None"`・`PVariant "Option" ..` になる。名前の定義では `expectNewName` がこの2つを拒否する
- `parseCast` は `as` の後の型が整数型でなければパース時にエラーにする
- 型（`parseTypeAnnotation`）：`&` の直後が `[` なら要素型を読み、`]` が続けばスライス `TSlice`、`;` が続けば配列へのポインタ。`&` のない `[T]` はパース時にエラーにする。`&` の直後の識別子 `str` は `TStr` にする（`str` は予約語にせず、`str` 単独はエラー）
- 配列の長さ（型の `[T; N]` と式の `[e; N]`）は `parseArrayLen` が式として読み、`TypeExpr`・`ArrayRepeat` に式のまま入れる（評価はコンパイラが行う。→ 5.10）。リテラルの 0 だけはパース時にエラーにする
- `parseCast` は読んだ `TypeExpr` を `traverse (const Nothing)` で長さを含まない `Type` に変換する
- ブロック（`parseBlockBody`）：`{` の直後から `stmt* expr? }` を読んで `Body` を返す。fn 本体・ブロック式・if の各分岐と else・while・for の本体で共用する
- with-block 式（`parseExprWithBlock`）：`{`・`if`・`while`・`for` で始まる式（`Block`・`If`・`While`・`For`）を読む。範囲 `a..b` は式でなく、`parseForExpr` が for の一部として、`parseSubscript` が添字の一部として読む。`parsePrimary` と文の判別の両方から使う
- 文の判別（`parseStmts`）：キーワード、または `IDENT =`（先読み2トークン）で判別する。戻り値は (文の列, 末尾式として読んだ with-block 式, 残りのトークン列)。`{`・`if`・`while`・`for` なら with-block 式を読み、直後が `}` ならそれを末尾式として返し（外側の `parseBlockBody` は読み直さない。読み直すと入れ子の深さに対して指数時間になる）、`;` なら値を捨てる式文 `SExpr`、それ以外は `SExprWithBlock`。どれでもなければ式を試し読みし、次が `=` なら場所式への代入 `SAssignPlace`、`;` なら式文 `SExpr`、それ以外なら文の列の終わり（末尾式）として元のトークン列で戻り、`parseBlockBody` が読み直す
- 脱糖：ブロック（fn 本体を含む）の末尾式の省略と `return;` は `UnitLit` に、`->` の省略は戻り値型 `TUnit` にする。AST 上は末尾式・return の値が常に存在する
- `&&` は1つのトークン `TAndAnd` で、二項の位置では論理演算 `And` になる。型（`&&i64`）と前置の位置では、パーサが `TAmp` 2つに分けて読む
- 字句の文字の判定（識別子・空白）は ASCII に限る（`isAsciiAlpha`・`isIdentChar`・`isAsciiSpace`）。文字列リテラルの外の ASCII 以外の文字は `unexpected character: あ (U+3042)` とし、コードポイントを添える
- 整数リテラル（`integerLiteral`）は、数字に続く英数字と `_` をひとまとまりとして読み、基数の接頭辞・数字・型サフィックスに分ける。サフィックスが無ければ `TInt`、あれば1トークン `TIntSuffixed` にする。基数と `_` は字句解析で消え、値だけが残る。残りがサフィックスでなければ（`10i64x`・`10abc`）エラーにする
- バイトリテラル `b'a'` も字句解析で `TIntSuffixed 97 u8` にする（`byteLiteral`）。エスケープの解釈は `escapeSequence`
- 文字リテラル `'a'`（`charLiteral`）は `TCharLit Char`、式では `CharLit Char` にする。コードポイント（かエスケープ）を1つ読んで次が閉じる `'` かを見るだけで、Unicode の表は使わない。エスケープの解釈 `charEscape` は `stringLiteral` と共用する
- 文字列リテラル（`stringLiteral`）はエスケープを処理し、Unicode の文字列の `TString` にする。`escapeSequence` を共用し、`\x` は `\x7F` までに限る。`\u{…}` は `unicodeEscape` が読む。改行はそのまま入れ、行末の `\` は続く空白とともに読み飛ばす（CRLF は `decodeSource` が LF にそろえてある）。式の位置では `StrLit`、import と extern の ABI ではパスと ABI の文字列として使う
- バイト文字列リテラル `b"..."`（`byteStringLiteral`）はバイト列の `TByteString [Int]` にする。閉じる `"`・改行・行の継続・CR の扱いは `quotedLiteral` にまとめ、`stringLiteral` と共用する（違いは文字とエスケープの読み方だけ）。`parsePrimary` が `ByteStrLit` にし、空ならエラーにする
- トップレベル（`parseItems`）は `fn` / `const` / `static` / `extern` / `struct` / `enum` を混在して読み、`Program` の各フィールドに振り分ける。先頭の `pub` は `Public`、無ければ `Private` として各定義に持たせる
- `extern` ブロック（`parseExternBlock`）は ABI の文字列が `"C"` であることを検査し、`'pub'? 'fn' シグネチャ ';'` を `}` まで読む。シグネチャ（名前・仮引数・戻り値型）は fn 定義と共通の `parseFnSignature` で読む。`pub extern` はエラー

## 5. 型検査と IR 生成

### 5.1 二パス構成

0. 構造体の表を作る。構造体の配置は const に（フィールドの配列の長さ）、static は構造体の配置に依存するので、const → 構造体 → static の順に評価する
   - `structScope`：ソースに書かれた構造体名から、解決済みの型で使う名前（`structKey`）への対応表を作る。コンパイル中のソースの構造体は `Point`、ほかのソースの構造体は `geom::Point` とし、別々のソースの同名の構造体を区別する。型の解決（`resolveKnownType`）と構造体リテラル（`structLitKey`）で引き、それより後は名前の一致で型を比べる
   - `resolveStructFields`：1ソース分の構造体のフィールドと、値を持つ enum の列挙子の値の型を解決する。ほかのソースの配置は要らないので、import が循環していても1ソースずつ行える
   - `layoutStructs owner`：すべてのソースの構造体をまとめて配置を決める。owner（表を使うソース）以外の構造体の非公開のフィールドを `sdPrivate` に入れ、`fieldOfType`・`structLitPlaces` が使用をエラーにする
1. `buildGlobals modName scope structs`：全 const/static の宣言から、`Globals` と static の初期値を作る（→ 5.9）。const は `evalConsts` が評価する（0 でも使う）。初期値は元の名前で評価し、static の場所（`LStatic`）・初期値（`StaticData`）・アドレスの定数（`SAddr`）の名前を最後にシンボル名へ置き換える
   `layoutStructs` は、値として含む構造体を先に配置する深さ優先でオフセットを決める（配置中の構造体に戻ってきたら `recursive struct has infinite size`）
2. `buildFnSigs modName scope ownGlobals`：pub の fn・extern のシグネチャに非公開の構造体があればエラーにする（`checkPublicType`。pub static と、pub の構造体の pub のフィールドでも使う）。全 fn の宣言から `FnSigs` を作る。仮引数・戻り値の型の配列の長さは、同じソースのグローバル（1 の結果）で解決する（→ 5.10）。シンボル名は `mangle modName name`（main は `main` のまま。→ 6「シンボル名」）。重複定義・`main` の引数なし（`validateFnShapes`）と、`main` の戻り値のスライス・配列・構造体の禁止を検査する。本体は見ないので宣言順に依存しない。`extern "C"` の宣言（`progExterns`）も同じ表に入れる（`validateExterns`：fn・他の宣言との重複、`main` の禁止、型の制限。`fsSymbol` は宣言した名前そのまま、`fsExtern = True`）
3. `compile modName imports prog`：0〜2 の後、自ソースと import 先の fn シグネチャ（`main` を除く）・グローバルをマージし（fn・const・static は同じ名前空間で、同名はエラー）、各 fn の本体を `compileFnDecl` でコンパイルする。仮引数・戻り値の型は AST ではなく `FnSigs`（解決済み）から取る。結果の `CompiledModule` の fn の名前（`cmFns`）と、`.globl` にする pub の fn・static の名前（`cmPublic`）はシンボル名。名前解決・エラーメッセージには元の名前を使う

main の有無は `compile` では検査しない（main の無いソースもある。リンクする全ソースでちょうど1つあるかはドライバが検査する）。

### 5.2 期待型の一様伝播

- 型検査とコード生成は `compileExprTyped ctx expected expr`（`CompileM` の中で動く）が同時に行う。ブロック式が文を含むため、式のコンパイルも文と同じ文脈 `Ctx`（`Decls`・`Env`・cursor・`LoopCtx`・`ReturnCtx`）とラベル番号を必要とする。期待型 `expected` を式木の子へそのまま伝播させ、`Var` の実際の型と食い違えば `type mismatch` エラーにする
- これにより、同一式内での整数型（符号・幅）の混在は必ず検出される。式ノードへの型タグ付けやボトムアップの型推論は持たない
- 型が確定しているリーフは `Var`、型サフィックス付きリテラル `LitTyped`、`BoolLit`、`UnitLit`、`Call`（戻り値型）。型なしリテラル `Lit` は整数型の `expected` ならそのまま受け入れる
- 期待型が伝播しない箇所は、`inferMaybeType`（確定した型を持つリーフから単一化して型を求める。整数リテラルだけなら `Nothing`）で被演算子の型を決める：
  - 比較演算子の被演算子（`operandType`。結果は bool で、被演算子の型とは独立）
  - キャスト `Cast e ty` の被演算子（結果型 `ty` は `expected` と厳密一致を要求）
  - 型注釈を省略した `let`（`SLetInferred`）と式文 `SExpr`（`inferType` = 未確定なら i64）
  - 配列の基底（`arrayBase`）、`*e` の場所式（`addressOf`）
- 推論の本体は `inferTyOf` で、推論の途中の型 `InferTy`（確定した型 `ITKnown`、型の決まらない整数リテラル `ITIntLit`、要素の型の決まらない配列 `ITArray`、発散型 `ITNever`）を返す。`ITNever` は何と単一化しても相手の型になり、決め手が無ければ `()` になる。`[3, 4]` は `ITArray ITIntLit 2` のまま `unifyInferTy` で他と単一化し、`ITKnown [T; 2]` と単一化すれば `[T; 2]` になる。`inferMaybeType`（`ITIntLit` は `Nothing`）と `inferType` は、未確定の部分に既定の型（i64）を当てはめる `defaultInferTy` で `InferTy` から作る。`InferTy` は推論の内部だけで使い、型検査・命令列の生成は従来どおり `Type` を使う
- `inferMaybeType` は `Decls -> Env` の純粋な関数のまま。ブロック `Block (stmts, t)` の型は、ブロック内の宣言だけをたどった Env（`blockEnv`。場所はダミーの `LLocal 0`）で `t` を推論して求める。if の型は各分岐の本体の型を同じ方法で求めて単一化する（else が無ければ `()` とも単一化する）。while・for の型は `()`。`&e` の型は、命令列を作らない `placeType` で求める
- `if` / `while` の条件は `TBool` を期待型としてコンパイルする。for の範囲の端は、比較の両辺と同じく `operandType` で単一化した型でコンパイルする

### 5.3 変数とスコープ

- `Env` はスコープのスタック。fn 本体は `[仮引数のスコープ, グローバルのスコープ]` から始まり、文を左から右へ単一パスで処理しながら `(Env, cursor)` を引き回す（`compileStmtsFrom`）。文・式には `Ctx` に詰めて渡す
- 名前の解決は `lookupVar` 1つで行い、見つかった場所（`Loc`）で命令を選ぶ：ローカルは `Load`/`Store`/`LoadAddr`、static は `LoadGlobal`/`StoreGlobal`/`LoadGlobalAddr`、const は `Push 値`（代入・`&` はエラー）
- `cursor` はスタック上の次の空き位置（%rbp 相対、負の方向へ伸びる）。変数は型の実サイズ（`stackBytes`。i32=4, i64=8, 配列は要素数×要素サイズ）で詰めて配置し、オフセットは `cursor - stackBytes ty`
- `{}`・if の各分岐・while・for の本体は空のスコープを push して再帰コンパイルし、戻ったら呼び出し前の `Env`/`cursor` で続ける。これでスコープアウトとスタック領域の巻き戻しが同時に実現され、時間的に重ならない兄弟ブロックは同じ領域を再利用する
- ブロック式（`compileBlock`）は、文の列の後の `Env`/cursor で末尾式を期待型でコンパイルする
- 発散型のブロック（`isNeverBody`：末尾式が `UnitLit` で、`mustExit` により文の列で必ず抜けるもの）は、期待型が `()` でなければ、文の列だけをコンパイルする（`compileNeverBody`）。値を積まず、変数の解放も出さない。`compileAggregateMoving`（書き込み先への書き込み）と fn 本体（`compileFnDecl`）も同じ。if の合流点のラベルの深さは、値を積む分岐から決まる（→ 6 の `labelDepths`）。`mustExit` は必ず抜ける場合だけ、`mayExit` は抜けうる場合をすべて真とする（後者は一時値の解放のために使う）
- 値が `()` で、値を使わない式（文の位置の with-block 式・型が `()` の式文・if/while/for の本体の末尾式）は `compileUnitExpr` が値を積まずにコンパイルする。`UnitLit` は命令なし、ブロックは `compileUnitBlock`（文の列＋末尾式を `compileUnitExpr`）、if は各分岐を `compileUnitBlock`、while・for は `compileWhile`・`compileFor` で、それ以外の式は期待型 `()` でコンパイルして `IPop` する
- 値を返す if（`compileIf ctx (compileBlock ctx expected)`）は、各分岐で値を積んで `if_end` へ合流する。else が無ければ else の本体を `([], UnitLit)` とする。期待型が `()` の if と while・for 式は、値を積まない形の後に `Push 0` を1つ出す
- `let` の初期化式は、宣言する変数の領域の下端（`off`）を cursor にしてコンパイルする。初期化式の中のブロックの変数は宣言中の変数より下に置かれ、配列の要素ごとのストアの途中でストア済みの要素を壊さない
- 同一スコープでの再宣言は `declaredLocally` でエラーにし、外側との同名（シャドーイング）は許可する。ただし let・仮引数・for のループ変数で const/static と同名の変数は宣言できない（`checkNotGlobal`）

### 5.4 制御構文とラベル

- `CompileM = StateT CompileState (Either String)` の状態は、ラベル番号のカウンタと、ヒープを持つ型の一時値の割り当てと、使った複製・解放の関数の一覧（→ 5.7）。`freshLabel` が `.Lif_end3` のような一意なラベルを払い出す。`Env`/`cursor` と違って巻き戻してはいけない値なので、引数ではなく State で持ち回る
- `LoopCtx`（直近のループの continue/break ラベル）と `ReturnCtx`（fn 名・戻り値型・fn 末尾ラベル）は普通の引数として渡す。`while`・`for` に入るときだけ `LoopCtx` を差し替える
- `compileFor` は、毎回の先頭で「続きがあるかを調べる → 次の値をループ変数へ写す → 次へ進める」を済ませてから本体を実行するので、`continue` は while と同じく先頭のラベルへ飛べばよく、本体でループ変数を書き換えても回数は変わらない。取り出すものによって違う部分は `ForSteps` にまとめる
  - 範囲（`rangeSteps`）：カウンタ（次に渡す値）・上限・ループ変数を別々のスロットに置く。`..=` は、型の最大値で終わると加算が一周して大小比較では終わりを判定できないため、続きがあるかの bool のスロットを加えて判定する（理由は `docs/step060.md` の 1.5）
  - 要素（`elementSteps`）：式を期待型 `&[T]` でコンパイルし（`&[T; N]` は変換される）、その2スロットをそのまま「次の要素のアドレス」と「残りの個数」として使う。必ず範囲の中を指すので、添字の範囲検査は出さない
  - 文字（`charSteps`。`for c in s.chars()`）：`compileFor` が `ForEach (MethodCall s "chars" _)` を見分ける。「次の文字のアドレス」と「終わりのアドレス」を置き、両者が等しくなるまで `IDecodeChar` で1文字ずつ復号する。`&str` は必ず正しい UTF-8 なので、検査はしない（docs/step074.md 1.4）。for 以外の場所の `chars()` は `methodValueRecvType` がエラーにする
- `return` と末尾式はどちらも fn 末尾ラベルへ合流する
- `compileIf` は本体をコンパイルする関数を引数に取り、値を返す if（`compileBlock`）と値を使わない if（`compileUnitBlock`）で共用する
- match（`lowerMatch`）：対象を写した隠し変数 `$match` と if に置き換えた式を作り、型推論・コンパイル・参照の検査は、どれもその式に対して行う。if の仕組み（期待型の伝播・書き込み先・解放）がそのまま働く。腕の網羅性と到達しないパターンもここで検査し、最後の腕は比べずに else とする。値を持つ enum では、対象が場所ならそのアドレスを `$match` に入れ（取り出さない値を複製しないため）、取り出す値は腕の先頭の `let` にする（→ 5.6 の「値を持つ enum」）。型を見ない `mayExit`・`mustExit` などは `Match` のまま扱う（docs/step083.md 1.5）
- break/continue は `JmpDrop`、return と if/while/for の内部のジャンプは `Jmp` を出す。式の途中のブロックから抜けると操作スタックに値が残っているため、break/continue はそれを飛び先の深さまで捨てる（→ 6 アライメント）。return は値を積んだまま飛び、その下に残った値はエピローグの `leave` が捨てる

### 5.5 場所式とポインタ

- 場所式（`&` の対象・代入の左辺）は `addressOf` が一本化して扱う。認めるのは `Var`、`Deref`、`Index`、`Field` の4種類で、それ以外は `not an lvalue` エラー
- `addressOf`（と `indexAddr`・`arrayBase`）は、アドレスを積む命令列に加えて**後に使う cursor** を返す。要素・フィールドの基底（`aggregateAddr`）が一時値（関数呼び出し・リテラル・ブロック・if）なら、`aggregateTemp` で cursor の下の一時領域へ作り、その先頭アドレスを基底とする。そのアドレスを使っている間（添字の式の評価、`aggregateOperand` の値の読み出し）は、返された cursor で後の式をコンパイルして一時領域を壊さないようにする。基底が一時値でなければ cursor は変わらない
- `addressOf` に渡す `hint` は参照先の期待型で、型の決まらない配列リテラル（`[1, 2][0]`）の要素の型を決めるのに使う（`fitsType` で合うときだけ採用し、合わなければ既定の i64 とする）
- 一時値の一部（`isTemporaryPart`。`.x`・`[i]` の基底を配列・構造体である限りさかのぼって一時値に行き着くもの）は、`&` の対象（`checkNotTemporaryPart`）・代入の左辺（`SAssignPlace`）ならエラー
- `&x` は `LoadAddr off`（static なら `LoadGlobalAddr name`）、`&*p` は `p` の値そのもの、`&a[i]` は要素アドレス、`&s.x` は構造体のアドレス（`p.x` なら `p` の値）にフィールドのオフセットを足したもの（ローカル変数ならコンパイル時に足して `LoadAddr` 1つにする）
- 読み出しは `LoadInd`、場所式への書き込みは `StoreInd`。`StoreInd` はアドレス（先頭）、値の順に pop する。スライス・`&str` は、1つのアドレスから n スロットを読み書きする `LoadIndSlots n`・`StoreIndSlots n` を使う（型からの選択は `loadInd`・`storeInd`）
- 場所式への代入（`SAssignPlace`）は、右辺の値 → 場所式のアドレス → `StoreInd` の順に命令を並べる（右辺を先に評価する。Rust と同じ）。右辺の期待型にするため、`addressOf` は先に呼んで左辺の型を得る（コンパイル時の検査は左辺が先）
- `checkNoLocalRef`：fn の return 式・末尾式が直接 `&ローカル変数` / `&ローカル配列[i]` ならエラー（`&ローカル配列[i][j]` は `aggregateRoot` で添字・フィールドの基底を配列・構造体である限りたどる。部分スライス `&ローカル配列[1..]` も、続けて書いた `&a[1..][..1]`・`&a[1..][0]` を含めて基底の配列までたどる。`&static` は可。ブロックは末尾式をたどり、ブロック内の変数も `blockEnv` でローカルとして見る）。main は対象外
- `checkNoLocalStore`：static への代入（`SAssign`、左辺の添字・フィールドの基底をたどって static に行き着く `SAssignPlace`）で、右辺が直接ローカルを指すならエラー。main も対象
- どちらも、式が直接ローカルを指すかの判定は `isLocalRef` で共用する。中間変数を経由する形は検出しない
- `refTarget` は、式の値が直接指すもの（ローカル変数か、一時値の `String`）を返す。`isLocalRef` はこれを使い、`s.as_str()`・`s.as_bytes()`・`s.as_ptr()` とその部分もたどる。ブロックの値・外側の変数への代入が、先に解放される内側の `String` を指す形は、`scopeDepth`（宣言したスコープの深さ）を比べてエラーにする（指す先の型がヒープを持つ場合だけ）（`checkNoBlockRef`・`checkNoLocalStore`）。一時値の `String` を指す値を変数に入れる・返す形は `checkNoTempRef` がエラーにする。`&str` を返す main も、`String` を指す場合だけ `checkNoLocalRef` の対象にする

### 5.6 配列

- 配列変数の先頭（最下位アドレス）を `off = cursor - stackBytes ty` とし、要素 i は `off + i * stackBytes 要素の型`
- 配列の配列は、型 `TArray` の入れ子で表す。`stackBytes` は再帰的に求める。型の大きさの上限は、長さを `evalArrayLen`、書かれた型を `resolveSizedType`、構造体の配置を `layoutStructs`、型注釈の無いリテラルを `compileArrayLit` が検査する（`checkTypeSize`。一周しないよう `Integer` で計算する）。検査を通った型は `Int` の `stackBytes` で計算してよい（docs/step076.md 1.6・1.7）。コピー・比較・値渡しは、値の全体を `stackBytes` バイトのまとまりとして扱うので、段数にも要素数にもよらない長さの命令列になる
- 配列リテラル（`compileArrayLit`）は要素ごとに書き込み先へ書き込む。要素が配列なら、書き込み先を `shiftDest` でずらして `compileAggregateInto` を呼ぶ。`[e; N]` は e を1回だけ評価して要素0へ格納し、残りは1要素ずらした位置への `IMemCopy` で埋める（前から順に写すので、写した要素が次のコピー元になる。docs/step075.md 1.2）
- 添字の基底は `arrayBase` が解決する：配列（変数・`*p`・`a[i]`・`s.x`・一時値）なら `aggregateAddr` で求めた先頭アドレス、`&[T; N]` 型の式（`p[i]` の自動参照外し）ならその値を先頭アドレスとする。`N` は型から得られる
- 要素アドレスは `indexAddr` が `基底 + 添字（期待型 usize）+ IBoundsCheck N + Push size; IMul W64; IAdd W64` で計算する（size は `stackBytes 要素の型`）。添字がリテラルならコンパイル時にも範囲を検査する
- `arrayBase` は長さを `BaseLen`（`StaticLen N` / `DynLen` / `VecLen`）で返す。スライスの基底は (先頭ポインタ, 長さ) の2スロットを積み、`indexAddr` は `IBoundsCheckDyn`（積まれた長さと添字を比べ、添字だけを積み直す）で検査する
- 部分スライス `&a[1..3]` は `AddrOf (SliceRange 基底 開始 終了)`（省略した端は `Nothing`）で、2スロットの値になる。`arrayBase` で基底を、`usize` で両端をコンパイルし、`ISliceRange`（操作スタックの [先頭アドレス, 長さ, 開始, 終了] を [新しい先頭アドレス, 新しい長さ] に置き換える。終了を省略した形では終了を積まない）を続ける。基底が配列なら長さを定数で積むので、配列とスライスを同じ命令で扱える。`ISliceRange` は添字の単位（`SliceUnit`）を持ち、要素なら `SliceElems 大きさ`、`&str` なら `SliceStr`。`&str` は添字の基底にならない（`arrayBase` は受け付けない）ので、値の2スロットを直接積む。リテラルの端は `checkLiteralSliceRange` でコンパイル時にも検査する。`&` の無い `SliceRange` は、パーサ（`autoRef`）が後に添字・範囲・メソッドの続くものに `AddrOf` を補い、残りは `inferTyOf`・`placeType` でエラーにする
- 配列どうしの `==`・`!=`（`compileArrayCompare`）は、両辺のアドレスを積んで `IMemEq 大きさ` で比べ、最後に `Push 1; ICmpEq`（`!=` は `ICmpNe`）で bool にする。比較できる型にはパディングが無く、等しい値は同じバイト列になるので、バイトで比べてよい（docs/step075.md 1.3）。アドレスは `aggregateOperand` が作る：配列変数は `LoadAddr`・`LoadGlobalAddr`、場所の式（`*e`・要素が配列の `a[i]`）は `addressOf` で1回だけ計算し、配列リテラル・ブロック・if・関数呼び出しは cursor の下の一時領域へ格納してそのアドレスとする。右辺は左辺の一時領域の下の cursor でコンパイルする。大小比較は `compileCompare` でエラー
- 配列のコピー（`compileAggregateCopy`）は、コピー元の型を検査し（配列リテラル・ブロック・if 以外は `inferMaybeType` で求めてコピー先と比べる）、コピー元のアドレス（`aggregateOperand`）、コピー先のアドレス（`aggregateDest`）の順に積んで、`IMemCopy 大きさ` で写す。`aggregateDest` は、ローカルなら `LoadAddr`、static なら `LoadGlobalAddr`、場所の式（`*p`・`a[i]`。`DestPlace`）ならコピー元の一時領域の下の cursor で計算したアドレス、戻り先（`DestIndirect`）なら戻り先スロットの値とオフセットの和を積む。let の初期化（`compileLetInit`）は `compileAggregateInto` で変数の領域へ直接書き込む。配列全体への代入（`SAssign`、左辺の型が配列の `SAssignPlace`）は常に `compileAggregateCopy` で、右辺の配列リテラルは一時領域へ格納してから写す。左辺の型は `placeType` で求め、アドレスの計算は右辺の後に置く。左辺に関数呼び出し・ブロックなどを含む（`mayHaveEffects`）なら、左辺の評価が右辺の変数を書き換えうるので、`aggregateTemp` で右辺を一時領域へ写し終えてから左辺を評価する
- 配列の式の値を書き込み先（宣言中の let の変数か名前の無い一時領域 `DestLocal`、または配列を返す fn の戻り先 `DestIndirect`）へ書き込むのは `compileAggregateInto`：配列リテラルは `compileArrayLit`、関数呼び出しは `compileAggregateCall`、ブロックは文をコンパイルしてから末尾式を再帰で同じ書き込み先へ、if は `compileIf` の各分岐をブロックとして同じ書き込み先へ、それ以外は `compileAggregateCopy`。ブロックの変数は書き込み先の下に置く。末尾式ごとにコピー先の型で検査するので、ブロック・if そのものの型は事前に検査しない。`aggregateOperand` は配列リテラルとブロック・if を cursor の下の一時領域へ `compileAggregateInto` で書き込むので、代入のコピー元と比較のオペランドの両方でブロック・if が使える
- 比較の被演算子の型（`operandType`）は、片方が配列リテラルなら他方の型に合わせる（両方なら要素の型を `InferTy` のまま単一化し、決まらなければ i64）。どちらも直接の配列リテラルでなければ、`inferTyOf` で求めて `unifyInferTy` で単一化する（ブロック・if の中のリテラルも他方に合わせる）。片方がスライス `&[T]` で他方が `&[T; N]` なら `&[T]` とし、変換は `compileExprTyped` の入口に任せる。`inferTyOf` の比較演算子も同じ判定を使う
- `e.len()`（`MethodCall`）は、受け手が配列なら `Push N`、配列へのポインタなら式を、要素が配列の `a[i]` ならアドレスを（範囲の検査を含めて）評価して捨ててから `Push N`、スライスの変数なら長さのスロットを `Load`、それ以外のスライスの式なら評価して `INip`（2段目の先頭ポインタを捨てる）。受け手の型の検査は `methodRecvType`

**構造体**は、配列と同じく「メモリ上で扱う型」（`isAggregate`）として、上の仕組みを共用する。

- 構造体のコピー（`compileAggregateCopy`）は配列と同じで、パディングごとまとめて写す
- **値を持つ enum**（`TDataEnum`。docs/step084.md）も `isAggregate` で、配置・コピー・値渡し・値返しは構造体と共用する
  - `layoutStructs` は、列挙子ごとに「タグ、値1、値2…」を先頭から並べ、大きさを最も大きいものに合わせる。`sdFields` には、タグを `$tag`、値を `Rect.0`（`valueField`）という、ソースには書けない名前のフィールドとして入れる。`lowerMatch` は `$match.$tag`・`$match.Rect.0` という `Field` の式に置き換えるだけで、読み出しは構造体のフィールドと同じ経路を通る。対象がポインタなら `&$match.Rect.0` を変数に入れる
  - 値は `compileVariant` が、タグ、値の順に書き込む。値の途中で抜けたとき、解放の関数が正しいタグを見るように、タグを先に書く
  - 列挙子は `lookupVariantDef` が引く（`TDataEnum` は `Structs`、`TEnum` は Env から）。値の個数は `variantValue` が検査する
- **`Option<T>`**（`TOption`。docs/step085.md）は、列挙子 `None`（タグ 0）・`Some(T)`（タグ 1）を持つ enum として、上の仕組みを共用する
  - 列挙子の配置は `memoryVariants` が型から求める（`TDataEnum` なら `Structs` を引き、`TOption` なら中の型のアラインメントから計算する）。表への登録は要らない
  - 中の型は名前から決まらないので、`lookupVariantDef` は期待型から得る
  - 推論の途中の型（`InferTy`）に、中の型の決まらない `ITOption` と、`None` の中の型 `ITUnknown`（どの型とも合う）がある。最後まで決まらなければ `inferType` がエラーにする
  - 書き込み先の型に合わせて値を作るので、`compileAggregateCopy` は配列リテラルと同じく、先に型を比べない（`isOptionValue`）
  - ダングリングの検査（`refTarget`）は、`Some(e)` の e と、`unwrap()`・`unwrap_or(v)` の受け手・v をたどる
  - **メソッド**（docs/step086.md）：`o.unwrap()` などと、`Option` を返す `s.pop()`・`s.find(t)` は、`lowerMethod` が隠し変数（`$recv`・`$else`・`$found` など）と if の式に置き換えてからコンパイルする（`compileLowered`）。型の推論は置き換えずに `methodResultType` で行う。`unwrap_or(v)` の v は、`isInert`（評価しても何も起きないと形で分かる）なら else の分岐に直接置き、そうでなければ受け手の値に続けて `$else` に入れる
  - 置き換えた式だけが使うものに、型を決めた式 `Typed`、発散型の `UnwrapFailed`（`.Lunwrap_error` への `Jmp`）、内部のメソッド `$pop`・`$find`（無いことを表す値を返すランタイムの関数を呼ぶ）がある
  - 名前が `$` で始まる隠し変数（`$match` を含む）の初期化式で作った一時値は、そこでは解放せず、外側の文の終わりまで残す（`compileStmtsFrom`）。`f(mk().as_str()).unwrap().len()` の途中で、中身を指す値が無効にならない
  - `s.get(a..b)` は専用の式 `GetRange` で、`ISliceGet` が範囲（`&str` なら文字の境界も。`ISliceRange` と同じ `SliceUnit` で区別する）を検査し、タグと `&str`・スライスを積む。それを書き込み先に格納する
- 構造体リテラルは `compileStructLit` が、フィールドを書いた順に「書き込み先 + オフセット」へ書き込む。要素・フィールドの書き込みは `writeValue` で配列リテラルと共用する
- フィールドの (オフセット, 型) は `fieldOfType` が引く。値の読み出し（`compileExprTyped` の `Field`）は、アドレスが `LoadAddr off` だけならローカル変数と同じ `Load`、それ以外は `LoadInd`
- 値渡し・値返しも配列と同じ仕組み（→ 5.7）で、構造体は大きさによらず先頭アドレスの1スロットで渡し、sret で返す。16 バイト以下の構造体をレジスタで受け渡す SysV ABI とは異なるので、extern の宣言ではエラーにする（docs/step054.md 1.1）
- 構造体を含む型の比較は `compileCompare` でエラーにする

### 5.7 複数スロットの値とスライス

- 値が操作スタック・引数の位置で占める8バイトのスロットの数を `slotCount :: Type -> Int` で求める（スライスと `&str` は 2、それ以外は 1）。変数の格納場所は `stackBytes`（スライスと `&str` は16バイト。先頭ポインタが `off`、長さが `off+8`）
- ローカル変数の読み書きは `loadLocal` / `storeLocal` がスロットごとの `Load` / `Store` に展開する（書き込みは最上段の最後のスロットから）。式文はスロット数だけ `IPop` する（型が `()` なら `compileUnitExpr` を使い、値を積まない）
- 仮引数のスピル（`StoreArg i`）の i はスロットの通し番号で、スライスは2つの引数の位置を使う。レジスタとスタックにまたがって分かれてもよい（Rust と同じ）
- 配列・構造体（`isAggregate`）の値渡し（以下「配列」は構造体を含む）：呼び出し側は、配列の実引数ごとに cursor の下の一時領域へ `compileAggregateInto` で写しを作り、`LoadAddr 一時領域` を積む（1スロット）。後の実引数はその下を cursor にしてコンパイルする。呼ばれる側（`compileFnDecl`）は、配列の仮引数の先頭アドレスを仮引数の領域の下の一時スロット（仮引数ごとに別）へ `StoreArg i W64` し、すべての引数をスピルした後に、`Load W64 一時スロット`・`LoadAddr 仮引数の領域`・`IMemCopy` で写す（`IMemCopy` が引数レジスタを壊すため）。仮引数はローカルの配列変数（`LLocal`）になり、本体の変数は仮引数の領域の直下から置く（一時スロットは再利用される）
- 配列・構造体の値返し（sret。以下「配列」は構造体を含む）：配列を返す fn は、呼び出し側が用意した戻り先のアドレスを隠し引数（第1引数、スロット 0）で受け取り、通常の引数は1つずつ後ろへずれる。呼ばれる側（`compileFnDecl`）は戻り先のアドレスを仮引数の領域の下の戻り先スロットへ `StoreArg 0 W64` し（本体の変数はその下から置く）、末尾式・`return` の式（`compileReturnValue`）を `compileAggregateInto` で `DestIndirect 戻り先スロット 0`（2つ目は戻り先の先頭からのオフセット）へ書き込んでから `Load W64 戻り先スロット` を積む（1スロットの値として `epilogueRet` が `%rax` で返す。codegen は変えない）。`ReturnCtx` は戻り先スロットを持つ。呼び出し（`compileAggregateCall`。`compileAggregateInto` が関数呼び出しのときに呼ぶ）は、書き込み先のアドレス（`LoadAddr off` か `Load W64 戻り先スロット`）・通常の実引数の順に積み、`ICall sym (n + 1) 1` の後に戻ってきたアドレスを `IPop` で捨てる。書き込み先は名前から触れない領域に限るので、`let a = f();` は a の領域、代入・比較・実引数・式文（`SExpr` の値が配列なら一時領域へ `compileAggregateInto` して捨てる）は一時領域（`aggregateOperand`）を戻り先にする
- 呼び出しは `ICall 名前 引数のスロット数 戻り値のスロット数`。fn の命令列は戻り値の型と一緒に codegen へ渡す（`cmFns`）
- 期待型が `TSlice T` で、式の推論型が `TPtr (TArray T N)` なら、`compileExprTyped` の入口で式を配列へのポインタとしてコンパイルし `Push N` を続ける（unsized coercion。型推論 `inferMaybeType` では変換しない）
- 配列の要素・構造体のフィールドに置いたスライス・`&str` は、16 バイトの値として、配列・構造体ごとまとめて写される。式の値を書き込む `writeValue` は、ローカルの領域なら `storeLocal`、戻り先なら `storeInd` を使う
- スライス・`&str` へのポインタ（`isSlotsPtr`）は、添字（`arrayBase`）とメソッド（`methodRecvType`）で1段だけ `Deref` を補う
- スライス・`&str` の比較（`compileCompare`）は、両辺の2スロットを順に積んで `ISliceEq 要素の大きさ`（`&str` は 1）で比べ、配列と同じく `Push 1; ICmpEq`（`!=` は `ICmpNe`）を続ける。`&str` の大小比較は `IStrCmp` の結果を `Push 0; ICmpLt` などで比べる。バイトで比べられない `&str`・スライス・構造体を要素に持つ配列・スライスは、`comparedElemType` で要素の型を調べてエラーにする（docs/step077.md）
- main の戻り値のスライスは `buildFnSigs` でエラーにする
- let の初期化（`compileLetInit`）で、配列の要素型が2スロットの型（型注釈の無い `let a = [s, t];` で推論されたもの）ならエラーにする（配列の要素は1スロットが前提）
- `&str`（`TStr`）は2スロットの値としてスライスと同じ仕組みを使う。文字列リテラル `StrLit` は、`utf8Bytes` で UTF-8 のバイト列にして `PushStr バイト列; Push バイト長` にする。添字アクセス（`arrayBase`）はエラー
- バイト文字列リテラル `ByteStrLit` の型は `&[u8; N]`（`byteStrType`）で、`PushStr バイト列` の1スロットにする。`&[u8]` への変換や添字は、配列へのポインタの仕組みのまま
- `e.as_ptr()` の戻り値の型は `&u8`（`methodResultType`）。変数なら先頭のスロットを `Load`、それ以外は評価して長さを `IPop` で捨てる
- **`String`**（`TOwnedStr`）は、配列・構造体と同じ「メモリ上で扱う型」（`isAggregate`）で、先頭アドレス・長さ・容量の 24 バイト。一時領域・値渡し・sret・ブロックや if の値は、配列・構造体の仕組みをそのまま使う（docs/step078.md）
  - 作成（`compileNewString`。`String::new()`・`String::from(e)` の `PathCall` と `e.to_string()`）は、文字列の2スロット・書き込み先のアドレス・要素の大きさ 1 を積んで、ランタイムの関数 `.Lbuf_clone`（`bufCloneSym`）を `ICall` で呼ぶ（`cloneElems`）
  - コピー（`compileAggregateCopy`）は、コピー元が場所の式なら中身を `.Lbuf_clone` で複製し、一時値なら 24 バイトを `IMemCopy` で写す。値渡しの呼ばれる側も、呼び出し側が作った写しを `IMemCopy` で受け取る
  - 中身を `&str` として読む箇所（比較・メソッドの受け手・部分文字列の基底・`chars()`）は `compileStrValue` が、`String`・`&String`・`&&str`・`&str` のどれでも2スロットにする。期待型が `&str` の箇所での `&String` からの変換は、`compileExprTyped` の入口で行う
  - 追記（`compileModify`）は、受け手のアドレス・引数を積んで `.Lbuf_append`（`bufAppendSym`。要素の大きさも渡す）か `.Lstr_push`（`strPushSym`。UTF-8 にして `.Lbuf_append` を呼ぶ）を `ICall` で呼び、返る 0 を `()` の値とする。容量が足りなければ2倍（足りなければ必要な長さ）を確保し、写し終えてから元の領域を解放する。長さ 0 の追記は何も書き込まない（static の初期値は読み取り専用の領域を指すため）
  - `pop()` は同じ `compileModify` が `.Lstr_pop`（`strPopSym`）を呼ぶ。最後の文字を復号し、長さを縮めて NUL を書く。容量 0（static の初期値）なら書き込めないので、縮めた中身を `.Lbuf_clone` でヒープへ写す。空なら文字にならない 0xffffffff を返す
  - 連結 `a + b`（`compileConcat`）は、書き込み先に a の `String` を作ってから b を追記する。a が一時値なら書き込み先に直接作るので、`a + b + c` の途中の結果は複製しない。両辺の型は `inferTyOf` の `Add` と `isStrConcat` が調べる（docs/step079.md）
  - `compileFor` は、たどっている `String` の場所（`viewedString`。変数とフィールドの並び `PlacePath`）を `ctxIterating` に加え、`checkNotIterating` が、それと重なる場所への追記・`pop`・代入をエラーにする
  - ランタイムの関数は、使うファイルにだけ出力する（`codegen` の `bufRuntime`）。確保の失敗の処理（`allocError`）は共用する
  - 容量 0 は、ヒープに領域を持たないことを表す。空文字列と static の初期値（`evalStatic`。リテラルを直接指す）が当たる
  - main の戻り値は、フレームの中の専用の領域に作ってアドレスを積み、エピローグが表示してから解放する
  - **自動解放**（docs/step080.md）は、ランタイムの関数 `.Lbuf_drop`（`bufDropSym`）が行う。容量 0 なら何もせず、解放したら容量を 0 にする。容量が「解放するものが無い」目印を兼ねるので、フラグの変数は無い
    - 変数：ブロック・関数の終わりで `dropScope` が、`Env` の一番内側のスコープの、ヒープを持つ型の変数を解放する。`return`・`break`・`continue` は `dropOnExit` が、抜ける範囲のスコープと一時値を解放してから飛ぶ
    - 一時値：`allocTemp` が割り当てる専用の領域に作る。文・条件・末尾式を `openTemps`・`withTemps` で囲み、始めに容量を 0 にし、終わりに解放する。領域はフレームの最後に置くので、コンパイル中は仮のオフセット（`tempBase` より下）を使い、`compileFnDecl` の最後に `placeTemps` が実際の位置へ置き換える。割り当ての順と実行の順が同じであることに頼るので、式は評価する順にコンパイルする
    - 実引数の `String` は、呼ばれた関数が仮引数として解放する
    - 代入（`compileOwnedAssign`）は、右辺を一時領域に作り終えてから、代入先を解放して写す
    - 返した直後に無くなる変数（`compileAggregateMoving` の `movable`）は、複製せずに写して容量を 0 にする（`moveLocal`）
    - 後に評価する式が `return` などで抜けうる（`mayExit`）ときだけ、作りかけの実引数・連結・代入の右辺も一時値の領域に作り、抜けるときに解放できるようにする
  - **ヒープを持つ型**（`ownsHeap`。`String` と、`String` を値として含む配列・構造体・enum。構造体と enum は `layoutStructs` が `sdOwnsHeap` に求めておく）は、コピー・代入・引数・一時値・解放のすべてで `String` と同じ経路を通る（docs/step081.md）
    - 複製は `cloneValue`、解放は `dropValue` が命令列を作る。`String`・ヒープを持たない要素の `Vec` ならランタイムの関数、それ以外なら型ごとに生成する関数 `.Lclone_tyN`・`.Ldrop_tyN` を呼ぶ。`useGlue` が使った型を状態 `csGlue` に記録し、`compileGlue` が最後に本体（`glueBody`）を普通の fn と同じ中間命令で作って `cmFns` に加える。値を持つ enum の本体は、タグの示す列挙子の値だけを処理する（0 で埋めた領域はタグ 0 で容量がすべて 0 の値と読めるので、解放してよい）。名前は `.L` で始まるので、ファイルの外からは見えない
    - 配列の複製の関数は、前から1要素ずつ複製する。`[e; N]` は、要素0を作ってから、コピー先を1要素ずらして `[T; N - 1]` の複製の関数を呼び、残りを埋める
    - 一時値の領域は型の大きさで割り当てる。内側の文などが使った場所には、同じ文の一時値を後から置かない（`csReached`）。始めに 0 にした容量の位置に、別の型の値の残りが重なるのを防ぐため
    - 値を順に作るもの（連結・配列リテラル・構造体リテラル）で、2つ目以降が抜けうるときは、`viaTempIfExits` が一時値の領域で作ってから写す
- `&str` だけが持つメソッドは `strMethodArity` に引数の個数とともに並べる。`s.as_bytes()` は、`&str` と `&[u8]` の表現が同じなので、受け手の2スロットをそのまま `&[u8]` の値とする。`s.is_char_boundary(i)` は受け手・引数を積んで `IStrBoundary` を続ける（位置が長さ以上なら、バイトを読まずに長さと等しいかどうかを結果とする）。`s.find(t)` は `.Lstr_find`（`strFindSym`）を呼ぶ（見つからなければ usize の最大値。`Option` にするのは `lowerMethod`）
- **`Vec<T>`**（`TVec`。docs/step087.md）は、`String` と同じ 24 バイト（長さと容量は要素の個数）で、`ownsHeap` の型としてコピー・代入・引数・一時値・解放の経路を共用する。`isHeapBuf` が、この2つに共通の処理を選ぶ
  - ランタイムの関数は `String` のものに要素の大きさを渡して使う：作成（`compileNewVec`）と複製は `cloneElems` が `.Lbuf_clone` を、`push` は1要素を一時領域に作って `.Lbuf_append` を呼ぶ。`push` する値・`Vec::from([...])` の要素は、一時領域に作ってからビットのまま移す
  - 要素がヒープを持つ `Vec`（docs/step088.md）の複製・解放は、構造体などと同じく、型ごとの関数 `.Lclone_tyN`・`.Ldrop_tyN` で行う（`glueBody`）。複製は `.Lbuf_clone` で領域をまとめて写してから要素を1つずつ複製で置き換え、解放は容量が 0 でなければ要素・領域の順に解放する。要素の繰り返し（`eachElem`）は配列と共用する。関数は型ごとに1つで、互いに呼び合うので、自分自身を含む型も扱える。スライスからの複製も、先頭の2つの値の表現が同じなので、この関数を使う
  - 先頭の2つの値（アドレスと長さ）がスライスと同じ表現なので、中身は `loadHeapView` でスライスとして読む（`&Vec<T>` から `&[T]` への変換・比較・`for`・`as_slice()`）
  - 添字・部分スライスの基底では、`arrayBase` は `Vec` のアドレスだけを積んで `VecLen` を返し、`compileBounds` が先頭アドレスと長さを読む
  - **式の途中で領域が移る場合**：`String`・`Vec` の領域の中の場所（`inHeapBuf`。`v[i]`・`v[i].x` など）のアドレスは、同じ式の残りの中で追記があると使えなくなる。残り（添字・範囲の端・`get` の引数・比較の右辺・文字列のメソッドの引数・`push` などの引数）に副作用がありうるときは、`pinnedPlace` が場所の中の添字とポインタを左から順に隠し変数（`$pin0` など）へ取り出し、残りも評価し終えてからアドレスを求める。評価の順は変わらず、添字の範囲検査だけが後になる。比較では右辺・左辺の順に積む（`mayMoveUnder`。大小比較は 0 との比較も入れ替える）
  - `for x in &v[0]` では、`viewedString` が `heapBufOf` で領域の持ち主 `v` を求め、`for x in &v` と同じ検査をする
  - `pop()`・`get(i)` は `lowerMethod` が隠し変数（`$vec`・`$index`・`$slice`）と if に置き換える。`pop()` は内部のメソッド `$shrink`（長さを1減らす）・`$end`（末尾の次を指すポインタ）を使う。要素がヒープを持つときは、`$end` の指す値を複製せずに取り出す `$take` を使う。`get(i)` は配列・スライスにも共通
  - 要素の型の決まらない `Vec::new()` は、推論の途中の型 `ITVec ITUnknown` とし、`ITOption` と同じように期待型・ほかの分岐と単一化する
  - ダングリングの検査（`refTarget`）は、場所の途中で `Vec` を通る `&v[i]` なども、その `Vec` を指すものとして扱う

### 5.8 整数の表現と命令選択

- 整数型の判定・命令選択は `TyInt` へ直接マッチせず、`intRepr :: Type -> Maybe (Signedness, Width)` を経由する（usize は `(Unsigned, W64)` に分解される。コード生成は u64 と同一だが型としては区別される）
- 操作スタック上の値は常に 64bit で、不変条件は「**i32 は符号拡張済み、u8・u32 はゼロ拡張済み、i64/u64/usize はそのまま**」
- 加減乗は符号によらず下位ビットが同じなので命令を共用し、u32 は直後に `IZext32`、u8 は `IZext8` を付ける（`arithFixup`）。u8 の算術命令は 32bit で行う（`opWidth` が `W8` を `W32` にする。コード生成に 8bit の算術命令は無い）。u8 の除算は `IDivU W32` で、結果は 0〜255 に収まる。`Load W8`/`LoadInd W8` はゼロ拡張して読む（`movzbq`）ので、u8 の読み出し後の正規化は要らない。`Load W32`/`LoadInd W32` は符号拡張するので、u32 の読み出し後にも `IZext32` を付ける（`loadFixup`）
- C の関数（`fsExtern`）の戻り値は型の幅より上のビットが不定なので、`ICall` の直後に正規化する（`externRetFixup`：i32 は `ISext32`、u32 は `IZext32`、u8・bool は `IZext8`、`()` は `IPop`・`Push 0`）。simplang の fn は正規形を返すので不要
- 論理演算 `And`・`Or` は、`if a { b } else { false }`・`if a { true } else { b }` として `compileIf` で作る（命令列は if と同じで、専用の命令は無い）。定数式には if を書けないので、AST では `If` に書き換えず別の構築子にしている
- ビット演算 `IAnd`・`IOr`・`IXor` は、正規形どうしなら結果も正規形なので、幅を持たず 64bit で行い、揃え直さない。整数の `!` は全ビットが 1 の値（i32・64bit は -1、u32 は 0xFFFFFFFF、u8 は 255）との `IXor`
- シフトは `IShl w`・`ISar w`（符号あり）・`IShr w`（符号なし）で、w は左辺の幅（u8 の `W8` もそのまま渡す）。`IShl` の後だけ `arithFixup` で揃える。範囲外の量は、codegen では x86 の `%cl` の扱いにまかせて幅で割った余りになり（u8 は先に `andl $7, %ecx`）、VM では定数式のために `shift amount out of range` のエラーになる。リテラルの量は `compileShift` が検査する
- 除算・剰余は符号なしなら `IDivU`・`IRemU`、大小比較は符号なしなら `ICmpLtU` 等（`cmpInstr`）
- キャスト（`castInstrs`）：u8 への変換は `IZext8`、32bit への変換はキャスト先の符号で正規化（`ISext32` / `IZext32`）、32→64bit の拡大はキャスト元の符号で拡張、u8 から 64bit と 64bit 同士は命令なし。char からは u32 と同じ変換、u8 から char へは命令なし（被演算子の型が決まらなければ u8 とみなす）
- 整数リテラルは、型が決まったところで範囲を検査する（`checkLiteralRange`）。`Neg` の直下のリテラルは符号を含めた値で検査する。トークンと AST では値を `Integer` で持ち（2^64 以上の値も検査できるように）、検査を通った値を `Push` の `Int` のビットパターンにする（u64 の最大値は -1）
- bool と () は 32bit スロットに格納する（() は常に 0）。char（`TChar`）も 32bit で、整数型ではない（`intRepr` は `Nothing`）。最大 0x10FFFF で符号ビットが立たないので、読み出しの後の揃え直しは要らない。u8 は 1 バイト（配列の要素も詰めて置く）。ポインタは指す先によらず 8 バイト（`storageWidth`）

### 5.9 const/static と定数式の評価

- `buildGlobals` が型（const はスカラー、static はスカラー・ポインタ・構造体とその配列。非公開の構造体を含む型の pub static はエラー）と名前の重複を検査し、初期値を評価する
- 定数式は `checkConstExpr` が AST で検査する（リテラル・変数参照・enum の値・単項/二項演算・キャストのみ。static の参照は不可）
- enum の列挙子は、`Color::Red` という名前（`variantKey`）の、値がタグの const として、`evalConsts` が見えている enum の分だけ表に加える（値を持つ enum は定数式に使えないが、型の誤りとして伝えるために加える）。fn 本体でも定数式でも、`PathVar` は `lookupVariant` がこの名前で Env を引く（`:` は識別子に使えないので、ほかの名前と重ならない）
- const は `evalConst` が依存する const を深さ優先で先に評価する（評価中の const に戻ってきたら循環エラー）。参照できるのは同じソースの const だけ
- 評価は、評価済みの const だけを含む Env で `compileExprTyped` にかけて命令列にし、VM（`run`、→ 8）で実行する。型検査・ラップアラウンドは通常の式と同じになる。結果は型の正規形（i32 は符号拡張、u8・u32 はゼロ拡張）に揃える
- static の配列は要素ごとに評価する（`[e; N]` は e を1回評価し、要素1つ分の並びを N 回繰り返す `SRepeat` にする。要素を並べて書いた配列は末端の値の並びへ平らにする）。構造体はフィールドごとに評価する。リテラルの検査（`structLitPlaces`）は fn の中の `compileStructLit` と共用する。値を持つ enum は、タグと、その列挙子の値を並べる
- `evalStatic` は末端の値を（先頭からのオフセット, 格納サイズ, 値）の並びとして求め、オフセットの順に並べて、隙間と末尾をパディング（`SPad`）で埋める。codegen は構造体の配置を知らなくてよい
- スライス・`&str` は、先頭アドレスと長さの2つの `SVal W64` にする。`&str` の先頭アドレスは `SStr バイト列` で、codegen が `PushStr` と同じ文字列リテラルの表からラベルを引く（同じ内容の文字列は fn の中のものとも共有する）。スライスは `evalSliceConst` が static の配列のアドレスの定数として評価し、長さは型から得る。バイト文字列リテラルの先頭アドレスは、ポインタ・スライスのどちらの static でも `SStr バイト列` にする（`evalStaticAddr`）
- スライス・`&str` の static の読み書きは、`LoadGlobalAddr S` と `LoadIndSlots`・`StoreIndSlots`（`LoadGlobal`・`StoreGlobal` は1スロットの値だけ）
- ポインタ型の要素は `evalAddrConst` がアドレスの定数として評価する（場所の評価は `evalStaticPlace` で、スライスと共用する）。受け付けるのは同じソースの static の `&X`（`SAddr X 0`）と `&T[i]`・`&T[i][j]`・`&S.x`（`SAddr T (i × 要素のバイト数)`。添字・フィールドの段ごとにオフセットを足す。i は `evalConstExpr` で usize として評価し、範囲を検査する）。アドレスはロード時まで決まらないので VM は使わない
- const の型はスカラーだけなので長さを含まない（`traverse (const Nothing)` で変換できなければ `invalid type for constant`）。static の型と `[e; N]` の長さは、const を評価した後に同じソースの const（と、長さに書けば「定数でない」とするための static）だけの Env で解決する

### 5.10 配列の長さの解決

- AST の型は長さが定数式の `TypeExpr` で、コンパイラは使う前に `resolveType env = traverse (evalArrayLen env)` で `Type` にする。`[e; N]` の長さも `evalArrayLen` で評価する
- `evalArrayLen env e`：`isConstExprShape`（定数式の形か）を検査し、式中の名前を `lookupVar` で引く。`LConst` でなければ（ローカル・static）`array length must be a constant expression`。参照した const だけを集めて `evalConstExpr` で usize として評価し、0 なら `array length must be at least 1`
- 評価に使う Env によって、参照できる const が決まる

| 箇所 | Env |
|---|---|
| let の型注釈（`compileStmtsFrom`・`blockEnv`）、fn 本体の `[e; N]`（`compileArrayInit`・`inferMaybeType`） | その位置の Env（import した const を含む） |
| fn の仮引数・戻り値（`buildFnSigs`）、extern 宣言（`validateExterns`） | 同じソースのグローバルだけ |
| static の型と初期値の `[e; N]`（`buildGlobals`・`evalStatic`） | 同じソースの const と static だけ |

- const の型は長さを含まないので、「const を評価する → シグネチャ・static の型を解決する」の順で循環なく決まる。`compile` とドライバの `importedDecls` は `buildGlobals` を `buildFnSigs` より先に呼ぶ

## 6. コード生成

- **レジスタ**：スタックマシンとして `%rax` / `%rbx` / `%rcx` を使い、値は操作スタック（`pushq`/`popq`）でやり取りする
- **即値**：`Push` は `movabsq` 経由（`pushq` の符号拡張 32bit 即値の制限を回避）
- **32bit 演算**：`addl`/`subl`/`imull`/`idivl`/`negl` の後に `cltq`/`movslq` で符号拡張して 64bit スタックへ戻す。演算ごとにラップアラウンドする
- **除算**：`cmpq $0` で除数を検査し、0 なら `.Ldiv_zero_error` へ。符号ありで除数が -1 のときは `cmove` で「被除数の符号反転・除数 1」に置き換えて割る（`最小値 / -1` で idiv が例外を起こすのを避け、最小値へラップさせる）。剰余（`IRem`/`IRemU`）も同じ命令列（`divideSigned`/`divideUnsigned`）で、`%rax` の商の代わりに `%rdx` の剰余を積む（除数が -1 なら 0 になる）
- **範囲検査**：`IBoundsCheck N` は添字を符号なしで N と比較し、範囲外なら `.Lindex_error` へ（負の添字も巨大な値として検出される）。`IBoundsCheckDyn` は N の代わりに操作スタック上の長さと比べる。`ISliceRange` は開始・終了を長さと符号なしで比べ、不正なら `.Lslice_error` へ（`..=` は 終了 < 長さ を確かめてから終了に1を足すので、一周しない）。`SliceStr` なら続けて開始・終了の位置のバイトを読み、UTF-8 の継続バイトなら `.Lstr_boundary_error` へ（長さと等しい位置は読まずに境界とする）
- **長さ 0 の比較**：`ISliceEq`・`IStrCmp` の長さは 0 になりうる。`repe cmpsb` は回数が 0 だとフラグを変えないので、直前の `cmpq`（同じレジスタどうし）で「等しい」にしておく
- **スタックフレーム**：命令列中の `Load`/`Store`/`StoreArg`/`LoadAddr` のオフセットの最大絶対値を 16 バイトに切り上げてフレームサイズとし（`Compiler.hs` の `frameSize`。切り上げる前の `localBytes` が上限 `maxFrameSize` を超える fn は `compileFnDecl` がエラーにするので、変位・即値は符号付き 32bit に収まる）、プロローグで一度だけ `subq`。エピローグは `leave`
- **関数呼び出し**：SysV AMD64 ABI。1〜6個目の引数はレジスタ（`%rdi` `%rsi` `%rdx` `%rcx` `%r8` `%r9`、`argRegs`）で渡し、7個目以降はスタックで渡す（call の時点で7個目が `(%rsp)`、8個目が `8(%rsp)`…。引数の個数に上限はない）。呼ばれた側はプロローグ直後に `StoreArg` でローカルのスロットへ退避する（7個目以降は `16(%rbp)` から8バイト間隔の位置からコピーする。`stackArgOffset`。u8 は下位 8bit のレジスタ `argReg8` から `movb` で退避する）。引数の位置はスロット単位で割り当てる（スライスは先頭ポインタと長さで2つ）。戻り値は `%rax`、2スロットの値（スライス）は `%rax`（先頭ポインタ）と `%rdx`（長さ）。`epilogueRet` が fn の戻り値の型を受け取って取り出し、`genCall` は call の後に戻り値のスロット数だけ積む
- **スタック渡しの並べ替え**：実引数は左から右へ評価して積むため、操作スタック上の並びは ABI と逆になる。7個以上の呼び出しでは `genCall` が、最後の引数から順に `pushq off(%rsp)` で7個目以降を複製して並べ直し、レジスタ渡しの分は元の位置から `movq` で読む。call 後に複製・パディング・元の引数をまとめて `addq` で捨てる
- **アライメント**：`genBody` が操作スタックの深さを左から右へ追跡し（`stackDelta`）、`call` 直前に 16 バイト境界からずれていれば `subq $8` でパディングする（7個以上の呼び出しでは、スタック渡しの引数と call の間に隙間ができないよう、複製より先にパディングを積む）。`printf`/`puts`/`exit` の直前は `andq $-16, %rsp` で強制的に揃える
- **ラベルの深さ**：ブロック式・if 式・while 式・for 式により if/while/for/break/continue/return は式の途中（操作スタックが空でない位置）にも現れるため、`genBody` は2パスで深さを決める。まず `labelDepths` が各ラベルの深さを求め（フォールスルーの深さ。無条件ジャンプの後でフォールスルーが無ければ、先に現れた `Jmp`/`JmpIfZero` の深さ。`JmpDrop` は根拠にしない）、生成時はラベルの位置で深さを置き直す。無条件ジャンプから次のラベルまでは到達不能なので深さは不明とする。`JmpDrop L` は現在の深さと L の深さの差だけ `addq $8k, %rsp` で捨ててから `jmp` する
- **main**：他の fn と同じく `compileFnDecl` でコンパイルするが、`ret` の代わりに戻り値を型に応じたフォーマットで `printf` して終了するエピローグで終わる（`epilogue`）。char はエピローグの中で UTF-8 に符号化し、`&str` と同じ書式で表示する。そのため main は呼び出せない
- **シンボル名（名前マングリング）**：fn（main を除く）・static は `mangle modName name` = `_SL` ＋ 長さ付きのモジュール名 ＋ 長さ付きの名前（数字か `_` で始まる要素は長さの後に区切りの `_` を挟む。Rust の v0 方式と同じ）。モジュール名はソースの basename の `-` を `_` に置き換えたもの（`moduleName`。英数字と `_` 以外が残ればエラー）。ユーザーのシンボルはすべて `_SL` で始まるので、ランタイムが呼ぶ libc の `puts`/`exit`/`printf` と衝突しない（docs/step039.md）
- **シンボル**：pub の fn・static と main だけを `.globl` で公開する（`codegen` が `cmPublic` を受け取る）。非公開の fn・static はファイルローカルなシンボルになり、ほかのオブジェクトと同名でも衝突しない。`call` の対象や参照した static が未定義なら外部参照になる。`.L` ラベル（rodata の `.Lfmt64` 等を含む）はファイルローカルで、ユーザーのシンボルと衝突しない
- **static**：`.data` セクションに（pub なら `.globl` と）`.balign`・`.quad`（64bit）／`.long`（32bit）／`.byte`（8bit）で初期値を（同じ幅の値が続く間は1行にまとめて）、`.zero` でパディングを置き（`dataSection`。`SRepeat` は、すべて 0 なら `.zero`、1つの整数なら `.fill`、それ以外は `.rept` … `.endr`。docs/step075.md 1.4。アドレスの定数は `.quad X` / `.quad T+16` と書き、PIE でもロード時の再配置で解決される）、RIP 相対（`name(%rip)`）で読み書きする。32bit の読み出しは `movslq` で、u32 は `loadFixup` でゼロ拡張し直す。8bit は `movzbq` で読み、`movb` で書く
- **共通部**：エラー処理（`.Ldiv_zero_error`、`.Lindex_error`、`.Lslice_error`、`.Lstr_boundary_error`：メッセージを `puts` して `exit(1)`。`runtimeErrors`。`None` への `unwrap()` の `.Lunwrap_error`（`unwrapError`）だけは、使うファイルにだけ出力する）と rodata（`rodataSection`）はファイルごとに1回出力する。末尾にスタックを実行不可にする `.note.GNU-stack` を置く
- **ヒープ**：`.Lbuf_clone`（`bufClone`）は、`malloc` で「要素数 × 要素の大きさ + 1」バイトを確保して中身を写し、末尾に NUL を置き、書き込み先に先頭アドレス・長さ・容量を入れる。要素数 0 なら確保せず、`.Lempty_buf` を指す容量 0 の値にする。確保できなければ `.Lalloc_error` へ。使うファイルにだけ出力する
- **文字列リテラル・バイト文字列リテラル**：`codegen` がファイル内の `PushStr` のバイト列を出現順に集め（同じ内容は1つにまとめる）、`.LstrLit0`・`.LstrLit1`… のラベルを振って `.rodata` に `.byte …, 0`（末尾に NUL）で置く（`strLitSection`。`.s` は常に ASCII になる）。`genBody` はバイト列からラベルを引く関数を受け取り、`PushStr` を `leaq .LstrLitN(%rip), %rax` にする
- **main の &str**：`printf("%.*s\n", 長さ, 先頭ポインタ)` で表示する（`.LfmtStr`）

## 7. ドライバ

`src/Driver.hs` の `build :: BuildOpts -> IO (Either String ())` がビルド全体を担う。

- 入力の種類を拡張子で判定し、`-p`/`-i`/`-S`/`-c` との組み合わせを検証する（`classifyInputs`）
- 文字コード：`app/Main.hs` の `main` は、コマンドライン引数を読む前に `setUtf8Encoding` を呼び、GHC のロケール・ファイル名・C との受け渡し・標準出力・標準エラー出力の文字コードを `UTF-8//ROUNDTRIP` にする。テストの `main` も同じ関数を呼ぶ
- ソースの読み込み（`loadModule`）：バイト列として読み（`Data.ByteString.readFile`）、`decodeSource` が UTF-8 として解読し（`decodeUtf8'`。誤りは `invalid UTF-8 in source file`）、先頭の BOM を取り除き、CRLF を LF にそろえてからパースし、`Module`（表示用のパス `modPath`・正規化したパス `modCanonical`・AST `modProgram`）を返す。`-p` はこれを `showPretty` で整形して書き出す（import の解決・型検査は行わない）
- import の解決（`resolveImports`）：import を書いたソースのディレクトリからの相対パス。同一ファイルの判定は `canonicalizePath`
- 1ソースのコンパイル（`compileIR`）：ソースのモジュール名（`moduleNameOf`）を求め、**直接** import したソースのシグネチャとグローバル（`buildGlobals` で const を評価したもの）のうち、pub の定義（`publicNames`）だけを集めて `compile` に渡す（`importedDecls`。構造体だけは、import を再帰的にたどった先（`collectSources`）のすべてのソースのものを集める。直接 import していないソースの構造体も、pub の fn の戻り値やフィールドの型として現れるため。名前の対応表には直接 import した pub の構造体だけを入れる。import 先のシグネチャ・グローバルは import 先のモジュール名で作るので、呼ぶ側も定義した側と同じシンボル名を使う。評価はソース全体で行うので、pub の const が非公開の const を参照してもよい。import 先のシグネチャの配列の長さは import 先自身の const で解決する。import 先どうしの pub の同名もここで検査する）。結果は codegen の入力のレコード `CodegenInput`（`public` 公開シンボル・`statics` static の初期値・`fns` main 以外の fn・`mainPart` main）で、`genAsm` がアセンブリに、`showPretty` が `.sli` の中身（pretty-simple の `pShowNoColor` で整形したもの。`.slp` と共通）にする
- リンクまでの一括処理：入力から import を再帰的にたどって全ソースを集め（`collectSources`、循環可）、main がちょうど1つであることを検査する（`checkLinkUnits`）。fn・static のシンボル名はモジュール名（basename）を含み、basename の一意性は中間ファイル名の検査（`checkIntermediates`）が保証するので、シンボルの重複は検査しない
- 中間ファイル：`OUTDIR/basename.s` / `.o`、一括処理のソースでは `OUTDIR/basename.slp`・`.sli` も（`.slp` は `collectSources` で読み込んだ `Module` を `toParsed` で書き出し、`.sli` は `toAsm` の引数で作るかを決める。`-c` ではどちらも作らない）。名前の衝突を事前に検査し（`checkIntermediates`）、`-d` が無ければ成功・失敗を問わず `finally` で削除する
- gcc：`gcc -c X.s -g -o X.o`（アセンブル）、`gcc OBJS... -o OUTPUT`（リンク）を `readProcessWithExitCode` で呼ぶ
- エラーは `ExceptT String IO` で伝播させ、ファイル単位の処理のエラーにはファイル名を前置する（`inFile`）

## 8. テスト用スタック VM

`Compiler.run :: [Instr] -> Either String Int` は中間命令列を直接実行する簡易 VM で、テストと定数式の評価（→ 5.9）で使う。
アドレスは %rbp=0 とみなしたオフセット値で表現し、`trunc`/`zext32`/`divU`/`remU` で実機の切り詰め・拡張・符号なし除算を再現する。
ジャンプは、定数式の `&&`・`||` のために前方への `Jmp`/`JmpIfZero` だけを扱う（飛び先のラベルまで命令を読み飛ばす）。後方へのジャンプ・`JmpDrop`・関数呼び出し（`ICall`）・引数の退避（`StoreArg`）・static の読み書き（`LoadGlobal` 等）は扱わないため、ループや関数・static を含む命令列は結合テストで検証する。

## 9. テスト

フレームワークは Hspec（`test/Spec.hs`）。

| カテゴリ | 内容 |
|---|---|
| tokenize / parse | 字句・構文、演算子の優先順位、エラーケース |
| compile / 意味論エラー | 生成される命令列、型エラー・未宣言変数などのコンパイルエラー |
| run（VM） | 中間命令列の実行結果 |
| codegen | プロローグ/エピローグ、各命令の x86-64 への変換 |
| 結合テスト | gcc でアセンブル・リンクして実行し、標準出力と終了コードを検証する |
| Driver | 一時ディレクトリに複数ソースを書き出し、`build` の一括処理・段階的ビルド・中間ファイルの削除・各種エラーを検証する |

- 命令列・アセンブリを検査するテストは、`test/Spec.hs` の補助関数 `compileMain`（import なしで `compile` を呼び、main を必須として (main 以外の fn, main の戻り値型, main の命令列) を返す）と `codegenMain`（公開シンボル・static なしで `codegen` を呼ぶ）を使う。テストのソースのモジュール名は `testModule`（`"main"`）で、期待するシンボル名は `sym`（`mangle testModule`）で書く

結合テスト・Driver のテストは `withSystemTempDirectory` で一時ディレクトリを管理する。

### CI

GitHub Actions（`.github/workflows/ci.yml`）が、`main` への push・PR・手動実行のたびに `ubuntu-latest` 上でビルドとテストを実行する。

- GHC のバージョンは `cabal.project` の `with-compiler` から読み取る（CI 側には書かない。GHC を上げるときは `cabal.project` だけを変える）。cabal-install は最新版
- 依存パッケージのビルド結果（cabal store）を、GHC のバージョンとビルドプラン（`plan.json`）のハッシュをキーにキャッシュする
- 結合テストはランナーに入っている gcc で実行する
- 別のジョブ（`format`）で Nix を入れ、devShell の ormolu で整形を検査する（`ormolu --mode check`）。ormolu の版は ci.yml に書かず `flake.lock` から決まる

## 10. 依存パッケージ

| パッケージ | 用途 |
|---|---|
| `optparse-applicative` | コマンドライン引数の解析 |
| `process` | gcc の呼び出し（`readProcessWithExitCode`） |
| `directory` / `filepath` | import の解決、中間ファイル、テンポラリディレクトリ |
| `containers` | `Env`・`FnSigs`・`Globals` の `Map` |
| `transformers` | `StateT`（ラベル番号）、`ExceptT`（ドライバのエラー伝播） |
| `pretty-simple` / `text` | `.slp`・`.sli`（`-p`・`-i` の出力、一括処理の中間ファイル）の整形（`pShowNoColor`。戻り値は `Text`） |
| `hspec` / `temporary` | テスト専用 |

## 11. 開発環境と整形

GHC・cabal・HLS は ghcup で管理する（GHC の版は `cabal.project` の `with-compiler`）。
コードの整形は ormolu で行い、その版は `flake.nix` の devShell（`ormolu` と、テストで使う `valgrind`）と `flake.lock` で固定する。`valgrind` の実行には、OS 側に glibc のシンボル情報（Ubuntu では `libc6-dbg`）も要る。

Haskell の言語の版は GHC2024 で、`.cabal` の共通の stanza（`common-options`）に1か所だけ書く。GHC2024 は GHC 9.10 以降が必要なため、`base` の下限は 4.20 とする。

- `LambdaCase`・`TupleSections`・`ScopedTypeVariables`・`TypeApplications` などは、プラグマを書かずに使える
- import の qualified は後置き（`import Data.Map qualified as Map`）で書く。ormolu が `.cabal` の言語の版を読み、この形に揃える
- `MonoLocalBinds`（GHC2024 の `GADTs` が有効にする）のため、外側の局所変数を使う局所的な束縛（`let`・`where`）は、シグネチャが無いと一般化されない。そのような局所関数を2つ以上の型で使うときは、局所関数にシグネチャを付ける。シグネチャで外側の型変数を指すには、外側の関数のシグネチャに `forall` を書く（docs/step038.md の 1.3）

| 使う場面 | 整形の仕組み |
|---|---|
| エディタ（nvim・VS Code） | HLS の設定 `haskell.plugin.ormolu.config.external = true` で、HLS 内蔵ではなく PATH の `ormolu` を使わせ、保存時に整形する（設定は各自のエディタ側で行う） |
| Claude Code | `.claude/settings.json` の PostToolUse hook（`Write`・`Edit`）が `.claude/hooks/ormolu.sh` を実行し、書いた `.hs` を整形する。ormolu は `direnv exec` で devShell から取る。見つからなければ利用者にエラーを示し、構文エラーで整形できなければ内容を Claude に返す |
| CI | `format` ジョブで `nix develop --command ormolu --mode check`（9. テストの CI の節） |

- 初回は、プロジェクトで `direnv allow` を実行する（`.envrc` の `use flake` により、nix-direnv が devShell の PATH を載せる）。VS Code は direnv 拡張（`mkhl.direnv`）で PATH を受け取る
- 全ファイルの整形：`ormolu --mode inplace $(git ls-files '*.hs')`
- 整形だけのコミットは `.git-blame-ignore-revs` に登録し、`git blame` が飛ばすようにする。GitHub の Blame 画面はこのファイルを自動で読むが、ローカルの git は読まないため、clone ごとに一度 `git config blame.ignoreRevsFile ':(optional).git-blame-ignore-revs'` を設定する。`:(optional)` を付けないと、このファイルが無いコミット（step027 より前）で `git blame` がエラーになる

### ormolu の版を変えるとき

`flake.nix` / `flake.lock` だけを変える（hook・エディタの設定・ci.yml は変えない）。

| 変えたい版 | 方法 |
|---|---|
| nixpkgs の最新の版 | `nix flake update` |
| nixpkgs にある別の版（`haskellPackages.ormolu_0_7_4_0` など） | `flake.nix` で `pkgs.ormolu` を差し替える |
| nixpkgs に無い版 | その版を含む nixpkgs のリビジョンを別の入力として固定する、または `haskellPackages.callHackage` で Hackage からビルドする |

1. `flake.nix` / `flake.lock` の更新をコミットする
2. 全 `.hs` を整形し直し、整形だけのコミットを作る
3. 2 のハッシュを `.git-blame-ignore-revs` に追記する
4. 起動中のエディタは古い PATH を持ち続けるため、再起動する
