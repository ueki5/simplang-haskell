module Parser (Token (..), Expr (..), Stmt (..), Visibility (..), FnDecl (..), ExternFn (..), GlobalKind (..), GlobalDecl (..), StructDecl (..), EnumDecl (..), Pattern (..), Width (..), Signedness (..), TypeOf (..), Type, TypeExpr, Program (..), RangeEnd (..), ForIter (..), Body, intRepr, emptyParens, variantLabel, tokenize, parse) where

import Control.Monad (when)
import Data.Char (digitToInt, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, toUpper)
import Numeric (showHex)

data Token
  = -- 値は型の範囲の検査（compile 側の checkLiteralRange）まで、桁あふれしない Integer で持つ
    TInt Integer
  | -- 'i32'/'i64'/'u32'/'u64'/'usize'サフィックス付き整数リテラル（例: `9999i64`）。空白を挟まず直接連結される。
    -- 型は常に整数型（intRepr が Just を返す型）
    TIntSuffixed Integer Type
  | TIdent String
  | TLet
  | TIf
  | TElse
  | TWhile
  | TFor
  | TIn
  | TBreak
  | TContinue
  | TTrue
  | TFalse
  | TFn
  | TReturn
  | TImport
  | TConst
  | TStatic
  | TPub
  | -- `struct`（型の TStruct と区別するため Kw を付ける）
    TStructKw
  | -- `enum`（型の TEnum と区別するため Kw を付ける）
    TEnumKw
  | TMatch
  | TExtern
  | -- 文字列リテラル `"..."`（import のパス指定にのみ使う。エスケープは無い）
    TString String
  | -- バイト文字列リテラル `b"..."`（エスケープを処理した後のバイト列）
    TByteString [Int]
  | -- 文字リテラル `'a'`
    TCharLit Char
  | TArrow
  | -- '=>'（match の腕）
    TFatArrow
  | -- '_'（match のパターン）
    TUnderscore
  | TComma
  | TColon
  | -- '::'
    TPathSep
  | TAssign
  | TEq
  | TNeq
  | TLt
  | TLe
  | TGt
  | TGe
  | TBang
  | TAs
  | TSemicolon
  | TPlus
  | TMinus
  | TStar
  | TSlash
  | TPercent
  | -- 前置ならアドレス、二項ならビットの AND
    TAmp
  | -- 短絡評価の論理演算子（`&&` は、型と前置の位置では `&` 2つに分けて読む。docs/step066.md 1.2）
    TAndAnd
  | TOrOr
  | TPipe
  | TCaret
  | TShl
  | TShr
  | TLParen
  | TRParen
  | TLBrace
  | TRBrace
  | TLBracket
  | TRBracket
  | TDot
  | -- 範囲の `..`（終了を含まない）と `..=`（終了を含む）
    TDotDot
  | TDotDotEq
  deriving (Show, Eq)

data Expr
  = Lit Integer
  | -- 'i32'/'i64'/'u32'/'u64'/'usize'サフィックスで型を固定した整数リテラル（例: `9999i64`）。Litと異なりexpectedとは無関係に型が確定する
    LitTyped Integer Type
  | BoolLit Bool
  | -- ユニット値 `()`。fn本体の末尾式の省略や `return;` もパーサでこれへ脱糖する
    UnitLit
  | Var String
  | Add Expr Expr
  | Sub Expr Expr
  | Mul Expr Expr
  | Div Expr Expr
  | Rem Expr Expr
  | -- ビット演算とシフト（整数専用。シフト量は左辺と違う整数型でもよい。docs/step065.md）
    BitAnd Expr Expr
  | BitOr Expr Expr
  | BitXor Expr Expr
  | Shl Expr Expr
  | Shr Expr Expr
  | Neg Expr
  | Eq Expr Expr
  | Neq Expr Expr
  | Lt Expr Expr
  | Le Expr Expr
  | Gt Expr Expr
  | Ge Expr Expr
  | -- 短絡評価の論理演算 && / ||（bool 専用）
    And Expr Expr
  | Or Expr Expr
  | -- bool の論理否定・整数の全ビットの反転（型で区別する）
    Not Expr
  | -- `expr as i64` / `expr as char` など（キャスト先は整数型と char のみ）
    Cast Expr Type
  | Call String [Expr]
  | AddrOf Expr
  | Deref Expr
  | -- 文字列リテラル `"..."`（エスケープを処理した後の Unicode の文字列。型は &str で、compile 側が UTF-8 に符号化する）
    StrLit String
  | -- バイト文字列リテラル `b"..."`（型は &[u8; N]。空のものはパーサでエラーにする。docs/step072.md）
    ByteStrLit [Int]
  | -- 文字リテラル `'a'`（型は char）
    CharLit Char
  | -- 配列リテラル `[e1, e2, ...]`（letの初期化式でのみ使える）
    ArrayLit [Expr]
  | -- 繰り返し配列リテラル `[e; N]`（letの初期化式でのみ使える。N は usize の定数式で、compile 側で評価する）
    ArrayRepeat Expr Expr
  | -- 添字アクセス `a[i]`（添字はusize型）
    Index Expr Expr
  | -- 添字の位置の範囲 `a[1..3]`（基底, 開始, 終了。省略した端は Nothing）。値ではなく大きさの決まらない場所で、
    -- `&` を付けた AddrOf (SliceRange ..) だけが部分スライスになる（docs/step061.md 1.2）
    SliceRange Expr (Maybe Expr) (Maybe (RangeEnd, Expr))
  | -- メソッド呼び出し `e.name(args)`（受け付けるメソッドと型の組み合わせはcompile側で検査する）
    MethodCall Expr String [Expr]
  | -- `s.get(a..b)`（項目は SliceRange と同じ）。範囲が正しければ Some(&s[a..b])、そうでなければ None（docs/step086.md 1.7）
    GetRange Expr (Maybe Expr) (Maybe (RangeEnd, Expr))
  | -- 型を決めた式（メソッドの置き換え lowerMethod だけが作る。ソースには書けない）
    Typed Expr Type
  | -- None への unwrap() のエラーで終わる式（型は発散型 !。lowerMethod だけが作る）
    UnwrapFailed
  | -- 型に属する関数の呼び出し `String::from(e)`（型名, 関数名, 実引数。受け付ける組み合わせは compile 側で検査する）
    PathCall String String [Expr]
  | -- enum の値 `Color::Red`（enum 名, 列挙子名）
    PathVar String String
  | -- 構造体リテラル `Point { x: 1, y: 2 }`（フィールドは書いた順。`Point { x }` は `x: Var "x"` へ脱糖する）
    StructLit String [(String, Expr)]
  | -- フィールドの参照 `e.x`（e は構造体の場所か、構造体へのポインタ）
    Field Expr String
  | -- ブロック式 `{ stmt* expr? }`（値は末尾式。末尾式の省略は UnitLit へ脱糖する）
    Block Body
  | -- if/else-if*/else? 式（分岐は [(条件式, 本体)] の列＋任意のelse本体。値は選ばれた分岐の末尾式で、else が無ければ else { () } とみなす）
    If [(Expr, Body)] (Maybe Body)
  | -- match 式（対象, 腕の列）。腕は '|' で区切ったパターンの列と本体で、本体が { } でなければ、その式を末尾式とする。
    -- 網羅性は対象の型が要るので、compile 側で検査する（docs/step083.md 1.5）
    Match Expr [([Pattern], Body)]
  | -- while 条件式 {...}（条件が真である間、本体を繰り返す。値は常に ()。本体の末尾式は () でなければならない）
    While Expr Body
  | -- for 変数 in 取り出すもの {...}（変数は for が宣言し、本体の中だけで見える。値と本体の末尾式は While と同じく ()）
    For String ForIter Body
  deriving (Show, Eq)

-- for が順に取り出すもの
data ForIter
  = -- 範囲 開始..終了 / 開始..=終了
    ForRange Expr RangeEnd Expr
  | -- 配列へのポインタ・スライスの要素（変数は要素へのポインタ。docs/step064.md）
    ForEach Expr
  deriving (Show, Eq)

-- 範囲の終了を含まない（`..`）か含む（`..=`）か
data RangeEnd = ExclusiveEnd | InclusiveEnd
  deriving (Show, Eq)

data Stmt
  = SLet String TypeExpr Expr
  | -- 型注釈を省略したlet（例: `let x = 5;`）。型はcompileExprTyped側でinferTypeにより推論する
    SLetInferred String Expr
  | SAssign String Expr
  | -- 場所式（配列要素・デリファレンス）への代入 `a[i] = expr;` / `p[i] = expr;` / `*p = expr;`
    SAssignPlace Expr Expr
  | -- 文の位置の with-block 式（Block/If/While/For を ';' 無しで置いたもの。直後が '}' でないもの。値は () でなければならない）
    SExprWithBlock Expr
  | -- 直近の外側ループを抜ける
    SBreak
  | -- 直近の外側ループの条件再評価へ進む
    SContinue
  | -- 関数の早期リターン（値を省略した `return;` は `SReturn UnitLit` へ脱糖する）
    SReturn Expr
  | -- 式文 `expr;`（式を評価して値を捨てる。値の型は問わない）
    SExpr Expr
  deriving (Show, Eq)

-- match のパターン: 列挙子 `Shape::Rect(w, _)`（enum 名, 列挙子名, 取り出す値を入れる変数の列。`_` は Nothing）と、残りすべてに一致する `_`
data Pattern = PVariant String String [Maybe String] | PWild
  deriving (Show, Eq)

-- 文の列 + 末尾式（関数本体の形。省略された末尾式は UnitLit へ脱糖済み）
type Body = ([Stmt], Expr)

-- トップレベルの定義の公開範囲（既定は Private。`pub` を付けた定義だけを import したソースから使える）
data Visibility = Private | Public
  deriving (Show, Eq)

-- 関数定義: 公開範囲, 名前, 仮引数(名前, 型)の列, 戻り値の型, 本体。
-- シグネチャは宣言だけで確定する（仮引数の型注釈は必須。'->' を省略した戻り値型は () とする）
data FnDecl = FnDecl Visibility String [(String, TypeExpr)] TypeExpr Body
  deriving (Show, Eq)

-- extern "C" ブロックの中の C の関数の宣言: 公開範囲, 名前, 仮引数(名前, 型)の列, 戻り値の型（本体は無い）。
-- 呼び出しはマングリングしない宣言どおりの名前で行う
data ExternFn = ExternFn Visibility String [(String, TypeExpr)] TypeExpr
  deriving (Show, Eq)

-- トップレベルの const（コンパイル時定数）と static（静的領域に置くグローバル変数）の区別
data GlobalKind = GConst | GStatic
  deriving (Show, Eq)

-- const/static の定義: 公開範囲, 種類, 名前, 型（注釈は必須）, 初期値（定数式であることはcompile側で検査する）
data GlobalDecl = GlobalDecl Visibility GlobalKind String TypeExpr Expr
  deriving (Show, Eq)

-- 構造体の定義: 公開範囲, 名前, フィールド(公開範囲, 名前, 型)の列（宣言順）。
-- 非公開のフィールドは、定義したソースの外では使えない
data StructDecl = StructDecl Visibility String [(Visibility, String, TypeExpr)]
  deriving (Show, Eq)

-- enum の定義: 公開範囲, 名前, 列挙子(名前, 持つ値の型の列)の列（宣言順。位置がタグになる。docs/step083.md 1.1・step084.md）
data EnumDecl = EnumDecl Visibility String [(String, [TypeExpr])]
  deriving (Show, Eq)

-- 1ソースファイル分のプログラム: 先頭の import の列（importを書いたソースからの相対パス）と、
-- const/static の定義の列、fn 定義の列（const/static と fn は混在して書けるが、宣言順に意味は無い）。
-- main は任意（単体コンパイルでは無くてもよく、リンクする全ソースでちょうど1つあればよい）
data Program = Program
  { progImports :: [FilePath],
    progGlobals :: [GlobalDecl],
    progFns :: [FnDecl],
    -- extern "C" ブロックで宣言した C の関数（全ブロックの宣言を出現順に並べたもの）
    progExterns :: [ExternFn],
    -- 構造体の定義
    progStructs :: [StructDecl],
    -- enum の定義
    progEnums :: [EnumDecl]
  }
  deriving (Show, Eq)

-- 整数演算・変数のビット幅（codegenのレジスタ幅）。W8 は u8 の格納幅とシフト量の切り詰めにだけ使い、
-- u8 の演算は32bitで行う（compile 側の opWidth）
data Width = W8 | W32 | W64 deriving (Show, Eq)

-- 整数の符号の有無（i32/i64 は Signed、u32/u64 は Unsigned）
data Signedness = Signed | Unsigned deriving (Show, Eq)

-- ソースレベルの論理型。Width は整数のレジスタ幅を表すのに対し、
-- Type はレジスタ幅を持たない bool・再帰的なポインタ型・配列型も含めたソース上の型を表す。
-- TUsize は配列の添字用の型で、表現・命令列は u64 と同一だが u64 とは別の型として扱う（Rust準拠）。
-- TArray の要素型にはスライス・&str 以外の型を置ける（配列の配列も可）。
-- TStruct は構造体。名前だけを持ち、フィールドと配置は compile 側の表（Structs）で引く。組み込みの型名でない型名は、
-- パース時にはすべて TStruct とし、定義の有無は compile 側で検査する（docs/step053.md 1.1）。
-- compile 側で解決した型では、ほかのソースの構造体の名前は「モジュール名::名前」になる（docs/step056.md 1.1）
-- TEnum は enum（名前と、宣言順の列挙子の名前）。値は列挙子のタグ（0 からの番号）で、bool と同じく32bitスロットに置く。
-- TDataEnum は、値を持つ列挙子のある enum。中身は TEnum と同じで、構造体と同じくメモリ上で扱い、配置は Structs で引く（docs/step084.md 1.2）。
-- パース時には構造体と区別できないので TStruct とし、compile 側で型を解決するときに TEnum・TDataEnum にする（docs/step083.md）
-- TOption T は組み込みの Option<T>。列挙子 None・Some(T) を持つ enum として、TDataEnum と同じくメモリ上で扱う（docs/step085.md）
-- TVec T は組み込みの Vec<T>（ヒープ上の可変長の配列。先頭ポインタ・長さ・容量の 24 バイトで、TOwnedStr と同じ扱い。docs/step087.md）
-- TUnit はユニット型 `()`（値は `()` のみ。実行時は bool と同じく32bitスロットに常に0を格納する）
-- TSlice T はスライス `&[T]`（先頭ポインタと長さの組。`[T]` 単独の型は持たない）
-- 配列の長さの表現 n でパラメータ化している。ソース上の型（TypeExpr）は長さを定数式のまま持ち、
-- compile 側が const を評価した後で長さを数に解決した型（Type）にする（traverse で長さを評価する）
-- TChar は char（Unicode のスカラー値。整数型ではないので intRepr は Nothing。docs/step073.md 1.1）
-- TStr は &str（UTF-8 のバイト列への参照。先頭ポインタとバイト長の組で、&[u8] と同じ表現の別の型。str 単独の型は持たない）
-- TOwnedStr は String（ヒープ上の文字列。先頭ポインタ・長さ・容量の 24 バイトで、配列・構造体と同じくメモリ上で扱う。docs/step078.md）
data TypeOf n = TyInt Signedness Width | TUsize | TBool | TChar | TUnit | TPtr (TypeOf n) | TArray (TypeOf n) n | TSlice (TypeOf n) | TStr | TOwnedStr | TStruct String | TEnum String [String] | TDataEnum String [String] | TOption (TypeOf n) | TVec (TypeOf n)
  deriving (Show, Eq, Functor, Foldable, Traversable)

-- 長さを解決済みの型（コンパイラの内部・キャスト・サフィックス付きリテラルで使う）
type Type = TypeOf Int

-- ソース上の型（配列の長さが定数式。let・fn・extern・const/static の型注釈）
type TypeExpr = TypeOf Expr

-- 整数型の (符号の有無, レジスタ幅) への分解（usize は u64 と同じ表現）。整数型でなければ Nothing
intRepr :: Type -> Maybe (Signedness, Width)
intRepr (TyInt sg w) = Just (sg, w)
intRepr TUsize = Just (Unsigned, W64)
intRepr _ = Nothing

-- Lexer

tokenize :: String -> Either String [Token]
tokenize [] = Right []
tokenize ('=' : '=' : cs) = (TEq :) <$> tokenize cs
tokenize ('=' : '>' : cs) = (TFatArrow :) <$> tokenize cs
tokenize ('!' : '=' : cs) = (TNeq :) <$> tokenize cs
tokenize ('&' : '&' : cs) = (TAndAnd :) <$> tokenize cs
tokenize (':' : ':' : cs) = (TPathSep :) <$> tokenize cs
tokenize ('|' : '|' : cs) = (TOrOr :) <$> tokenize cs
tokenize ('<' : '<' : cs) = (TShl :) <$> tokenize cs
tokenize ('>' : '>' : cs) = (TShr :) <$> tokenize cs
tokenize ('<' : '=' : cs) = (TLe :) <$> tokenize cs
tokenize ('>' : '=' : cs) = (TGe :) <$> tokenize cs
tokenize ('-' : '>' : cs) = (TArrow :) <$> tokenize cs
-- バイトリテラル b'a'（u8 の型サフィックス付き整数リテラルと同じトークンにする）
tokenize ('b' : '\'' : cs) = do
  (v, rest) <- byteLiteral cs
  (TIntSuffixed (toInteger v) (TyInt Unsigned W8) :) <$> tokenize rest
-- 文字リテラル 'a'
tokenize ('\'' : cs) = do
  (c, rest) <- charLiteral cs
  (TCharLit c :) <$> tokenize rest
-- バイト文字列リテラル b"..."
tokenize ('b' : '"' : cs) = do
  (bytes, rest) <- byteStringLiteral cs
  (TByteString bytes :) <$> tokenize rest
tokenize (c : cs)
  | isAsciiSpace c = tokenize cs
  | isDigit c = do
      let (literal, rest) = span isIdentChar (c : cs)
      token <- integerLiteral literal
      (token :) <$> tokenize rest
  | isAsciiAlpha c =
      let (ident, rest) = span isIdentChar (c : cs)
       in case ident of
            "let" -> (TLet :) <$> tokenize rest
            "if" -> (TIf :) <$> tokenize rest
            "else" -> (TElse :) <$> tokenize rest
            "while" -> (TWhile :) <$> tokenize rest
            "for" -> (TFor :) <$> tokenize rest
            "in" -> (TIn :) <$> tokenize rest
            "break" -> (TBreak :) <$> tokenize rest
            "continue" -> (TContinue :) <$> tokenize rest
            "true" -> (TTrue :) <$> tokenize rest
            "false" -> (TFalse :) <$> tokenize rest
            "fn" -> (TFn :) <$> tokenize rest
            "return" -> (TReturn :) <$> tokenize rest
            "as" -> (TAs :) <$> tokenize rest
            "import" -> (TImport :) <$> tokenize rest
            "const" -> (TConst :) <$> tokenize rest
            "static" -> (TStatic :) <$> tokenize rest
            "struct" -> (TStructKw :) <$> tokenize rest
            "enum" -> (TEnumKw :) <$> tokenize rest
            "match" -> (TMatch :) <$> tokenize rest
            "pub" -> (TPub :) <$> tokenize rest
            "extern" -> (TExtern :) <$> tokenize rest
            _ -> (TIdent ident :) <$> tokenize rest
  | c == '"' = do
      (str, rest) <- stringLiteral cs
      (TString str :) <$> tokenize rest
  | c == '+' = (TPlus :) <$> tokenize cs
  | c == '-' = (TMinus :) <$> tokenize cs
  | c == '*' = (TStar :) <$> tokenize cs
  | c == '/' = (TSlash :) <$> tokenize cs
  | c == '%' = (TPercent :) <$> tokenize cs
  | c == '&' = (TAmp :) <$> tokenize cs
  | c == '|' = (TPipe :) <$> tokenize cs
  | c == '^' = (TCaret :) <$> tokenize cs
  | c == '(' = (TLParen :) <$> tokenize cs
  | c == ')' = (TRParen :) <$> tokenize cs
  | c == '{' = (TLBrace :) <$> tokenize cs
  | c == '}' = (TRBrace :) <$> tokenize cs
  | c == '[' = (TLBracket :) <$> tokenize cs
  | c == ']' = (TRBracket :) <$> tokenize cs
  | c == '.', '.' : '=' : rest <- cs = (TDotDotEq :) <$> tokenize rest
  | c == '.', '.' : rest <- cs = (TDotDot :) <$> tokenize rest
  | c == '.' = (TDot :) <$> tokenize cs
  | c == ',' = (TComma :) <$> tokenize cs
  | c == ':' = (TColon :) <$> tokenize cs
  | c == '=' = (TAssign :) <$> tokenize cs
  | c == '!' = (TBang :) <$> tokenize cs
  | c == '<' = (TLt :) <$> tokenize cs
  | c == '>' = (TGt :) <$> tokenize cs
  | c == ';' = (TSemicolon :) <$> tokenize cs
  -- '_' で始まる識別子は無い
  | c == '_', not (any isIdentChar (take 1 cs)) = (TUnderscore :) <$> tokenize cs
  | otherwise = Left ("unexpected character: " ++ describeChar c)
  where
    -- ASCII 以外の文字は、全角空白のように見分けにくいものがあるのでコードポイントも示す
    describeChar ch
      | fromEnum ch < 0x80 = [ch]
      | otherwise = [ch] ++ " (U+" ++ hex4 (fromEnum ch) ++ ")"
    hex4 n = let h = map toUpper (showHex n "") in replicate (4 - length h) '0' ++ h

-- バイトリテラルの b' より後ろ（1文字かエスケープと、閉じる '）を読み、値と残りを返す
byteLiteral :: String -> Either String (Int, String)
byteLiteral ('\\' : cs) = do
  (v, rest) <- escapeSequence cs
  case rest of
    ('\'' : rest') -> Right (v, rest')
    _ -> Left "invalid byte literal"
byteLiteral (c : '\'' : rest)
  | c == '\'' || c == '\n' = Left "invalid byte literal"
  | fromEnum c >= 0x80 = Left "non-ASCII character in byte literal"
  | otherwise = Right (fromEnum c, rest)
byteLiteral (c : _)
  | fromEnum c >= 0x80 = Left "non-ASCII character in byte literal"
byteLiteral _ = Left "invalid byte literal"

-- エスケープシーケンス（'\' の後ろ）を読み、値と残りを返す。\xHH は2桁の16進で 0x00〜0xFF
-- （バイトリテラル・文字列リテラル・バイト文字列リテラルで共用する）
escapeSequence :: String -> Either String (Int, String)
escapeSequence ('n' : rest) = Right (10, rest)
escapeSequence ('r' : rest) = Right (13, rest)
escapeSequence ('t' : rest) = Right (9, rest)
escapeSequence ('\\' : rest) = Right (92, rest)
escapeSequence ('\'' : rest) = Right (39, rest)
escapeSequence ('"' : rest) = Right (34, rest)
escapeSequence ('0' : rest) = Right (0, rest)
escapeSequence ('x' : h1 : h2 : rest)
  | isHexDigit h1 && isHexDigit h2 = Right (digitToInt h1 * 16 + digitToInt h2, rest)
escapeSequence ('x' : _) = Left "invalid \\x escape"
escapeSequence (c : _) = Left ("unknown escape sequence: \\" ++ [c])
escapeSequence [] = Left "invalid byte literal"

-- 文字列リテラルの開きの " より後ろ（閉じる " まで）を読み、エスケープを処理した文字列と残りを返す。
-- \x は \x7F まで（&str は正しい UTF-8 でなければならないため）。\u{…} で Unicode のコードポイントを書ける
stringLiteral :: String -> Either String (String, String)
stringLiteral = quotedLiteral "string literal" Right charEscape

-- 文字列リテラルと文字リテラルのエスケープ（'\' の後ろ）を読み、文字と残りを返す
charEscape :: String -> Either String (Char, String)
charEscape ('u' : rest) = unicodeEscape rest
charEscape cs = do
  (v, rest) <- escapeSequence cs
  if v > 0x7F then Left "out of range hex escape" else Right (toEnum v, rest)

-- 文字リテラルの開きの ' より後ろ（閉じる ' まで）を読み、文字と残りを返す。書けるのはコードポイント1つかエスケープ1つ。
-- 見た目が1文字でも、結合文字や ZWJ でつないだ絵文字は2つ以上なのでエラーになる（docs/step073.md 1.2）
charLiteral :: String -> Either String (Char, String)
charLiteral input = case input of
  '\'' : '\'' : _ -> mustEscape "\\'"
  '\'' : _ -> Left "empty character literal"
  '\n' : _ -> mustEscape "\\n"
  '\t' : _ -> mustEscape "\\t"
  '\r' : _ -> mustEscape "\\r"
  "\\" -> unterminated
  '\\' : cs -> charEscape cs >>= uncurry close
  c : cs -> close c cs
  [] -> unterminated
  where
    close c ('\'' : rest) = Right (c, rest)
    close _ rest
      | closedOnLine rest = Left "character literal may only contain one codepoint"
      | otherwise = unterminated
    -- 同じ行に閉じる ' があるか
    closedOnLine ('\\' : c : cs) | c /= '\n' = closedOnLine cs
    closedOnLine (c : cs) = c == '\'' || (c /= '\n' && closedOnLine cs)
    closedOnLine [] = False
    mustEscape e = Left ("character must be escaped in character literal: " ++ e)
    unterminated = Left "unterminated character literal"

-- バイト文字列リテラルの開きの " より後ろを読み、バイト列と残りを返す。書けるのは ASCII の文字と、
-- バイトリテラルと同じエスケープ（\x は \xFF まで。\u は不可）
byteStringLiteral :: String -> Either String ([Int], String)
byteStringLiteral = quotedLiteral "byte string literal" byte escapeSequence
  where
    byte c
      | fromEnum c >= 0x80 = Left "non-ASCII character in byte string literal"
      | otherwise = Right (fromEnum c)

-- 文字列リテラルとバイト文字列リテラルに共通の読み取り。plain は文字1つ、escape は '\' の後ろを要素にする。
-- 改行はそのまま入る。行末の \ は、改行と続く空白を読み飛ばす（docs/step070.md）。CRLF は読み込み時に LF にそろえてある
quotedLiteral :: String -> (Char -> Either String a) -> (String -> Either String (a, String)) -> String -> Either String ([a], String)
quotedLiteral kind plain escape = go []
  where
    go acc ('"' : rest) = Right (reverse acc, rest)
    go _ ('\r' : _) = Left ("bare CR not allowed in " ++ kind)
    go _ [] = unterminated
    go _ ['\\'] = unterminated
    go acc ('\\' : '\n' : rest) = go acc (dropWhile (`elem` " \t\n\r") rest)
    go acc ('\\' : rest) = do
      (v, rest') <- escape rest
      go (v : acc) rest'
    go acc (c : rest) = do
      v <- plain c
      go (v : acc) rest
    unterminated = Left ("unterminated " ++ kind)

-- \u の後ろの {HHHHHH}（1〜6桁の16進）を読む。サロゲートと U+10FFFF を超える値は不可
unicodeEscape :: String -> Either String (Char, String)
unicodeEscape ('{' : rest)
  | (digits, '}' : rest') <- span isHexDigit rest,
    not (null digits),
    length digits <= 6,
    let v = foldl (\acc d -> acc * 16 + digitToInt d) 0 digits,
    v <= 0x10FFFF,
    v < 0xD800 || v > 0xDFFF =
      Right (toEnum v, rest')
unicodeEscape _ = Left "invalid unicode escape"

-- 字句の文字の判定は ASCII に限る（識別子はシンボル名にそのまま出るため。全角空白などは unexpected character にする）
isAsciiAlpha :: Char -> Bool
isAsciiAlpha c = isAsciiUpper c || isAsciiLower c

-- 識別子の2文字目以降に使える文字（ASCII の英数字と '_'）
isIdentChar :: Char -> Bool
isIdentChar c = isAsciiAlpha c || isDigit c || c == '_'

-- ASCII の空白（スペース・タブ・改行・復帰・改ページ・垂直タブ）
isAsciiSpace :: Char -> Bool
isAsciiSpace c = c `elem` " \t\n\r\f\v"

-- 整数リテラル（数字に続く英数字と '_' のまとまり）を読む。
-- integer ::= ('0x' | '0b' | '0o')? 数字と '_' の並び 型サフィックス?
-- 16進の数字に 'i'・'u' は無いので、サフィックスの始まりは一意に決まる（docs/step068.md 1.4）
integerLiteral :: String -> Either String Token
integerLiteral literal = do
  when (null digits) $ Left ("no digits in integer literal: " ++ prefix ++ body)
  case filter ((>= base) . toInteger . digitToInt) digits of
    d : _ -> Left ("invalid digit in " ++ baseName ++ " literal: " ++ [d])
    [] -> pure ()
  case suffix of
    "" -> Right (TInt value)
    _ -> maybe (Left ("invalid suffix for integer literal: " ++ suffix)) (Right . TIntSuffixed value) (intSuffixType suffix)
  where
    (prefix, base, baseName, afterPrefix) = case literal of
      '0' : 'x' : rest -> ("0x", 16, "hexadecimal", rest)
      '0' : 'b' : rest -> ("0b", 2, "binary", rest)
      '0' : 'o' : rest -> ("0o", 8, "octal", rest)
      _ -> ("", 10, "decimal", literal)
    isBody ch = ch == '_' || (if base == 16 then isHexDigit ch else isDigit ch)
    (body, suffix) = span isBody afterPrefix
    digits = filter (/= '_') body
    value = foldl (\acc d -> acc * base + toInteger (digitToInt d)) 0 digits

-- 整数リテラルの型サフィックスが表す型
intSuffixType :: String -> Maybe Type
intSuffixType suffix = case suffix of
  "i64" -> Just (TyInt Signed W64)
  "i32" -> Just (TyInt Signed W32)
  "u64" -> Just (TyInt Unsigned W64)
  "u32" -> Just (TyInt Unsigned W32)
  "usize" -> Just TUsize
  "u8" -> Just (TyInt Unsigned W8)
  _ -> Nothing

-- Parser
--
-- program    ::= import-decl* item*（トップレベルに文・式は書けない。import は他の定義より前にのみ書ける）
-- import-decl ::= 'import' STRING ';'
-- item       ::= 'pub'? (fn-decl | const-decl | static-decl | struct-decl | enum-decl) | extern-block（pub の無い定義は非公開）
-- extern-block ::= 'extern' STRING '{' extern-fn* '}'（STRING は "C" のみ）
-- extern-fn  ::= 'pub'? 'fn' IDENT '(' (IDENT ':' type (',' IDENT ':' type)*)? ')' ('->' type)? ';'
-- const-decl ::= 'const' IDENT ':' type '=' expr ';'
-- static-decl ::= 'static' IDENT ':' type '=' expr ';'
-- fn-decl    ::= 'fn' IDENT '(' (IDENT ':' type (',' IDENT ':' type)*)? ')' ('->' type)? block
-- block      ::= '{' stmt* expr? '}'（末尾式を省略した場合は () とする）
-- stmt       ::= let-stmt | assign-stmt | place-assign-stmt | expr-stmt | with-block-stmt | break-stmt | continue-stmt | return-stmt
-- let-stmt    ::= 'let' IDENT ':' type '=' expr ';' | 'let' IDENT '=' expr ';'
-- assign-stmt ::= IDENT '=' expr ';'
-- place-assign-stmt ::= expr '=' expr ';'（左辺は場所式。a[i] / p[i] / (*p)[i] / *p など）
-- expr-stmt  ::= expr ';'（文の先頭の expr-with-block の後に二項演算子は続けられない）
-- with-block-stmt ::= expr-with-block（直後が '}' でも ';' でもない位置。直後が ';' なら expr-stmt、'}' なら外側のブロックの末尾式になる。値は () でなければならない）
-- expr-with-block ::= block | if-expr | while-expr | for-expr | match-expr
-- if-expr    ::= 'if' expr block ('else' 'if' expr block)* ('else' block)?
-- while-expr ::= 'while' expr block
-- match-expr ::= 'match' expr '{' (arm (',' arm)* ','?)? '}'
-- break-stmt    ::= 'break' ';'
-- continue-stmt ::= 'continue' ';'
-- return-stmt   ::= 'return' expr? ';'（値を省略した場合は () とする）
-- type       ::= '&' type | '[' type ';' INT ']' | '(' ')' | 'i32' | 'i64' | 'u32' | 'u64' | 'usize' | 'bool'
--              ※ 配列の要素型に配列は不可（配列へのポインタ '&' '[' ... は可）
-- expr       ::= logical-or
-- logical-or ::= logical-and ('||' logical-and)*
-- logical-and ::= equality ('&&' equality)*
-- equality   ::= comparison (('==' | '!=') comparison)*
-- comparison ::= bitor (('<' | '<=' | '>' | '>=') bitor)*
-- bitor      ::= bitxor ('|' bitxor)*
-- bitxor     ::= bitand ('^' bitand)*
-- bitand     ::= shift ('&' shift)*
-- shift      ::= additive (('<<' | '>>') additive)*
-- additive   ::= multiplicative (('+' | '-') multiplicative)*
-- multiplicative       ::= cast (('*' | '/' | '%') cast)*
-- cast       ::= factor ('as' type)*（type は整数型（'i32' | 'i64' | 'u32' | 'u64' | 'usize'）のみ）
-- factor     ::= '-' factor | '!' factor | '&' factor | '*' factor | postfix
-- postfix    ::= primary ('[' expr ']')*
-- primary    ::= INT | INT ('i64' | 'i32' | 'u64' | 'u32' | 'usize') | 'true' | 'false' | '(' ')' | IDENT | IDENT '(' (expr (',' expr)*)? ')'
--              | '(' expr ')' | '[' expr (',' expr)* ']' | '[' expr ';' INT ']' | expr-with-block
--              ※ INT ('i64'|'i32'|'u64'|'u32'|'usize') は字句解析側で空白を挟まず1トークン（TIntSuffixed）に融合される

type ParseResult a = Either String (a, [Token])

-- program ::= import-decl* item*
parse :: [Token] -> Either String Program
parse tokens = do
  (imports, rest) <- parseImports tokens
  prog <- parseItems rest
  Right prog {progImports = imports}

-- import-decl ::= 'import' STRING ';'
parseImports :: [Token] -> ParseResult [FilePath]
parseImports (TImport : TString path : TSemicolon : rest) = do
  (paths, rest') <- parseImports rest
  Right (path : paths, rest')
parseImports (TImport : TString _ : _) = Left "expected ';' after import"
parseImports (TImport : _) = Left "expected string literal after import"
parseImports tokens = Right ([], tokens)

-- item*（const/static の定義、fn 定義、extern ブロックの宣言、構造体・enum の定義を、それぞれ出現順に集める。import は含まない）
parseItems :: [Token] -> Either String Program
parseItems [] = Right (Program [] [] [] [] [] [])
parseItems (TPub : rest) = case rest of
  (t : _) | t `elem` [TFn, TConst, TStatic, TStructKw, TEnumKw] -> parseItem Public rest
  -- Rust と同じく、公開範囲はブロックの中の宣言ごとに付ける
  (TExtern : _) -> Left "pub is not allowed on extern block (put pub on each declaration)"
  _ -> Left "expected 'fn', 'const', 'static', 'struct' or 'enum' after pub"
parseItems tokens = parseItem Private tokens

parseItem :: Visibility -> [Token] -> Either String Program
parseItem vis tokens = case tokens of
  (TFn : rest) -> item (parseFnDecl vis rest) (\decl p -> p {progFns = decl : progFns p})
  (TConst : rest) -> item (parseGlobalDecl vis GConst "const" rest) addGlobal
  (TStatic : rest) -> item (parseGlobalDecl vis GStatic "static" rest) addGlobal
  (TExtern : rest) -> item (parseExternBlock rest) (\decls p -> p {progExterns = decls ++ progExterns p})
  (TStructKw : rest) -> item (parseStructDecl vis rest) (\decl p -> p {progStructs = decl : progStructs p})
  (TEnumKw : rest) -> item (parseEnumDecl vis rest) (\decl p -> p {progEnums = decl : progEnums p})
  (TImport : _) -> Left "import must appear before other definitions"
  (t : _) -> Left ("expected 'fn', 'const', 'static', 'struct', 'enum' or 'extern' at top level, got: " ++ show t)
  [] -> parseItems []
  where
    addGlobal decl p = p {progGlobals = decl : progGlobals p}
    -- 定義を1つ読み、残りの定義を読んだ結果の先頭へ加える
    item :: ParseResult a -> (a -> Program -> Program) -> Either String Program
    item parsed add = do
      (decl, rest) <- parsed
      add decl <$> parseItems rest

-- struct-decl ::= 'struct' IDENT '{' field (',' field)* ','? '}'（先頭の 'struct' は呼び出し側で消費済み）
-- field       ::= 'pub'? IDENT ':' type
parseStructDecl :: Visibility -> [Token] -> ParseResult StructDecl
parseStructDecl vis tokens = do
  (name, rest) <- expectIdent tokens
  checkTypeName name
  rest' <- expectToken TLBrace rest
  (fields, rest'') <- parseBraceList field rest'
  when (null fields) $ Left ("empty struct is not supported: " ++ name)
  Right (StructDecl vis name fields, rest'')
  where
    field (TPub : ts) = fieldOf Public ts
    field ts = fieldOf Private ts
    fieldOf fieldVis ts = do
      (name, rest) <- expectIdent ts
      case rest of
        (TColon : rest') -> do
          (ty, rest'') <- parseTypeAnnotation rest'
          Right ((fieldVis, name, ty), rest'')
        _ -> Left ("expected ':' and type after field name: " ++ name)

-- 組み込みの型名（str を含む）の構造体・enum は定義できない
checkTypeName :: String -> Either String ()
checkTypeName name = case parseType name :: Either String Type of
  Right (TStruct _) -> Right ()
  _ -> Left ("cannot redefine built-in type: " ++ name)

-- enum-decl ::= 'enum' IDENT '{' variant (',' variant)* ','? '}'（先頭の 'enum' は呼び出し側で消費済み）
-- variant   ::= IDENT ('(' type (',' type)* ','? ')')?
parseEnumDecl :: Visibility -> [Token] -> ParseResult EnumDecl
parseEnumDecl vis tokens = do
  (name, rest) <- expectIdent tokens
  checkTypeName name
  rest' <- expectToken TLBrace rest
  (variants, rest'') <- parseBraceList variant rest'
  when (null variants) $ Left ("empty enum is not supported: " ++ name)
  Right (EnumDecl vis name variants, rest'')
  where
    variant ts = do
      (name, rest) <- expectIdent ts
      (tys, rest') <- parseVariantParens name parseTypeAnnotation rest
      Right ((name, tys), rest')

-- 列挙子 name の後の ('(' item (',' item)* ','? ')')?（定義の値の型と、パターンの変数で共用する。空の () は書けない）
parseVariantParens :: String -> ([Token] -> ParseResult a) -> [Token] -> ParseResult [a]
parseVariantParens name _ (TLParen : TRParen : _) = Left (emptyParens name)
parseVariantParens _ item (TLParen : rest) = parseListTo (TRParen, ")") item rest
parseVariantParens _ _ tokens = Right ([], tokens)

-- 値を持たない列挙子に空の () を付けたときのエラー（値を作る式では compile 側が使う）
emptyParens :: String -> String
emptyParens name = "empty parentheses after variant: " ++ name

-- (item (',' item)* ','?)? '}'（'{' は呼び出し側で消費済み。構造体・enum の定義と構造体リテラルで共用する）
parseBraceList :: ([Token] -> ParseResult a) -> [Token] -> ParseResult [a]
parseBraceList = parseListTo (TRBrace, "}")

-- (item (',' item)* ','?)? close（close は閉じ括弧のトークンと、エラーメッセージ用の表記）
parseListTo :: (Token, String) -> ([Token] -> ParseResult a) -> [Token] -> ParseResult [a]
parseListTo (close, shown) item = go
  where
    go (t : rest) | t == close = Right ([], rest)
    go tokens = do
      (x, rest) <- item tokens
      case rest of
        (TComma : rest') -> do
          (xs, rest'') <- go rest'
          Right (x : xs, rest'')
        (t : rest') | t == close -> Right ([x], rest')
        (t : _) -> Left ("expected ',' or '" ++ shown ++ "', got: " ++ show t)
        [] -> Left ("expected ',' or '" ++ shown ++ "', got end of input")

-- extern-block ::= 'extern' STRING '{' extern-fn* '}'（先頭の 'extern' は呼び出し側で消費済み）。
-- 呼び出し規約は C だけに対応する（Rust と異なり、ABI の文字列は省略できない）
parseExternBlock :: [Token] -> ParseResult [ExternFn]
parseExternBlock (TString "C" : TLBrace : rest) = go rest
  where
    go (TRBrace : rest') = Right ([], rest')
    go (TPub : TFn : rest') = item Public rest'
    go (TFn : rest') = item Private rest'
    go [] = Left "expected closing brace"
    go (t : _) = Left ("expected 'fn' in extern block, got: " ++ show t)
    item vis tokens = do
      (decl, rest') <- parseExternFn vis tokens
      (decls, rest'') <- go rest'
      Right (decl : decls, rest'')
parseExternBlock (TString "C" : _) = Left "expected '{' after extern \"C\""
parseExternBlock (TString abi : _) = Left ("unsupported ABI: \"" ++ abi ++ "\"")
parseExternBlock _ = Left "expected ABI string after extern"

-- extern-fn ::= 'pub'? 'fn' IDENT '(' params ')' ('->' type)? ';'（'pub' と 'fn' は呼び出し側で消費済み）
parseExternFn :: Visibility -> [Token] -> ParseResult ExternFn
parseExternFn vis tokens = do
  (name, params, retTy, rest) <- parseFnSignature tokens
  case rest of
    (TSemicolon : rest') -> Right (ExternFn vis name params retTy, rest')
    _ -> Left "expected ';' after extern function declaration"

-- const-decl / static-decl（先頭の 'const'/'static' は呼び出し側で消費済み）。
-- 型注釈は必須（fnのシグネチャと同じく、宣言だけで型を確定させる）
parseGlobalDecl :: Visibility -> GlobalKind -> String -> [Token] -> ParseResult GlobalDecl
parseGlobalDecl vis kind keyword tokens = do
  (name, rest) <- expectNewName tokens
  case rest of
    (TColon : rest') -> do
      (ty, rest'') <- parseTypeAnnotation rest'
      rest3 <- expectToken TAssign rest''
      (expr, rest4) <- parseExpr rest3
      rest5 <- expectToken TSemicolon rest4
      Right (GlobalDecl vis kind name ty expr, rest5)
    _ -> Left ("expected ':' and type after " ++ keyword ++ " name: " ++ name)

-- fn定義（先頭の'fn'は呼び出し側で消費済み）
parseFnDecl :: Visibility -> [Token] -> ParseResult FnDecl
parseFnDecl vis tokens = do
  (name, params, retTy, rest) <- parseFnSignature tokens
  rest' <- expectToken TLBrace rest
  (body, rest'') <- parseBlockBody rest'
  Right (FnDecl vis name params retTy body, rest'')

-- fn のシグネチャ: IDENT '(' params ')' ('->' type)?（fn 定義と extern の宣言で共用する）
parseFnSignature :: [Token] -> Either String (String, [(String, TypeExpr)], TypeExpr, [Token])
parseFnSignature tokens = do
  (name, rest) <- expectNewName tokens
  rest' <- expectToken TLParen rest
  (params, rest'') <- parseParamList rest'
  -- 戻り値型の省略（'->' が無い）は () とする（Rustと同じ）
  (retTy, rest3) <- case rest'' of
    (TArrow : rest2) -> parseTypeAnnotation rest2
    _ -> Right (TUnit, rest'')
  Right (name, params, retTy, rest3)

-- block ::= '{' stmt* expr? '}'（'{' は呼び出し側で消費済み、終端の '}' はここで消費する）。
-- fn本体・ブロック式・if/while式の本体で共用する。末尾式の省略（直後が '}'）は () とする
parseBlockBody :: [Token] -> ParseResult Body
parseBlockBody tokens = do
  (stmts, maybeTail, rest) <- parseStmts tokens
  (tailExpr, rest') <- case (maybeTail, rest) of
    (Just e, _) -> Right (e, rest)
    (Nothing, TRBrace : _) -> Right (UnitLit, rest)
    (Nothing, []) -> Left "expected closing brace"
    (Nothing, _) -> parseExpr rest
  case rest' of
    (TRBrace : rest'') -> Right ((stmts, tailExpr), rest'')
    _ -> Left "expected closing brace"

-- 仮引数リスト: (IDENT ':' type (',' IDENT ':' type)*)?（'(' は呼び出し側で消費済み、終端の ')' はここで消費する）
parseParamList :: [Token] -> ParseResult [(String, TypeExpr)]
parseParamList (TRParen : rest) = Right ([], rest)
parseParamList tokens = do
  (param, rest) <- parseParam tokens
  parseParamListRest [param] rest

-- IDENT ':' type（型注釈は必須。シグネチャを宣言だけで確定させ、関数本体や呼び出し箇所を見ずに済むようにする）
parseParam :: [Token] -> ParseResult (String, TypeExpr)
parseParam tokens = do
  (name, rest) <- expectNewName tokens
  case rest of
    (TColon : rest') -> do
      (ty, rest'') <- parseTypeAnnotation rest'
      Right ((name, ty), rest'')
    _ -> Left ("expected ':' and type after parameter name: " ++ name)

parseParamListRest :: [(String, TypeExpr)] -> [Token] -> ParseResult [(String, TypeExpr)]
parseParamListRest acc (TComma : rest) = do
  (param, rest') <- parseParam rest
  parseParamListRest (acc ++ [param]) rest'
parseParamListRest acc (TRParen : rest) = Right (acc, rest)
parseParamListRest _ (t : _) = Left ("expected ',' or ')', got: " ++ show t)
parseParamListRest _ [] = Left "expected ',' or ')', got end of input"

-- 文の抽出。戻り値は (文の列, 末尾式として読んだ with-block 式, 残りのトークン列)。
-- '{'/if/while/for で始まる式の直後が '}' なら、外側のブロックの末尾式として返す（読み直すと入れ子の深さに対して指数時間になるため）
parseStmts :: [Token] -> StmtsResult
parseStmts (TLet : rest) = do
  (stmt, rest') <- parseLetStmt rest
  consStmt stmt rest'
parseStmts (TIdent name : TAssign : rest) = do
  (stmt, rest') <- parseAssignStmt name rest
  consStmt stmt rest'
parseStmts tokens@(TLBrace : _) = parseExprWithBlockStmt tokens
parseStmts tokens@(TIf : _) = parseExprWithBlockStmt tokens
parseStmts tokens@(TWhile : _) = parseExprWithBlockStmt tokens
parseStmts tokens@(TFor : _) = parseExprWithBlockStmt tokens
parseStmts tokens@(TMatch : _) = parseExprWithBlockStmt tokens
parseStmts (TBreak : rest) = do
  (stmt, rest') <- parseBreakStmt rest
  consStmt stmt rest'
parseStmts (TContinue : rest) = do
  (stmt, rest') <- parseContinueStmt rest
  consStmt stmt rest'
parseStmts (TReturn : rest) = do
  (stmt, rest') <- parseReturnStmt rest
  consStmt stmt rest'
-- キーワードで始まらない場合は式を試しに読み、次が '=' なら場所式への代入文、';' なら式文とする。
-- そうでなければ（末尾式 `a[0]` / `*p` など）文は無いものとして元のトークン列のまま戻る
-- （パースエラーも末尾式として読み直す側で報告される）
parseStmts tokens =
  case parseExpr tokens of
    Right (lhs, TAssign : rest) -> do
      (stmt, rest') <- parsePlaceAssignStmt lhs rest
      consStmt stmt rest'
    Right (e, TSemicolon : rest) -> consStmt (SExpr e) rest
    _ -> Right ([], Nothing, tokens)

-- parseStmts の戻り値（文の列, 末尾式として読んだ with-block 式, 残りのトークン列）
type StmtsResult = Either String ([Stmt], Maybe Expr, [Token])

-- 読んだ文を先頭に置き、続きの文の列を読む
consStmt :: Stmt -> [Token] -> StmtsResult
consStmt stmt tokens = do
  (stmts, maybeTail, rest) <- parseStmts tokens
  Right (stmt : stmts, maybeTail, rest)

-- '{'/if/while/for/match で始まる式（with-block 式）を読む。直後が '}' なら外側のブロックの末尾式、
-- ';' なら値を捨てる式文（docs/step063.md）、それ以外は値が () の文とする
parseExprWithBlockStmt :: [Token] -> StmtsResult
parseExprWithBlockStmt tokens = do
  (e, rest) <- parseExprWithBlock tokens
  case rest of
    (TRBrace : _) -> Right ([], Just e, rest)
    (TSemicolon : rest') -> consStmt (SExpr e) rest'
    _ -> consStmt (SExprWithBlock e) rest

-- expr-with-block ::= block | if-expr | while-expr | for-expr | match-expr
parseExprWithBlock :: [Token] -> ParseResult Expr
parseExprWithBlock (TLBrace : rest) = do
  (body, rest') <- parseBlockBody rest
  Right (Block body, rest')
parseExprWithBlock (TIf : rest) = parseIfExpr rest
parseExprWithBlock (TWhile : rest) = parseWhileExpr rest
parseExprWithBlock (TFor : rest) = parseForExpr rest
parseExprWithBlock (TMatch : rest) = parseMatchExpr rest
parseExprWithBlock (t : _) = Left ("unexpected token: " ++ show t)
parseExprWithBlock [] = Left "unexpected end of input"

-- let-stmt    ::= 'let' IDENT ':' type '=' expr ';' | 'let' IDENT '=' expr ';'
parseLetStmt :: [Token] -> ParseResult Stmt
parseLetStmt tokens = do
  (name, rest) <- expectNewName tokens
  case rest of
    (TColon : rest') -> do
      (ty, rest'') <- parseTypeAnnotation rest'
      rest3 <- expectToken TAssign rest''
      (expr, rest4) <- parseExpr rest3
      rest5 <- expectToken TSemicolon rest4
      Right (SLet name ty expr, rest5)
    -- 型注釈省略: 'let' IDENT '=' expr ';'（型はcompile側でinferTypeにより推論する）
    _ -> do
      rest' <- expectToken TAssign rest
      (expr, rest'') <- parseExpr rest'
      rest3 <- expectToken TSemicolon rest''
      Right (SLetInferred name expr, rest3)

-- 型名 -> 型の変換（ベース型のみ。'&'接頭辞は parseTypeAnnotation 側で処理する）
parseType :: String -> Either String (TypeOf n)
parseType "i32" = Right (TyInt Signed W32)
parseType "i64" = Right (TyInt Signed W64)
parseType "u32" = Right (TyInt Unsigned W32)
parseType "u64" = Right (TyInt Unsigned W64)
parseType "u8" = Right (TyInt Unsigned W8)
parseType "str" = Left "str type must be used behind a reference: &str"
parseType "usize" = Right TUsize
parseType "bool" = Right TBool
parseType "char" = Right TChar
parseType "String" = Right TOwnedStr
parseType name | Just _ <- genericType name :: Maybe (TypeOf () -> TypeOf ()) = Left ("missing type argument: " ++ name ++ "<T>")
-- 組み込みの型名でなければ構造体名とみなす（定義の有無は compile 側で検査する）
parseType ty = Right (TStruct ty)

-- 型引数を1つ取る組み込みの型（引数の型から型を作る関数）
genericType :: String -> Maybe (TypeOf n -> TypeOf n)
genericType "Option" = Just TOption
genericType "Vec" = Just TVec
genericType _ = Nothing

-- type ::= ('Option' | 'Vec') '<' type '>' | '&' 'str' | '&' '[' type ']' | '&' type | '[' type ';' expr ']' | '(' ')' | IDENT（IDENTは parseType でベース型に変換する）
parseTypeAnnotation :: [Token] -> ParseResult TypeExpr
parseTypeAnnotation (TLParen : TRParen : rest) = Right (TUnit, rest)
-- &str（str は予約語にせず、& の直後にあるときだけ型名とみなす）
parseTypeAnnotation (TAndAnd : rest) = parseTypeAnnotation (TAmp : TAmp : rest)
parseTypeAnnotation (TAmp : TIdent "str" : rest) = Right (TStr, rest)
-- &[T] はスライス、&[T; N] は配列へのポインタ
parseTypeAnnotation (TAmp : TLBracket : rest) = do
  (elemTy, rest') <- parseTypeAnnotation rest
  case rest' of
    (TRBracket : rest'') -> Right (TSlice elemTy, rest'')
    _ -> do
      (arrTy, rest'') <- parseArrayTypeRest elemTy rest'
      Right (TPtr arrTy, rest'')
parseTypeAnnotation (TAmp : rest) = do
  (inner, rest') <- parseTypeAnnotation rest
  Right (TPtr inner, rest')
parseTypeAnnotation (TLBracket : rest) = do
  (elemTy, rest') <- parseTypeAnnotation rest
  case rest' of
    (TRBracket : _) -> Left "slice type must be used behind a reference: &[T]"
    _ -> parseArrayTypeRest elemTy rest'
parseTypeAnnotation (TIdent name : TLt : rest)
  | Just generic <- genericType name = do
      (argTy, rest') <- parseTypeAnnotation rest
      (generic argTy,) <$> closeTypeArg rest'
parseTypeAnnotation tokens = do
  (tyName, rest) <- expectIdent tokens
  ty <- parseType tyName
  Right (ty, rest)

-- 型引数を閉じる '>' を1つ読む。`>>`（Option<Option<T>>）と `>=`（`let x: Option<T>= e;`）は1つの字句なので、
-- 残りの記号を戻す（docs/step085.md 2）
closeTypeArg :: [Token] -> Either String [Token]
closeTypeArg (TShr : rest) = Right (TGt : rest)
closeTypeArg (TGe : rest) = Right (TAssign : rest)
closeTypeArg tokens = expectToken TGt tokens

-- 配列型の要素型より後ろ（';' expr ']'）を読む。長さは定数式のまま持ち、compile 側で評価する
parseArrayTypeRest :: TypeExpr -> [Token] -> ParseResult TypeExpr
parseArrayTypeRest elemTy tokens = do
  rest <- expectToken TSemicolon tokens
  (len, rest') <- parseArrayLen rest
  Right (TArray elemTy len, rest')

-- 配列の長さ（型の `[T; N]` と式の `[e; N]` の N）: expr ']'。
-- リテラルの 0 はここで検出し、式の値の検査は compile 側で行う
parseArrayLen :: [Token] -> ParseResult Expr
parseArrayLen tokens = do
  (len, rest) <- parseExpr tokens
  case len of
    Lit n | n < 1 -> Left "array length must be at least 1"
    _ -> Right ()
  case rest of
    (TRBracket : rest') -> Right (len, rest')
    _ -> Left "expected ']' after array length"

-- assign-stmt ::= IDENT '=' expr ';'
parseAssignStmt :: String -> [Token] -> ParseResult Stmt
parseAssignStmt name tokens = do
  (expr, rest) <- parseExpr tokens
  rest' <- expectToken TSemicolon rest
  Right (SAssign name expr, rest')

-- '[' の直後から expr ']' か範囲 ']' を読み、基底 base の添字・部分スライスにする（'[' は呼び出し側で消費済み、']' はここで消費する）。
parseSubscript :: Expr -> [Token] -> ParseResult Expr
parseSubscript base = parseRangeOrExpr (SliceRange base) (Index base) TRBracket

-- 範囲か式を、閉じる記号 closing まで読む（添字・部分スライスと s.get(a..b) で共用）。
-- range ::= expr? '..' expr? | expr? '..=' expr
parseRangeOrExpr :: (Maybe Expr -> Maybe (RangeEnd, Expr) -> Expr) -> (Expr -> Expr) -> Token -> [Token] -> ParseResult Expr
parseRangeOrExpr mkRange mkExpr closing tokens = case tokens of
  (TDotDot : _) -> parseRange Nothing tokens
  (TDotDotEq : _) -> parseRange Nothing tokens
  _ -> do
    (idx, rest) <- parseExpr tokens
    case rest of
      (TDotDot : _) -> parseRange (Just idx) rest
      (TDotDotEq : _) -> parseRange (Just idx) rest
      _ -> close (mkExpr idx) rest
  where
    -- 開始より後（tokens は `..` か `..=` から始まる）
    parseRange start (TDotDot : t : rest) | t == closing = Right (mkRange start Nothing, rest)
    parseRange start (TDotDot : rest) = parseEnd start ExclusiveEnd rest
    parseRange _ (TDotDotEq : t : _) | t == closing = Left "inclusive range with no end"
    parseRange start rest = parseEnd start InclusiveEnd (drop 1 rest)
    parseEnd start rangeEnd ts = do
      (end, rest) <- parseExpr ts
      close (mkRange start (Just (rangeEnd, end))) rest
    close e ts = (e,) <$> expectToken closing ts

-- place-assign-stmt ::= expr '=' expr ';'（左辺と '=' は呼び出し側で消費済み。左辺が場所式かどうかはcompile側で検査する）
parsePlaceAssignStmt :: Expr -> [Token] -> ParseResult Stmt
parsePlaceAssignStmt lhs tokens = do
  (expr, rest) <- parseExpr tokens
  rest' <- expectToken TSemicolon rest
  Right (SAssignPlace lhs expr, rest')

-- if-expr ::= 'if' expr block ('else' 'if' expr block)* ('else' block)?（先頭の'if'は呼び出し側で消費済み）
parseIfExpr :: [Token] -> ParseResult Expr
parseIfExpr tokens = do
  (branch, rest) <- parseIfBranch tokens
  parseIfRest [branch] rest

-- 条件式 + block の1分岐分（'if'/'else if' 共通）
parseIfBranch :: [Token] -> ParseResult (Expr, Body)
parseIfBranch tokens = do
  (cond, rest) <- parseCond tokens
  rest' <- expectToken TLBrace rest
  (body, rest'') <- parseBlockBody rest'
  Right ((cond, body), rest'')

-- 'else if' の継続、末尾の 'else'、あるいはどちらも無ければ確定した分岐列でIfを組み立てる
parseIfRest :: [(Expr, Body)] -> [Token] -> ParseResult Expr
parseIfRest acc (TElse : TIf : rest) = do
  (branch, rest') <- parseIfBranch rest
  parseIfRest (acc ++ [branch]) rest'
parseIfRest acc (TElse : TLBrace : rest) = do
  (elseBody, rest') <- parseBlockBody rest
  Right (If acc (Just elseBody), rest')
parseIfRest _ (TElse : t : _) = Left ("expected 'if' or '{' after 'else', got: " ++ show t)
parseIfRest _ [TElse] = Left "expected 'if' or '{' after 'else', got end of input"
parseIfRest acc rest = Right (If acc Nothing, rest)

-- match-expr ::= 'match' cond '{' (arm (',' arm)* ','?)? '}'（先頭の 'match' は呼び出し側で消費済み）。
-- arm        ::= pattern ('|' pattern)* '=>' expr
-- 腕の式が with-block 式なら、後の ',' は省略できる（Rust と同じ。その場合、式は with-block 式の終わりまで）
parseMatchExpr :: [Token] -> ParseResult Expr
parseMatchExpr tokens = do
  (scrutinee, rest) <- parseCond tokens
  rest' <- expectToken TLBrace rest
  (arms, rest'') <- parseArms rest'
  Right (Match scrutinee arms, rest'')
  where
    parseArms (TRBrace : rest) = Right ([], rest)
    parseArms ts = do
      (pats, rest) <- parsePatterns ts
      rest' <- expectToken TFatArrow rest
      (body, needsComma, rest'') <- parseArmBody rest'
      (arms, rest3) <- case rest'' of
        (TComma : more) -> parseArms more
        (TRBrace : _) -> parseArms rest''
        (t : _) | needsComma -> Left ("expected ',' or '}' after match arm, got: " ++ show t)
        [] -> Left "expected ',' or '}' after match arm, got end of input"
        _ -> parseArms rest''
      Right ((pats, body) : arms, rest3)
    parsePatterns ts = do
      (pat, rest) <- parsePattern ts
      case rest of
        (TPipe : rest') -> do
          (pats, rest'') <- parsePatterns rest'
          Right (pat : pats, rest'')
        _ -> Right ([pat], rest)
    parseArmBody ts
      | (t : _) <- ts,
        t `elem` [TLBrace, TIf, TWhile, TFor, TMatch] = do
          (e, rest) <- parseExprWithBlock ts
          Right (case e of Block body -> body; _ -> ([], e), False, rest)
      | otherwise = do
          (e, rest) <- parseExpr ts
          Right (([], e), True, rest)

-- pattern ::= IDENT '::' IDENT ('(' binding (',' binding)* ','? ')')? | '_'
-- binding ::= IDENT | '_'（入れ子のパターンは書けない。docs/step084.md 1.7）
-- （裸の名前は、Rust では何にでも一致する変数になり間違いのもとなので、書き方を示す）
-- 組み込みの Option の列挙子は、enum 名を省いて Some(x)・None と書ける
parsePattern :: [Token] -> ParseResult Pattern
parsePattern tokens | Just qualified <- qualifyOption tokens = parsePattern qualified
parsePattern (TIdent enumName : TPathSep : TIdent variant : rest) = do
  (bindings, rest') <- parseVariantParens (variantLabel enumName variant) binding rest
  Right (PVariant enumName variant bindings, rest')
  where
    binding (TIdent _ : TPathSep : _) = Left "nested patterns are not supported"
    binding (TIdent name : ts)
      | isOptionVariant name = Left "nested patterns are not supported"
      | otherwise = Right (Just name, ts)
    binding (TUnderscore : ts) = Right (Nothing, ts)
    binding (t : _) = Left ("expected variable or _ in pattern, got: " ++ show t)
    binding [] = Left "expected variable or _ in pattern, got end of input"
parsePattern (TUnderscore : rest) = Right (PWild, rest)
parsePattern tokens = Left ("expected pattern (Enum::Variant or _), got" ++ found)
  where
    found = case tokens of
      (TIdent name : _) -> ": " ++ name
      (t : _) -> ": " ++ show t
      [] -> " end of input"

-- while-expr ::= 'while' expr block（先頭の'while'は呼び出し側で消費済み）
parseWhileExpr :: [Token] -> ParseResult Expr
parseWhileExpr tokens = do
  (cond, rest) <- parseCond tokens
  rest' <- expectToken TLBrace rest
  (body, rest'') <- parseBlockBody rest'
  Right (While cond body, rest'')

-- for-expr ::= 'for' IDENT 'in' for-iter block（先頭の'for'は呼び出し側で消費済み）。
-- for-iter ::= cond ('..' | '..=') cond | cond
-- 範囲の端・要素を取り出す式は if・while の条件式と同じ式（後に '{' が続くので、括弧の外に構造体リテラルは書けない。docs/step060.md 1.6）
parseForExpr :: [Token] -> ParseResult Expr
parseForExpr tokens = do
  (name, rest) <- expectNewName tokens
  (e, rest1) <- expectToken TIn rest >>= parseCond
  (iter, rest2) <- case rest1 of
    (TDotDot : rest') -> range e ExclusiveEnd rest'
    (TDotDotEq : rest') -> range e InclusiveEnd rest'
    (TLBrace : _) -> Right (ForEach e, rest1)
    _ -> Left "expected '..', '..=' or '{' in for loop"
  (body, rest3) <- expectToken TLBrace rest2 >>= parseBlockBody
  Right (For name iter body, rest3)
  where
    range start rangeEnd rest = do
      (end, rest') <- parseCond rest
      Right (ForRange start rangeEnd end, rest')

-- break-stmt ::= 'break' ';'（先頭の'break'は呼び出し側で消費済み）
parseBreakStmt :: [Token] -> ParseResult Stmt
parseBreakStmt tokens = do
  rest <- expectToken TSemicolon tokens
  Right (SBreak, rest)

-- continue-stmt ::= 'continue' ';'（先頭の'continue'は呼び出し側で消費済み）
parseContinueStmt :: [Token] -> ParseResult Stmt
parseContinueStmt tokens = do
  rest <- expectToken TSemicolon tokens
  Right (SContinue, rest)

-- return-stmt ::= 'return' expr? ';'（先頭の'return'は呼び出し側で消費済み。値の省略は () とする）
parseReturnStmt :: [Token] -> ParseResult Stmt
parseReturnStmt (TSemicolon : rest) = Right (SReturn UnitLit, rest)
parseReturnStmt tokens = do
  (expr, rest) <- parseExpr tokens
  rest' <- expectToken TSemicolon rest
  Right (SReturn expr, rest')

-- 識別子の抽出（変数、型名など）
expectIdent :: [Token] -> ParseResult String
expectIdent (TIdent name : rest) = Right (name, rest)
expectIdent (t : _) = Left ("expected identifier, got: " ++ show t)
expectIdent [] = Left "expected identifier,  got end of input"

-- fn・変数・const・static に付ける名前。組み込みの列挙子 Some・None は使えない
expectNewName :: [Token] -> ParseResult String
expectNewName tokens = do
  (name, rest) <- expectIdent tokens
  when (isOptionVariant name) $ Left ("cannot redefine built-in name: " ++ name)
  Right (name, rest)

-- enum 名を省いて書ける、組み込みの Option の列挙子か（docs/step085.md 1.2）
isOptionVariant :: String -> Bool
isOptionVariant name = name `elem` ["Some", "None"]

-- 先頭の Some・None に、省かれた `Option::` を補う（`Some::X` のように enum 名として書かれていれば補わない）
qualifyOption :: [Token] -> Maybe [Token]
qualifyOption (TIdent _ : TPathSep : _) = Nothing
qualifyOption tokens@(TIdent name : _) | isOptionVariant name = Just (TIdent "Option" : TPathSep : tokens)
qualifyOption _ = Nothing

-- 列挙子のエラーメッセージ用の表記（Option の列挙子は enum 名を省く）
variantLabel :: String -> String -> String
variantLabel "Option" variant = variant
variantLabel enumName variant = enumName ++ "::" ++ variant

-- 指定トークンの抽出（:, ;など）
expectToken :: Token -> [Token] -> Either String [Token]
expectToken tok (t : rest)
  | t == tok = Right rest
  | otherwise = Left ("expected " ++ show tok ++ ", got: " ++ show t)
expectToken tok [] = Left ("expected " ++ show tok ++ ", got end of input")

{- 参考：haskellにおける演算子の優先度
infixr 9  .
infixl 9  !!
infixr 8  ^, ^^, **
infixl 7  *, /
infixl 6  +, -
infixr 5  ++, :
infix  4  ==, /=, <, <=, >, >=
infixr 3  &&
infixr 2  ||
infixl 1  >>, >>=
infixr 1  =
infixr 0  $, $!
-}

-- 構造体リテラル `Point { ... }` を（括弧の外に）書けるか
data StructLits = AllowStructLit | NoStructLit

-- 式の抽出
parseExpr :: [Token] -> ParseResult Expr
parseExpr = parseOr AllowStructLit

-- if・while の条件式（と for の範囲の端）の抽出。`if x { y }` の '{' を本体の始まりと読むため、括弧などの外には構造体リテラルを
-- 書けない（Rust と同じ。docs/step053.md 1.4）。括弧・添字・実引数・ブロックの中は parseExpr で読むので書ける
parseCond :: [Token] -> ParseResult Expr
parseCond = parseOr NoStructLit

-- 論理演算の抽出（|| が最も低い優先順位で、次が &&）
-- logical-or ::= logical-and ('||' logical-and)*
parseOr :: StructLits -> [Token] -> ParseResult Expr
parseOr sl tokens = parseAnd sl tokens >>= uncurry go
  where
    go left (TOrOr : rest) = parseAnd sl rest >>= \(right, rest') -> go (Or left right) rest'
    go left rest = Right (left, rest)

-- logical-and ::= equality ('&&' equality)*
parseAnd :: StructLits -> [Token] -> ParseResult Expr
parseAnd sl tokens = parseEquality sl tokens >>= uncurry go
  where
    go left (TAndAnd : rest) = parseEquality sl rest >>= \(right, rest') -> go (And left right) rest'
    go left rest = Right (left, rest)

-- 等価・非等価の抽出（論理演算より高い優先順位）
parseEquality :: StructLits -> [Token] -> ParseResult Expr
parseEquality sl tokens = do
  (left, rest) <- parseComparison sl tokens
  parseEqualityRest sl left rest

-- equality ::= comparison (('==' | '!=') comparison)*
parseEqualityRest :: StructLits -> Expr -> [Token] -> ParseResult Expr
parseEqualityRest sl left (TEq : rest) = do
  (right, rest') <- parseComparison sl rest
  parseEqualityRest sl (Eq left right) rest'
parseEqualityRest sl left (TNeq : rest) = do
  (right, rest') <- parseComparison sl rest
  parseEqualityRest sl (Neq left right) rest'
parseEqualityRest _ left rest = Right (left, rest)

-- 大小比較の抽出（等価より高い優先順位、ビット演算より低い優先順位）
parseComparison :: StructLits -> [Token] -> ParseResult Expr
parseComparison sl tokens = do
  (left, rest) <- parseBitOr sl tokens
  parseComparisonRest sl left rest

-- comparison ::= bitor (('<' | '<=' | '>' | '>=') bitor)*
parseComparisonRest :: StructLits -> Expr -> [Token] -> ParseResult Expr
parseComparisonRest sl left (TLt : rest) = do
  (right, rest') <- parseBitOr sl rest
  parseComparisonRest sl (Lt left right) rest'
parseComparisonRest sl left (TLe : rest) = do
  (right, rest') <- parseBitOr sl rest
  parseComparisonRest sl (Le left right) rest'
parseComparisonRest sl left (TGt : rest) = do
  (right, rest') <- parseBitOr sl rest
  parseComparisonRest sl (Gt left right) rest'
parseComparisonRest sl left (TGe : rest) = do
  (right, rest') <- parseBitOr sl rest
  parseComparisonRest sl (Ge left right) rest'
parseComparisonRest _ left rest = Right (left, rest)

-- ビット演算・シフトの抽出（Rust と同じく、強い順に シフト・AND・XOR・OR。大小比較より高く、加減算より低い優先順位）
-- bitor ::= bitxor ('|' bitxor)*
parseBitOr :: StructLits -> [Token] -> ParseResult Expr
parseBitOr sl tokens = parseBitXor sl tokens >>= uncurry go
  where
    go left (TPipe : rest) = parseBitXor sl rest >>= \(right, rest') -> go (BitOr left right) rest'
    go left rest = Right (left, rest)

-- bitxor ::= bitand ('^' bitand)*
parseBitXor :: StructLits -> [Token] -> ParseResult Expr
parseBitXor sl tokens = parseBitAnd sl tokens >>= uncurry go
  where
    go left (TCaret : rest) = parseBitAnd sl rest >>= \(right, rest') -> go (BitXor left right) rest'
    go left rest = Right (left, rest)

-- bitand ::= shift ('&' shift)*
parseBitAnd :: StructLits -> [Token] -> ParseResult Expr
parseBitAnd sl tokens = parseShift sl tokens >>= uncurry go
  where
    go left (TAmp : rest) = parseShift sl rest >>= \(right, rest') -> go (BitAnd left right) rest'
    go left rest = Right (left, rest)

-- shift ::= additive (('<<' | '>>') additive)*
parseShift :: StructLits -> [Token] -> ParseResult Expr
parseShift sl tokens = parseAdditive sl tokens >>= uncurry go
  where
    go left (TShl : rest) = parseAdditive sl rest >>= \(right, rest') -> go (Shl left right) rest'
    go left (TShr : rest) = parseAdditive sl rest >>= \(right, rest') -> go (Shr left right) rest'
    go left rest = Right (left, rest)

-- 加算・減算の抽出
parseAdditive :: StructLits -> [Token] -> ParseResult Expr
parseAdditive sl tokens = do
  (left, rest) <- parseMultiplicative sl tokens
  parseAdditiveRest sl left rest

-- additive ::= multiplicative (('+' | '-') multiplicative)*
parseAdditiveRest :: StructLits -> Expr -> [Token] -> ParseResult Expr
parseAdditiveRest sl left (TPlus : rest) = do
  (right, rest') <- parseMultiplicative sl rest
  parseAdditiveRest sl (Add left right) rest'
parseAdditiveRest sl left (TMinus : rest) = do
  (right, rest') <- parseMultiplicative sl rest
  parseAdditiveRest sl (Sub left right) rest'
parseAdditiveRest _ left rest = Right (left, rest)

-- 乗算・除算の抽出
parseMultiplicative :: StructLits -> [Token] -> ParseResult Expr
parseMultiplicative sl tokens = do
  (left, rest) <- parseCast sl tokens
  parseMultiplicativeRest sl left rest

-- キャストの抽出（単項演算子より低く、乗除算より高い優先順位。左結合で連鎖できる）
-- cast ::= factor ('as' type)*
parseCast :: StructLits -> [Token] -> ParseResult Expr
parseCast sl tokens = do
  (expr, rest) <- parseFactor sl tokens
  parseCastRest sl expr rest

parseCastRest :: StructLits -> Expr -> [Token] -> ParseResult Expr
parseCastRest sl expr (TAs : rest) = do
  (tyExpr, rest') <- parseTypeAnnotation rest
  -- キャスト先は整数型と char だけなので、長さ（配列）を含まない解決済みの型にできる
  case traverse (const Nothing) tyExpr >>= \ty -> if ty == TChar then Just ty else ty <$ intRepr ty of
    Just ty -> parseCastRest sl (Cast expr ty) rest'
    Nothing -> Left "invalid cast target: only integer types and char are allowed"
parseCastRest _ expr rest = Right (expr, rest)

-- multiplicative ::= cast (('*' | '/' | '%') cast)*
parseMultiplicativeRest :: StructLits -> Expr -> [Token] -> ParseResult Expr
parseMultiplicativeRest sl left (TStar : rest) = do
  (right, rest') <- parseCast sl rest
  parseMultiplicativeRest sl (Mul left right) rest'
parseMultiplicativeRest sl left (TSlash : rest) = do
  (right, rest') <- parseCast sl rest
  parseMultiplicativeRest sl (Div left right) rest'
parseMultiplicativeRest sl left (TPercent : rest) = do
  (right, rest') <- parseCast sl rest
  parseMultiplicativeRest sl (Rem left right) rest'
parseMultiplicativeRest _ left rest = Right (left, rest)

-- factor ::= '-' factor | '!' factor | '&' factor | '*' factor | postfix
-- （添字 '[' ']' は後置演算子として単項演算子より強く結合する。`-a[0]` は `-(a[0])`、`&a[i]` は `&(a[i])`）
parseFactor :: StructLits -> [Token] -> ParseResult Expr
parseFactor sl (TMinus : rest) = do
  (expr, rest') <- parseFactor sl rest
  Right (Neg expr, rest')
parseFactor sl (TBang : rest) = do
  (expr, rest') <- parseFactor sl rest
  Right (Not expr, rest')
parseFactor sl (TAndAnd : rest) = parseFactor sl (TAmp : TAmp : rest)
parseFactor sl (TAmp : rest) = do
  (expr, rest') <- parseFactor sl rest
  Right (AddrOf expr, rest')
parseFactor sl (TStar : rest) = do
  (expr, rest') <- parseFactor sl rest
  Right (Deref expr, rest')
parseFactor sl tokens = do
  (expr, rest) <- parsePrimary sl tokens
  parsePostfixRest expr rest

-- postfix ::= primary ('[' expr ']' | '[' range ']' | '.' 'get' '(' range ')' | '.' IDENT '(' (expr (',' expr)*)? ')' | '.' IDENT)*
parsePostfixRest :: Expr -> [Token] -> ParseResult Expr
parsePostfixRest expr (TLBracket : rest) = do
  (expr', rest') <- parseSubscript (autoRef expr) rest
  parsePostfixRest expr' rest'
parsePostfixRest expr (TDot : TIdent "get" : TLParen : rest) | not (startsWithRParen rest) = do
  (arg, rest') <- parseRangeOrExpr (GetRange base) (\e -> MethodCall base "get" [e]) TRParen rest
  parsePostfixRest arg rest'
  where
    base = autoRef expr
    startsWithRParen ts = take 1 ts == [TRParen]
parsePostfixRest expr (TDot : TIdent name : TLParen : rest) = do
  (args, rest') <- parseArgList rest
  parsePostfixRest (MethodCall (autoRef expr) name args) rest'
parsePostfixRest expr (TDot : TIdent name : rest) = parsePostfixRest (Field expr name) rest
parsePostfixRest _ (TDot : _) = Left "expected field name or method call after '.'"
parsePostfixRest expr rest = Right (expr, rest)

-- 添字・メソッドの受け手の `a[1..3]` は、`&` があるものとして読む（`a[1..3][0]` は `(&a[1..3])[0]`。docs/step061.md 1.2）
autoRef :: Expr -> Expr
autoRef e@(SliceRange {}) = AddrOf e
autoRef e = e

-- primary ::= INT | INT ('i64' | 'i32' | 'u64' | 'u32' | 'usize') | 'true' | 'false' | '(' ')' | IDENT | IDENT '(' (expr (',' expr)*)? ')'
--           | '(' expr ')' | '[' expr (',' expr)* ']' | '[' expr ';' expr ']' | STRING | expr-with-block
--           | IDENT '{' (init (',' init)* ','?)? '}'（条件式の括弧などの外では不可）
--           | IDENT '::' IDENT '(' (expr (',' expr)*)? ')' | IDENT '::' IDENT | 'Some' '(' expr ')' | 'None'
-- init    ::= IDENT ':' expr | IDENT
parsePrimary :: StructLits -> [Token] -> ParseResult Expr
parsePrimary sl tokens | Just qualified <- qualifyOption tokens = parsePrimary sl qualified
parsePrimary _ (TInt n : rest) = Right (Lit n, rest)
parsePrimary _ (TIntSuffixed n ty : rest) = Right (LitTyped n ty, rest)
parsePrimary _ (TTrue : rest) = Right (BoolLit True, rest)
parsePrimary _ (TFalse : rest) = Right (BoolLit False, rest)
parsePrimary _ (TLParen : TRParen : rest) = Right (UnitLit, rest)
parsePrimary _ (TIdent tyName : TPathSep : TIdent name : TLParen : rest) = do
  (args, rest') <- parseArgList rest
  Right (PathCall tyName name args, rest')
parsePrimary _ (TIdent tyName : TPathSep : TIdent name : rest) = Right (PathVar tyName name, rest)
parsePrimary _ (TIdent tyName : TPathSep : _) = Left ("expected name after " ++ tyName ++ "::")
parsePrimary _ (TIdent name : TLParen : rest) = do
  (args, rest') <- parseArgList rest
  Right (Call name args, rest')
parsePrimary AllowStructLit (TIdent name : TLBrace : rest) = do
  (inits, rest') <- parseBraceList fieldInit rest
  Right (StructLit name inits, rest')
  where
    fieldInit (TIdent field : TColon : ts) = do
      (e, ts') <- parseExpr ts
      Right ((field, e), ts')
    fieldInit ts = do
      (field, ts') <- expectIdent ts
      Right ((field, Var field), ts')
-- 条件式で `名前 { 名前 :` と続けば、本体ではなくリテラルの書き誤り
parsePrimary NoStructLit (TIdent _ : TLBrace : TIdent _ : TColon : _) =
  Left "struct literal is not allowed in condition (surround it with parentheses)"
parsePrimary _ (TIdent name : rest) = Right (Var name, rest)
parsePrimary _ (TCharLit c : rest) = Right (CharLit c, rest)
parsePrimary _ (TString str : rest) = Right (StrLit str, rest)
-- 長さ0の配列型が無いので、空のバイト文字列は書けない（docs/step072.md 1.2）
parsePrimary _ (TByteString [] : _) = Left "empty byte string literal is not supported"
parsePrimary _ (TByteString bytes : rest) = Right (ByteStrLit bytes, rest)
parsePrimary _ (TLParen : rest) = do
  (expr, rest') <- parseExpr rest
  case rest' of
    (TRParen : rest'') -> Right (expr, rest'')
    _ -> Left "expected closing parenthesis"
-- with-block 式
parsePrimary _ tokens@(TLBrace : _) = parseExprWithBlock tokens
parsePrimary _ tokens@(TIf : _) = parseExprWithBlock tokens
parsePrimary _ tokens@(TWhile : _) = parseExprWithBlock tokens
parsePrimary _ tokens@(TFor : _) = parseExprWithBlock tokens
parsePrimary _ tokens@(TMatch : _) = parseExprWithBlock tokens
parsePrimary _ (TLBracket : TRBracket : _) = Left "empty array literal is not supported"
parsePrimary _ (TLBracket : rest) = do
  (first, rest') <- parseExpr rest
  case rest' of
    -- '[' expr ';' expr ']'（繰り返し回数は usize の定数式。compile 側で評価する）
    (TSemicolon : rest'') -> do
      (len, rest3) <- parseArrayLen rest''
      Right (ArrayRepeat first len, rest3)
    _ -> parseArrayElemsRest [first] rest'
parsePrimary _ [] = Left "unexpected end of input"
parsePrimary _ (t : _) = Left ("unexpected token: " ++ show t)

-- 配列リテラルの残りの要素: (',' expr)* ']'
parseArrayElemsRest :: [Expr] -> [Token] -> ParseResult Expr
parseArrayElemsRest acc (TComma : rest) = do
  (e, rest') <- parseExpr rest
  parseArrayElemsRest (acc ++ [e]) rest'
parseArrayElemsRest acc (TRBracket : rest) = Right (ArrayLit acc, rest)
parseArrayElemsRest _ (t : _) = Left ("expected ',' or ']', got: " ++ show t)
parseArrayElemsRest _ [] = Left "expected ',' or ']', got end of input"

-- 実引数リスト: (expr (',' expr)*)?（'(' は呼び出し側で消費済み、終端の ')' はここで消費する）
parseArgList :: [Token] -> ParseResult [Expr]
parseArgList (TRParen : rest) = Right ([], rest)
parseArgList tokens = do
  (arg, rest) <- parseExpr tokens
  parseArgListRest [arg] rest

parseArgListRest :: [Expr] -> [Token] -> ParseResult [Expr]
parseArgListRest acc (TComma : rest) = do
  (arg, rest') <- parseExpr rest
  parseArgListRest (acc ++ [arg]) rest'
parseArgListRest acc (TRParen : rest) = Right (acc, rest)
parseArgListRest _ (t : _) = Left ("expected ',' or ')', got: " ++ show t)
parseArgListRest _ [] = Left "expected ',' or ')', got end of input"
