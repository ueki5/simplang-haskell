module Compiler (Instr (..), SliceUnit (..), FnSig (..), FnSigs, Loc (..), Globals, StaticInit (..), StaticItem (..), StaticData, CompiledModule (..), Imports (..), noImports, StructScope, StructFields, TypeNames, structScope, structKey, enumType, typeKind, resolveStructFields, layoutStructs, compile, buildFnSigs, buildGlobals, publicNames, mangle, moduleName, bufCloneSym, bufAppendSym, strPushSym, strPopSym, strFindSym, unwrapErrorLabel, bufDropSym, slotCount, widthBytes, frameSize, run) where

import Control.Monad (foldM, forM, mplus, unless, when, zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State (StateT, evalStateT, gets, modify)
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Int (Int32)
import Data.List (elemIndex, intercalate, isInfixOf, isPrefixOf, nub, sortOn, tails, (\\))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Word (Word32, Word64)
import Parser (Body, EnumDecl (..), Expr (..), ExternFn (..), FnDecl (..), ForIter (..), GlobalDecl (..), GlobalKind (..), Pattern (..), Program (..), RangeEnd (..), Signedness (..), Stmt (..), StructDecl (..), Type, TypeExpr, TypeOf (..), Visibility (..), Width (..), emptyParens, intRepr, variantLabel)

-- -- Debug Printサンプル（pTraceShow: 純粋関数内, pTraceShowM: モナド内）
-- import Debug.Pretty.Simple (pTraceShow, pTraceShowM)

-- -- プリティ印刷が不要な場合
-- -- trace: 純粋関数内(既存の第一引数を表示、第二引数を返却)
-- -- print/putStrLn: IOモナド内
-- import Debug.Trace (trace)

data Instr
  = Push Int
  | -- 文字列リテラル（UTF-8）・バイト文字列リテラルのバイト列の先頭アドレスを積む。実体は codegen が .rodata に NUL 付きで置く
    -- （ラベルはファイルごとに codegen が振り、同じ内容のリテラルは1つにまとめる）
    PushStr [Int]
  | IAdd Width
  | ISub Width
  | IMul Width
  | IDiv Width
  | -- 符号なし除算（u32/u64 用。加減乗は符号の有無で下位ビットが変わらないため専用命令は不要）
    IDivU Width
  | -- 剰余（符号は被除数に合わせる）。IDiv・IDivU と対になる
    IRem Width
  | IRemU Width
  | INeg Width
  | -- ビット演算（正規形どうしなら結果も正規形なので、幅によらず64bitでよい）
    IAnd
  | IOr
  | IXor
  | -- 左シフト・算術右シフト・論理右シフト（値、シフト量の順に積む）。幅は左辺の型の幅で、W8 もそのまま渡す。
    -- シフト量は幅で割った余りを使う（VM は定数式のために、範囲外ならエラーにする。docs/step065.md 1.5）
    IShl Width
  | ISar Width
  | IShr Width
  | Load Width Int
  | Store Width Int
  | ICmpEq
  | ICmpNe
  | ICmpLt
  | ICmpLe
  | ICmpGt
  | ICmpGe
  | -- 符号なし大小比較（u32 はゼロ拡張済みのため、幅によらず64bitの符号なし比較でよい）
    ICmpLtU
  | ICmpLeU
  | ICmpGtU
  | ICmpGeU
  | INot
  | -- スタック先頭をpopしてゼロ判定し、真（非ゼロ）ならフォールスルー、偽（ゼロ）ならジャンプする
    JmpIfZero String
  | -- 無条件ジャンプ
    Jmp String
  | -- 操作スタックを飛び先のラベルの深さまで捨ててから無条件ジャンプする（break/continue 用。
    -- 式の途中のブロックから抜けると、それまでに積んだ値が残っているため）
    JmpDrop String
  | -- ジャンプ先ラベルの定義
    Label String
  | -- 下位32bitを符号拡張して64bitへ戻す（as i64/as i32 で共通の命令。
    -- i32→i64 の拡大は被演算子が既に正規化済みi32であることが前提だが、
    -- リテラル直渡し等で正規化されていない値が漏れないよう、両方向とも同じ命令で強制的に正規化する）
    ISext32
  | -- 下位32bitをゼロ拡張して64bitへ戻す（u32 の正規化。as u32 や u32 の演算・読み出しの後に使う）
    IZext32
  | -- 下位8bitをゼロ拡張して64bitへ戻す（C の関数が返した _Bool の正規化。上位ビットは不定なため）
    IZext8
  | -- ローカル変数の%rbp相対実効アドレスを計算しpushする（&lvalue 用）
    LoadAddr Int
  | -- 操作スタック先頭のアドレスをpopし、指定幅でその先の値をロードして
    -- （64bit正規化済みで）push する（*式 用）
    LoadInd Width
  | -- 関数の第N引数（0始まり。6個目まではSysV AMD64の整数引数レジスタ、7個目以降は呼び出し元が積んだスタック上）の値を
    -- 指定オフセットへストアする（関数プロローグ直後、パラメータをローカル変数と同じ
    -- スタックスロットへスピルするために使う。操作スタックには触れない）
    StoreArg Int Width Int
  | -- 操作スタック先頭の配列添字を（popせずに）検査し、符号なしで要素数（Int）以上なら
    -- 範囲外エラー（.Lindex_error）へジャンプする
    IBoundsCheck Int
  | -- アドレス（先頭）、値の順にpopし、指定幅でアドレスの先へストアする（場所式への代入 用。
    -- 右辺を先に評価するため、値を積んでからアドレスを積む。docs/step047.md）
    StoreInd Width
  | -- 操作スタック先頭のアドレスをpopし、その先に並ぶ n 個の64bitの値を順に push する
    -- （スライス・&str など複数スロットの値の *式・a[i]・s.x 用。docs/step058.md 1.1）
    LoadIndSlots Int
  | -- アドレス（先頭）、n 個の64bitの値（最後のスロットが上）の順にpopし、アドレスの先へ並べてストアする
    StoreIndSlots Int
  | -- 操作スタックの [コピー元のアドレス, コピー先のアドレス]（先頭がコピー先）をpopし、n バイトを前から1バイトずつ順に写す
    -- （配列・構造体のコピー 用。領域が重なる場合も前から写した結果になることを [e; N] の初期化で使う。docs/step075.md 1.2）
    IMemCopy Int
  | -- 操作スタックの2つのアドレスをpopし、その先の n バイトがすべて等しければ 1、異なれば 0 をpushする（配列の比較 用）
    IMemEq Int
  | -- 操作スタックの [左のアドレス, 左の長さ, 右のアドレス, 右の長さ]（先頭が右の長さ）をpopし、長さが等しく、
    -- その先の 長さ × n バイト（n は要素の大きさ）もすべて等しければ 1、そうでなければ 0 をpushする
    -- （スライス・&str の比較 用。docs/step077.md 1.1）
    ISliceEq Int
  | -- ISliceEq と同じ4スロットをpopし、バイト列の辞書式順序で左が小さければ -1、等しければ 0、大きければ 1 をpushする
    -- （&str の大小比較 用。docs/step077.md 1.2）
    IStrCmp
  | -- 関数呼び出し: 操作スタックに積まれた引数（左から順、1つ目のIntは引数のスロット数の合計）を
    -- 引数の位置へ割り当ててcallし、戻り値（2つ目のIntはそのスロット数）を%rax（2スロットなら続けて%rdx）からpushして戻す
    ICall String Int Int
  | -- 操作スタックの [長さ, 添字]（先頭が添字）をpopし、添字が符号なしで長さ以上なら範囲外エラー（.Lindex_error）へ
    -- ジャンプする。範囲内なら添字だけをpushし直す（スライスの添字アクセス 用。長さが実行時に決まる）
    IBoundsCheckDyn
  | -- 操作スタックの [先頭アドレス, 長さ, 開始, 終了]（先頭が終了。省略（Nothing）なら終了は積まず、長さとする）をpopし、
    -- 範囲を検査して部分スライスの [先頭アドレス, 長さ] をpushする。&str なら端が文字の境界にあることも検査する。
    -- 範囲が不正なら範囲エラー（.Lslice_error）へジャンプする（docs/step061.md 1.4）
    ISliceRange (Maybe RangeEnd) SliceUnit
  | -- 操作スタックの [先頭アドレス, 長さ, 位置]（先頭が位置）をpopし、文字列のその位置が文字の境界なら 1、
    -- そうでなければ（長さより大きいときも）0 をpushする（s.is_char_boundary(i) 用。docs/step071.md 1.3）
    IStrBoundary
  | -- ISliceRange と同じ値をpopし、範囲が正しければ [先頭アドレス, 長さ, 1]、範囲外か端が文字の途中なら [0, 0, 0] を
    -- pushする（先頭が Option のタグになる。s.get(a..b) 用。docs/step086.md 1.7）
    ISliceGet (Maybe RangeEnd) SliceUnit
  | -- 操作スタックの [アドレス] をpopし、そこから始まる UTF-8 の1文字を復号して [次の文字のアドレス, 文字]（先頭が文字）をpushする
    -- （for c in s.chars() 用。&str は必ず正しい UTF-8 なので検査はしない。docs/step074.md 1.4）
    IDecodeChar
  | -- 操作スタック先頭を残し、2段目を捨てる（スライスの長さだけを取り出す s.len() 用）
    INip
  | -- 操作スタック先頭を捨てる（式文の値の破棄 用）
    IPop
  | -- static の値を指定幅で（64bit正規化済みで）読み出して push する（RIP相対アドレッシング）
    LoadGlobal Width String
  | -- 操作スタック先頭をpopし、指定幅で static へストアする
    StoreGlobal Width String
  | -- static の実効アドレスを計算しpushする（&STATIC・static配列の添字アクセス 用）
    LoadGlobalAddr String
  deriving (Show, Eq)

-- 部分スライスの添字の単位: 大きさ（バイト）を持つ要素か、文字列のバイト（端は文字の境界に限る。docs/step062.md 1.2）
data SliceUnit = SliceElems Int | SliceStr
  deriving (Show, Eq)

-- Code generator

-- 名前が指す場所: ローカル変数・仮引数（%rbp相対オフセット）、static（シンボル名）、const（評価済みの値）
data Loc = LLocal Int | LStatic String | LConst Int
  deriving (Show, Eq)

-- 変数名 -> (場所, 型)。スコープのスタック（先頭が最内側）。
-- fn本体では最も外側（末尾）のスコープが const/static を集めたグローバルのスコープになる
type Env = [Map String (Loc, Type)]

-- スコープのスタック（[Map String v]、先頭が最内側）に対する共通ロジック

-- 先頭スコープから順に探し、無ければ外側へフォールバックする
lookupInScopes :: String -> [Map String v] -> Maybe v
lookupInScopes _ [] = Nothing
lookupInScopes name (scope : rest) =
  -- pTraceShow ("name", name) $
  case Map.lookup name scope of
    Just v -> Just v
    Nothing -> lookupInScopes name rest

-- 先頭スコープ（現在のブロック）にのみ宣言されているかを判定する
memberInScope :: String -> [Map String v] -> Bool
memberInScope name (scope : _) = Map.member name scope
memberInScope _ [] = False

-- 先頭スコープにのみ値を挿入する
insertInScope :: String -> v -> [Map String v] -> [Map String v]
insertInScope name v (scope : rest) = Map.insert name v scope : rest
insertInScope _ _ [] = []

-- 先頭スコープから順に変数を探す（外側のスコープも参照できる）
lookupVar :: String -> Env -> Maybe (Loc, Type)
lookupVar = lookupInScopes

-- 先頭スコープ（現在のブロック）にのみ宣言されているかを判定する（シャドーイング判定用）
declaredLocally :: String -> Env -> Bool
declaredLocally = memberInScope

-- 先頭スコープにのみ変数を追加する
insertVar :: String -> (Loc, Type) -> Env -> Env
insertVar = insertInScope

-- let・仮引数で const/static と同名の変数を宣言しようとしていればエラー（Rustと同じく覆い隠しを禁止する）。
-- グローバルのスコープは Env の最も外側（末尾）にある
checkNotGlobal :: String -> Env -> Either String ()
checkNotGlobal _ [] = Right ()
checkNotGlobal name env
  | Map.member name (last env) = Left ("cannot shadow global: " ++ name)
  | otherwise = Right ()

-- 型ごとのスタック占有バイト数（物理格納幅）
widthBytes :: Width -> Int
widthBytes W8 = 1
widthBytes W32 = 4
widthBytes W64 = 8

-- 型の物理格納幅（bool・() は i32 用の32bitスロットを流用する。char は最大 0x10FFFF で符号ビットが立たないので、符号拡張で読んでよい。ポインタは指す先の型によらず常に8バイト）。
-- 配列は末端の要素1個分の格納幅を返す（配列全体の占有バイト数は stackBytes を使う）
storageWidth :: Type -> Width
storageWidth (TyInt _ w) = w
storageWidth TUsize = W64
storageWidth TBool = W32
storageWidth TChar = W32
storageWidth TUnit = W32
-- enum の値は列挙子のタグ（docs/step083.md 1.1）
storageWidth (TEnum _ _) = W32
storageWidth (TPtr _) = W64
storageWidth (TArray elemTy _) = storageWidth elemTy
-- スライスは2スロットとも64bit（先頭ポインタと長さ）
storageWidth (TSlice _) = W64
storageWidth TStr = W64
-- 構造体は幅の異なる値の集まりなので、1つの格納幅を持たない
-- String は3つの値とも64bit（先頭ポインタ・長さ・容量）
storageWidth TOwnedStr = W64
storageWidth (TVec _) = W64
storageWidth (TStruct name) = error ("storageWidth: struct has no single width: " ++ name)
storageWidth (TDataEnum name _) = error ("storageWidth: enum has no single width: " ++ name)
storageWidth (TOption _) = error "storageWidth: Option has no single width"

-- 構造体の配置: フィールドの (名前, 先頭からのオフセット, 型)（宣言順）、全体の大きさ、アラインメント。
-- 値を持つ enum では、タグ（tagField）と、すべての列挙子の値（valueField）をフィールドとして入れる（docs/step084.md 1.1）
data StructDef = StructDef
  { sdFields :: [(String, Int, Type)],
    sdSize :: Int,
    sdAlign :: Int,
    -- この表を使うソースから使えないフィールド（ほかのソースの構造体の、pub の無いフィールド）
    sdPrivate :: [String],
    -- String を（入れ子を含めて）値として持つか
    sdOwnsHeap :: Bool,
    -- 値を持つ enum の、列挙子ごとの (名前, 値の (オフセット, 型) の列)（宣言順。位置がタグ）。構造体では空
    sdVariants :: [(String, [(Int, Type)])]
  }
  deriving (Show, Eq)

-- 構造体の表（structKey の名前 -> 配置）。FnSigs と同じくコンパイル中は変わらない
type Structs = Map String StructDef

-- 配置を決める前の構造体・値を持つ enum の表（structKey の名前 -> 型を解決済みの中身）
type StructFields = Map String TypeFields

-- 構造体のフィールドか、enum の列挙子の (名前, 値の型の列)
data TypeFields = FieldsOfStruct [(Visibility, String, Type)] | FieldsOfEnum [(String, [Type])]

-- 値を持つ enum の、タグのフィールドと、列挙子 variant の i 番目の値のフィールドの名前。ソースには書けない名前にする
tagField :: String
tagField = "$tag"

valueField :: String -> Int -> String
valueField variant i = variant ++ "." ++ show i

-- タグの型（値を持たない enum の値と同じ幅の整数）
tagType :: Type
tagType = TyInt Unsigned W32

-- ソースに書かれた構造体・enum の名前 -> 解決済みの型（名前は structKey のもの。TStruct・TEnum・TDataEnum）
type TypeNames = Map String Type

-- あるソースから見える構造体・enum（自ソースのものと、直接 import した pub のもの）
data StructScope = StructScope
  { scNames :: TypeNames,
    -- 自ソースの非公開の構造体・enum（公開する定義の型には書けない）
    scPrivate :: [String]
  }

-- 型推論・コンパイルで参照する宣言の表（fn のシグネチャ・構造体・型の名前の対応表）
data Decls = Decls {dclSigs :: FnSigs, dclStructs :: Structs, dclTypeNames :: TypeNames}

-- 解決済みの型で使う構造体の名前。コンパイル中のソースの構造体は名前のまま（Nothing）、ほかのソースの構造体は
-- モジュール名を付けて `geom::Point` とし、別々のソースの同名の構造体を区別する（docs/step056.md 1.1）
structKey :: Maybe String -> String -> String
structKey owner name = maybe name (++ "::" ++ name) owner

-- owner のソースから見える構造体・enum の表を作る。imported は直接 import したソースの pub のもの。
-- 構造体と enum は同じ名前空間にある
structScope :: Maybe String -> [StructDecl] -> [EnumDecl] -> TypeNames -> Either String StructScope
structScope owner structDecls enumDecls imported = do
  enums <- foldM addEnum Map.empty enumDecls
  let own = Map.union enums (Map.fromList [(name, TStruct (structKey owner name)) | StructDecl _ name _ <- structDecls])
  case Map.toList (Map.intersection own imported) of
    ((name, ty) : _) -> Left (typeKind ty ++ " already declared in imported file: " ++ name)
    [] -> Right ()
  Right (StructScope (Map.union own imported) ([name | StructDecl Private name _ <- structDecls] ++ [name | EnumDecl Private name _ <- enumDecls]))
  where
    addEnum acc decl@(EnumDecl _ name variants) = do
      when (Map.member name acc) $ Left ("enum already declared: " ++ name)
      when (name `elem` [s | StructDecl _ s _ <- structDecls]) $ Left ("name already declared: " ++ name)
      _ <- foldM (addVariant name) [] (map fst variants)
      Right (Map.insert name (enumType owner decl) acc)
    addVariant name seen variant
      | variant `elem` seen = Left ("variant already declared: " ++ variant ++ " (" ++ name ++ ")")
      | otherwise = Right (variant : seen)

-- enum の定義の、解決済みの型（値を持つ列挙子が1つでもあれば、メモリ上で扱う TDataEnum）
enumType :: Maybe String -> EnumDecl -> Type
enumType owner (EnumDecl _ name variants)
  | all (null . snd) variants = TEnum (structKey owner name) (map fst variants)
  | otherwise = TDataEnum (structKey owner name) (map fst variants)

-- enum の、宣言順の列挙子の名前（enum でなければ Nothing）
enumVariants :: Type -> Maybe [String]
enumVariants (TEnum _ variants) = Just variants
enumVariants (TDataEnum _ variants) = Just variants
enumVariants (TOption _) = Just ["None", "Some"]
enumVariants _ = Nothing

-- メモリ上で扱う enum（値を持つ enum と Option）の、列挙子ごとの (名前, 値の (オフセット, 型) の列)（位置がタグ）。ほかの型では空。
-- Option は None をタグ 0 とする（0 で埋めた一時値の領域が、解放するものの無い None になる。docs/step085.md 1.3）
memoryVariants :: Structs -> Type -> [(String, [(Int, Type)])]
memoryVariants structs ty = case ty of
  TDataEnum name _ -> maybe [] sdVariants (Map.lookup name structs)
  TOption t -> [("None", []), ("Some", [(optionAlign structs t, t)])]
  _ -> []

-- Option<t> のアラインメント（タグと値の大きいほう）。タグの直後をこれに揃えた位置が、値のオフセットになる
optionAlign :: Structs -> Type -> Int
optionAlign structs t = max (alignOf structs tagType) (alignOf structs t)

-- エラーメッセージ用の、名前を持つ型の種類
typeKind :: Type -> String
typeKind (TEnum _ _) = "enum"
typeKind (TDataEnum _ _) = "enum"
typeKind (TOption _) = "enum"
typeKind (TVec _) = "Vec"
typeKind _ = "struct"

-- 変数がスタック上に占有するバイト数（配列は 要素数 × 要素の占有バイト数。構造体はパディングを含む）。
-- 配列の要素の間隔にも使う
stackBytes :: Structs -> Type -> Int
stackBytes structs (TArray elemTy n) = n * stackBytes structs elemTy
stackBytes _ TOwnedStr = 24
stackBytes _ (TVec _) = 24
stackBytes structs (TStruct name) = maybe 0 sdSize (Map.lookup name structs)
stackBytes structs (TDataEnum name _) = maybe 0 sdSize (Map.lookup name structs)
stackBytes structs ty@(TOption _) = fromInteger (typeSize structs ty)
stackBytes _ ty = slotCount ty * widthBytes (storageWidth ty)

-- 型の大きさの上限（バイト）。Rust の isize::MAX と同じ（docs/step076.md 1.1）。配列の長さの上限でもある
maxTypeSize :: Integer
maxTypeSize = 2 ^ (63 :: Int) - 1

-- 1つの fn のスタックフレームと、1つの static の大きさの上限（バイト）。命令の変位・即値が符号付き 32bit であることによる
-- 実装の制限で、フレームは 16 の倍数に切り上げても収まる大きさまで（docs/step076.md 1.3・1.4）
maxFrameSize, maxStaticSize :: Int
maxFrameSize = 2 ^ (31 :: Int) - 16
maxStaticSize = 2 ^ (31 :: Int) - 1

-- stackBytes を、上限を超える型でも一周しないように求める
typeSize :: Structs -> Type -> Integer
typeSize structs (TArray elemTy n) = toInteger n * typeSize structs elemTy
typeSize structs (TOption t) = alignUp (optionAlign structs t) (toInteger (optionAlign structs t) + typeSize structs t)
typeSize structs ty = toInteger (stackBytes structs ty)

-- n を a の倍数に切り上げる
alignUp :: Int -> Integer -> Integer
alignUp a n = (n + toInteger a - 1) `div` toInteger a * toInteger a

-- 型の大きさが上限以下か検査する。ポインタ・スライスの指す先も、添字・フィールドのアドレスの計算に大きさを使うので
-- 対象にする（docs/step076.md 1.2）。構造体そのものは layoutStructs が検査済み
checkTypeSize :: Structs -> Type -> Either String ()
checkTypeSize structs ty = case ty of
  TArray elemTy _ -> checkTypeSize structs elemTy >> checkSize ty (typeSize structs ty)
  TOption t -> checkTypeSize structs t >> checkSize ty (typeSize structs ty)
  TPtr t -> checkTypeSize structs t
  TSlice t -> checkTypeSize structs t
  TVec t -> checkTypeSize structs t
  _ -> Right ()

checkSize :: Type -> Integer -> Either String ()
checkSize ty size =
  when (size > maxTypeSize) $
    Left ("type too large: " ++ typeName ty ++ " is " ++ show size ++ " bytes (maximum is " ++ show maxTypeSize ++ ")")

-- 構造体のフィールドを置くアラインメント（スカラー・ポインタは格納サイズ、配列は要素、構造体はフィールドの最大値）
alignOf :: Structs -> Type -> Int
alignOf structs (TArray elemTy _) = alignOf structs elemTy
alignOf structs (TStruct name) = maybe 1 sdAlign (Map.lookup name structs)
alignOf structs (TDataEnum name _) = maybe 1 sdAlign (Map.lookup name structs)
alignOf structs (TOption t) = optionAlign structs t
alignOf _ ty = widthBytes (storageWidth ty)

-- ヒープを持つ型（String と、String を値として含む配列・構造体・enum）か。コピーで中身を複製し、使い終わると解放する（docs/step081.md）
ownsHeap :: Structs -> Type -> Bool
ownsHeap structs ty = case ty of
  TOwnedStr -> True
  TVec _ -> True
  TArray elemTy _ -> ownsHeap structs elemTy
  TStruct name -> maybe False sdOwnsHeap (Map.lookup name structs)
  TDataEnum name _ -> maybe False sdOwnsHeap (Map.lookup name structs)
  TOption t -> ownsHeap structs t
  _ -> False

-- 操作スタックに載せず、メモリ上の場所として扱う型（配列・構造体・値を持つ enum・String）か
isAggregate :: Type -> Bool
isAggregate (TArray _ _) = True
isAggregate (TStruct _) = True
isAggregate (TDataEnum _ _) = True
isAggregate (TOption _) = True
isAggregate TOwnedStr = True
isAggregate (TVec _) = True
isAggregate _ = False

-- 構造体か、メモリ上で扱う enum か
isStructLike :: Type -> Bool
isStructLike (TStruct _) = True
isStructLike (TDataEnum _ _) = True
isStructLike (TOption _) = True
isStructLike _ = False

-- 値として構造体・値を持つ enum を含む型か（それらと、それらの配列・Option。ポインタ・スライスの先は含まない）
containsStruct :: Type -> Bool
containsStruct (TStruct _) = True
containsStruct (TDataEnum _ _) = True
containsStruct (TArray elemTy _) = containsStruct elemTy
containsStruct (TOption t) = containsStruct t
containsStruct _ = False

-- 型に現れる構造体名（ポインタ・スライスの先を含む）
structNamesIn :: TypeOf n -> [String]
structNamesIn ty = case ty of
  TStruct name -> [name]
  TDataEnum name _ -> [name]
  TPtr t -> structNamesIn t
  TSlice t -> structNamesIn t
  TArray t _ -> structNamesIn t
  TOption t -> structNamesIn t
  TVec t -> structNamesIn t
  _ -> []

-- 型に現れる構造体・enum の名前（パース時はどちらも TStruct）を、解決済みの型に置き換える
renameTypes :: TypeNames -> Type -> Type
renameTypes names ty = case ty of
  TStruct name -> Map.findWithDefault ty name names
  TPtr t -> TPtr (renameTypes names t)
  TSlice t -> TSlice (renameTypes names t)
  TArray t n -> TArray (renameTypes names t) n
  TOption t -> TOption (renameTypes names t)
  TVec t -> TVec (renameTypes names t)
  _ -> ty

-- ソース上の型に現れる構造体・enum の名前がすべて見えているか検査する
checkKnownTypes :: TypeNames -> TypeOf n -> Either String ()
checkKnownTypes known ty = case filter (`Map.notMember` known) (structNamesIn ty) of
  (name : _) -> Left ("unsupported type: " ++ name)
  [] -> Right ()

-- 値が操作スタック・引数の位置で占めるスロット（8バイト）の数。スライスは先頭ポインタと長さの2スロット
slotCount :: Type -> Int
slotCount (TSlice _) = 2
slotCount TStr = 2
slotCount _ = 1

-- オフセット off の変数の各スロットのオフセット（先頭のスロットが下位アドレス）
slotOffsets :: Type -> Int -> [Int]
slotOffsets ty off = [off + 8 * i | i <- [0 .. slotCount ty - 1]]

-- ローカル変数の値を（スロットの順に）積む命令列
loadLocal :: Type -> Int -> [Instr]
loadLocal ty off
  | slotCount ty == 1 = Load (storageWidth ty) off : loadFixup ty
  | otherwise = [Load (storageWidth ty) o | o <- slotOffsets ty off]

-- 操作スタックの値をローカル変数へストアする命令列（最上段が最後のスロットなので、後ろのスロットから）
storeLocal :: Type -> Int -> [Instr]
storeLocal ty off = [Store (storageWidth ty) o | o <- reverse (slotOffsets ty off)]

-- 操作スタック先頭のアドレスの先から、型 ty の値を（スロットの順に）積む命令列
loadInd :: Type -> [Instr]
loadInd ty
  | slotCount ty == 1 = LoadInd (storageWidth ty) : loadFixup ty
  | otherwise = [LoadIndSlots (slotCount ty)]

-- 値、アドレスの順に積まれた型 ty の値を、アドレスの先へストアする命令
storeInd :: Type -> Instr
storeInd ty
  | slotCount ty == 1 = StoreInd (storageWidth ty)
  | otherwise = StoreIndSlots (slotCount ty)

-- スライス・&str へのポインタか（添字・メソッドで1段だけ自動で参照外しする。docs/step058.md 1.4）
isSlotsPtr :: Type -> Bool
isSlotsPtr (TPtr ty) = slotCount ty > 1
isSlotsPtr _ = False

-- エラーメッセージ表示用の型名
typeName :: Type -> String
typeName (TStruct name) = name
typeName (TEnum name _) = name
typeName (TDataEnum name _) = name
typeName (TOption t) = "Option<" ++ typeName t ++ ">"
typeName (TVec t) = "Vec<" ++ typeName t ++ ">"
typeName (TyInt Unsigned W8) = "u8"
typeName (TyInt Signed W8) = "i8"
typeName (TyInt Signed W32) = "i32"
typeName (TyInt Signed W64) = "i64"
typeName (TyInt Unsigned W32) = "u32"
typeName (TyInt Unsigned W64) = "u64"
typeName TUsize = "usize"
typeName TBool = "bool"
typeName TChar = "char"
typeName TUnit = "()"
typeName (TPtr t) = "&" ++ typeName t
typeName (TArray t n) = "[" ++ typeName t ++ "; " ++ show n ++ "]"
typeName (TSlice t) = "&[" ++ typeName t ++ "]"
typeName TStr = "&str"
typeName TOwnedStr = "String"

-- 32bit整数の値を64bitスタック上の正規形（i32 は符号拡張、u32 はゼロ拡張）へ揃える命令
normalize32 :: Signedness -> Instr
normalize32 Signed = ISext32
normalize32 Unsigned = IZext32

-- 型 ty の値をスタックへ読み出した直後に必要な正規化命令（u32 のみ。Load/LoadInd W32 は符号拡張するため）
loadFixup :: Type -> [Instr]
loadFixup (TyInt Unsigned W32) = [IZext32]
loadFixup _ = []

-- 加減乗の結果を期待型の正規形へ揃える命令（i32 は IAdd W32 等が符号拡張済み、u32・u8 はゼロ拡張し直す）
arithFixup :: Signedness -> Width -> [Instr]
arithFixup Unsigned W32 = [IZext32]
arithFixup Unsigned W8 = [IZext8]
arithFixup _ _ = []

-- 算術命令（IAdd・ISub・IMul・IDiv・IDivU・IRem・IRemU）の幅。u8 は32bitで計算し、結果を arithFixup で8bitに揃える
-- （被演算子はゼロ拡張済みなので、32bitの加減乗の下位8bitは8bitで計算した結果と一致する）
opWidth :: Width -> Width
opWidth W8 = W32
opWidth w = w

-- 被演算子の型に応じた大小比較命令の選択（符号なし整数のみ U 版。符号あり整数・ポインタは従来の命令）
cmpInstr :: Type -> Instr -> Instr -> Instr
cmpInstr ty signedInstr unsignedInstr = case intRepr ty of
  Just (Unsigned, _) -> unsignedInstr
  _ -> signedInstr

-- fn のシグネチャ: 仮引数の型リスト, 戻り値の型, 呼び出すときのシンボル名（定義したソースのモジュール名でマングリングしたもの。
-- extern "C" の宣言は宣言どおりの名前）, extern "C" の宣言か（呼び出しの後に戻り値を正規形へ揃える必要がある）
data FnSig = FnSig {fsParams :: [Type], fsRet :: Type, fsSymbol :: String, fsExtern :: Bool}
  deriving (Show, Eq)

-- 関数シグネチャ表: 名前 -> シグネチャ。
-- 全fnの本体をコンパイルする前に一括構築する、コンパイル中不変のグローバルな読み取り専用テーブル
-- （宣言順に依存しない相互再帰を可能にするための二パスコンパイルの核）。
type FnSigs = Map String FnSig

-- fn・static のシンボル名: `_SL` ＋ 長さ付きのモジュール名 ＋ 長さ付きの名前（例：util の add → _SL4util3add）。
-- 数字か '_' で始まる要素は、長さとの境界が曖昧にならないよう、長さの後に区切りの '_' を挟む（Rust の v0 方式と同じ）。
-- main は C のランタイムから呼ばれる入口なので、呼び出し側（buildFnSigs）でマングリングの対象から外す
mangle :: String -> String -> String
mangle modName name = "_SL" ++ part modName ++ part name
  where
    part str = show (length str) ++ separator str ++ str
    separator (c : _) | isDigit c || c == '_' = "_"
    separator _ = ""

-- ソースファイルの basename（拡張子を除く）からモジュール名を求める。'-' は '_' に置き換える（Rust のクレート名と同じ）。
-- シンボル名にそのまま書けるよう、置き換え後は ASCII の英数字と '_' だけでなければならない
moduleName :: String -> Either String String
moduleName base
  | not (null name) && all isSymbolChar name = Right name
  | otherwise = Left ("invalid module name: " ++ base ++ " (file name must consist of letters, digits, '_' and '-')")
  where
    name = map (\c -> if c == '-' then '_' else c) base
    isSymbolChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_'

-- グローバルの表: 名前 -> (場所, 型)。const は評価済みの値（LConst）、static はシンボル名（LStatic）を持つ。
-- FnSigs と同じく、全fnの本体をコンパイルする前に構築するコンパイル中不変のテーブル
type Globals = Map String (Loc, Type)

-- static の初期値の1要素: 整数、アドレスの定数（同じソースの static のシンボル名, バイトオフセット）、
-- または文字列リテラル（UTF-8 のバイト列）・バイト文字列リテラルの先頭アドレス（ラベルは codegen が PushStr と同じ表から引く。docs/step059.md 1.1）
data StaticInit = SInt Int | SAddr String Int | SStr [Int]
  deriving (Show, Eq)

-- static の静的領域に並べるもの: 格納幅を持つ値、構造体のパディング（バイト数）、
-- または `[e; N]` の要素1つ分の並びの N 回の繰り返し（docs/step075.md 1.4）
data StaticItem = SVal Width StaticInit | SPad Int | SRepeat Int [StaticItem]
  deriving (Show, Eq)

-- static の静的領域上の初期値: (シンボル名, アラインメント, 先頭から隙間なく並べた値とパディングの列)
type StaticData = (String, Int, [StaticItem])

-- 1ソース分のコンパイル結果
data CompiledModule = CompiledModule
  { -- 自ソースで定義した static の初期値
    cmStatics :: [StaticData],
    -- main以外のfnの (名前, 戻り値の型, 命令列)
    cmFns :: [(String, Type, [Instr])],
    -- mainがあれば (mainの戻り値型, mainの命令列)
    cmMain :: Maybe (Type, [Instr]),
    -- .globl で公開するシンボル（pub の fn・static の名前。main は codegen が常に公開する）
    cmPublic :: [String]
  }
  deriving (Show, Eq)

-- ほかのソースから取り込む定義
data Imports = Imports
  { -- 直接 import したソースの pub の fn・const/static・構造体・enum（構造体・enum は解決済みの型との対応）
    impSigs :: FnSigs,
    impGlobals :: Globals,
    impTypeNames :: TypeNames,
    -- import を再帰的にたどった先のすべての構造体。直接 import していないソースの構造体も、
    -- pub の fn の戻り値や構造体のフィールドとして現れる（docs/step056.md 1.4）
    impStructFields :: StructFields
  }

noImports :: Imports
noImports = Imports Map.empty Map.empty Map.empty Map.empty

-- 1ソース分の const/static・fn 定義から命令を抽出する（複数ソースからのビルドの単位）。
-- imports は import したソースに定義された pub の fn のシグネチャ・const/static・構造体で、
-- 自ソースの定義と同様に参照できる（fn の本体や static の実体は別のオブジェクトファイルにあり、
-- リンク時に解決される）。自ソースの定義と同名ならエラー。
-- 各fnの本体は他の関数を一切参照しない独立スコープでコンパイルされ、
-- ラベル採番用のカウンタ（CompileM）は全fnを通じて単一のものを共有する
-- （同名ラベルの重複はアセンブル時に壊れるため）。
-- mainは戻り値を表示して終了する特別な末尾（codegen側のepilogue）を持つため、他のfnとは分けて返す。
-- main の有無はここでは検査しない（リンクする全ソースでちょうど1つあればよく、それはドライバが検査する）
compile :: String -> Imports -> Program -> Either String CompiledModule
compile modName imports prog = do
  let fnDecls = progFns prog
  -- シグネチャの配列の長さに同じソースの const を使うため、グローバルを先に作る
  scope <- structScope Nothing (progStructs prog) (progEnums prog) (impTypeNames imports)
  ownFields <- resolveStructFields Nothing scope (progGlobals prog) (progStructs prog) (progEnums prog)
  structs <- layoutStructs Nothing (Map.union ownFields (impStructFields imports))
  (ownGlobals, statics) <- buildGlobals modName scope structs (progGlobals prog)
  ownSigs <- buildFnSigs modName scope structs ownGlobals fnDecls (progExterns prog)
  -- fn・const・static は同じ名前空間を共有する
  case Map.keys (Map.intersection ownSigs ownGlobals) of
    (name : _) -> Left ("name already declared: " ++ name)
    [] -> Right ()
  -- import先の main は取り込まない（呼び出し不可であり、自ソースの main とも衝突させない）
  let importedSigs = Map.delete "main" (impSigs imports)
      importedGlobals = impGlobals imports
  case Map.keys (Map.intersection ownSigs importedSigs) of
    (name : _) -> Left ("function already declared in imported file: " ++ name)
    [] -> Right ()
  let ownNames = Map.union (Map.map (const ()) ownSigs) (Map.map (const ()) ownGlobals)
      importedNames = Map.union (Map.map (const ()) importedSigs) (Map.map (const ()) importedGlobals)
  case Map.keys (Map.intersection ownNames importedNames) of
    (name : _) -> Left ("name already declared in imported file: " ++ name)
    [] -> Right ()
  (fns, mainPart, glue) <- evalStateT (compileProgram (Decls (Map.union ownSigs importedSigs) structs (scNames scope)) (Map.union ownGlobals importedGlobals) fnDecls) initialState
  -- fn・static は、アセンブリ上はマングリングしたシンボル名で定義・公開する
  let symbol name = mangle modName name
      public =
        [symbol name | FnDecl Public name _ _ _ <- fnDecls, name /= "main"]
          ++ [symbol name | GlobalDecl Public GStatic name _ _ <- progGlobals prog]
  Right (CompiledModule statics ([(symbol name, retTy, instrs) | (name, retTy, instrs) <- fns] ++ glue) mainPart public)

-- 1ソース分の構造体・値を持つ enum の、フィールド・値の型を解決する（配置は layoutStructs が決める）。
-- 型の名前は scope（そのソースから見える構造体）で、配列の長さは同じソースの const（globalDecls）で解決する。
-- ほかのソースの構造体の配置は要らないので、import が循環していても1ソースずつ行える（docs/step056.md 1.5）
resolveStructFields :: Maybe String -> StructScope -> [GlobalDecl] -> [StructDecl] -> [EnumDecl] -> Either String StructFields
resolveStructFields owner scope globalDecls structDecls enumDecls = do
  lenEnv <- lengthEnv globalDecls <$> evalConsts scope globalDecls
  structs <- foldM (resolveDecl lenEnv) Map.empty structDecls
  enums <- mapM (resolveEnum lenEnv) [decl | decl <- enumDecls, TDataEnum _ _ <- [enumType owner decl]]
  Right (Map.union structs (Map.fromList enums))
  where
    -- 列挙子は enum を使えるところで必ず使えるので、pub の enum の値の型はすべて検査する
    resolveEnum lenEnv (EnumDecl vis name variants) = do
      tys <- forM variants $ \(variant, tyExprs) -> do
        when (vis == Public) $ mapM_ (checkPublicType scope (variantKey name variant)) tyExprs
        (variant,) <$> mapM (resolveKnownType (scNames scope) lenEnv) tyExprs
      Right (structKey owner name, FieldsOfEnum tys)
    resolveDecl lenEnv acc (StructDecl vis name fields) = do
      when (Map.member (structKey owner name) acc) $ Left ("struct already declared: " ++ name)
      _ <- foldM (addField name) Map.empty fields
      tys <- mapM (resolveField lenEnv vis name) fields
      Right (Map.insert (structKey owner name) (FieldsOfStruct tys) acc)
    addField name seen (_, field, _)
      | Map.member field seen = Left ("field already declared: " ++ field ++ " (" ++ name ++ ")")
      | otherwise = Right (Map.insert field () seen)
    resolveField lenEnv vis name (fieldVis, field, tyExpr) = do
      ty <- resolveKnownType (scNames scope) lenEnv tyExpr
      when (vis == Public && fieldVis == Public) $ checkPublicType scope (name ++ "." ++ field) tyExpr
      -- 2スロットの値はポインタ経由で読み書きできない（配列の要素にできないのと同じ）
      Right (fieldVis, field, ty)

-- 構造体・値を持つ enum の配置を決める。フィールドは宣言順に、C と同じ規則でアラインメントに揃えて並べる（docs/step053.md 1.2）。
-- 互いに含みうるすべての構造体（ほかのソースのものを含む）を渡す。
-- enum は、列挙子ごとに「タグ、値1、値2…」をフィールドとする構造体とみなして並べ、最も大きいものに合わせる（docs/step084.md 1.1）。
-- owner は表を使うソースで、それ以外のソースの構造体の非公開のフィールドを使えないものとする
layoutStructs :: Maybe String -> StructFields -> Either String Structs
layoutStructs owner resolved = do
  structs <- foldM (layout []) Map.empty (Map.keys resolved)
  -- ポインタの指す先には、配置の途中では大きさの決まっていない構造体がありうるので、最後にまとめて検査する
  mapM_ (checkTypeSize structs) (concatMap (map snd . concat . fieldGroups) (Map.elems resolved))
  Right structs
  where
    -- 先頭から並べるフィールドの (名前, 型) の列。構造体は1組、enum は列挙子ごとに1組
    fieldGroups (FieldsOfStruct fields) = [[(field, ty) | (_, field, ty) <- fields]]
    fieldGroups (FieldsOfEnum variants) = [(tagField, tagType) : zip (map (valueField variant) [0 ..]) tys | (variant, tys) <- variants]
    -- 値として含む構造体を先に配置する。visiting は配置中の構造体の列で、そこへ戻ってきたら大きさが決まらない
    layout visiting done name
      | Map.member name done = Right done
      | name `elem` visiting = Left ("recursive " ++ kindOf name ++ " has infinite size: " ++ name)
      | otherwise = do
          let typeFields = Map.findWithDefault (FieldsOfStruct []) name resolved
              groups = fieldGroups typeFields
              tys = map snd (concat groups)
          done' <- foldM (layout (name : visiting)) done [n | ty <- tys, containsStruct ty, n <- structNamesIn ty]
          mapM_ (checkTypeSize done') tys
          -- 合計が上限を超えても一周しないよう、Integer で計算してから検査する
          let place (off, acc) (field, ty) =
                let fieldOff = alignUp (alignOf done' ty) off
                 in (fieldOff + typeSize done' ty, acc ++ [(field, fromInteger fieldOff, ty)])
              (ends, placed) = unzip (map (foldl place (0, [])) groups)
              align = maximum (1 : map (alignOf done') tys)
              size = alignUp align (maximum (0 : ends))
              (private, variants) = case typeFields of
                FieldsOfStruct fields -> ([field | (Private, field, _) <- fields, not (ownStruct name)], [])
                -- 値の前にあるタグを除く
                FieldsOfEnum vs -> ([], [(variant, [(off, ty) | (_, off, ty) <- drop 1 fields]) | ((variant, _), fields) <- zip vs placed])
          checkSize (TStruct name) size
          Right (Map.insert name (StructDef (concat placed) (fromInteger size) align private (any (ownsHeap done') tys) variants) done')
    kindOf name = case Map.lookup name resolved of
      Just (FieldsOfEnum _) -> "enum"
      _ -> "struct"
    ownStruct name = maybe (not ("::" `isInfixOf` name)) (\m -> (m ++ "::") `isPrefixOf` name) owner

-- import したソースから使える（pub を付けた）fn・const・static の名前
publicNames :: Program -> [String]
publicNames prog =
  [name | FnDecl Public name _ _ _ <- progFns prog]
    ++ [name | ExternFn Public name _ _ <- progExterns prog]
    ++ [name | GlobalDecl Public _ name _ _ <- progGlobals prog]

-- 戻り値は (main 以外の fn, main, 複製・解放の関数)。複製・解放の関数の名前は、そのファイルの中だけで使うシンボル名
compileProgram :: Decls -> Globals -> [FnDecl] -> CompileM ([(String, Type, [Instr])], Maybe (Type, [Instr]), [(String, Type, [Instr])])
compileProgram decls globals fnDecls = do
  fns <- mapM (compileFnDecl decls globals) fnDecls
  let mainPart = case [(retTy, instrs) | ("main", retTy, instrs) <- fns] of
        (m : _) -> Just m
        [] -> Nothing
  glue <- compileGlue (dclStructs decls)
  pure ([fn | fn@(name, _, _) <- fns, name /= "main"], mainPart, glue)

-- if の分岐ラベル採番用のカウンタを持ち回るモナド。
-- Env/cursor はブロックやif分岐を抜けるたびに「呼び出し前の値へ巻き戻す」必要がある一方、
-- ラベル番号は逆に「巻き戻してはいけない」（同名ラベルの重複はアセンブル時に壊れる）。
-- この非対称性を素朴なタプル要素として持ち回ると、SBlock のように戻り値のEnv/cursorを
-- 握りつぶす実装をうっかりコピーしてラベルカウンタまで一緒に握りつぶす事故が起きやすい。
-- StateT の状態として分離しておけば、Env/cursorをどう扱おうと状態は常に `>>=` の鎖に沿って
-- 素通しされるため、この種の事故が構造的に起こらない。
type CompileM = StateT CompileState (Either String)

data CompileState = CompileState
  { -- 次のラベル番号
    csLabel :: Int,
    -- 使用中の、ヒープを持つ型の一時値（後に割り当てたものから）
    csTemps :: [Temp],
    -- 今の単位（文など）で、内側の単位も含めて使った一時値の領域の端と、コンパイル中の関数でのその端（仮のオフセット）
    csReached :: Int,
    csLowest :: Int,
    -- 使った複製・解放の関数（使った順）
    csGlue :: [(GlueKind, Type)]
  }

-- 一時値の (オフセット, 型, 大きさ)
type Temp = (Int, Type, Int)

-- 型ごとに生成する関数の種類（docs/step081.md 1.1）
data GlueKind = GlueClone | GlueDrop deriving (Eq)

initialState :: CompileState
initialState = CompileState 0 [] tempBase tempBase []

-- 新しい一意なラベル名を払い出す（.L はGASのローカルラベル慣習に合わせたプレフィックス）
freshLabel :: String -> CompileM String
freshLabel prefix = do
  n <- gets csLabel
  modify (\s -> s {csLabel = n + 1})
  -- pTraceShowM ("freshLabel" :: String, ".L" ++ prefix ++ show n)
  pure (".L" ++ prefix ++ show n)

-- ヒープを持つ型の一時値の領域。関数ごとに割り当て、フレームの最後に置く。位置は関数全体の大きさで決まるので、
-- コンパイル中は実際の変数と重ならない仮のオフセットを使い、最後に placeTemps が置き換える
tempBase :: Int
tempBase = negate (2 ^ (40 :: Int))

isTempOffset :: Int -> Bool
isTempOffset off = off < tempBase

-- 型 ty の一時値の領域を1つ割り当てる。それを使う文などの終わり（withTemps）で解放される。
-- 同じ単位の中で内側の単位が使った場所は避ける（始めに 0 にした容量の位置に、別の型の値の残りが重ならないように。docs/step081.md 1.3）
allocTemp :: Ctx -> Type -> CompileM Int
allocTemp ctx ty = do
  let size = stackBytes (ctxStructs ctx) ty
  off <- gets (subtract size . csReached)
  modify (\s -> s {csTemps = (off, ty, size) : csTemps s, csReached = off, csLowest = min off (csLowest s)})
  pure off

-- 仮のオフセットを、ローカル変数などの領域の下の実際の位置に置き換える
placeTemps :: [Instr] -> [Instr]
placeTemps instrs = map place instrs
  where
    base = negate ((localBytes [i | i <- instrs, not (usesTemp i)] + 7) `div` 8 * 8)
    usesTemp (Load _ off) = isTempOffset off
    usesTemp (Store _ off) = isTempOffset off
    usesTemp (LoadAddr off) = isTempOffset off
    usesTemp _ = False
    reloc off = if isTempOffset off then base + (off - tempBase) else off
    place (Load w off) = Load w (reloc off)
    place (Store w off) = Store w (reloc off)
    place (LoadAddr off) = LoadAddr (reloc off)
    place i = i

-- ヒープを持つ型の一時値を解放する単位（文・条件・末尾式）をコンパイルする。(結果, 始めに置く命令列, 終わりに置く命令列) を返す。
-- 始めに容量を 0 にしておくので、評価されなかった一時値も終わりで一律に解放してよい（docs/step080.md 1.2・1.3）
openTemps :: Ctx -> CompileM a -> CompileM (a, [Instr], [Instr])
openTemps ctx act = do
  before <- gets csTemps
  reached <- gets csReached
  modify (\s -> s {csReached = case before of (off, _, _) : _ -> off; [] -> tempBase})
  result <- act
  temps <- gets (\s -> take (length (csTemps s) - length before) (csTemps s))
  modify (\s -> s {csTemps = before, csReached = min reached (csReached s)})
  drops <- dropTemps ctx temps
  pure (result, concatMap clearTemp (reverse temps), drops)

withTemps :: Ctx -> CompileM [Instr] -> CompileM [Instr]
withTemps ctx act = (\(instrs, clears, drops) -> clears ++ instrs ++ drops) <$> openTemps ctx act

-- 一時値・変数を、解放するものの無い状態（含まれる String の容量がすべて 0）にする。
-- String のほかは、先頭の8バイトを 0 にし、8バイトずらした位置へ重ねて写して、全体を 0 で埋める
clearTemp :: Temp -> [Instr]
clearTemp (off, TOwnedStr, _) = [Push 0, Store W64 (off + 16)]
clearTemp (off, TVec _, _) = [Push 0, Store W64 (off + 16)]
clearTemp (off, _, size) = [Push 0, Store W64 off, LoadAddr off, LoadAddr (off + 8), IMemCopy (size - 8)]

clearLocal :: Ctx -> Type -> Int -> [Instr]
clearLocal ctx ty off = clearTemp (off, ty, stackBytes (ctxStructs ctx) ty)

dropTemps :: Ctx -> [Temp] -> CompileM [Instr]
dropTemps ctx temps = dropLocals ctx [(off, ty) | (off, ty, _) <- temps]

-- ローカルの領域にある、ヒープを持つ型の値を順に解放する
dropLocals :: Ctx -> [(Int, Type)] -> CompileM [Instr]
dropLocals ctx vars = concat <$> mapM (\(off, ty) -> (\drop' -> LoadAddr off : drop' ++ [IPop]) <$> dropValue (ctxStructs ctx) ty) vars

-- 操作スタック先頭のアドレスにある、型 ty の値を解放する（アドレスは残す）
dropValue :: Structs -> Type -> CompileM [Instr]
dropValue _ TOwnedStr = pure [ICall bufDropSym 1 1]
dropValue structs (TVec t) | not (ownsHeap structs t) = pure [ICall bufDropSym 1 1]
dropValue _ ty = (\sym -> [ICall sym 1 1]) <$> useGlue GlueDrop ty

-- srcAddr にある型 ty の値を複製し、dstAddr に作る（どちらもアドレスを積む命令列）
cloneValue :: Structs -> Type -> [Instr] -> [Instr] -> CompileM [Instr]
cloneValue _ TOwnedStr srcAddr dstAddr = pure (loadHeapView srcAddr ++ dstAddr ++ cloneElems 1)
cloneValue structs (TVec t) srcAddr dstAddr | not (ownsHeap structs t) = pure (loadHeapView srcAddr ++ dstAddr ++ cloneElems (stackBytes structs t))
cloneValue _ ty srcAddr dstAddr = (\sym -> srcAddr ++ dstAddr ++ [ICall sym 2 1, IPop]) <$> useGlue GlueClone ty

-- 型 ty の複製・解放の関数を使うことを記録し、その名前を返す
useGlue :: GlueKind -> Type -> CompileM String
useGlue kind ty = do
  used <- gets csGlue
  case elemIndex (kind, ty) used of
    Just i -> pure (glueSym kind i)
    Nothing -> do
      modify (\s -> s {csGlue = used ++ [(kind, ty)]})
      pure (glueSym kind (length used))

glueSym :: GlueKind -> Int -> String
glueSym GlueClone i = ".Lclone_ty" ++ show i
glueSym GlueDrop i = ".Ldrop_ty" ++ show i

-- 記録した型の複製・解放の関数を作る。作る途中で、含まれる型の関数が加わることがある
compileGlue :: Structs -> CompileM [(String, Type, [Instr])]
compileGlue structs = go 0
  where
    go i = do
      used <- gets (drop i . csGlue)
      case used of
        [] -> pure []
        ((kind, ty) : _) -> do
          instrs <- glueBody structs kind ty
          ((glueSym kind i, TUsize, instrs) :) <$> go (i + 1)

-- 複製の関数（コピー元・コピー先のアドレス → 0）と、解放の関数（対象のアドレス → 同じアドレス）の本体。
-- 配列は前から1要素ずつ処理する（複製した要素が次のコピー元になることを [e; N] の初期化で使う。docs/step081.md 1.2）
glueBody :: Structs -> GlueKind -> Type -> CompileM [Instr]
glueBody structs kind ty =
  (\body -> spill ++ body ++ result) <$> case ty of
    TArray elemTy len -> ([Push len, Store W64 remaining] ++) <$> eachElem elemTy
    -- 要素がヒープを持つ Vec。複製では、領域をまとめて写してから、要素を1つずつ複製で置き換える。
    -- 解放では、容量が 0 なら（長さに意味が無いので）何もせず、そうでなければ要素・領域の順に解放する（docs/step088.md 1.2）
    TVec elemTy -> do
      elems <- eachElem elemTy
      let enter = [Load W64 src] ++ addOffset 8 ++ [LoadInd W64, Store W64 remaining] ++ concat [[Load W64 slot, LoadInd W64, Store W64 slot] | slot <- cursors]
      case kind of
        GlueClone -> pure (loadHeapView [Load W64 src] ++ [Load W64 dst] ++ cloneElems (stackBytes structs elemTy) ++ enter ++ elems)
        GlueDrop -> do
          emptyLabel <- freshLabel "vec_empty"
          pure ([Load W64 self] ++ addOffset 16 ++ [LoadInd W64, JmpIfZero emptyLabel] ++ enter ++ elems ++ [Load W64 self, ICall bufDropSym 1 1, IPop, Label emptyLabel])
    TStruct name -> do
      let fields = maybe [] sdFields (Map.lookup name structs)
          whole = if kind == GlueClone then [Load W64 src, Load W64 dst, IMemCopy (stackBytes structs ty)] else []
      (whole ++) . concat <$> sequence [each fieldTy off | (_, off, fieldTy) <- fields, ownsHeap structs fieldTy]
    -- タグの示す列挙子の値だけを処理する（docs/step084.md 1.5）
    _ | variants@(_ : _) <- memoryVariants structs ty -> do
      let whole = if kind == GlueClone then [Load W64 src, Load W64 dst, IMemCopy (stackBytes structs ty)] else []
      endLabel <- freshLabel "variant_end"
      branches <- forM [(tag, parts) | (tag, (_, values)) <- zip [0 ..] variants, parts@(_ : _) <- [filter (ownsHeap structs . snd) values]] $ \(tag, parts) -> do
        nextLabel <- freshLabel "variant_next"
        body <- concat <$> mapM (\(off, partTy) -> each partTy off) parts
        pure ([Load W64 src, LoadInd W32, Push tag, ICmpEq, JmpIfZero nextLabel] ++ body ++ [Jmp endLabel, Label nextLabel])
      pure (whole ++ concat branches ++ [Label endLabel])
    _ -> failC ("no heap-owning parts: " ++ typeName ty)
  where
    self = -8
    remaining = -16
    src = -24
    dst = -32
    (spill, cursors, result) = case kind of
      GlueClone -> ([StoreArg 0 W64 src, StoreArg 1 W64 dst], [src, dst], [Push 0])
      GlueDrop -> ([StoreArg 0 W64 self, Load W64 self, Store W64 src], [src], [Load W64 self])
    -- src（複製なら dst も）から並ぶ remaining 個の要素を、前から順に処理する
    eachElem elemTy = do
      startLabel <- freshLabel "elem_start"
      endLabel <- freshLabel "elem_end"
      one <- each elemTy 0
      let advance slot = Load W64 slot : addOffset (stackBytes structs elemTy) ++ [Store W64 slot]
      pure $
        [Label startLabel, Load W64 remaining, JmpIfZero endLabel]
          ++ one
          ++ concatMap advance cursors
          ++ [Load W64 remaining, Push 1, ISub W64, Store W64 remaining, Jmp startLabel, Label endLabel]
    each partTy off = case kind of
      GlueClone -> cloneValue structs partTy (Load W64 src : addOffset off) (Load W64 dst : addOffset off)
      GlueDrop -> (\drop' -> (Load W64 src : addOffset off) ++ drop' ++ [IPop]) <$> dropValue structs partTy

-- スコープで宣言した、ヒープを持つ型の変数の (オフセット, 型)（後に宣言したものから）
ownedVars :: Ctx -> Map String (Loc, Type) -> [(Int, Type)]
ownedVars ctx scope = sortOn fst [(off, ty) | (LLocal off, ty) <- Map.elems scope, ownsHeap (ctxStructs ctx) ty]

-- return・break・continue で抜けるとき、始めの keep 個を除く一時値と、スコープの変数を解放する
dropOnExit :: Ctx -> Int -> Env -> CompileM [Instr]
dropOnExit ctx keep scopes = do
  temps <- gets (\s -> take (length (csTemps s) - keep) (csTemps s))
  (++) <$> dropTemps ctx temps <*> dropLocals ctx (concatMap (ownedVars ctx) scopes)

-- 直近の外側ループの continue・break のラベルと、本体の外側の範囲（抜けるときに解放しない、スコープの数と一時値の数）。ループの外側では Nothing であり、
-- break/continueの使用はコンパイルエラーとなる。
-- Env と同じく普通の値として Ctx で渡す（ネストしたwhileに入るときだけ新しい値に差し替え、
-- 呼び出しから戻れば自動的に元の値に戻る）。ラベルカウンタ（StateT）と違って「巻き戻してはいけない」
-- 状態ではなく、逆に「ブロック/ifを跨いでも外側ループの値を保ち続け、ループを抜けたら消える」
-- スコープ的な情報なので、cursor/Envと同じ素朴な値渡しがそのまま正しい挙動を与える。
type LoopCtx = Maybe Loop

data Loop = Loop {lpContinue :: String, lpBreak :: String, lpScopes :: Int, lpTemps :: Int}

-- 現在コンパイル中の関数の (関数名, 戻り値の型, 関数末尾ラベル)。関数の外側（定数式の評価）では Nothing であり、
-- returnの使用はコンパイルエラーとなる。LoopCtxと同じ理由で普通の値として渡す：
-- ブロック/if分岐/while本体へは変更せずそのまま素通しし（returnは常に直近の外側“関数”から戻るため、
-- ループを跨いでも値を保ち続ける必要がある）、関数本体に入るときだけ新しい値に差し替える。
-- (fn 名, 戻り値の型, fn 末尾ラベル, メモリ上で扱う戻り値の書き込み先)。書き込み先は、呼び出し側から隠し引数で
-- 渡された戻り先のアドレスを置くスロットの指す先（docs/step051.md 1.3）か、main の String を置くローカルの領域
type ReturnCtx = Maybe (String, Type, String, Maybe AggregateDest)

-- 文・式のコンパイルの文脈。ブロック式が文を含むため、式のコンパイルも文と同じ文脈を必要とする
-- （cursor はブロック内の let の配置、LoopCtx/ReturnCtx はブロック内の break/continue/return に使う）
data Ctx = Ctx
  { ctxDecls :: Decls,
    ctxEnv :: Env,
    -- スタック上の次の空き位置（%rbp 相対、負の方向へ伸びる）
    ctxCursor :: Int,
    ctxLoop :: LoopCtx,
    ctxReturn :: ReturnCtx,
    -- 外側の for がたどっている String の変数の場所（本体での追記の検査用。docs/step079.md 1.7）
    ctxIterating :: [PlacePath]
  }

-- 文脈の構造体の表
ctxStructs :: Ctx -> Structs
ctxStructs = dclStructs . ctxDecls

-- コンパイルエラーで中断する
failC :: String -> CompileM a
failC = lift . Left

-- 任意のEnv/cursor/loopCtx/returnCtxを起点に[文]から命令を抽出する（ブロック/if分岐/while本体/関数本体の再帰コンパイルに使う）。
-- 戻り値は文の列の後の (Env, cursor, 命令列)
compileStmtsFrom :: Ctx -> [Stmt] -> CompileM (Env, Int, [Instr])
compileStmtsFrom ctx0 stmts = foldM stmt (ctxEnv ctx0, ctxCursor ctx0, []) stmts
  where
    -- 文で作った String の一時値は、文の終わりで解放する（return は自分で解放してから抜ける）
    -- 隠し変数（match の対象・メソッドの受け手）の初期化式の一時値は、それを含む元の文の終わりまで残す（docs/step086.md 3）
    stmt (env, cursor, acc) s@(SLetInferred ('$' : _) _) = (\(env', cursor', instrs) -> (env', cursor', acc ++ instrs)) <$> step (env, cursor, []) s
    stmt (env, cursor, acc) s = do
      ((env', cursor', instrs), clears, drops) <- openTemps ctx0 (step (env, cursor, []) s)
      pure (env', cursor', acc ++ clears ++ instrs ++ case s of SReturn _ -> []; _ -> drops)
    decls = ctxDecls ctx0
    structs = dclStructs decls
    owns = ownsHeap structs
    at env cursor = ctx0 {ctxEnv = env, ctxCursor = cursor}
    -- let xxx: 型 = ...
    step (env, cursor, acc) (SLet name tyExpr expr) = do
      -- 変数の二重定義をチェック（同一ブロック内の再宣言のみ対象。外側との同名はシャドーイングとして許可）
      when (declaredLocally name env) $ failC ("variable already declared: " ++ name)
      lift (checkNotGlobal name env)
      -- 配列の長さは、文を置いた位置の Env（import した const を含む）で評価する
      ty <- lift (resolveSizedType (dclStructs decls) (dclTypeNames decls) env tyExpr)
      lift (checkNoTempRef decls env expr)
      -- 新しく登録する変数のスタック上のアドレスを、型の占有バイト数分だけ詰めて計算
      let off = cursor - stackBytes structs ty
      -- 式の表現から命令を抽出（宣言された型を期待型として渡す）＋変数のストア。
      -- 初期化式の中のブロックの変数は、宣言中の変数の領域より下に置く（配列の要素ごとのストアを壊さないため）
      instrs <- compileLetInit (at env off) ty off expr
      -- 変数とアドレスのマップ, 命令＋追加命令
      pure (insertVar name (LLocal off, ty) env, off, acc ++ instrs)
    -- let xxx = ...（型注釈省略。inferTypeで推論し、最後まで未確定ならi64をデフォルトとする）
    step (env, cursor, acc) (SLetInferred name expr) = do
      when (declaredLocally name env) $ failC ("variable already declared: " ++ name)
      lift (checkNotGlobal name env)
      ty <- lift (inferType decls env expr)
      unless (isMethodVar name) $ lift (checkNoTempRef decls env expr)
      let off = cursor - stackBytes structs ty
      instrs <- compileLetInit (at env off) ty off expr
      pure (insertVar name (LLocal off, ty) env, off, acc ++ instrs)
    -- xxx = ...
    step (env, cursor, acc) (SAssign name expr) = do
      -- 変数の定義をチェック（外側スコープの変数への書き込みも許可）
      (loc, ty) <- lift (maybe (Left ("undeclared variable: " ++ name)) Right (lookupVar name env))
      -- コピー先・ストア先は場所によって切り替える（const はメモリを持たないため代入できない）
      (dest, storeInstrs) <- case loc of
        LLocal off -> pure (DestLocal off, storeLocal ty off)
        LStatic sym
          | slotCount ty == 1 -> pure (DestStatic sym, [StoreGlobal (storageWidth ty) sym])
          | otherwise -> pure (DestStatic sym, [LoadGlobalAddr sym, storeInd ty])
        LConst _ -> failC ("cannot assign to constant: " ++ name)
      when (owns ty) $ checkNotIterating (at env cursor) (Var name)
      lift (checkNoLocalStore decls env name expr)
      lift (checkNoTempRef decls env expr)
      instrs <-
        if owns ty
          then compileOwnedAssign (at env cursor) ty dest expr
          else
            if isAggregate ty
              then -- 配列・構造体全体への代入は末端の値ごとのコピー（右辺が先。docs/step046.md 1.1）
                compileAggregateCopy (at env cursor) ty dest expr
              else -- 式の表現から命令を抽出（既存の変数の型を期待型として渡す）＋変数のストア
                (++ storeInstrs) <$> compileExprTyped (at env cursor) ty expr
      pure (env, cursor, acc ++ instrs)
    -- a[i] = ... / p[i] = ... / *p = ...（場所式の型を期待型として値をコンパイルし、値 → 場所式のアドレスの順に積んで間接ストアする）
    step (env, cursor, acc) (SAssignPlace lhs expr) = do
      let checkStore base = lift (mapM_ (\x -> checkNoLocalStore decls env x expr) (aggregateRoot decls env base))
      case lhs of
        Index base _ -> checkStore base
        Field base _ -> checkStore base
        Deref _ -> pure ()
        SliceRange target _ _ -> lift (sliceNeedsRef decls env target)
        _ -> failC "invalid left-hand side of assignment"
      -- 一時値の一部へ書いても、書いた値を読む手段が無い（docs/step057.md 1.4）
      when (isTemporaryPart decls env lhs) $ failC "cannot assign to a temporary value"
      lift (checkNoTempRef decls env expr)
      -- 左辺の型が配列・構造体なら末端の値ごとのコピー。右辺を先に評価するため、addressOf で左辺を先に評価しない
      lhsTy <- lift (placeType decls env lhs)
      when (owns lhsTy) $ checkNotIterating (at env cursor) lhs
      if isAggregate lhsTy
        then do
          instrs <-
            if owns lhsTy
              then compileOwnedAssign (at env cursor) lhsTy (DestPlace lhs) expr
              else compileAggregateCopy (at env cursor) lhsTy (DestPlace lhs) expr
          pure (env, cursor, acc ++ instrs)
        else do
          -- Rust と同じく右辺を先に評価する（docs/step047.md）。一時値の番号が評価の順になるよう、コンパイルも
          -- この順に行うが、コンパイル時の検査は左辺が先なので、左辺だけを先に検査しておく
          _ <- gets (evalStateT (addressOf (at env cursor) Nothing lhs)) >>= lift
          instrs <- compileExprTyped (at env cursor) lhsTy expr
          (ty, addrInstrs, _) <- addressOf (at env cursor) Nothing lhs
          pure (env, cursor, acc ++ instrs ++ addrInstrs ++ [storeInd ty])
    -- { ... } / if ... / while ...（文の位置の with-block 式。値は () でなければならず、値を積まずにコンパイルする）
    step (env, cursor, acc) (SExprWithBlock e) = do
      instrs <- compileUnitExpr (at env cursor) e
      pure (env, cursor, acc ++ instrs)
    -- break;（式の途中のブロックから抜けることがあるため、操作スタックを飛び先の深さまで捨てる JmpDrop を使う）
    step (env, cursor, acc) SBreak = do
      loop <- lift (maybe (Left "break used outside loop") Right (ctxLoop ctx0))
      drops <- dropInLoop loop env
      pure (env, cursor, acc ++ drops ++ [JmpDrop (lpBreak loop)])
    -- continue;
    step (env, cursor, acc) SContinue = do
      loop <- lift (maybe (Left "continue used outside loop") Right (ctxLoop ctx0))
      drops <- dropInLoop loop env
      pure (env, cursor, acc ++ drops ++ [JmpDrop (lpContinue loop)])
    -- return expr;（値を積んだまま fn 末尾へ飛ぶ。その下に残った値はエピローグの leave が捨てる）
    step (env, cursor, acc) (SReturn expr) = do
      (fnName, retTy, endLabel, retDest) <- lift (maybe (Left "return used outside function") Right (ctxReturn ctx0))
      lift (checkNoLocalRef decls fnName env expr)
      instrs <- compileReturnValue (at env cursor) (concatMap (ownedVars ctx0) env) retTy retDest expr
      drops <- dropOnExit ctx0 0 env
      pure (env, cursor, acc ++ instrs ++ drops ++ [Jmp endLabel])
    -- expr;（letの型注釈省略と同じ規則で型を決めてコンパイルし、値は捨てる）
    -- 値が配列・構造体なら、cursor の下の一時領域へ書き込んで捨てる（docs/step051.md 1.5）
    step (env, cursor, acc) (SExpr expr) = do
      ty <- lift (inferType decls env expr)
      instrs <- case ty of
        -- 値が () なら、';' の無い with-block 式の文と同じく値を積まない（docs/step063.md 1.4）
        TUnit -> compileUnitExpr (at env cursor) expr
        _ | owns ty -> allocTemp (at env cursor) ty >>= \off -> compileAggregateInto (at env cursor) ty (DestLocal off) expr
        _ | isAggregate ty -> do
          let off = cursor - stackBytes structs ty
          compileAggregateInto (at env off) ty (DestLocal off) expr
        _ -> (++ replicate (slotCount ty) IPop) <$> compileExprTyped (at env cursor) ty expr
      pure (env, cursor, acc ++ instrs)

    -- ループの本体の中の変数と一時値を解放する
    dropInLoop loop env = dropOnExit ctx0 (lpTemps loop) (take (length env - lpScopes loop) env)

-- ブロック式 `{ stmts; t }`：新しいスコープで文の列をコンパイルし、その後の Env/cursor で末尾式を期待型でコンパイルする。
-- 呼び出し側の Env/cursor は変えないので、スコープアウトとスタック領域の巻き戻しが同時に実現される
compileBlock :: Ctx -> Type -> Body -> CompileM [Instr]
compileBlock ctx expected body@(stmts, _)
  -- 必ず抜けるブロックは、どの型の値が要る場所にも書け、値を積まない（期待型が () なら、ほかのブロックと同じく () を積む）
  | expected /= TUnit, isNeverBody body = compileNeverBody ctx stmts
compileBlock ctx expected (stmts, tailExpr) = do
  (env', cursor', instrs) <- compileStmtsFrom ctx {ctxEnv = Map.empty : ctxEnv ctx} stmts
  when (isRefType expected) $ lift (checkNoBlockRef (ctxDecls ctx) env' tailExpr)
  tailInstrs <- withTemps ctx (compileExprTyped ctx {ctxEnv = env', ctxCursor = cursor'} expected tailExpr)
  (\drops -> instrs ++ tailInstrs ++ drops) <$> dropScope ctx env'
  where
    isRefType ty = case ty of
      TPtr _ -> True
      TSlice _ -> True
      TStr -> True
      _ -> False

-- 必ず抜けて末尾の値の無いブロック（isNeverBody）。終わりには到達しないので、変数を解放する命令列も要らない
compileNeverBody :: Ctx -> [Stmt] -> CompileM [Instr]
compileNeverBody ctx stmts = (\(_, _, instrs) -> instrs) <$> compileStmtsFrom ctx {ctxEnv = Map.empty : ctxEnv ctx} stmts

-- ブロックの終わりで、そのブロックで宣言した、ヒープを持つ型の変数を解放する（env はブロックの文の列の後の Env）
dropScope :: Ctx -> Env -> CompileM [Instr]
dropScope ctx env = dropLocals ctx (concatMap (ownedVars ctx) (take 1 env))

-- 値を使わないブロック（if/whileの本体など）。末尾式は () でなければならず、compileUnitExpr で値を積まずにコンパイルする
compileUnitBlock :: Ctx -> Body -> CompileM [Instr]
compileUnitBlock ctx (stmts, tailExpr) = do
  (env', cursor', instrs) <- compileStmtsFrom ctx {ctxEnv = Map.empty : ctxEnv ctx} stmts
  tailInstrs <- withTemps ctx (compileUnitExpr ctx {ctxEnv = env', ctxCursor = cursor'} tailExpr)
  (\drops -> instrs ++ tailInstrs ++ drops) <$> dropScope ctx env'

-- 値が () の式を、値を積まずにコンパイルする（文の位置の with-block 式・値を使わないブロックの末尾式）。
-- () リテラル・ブロック・if・while は値 0 を積んで捨てるだけの命令を出さず、それ以外は期待型 () でコンパイルして捨てる
compileUnitExpr :: Ctx -> Expr -> CompileM [Instr]
compileUnitExpr _ UnitLit = pure []
compileUnitExpr _ UnwrapFailed = pure [Jmp unwrapErrorLabel]
compileUnitExpr ctx (Block body) = compileUnitBlock ctx body
compileUnitExpr ctx (If branches maybeElse) = compileIf ctx (compileUnitBlock ctx) branches maybeElse
compileUnitExpr ctx (Match scrutinee arms) = lift (lowerMatch (ctxDecls ctx) (ctxEnv ctx) scrutinee arms) >>= compileUnitExpr ctx
compileUnitExpr ctx (While cond body) = compileWhile ctx cond body
compileUnitExpr ctx (For name iter body) = compileFor ctx name iter body
compileUnitExpr ctx e = (++ [IPop]) <$> compileExprTyped ctx TUnit e

-- let の初期化式をコンパイルし、オフセット off の変数へストアする命令列を返す。
-- 配列型は compileAggregateInto で変数の領域へ直接書き込み、それ以外は式を評価して1回ストアする
compileLetInit :: Ctx -> Type -> Int -> Expr -> CompileM [Instr]
compileLetInit ctx ty off expr | isAggregate ty = compileAggregateInto ctx ty (DestLocal off) expr
compileLetInit ctx ty off expr = do
  instrs <- compileExprTyped ctx ty expr
  pure (instrs ++ storeLocal ty off)

-- if/else-if/else の分岐列を、条件が偽なら次の分岐へジャンプする形の命令列へ展開する。
-- 各分岐の本体は compileBody でコンパイルする：値を返す if は compileBlock（期待型の値を積む）、
-- 値を使わない if は compileUnitBlock（値を積まない）。どちらも独立スコープで、Env/cursorは呼び出し側へ伝播させない。
-- else が無ければ else { () } とみなす（値を返す if では期待型が () でなければ型エラーになる）。
-- 値を返す if の各分岐は値を積んで if_end へ合流する。合流点の操作スタックの深さは codegen の labelDepths が求める。
-- loopCtx/returnCtxはそのまま素通しする（if本体にネストしても外側ループのbreak/continue・
-- 外側関数のreturnが解決できるようにするため）。
compileIf :: Ctx -> (Body -> CompileM [Instr]) -> [(Expr, Body)] -> Maybe Body -> CompileM [Instr]
compileIf ctx compileBody branches maybeElse = do
  endLabel <- freshLabel "if_end"
  body <- go endLabel branches
  pure (body ++ [Label endLabel])
  where
    go _ [] = compileBody (maybe ([], UnitLit) id maybeElse)
    go endLabel ((cond, body) : rest) = do
      -- 条件式は期待型とは独立にbool型を要求する
      condInstrs <- withTemps ctx (compileExprTyped ctx TBool cond)
      nextLabel <- freshLabel "if_next"
      bodyInstrs <- compileBody body
      restInstrs <- go endLabel rest
      pure
        ( condInstrs
            ++ [JmpIfZero nextLabel]
            ++ bodyInstrs
            ++ [Jmp endLabel, Label nextLabel]
            ++ restInstrs
        )

-- while を「先頭で条件を検査し、真なら本体を実行して先頭へ戻る」形の命令列へ展開する（値は積まない。値として使う側が () を積む）。
-- 本体は値を使わないブロックとして独立スコープでコンパイルし、Env/cursorは呼び出し側へ伝播させない。
-- 本体コンパイルへ渡すloopCtxは常にこのwhile自身の(開始,終了)ラベルで上書きする
-- （呼び出し元のloopCtxを使わないことで、ネストしたwhileのbreak/continueが必ず
-- 直近の内側ループへ解決される）。returnCtxはそのまま素通しする。
compileWhile :: Ctx -> Expr -> Body -> CompileM [Instr]
compileWhile ctx cond body = do
  startLabel <- freshLabel "while_start"
  endLabel <- freshLabel "while_end"
  -- 条件式はifと同様、expectedとは独立にbool型を要求する
  condInstrs <- withTemps ctx (compileExprTyped ctx TBool cond)
  loop <- newLoop ctx startLabel endLabel
  bodyInstrs <- compileUnitBlock ctx {ctxLoop = Just loop} body
  pure
    ( [Label startLabel]
        ++ condInstrs
        ++ [JmpIfZero endLabel]
        ++ bodyInstrs
        ++ [Jmp startLabel, Label endLabel]
    )

-- ループの本体をコンパイルする前に作る。今のスコープ・一時値は、break・continue で抜けても解放しない
newLoop :: Ctx -> String -> String -> CompileM Loop
newLoop ctx startLabel endLabel = Loop startLabel endLabel (length (ctxEnv ctx)) <$> gets (length . csTemps)

-- for を展開する（値は積まない）。次に渡す値を名前の無いスロットに置き、毎回の先頭で「続きがあるかを調べ、
-- 次の値をループ変数へ写し、次へ進める」。本体より前に進めるので、continue は while と同じく先頭へ飛べばよく、
-- 本体でループ変数を書き換えても回数は変わらない
compileFor :: Ctx -> String -> ForIter -> Body -> CompileM [Instr]
compileFor ctx name iter body = do
  lift (checkNotGlobal name (ctxEnv ctx))
  startLabel <- freshLabel "for_start"
  endLabel <- freshLabel "for_end"
  steps <- case iter of
    ForRange start rangeEnd end -> rangeSteps ctx start rangeEnd end
    ForEach (MethodCall recv "chars" args) -> charSteps ctx recv args
    ForEach e -> elementSteps ctx e
  loop <- newLoop ctx startLabel endLabel
  let bodyCtx =
        ctx
          { ctxEnv = Map.singleton name (LLocal (fsVar steps), fsVarType steps) : ctxEnv ctx,
            ctxCursor = fsCursor steps,
            ctxLoop = Just loop,
            ctxIterating = maybeToList iterated ++ ctxIterating ctx
          }
  bodyInstrs <- compileUnitBlock bodyCtx body
  pure
    ( fsSetup steps
        ++ [Label startLabel]
        ++ fsHasNext steps
        ++ [JmpIfZero endLabel]
        ++ fsNext steps
        ++ bodyInstrs
        ++ [Jmp startLabel, Label endLabel]
    )
  where
    iterated = case iter of
      ForEach e -> viewedString ctx e
      _ -> Nothing

-- 変数から始まる場所：変数の場所・変数名・たどったフィールド（添字は区別せず Nothing とする。docs/step081.md 1.5）
data PlacePath = PlacePath Loc String [Maybe String]

-- 文字列の中身を指す式（s.chars()・s.as_bytes()・&s.as_bytes()[1..] など）が指す String の場所
viewedString :: Ctx -> Expr -> Maybe PlacePath
viewedString ctx e
  | Right (Just ty) <- inferMaybeType (ctxDecls ctx) (ctxEnv ctx) e, isStringRecv ty || isVecRecv ty = placePath ctx e
  | otherwise = case e of
      MethodCall recv name _ | name `elem` ["chars", "as_bytes", "as_str", "as_slice"] -> viewedString ctx recv
      AddrOf (SliceRange base _ _) -> viewedString ctx base `mplus` viewedOwner (Index base (Lit 0))
      AddrOf place -> viewedOwner place
      GetRange base _ _ -> viewedString ctx (AddrOf (SliceRange base Nothing Nothing))
      MethodCall recv "get" [idx] -> viewedOwner (Index recv idx)
      MethodCall recv name _ | isUnwrapMethod name -> viewedString ctx recv
      _ -> Nothing
  where
    -- Vec の領域の中の配列をたどる for x in &v[0] も、v が伸長すると続けられない
    viewedOwner place = heapBufOf (ctxDecls ctx) (ctxEnv ctx) place >>= placePath ctx

-- 場所の式か、そのアドレスの式（&s・変数 p など）の場所。ポインタの変数 p とその指す先 *p は区別しない
placePath :: Ctx -> Expr -> Maybe PlacePath
placePath ctx e = case e of
  Var name -> (\(loc, _) -> PlacePath loc name []) <$> lookupVar name (ctxEnv ctx)
  Deref p -> placePath ctx p
  AddrOf place -> placePath ctx place
  Index base _ -> placePath ctx base >>= step Nothing
  SliceRange base _ _ -> placePath ctx base
  Field base field -> placePath ctx base >>= step (Just field)
  _ -> Nothing
  where
    step s (PlacePath loc name steps) = Just (PlacePath loc name (steps ++ [s]))

showPath :: PlacePath -> String
showPath (PlacePath _ name steps) = name ++ concatMap (maybe "[_]" ('.' :)) steps

-- for の取り出し方（取り出すものの種類によって違う部分）
data ForSteps = ForSteps
  { -- ループの前の準備
    fsSetup :: [Instr],
    -- 続きがあるか（0 なら終わり）を積む
    fsHasNext :: [Instr],
    -- 次の値をループ変数へ写し、次へ進める
    fsNext :: [Instr],
    -- ループ変数のオフセットと型
    fsVar :: Int,
    fsVarType :: Type,
    -- 本体の cursor
    fsCursor :: Int
  }

-- 範囲 start..end / start..=end。カウンタと上限を置く。終了を含む範囲は、型の最大値で終わると加算が一周するため、
-- カウンタと上限の大小でなく、続きがあるかのフラグで終わりを決める（docs/step060.md 1.5）
rangeSteps :: Ctx -> Expr -> RangeEnd -> Expr -> CompileM ForSteps
rangeSteps ctx start rangeEnd end = do
  -- 端の型は比較と同じく単一化する（どちらも型の決まらないリテラルなら i64）
  ty <- lift (operandType (ctxDecls ctx) (ctxEnv ctx) start end)
  (sg, w) <- maybe (failC ("range bounds must be integers, found " ++ typeName ty)) pure (intRepr ty)
  let size = stackBytes (ctxStructs ctx) ty
      counter = ctxCursor ctx - size
      limit = counter - size
      var = limit - size
      more = var - stackBytes (ctxStructs ctx) TBool
      load = loadLocal ty
      store = storeLocal ty
      compareWith cmp = load counter ++ load limit ++ [cmp]
      -- ループの前の準備、続きがあるかを積む命令列、ループ変数へ写した後のフラグの更新、本体の cursor
      (setup, hasNext, updateMore, bodyCursor) = case rangeEnd of
        ExclusiveEnd -> ([], compareWith (cmpInstr ty ICmpLt ICmpLtU), [], var)
        InclusiveEnd ->
          ( compareWith (cmpInstr ty ICmpLe ICmpLeU) ++ storeLocal TBool more,
            loadLocal TBool more,
            compareWith ICmpNe ++ storeLocal TBool more,
            more
          )
      advance = load counter ++ [Push 1, IAdd (opWidth w)] ++ arithFixup sg w ++ store counter
  startInstrs <- compileExprTyped ctx ty start
  endInstrs <- compileExprTyped ctx {ctxCursor = counter} ty end
  pure
    ForSteps
      { fsSetup = startInstrs ++ store counter ++ endInstrs ++ store limit ++ setup,
        fsHasNext = hasNext,
        fsNext = load counter ++ store var ++ updateMore ++ advance,
        fsVar = var,
        fsVarType = ty,
        fsCursor = bodyCursor
      }

-- 配列へのポインタ・スライス e の要素。どちらもスライスとして評価し（&[T; N] は変換される）、その2スロット
-- （先頭のアドレスと長さ）を、そのまま次の要素のアドレスと残りの個数として使う（docs/step064.md 1.4）
elementSteps :: Ctx -> Expr -> CompileM ForSteps
elementSteps ctx e = do
  iterTy <- lift (inferTyOf (ctxDecls ctx) (ctxEnv ctx) e)
  elemTy <- case iterTy of
    ITKnown (TPtr (TArray elemTy _)) -> pure elemTy
    ITKnown (TSlice elemTy) -> pure elemTy
    ITKnown (TPtr (TVec elemTy)) -> pure elemTy
    ITIntLit -> failC "cannot iterate over a value of type integer literal"
    _ -> case defaultInferTy iterTy of
      ty
        | isArrayOrVec ty -> failC ("cannot iterate over " ++ typeName ty ++ " by value (use & to iterate over references)")
      TStr -> failC "cannot iterate over a value of type &str (use .chars() to iterate over characters)"
      ty -> failC ("cannot iterate over a value of type " ++ typeName ty)
  let sliceTy = TSlice elemTy
      varTy = TPtr elemTy
      next = ctxCursor ctx - stackBytes (ctxStructs ctx) sliceTy
      remaining = next + 8
      var = next - stackBytes (ctxStructs ctx) varTy
  instrs <- compileExprTyped ctx sliceTy e
  pure
    ForSteps
      { fsSetup = instrs ++ storeLocal sliceTy next,
        fsHasNext = [Load W64 remaining],
        fsNext =
          [Load W64 next, Store W64 var]
            ++ (Load W64 next : addOffset (stackBytes (ctxStructs ctx) elemTy))
            ++ [Store W64 next, Load W64 remaining, Push 1, ISub W64, Store W64 remaining],
        fsVar = var,
        fsVarType = varTy,
        fsCursor = var
      }
  where
    isArrayOrVec ty = case ty of
      TArray _ _ -> True
      TVec _ -> True
      _ -> False

-- 文字列 recv の文字（for c in recv.chars()）。次の文字のアドレスと、終わりのアドレスを置く。
-- 文字は1〜4バイトなので、残りの個数は数えない（docs/step074.md 1.3）
charSteps :: Ctx -> Expr -> [Expr] -> CompileM ForSteps
charSteps ctx recv args = do
  exprTy <- lift (inferMaybeType (ctxDecls ctx) (ctxEnv ctx) recv)
  _ <- lift (methodRecvType exprTy "chars" args)
  let next = ctxCursor ctx - stackBytes (ctxStructs ctx) TStr
      end = next + 8
      var = next - stackBytes (ctxStructs ctx) TChar
  instrs <- compileStrValue ctx recv
  pure
    ForSteps
      { fsSetup = instrs ++ storeLocal TStr next ++ [Load W64 next, Load W64 end, IAdd W64, Store W64 end],
        fsHasNext = [Load W64 next, Load W64 end, ICmpNe],
        fsNext = [Load W64 next, IDecodeChar] ++ storeLocal TChar var ++ [Store W64 next],
        fsVar = var,
        fsVarType = TChar,
        fsCursor = var
      }

-- 仮引数を let と同じ規則でスタックスロットに割り付ける（宣言順どおりに詰める）。
-- 戻り値: (宣言順の(名前, オフセット, 型)のリスト, 変換後のEnv用スコープ, 最終cursor)
allocParams :: Structs -> [(String, Type)] -> ([(String, Int, Type)], Map String (Loc, Type), Int)
allocParams structs params = (reverse revAssigned, Map.fromList [(n, (LLocal o, t)) | (n, o, t) <- revAssigned], cursor)
  where
    (revAssigned, cursor) = foldl step ([], 0) params
    step (acc, c) (name, ty) =
      let off = c - stackBytes structs ty
       in ((name, off, ty) : acc, off)

-- 関数本体のコンパイル。パラメータのみを含む独立スコープ（他の関数の変数は
-- 一切参照できない。その外側にグローバルのスコープだけがある）から開始し、パラメータはプロローグ直後に
-- レジスタからスタックへスピルする（StoreArg）。早期returnと末尾式のフォールスルーは同じ関数末尾ラベルへ合流する
compileFnDecl :: Decls -> Globals -> FnDecl -> CompileM (String, Type, [Instr])
compileFnDecl decls globals (FnDecl _ name paramDecls _ (stmts, tailExpr)) = do
  modify (\s -> s {csTemps = [], csReached = tempBase, csLowest = tempBase})
  endLabel <- freshLabel "fn_end"
  lift (mapM_ (\(p, _) -> checkNotGlobal p [globals]) paramDecls)
  -- 仮引数・戻り値の型は、配列の長さを解決済みのシグネチャ（buildFnSigs）から取る
  (paramTys, retTy) <- case Map.lookup name (dclSigs decls) of
    Just sig -> pure (fsParams sig, fsRet sig)
    Nothing -> failC ("undeclared function: " ++ name)
  let params = zip (map fst paramDecls) paramTys
      (assigned, paramEnv, paramCursor) = allocParams (dclStructs decls) params
      env0 = [paramEnv, globals]
      -- 配列・構造体を返す fn は、隠し引数（第1引数）の戻り先のアドレスを置く戻り先スロットを仮引数の領域の下に取る。
      -- 本体の間ずっと使うので、本体の変数はその下から置く（docs/step051.md 1.3）
      retSlot = if isAggregate retTy && name /= "main" then Just (paramCursor - 8) else Nothing
      -- main が返す String は、表示するまで置いておく領域に作る
      (retDest, bodyCursor) = case retSlot of
        Just slot -> (Just (DestIndirect slot 0), slot)
        Nothing
          | retTy == TOwnedStr -> (Just (DestLocal mainStr), mainStr)
          | otherwise -> (Nothing, paramCursor)
      mainStr = paramCursor - stackBytes (dclStructs decls) TOwnedStr
      -- 配列・構造体の仮引数は、渡された先頭アドレスを置く一時スロットをその下に1つずつ取る（docs/step050.md 1.3）
      aggregateSlots = Map.fromList (zip [n | (n, _, ty) <- assigned, isAggregate ty] [bodyCursor - 8, bodyCursor - 16 ..])
      -- 引数の位置はスロットの通し番号（戻り先のアドレスが第1引数。スライスは先頭ポインタと長さで2つ使う。配列・構造体は先頭アドレスの1つ）
      spillTargets =
        [(W64, slot) | Just slot <- [retSlot]]
          ++ concat [maybe [(storageWidth ty, o) | o <- slotOffsets ty off] (\slot -> [(W64, slot)]) (Map.lookup n aggregateSlots) | (n, off, ty) <- assigned]
      spillInstrs = zipWith (\i (w, off) -> StoreArg i w off) [0 ..] spillTargets
      -- すべての引数をスピルした後に、配列・構造体の仮引数を渡されたアドレスの先から仮引数の領域へ写す
      -- （写す命令列は引数レジスタを壊しうるため）
      copyInstrs =
        concat
          [ [Load W64 slot, LoadAddr off, IMemCopy (stackBytes (dclStructs decls) ty)]
          | (n, off, ty) <- assigned,
            Just slot <- [Map.lookup n aggregateSlots]
          ]
      ctx0 = Ctx decls env0 bodyCursor Nothing (Just (name, retTy, endLabel, retDest)) []
  (env1, cursor1, stmtInstrs) <- compileStmtsFrom ctx0 stmts
  lift (checkNoLocalRef decls name env1 tailExpr)
  -- 必ず抜ける本体の終わりには到達しないので、末尾の値は無くてよい（docs/step082.md）
  tailInstrs <-
    if retTy /= TUnit && isNeverBody (stmts, tailExpr)
      then pure []
      else do
        value <- withTemps ctx0 (compileReturnValue ctx0 {ctxEnv = env1, ctxCursor = cursor1} (concatMap (ownedVars ctx0) (take 1 env1)) retTy retDest tailExpr)
        (value ++) <$> dropScope ctx0 env1
  lowest <- gets csLowest
  let instrs = (if lowest < tempBase then placeTemps else id) (spillInstrs ++ copyInstrs ++ stmtInstrs ++ tailInstrs ++ [Label endLabel])
      frame = localBytes instrs
  when (frame > maxFrameSize) $
    failC ("stack frame too large: " ++ name ++ " needs " ++ show frame ++ " bytes (maximum is " ++ show maxFrameSize ++ ")")
  pure (name, retTy, instrs)

-- ローカル変数・仮引数・一時領域が占めるバイト数。
-- Load/Store/StoreArg/LoadAddr が保持する %rbp 相対オフセットの絶対値の最大が最低限必要な確保量になる
-- （領域は、先頭＝最も低いアドレスを LoadAddr か要素0の Store が必ず参照する）
localBytes :: [Instr] -> Int
localBytes instrs = maximum (0 : concatMap offsetOf instrs)
  where
    offsetOf (Load _ off) = [abs off]
    offsetOf (Store _ off) = [abs off]
    offsetOf (StoreArg _ _ off) = [abs off]
    offsetOf (LoadAddr off) = [abs off]
    offsetOf _ = []

-- スタックフレームのサイズ（localBytes を16バイト境界に切り上げる）。
-- 16バイトへの切り上げは、プロローグ直後を「操作スタックの深さ0＝16バイト境界」という既知の基準点
-- として使うために必要（式の途中でのユーザー関数呼び出し時のアライメント調整。codegen の genBody 参照）
frameSize :: [Instr] -> Int
frameSize instrs = (localBytes instrs + 15) `div` 16 * 16

-- fn から返す値（return の式・末尾式）を積む命令列。配列・構造体を返す fn では、戻り値を戻り先スロットが指す先
-- （呼び出し側が用意した戻り先）へ書き込み、戻り先のアドレスを積む（epilogue が %rax で返す。docs/step051.md 1.3）。
-- main の String も同じで、epilogue が表示してから解放する。movable は、返した直後に無くなる変数（compileAggregateMoving）
compileReturnValue :: Ctx -> [(Int, Type)] -> Type -> Maybe AggregateDest -> Expr -> CompileM [Instr]
compileReturnValue ctx movable retTy (Just dest) e = (++) <$> compileAggregateMoving movable ctx retTy dest e <*> aggregateDest ctx retTy dest
compileReturnValue ctx _ retTy _ e = compileExprTyped ctx retTy e

-- 関数から返す式（return式・末尾式）が、直接その関数のローカル変数（仮引数を含む）を指すポインタで
-- あればエラーとする（関数から戻るとスタックフレームが破棄され、ダングリングポインタになるため）。
-- 検出するのは `&x` と `&a[i]`（aがローカルの配列）を直接返す形（ブロックの末尾式を含む）のみの簡易検査で、中間変数を経由する
-- `let p = &x; p` などは検出しない。`&*p` や `&p[i]`（pがポインタ）は呼び出し元のデータを指すため許可する。
-- main の戻り値は main 自身のスタックフレーム上で表示してから終了するので、対象外とする。ただし &str は、
-- ローカルの String の中身を指していれば、解放してから表示することになるので対象とする（docs/step078.md 1.7）
checkNoLocalRef :: Decls -> String -> Env -> Expr -> Either String ()
checkNoLocalRef decls fnName env expr = do
  checkNoTempRef decls env expr
  case isLocalRef decls env expr of
    Just name | fnName /= "main" || (fsRet <$> Map.lookup "main" (dclSigs decls)) == Just TStr -> Left ("cannot return reference to local variable: " ++ name)
    _ -> Right ()

-- 変数に入れる・返す式が、一時値の String の中身を直接指していればエラーとする（文の終わりで無くなるため）。
-- 式の途中で使い切る `f().len()`・`g(f().as_str())` は対象でない（docs/step078.md 1.7）
checkNoTempRef :: Decls -> Env -> Expr -> Either String ()
checkNoTempRef decls env expr = case refTarget decls env expr of
  Just RefTemp -> Left "cannot keep reference to a temporary value"
  _ -> Right ()

-- static への代入（`P = e;` / `PS[i] = e;`）で、右辺が直接ローカル変数を指すポインタであればエラーとする
-- （static はプログラムの終了まで残るため、関数から戻るとダングリングポインタになる）。
-- checkNoLocalRef と同じ簡易検査で、中間変数を経由する形やポインタ経由の代入は検出しない。
-- main も対象とする（main では実害は無いが、例外を設けず規則を単純にする）
checkNoLocalStore :: Decls -> Env -> String -> Expr -> Either String ()
checkNoLocalStore decls env target expr = case lookupVar target env of
  Just (LStatic _, _) | Just _ <- isLocalRef decls env expr -> Left ("cannot store reference to local variable in static: " ++ target)
  -- 外側の変数に、先に解放される内側の String を指す値を入れる形（docs/step080.md 1.6）
  Just (LLocal _, _) | Just (RefLocal name ty depth) <- refTarget decls env expr, ownsHeap (dclStructs decls) ty, depth > scopeDepth target env -> Left (outlivesError name)
  _ -> Right ()

-- 添字・フィールドの基底を、配列・構造体である限りたどって行き着く変数（`a` / `a[i]` / `a[i].x` … の a）。
-- 途中にポインタ・スライスがあれば、その先は別の場所なので Nothing（docs/step052.md 1.7）。
-- ただし部分スライス `&a[1..]` は a を指すことが式から分かるので、その基底をたどる（docs/step061.md 1.6）
aggregateRoot :: Decls -> Env -> Expr -> Maybe String
aggregateRoot _ _ (Var name) = Just name
aggregateRoot decls env (AddrOf (SliceRange base _ _)) = aggregateRoot decls env base
aggregateRoot decls env e
  | Just base <- placeBase e, Right (Just ty) <- inferMaybeType decls env e, isAggregate ty = aggregateRoot decls env base
  | otherwise = Nothing

-- 添字・部分スライス・フィールドの参照の基底
placeBase :: Expr -> Maybe Expr
placeBase (Index base _) = Just base
placeBase (SliceRange base _ _) = Just base
placeBase (Field base _) = Just base
placeBase _ = Nothing

-- 場所の式が、一時値（アドレスを持たない配列・構造体の値。関数呼び出し・リテラル・ブロック・if）の一部か
-- （`f().x` / `f()[0]` / `f().a[i].x` など）。途中にポインタ・スライスがあれば、その先は一時値の一部ではない（docs/step057.md 1.4）
isTemporaryPart :: Decls -> Env -> Expr -> Bool
isTemporaryPart decls env place = case placeBase place of
  Just base
    | Right (Just ty) <- inferMaybeType decls env base,
      isAggregate ty ->
        not (isPlaceExpr base) || isTemporaryPart decls env base
  _ -> False

-- 一時値の一部のアドレスは取れない（一時領域を、それを使う式の後まで指し続けられないように。docs/step057.md 1.3）
checkNotTemporaryPart :: Decls -> Env -> Expr -> Either String ()
checkNotTemporaryPart decls env place =
  when (isTemporaryPart decls env place) $ Left "cannot take address of a temporary value"

-- 式が直接ローカル変数（仮引数を含む）を指すポインタ（`&x` / `&a[i]` / `&a[1..]` / `&s.x` / `&a[i].x` など。a・s はローカルの配列・構造体）であれば、その変数名を返す。
-- ブロック・if はその末尾式をたどる（ブロック内で宣言した変数もローカル変数として見る）
isLocalRef :: Decls -> Env -> Expr -> Maybe String
isLocalRef decls env e = case refTarget decls env e of
  Just (RefLocal name _ _) -> Just name
  _ -> Nothing

-- 式の値が直接指すもの：ローカル変数かその一部（変数名・指す先の型・変数のスコープの深さ scopeDepth）か、一時値の String。
-- String の中身を指す値では、指す先の型を String とする
data RefTarget = RefLocal String Type Int | RefTemp

-- 変数を宣言したスコープの深さ（外側ほど小さい）
scopeDepth :: String -> Env -> Int
scopeDepth name = length . dropWhile (Map.notMember name)

-- ブロックの値が、そのブロックの終わりで解放する String を直接指していればエラーとする（docs/step080.md 1.6）
checkNoBlockRef :: Decls -> Env -> Expr -> Either String ()
checkNoBlockRef decls env expr = case refTarget decls env expr of
  Just (RefLocal name ty depth) | ownsHeap (dclStructs decls) ty, depth == length env -> Left (outlivesError name)
  Just RefTemp -> Left "cannot keep reference to a temporary value"
  _ -> Right ()

outlivesError :: String -> String
outlivesError name = "cannot keep reference to local variable outside its block: " ++ name

refTarget :: Decls -> Env -> Expr -> Maybe RefTarget
refTarget decls env expr = case expr of
  AddrOf place -> case place of
    Var name | Just (LLocal _, ty) <- lookupVar name env -> Just (RefLocal name ty (scopeDepth name env))
    _ | Just base <- placeBase place -> firstJust (ofAggregate (fromMaybe pointee (vecOnPath place)) base) (ofView base)
    _ -> Nothing
  -- s.get(a..b).unwrap() は、受け手の Option の中の値と同じものを指す（docs/step086.md 1.7）
  MethodCall recv name args
    | isUnwrapMethod name ->
        if maybe False isOption (either (const Nothing) id (inferMaybeType decls env recv)) then listToMaybe (mapMaybe (refTarget decls env) (recv : args)) else Nothing
  -- v.get(i) は &v[i] と同じ場所を指す
  MethodCall recv "get" [idx] -> firstJust (refTarget decls env (AddrOf (Index recv idx))) (ofView (MethodCall recv "as_str" []))
  MethodCall {} -> ofView expr
  GetRange base start end -> firstJust (refTarget decls env (AddrOf (SliceRange base start end))) (ofView (MethodCall base "as_str" []))
  Block (stmts, tailExpr) ->
    either (const Nothing) (\env' -> refTarget decls env' tailExpr) (blockEnv decls env stmts)
  -- if は各分岐の本体をブロックと同じくたどる
  If branches maybeElse ->
    listToMaybe (mapMaybe (refTarget decls env . Block) (map snd branches ++ maybeToList maybeElse))
  Match scrutinee arms -> either (const Nothing) (refTarget decls env) (lowerMatch decls env scrutinee arms)
  -- Some(&x) は、&x と同じものを指す（docs/step085.md 1.5）
  PathCall "Option" "Some" [e] -> refTarget decls env e
  _ -> Nothing
  where
    firstJust a b = maybe b Just a
    -- expr がポインタ・スライスのときの、指す先の型
    pointee = case inferMaybeType decls env expr of
      Right (Just (TPtr t)) -> t
      Right (Just (TSlice t)) -> t
      Right (Just TStr) -> TOwnedStr
      _ -> TUnit
    -- ローカルの配列・構造体・String の一部（指す先の型は target）
    ofAggregate target e
      | Just name <- aggregateRoot decls env e,
        Just (LLocal _, ty) <- lookupVar name env,
        isAggregate ty =
          Just (RefLocal name target (scopeDepth name env))
      | otherwise = Nothing
    -- String の中身を指す値（s.as_str()・s.as_bytes()・s.as_ptr() と、その部分 s.as_str()[1..]・s.as_bytes()[1..]）
    ofView (MethodCall recv name _)
      | name `elem` ["as_str", "as_bytes", "as_ptr", "as_slice"] =
          case inferMaybeType decls env recv of
            Right (Just ty)
              | isHeapBuf ty ->
                  if isPlaceExpr recv && not (isTemporaryPart decls env recv) then ofAggregate ty recv else Just RefTemp
            Right (Just TStr) -> ofView recv
            Right (Just (TSlice _)) -> ofView recv
            _ -> Nothing
    ofView e@(AddrOf (SliceRange _ _ _)) = refTarget decls env e
    ofView _ = Nothing
    -- 場所の途中で通る Vec（要素はその領域にあるので、Vec と一緒に無くなる）
    vecOnPath place =
      placeBase place >>= \base -> case inferMaybeType decls env base of
        Right (Just ty@(TVec _)) -> Just ty
        _ -> vecOnPath base

-- ブロック内の宣言だけをたどった Env（型推論・ダングリングの検査用。場所はダミーのローカル変数とする）。
-- 文の検査は行わない（コンパイル時に compileStmtsFrom が行う）
blockEnv :: Decls -> Env -> [Stmt] -> Either String Env
blockEnv decls env0 = foldM declare (Map.empty : env0)
  where
    declare env (SLet name tyExpr _) = do
      ty <- resolveSizedType (dclStructs decls) (dclTypeNames decls) env tyExpr
      Right (insertVar name (LLocal 0, ty) env)
    declare env (SLetInferred name e) = do
      ty <- inferType decls env e
      Right (insertVar name (LLocal 0, ty) env)
    declare env _ = Right env

-- 確定した型どうしの単一化（等しくなければ型エラー）
unifyType :: Type -> Type -> Either String Type
unifyType t1 t2
  | t1 == t2 = Right t1
  | otherwise = Left ("type mismatch: " ++ typeName t1 ++ " and " ++ typeName t2)

-- 型推論の途中の型（docs/step049.md）。型推論（inferTyOf）の内部だけで使う。
--   ITKnown t   … 確定した型
--   ITIntLit    … 型の決まらない整数リテラル
--   ITArray e n … 要素の型の決まらない配列（[3, 4] など。要素の型が決まれば ITKnown (TArray t n) にする）
--   ITNever     … 発散型 !（必ず抜けて値を返さないブロック・if。どの型とも合う。docs/step082.md）
--   ITOption e  … 中の型の決まらない Option（Some(1)・None など。中の型が決まれば ITKnown (TOption t) にする。docs/step085.md 1.4）
--   ITVec e     … 要素の型の決まらない Vec（Vec::new()・Vec::from([1, 2]) など。docs/step087.md 1.2）
--   ITUnknown   … まったく分からない型（None の中の型・Vec::new() の要素の型。どの型とも合う）
data InferTy = ITKnown Type | ITIntLit | ITArray InferTy Int | ITNever | ITOption InferTy | ITVec InferTy | ITUnknown
  deriving (Show, Eq)

-- 未確定の部分に既定の型（整数リテラルは i64、発散型は ()）を当てはめる
defaultInferTy :: InferTy -> Type
defaultInferTy (ITKnown t) = t
defaultInferTy ITIntLit = TyInt Signed W64
defaultInferTy (ITArray e n) = TArray (defaultInferTy e) n
defaultInferTy ITNever = TUnit
defaultInferTy (ITOption e) = TOption (defaultInferTy e)
defaultInferTy (ITVec e) = TVec (defaultInferTy e)
defaultInferTy ITUnknown = unknownTy

-- 分からない型の、エラーメッセージ用の仮の型（`Option<_>` と表示する。名前 _ の構造体は定義できない）
unknownTy :: Type
unknownTy = TStruct "_"

-- 推論の途中の型を Maybe Type へ変換する（整数リテラルは Nothing、それ以外は既定の型を当てはめる）
inferTyToMaybe :: InferTy -> Maybe Type
inferTyToMaybe ITIntLit = Nothing
inferTyToMaybe t = Just (defaultInferTy t)

-- 推論の途中の型を、確定した型 ty とみなせるか（未確定の部分は整数型ならどれにでも合う）
fitsType :: Type -> InferTy -> Bool
fitsType ty (ITKnown t) = ty == t
fitsType ty ITIntLit = isIntType ty
fitsType (TArray ty n) (ITArray e m) = n == m && fitsType ty e
fitsType _ (ITArray _ _) = False
fitsType _ ITNever = True
fitsType (TOption ty) (ITOption e) = fitsType ty e
fitsType _ (ITOption _) = False
fitsType (TVec ty) (ITVec e) = fitsType ty e
fitsType _ (ITVec _) = False
fitsType _ ITUnknown = True

-- 推論の途中の型の単一化。発散型は何と合わせても相手の型になり、整数リテラルは他方に合わせ（整数型かどうかの検査は命令列を作るときに行う）、
-- 要素の型の決まらない配列は、長さが等しい配列と要素どうしを単一化する。
-- 合わなければ、未確定の部分を既定の型で表示して型エラーにする（従来のメッセージと同じ）
unifyInferTy :: InferTy -> InferTy -> Either String InferTy
unifyInferTy t1 t2 = case (t1, t2) of
  (ITNever, _) -> Right t2
  (_, ITNever) -> Right t1
  (ITUnknown, _) -> Right t2
  (_, ITUnknown) -> Right t1
  (ITIntLit, _) -> Right t2
  (_, ITIntLit) -> Right t1
  (ITKnown a, ITKnown b) -> ITKnown <$> unifyType a b
  (ITArray e1 n1, ITArray e2 n2) | n1 == n2 -> elems n1 e1 e2
  (ITArray e n1, ITKnown (TArray elemTy n2)) | n1 == n2 -> elems n1 e (ITKnown elemTy)
  (ITKnown (TArray elemTy n1), ITArray e n2) | n1 == n2 -> elems n1 (ITKnown elemTy) e
  (ITOption e1, ITOption e2) -> inner optionInferTy e1 e2
  (ITOption e, ITKnown (TOption t)) -> inner optionInferTy e (ITKnown t)
  (ITKnown (TOption t), ITOption e) -> inner optionInferTy (ITKnown t) e
  (ITVec e1, ITVec e2) -> inner vecInferTy e1 e2
  (ITVec e, ITKnown (TVec t)) -> inner vecInferTy e (ITKnown t)
  (ITKnown (TVec t), ITVec e) -> inner vecInferTy (ITKnown t) e
  _ -> mismatch
  where
    -- 要素どうしが合わなければ、配列全体の型エラーにする
    elems n e1 e2 = either (const mismatch) (Right . arrayInferTy n) (unifyInferTy e1 e2)
    inner wrap e1 e2 = either (const mismatch) (Right . wrap) (unifyInferTy e1 e2)
    mismatch = Left ("type mismatch: " ++ typeName (defaultInferTy t1) ++ " and " ++ typeName (defaultInferTy t2))

-- 長さ n の配列の推論の途中の型（要素の型が決まれば確定した配列、決まらなければ要素の型の決まらない配列）
arrayInferTy :: Int -> InferTy -> InferTy
arrayInferTy n (ITKnown elemTy) = ITKnown (TArray elemTy n)
arrayInferTy n elemTy = ITArray elemTy n

-- 中の型の推論から、Option の推論の途中の型を作る
optionInferTy :: InferTy -> InferTy
optionInferTy (ITKnown t) = ITKnown (TOption t)
optionInferTy t = ITOption t

-- 要素の型の推論から、Vec の推論の途中の型を作る
vecInferTy :: InferTy -> InferTy
vecInferTy (ITKnown t) = ITKnown (TVec t)
vecInferTy t = ITVec t

-- 式中の変数参照・関数呼び出しから型を推論する（整数リテラルのみの部分木は Nothing = 未確定のまま単一化する）。
-- bool リテラルは曖昧さがないため常に Just TBool。要素の型の決まらない配列は既定の型（[i64; N]）にする
inferMaybeType :: Decls -> Env -> Expr -> Either String (Maybe Type)
inferMaybeType decls env expr = inferTyToMaybe <$> inferTyOf decls env expr

-- 式の型を、未確定の部分（整数リテラル・要素の型の決まらない配列）を残したまま推論する
inferTyOf :: Decls -> Env -> Expr -> Either String InferTy
inferTyOf decls env expr = go expr
  where
    go (Lit _) = Right ITIntLit
    -- サフィックス付きリテラルは Var と同様、常に確定した型を持つ（expectedとは無関係）
    go (LitTyped _ ty) = Right (ITKnown ty)
    go (BoolLit _) = Right (ITKnown TBool)
    go (CharLit _) = Right (ITKnown TChar)
    go (StrLit _) = Right (ITKnown TStr)
    go (ByteStrLit bytes) = Right (ITKnown (byteStrType bytes))
    go UnitLit = Right (ITKnown TUnit)
    go (Var name) =
      maybe (Left ("undeclared variable: " ++ name)) (Right . ITKnown . snd) (lookupVar name env)
    go (PathVar "Option" variant) = ITOption ITUnknown <$ variantValue decls env Nothing "Option" variant []
    go (PathVar enumName variant) = (\(_, ty, _) -> ITKnown ty) <$> variantValue decls env Nothing enumName variant []
    go (Neg e) = go e
    go (Not e) = do
      t <- go e
      case t of
        ITIntLit -> Right t
        ITKnown ty | ty == TBool || isIntType ty -> Right t
        _ -> Left ("cannot apply ! to a value of type " ++ typeName (defaultInferTy t))
    go (And _ _) = Right (ITKnown TBool)
    go (Or _ _) = Right (ITKnown TBool)
    go (Add a b) = do
      ta <- go a
      tb <- go b
      if isStrOperand ta || isStrOperand tb then addStrTy ta tb else unifyInferTy ta tb
    go (Sub a b) = combine a b
    go (Mul a b) = combine a b
    go (Div a b) = combine a b
    go (Rem a b) = combine a b
    go (BitAnd a b) = bitwise "&" a b
    go (BitOr a b) = bitwise "|" a b
    go (BitXor a b) = bitwise "^" a b
    -- シフトの型は左辺の型（シフト量の型は問わない。検査は compileShift が行う）
    go (Shl a _) = go a
    go (Shr a _) = go a
    -- 比較は被演算子同士の型を単一化するが、ノード自体の型は常に TBool
    -- （算術演算と異なり、被演算子の型と結果の型が一致しない）
    -- 配列リテラルとの比較では、リテラルの要素の型を他方に合わせるため operandType で検査する
    go (Eq a b) = operandType decls env a b >> Right (ITKnown TBool)
    go (Neq a b) = operandType decls env a b >> Right (ITKnown TBool)
    go (Lt a b) = operandType decls env a b >> Right (ITKnown TBool)
    go (Le a b) = operandType decls env a b >> Right (ITKnown TBool)
    go (Gt a b) = operandType decls env a b >> Right (ITKnown TBool)
    go (Ge a b) = operandType decls env a b >> Right (ITKnown TBool)
    -- キャスト（as i64/as i32）の結果型は被演算子によらず常に確定する（BoolLit と同様、部分木を辿る必要はない）
    go (Cast _ ty) = Right (ITKnown ty)
    -- 配列リテラルの型は要素の型を単一化したものを要素型とする配列。
    -- 要素の型が決まらなければ（全要素が無型リテラル）、要素の型の決まらない配列のまま他と単一化する
    go (ArrayLit es) = do
      elemTy <- foldM (\acc e -> go e >>= unifyInferTy acc) ITIntLit es
      Right (arrayInferTy (length es) elemTy)
    go (ArrayRepeat e lenExpr) = do
      elemTy <- go e
      n <- evalArrayLen env lenExpr
      Right (arrayInferTy n elemTy)
    -- a[i] の型は配列の要素型（p[i] のように配列へのポインタも自動デリファレンスする）
    go (Index base _) = do
      t <- go base
      case t of
        ITKnown (TArray elemTy _) -> Right (ITKnown elemTy)
        ITKnown (TPtr (TArray elemTy _)) -> Right (ITKnown elemTy)
        ITKnown (TSlice elemTy) -> Right (ITKnown elemTy)
        ITKnown (TPtr (TSlice elemTy)) -> Right (ITKnown elemTy)
        ITKnown (TVec elemTy) -> Right (ITKnown elemTy)
        ITKnown (TPtr (TVec elemTy)) -> Right (ITKnown elemTy)
        ITArray elemTy _ -> Right elemTy
        ITVec elemTy -> Right elemTy
        ITKnown other -> Left ("cannot index into a value of type " ++ typeName other)
        ITIntLit -> Left "cannot index into a value of type integer literal"
        _ -> Left ("cannot index into a value of type " ++ typeName (defaultInferTy t))
    -- s.x の型はフィールドの型（p.x のように構造体へのポインタも自動デリファレンスする）
    go (Field base field) = do
      t <- go base
      (_, ty) <- fieldOfType decls (inferTyToMaybe t) field
      Right (ITKnown ty)
    -- 構造体リテラルの型は書かれた名前で決まる（フィールドの検査は命令列を作るときに行う）
    go (StructLit name _) = ITKnown . TStruct <$> structLitKey decls name
    -- String::new()・String::from(e) の型は String（実引数の型は命令列を作るときに検査する）
    go (PathCall "Option" variant args) = do
      _ <- pathCallType decls env "Option" variant args
      optionInferTy <$> foldM (\_ arg -> go arg) ITUnknown args
    go (PathCall "Vec" "new" []) = Right (ITVec ITUnknown)
    go (PathCall "Vec" "from" [arg]) = do
      t <- go arg
      case t of
        ITArray elemTy _ -> Right (ITVec elemTy)
        ITKnown ty | not (isVecRecv ty), Just elemTy <- sliceElemType ty -> Right (ITKnown (TVec elemTy))
        _ -> Left ("type mismatch: expected array or slice, found " ++ maybe "integer literal" typeName (inferTyToMaybe t))
    go (PathCall "Vec" name args) = Left $ case lookup name [("new", 0), ("from", 1)] of
      Just arity -> wrongArity ("Vec::" ++ name) arity args
      Nothing -> "no function named " ++ name ++ " for type Vec"
    go (PathCall tyName name args) = ITKnown <$> pathCallType decls env tyName name args
    -- &a[1..3] の型は &[T]（配列でもスライスでも。&[T; N] にはならない）、&str なら &str
    go (AddrOf e@(SliceRange base _ _)) = do
      checkNotTemporaryPart decls env e
      ITKnown <$> (go base >>= slicedType)
    -- & の無い a[1..3] は大きさの決まらない [T] 型で、値にも場所にもできない
    go (SliceRange base _ _) = sliceNeedsRef decls env base
    -- &lvalue の型は lvalue 自身の型を TPtr で包んだもの（placeType に委譲する）
    go (AddrOf e) = do
      checkNotTemporaryPart decls env e
      pointeeTy <- placeType decls env e
      Right (ITKnown (TPtr pointeeTy))
    -- e.len() の型は usize（受け手の型の検査は methodRecvType に委譲する）
    go (MethodCall recv name args) = do
      t <- go recv
      recvTy <- methodValueRecvType (inferTyToMaybe t) name args
      checkInferred recvTy
      Right (ITKnown (methodResultType name recvTy))
    go (GetRange base _ _) = do
      t <- go base
      case slicedType t of
        Right ty -> do
          -- 一時値の配列の中は指せない。String・Vec の一時値は、文の終わりまで残るので使える
          unless (maybe False isHeapBuf (inferTyToMaybe t)) $ checkNotTemporaryPart decls env (SliceRange base Nothing Nothing)
          ITKnown (TOption ty) <$ checkInferred ty
        _ -> Left ("no method named get for type " ++ maybe "integer literal" typeName (inferTyToMaybe t))
    go (Typed _ ty) = Right (ITKnown ty)
    go UnwrapFailed = Right ITNever
    --  *ptr の型は ptr 自身の型からポインタを一枚剥がしたもの
    go (Deref e) = do
      t <- go e
      case t of
        ITKnown (TPtr inner) -> Right (ITKnown inner)
        ITIntLit -> Left "type mismatch: cannot dereference an untyped literal"
        other -> Left ("type mismatch: expected pointer, found " ++ typeName (defaultInferTy other))
    -- 呼び出しの型は常にシグネチャの戻り値型で確定する（算術演算と異なり、引数の型を
    -- 単一化する必要はない。各引数の型検査はcompileExprTyped側で行う）
    go (Call "main" _) = Left "cannot call main"
    go (Call name args) =
      case Map.lookup name (dclSigs decls) of
        Nothing -> Left ("undeclared function: " ++ name)
        Just (FnSig paramTys retTy _ _)
          | length paramTys /= length args ->
              Left
                ( "wrong number of arguments for "
                    ++ name
                    ++ ": expected "
                    ++ show (length paramTys)
                    ++ ", found "
                    ++ show (length args)
                )
          | otherwise -> Right (ITKnown retTy)
    -- ブロックの型は末尾式の型（ブロック内の宣言を加えた Env で推論する）。必ず抜けて末尾の値が無ければ発散型
    go (Block body) = bodyType body
    -- if の型は各分岐の本体の型を単一化したもの（else が無ければ else { () } とみなす）
    go (If branches maybeElse) = do
      tys <- mapM bodyType (map snd branches ++ [maybe ([], UnitLit) id maybeElse])
      foldM unifyInferTy ITNever tys
    go (Match scrutinee arms) = lowerMatch decls env scrutinee arms >>= go
    -- while の値は常に ()
    go (While _ _) = Right (ITKnown TUnit)
    go (For {}) = Right (ITKnown TUnit)
    bodyType body@(stmts, tailExpr) = do
      env' <- blockEnv decls env stmts
      if isNeverBody body then Right ITNever else inferTyOf decls env' tailExpr
    combine a b = do
      ta <- go a
      tb <- go b
      unifyInferTy ta tb
    -- ビット演算は、論理演算との取り違えを防ぐため bool に使えない（docs/step065.md 1.2）
    bitwise op a b = do
      t <- combine a b
      when (t == ITKnown TBool) $
        Left ("cannot apply " ++ op ++ " to a value of type bool" ++ " (use " ++ (if op == "^" then "!=" else op ++ op) ++ ")")
      Right t

-- 連結の被演算子になる文字列の型か（docs/step079.md 1.3）
isStrOperand :: InferTy -> Bool
isStrOperand t = t `elem` map ITKnown [TOwnedStr, TPtr TOwnedStr, TStr]

-- 少なくとも一方が文字列である + の型。両辺とも文字列でなければならない
addStrTy :: InferTy -> InferTy -> Either String InferTy
addStrTy ta tb
  | not (isStrOperand tb) = Left ("cannot add " ++ typeName (defaultInferTy tb) ++ " to String" ++ (if tb == ITKnown TChar then " (use push)" else ""))
  | not (isStrOperand ta) = Left ("cannot add String to " ++ typeName (defaultInferTy ta))
  | otherwise = Right (ITKnown TOwnedStr)

-- l + r が文字列の連結か。文字列とそれ以外の + はエラーにする（型を推論できなければ False とし、従来の検査に任せる）
isStrConcat :: Ctx -> Expr -> Expr -> Either String Bool
isStrConcat ctx l r = case (,) <$> infer l <*> infer r of
  Right (tl, tr) | isStrOperand tl || isStrOperand tr -> True <$ addStrTy tl tr
  _ -> Right False
  where
    infer = inferTyOf (ctxDecls ctx) (ctxEnv ctx)

-- 基底の型から部分スライスの型を決める。作れるのは配列・スライス・&str と、それらへのポインタ
slicedType :: InferTy -> Either String Type
slicedType t = case t of
  ITKnown (TPtr ty) -> maybe (cannotSlice (TPtr ty)) Right (sliceOf ty)
  ITKnown ty -> maybe (cannotSlice ty) Right (sliceOf ty)
  ITArray elemTy _ -> Right (TSlice (defaultInferTy elemTy))
  ITVec elemTy -> Right (TSlice (defaultInferTy elemTy))
  ITIntLit -> Left "cannot slice a value of type integer literal"
  _ -> cannotSlice (defaultInferTy t)
  where
    sliceOf (TArray elemTy _) = Just (TSlice elemTy)
    sliceOf (TSlice elemTy) = Just (TSlice elemTy)
    sliceOf TStr = Just TStr
    sliceOf TOwnedStr = Just TStr
    sliceOf (TVec elemTy) = Just (TSlice elemTy)
    sliceOf _ = Nothing
    cannotSlice ty = Left ("cannot slice a value of type " ++ typeName ty)

-- & の無い base[1..3] のエラー（型注釈の [T]・str と同じメッセージ）
sliceNeedsRef :: Decls -> Env -> Expr -> Either String a
sliceNeedsRef decls env base = do
  ty <- inferTyOf decls env base >>= slicedType
  Left $ case ty of
    TStr -> "str type must be used behind a reference: &str"
    _ -> "slice type must be used behind a reference: &[T]"

-- 構造体リテラルに書かれた名前を、解決済みの型で使う名前にする
structLitKey :: Decls -> String -> Either String String
structLitKey decls name = case Map.lookup name (dclTypeNames decls) of
  Just (TStruct key) -> Right key
  Just ty -> Left ("expected struct, found " ++ typeKind ty ++ ": " ++ name)
  Nothing -> Left ("undeclared struct: " ++ name)

-- 構造体の定義を引く（name は解決済みの型の名前）
lookupStruct :: Decls -> String -> Either String StructDef
lookupStruct decls name = maybe (Left ("undeclared struct: " ++ name)) Right (Map.lookup name (dclStructs decls))

-- 型 ty の値（構造体か、構造体へのポインタ）のフィールドの (オフセット, 型)
fieldOfType :: Decls -> Maybe Type -> String -> Either String (Int, Type)
fieldOfType decls mty field = case mty of
  Just (TStruct name) -> find name
  Just (TPtr (TStruct name)) -> find name
  -- enum のフィールドは match の置き換え（lowerMatch）だけが使う。ソースに書いた名前は見つからない
  Just (TDataEnum name _) -> find name
  Just (TPtr (TDataEnum name _)) -> find name
  Just ty@(TOption _) | Just place <- lookup field (optionFields ty) -> Right place
  Just (TPtr ty@(TOption _)) | Just place <- lookup field (optionFields ty) -> Right place
  Just ty -> Left ("no field named " ++ field ++ " for type " ++ typeName ty)
  Nothing -> Left ("no field named " ++ field ++ " for type integer literal")
  where
    optionFields ty = (tagField, (0, tagType)) : [(valueField v i, place) | (v, places) <- memoryVariants (dclStructs decls) ty, (i, place) <- zip [0 ..] places]
    find name = do
      def <- lookupStruct decls name
      when (field `elem` sdPrivate def) $ Left ("field " ++ field ++ " of struct " ++ name ++ " is private")
      case [(off, ty) | (f, off, ty) <- sdFields def, f == field] of
        (hit : _) -> Right hit
        [] -> Left ("no field named " ++ field ++ " in " ++ name)

-- メソッド呼び出しの受け手の型を検査して返す。受け付けるのは配列・配列へのポインタ・スライス・&str の len() と、
-- &str のメソッド（strMethodArity）だけ
methodRecvType :: Maybe Type -> String -> [Expr] -> Either String Type
-- &&[T]・&&str は1段だけ自動で参照外しする
methodRecvType (Just ty) name args
  | Just vecTy <- vecOf ty, Just arity <- vecMethodArity name = if length args == arity then Right vecTy else Left (wrongArity name arity args)
  | name == "get", not (isVecRecv ty), isJust (sliceElemType ty) = if length args == 1 then Right ty else Left (wrongArity name 1 args)
  where
    vecOf (TPtr t@(TVec _)) = Just t
    vecOf t@(TVec _) = Just t
    vecOf _ = Nothing
methodRecvType (Just ty@(TPtr inner)) name args
  | isSlotsPtr ty, name == "len" || (inner == TStr && isJust (strMethodArity name)) = methodRecvType (Just inner) name args
-- String・&String は、&str のメソッドを &str として受ける。as_str() は String だけ、to_string() は &str だけ（docs/step078.md 1.4）
methodRecvType (Just ty) "as_str" args
  | isStringRecv ty = if null args then Right TStr else Left (wrongArity "as_str" 0 args)
-- push_str()・push()・pop() は String・&String だけ（docs/step079.md・step086.md 1.5）
methodRecvType (Just ty) name args
  | isStringRecv ty, Just arity <- stringModifyArity name = if length args == arity then Right ty else Left (wrongArity name arity args)
-- Option のメソッド。&Option<T> は1段だけ自動で参照外しする（docs/step086.md 1.2）
methodRecvType (Just ty) name args
  | Just arity <- optionMethodArity name, optTy <- pointeeOf ty, isOption optTy = if length args == arity then Right optTy else Left (wrongArity name arity args)
  where
    pointeeOf (TPtr t) = t
    pointeeOf t = t
-- 範囲を渡した s.get(a..b) は GetRange になるので、ここへは来ない
methodRecvType (Just ty) "get" _
  | ty == TStr || ty == TPtr TStr || isStringRecv ty = Left "get expects a range: s.get(a..b)"
methodRecvType (Just ty) name args
  | isStringRecv ty, name == "len" || isJust (strMethodArity name), name /= "to_string" = methodRecvType (Just TStr) name args
methodRecvType (Just ty) "len" []
  | isLenType ty = Right ty
methodRecvType (Just ty) "len" args
  | isLenType ty = Left (wrongArity "len" 0 args)
methodRecvType (Just TStr) name args
  | Just arity <- strMethodArity name =
      if length args == arity
        then Right TStr
        else Left (wrongArity name arity args)
methodRecvType (Just ty) name _ = Left ("no method named " ++ name ++ " for type " ++ typeName ty)
methodRecvType Nothing name _ = Left ("no method named " ++ name ++ " for type integer literal")

-- 実引数の個数のエラー
wrongArity :: String -> Int -> [Expr] -> String
wrongArity name arity args = "wrong number of arguments for " ++ name ++ ": expected " ++ show arity ++ ", found " ++ show (length args)

-- String・&String か（メソッドの受け手・部分文字列の基底として、中身を &str として読む）
isStringRecv :: Type -> Bool
isStringRecv ty = ty == TOwnedStr || ty == TPtr TOwnedStr

-- Vec<T>・&Vec<T> か
isVecRecv :: Type -> Bool
isVecRecv (TVec _) = True
isVecRecv (TPtr (TVec _)) = True
isVecRecv _ = False

-- ヒープの領域を1つ持つ型（String・Vec）か。先頭の2つの値（アドレスと長さ）が、中身を指す &str・スライスと同じ表現になる
isHeapBuf :: Type -> Bool
isHeapBuf ty = ty == TOwnedStr || (case ty of TVec _ -> True; _ -> False)

-- 添字を書ける型（配列・スライス・Vec と、それらへのポインタ）の要素の型
sliceElemType :: Type -> Maybe Type
sliceElemType (TPtr t) = direct t
  where
    direct (TPtr _) = Nothing
    direct t' = sliceElemType t'
sliceElemType (TArray t _) = Just t
sliceElemType (TSlice t) = Just t
sliceElemType (TVec t) = Just t
sliceElemType _ = Nothing

-- Vec のメソッドの引数の個数（docs/step087.md 1.4）。$shrink（長さを1減らす）・$end（末尾の要素の次を指すポインタ）・

-- $take（末尾の要素の次にある、もう Vec のものでない値。複製せずに取り出す）は、-- pop() の置き換え（lowerMethod）が使う内部のメソッド

vecMethodArity :: String -> Maybe Int
vecMethodArity name = lookup name [("len", 0), ("as_slice", 0), ("push", 1), ("pop", 0), ("get", 1), ("$shrink", 0), ("$end", 0), ("$take", 0)]

-- String の末尾を書き換えるメソッドの引数の個数。$pop は pop() の置き換え（lowerMethod）が使う内部のメソッドで、
-- 取り除いた文字を返す（空なら文字にならない値 0xffffffff）
stringModifyArity :: String -> Maybe Int
stringModifyArity name = lookup name [("push_str", 1), ("push", 1), ("pop", 0), ("$pop", 0)]

isModifyMethod :: String -> Bool
isModifyMethod = isJust . stringModifyArity

-- Option のメソッドの引数の個数（docs/step086.md 1.1）
optionMethodArity :: String -> Maybe Int
optionMethodArity name = lookup name [("is_some", 0), ("is_none", 0), ("unwrap", 0), ("unwrap_or", 1)]

isUnwrapMethod :: String -> Bool
isUnwrapMethod name = name `elem` ["unwrap", "unwrap_or"]

isOption :: Type -> Bool
isOption (TOption _) = True
isOption _ = False

-- ほかの式へ置き換えるメソッドか（lowerMethod）
isLoweredMethod :: String -> Bool
isLoweredMethod name = name `elem` ["pop", "find", "get"] || isJust (optionMethodArity name)

-- lowerMethod の作る隠し変数か（$match は、ソースに書いた match の対象なので除く）
isMethodVar :: String -> Bool
isMethodVar name = take 1 name == "$" && name /= "$match"

-- `型名::名前(実引数)` の型（型に属する関数の戻り値か、値を持つ列挙子。名前と実引数の個数を検査する）
pathCallType :: Decls -> Env -> String -> String -> [Expr] -> Either String Type
pathCallType _ _ "String" name args = case lookup name [("new", 0), ("from", 1)] of
  Just arity
    | length args == arity -> Right TOwnedStr
    | otherwise -> Left (wrongArity ("String::" ++ name) arity args)
  Nothing -> Left ("no function named " ++ name ++ " for type String")
pathCallType decls env tyName name args
  | tyName == "Option" || isJust (Map.lookup tyName (dclTypeNames decls) >>= enumVariants) = do
      (_, valueTy, _) <- variantValue decls env Nothing tyName name args
      when (null args) $ Left (emptyParens (variantLabel tyName name))
      Right valueTy
  | otherwise = Left ("no associated function: " ++ tyName ++ "::" ++ name)

-- &str だけが持つメソッドの引数の個数
strMethodArity :: String -> Maybe Int
strMethodArity "as_ptr" = Just 0
strMethodArity "as_bytes" = Just 0
strMethodArity "is_char_boundary" = Just 1
strMethodArity "chars" = Just 0
strMethodArity "to_string" = Just 0
strMethodArity "find" = Just 1
-- find() の置き換え（lowerMethod）が使う内部のメソッド。見つけた位置（無ければ usize の最大値）を返す
strMethodArity "$find" = Just 1
strMethodArity _ = Nothing

-- 値として使うメソッド呼び出しの受け手の検査。chars() は値にならず、for の in の直後（charSteps）だけで使える
methodValueRecvType :: Maybe Type -> String -> [Expr] -> Either String Type
methodValueRecvType mty name args = do
  recvTy <- methodRecvType mty name args
  when (name == "chars") $ Left "chars() can only be used in a for loop: for c in s.chars()"
  Right recvTy

-- メソッドの戻り値の型（len() は usize、as_ptr() は先頭のバイトへのポインタ &u8、as_bytes() は &[u8]）
methodResultType :: String -> Type -> Type
methodResultType "get" ty | Just t <- sliceElemType ty = TOption (TPtr t)
methodResultType name (TVec t) = case name of
  "as_slice" -> TSlice t
  "pop" -> TOption t
  "$end" -> TPtr t
  "$take" -> t
  "len" -> TUsize
  _ -> TUnit
methodResultType "as_ptr" _ = TPtr (TyInt Unsigned W8)
methodResultType "as_bytes" _ = TSlice (TyInt Unsigned W8)
methodResultType "is_char_boundary" _ = TBool
methodResultType "as_str" _ = TStr
methodResultType "to_string" _ = TOwnedStr
methodResultType "pop" _ = TOption TChar
methodResultType "$pop" _ = TChar
methodResultType "find" _ = TOption TUsize
methodResultType name (TOption ty) = if isUnwrapMethod name then ty else TBool
methodResultType name _ | isModifyMethod name = TUnit
methodResultType _ _ = TUsize

-- len() を持つ型
isLenType :: Type -> Bool
isLenType (TArray _ _) = True
isLenType (TPtr (TArray _ _)) = True
isLenType (TSlice _) = True
isLenType TStr = True
isLenType _ = False

-- 最後まで未確定なら i64 をデフォルトとする。
inferType :: Decls -> Env -> Expr -> Either String Type
inferType decls env expr = do
  ty <- defaultInferTy <$> inferTyOf decls env expr
  ty <$ checkInferred ty

-- 中の型の決まらない None が残っていればエラーとする
checkInferred :: Type -> Either String ()
checkInferred ty = case ty of
  TVec t | t == unknownTy -> Left "cannot infer element type of Vec (add a type annotation)"
  TVec t -> checkInferred t
  TOption t -> checkInferred t
  TArray t _ -> checkInferred t
  TSlice t | t == unknownTy -> checkInferred (TVec t)
  TSlice t -> checkInferred t
  TPtr t -> checkInferred t
  _ -> when (ty == unknownTy) $ Left "cannot infer type of None (add a type annotation)"

-- 比較演算の被演算子同士の共通の型を決定する（外側の expected とは独立に推論する）。
-- 片方が配列リテラルなら、リテラルの要素の型は他方の型に合わせる（無型の配列リテラルを [i64; N] と推論しないため）。
-- 両方が配列リテラルなら要素の型を単一化し、長さは左辺のものとする（右辺の長さは格納するときに検査する）
operandType :: Decls -> Env -> Expr -> Expr -> Either String Type
operandType decls env a b = case (isArrayLiteral a, isArrayLiteral b) of
  (True, False) -> do
    tb <- inferType decls env b
    case tb of
      TArray _ _ -> Right tb
      _ -> inferType decls env a >>= \ta -> mismatch ta tb
  (False, True) -> do
    ta <- inferType decls env a
    case ta of
      TArray _ _ -> Right ta
      _ -> inferType decls env b >>= \tb -> mismatch ta tb
  (True, True) -> do
    ea <- literalElemType a
    eb <- literalElemType b
    elemTy <- unifyInferTy ea eb
    n <- literalLen a
    Right (TArray (defaultInferTy elemTy) n)
  -- ブロック・if の中の配列リテラルも他方に合わせる（要素の型の決まらない配列のまま単一化する。docs/step049.md 1.3）
  (False, False) -> do
    ta <- inferTyOf decls env a
    tb <- inferTyOf decls env b
    case (ta, tb) of
      -- 片方がスライスなら、他方の配列へのポインタをスライスへ変換して比べる（変換は compileExprTyped の入口で行う。docs/step077.md 1.4）
      (ITKnown sliceTy@(TSlice elemTy), ITKnown (TPtr (TArray elemTy' _))) | elemTy == elemTy' -> Right sliceTy
      (ITKnown (TPtr (TArray elemTy' _)), ITKnown sliceTy@(TSlice elemTy)) | elemTy == elemTy' -> Right sliceTy
      -- String は &str として比べる。&String は、他方が &str のときだけ変換する（docs/step078.md 1.5）
      (ITKnown a', ITKnown b') | (a', b') `elem` [(TOwnedStr, TOwnedStr), (TOwnedStr, TStr), (TStr, TOwnedStr), (TPtr TOwnedStr, TStr), (TStr, TPtr TOwnedStr)] -> Right TStr
      _ -> defaultInferTy <$> unifyInferTy ta tb
  where
    mismatch ta tb = Left ("type mismatch: " ++ typeName ta ++ " and " ++ typeName tb)
    -- 配列リテラルの要素の型（要素が無型リテラルだけなら ITIntLit）
    literalElemType (ArrayLit es) = foldM (\acc e -> inferTyOf decls env e >>= unifyInferTy acc) ITIntLit es
    literalElemType (ArrayRepeat e _) = inferTyOf decls env e
    literalElemType _ = Right ITIntLit
    literalLen (ArrayLit es) = Right (length es)
    literalLen (ArrayRepeat _ lenExpr) = evalArrayLen env lenExpr
    literalLen _ = Right 0

-- 配列リテラル（[e, ...] / [e; N]）か
isArrayLiteral :: Expr -> Bool
isArrayLiteral (ArrayLit _) = True
isArrayLiteral (ArrayRepeat _ _) = True
isArrayLiteral _ = False

-- lvalue（&の対象・代入の左辺になれる式）の参照先の型を返す（addressOf の型だけを求める版。型推論で使う）。
-- 添字の範囲など、命令列を作るときの検査は addressOf 側で行う
placeType :: Decls -> Env -> Expr -> Either String Type
placeType _ env (Var name) =
  case lookupVar name env of
    Nothing -> Left ("undeclared variable: " ++ name)
    Just (LConst _, _) -> Left ("cannot take address of constant: " ++ name)
    Just (_, ty) -> Right ty
placeType decls env e@(Index _ _) =
  inferMaybeType decls env e >>= maybe (Left "cannot index into a value of type integer literal") Right
placeType decls env e@(Field _ _) =
  inferMaybeType decls env e >>= maybe (Left "type mismatch: expected struct, found integer literal") Right
placeType decls env (Deref e) = do
  t <- derefTarget decls env e
  case t of
    TPtr inner -> Right inner
    other -> Left ("type mismatch: expected pointer, found " ++ typeName other)
placeType decls env (SliceRange base _ _) = sliceNeedsRef decls env base
placeType _ _ e = Left ("invalid operand for &: not an lvalue: " ++ show e)

-- `*e` の場所式で、e の（確定した）型を求める
derefTarget :: Decls -> Env -> Expr -> Either String Type
derefTarget decls env e =
  inferMaybeType decls env e
    >>= maybe (Left "type mismatch: cannot take address of a dereferenced untyped literal") Right

-- 場所の式（&の対象・代入の左辺・読み出し元）の (参照先の型, 実効アドレスを積む命令列, 後に使う cursor) を返す。
-- 認めるのは変数参照（配列を含む）、ポインタのデリファレンス（&*p は p 自身の値が既にアドレスそのものなので
-- LoadAddr/LoadInd を使わず p を普通にコンパイルするだけでよい）、配列要素、フィールドの4種のみ。
-- それ以外（リテラル・算術式・関数呼び出し・&式自身 等）は意味論エラーとする。
-- 要素・フィールドの基底は一時値（関数呼び出し・リテラルなど）でもよく、cursor の下の一時領域へ作る。そのアドレスを
-- 使っている間は、後の式を返した cursor でコンパイルして一時領域を壊さないようにする（docs/step057.md 1.2）。
-- hint は参照先の期待型で、型の決まらない配列リテラルの要素の型を決めるのに使う（分からなければ Nothing）
addressOf :: Ctx -> Maybe Type -> Expr -> CompileM (Type, [Instr], Int)
addressOf ctx _ (Var name) =
  case lookupVar name (ctxEnv ctx) of
    Nothing -> failC ("undeclared variable: " ++ name)
    Just (LLocal off, ty) -> pure (ty, [LoadAddr off], ctxCursor ctx)
    Just (LStatic sym, ty) -> pure (ty, [LoadGlobalAddr sym], ctxCursor ctx)
    -- const はメモリを持たないため、アドレスを取れない
    Just (LConst _, _) -> failC ("cannot take address of constant: " ++ name)
-- &a[i] は要素の実効アドレス
addressOf ctx hint (Index base idx) = indexAddr ctx hint base idx
-- &s.x は構造体の先頭アドレス（p.x なら p の値）にフィールドのオフセットを足したもの
addressOf ctx _ (Field base field) = do
  mty <- lift (inferMaybeType (ctxDecls ctx) (ctxEnv ctx) base)
  (off, fieldTy) <- lift (fieldOfType (ctxDecls ctx) mty field)
  (baseInstrs, cursor) <- case mty of
    Just ty | isAggregate ty -> aggregateAddr ctx ty base
    Just ty -> (,ctxCursor ctx) <$> compileExprTyped ctx ty base
    Nothing -> failC ("no field named " ++ field ++ " for type integer literal")
  pure (fieldTy, addToAddr baseInstrs off, cursor)
  where
    -- ローカル変数のアドレスなら、オフセットをコンパイル時に足す
    addToAddr [LoadAddr base'] off = [LoadAddr (base' + off)]
    addToAddr instrs off = instrs ++ addOffset off
addressOf ctx _ (Deref e) = do
  t <- lift (derefTarget (ctxDecls ctx) (ctxEnv ctx) e)
  case t of
    TPtr inner -> (inner,,ctxCursor ctx) <$> compileExprTyped ctx t e
    other -> failC ("type mismatch: expected pointer, found " ++ typeName other)
addressOf _ _ e = failC ("invalid operand for &: not an lvalue: " ++ show e)

-- 要素・フィールドの基底になる、型 ty の配列・構造体の (先頭アドレスを積む命令列, 後に使う cursor)。
-- 場所の式ならその場所のアドレス、一時値なら cursor の下の一時領域へ作ってそのアドレスとする
aggregateAddr :: Ctx -> Type -> Expr -> CompileM ([Instr], Int)
aggregateAddr ctx ty base
  | isPlaceExpr base = do
      (_, instrs, cursor) <- addressOf ctx (Just ty) base
      pure (instrs, cursor)
  | otherwise = aggregateTemp ctx ty base

-- 場所の式（変数・*p・a[i]・s.x）か
isPlaceExpr :: Expr -> Bool
isPlaceExpr (Var _) = True
isPlaceExpr (Deref _) = True
isPlaceExpr e = maybe False (const True) (placeBase e)

-- 構造検証: 重複定義・mainの引数なし（型の中身は見ない。mainの存在は検査しない）
validateFnShapes :: [FnDecl] -> Either String ()
validateFnShapes fnDecls = do
  _ <- foldM addSig Map.empty fnDecls
  pure ()
  where
    addSig :: Map String () -> FnDecl -> Either String (Map String ())
    addSig seen (FnDecl _ name params _ _)
      | Map.member name seen = Left ("function already declared: " ++ name)
      -- main は呼び出し元を持たず、戻り値を表示して終了するだけなので、引数を受け取る経路が無い
      | name == "main" && not (null params) = Left "main function must not take parameters"
      | otherwise = Right (Map.insert name () seen)

-- 公開する定義（pub の fn・extern・static、pub の構造体の pub のフィールド）の型には、非公開の構造体を
-- （ポインタの先にも）書けない。使う側がその型の値を作れないため（docs/step056.md 1.3）。ty はソース上の型
checkPublicType :: StructScope -> String -> TypeExpr -> Either String ()
checkPublicType scope definedName ty = case filter (`elem` scPrivate scope) (structNamesIn ty) of
  (name : _) -> Left ("private " ++ maybe "struct" typeKind (Map.lookup name (scNames scope)) ++ " in public interface: " ++ name ++ " (" ++ definedName ++ ")")
  [] -> Right ()

-- extern "C" の宣言を検査してシグネチャを作る。名前は fn 定義とも他の宣言とも重複できず、main は宣言できない。
-- 型は C に対応するもの（仮引数は整数型・bool・ポインタ、戻り値はそれらと ()）に限る。
-- 型の配列の長さは env（同じソースのグローバル）で解決する
validateExterns :: StructScope -> Structs -> Env -> [FnDecl] -> [ExternFn] -> Either String [(String, FnSig)]
validateExterns scope structs env fnDecls externs = do
  _ <- foldM addName (Map.fromList [(name, ()) | FnDecl _ name _ _ _ <- fnDecls]) externs
  mapM sig externs
  where
    addName seen (ExternFn _ name _ _)
      | name == "main" = Left "cannot declare main in extern block"
      | Map.member name seen = Left ("function already declared: " ++ name)
      | otherwise = Right (Map.insert name () seen)
    sig (ExternFn vis name paramDecls retDecl) = do
      params <- mapM (\(p, tyExpr) -> (p,) <$> resolveSizedType structs (scNames scope) env tyExpr) paramDecls
      retTy <- resolveSizedType structs (scNames scope) env retDecl
      mapM_ (check name isParamType . snd) params
      check name (\t -> isParamType t || t == TUnit) retTy
      when (vis == Public) $ mapM_ (checkPublicType scope name) (retDecl : map snd paramDecls)
      Right (name, FnSig (map snd params) retTy name True)
    check name ok ty
      | ok ty = Right ()
      | otherwise = Left ("type not allowed in extern function signature: " ++ typeName ty ++ " (" ++ name ++ ")")
    isParamType ty = isIntType ty || ty == TBool || isPtr ty
    isPtr (TPtr _) = True
    isPtr _ = False

-- 全fn定義からFnSigsを一括で作る（本体のコンパイルより前に行う1パス目）。
-- シグネチャは宣言だけで確定する（仮引数の型注釈は必須、'->' 省略は ()）ため、関数本体や呼び出し箇所は見ない。
-- 他のソースのfnも宣言さえあれば呼び出せるようにするための前提（複数ソースからのビルド）
-- 呼び出しのシンボル名は、定義したソースのモジュール名 modName でマングリングする（main は除く）
-- extern "C" の宣言（externs）も同じ表に入れ、宣言どおりの名前で呼び出す
-- 型の配列の長さは、同じソースのグローバル globals（buildGlobals の結果）の const で解決する
-- （import したソースの const は使えない）。型の構造体名は、そのソースから見える構造体 scope で解決する
buildFnSigs :: String -> StructScope -> Structs -> Globals -> [FnDecl] -> [ExternFn] -> Either String FnSigs
buildFnSigs modName scope structs globals fnDecls externs = do
  validateFnShapes fnDecls
  externSigs <- validateExterns scope structs env fnDecls externs
  sigs <-
    mapM
      ( \(FnDecl vis name params retTy _) -> do
          paramTys <- mapM (resolveSizedType structs (scNames scope) env . snd) params
          retTy' <- resolveSizedType structs (scNames scope) env retTy
          when (vis == Public) $ mapM_ (checkPublicType scope name) (retTy : map snd params)
          Right (name, (paramTys, retTy'))
      )
      fnDecls
  -- 仮引数の配列は値渡し（docs/step050.md）、戻り値の配列は値返し（docs/step051.md）。構造体も同じ（docs/step054.md）。
  -- main の戻り値は表示して終了するが、スライス・配列・構造体の表示形式は無い
  case lookup "main" sigs of
    Just (_, retTy@(TSlice _)) -> Left ("invalid return type for main: " ++ typeName retTy)
    Just (_, retTy@(TEnum _ _)) -> Left ("invalid return type for main: " ++ typeName retTy)
    -- String は &str と同じ書式で表示する（docs/step078.md 1.6）
    Just (_, retTy) | isAggregate retTy, retTy /= TOwnedStr -> Left ("invalid return type for main: " ++ typeName retTy)
    _ -> Right ()
  pure (Map.fromList ([(name, FnSig paramTys retTy (symbol name) False) | (name, (paramTys, retTy)) <- sigs] ++ externSigs))
  where
    env = [globals]
    symbol "main" = "main"
    symbol name = mangle modName name

-- 1ソース分の const/static の定義から、グローバルの表と static の初期値を作る。
-- 型を検査し、初期値（定数式）をコンパイル時に評価する。定数式から参照できるのは同じソースの const だけで
-- （import したソースの const は参照できない）、宣言順によらず参照できるよう依存する const を先に評価する
-- static のシンボル名（場所・初期値・アドレスの定数）は、モジュール名 modName でマングリングする
-- 構造体の配置は const に（フィールドの配列の長さ）、static の初期値は構造体の配置に依存するので、
-- 構造体の表 structs（resolveStructFields・layoutStructs の結果）を先に作って渡す（docs/step055.md 1.3）
buildGlobals :: String -> StructScope -> Structs -> [GlobalDecl] -> Either String (Globals, [StaticData])
buildGlobals modName scope structs decls = do
  consts <- evalConsts scope decls
  let lenEnv = lengthEnv decls consts
      structDecls = Decls Map.empty structs (scNames scope)
  staticDecls <- mapM (\(vis, name, tyExpr, e) -> (name,,e) <$> staticType lenEnv vis name tyExpr) [(vis, name, ty, e) | GlobalDecl vis GStatic name ty e <- decls]
  let staticTypes = Map.fromList [(name, ty) | (name, ty, _) <- staticDecls]
  statics <- mapM (evalStatic structDecls lenEnv consts staticTypes) staticDecls
  let globals =
        Map.union
          (Map.map (\(v, ty) -> (LConst v, ty)) consts)
          (Map.fromList [(name, (LStatic (symbol name), ty)) | (name, ty, _) <- staticDecls])
  -- 初期値の評価は元の名前で行い、最後にシンボル名へ置き換える
  Right (globals, [(symbol name, align, map symbolItem items) | (name, align, items) <- statics])
  where
    symbol = mangle modName
    symbolItem (SVal w (SAddr x off)) = SVal w (SAddr (symbol x) off)
    symbolItem (SRepeat n items) = SRepeat n (map symbolItem items)
    symbolItem item = item
    -- static にはすべての型を書ける
    staticType env vis name tyExpr = do
      ty <- resolveSizedType structs (scNames scope) env tyExpr
      when (vis == Public) $ checkPublicType scope name tyExpr
      let size = stackBytes structs ty
      when (size > maxStaticSize) $
        Left ("static too large: " ++ name ++ " is " ++ show size ++ " bytes (maximum is " ++ show maxStaticSize ++ ")")
      Right ty

-- 整数・bool・char・()・enum
isScalar :: Type -> Bool
isScalar (TEnum _ _) = True
isScalar ty = isIntType ty || ty `elem` [TBool, TChar, TUnit]

-- 1ソース分の const を評価する（const/static の名前の重複と、型に現れる構造体名も検査する）。
-- const はメモリを持たず値を Push 1つで埋め込むためスカラーのみ。
-- 見えている enum の列挙子も、`Color::Red` という名前の、値がタグの const として加える（variantKey）。値を持つ enum は
-- 定数式では使えないが、型の誤りとして伝えられるように加えておく。
-- 識別子に ':' は使えないので、ほかの名前とは重ならない
evalConsts :: StructScope -> [GlobalDecl] -> Either String (Map String (Int, Type))
evalConsts scope decls = do
  mapM_ (\(GlobalDecl _ _ _ ty _) -> checkKnownTypes (scNames scope) ty) decls
  _ <- foldM addName Map.empty decls
  constDecls <- Map.fromList <$> mapM constDecl [(name, ty, e) | GlobalDecl _ GConst name ty e <- decls]
  foldM (evalConst constDecls [name | GlobalDecl _ GStatic name _ _ <- decls] []) variants (Map.keys constDecls)
  where
    variants = Map.fromList [(variantKey enumName v, (tag, ty)) | (enumName, ty) <- Map.toList (scNames scope), Just vs <- [enumVariants ty], (tag, v) <- zip [0 ..] vs]
    addName seen (GlobalDecl _ _ name _ _)
      | Map.member name seen = Left ("name already declared: " ++ name)
      | otherwise = Right (Map.insert name () seen)
    -- const の型はスカラーだけなので、配列の長さを含まない（解決に const の値を必要としない）
    constDecl (name, tyExpr, e) = case renameTypes (scNames scope) <$> traverse (const Nothing) tyExpr of
      Just ty | isScalar ty -> Right (name, (ty, e))
      _ -> Left ("invalid type for constant: " ++ name)

-- static の型・初期値と構造体のフィールドの、配列の長さの評価に使う Env（同じソースの評価済みの const）。
-- static も入れておき、長さに書けば「定数でない」とする（型は使わない）
lengthEnv :: [GlobalDecl] -> Map String (Int, Type) -> Env
lengthEnv decls consts =
  [Map.union (Map.map (\(v, ty) -> (LConst v, ty)) consts) (Map.fromList [(name, (LStatic name, TUnit)) | GlobalDecl _ GStatic name _ _ <- decls])]

-- const name を（依存する const を先に評価してから）評価し、評価済みの表へ加える。
-- visiting は評価中の const の列で、そこへ戻ってきたら循環とする
evalConst :: Map String (Type, Expr) -> [String] -> [String] -> Map String (Int, Type) -> String -> Either String (Map String (Int, Type))
evalConst constDecls staticNames visiting done name
  | Map.member name done = Right done
  | name `elem` visiting = Left ("cycle in constant definitions: " ++ name)
  | otherwise = case Map.lookup name constDecls of
      -- const 以外の名前（未宣言の変数など）は評価時の compileExprTyped がエラーにする
      Nothing -> Right done
      Just (ty, e) -> do
        checkConstExpr staticNames name e
        done' <- foldM (evalConst constDecls staticNames (name : visiting)) done (exprVars e)
        v <- evalConstExpr done' name ty e
        Right (Map.insert name (v, ty) done')

-- static の初期値を評価する（配列は要素ごと、構造体はフィールドごと。[e; N] は e を1回評価し、N 回の繰り返しにする）。
-- 末端の値を（先頭からのオフセット, 格納サイズ, 値）の並びとして求め、オフセットの隙間をパディングで埋める（docs/step055.md 1.2）。
-- staticTypes は同じソースの static の型の表（定数式からの参照の禁止と、アドレスの定数の解決に使う）。
-- lenEnv は `[e; N]` の長さの評価に使う Env（同じソースの const と static）
evalStatic :: Decls -> Env -> Map String (Int, Type) -> Map String Type -> (String, Type, Expr) -> Either String StaticData
evalStatic decls lenEnv consts staticTypes (name, ty, e) = (name,alignOf structs ty,) . layoutItems ty <$> evalInit ty e
  where
    structs = dclStructs decls
    -- フィールドは任意の順に書けるので、オフセットの順に並べてから隙間を埋める（末尾は全体の大きさまで）
    layoutItems itemTy = fillPadding 0 . sortOn (\(off, _, _) -> off)
      where
        fillPadding pos [] = pad (stackBytes structs itemTy - pos)
        fillPadding pos ((off, size, item) : rest) = pad (off - pos) ++ item : fillPadding (off + size) rest
    pad n = [SPad n | n > 0]
    shift n items = [(off + n, size, item) | (off, size, item) <- items]
    evalInit (TArray elemTy len) e1 = case e1 of
      ArrayLit es
        | length es /= len -> lengthMismatch len (length es)
        | otherwise -> concat <$> zipWithM (\i e2 -> shift (i * stackBytes structs elemTy) <$> evalInit elemTy e2) [0 ..] es
      ArrayRepeat e2 kExpr -> do
        k <- evalArrayLen lenEnv kExpr
        when (k /= len) $ lengthMismatch len k
        items <- evalInit elemTy e2
        Right [(0, len * stackBytes structs elemTy, SRepeat len (layoutItems elemTy items))]
      _ -> Left "array must be initialized with an array literal"
    -- 値を持つ enum は、タグと、その列挙子の値（残りはパディングになる）
    evalInit enumTy e1 | _ : _ <- memoryVariants structs enumTy = case e1 of
      PathVar enumName variant -> variantItems enumTy enumName variant []
      PathCall enumName variant args -> pathCallType decls lenEnv enumName variant args >> variantItems enumTy enumName variant args
      _ -> Left ("initializer of " ++ name ++ " is not a constant expression")
    evalInit structTy@(TStruct _) e1 = case e1 of
      StructLit litName inits -> do
        places <- structLitPlaces decls structTy litName inits
        concat <$> zipWithM (\(off, fieldTy) (_, e2) -> shift off <$> evalInit fieldTy e2) places inits
      _ -> Left ("initializer of " ++ name ++ " is not a constant expression")
    -- スライス・&str は先頭アドレスと長さの2つの値（docs/step059.md 1.1）
    evalInit TStr (StrLit str) = let bytes = utf8Bytes str in Right (slots (SStr bytes) (length bytes))
    -- String の初期値は、リテラルを直接指す容量 0 の値（解放するものが無い。docs/step078.md 1.6）
    evalInit TOwnedStr e1 = case e1 of
      PathCall "String" fn args -> pathCallType decls lenEnv "String" fn args >> literal (fromMaybe (StrLit "") (listToMaybe args))
      MethodCall recv "to_string" [] -> literal recv
      StrLit _ -> Left "type mismatch: expected String, found &str"
      _ -> notConst
      where
        literal (StrLit str) = (++ [(16, 8, SVal W64 (SInt 0))]) <$> evalInit TStr (StrLit str)
        literal _ = notConst
        notConst = Left ("initializer of " ++ name ++ " is not a constant expression")
    -- Vec の初期値は、容量 0 の空の値だけ（docs/step087.md 1.7）
    evalInit (TVec _) e1 = case e1 of
      PathCall "Vec" "new" [] -> Right (slots (SStr []) 0 ++ [(16, 8, SVal W64 (SInt 0))])
      _ -> Left ("initializer of " ++ name ++ " is not a constant expression (only Vec::new() is allowed)")
    evalInit (TSlice elemTy) e1 = do
      (addr, len) <- evalSliceConst decls consts staticTypes name elemTy e1
      Right (slots addr len)
    evalInit elemTy e1 = (\v -> [(0, stackBytes structs elemTy, SVal (storageWidth elemTy) v)]) <$> evalElem elemTy e1
    variantItems enumTy enumName variant args = do
      (tag, valueTy, places) <- variantValue decls lenEnv (Just enumTy) enumName variant args
      when (valueTy /= enumTy) $ Left ("type mismatch: expected " ++ typeName enumTy ++ ", found " ++ typeName valueTy)
      values <- zipWithM (\(off, argTy) arg -> shift off <$> evalInit argTy arg) places args
      Right (evalTag tag : concat values)
    evalTag tag = (0, stackBytes structs tagType, SVal (storageWidth tagType) (SInt tag))
    slots addr len = [(0, 8, SVal W64 addr), (8, 8, SVal W64 (SInt len))]
    -- ポインタ型の要素はアドレスの定数、それ以外は定数式として評価する
    evalElem (TPtr pointeeTy) e1 = evalAddrConst decls consts staticTypes name pointeeTy e1
    evalElem elemTy e1 = do
      checkConstExpr (Map.keys staticTypes) name e1
      SInt <$> evalConstExpr consts name elemTy e1
    lengthMismatch len found =
      Left ("array length mismatch: expected " ++ show len ++ ", found " ++ show found)

-- ポインタ型の static の初期値（アドレスの定数）を評価する。書けるのは同じソースの static の
-- `&X` と、そこから添字（定数式）・フィールドをたどった `&T[i]`・`&S.x`・`&T[i].x` など、それにバイト文字列リテラルだけ。アドレスはリンク時（PIEならロード時）まで決まらないため、
-- VM では評価せずシンボル名とバイトオフセットの組にする
evalAddrConst :: Decls -> Map String (Int, Type) -> Map String Type -> String -> Type -> Expr -> Either String StaticInit
evalAddrConst decls consts staticTypes name pointeeTy expr = do
  (addr, ty) <- evalStaticAddr decls consts staticTypes name expr
  when (ty /= pointeeTy) $
    Left ("type mismatch: expected " ++ typeName (TPtr pointeeTy) ++ ", found " ++ typeName (TPtr ty))
  Right addr

-- スライス &[elemTy] の static の初期値（同じソースの static の配列のアドレスの定数か、バイト文字列リテラル）を、先頭アドレスと長さとして評価する
evalSliceConst :: Decls -> Map String (Int, Type) -> Map String Type -> String -> Type -> Expr -> Either String (StaticInit, Int)
evalSliceConst decls consts staticTypes name elemTy expr = do
  (addr, ty) <- evalStaticAddr decls consts staticTypes name expr
  case ty of
    TArray t len | t == elemTy -> Right (addr, len)
    _ -> Left ("type mismatch: expected " ++ typeName (TSlice elemTy) ++ ", found " ++ typeName (TPtr ty))

-- アドレスの定数（`&場所` かバイト文字列リテラル）の (アドレス, 指す先の型)
evalStaticAddr :: Decls -> Map String (Int, Type) -> Map String Type -> String -> Expr -> Either String (StaticInit, Type)
evalStaticAddr _ _ _ _ (ByteStrLit bytes) = Right (SStr bytes, TArray (TyInt Unsigned W8) (length bytes))
evalStaticAddr decls consts staticTypes name expr = do
  (x, off, ty) <- evalStaticPlace decls consts staticTypes name expr
  Right (SAddr x off, ty)

-- アドレスの定数 `&場所` の、場所の (static の名前, バイトオフセット, 型)
evalStaticPlace :: Decls -> Map String (Int, Type) -> Map String Type -> String -> Expr -> Either String (String, Int, Type)
evalStaticPlace decls consts staticTypes name expr = case expr of
  AddrOf place -> evalPlace place
  _ -> notConst
  where
    evalPlace (Var x) = (x,0,) <$> lookupTarget x
    evalPlace (Index base idx) = do
      (x, off, baseTy) <- evalPlace base
      case baseTy of
        TArray elemTy len -> do
          checkConstExpr (Map.keys staticTypes) name idx
          i <- evalConstExpr consts name TUsize idx
          when (toU64 i >= fromIntegral len) $
            Left ("index out of bounds: the length is " ++ show len ++ " but the index is " ++ show (toU64 i))
          Right (x, off + i * stackBytes (dclStructs decls) elemTy, elemTy)
        _ -> notConst
    evalPlace (Field base field) = do
      (x, off, baseTy) <- evalPlace base
      case baseTy of
        -- p.x（p はポインタの static）は p の値を読むので定数でない
        TPtr _ -> notConst
        _ -> do
          (fieldOff, fieldTy) <- fieldOfType decls (Just baseTy) field
          Right (x, off + fieldOff, fieldTy)
    evalPlace _ = notConst
    lookupTarget x = case Map.lookup x staticTypes of
      Just t -> Right t
      Nothing
        | Map.member x consts -> Left ("cannot take address of constant: " ++ x)
        | otherwise -> Left ("undeclared variable: " ++ x)
    notConst :: Either String a
    notConst = Left ("initializer of " ++ name ++ " is not a constant expression")

-- 列挙子を Env・評価済みの const の表で引く名前
variantKey :: String -> String -> String
variantKey enumName variant = enumName ++ "::" ++ variant

-- 列挙子の (タグ, enum の型)
lookupVariant :: Env -> String -> String -> Either String (Int, Type)
lookupVariant env enumName variant = case lookupVar key env of
  Just (LConst tag, ty) -> Right (tag, ty)
  _ -> Left (undeclaredError env key)
  where
    key = variantKey enumName variant

-- 列挙子の (タグ, enum の型, 値を置く (オフセット, 型) の列)。値を持つ enum は構造体の表から、ほかは Env から引く。
-- Option の中の型は名前からは決まらないので、期待型 expected から得る（Option でなければ、分からない型の Option とする）
lookupVariantDef :: Decls -> Env -> Maybe Type -> String -> String -> Either String (Int, Type, [(Int, Type)])
lookupVariantDef decls env expected enumName variant
  | enumName == "Option" = find $ case expected of
      Just ty@(TOption _) -> ty
      _ -> TOption unknownTy
  | Just ty@(TDataEnum _ _) <- Map.lookup enumName (dclTypeNames decls) = find ty
  | otherwise = (\(tag, ty) -> (tag, ty, [])) <$> lookupVariant env enumName variant
  where
    find ty = case [(tag, ty, places) | (tag, (v, places)) <- zip [0 ..] (memoryVariants (dclStructs decls) ty), v == variant] of
      (hit : _) -> Right hit
      [] -> Left (noVariantError enumName variant)

-- lookupVariantDef と同じ。列挙子の値を作る式の、値の個数も検査する
variantValue :: Decls -> Env -> Maybe Type -> String -> String -> [Expr] -> Either String (Int, Type, [(Int, Type)])
variantValue decls env expected enumName variant args = do
  def@(_, _, places) <- lookupVariantDef decls env expected enumName variant
  when (length places /= length args) $
    Left (wrongValues "for" enumName variant (length places) (length args))
  Right def

-- 列挙子の値の個数のエラー（place は for か in pattern）
wrongValues :: String -> String -> String -> Int -> Int -> String
wrongValues place enumName variant expected found =
  "wrong number of values " ++ place ++ " " ++ variantLabel enumName variant ++ ": expected " ++ show expected ++ ", found " ++ show found

noVariantError :: String -> String -> String
noVariantError enumName variant = "no variant named " ++ variant ++ " for enum " ++ enumName

-- 名前（変数名か variantKey）が見つからないときのエラーメッセージ
undeclaredError :: Env -> String -> String
undeclaredError env name = case break (== ':') name of
  (enumName, ':' : ':' : variant)
    | any (any ((enumName ++ "::") `isPrefixOf`) . Map.keys) env -> noVariantError enumName variant
    | otherwise -> "undeclared enum: " ++ enumName
  _ -> "undeclared variable: " ++ name

-- 定数式として書ける式（リテラル・変数参照・単項/二項演算・キャスト）だけで構成されているかを検査する。
-- static は実行時に値が変わるため参照できない
checkConstExpr :: [String] -> String -> Expr -> Either String ()
checkConstExpr staticNames name e
  | isConstExprShape e && not (any (`elem` staticNames) (exprVars e)) = Right ()
  | otherwise = Left ("initializer of " ++ name ++ " is not a constant expression")

-- 定数式の形（リテラル・変数参照・単項/二項演算・キャスト）だけで構成されているか。変数が const かどうかは見ない
isConstExprShape :: Expr -> Bool
isConstExprShape = go
  where
    go (Lit _) = True
    go (LitTyped _ _) = True
    go (BoolLit _) = True
    go (CharLit _) = True
    go UnitLit = True
    go (Var _) = True
    go (PathVar _ _) = True
    go (Neg e) = go e
    go (Not e) = go e
    go (Cast e _) = go e
    go (And a b) = go a && go b
    go (Or a b) = go a && go b
    go (Add a b) = go a && go b
    go (Sub a b) = go a && go b
    go (Mul a b) = go a && go b
    go (Div a b) = go a && go b
    go (Rem a b) = go a && go b
    go (BitAnd a b) = go a && go b
    go (BitOr a b) = go a && go b
    go (BitXor a b) = go a && go b
    go (Shl a b) = go a && go b
    go (Shr a b) = go a && go b
    go (Eq a b) = go a && go b
    go (Neq a b) = go a && go b
    go (Lt a b) = go a && go b
    go (Le a b) = go a && go b
    go (Gt a b) = go a && go b
    go (Ge a b) = go a && go b
    go _ = False

-- 定数式が参照する変数名（checkConstExpr を通った式のみを対象とする）
exprVars :: Expr -> [String]
exprVars (Var v) = [v]
exprVars (PathVar enumName variant) = [variantKey enumName variant]
exprVars (Neg e) = exprVars e
exprVars (Not e) = exprVars e
exprVars (Cast e _) = exprVars e
exprVars (And a b) = exprVars a ++ exprVars b
exprVars (Or a b) = exprVars a ++ exprVars b
exprVars (Add a b) = exprVars a ++ exprVars b
exprVars (Sub a b) = exprVars a ++ exprVars b
exprVars (Mul a b) = exprVars a ++ exprVars b
exprVars (Div a b) = exprVars a ++ exprVars b
exprVars (Rem a b) = exprVars a ++ exprVars b
exprVars (BitAnd a b) = exprVars a ++ exprVars b
exprVars (BitOr a b) = exprVars a ++ exprVars b
exprVars (BitXor a b) = exprVars a ++ exprVars b
exprVars (Shl a b) = exprVars a ++ exprVars b
exprVars (Shr a b) = exprVars a ++ exprVars b
exprVars (Eq a b) = exprVars a ++ exprVars b
exprVars (Neq a b) = exprVars a ++ exprVars b
exprVars (Lt a b) = exprVars a ++ exprVars b
exprVars (Le a b) = exprVars a ++ exprVars b
exprVars (Gt a b) = exprVars a ++ exprVars b
exprVars (Ge a b) = exprVars a ++ exprVars b
exprVars _ = []

-- 定数式を、評価済みの const だけを含む Env で通常の式と同じくコンパイルし（型検査も同じ規則）、
-- VM で実行して値を得る。結果は型の正規形（i32 は符号拡張、u32 はゼロ拡張）へ揃える。
-- ブロックは checkConstExpr で拒否済みなので、cursor・ループ・関数の文脈は使われない（ラベルは && と || だけが使う）
evalConstExpr :: Map String (Int, Type) -> String -> Type -> Expr -> Either String Int
evalConstExpr consts name ty e = do
  let ctx = Ctx (Decls Map.empty Map.empty Map.empty) [Map.map (\(v, t) -> (LConst v, t)) consts] 0 Nothing Nothing []
  instrs <- evalStateT (compileExprTyped ctx ty e) initialState
  case run instrs of
    Left err | err `elem` ["division by zero", "shift amount out of range"] -> Left (err ++ " in constant expression: " ++ name)
    Left err -> Left err
    Right v -> Right $ case intRepr ty of
      Just (Signed, W32) -> trunc W32 v
      Just (Unsigned, W32) -> zext32 v
      Just (_, W8) -> zext8 v
      _ -> v

-- 配列の長さ（型の `[T; N]` と式の `[e; N]` の N）を usize の定数式として評価する。
-- 式中の名前は env で引き、const（LConst）だけを参照できる（ローカル変数・static は定数でない）。
-- fn 本体では import した const も入った Env を、シグネチャ・static の型では同じソースのグローバルだけの Env を渡す
evalArrayLen :: Env -> Expr -> Either String Int
evalArrayLen env e = do
  unless (isConstExprShape e) notConst
  consts <- Map.fromList <$> mapM lookupConst (exprVars e)
  n <- evalConstExpr consts "array length" TUsize e
  when (n == 0) $ Left "array length must be at least 1"
  -- usize の値なので、2^63 以上は負の Int になっている
  when (n < 0) $ Left ("array length too large: " ++ show (toU64 n) ++ " (maximum is " ++ show maxTypeSize ++ ")")
  Right n
  where
    lookupConst v = case lookupVar v env of
      Just (LConst c, ty) -> Right (v, (c, ty))
      Just _ -> notConst
      Nothing
        | "Option::" `isPrefixOf` v -> notConst
        | otherwise -> Left (undeclaredError env v)
    notConst = Left "array length must be a constant expression"

-- ソース上の型の配列の長さを評価し、解決済みの型にする（Env の意味は evalArrayLen と同じ）
resolveType :: Env -> TypeExpr -> Either String Type
resolveType env = traverse (evalArrayLen env)

-- 型に現れる構造体名も解決する resolveType（names に無ければエラー）
resolveKnownType :: TypeNames -> Env -> TypeExpr -> Either String Type
resolveKnownType names env tyExpr = do
  checkKnownTypes names tyExpr
  renameTypes names <$> resolveType env tyExpr

-- 型の大きさも検査する resolveKnownType
resolveSizedType :: Structs -> TypeNames -> Env -> TypeExpr -> Either String Type
resolveSizedType structs names env tyExpr = do
  ty <- resolveKnownType names env tyExpr
  checkTypeSize structs ty
  Right ty

-- 期待する型（expected）を一様に伝播させながら命令を抽出する。
-- Var の実際の型が expected と食い違えば型不一致エラーとする。
-- 算術演算・整数リテラルは整数型（intRepr が Just を返す型）専用、Not/BoolLit/Eq/Neq は TBool 専用であり、
-- expected と食い違えばその場でエラーとする。配列型は値として扱えない（配列の書き込みは compileAggregateInto が担う）。
compileExprTyped :: Ctx -> Type -> Expr -> CompileM [Instr]
-- 期待型がスライスの箇所では、&[T; N] 型の式を &[T] へ変換する（Rust の unsized coercion）。
-- 式を配列へのポインタとしてコンパイルし、長さ N を積んで (先頭ポインタ, 長さ) の2スロットにする
compileExprTyped ctx (TSlice elemTy) e
  | Right (Just (TPtr (TArray elemTy' n))) <- inferMaybeType (ctxDecls ctx) (ctxEnv ctx) e,
    elemTy' == elemTy = do
      instrs <- compileExprTyped ctx (TPtr (TArray elemTy n)) e
      pure (instrs ++ [Push n])
-- &Vec<T> も、中身を指す &[T] へ変換する（docs/step087.md 1.5）
compileExprTyped ctx (TSlice elemTy) e
  | Right (Just ty@(TPtr (TVec elemTy'))) <- inferMaybeType (ctxDecls ctx) (ctxEnv ctx) e, elemTy' == elemTy = loadHeapView <$> compileExprTyped ctx ty e
-- 期待型が &str の箇所では、&String 型の式を &str へ変換する（docs/step078.md 1.4）
compileExprTyped ctx TStr e
  | Right (Just (TPtr TOwnedStr)) <- inferMaybeType (ctxDecls ctx) (ctxEnv ctx) e = compileStrValue ctx e
-- o.unwrap()・s.find(t)・v.get(i) など、ほかの式へ置き換えるメソッド
compileExprTyped ctx expected e@(MethodCall recv name args) | isLoweredMethod name = compileLowered ctx expected recv name args e >>= compileExprTyped ctx expected
compileExprTyped ctx expected (Typed e _) = compileExprTyped ctx expected e
compileExprTyped _ _ UnwrapFailed = pure [Jmp unwrapErrorLabel]
compileExprTyped ctx expected e@(GetRange {}) = do
  ty <- lift (inferType (ctxDecls ctx) (ctxEnv ctx) e)
  failC (if ty == expected then "enum cannot be used as a value: get" else "type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName ty)
-- [let ]xxx = 1234;（リテラルは無型なので expected をそのまま採用する。ただし整数型以外は不可）
compileExprTyped _ expected (Lit n)
  | isIntType expected = do
      lift (checkLiteralRange expected n)
      pure [Push (fromInteger n)]
  | otherwise = failC ("type mismatch: expected " ++ typeName expected ++ ", found integer literal")
-- [let ]xxx = 1234i64; / 1234usize; など（サフィックスで型が確定済み。Varと同様、expectedと食い違えばエラー）
compileExprTyped _ expected (LitTyped n ty)
  | expected == ty = do
      lift (checkLiteralRange ty n)
      pure [Push (fromInteger n)]
  | otherwise = failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName ty)
-- [let ]xxx = true; / false;（bool以外のコンテキストでは不可）
compileExprTyped _ TBool (BoolLit b) = pure [Push (if b then 1 else 0)]
compileExprTyped _ expected (BoolLit _) =
  failC ("type mismatch: expected " ++ typeName expected ++ ", found bool")
-- [let ]xxx = 'a';（コードポイントを積む）
compileExprTyped _ TChar (CharLit c) = pure [Push (fromEnum c)]
compileExprTyped _ expected (CharLit _) =
  failC ("type mismatch: expected " ++ typeName expected ++ ", found char")
-- [let ]xxx = ();（ユニット値は常に0として積む）
compileExprTyped _ TUnit UnitLit = pure [Push 0]
-- [let ]xxx = "...";（UTF-8 のバイト列の先頭アドレスとバイト長の2スロット。長さに末尾の NUL は含めない）
compileExprTyped _ TStr (StrLit str) =
  let bytes = utf8Bytes str
   in pure [PushStr bytes, Push (length bytes)]
compileExprTyped _ expected (StrLit _) =
  failC ("type mismatch: expected " ++ typeName expected ++ ", found &str")
-- [let ]xxx = b"...";（先頭アドレスの1スロット。長さは型 &[u8; N] が持つ）
compileExprTyped _ expected (ByteStrLit bytes)
  | expected == byteStrType bytes = pure [PushStr bytes]
  | otherwise = failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName (byteStrType bytes))
compileExprTyped _ expected UnitLit =
  failC ("type mismatch: expected " ++ typeName expected ++ ", found ()")
-- [let ]xxx = yyy;
compileExprTyped ctx expected (Var name) =
  case lookupVar name (ctxEnv ctx) of
    Nothing -> failC ("undeclared variable: " ++ name)
    Just (_, TArray _ _) -> failC ("array cannot be used as a value: " ++ name)
    Just (loc, ty)
      | ty /= expected ->
          failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName ty)
      | isAggregate ty -> failC (typeKind ty ++ " cannot be used as a value: " ++ name)
      | otherwise -> pure $ case loc of
          LLocal off -> loadLocal ty off
          LStatic sym
            | slotCount ty == 1 -> LoadGlobal (storageWidth ty) sym : loadFixup ty
            | otherwise -> LoadGlobalAddr sym : loadInd ty
          -- const は評価済み（型の正規形へ揃え済み）の値をそのまま積む
          LConst v -> [Push v]
-- Color::Red（値はタグ。値を持つ enum は compileAggregateInto でのみ使える）
compileExprTyped ctx expected (PathVar enumName variant) = do
  (tag, ty, _) <- lift (variantValue (ctxDecls ctx) (ctxEnv ctx) (Just expected) enumName variant [])
  when (ty /= expected) $ failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName ty)
  when (isAggregate ty) $ failC ("enum cannot be used as a value: " ++ variantLabel enumName variant)
  pure [Push tag]
-- [let ]xxx = expr + expr; / - / *（加減乗は符号の有無で下位ビットが変わらないため命令を共用し、u32のみ正規化し直す）
compileExprTyped ctx expected (Add l r) = do
  -- 文字列の連結は String の書き込み（compileAggregateInto）でのみ使える
  concats <- if isIntType expected then pure False else lift (isStrConcat ctx l r)
  when concats $
    failC (if expected == TOwnedStr then "String cannot be used as a value: +" else "type mismatch: expected " ++ typeName expected ++ ", found String")
  compileArith ctx expected l r (\sg w -> IAdd (opWidth w) : arithFixup sg w)
compileExprTyped ctx expected (Sub l r) = compileArith ctx expected l r (\sg w -> ISub (opWidth w) : arithFixup sg w)
compileExprTyped ctx expected (Mul l r) = compileArith ctx expected l r (\sg w -> IMul (opWidth w) : arithFixup sg w)
-- [let ]xxx = expr / expr;
compileExprTyped ctx expected (Div l r) =
  compileArith ctx expected l r (\sg w -> [if sg == Unsigned then IDivU (opWidth w) else IDiv (opWidth w)])
-- [let ]xxx = expr % expr;
compileExprTyped ctx expected (Rem l r) =
  compileArith ctx expected l r (\sg w -> [if sg == Unsigned then IRemU (opWidth w) else IRem (opWidth w)])
-- [let ]xxx = expr & expr; / | / ^（正規形どうしなら結果も正規形なので、揃え直しは要らない）
compileExprTyped ctx expected e@(BitAnd l r) = compileBitwise ctx expected e l r IAnd
compileExprTyped ctx expected e@(BitOr l r) = compileBitwise ctx expected e l r IOr
compileExprTyped ctx expected e@(BitXor l r) = compileBitwise ctx expected e l r IXor
-- [let ]xxx = expr << expr; / >>（右シフトは、符号あり整数なら算術シフト、符号なし整数なら論理シフト）
compileExprTyped ctx expected (Shl l r) = compileShift ctx expected l r (\sg w -> IShl w : arithFixup sg w)
compileExprTyped ctx expected (Shr l r) = compileShift ctx expected l r (\sg w -> [if sg == Unsigned then IShr w else ISar w])
-- [let ]xxx = -expr;
compileExprTyped ctx expected (Neg e) =
  case intRepr expected of
    Nothing -> failC ("type mismatch: expected " ++ typeName expected ++ ", found arithmetic expression")
    -- 符号なし整数の符号反転は意味を持たないため不可（Rustと同じ。`0u32 - x` のように明示的に書く）
    Just (Unsigned, _) -> failC ("cannot apply unary minus to unsigned type " ++ typeName expected)
    Just (Signed, w) -> do
      -- 最小値 -2147483648 などを書けるように、リテラルは符号を含めた値で検査する
      ei <- case e of
        Lit n -> [Push (fromInteger n)] <$ lift (checkLiteralRange expected (negate n))
        LitTyped n ty | ty == expected -> [Push (fromInteger n)] <$ lift (checkLiteralRange expected (negate n))
        _ -> compileExprTyped ctx expected e
      pure (ei ++ [INeg w])
-- [let ]xxx = expr && expr; / ||（短絡評価。if a { b } else { false }・if a { true } else { b } と同じ命令列にする）
compileExprTyped ctx TBool (And l r) = compileIf ctx (compileBlock ctx TBool) [(l, ([], r))] (Just ([], BoolLit False))
compileExprTyped ctx TBool (Or l r) = compileIf ctx (compileBlock ctx TBool) [(l, ([], BoolLit True))] (Just ([], r))
compileExprTyped _ expected (And _ _) = failC ("type mismatch: expected " ++ typeName expected ++ ", found bool")
compileExprTyped _ expected (Or _ _) = failC ("type mismatch: expected " ++ typeName expected ++ ", found bool")
-- [let ]xxx = !expr;
compileExprTyped ctx TBool (Not e) = do
  ei <- compileExprTyped ctx TBool e
  pure (ei ++ [INot])
-- 整数の ! は、全ビットが 1 の値（正規形）との XOR
compileExprTyped ctx expected (Not e)
  | Just repr <- intRepr expected = do
      ei <- compileExprTyped ctx expected e
      pure (ei ++ [Push (allOnes repr), IXor])
  where
    allOnes (Unsigned, W8) = 0xFF
    allOnes (Unsigned, W32) = 0xFFFFFFFF
    allOnes _ = -1
compileExprTyped ctx expected e@(Not _) = do
  ty <- lift (inferType (ctxDecls ctx) (ctxEnv ctx) e)
  failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName ty)
-- [let ]xxx = expr == expr;（被演算子の型は expected とは独立に推論する。ポインタ同士の比較も許可する）
compileExprTyped ctx expected (Eq l r) = compileCompare ctx expected l r True (const ICmpEq)
-- [let ]xxx = expr != expr;
compileExprTyped ctx expected (Neq l r) = compileCompare ctx expected l r True (const ICmpNe)
-- [let ]xxx = expr < expr;（大小比較の結果は常にbool。被演算子は整数/ポインタいずれも可、bool同士の比較のみ不可。
-- 符号なし整数は U 版の比較命令を使う）
compileExprTyped ctx expected (Lt l r) = compileCompare ctx expected l r False (\t -> cmpInstr t ICmpLt ICmpLtU)
-- [let ]xxx = expr <= expr;
compileExprTyped ctx expected (Le l r) = compileCompare ctx expected l r False (\t -> cmpInstr t ICmpLe ICmpLeU)
-- [let ]xxx = expr > expr;
compileExprTyped ctx expected (Gt l r) = compileCompare ctx expected l r False (\t -> cmpInstr t ICmpGt ICmpGtU)
-- [let ]xxx = expr >= expr;
compileExprTyped ctx expected (Ge l r) = compileCompare ctx expected l r False (\t -> cmpInstr t ICmpGe ICmpGeU)
-- [let ]xxx = expr as i64; / expr as usize; など（結果は常にキャスト先の型で、expectedと厳密に一致しなければならない。
-- 被演算子はexpectedとは独立に自身の推論型でコンパイルし、型なしリテラルのみの場合はi64とみなす）
compileExprTyped ctx expected (Cast e dstTy)
  | expected /= dstTy =
      failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName dstTy)
  | otherwise = do
      -- char にできるのは u8 だけなので、型の決まらない被演算子は u8 とみなす（docs/step073.md 1.3）
      let untyped = if dstTy == TChar then TyInt Unsigned W8 else TyInt Signed W64
      srcTy <- fromMaybe untyped <$> lift (inferMaybeType (ctxDecls ctx) (ctxEnv ctx) e)
      case (castRepr srcTy, intRepr dstTy) of
        (Just (srcSg, srcW), Just (dstSg, dstW)) -> do
          ei <- compileExprTyped ctx srcTy e
          pure (ei ++ castInstrs srcSg srcW dstSg dstW)
        -- u8 の値はそのままコードポイントになる
        _ | dstTy == TChar, srcTy `elem` [TChar, TyInt Unsigned W8] -> compileExprTyped ctx srcTy e
        _ ->
          failC $
            "invalid cast: cannot cast "
              ++ typeName srcTy
              ++ " to "
              ++ typeName dstTy
              ++ (if dstTy == TChar && isIntType srcTy then " (only u8 can be cast to char)" else "")
  where
    -- 整数へ変換するときの char・enum（のタグ）の表現は u32 と同じ
    castRepr TChar = Just (Unsigned, W32)
    castRepr (TEnum _ _) = Just (Unsigned, W32)
    castRepr ty = intRepr ty
-- [let ]xxx = f(expr, ...);（引数は宣言順にシグネチャの型で厳密検査し、暗黙変換は行わない）
-- main は戻り値を表示して終了する特別な関数のため、呼び出し元へは戻れない（呼び出し不可）
compileExprTyped _ _ (Call "main" _) = failC "cannot call main"
compileExprTyped ctx expected (Call name args) =
  case Map.lookup name (dclSigs (ctxDecls ctx)) of
    Nothing -> failC ("undeclared function: " ++ name)
    Just (FnSig paramTys retTy sym isExtern)
      | retTy /= expected ->
          failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName retTy)
      | length paramTys /= length args ->
          failC
            ( "wrong number of arguments for "
                ++ name
                ++ ": expected "
                ++ show (length paramTys)
                ++ ", found "
                ++ show (length args)
            )
      -- 配列・構造体を返す fn の呼び出しは、戻り先を渡す compileAggregateInto（compileAggregateCall）だけが扱う
      | TArray _ _ <- retTy -> failC "array cannot be used as a value: function call"
      | isStructLike retTy -> failC (typeKind retTy ++ " cannot be used as a value: function call")
      | isHeapBuf retTy -> failC (typeName retTy ++ " cannot be used as a value: function call")
      | otherwise -> do
          (argInstrs, afterCall) <- compileCallArgs ctx paramTys args
          pure
            ( argInstrs
                ++ [ICall sym (sum (map slotCount paramTys)) (slotCount retTy)]
                ++ afterCall
                ++ (if isExtern then externRetFixup retTy else [])
            )

-- [let ]xxx = &a[1..3];（基底の先頭アドレス・長さ・開始・終了の順に積み、部分スライスの2スロットにする）
compileExprTyped ctx expected e@(AddrOf (SliceRange base start end)) = do
  ty <- lift (inferType (ctxDecls ctx) (ctxEnv ctx) e)
  when (ty /= expected) $
    failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName ty)
  (unit, baseLen, instrs) <- rangeOperands ctx (ty == TStr) base start end
  lift (checkLiteralSliceRange baseLen start end)
  pure (instrs ++ [ISliceRange (fst <$> end) unit])
compileExprTyped ctx _ (SliceRange base _ _) = lift (sliceNeedsRef (ctxDecls ctx) (ctxEnv ctx) base)
-- [let ]xxx = &lvalue;（lvalueの実効アドレスを計算する。expectedはlvalue自身の型をTPtrで包んだものでなければならない）
compileExprTyped ctx expected (AddrOf e) = do
  lift (checkNotTemporaryPart (ctxDecls ctx) (ctxEnv ctx) e)
  (pointeeTy, instrs, _) <- addressOf ctx Nothing e
  if expected == TPtr pointeeTy
    then pure instrs
    else failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName (TPtr pointeeTy))
-- [let ]xxx = *ptr;（expectedをそのまま子へ TPtr expected として伝播する。Castと異なり一様伝播を崩さない）
compileExprTyped _ (TArray _ _) (Deref _) = failC "array cannot be used as a value: dereferenced array pointer"
compileExprTyped _ ty (Deref _) | isStructLike ty = failC (typeKind ty ++ " cannot be used as a value: dereferenced pointer")
compileExprTyped _ ty (Deref _) | isHeapBuf ty = failC (typeName ty ++ " cannot be used as a value: dereferenced pointer")
compileExprTyped ctx expected (Deref e) = do
  ei <- compileExprTyped ctx (TPtr expected) e
  pure (ei ++ loadInd expected)
-- [let ]xxx = a[i];（要素の実効アドレスを計算し、要素型の幅でロードする。要素型はexpectedと厳密に一致しなければならない）
compileExprTyped ctx expected (Index base idx) = do
  (elemTy, addrInstrs, _) <- indexAddr ctx (Just expected) base idx
  when (elemTy /= expected) $
    failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName elemTy)
  case elemTy of
    TArray _ _ -> failC "array cannot be used as a value: array element"
    _ | isStructLike elemTy -> failC (typeKind elemTy ++ " cannot be used as a value: array element")
    _ -> pure (addrInstrs ++ loadInd elemTy)
-- [let ]xxx = s.x;（フィールドのアドレスを計算し、その型の幅でロードする）
compileExprTyped ctx expected (Field base field) = do
  (fieldTy, addrInstrs, _) <- addressOf ctx (Just expected) (Field base field)
  when (fieldTy /= expected) $
    failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName fieldTy)
  when (isAggregate fieldTy) $ failC ("aggregate field cannot be used as a value: " ++ field)
  pure $ case addrInstrs of
    -- ローカルの構造体のフィールドは、ローカル変数と同じく直接読む
    [LoadAddr off] -> loadLocal fieldTy off
    _ -> addrInstrs ++ loadInd fieldTy
-- 構造体リテラルは構造体の書き込み（compileAggregateInto）でのみ使える
compileExprTyped ctx expected e@(StructLit name _) = do
  ty <- lift (inferType (ctxDecls ctx) (ctxEnv ctx) e)
  if ty == expected
    then failC ("struct cannot be used as a value: " ++ name)
    else failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName ty)
-- String::new()・String::from(e)・値を持つ列挙子は、書き込み（compileAggregateInto）でのみ使える
compileExprTyped ctx expected e@(PathCall tyName name _) = do
  ty <- defaultInferTy <$> lift (inferTyOf (ctxDecls ctx) (ctxEnv ctx) e)
  if ty == expected
    then failC ((if ty == TOwnedStr then "String" else typeKind ty) ++ " cannot be used as a value: " ++ variantLabel tyName name)
    else failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName ty)
-- [let ]xxx = e.len();（配列・配列へのポインタは型の要素数 N、スライスは2スロット目の長さ）
compileExprTyped ctx expected (MethodCall recvExpr name args) = do
  exprTy <- lift (inferMaybeType (ctxDecls ctx) (ctxEnv ctx) recvExpr)
  recvTy <- lift (methodValueRecvType exprTy name args)
  let recv = if maybe False (\t -> isSlotsPtr t || t == TPtr TOwnedStr) exprTy then Deref recvExpr else recvExpr
  let resultTy = methodResultType name recvTy
  when (expected /= resultTy) $
    failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName resultTy)
  let strValue = compileStrValue ctx recvExpr
  case (recv, recvTy) of
    _ | TVec elemTy <- recvTy, name /= "push" -> compileVecMethod ctx recvExpr elemTy name
    _ | isModifyMethod name -> compileModify ctx recvExpr name args
    -- e.to_string() は String の書き込み（compileAggregateInto）でのみ使える
    _ | resultTy == TOwnedStr -> failC ("String cannot be used as a value: " ++ name)
    -- s.as_str()（String の先頭の2つの値が、中身を指す &str になる）
    _ | name == "as_str" -> strValue
    -- s.as_ptr()（&str の先頭ポインタ。変数なら先頭のスロットだけを読み、それ以外は評価して長さを捨てる）
    (Var x, TStr) | name == "as_ptr", Just (LLocal off, _) <- lookupVar x (ctxEnv ctx) -> pure [Load W64 off]
    (_, TStr) | name == "as_ptr" -> (++ [IPop]) <$> strValue
    -- s.as_bytes()（&str と &[u8] は同じ表現なので、2スロットの値をそのまま使う。docs/step071.md 1.2）
    (_, TStr) | name == "as_bytes" -> strValue
    -- s.is_char_boundary(i)（受け手 → 引数の順に評価する）
    (_, TStr) | name == "is_char_boundary" -> (++ [IStrBoundary]) <$> compileStrAndArgs ctx recvExpr TUsize args
    -- s.find(t) の位置（受け手 → 引数の順に評価する）
    (_, TStr) | name == "$find" -> (++ [ICall strFindSym 4 1]) <$> compileStrAndArgs ctx recvExpr TStr args
    -- 変数なら評価の必要が無い（スライス・&str は長さのスロットだけを読む）
    (Var x, _) | slotCount recvTy == 2, Just (LLocal off, _) <- lookupVar x (ctxEnv ctx) -> pure [Load W64 (off + 8)]
    (Var _, TArray _ n) -> pure [Push n]
    (_, TStr) -> (++ [INip]) <$> strValue
    (_, _) | slotCount recvTy == 2 -> (++ [INip]) <$> compileExprTyped ctx recvTy recv
    -- \*p（p: &[T; N]）は p を評価する
    (Deref e, TArray elemTy n) -> (++ [IPop, Push n]) <$> compileExprTyped ctx (TPtr (TArray elemTy n)) e
    -- 配列のフィールド s.x・要素が配列の a[i] はアドレスを計算して捨てる（途中の式の評価・添字の範囲の検査のため）。
    -- 一時値（f()・[1, 2] など）は一時領域へ作って捨てる（式の評価のため。docs/step057.md 1.6）
    (_, TArray _ n) -> (++ [IPop, Push n]) . fst <$> aggregateAddr ctx recvTy recv
    (_, TPtr (TArray _ n)) -> (++ [IPop, Push n]) <$> compileExprTyped ctx recvTy recv
    _ -> failC ("no method named " ++ name ++ " for type " ++ typeName recvTy)
-- 配列リテラルは配列の書き込み（compileAggregateInto）でのみ使える
compileExprTyped _ _ (ArrayLit _) = failC "array literal can only be used to initialize a let variable"
compileExprTyped _ _ (ArrayRepeat _ _) = failC "array literal can only be used to initialize a let variable"
-- [let ]xxx = { stmts; e };（値は末尾式。期待型はそのまま末尾式へ伝播する）
compileExprTyped ctx expected (Block body) = compileBlock ctx expected body
-- [let ]xxx = if c { e1 } else { e2 };（値は選ばれた分岐の末尾式。期待型はそのまま各分岐の末尾式へ伝播する）。
-- 期待型が () なら、値を積まない if の後に () を1つ積む（各分岐で () を積むより短く、文だった頃の生成コードと同じになる）
compileExprTyped ctx TUnit e@(If _ _) = (++ [Push 0]) <$> compileUnitExpr ctx e
compileExprTyped ctx expected (If branches maybeElse) = compileIf ctx (compileBlock ctx expected) branches maybeElse
-- [let ]xxx = match e { ... };
compileExprTyped ctx expected (Match scrutinee arms) = lift (lowerMatch (ctxDecls ctx) (ctxEnv ctx) scrutinee arms) >>= compileExprTyped ctx expected
-- [let ]xxx = while c { ... };（値は常に ()。ループを抜けた後に () を積む）
compileExprTyped ctx expected (While cond body)
  | expected /= TUnit = failC ("type mismatch: expected " ++ typeName expected ++ ", found ()")
  | otherwise = (++ [Push 0]) <$> compileWhile ctx cond body
-- [let ]xxx = for i in a..b { ... };（while と同じ）
compileExprTyped ctx expected e@(For {})
  | expected /= TUnit = failC ("type mismatch: expected " ++ typeName expected ++ ", found ()")
  | otherwise = (++ [Push 0]) <$> compileUnitExpr ctx e

-- バイト文字列リテラルの型 &[u8; N]
byteStrType :: [Int] -> Type
byteStrType bytes = TPtr (TArray (TyInt Unsigned W8) (length bytes))

-- 文字列を UTF-8 のバイト列にする（ソースは UTF-8 で読み、文字列リテラルは Unicode の文字列で持っている）
utf8Bytes :: String -> [Int]
utf8Bytes = concatMap (encode . fromEnum)
  where
    encode c
      | c < 0x80 = [c]
      | c < 0x800 = [0xC0 + c `div` 64, cont c]
      | c < 0x10000 = [0xE0 + c `div` 4096, cont (c `div` 64), cont c]
      | otherwise = [0xF0 + c `div` 262144, cont (c `div` 4096), cont (c `div` 64), cont c]
    -- 継続バイト（下位6bit）
    cont c = 0x80 + c `mod` 64

-- 整数リテラルの範囲の検査。範囲外の値をそのまま積むと正規形にならず、比較などの結果が誤る（docs/step067.md）。
-- 検査を通った値は、fromInteger で Int のビットパターンにできる（u64 の最大値は -1 になる）
checkLiteralRange :: Type -> Integer -> Either String ()
checkLiteralRange ty n = case intRepr ty of
  Just (sg, w) | n < lo || n > hi -> Left ("literal out of range for " ++ typeName ty ++ ": " ++ show n)
    where
      bits = 8 * widthBytes w
      (lo, hi) = case sg of
        Signed -> (negate (2 ^ (bits - 1)), 2 ^ (bits - 1) - 1)
        Unsigned -> (0, 2 ^ bits - 1)
  _ -> Right ()

-- 整数型（usize を含む）かどうか
-- C の関数の戻り値を 64bit の正規形へ揃える命令。SysV ABI では型の幅より上のビットが不定
-- （int は %eax、_Bool は %al だけが意味を持ち、void は %rax 自体が不定）
externRetFixup :: Type -> [Instr]
externRetFixup ty = case intRepr ty of
  Just (Signed, W32) -> [ISext32]
  Just (Unsigned, W32) -> [IZext32]
  Just (_, W8) -> [IZext8]
  Just _ -> []
  Nothing -> case ty of
    TBool -> [IZext8]
    TUnit -> [IPop, Push 0]
    _ -> []

isIntType :: Type -> Bool
isIntType ty = maybe False (const True) (intRepr ty)

-- 二項算術演算の共通処理（expected は整数型でなければならず、両辺に一様伝播させる）
compileArith :: Ctx -> Type -> Expr -> Expr -> (Signedness -> Width -> [Instr]) -> CompileM [Instr]
compileArith ctx expected l r opInstrs =
  case intRepr expected of
    Nothing -> failC ("type mismatch: expected " ++ typeName expected ++ ", found arithmetic expression")
    Just (sg, w) -> do
      li <- compileExprTyped ctx expected l
      ri <- compileExprTyped ctx expected r
      pure (li ++ ri ++ opInstrs sg w)

-- ビット演算 & | ^ の共通処理。bool どうしなら、型推論（inferTyOf）が専用のエラーにする
compileBitwise :: Ctx -> Type -> Expr -> Expr -> Expr -> Instr -> CompileM [Instr]
compileBitwise ctx expected e l r instr = do
  when (expected == TBool) $ () <$ lift (inferType (ctxDecls ctx) (ctxEnv ctx) e)
  compileArith ctx expected l r (\_ _ -> [instr])

-- 範囲 base[start..end] の、基底の先頭アドレス・長さ・開始・終了（省略なら無し）を積む命令列。
-- &str・String は添字の基底（arrayBase）にならないので、値の2スロットを積む（ポインタは1段だけ参照外しする）
rangeOperands :: Ctx -> Bool -> Expr -> Maybe Expr -> Maybe (RangeEnd, Expr) -> CompileM (SliceUnit, BaseLen, [Instr])
rangeOperands ctx isStr base start end
  | any mayHaveEffects bounds && inHeapBuf (ctxDecls ctx) (ctxEnv ctx) place = do
      (pinInstrs, ctx', place') <- pinPlace ctx place
      (boundInstrs, ctx'') <- foldM bindPin (pinInstrs, ctx') ([("$start", TUsize, e) | Just e <- [start]] ++ [("$end", TUsize, e) | Just (_, e) <- [end]])
      (unit, baseLen, instrs) <- rangeOperands ctx'' isStr (fromMaybe base (placeBase place')) (Var "$start" <$ start) ((Var "$end" <$) <$> end)
      pure (unit, baseLen, boundInstrs ++ instrs)
  where
    bounds = maybeToList start ++ maybeToList (snd <$> end)
    -- 基底の中の場所（添字のリテラルは隠し変数に取らない）
    place = Index base (Lit 0)
rangeOperands ctx isStr base start end = do
  (unit, baseLen, baseInstrs, cursor) <-
    if isStr
      then (SliceStr,DynLen,,ctxCursor ctx) <$> compileStrValue ctx base
      else (\(elemTy, len, instrs, cur) -> (SliceElems (stackBytes (ctxStructs ctx) elemTy), len, instrs, cur)) <$> arrayBase ctx Nothing base
  let lenInstrs = case baseLen of
        StaticLen len -> [Push len]
        _ -> []
  (unit,baseLen,) <$> compileBounds ctx {ctxCursor = cursor} baseLen (baseInstrs ++ lenInstrs) (fromMaybe (Lit 0) start : maybeToList (snd <$> end))

-- 基底（arrayBase の返す命令列）に続けて、添字・範囲の端（usize）を積む。Vec なら、先頭アドレスと長さを読んでから続ける
compileBounds :: Ctx -> BaseLen -> [Instr] -> [Expr] -> CompileM [Instr]
compileBounds ctx baseLen baseInstrs bounds = (base ++) . concat <$> mapM (compileExprTyped ctx TUsize) bounds
  where
    base = case baseLen of
      VecLen -> loadHeapView baseInstrs
      _ -> baseInstrs

-- 場所 place が、String・Vec の領域の中（v[i]・v[i].x・s.v[i][j] など）か。領域を持つのが一時値なら、ほかから伸長されないので除く。
-- 途中でポインタ・スライスの値を読むなら、その先は領域の中ではない
inHeapBuf :: Decls -> Env -> Expr -> Bool
inHeapBuf decls env = isJust . heapBufOf decls env

-- 場所 place を領域の中に持つ String・Vec（か、そのポインタ）の式
heapBufOf :: Decls -> Env -> Expr -> Maybe Expr
heapBufOf decls env place = do
  base <- placeBase place
  ty <- either (const Nothing) id (inferMaybeType decls env base)
  case ty of
    TPtr t | isHeapBuf t -> Just base
    _
      | isHeapBuf ty -> if isPlaceExpr base && not (isTemporaryPart decls env base) then Just base else Nothing
      | isAggregate ty -> heapBufOf decls env base
      | otherwise -> Nothing

-- 場所 place の中の添字とポインタを、左から順に隠し変数へ取っておく。戻り値は (隠し変数の (名前, 型, 値) の列, 隠し変数で書き直した場所)。
-- 領域の中の場所のアドレスは、同じ式の残り（添字・範囲の端・比較の右辺など）の中での追記で領域が移ると使えなくなる。
-- 取っておいたものと残りをすべて評価してから、書き直した場所のアドレスを求める（docs/architecture.md の「式の途中で領域が移る場合」）
pinnedPlace :: Decls -> Env -> Expr -> ([(String, Type, Expr)], Expr)
pinnedPlace decls env = go 0
  where
    go n place = case place of
      Index base idx ->
        let (binds, base') = goBase n base
            (bind, idx') = pinAs (n + length binds) TUsize idx
         in (binds ++ bind, Index base' idx')
      Field base field -> (`Field` field) <$> goBase n base
      Deref e | Right (Just ty) <- inferMaybeType decls env e -> Deref <$> pinAs n ty e
      _ -> ([], place)
    goBase n base = case inferMaybeType decls env base of
      Right (Just ty) | not (isAggregate ty) -> pinAs n ty base
      _ -> go n base
    pinAs :: Int -> Type -> Expr -> ([(String, Type, Expr)], Expr)
    pinAs n ty e
      | isJust (literalIndex e) = ([], e)
      | otherwise = let name = "$pin" ++ show n in ([(name, ty, e)], Var name)

-- pinnedPlace の隠し変数を cursor の下に置く。戻り値は (隠し変数へ格納する命令列, 後に使う Ctx, 書き直した場所)
pinPlace :: Ctx -> Expr -> CompileM ([Instr], Ctx, Expr)
pinPlace ctx place = (\(instrs, ctx') -> (instrs, ctx', place')) <$> foldM bindPin ([], ctx) binds
  where
    (binds, place') = pinnedPlace (ctxDecls ctx) (ctxEnv ctx) place

bindPin :: ([Instr], Ctx) -> (String, Type, Expr) -> CompileM ([Instr], Ctx)
bindPin (acc, ctx) (name, ty, e) = do
  instrs <- compileExprTyped ctx ty e
  let off = ctxCursor ctx - 8 * slotCount ty
  pure (acc ++ instrs ++ storeLocal ty off, ctx {ctxCursor = off, ctxEnv = insertVar name (LLocal off, ty) (ctxEnv ctx)})

-- シフト << >> の共通処理。シフト量は左辺と違う整数型でもよい（型の決まらないリテラルは i64）。
-- リテラルのシフト量が左辺の型の幅の範囲外なら、コンパイル時にエラーにする
compileShift :: Ctx -> Type -> Expr -> Expr -> (Signedness -> Width -> [Instr]) -> CompileM [Instr]
compileShift ctx expected l r opInstrs =
  case intRepr expected of
    Nothing -> failC ("type mismatch: expected " ++ typeName expected ++ ", found arithmetic expression")
    Just (sg, w) -> do
      li <- compileExprTyped ctx expected l
      amountTy <- lift (inferType (ctxDecls ctx) (ctxEnv ctx) r)
      unless (isIntType amountTy) $ failC ("shift amount must be an integer, found " ++ typeName amountTy)
      ri <- compileExprTyped ctx amountTy r
      case literalAmount r of
        Just n | not (validShiftAmount w n) -> failC ("shift amount out of range for " ++ typeName expected ++ ": " ++ show n)
        _ -> pure (li ++ ri ++ opInstrs sg w)
  where
    literalAmount (Lit n) = Just (fromInteger n)
    literalAmount (LitTyped n _) = Just (fromInteger n)
    literalAmount (Neg e) = negate <$> literalAmount e
    literalAmount _ = Nothing

-- シフト量 n が、幅 w の値のシフト量として範囲内（0 以上、ビット数未満）か
validShiftAmount :: Width -> Int -> Bool
validShiftAmount w n = n >= 0 && n < 8 * widthBytes w

-- 比較演算の共通処理（結果は常にbool。被演算子の型は expected とは独立に推論する）。
-- allowBool が False（大小比較）なら bool 同士・() 同士の比較を不可とする
compileCompare :: Ctx -> Type -> Expr -> Expr -> Bool -> (Type -> Instr) -> CompileM [Instr]
compileCompare ctx expected l r allowBool cmp
  | expected /= TBool = failC ("type mismatch: expected " ++ typeName expected ++ ", found bool")
  | otherwise = do
      opTy <- lift (operandType (ctxDecls ctx) (ctxEnv ctx) l r)
      case opTy of
        TBool | not allowBool -> failC "type mismatch: expected i32 or i64, found bool"
        TUnit | not allowBool -> failC "type mismatch: expected i32 or i64, found ()"
        TEnum _ _ | not allowBool -> failC "enums can only be compared with == and !="
        -- 要素の &str・スライス・String は、バイトで比べると中身でなくアドレスの比較になるので比べられない（docs/step077.md 1.3）
        _
          | Just elemTy <- comparedElemType opTy,
            slotCount elemTy > 1 || isHeapBuf elemTy ->
              failC ("cannot compare " ++ typeName opTy ++ " (elements of type " ++ typeName elemTy ++ " cannot be compared)")
        -- Rust で #[derive(PartialEq)] を付けない構造体と同じく比べられない（構造体を要素に持つ配列も）
        _
          | leafTy <- fromMaybe opTy (comparedElemType opTy),
            isStructLike leafTy -> failC $ case leafTy of
              TOption _ -> "cannot compare " ++ typeName leafTy
              TDataEnum name _ -> "cannot compare enums with values: " ++ name
              _ -> "cannot compare structs"
        -- 配列は要素ごとに比べる（== と != だけ。Rust の辞書式の大小比較は扱わない）
        TArray _ _
          | not allowBool -> failC "arrays can only be compared with == and !="
          | otherwise -> compileArrayCompare ctx opTy l r (cmp opTy)
        -- スライスは長さと要素を比べる（配列と同じく == と != だけ）
        TSlice elemTy
          | not allowBool -> failC "slices can only be compared with == and !="
          | otherwise -> operands opTy [ISliceEq (stackBytes (ctxStructs ctx) elemTy), Push 1, cmp opTy]
        TVec elemTy
          | not allowBool -> failC "Vec can only be compared with == and !="
          | otherwise -> do
              (pinInstrs, operandInstrs) <- viewOperands (\ctx' e -> loadHeapView <$> vecAddr ctx' opTy e)
              pure (pinInstrs ++ operandInstrs ++ [ISliceEq (stackBytes (ctxStructs ctx) elemTy), Push 1, cmp opTy])
        -- &str の大小比較は、比べた結果（-1・0・1）と 0 を比べる
        TStr
          | allowBool -> do
              (pinInstrs, operandInstrs) <- viewOperands compileStrValue
              pure (pinInstrs ++ operandInstrs ++ [ISliceEq 1, Push 1, cmp opTy])
          | otherwise -> do
              (pinInstrs, operandInstrs) <- viewOperands compileStrValue
              -- 左右を入れ替えて積んだときは、0 との比較も左右を入れ替える
              pure $
                if mayMoveUnder ctx l r
                  then pinInstrs ++ [Push 0] ++ operandInstrs ++ [IStrCmp, cmp opTy]
                  else operandInstrs ++ [IStrCmp, Push 0, cmp opTy]
        _ -> operands opTy [cmp opTy]
  where
    -- 両辺の値を左から順に積み、比べる命令列を続ける
    operands opTy instrs = do
      li <- compileExprTyped ctx opTy l
      ri <- compileExprTyped ctx opTy r
      pure (li ++ ri ++ instrs)
    -- 中身を指す2スロットを compileView で積む。左辺を後にするとき（mayMoveUnder）は、右辺・左辺の順に積む
    viewOperands compileView
      | mayMoveUnder ctx l r = do
          (pinInstrs, ctx', l') <- pinPlace ctx l
          ri <- compileView ctx' r
          li <- compileView ctx' l'
          pure (pinInstrs, ri ++ li)
      | otherwise = do
          li <- compileView ctx l
          ri <- compileView ctx r
          pure ([], li ++ ri)

-- 場所 l が String・Vec（か、そのポインタ）か、その領域の中の配列で、後で評価する式 r の中で領域が移りうるか。
-- そのときは、l のアドレスを r の後で求める
mayMoveUnder :: Ctx -> Expr -> Expr -> Bool
mayMoveUnder ctx l r = mayHaveEffects r && isPlaceExpr l && not (isTemporaryPart decls env l) && (isOwner || inHeapBuf decls env l)
  where
    decls = ctxDecls ctx
    env = ctxEnv ctx
    isOwner = case inferMaybeType decls env l of
      Right (Just (TPtr ty)) -> isHeapBuf ty
      Right (Just ty) -> isHeapBuf ty
      _ -> False

-- for でたどっている String を変更しようとしていればエラーとする（docs/step079.md 1.7・step081.md 1.5）。
-- place は変更する値の場所か、そのアドレスの式。一方が他方と同じか、他方を含むときに当たる
checkNotIterating :: Ctx -> Expr -> CompileM ()
checkNotIterating ctx place = case placePath ctx place of
  Just path | (iterated : _) <- filter (overlaps path) (ctxIterating ctx) -> failC ("cannot modify " ++ showPath path ++ " while iterating over " ++ (if showPath path == showPath iterated then "it" else showPath iterated))
  _ -> pure ()
  where
    overlaps (PlacePath loc _ steps) (PlacePath loc' _ steps') = loc == loc' && and (zipWith (==) steps steps')

-- s.push_str(t)・s.push(c)・s.pop() の末尾の文字。受け手の String のアドレス → 引数の順に評価し、ランタイムの関数を呼ぶ。
-- 追記の関数の返す 0 を () とする
compileModify :: Ctx -> Expr -> String -> [Expr] -> CompileM [Instr]
compileModify ctx recv name args = do
  recvTy <- lift (inferType decls env recv)
  checkModifiable ctx recvTy recv
  if isHeapBuf recvTy && any mayHaveEffects args && inHeapBuf decls env recv
    then do
      -- 受け手が Vec の領域の中にあれば、実引数の中での追記に備えて、アドレスは実引数の後で求める（docs/step088.md 1.5）
      (pinInstrs, ctx', recv') <- pinPlace ctx recv
      (pinInstrs ++) <$> modifyLast ctx' recvTy recv'
    else modifyFirst recvTy
  where
    decls = ctxDecls ctx
    env = ctxEnv ctx
    pushSize = stackBytes (ctxStructs ctx)
    pushArg ctx' off elemTy = concat <$> mapM (writeValue ctx' {ctxCursor = off} (DestLocal off) 0 elemTy) args
    appendOne off elemTy = [LoadAddr off, Push 1, Push (pushSize elemTy), ICall bufAppendSym 4 1]
    vecElem recvTy = if isVecRecv recvTy then sliceElemType recvTy else Nothing
    modifyFirst recvTy = do
      (recvInstrs, cursor) <-
        if isHeapBuf recvTy
          then aggregateAddr ctx recvTy recv
          else (,ctxCursor ctx) <$> compileExprTyped ctx recvTy recv
      let compileArg ty = concat <$> mapM (compileExprTyped ctx {ctxCursor = cursor} ty) args
      case name of
        -- v.push(x) は、x を一時領域に作り、1要素の並びとして追記する。x はビットのまま移る（docs/step088.md 1.3）
        _ | Just elemTy <- vecElem recvTy -> do
          let off = cursor - pushSize elemTy
          arg <- pushArg ctx off elemTy
          pure (recvInstrs ++ arg ++ appendOne off elemTy)
        "$pop" -> pure (recvInstrs ++ [ICall strPopSym 1 1])
        "push" -> (\arg -> recvInstrs ++ arg ++ [ICall strPushSym 2 1]) <$> compileArg TChar
        _ -> (\arg -> recvInstrs ++ arg ++ appendBytes) <$> compileArg TStr
    modifyLast ctx' recvTy recv' = case vecElem recvTy of
      Just elemTy -> do
        let off = ctxCursor ctx' - pushSize elemTy
        arg <- pushArg ctx' off elemTy
        recvInstrs <- fst <$> aggregateAddr ctx' {ctxCursor = off} recvTy recv'
        pure (arg ++ recvInstrs ++ appendOne off elemTy)
      Nothing -> do
        (argInstrs, ctx'') <- foldM bindPin ([], ctx') [("$arg", if name == "push" then TChar else TStr, arg) | arg <- args]
        (argInstrs ++) <$> compileModify ctx'' recv' name [Var "$arg"]

-- String・Vec を書き換えるメソッドの受け手 recv（型 recvTy）が、一時値でも、for でたどっているものでもないことを検査する
checkModifiable :: Ctx -> Type -> Expr -> CompileM ()
checkModifiable ctx recvTy recv = do
  when (isHeapBuf recvTy && (not (isPlaceExpr recv) || isTemporaryPart (ctxDecls ctx) (ctxEnv ctx) recv)) $
    failC "cannot modify a temporary value"
  checkNotIterating ctx recv

-- Vec（型 vecTy）か、そのポインタの式 e の、Vec のアドレスを積む命令列。一時値は一時領域へ作り、文などの終わりで解放する
vecAddr :: Ctx -> Type -> Expr -> CompileM [Instr]
vecAddr ctx vecTy e = do
  ty <- lift (inferMaybeType (ctxDecls ctx) (ctxEnv ctx) e)
  case ty of
    Just (TPtr _) -> compileExprTyped ctx (TPtr vecTy) e
    _ -> fst <$> aggregateAddr ctx vecTy e

-- push() 以外の、要素の型が elemTy の Vec のメソッド
compileVecMethod :: Ctx -> Expr -> Type -> String -> CompileM [Instr]
compileVecMethod ctx recv elemTy name = do
  addr <- vecAddr ctx (TVec elemTy) recv
  let lenAddr = case addr of
        [LoadAddr off] -> [LoadAddr (off + 8)]
        _ -> addr ++ addOffset 8
      len = case lenAddr of
        [LoadAddr off] -> [Load W64 off]
        _ -> lenAddr ++ [LoadInd W64]
  case name of
    "len" -> pure len
    "as_slice" -> pure (loadHeapView addr)
    -- 受け手は隠し変数なので、2回評価してよい
    "$shrink" -> pure (len ++ [Push 1, ISub W64] ++ lenAddr ++ [StoreInd W64, Push 0])
    "$end" -> pure (addr ++ [LoadInd W64] ++ len ++ [Push (stackBytes (ctxStructs ctx) elemTy), IMul W64, IAdd W64])
    _ -> failC ("no method named " ++ name ++ " for type " ++ typeName (TVec elemTy))

-- &str・String・&String・&&str の式の中身を、&str の2スロットとして積む（比較・メソッドの受け手・部分文字列の基底 用）。
-- 一時値の String は一時領域へ作り、文などの終わりで解放する
compileStrValue :: Ctx -> Expr -> CompileM [Instr]
compileStrValue ctx e = do
  ty <- lift (inferMaybeType (ctxDecls ctx) (ctxEnv ctx) e)
  case ty of
    Just TOwnedStr -> loadHeapView . fst <$> aggregateAddr ctx TOwnedStr e
    Just (TPtr TOwnedStr) -> loadHeapView <$> compileExprTyped ctx (TPtr TOwnedStr) e
    Just (TPtr TStr) -> compileExprTyped ctx TStr (Deref e)
    _ -> compileExprTyped ctx TStr e

-- 文字列のメソッドの受け手の2スロット、型 argTy の実引数の順に積む。受け手の領域が実引数の評価の中で移りうるときは、
-- 実引数を隠し変数に取っておき、受け手を後で読む
compileStrAndArgs :: Ctx -> Expr -> Type -> [Expr] -> CompileM [Instr]
compileStrAndArgs ctx recv argTy args
  | [arg] <- args,
    mayMoveUnder ctx recv arg = do
      (pinInstrs, ctx', recv') <- pinPlace ctx recv
      (argInstrs, ctx'') <- bindPin (pinInstrs, ctx') ("$arg", argTy, arg)
      (argInstrs ++) <$> compileStrAndArgs ctx'' recv' argTy [Var "$arg"]
  | otherwise = do
      recvInstrs <- compileStrValue ctx recv
      argInstrs <- concat <$> mapM (compileExprTyped ctx argTy) args
      pure (recvInstrs ++ argInstrs)

-- String・Vec のアドレスを積む命令列を、中身を指す &str・スライス（先頭の2つの値）を積む命令列にする
loadHeapView :: [Instr] -> [Instr]
loadHeapView [LoadAddr off] = loadLocal TStr off
loadHeapView instrs = instrs ++ loadInd TStr

-- 配列・スライスの比較で実際に比べる値の型（入れ子の配列なら最も内側の要素）。配列・スライス・Vec でなければ Nothing
comparedElemType :: Type -> Maybe Type
comparedElemType (TArray elemTy _) = Just (arrayLeafType elemTy)
comparedElemType (TSlice elemTy) = Just (arrayLeafType elemTy)
comparedElemType (TVec elemTy) = Just (arrayLeafType elemTy)
comparedElemType _ = Nothing

-- 配列の（入れ子なら最も内側の）要素の型。配列でなければその型
arrayLeafType :: Type -> Type
arrayLeafType (TArray elemTy _) = arrayLeafType elemTy
arrayLeafType ty = ty

-- 配列どうしの比較（== / !=）。左辺・右辺のアドレスを積み、全体をまとめてバイトで比べる。最後に 1 と比べる（finalCmp）。
-- 比較できる型の値にはパディングが無く、等しい値は同じバイト列になる（docs/step075.md 1.3）
compileArrayCompare :: Ctx -> Type -> Expr -> Expr -> Instr -> CompileM [Instr]
compileArrayCompare ctx arrTy l r finalCmp
  | mayMoveUnder ctx l r = do
      (pinInstrs, ctx', l') <- pinPlace ctx l
      (addrR, cursorR) <- aggregateOperand ctx' arrTy r
      (addrL, _) <- aggregateOperand ctx' {ctxCursor = cursorR} arrTy l'
      pure (pinInstrs ++ addrR ++ addrL ++ compareInstrs)
  | otherwise = do
      (addrL, cursorL) <- aggregateOperand ctx arrTy l
      -- 右辺は左辺の一時領域の下でコンパイルし、左辺の一時領域を壊さない
      (addrR, _) <- aggregateOperand ctx {ctxCursor = cursorL} arrTy r
      pure (addrL ++ addrR ++ compareInstrs)
  where
    compareInstrs = [IMemEq (stackBytes (ctxStructs ctx) arrTy), Push 1, finalCmp]

-- 配列の比較のオペランド・コピー元の (先頭アドレスを積む命令列, 後に使う cursor) を返す。
--   a・*e・a[i]・s.x（配列・構造体がある場所）→ その場所のアドレス（1回だけ計算する）
--   配列・構造体のリテラル、配列・構造体を返すブロック・if、関数呼び出し
--                         → 一時領域へ書き込み（aggregateTemp）、そのアドレス
-- それ以外は compileExprTyped に渡し、従来のエラーにする
aggregateOperand :: Ctx -> Type -> Expr -> CompileM ([Instr], Int)
aggregateOperand ctx ty e = case e of
  Var name
    | Just (LLocal off, varTy) <- lookupVar name (ctxEnv ctx), varTy == ty -> pure ([LoadAddr off], ctxCursor ctx)
    | Just (LStatic sym, varTy) <- lookupVar name (ctxEnv ctx), varTy == ty -> pure ([LoadGlobalAddr sym], ctxCursor ctx)
  -- 一時値の一部（f().a など）なら、返る cursor は読み終えるまで壊してはいけない一時領域の下
  Deref _ -> compilePlaceAddr ctx ty e
  Index _ _ -> compilePlaceAddr ctx ty e
  Field _ _ -> compilePlaceAddr ctx ty e
  Add _ _ | ty == TOwnedStr -> aggregateTemp ctx ty e
  _ | isAggregateLiteral e || isBlockOrIf e || isCall e -> aggregateTemp ctx ty e
  PathVar _ _ -> aggregateTemp ctx ty e
  MethodCall recv "$take" [] -> (,ctxCursor ctx) <$> compileVecMethod ctx recv ty "$end"
  _ -> compileExprTyped ctx ty e >> failC ("array cannot be used as a value: " ++ show e)

-- 配列の式の値を cursor の下の一時領域へ書き込む。戻り値は aggregateOperand と同じ。
-- ヒープを持つ型は、文の終わりで解放するまで上書きされない領域（allocTemp）に作る
aggregateTemp :: Ctx -> Type -> Expr -> CompileM ([Instr], Int)
aggregateTemp ctx ty e | ownsHeap (ctxStructs ctx) ty = do
  off <- allocTemp ctx ty
  instrs <- compileAggregateInto ctx ty (DestLocal off) e
  pure (instrs ++ [LoadAddr off], ctxCursor ctx)
aggregateTemp ctx ty e = do
  let off = ctxCursor ctx - stackBytes (ctxStructs ctx) ty
  instrs <- compileAggregateInto ctx {ctxCursor = off} ty (DestLocal off) e
  pure (instrs ++ [LoadAddr off], off)

-- 型 ty の値がある場所（*e・a[i]・s.x）の (アドレスを積む命令列, 後に使う cursor)
compilePlaceAddr :: Ctx -> Type -> Expr -> CompileM ([Instr], Int)
compilePlaceAddr ctx ty place = do
  (placeTy, instrs, cursor) <- addressOf ctx (Just ty) place
  when (placeTy /= ty) $ failC ("type mismatch: expected " ++ typeName ty ++ ", found " ++ typeName placeTy)
  pure (instrs, cursor)

-- 実引数を左から順にコンパイルする。配列・構造体の実引数は cursor の下の一時領域に写しを作ってその先頭アドレスを積み、
-- 後の実引数はその下を cursor にする（後の実引数の評価が写しを壊さないように。docs/step050.md 1.1）
-- 後の実引数が return などで抜けうるときは、抜けるときに解放できるよう、ヒープを持つ型の写しを一時値の領域（allocTemp）に作る。
-- 渡した値は呼ばれた関数が解放するので、呼び出しの後で容量を 0 にする。戻り値は (実引数を積む命令列, 呼び出しの後の命令列)
compileCallArgs :: Ctx -> [Type] -> [Expr] -> CompileM ([Instr], [Instr])
compileCallArgs ctx paramTys args = (\(_, acc, after) -> (acc, after)) <$> foldM compileArg (ctxCursor ctx, [], []) (zip3 paramTys args (drop 1 (tails args)))
  where
    structs = ctxStructs ctx
    compileArg (cursor, acc, after) (ty, arg, rest)
      | ownsHeap structs ty && any mayExit rest = do
          off <- allocTemp ctx ty
          instrs <- compileAggregateInto ctx {ctxCursor = cursor} ty (DestLocal off) arg
          pure (cursor, acc ++ instrs ++ [LoadAddr off], after ++ clearLocal ctx ty off)
      | isAggregate ty = do
          let off = cursor - stackBytes structs ty
          instrs <- compileAggregateInto ctx {ctxCursor = off} ty (DestLocal off) arg
          pure (off, acc ++ instrs ++ [LoadAddr off], after)
      | otherwise = do
          instrs <- compileExprTyped ctx {ctxCursor = cursor} ty arg
          pure (cursor, acc ++ instrs, after)

-- 配列・構造体の式の値を、書き込み先 dest へ書き込む命令列を作る（docs/step048.md 1.1・step051.md 1.3）。
-- 書き込み先は、ソース上の名前から読み書きされない領域に限る：ローカルの領域 DestLocal off（宣言中の let の変数・
-- 名前の無い一時領域。ctx の cursor は off 以下でなければならない）か、配列・構造体を返す fn の戻り先 DestIndirect。
--   配列リテラル         → 要素ごとに書き込み先へ格納（compileArrayLit）
--   ブロック { stmts; e } → 新しいスコープで stmts をコンパイルし、末尾式 e を書き込み先へ書き込む
--   if                   → 各分岐の本体をブロックとして書き込み先へ書き込む（else が無ければ () なので型エラー）
--   構造体リテラル       → フィールドごとに書き込み先へ格納（compileStructLit）
--   配列・構造体を返す fn の呼び出し → 書き込み先を戻り先として渡して呼ぶ（compileAggregateCall）
--   String::new()・String::from(e)・e.to_string() → 書き込み先に String を作る（compileNewString）
--   列挙子 E::V・E::V(a, b) → 書き込み先にタグと値を格納（compileVariant）
--   Vec::new()・Vec::from(e) → 書き込み先に Vec を作る（compileNewVec）
--   s.get(a..b)          → 書き込み先にタグと &str・スライスを格納（ISliceGet）
--   ほかの式へ置き換えるメソッド（o.unwrap() など） → 置き換えた式を書き込み先へ書き込む
--   文字列の連結 a + b   → 書き込み先に a の String を作り、b を追記する（compileConcat）
--   それ以外             → コピー（compileAggregateCopy）で書き込み先へ写す
compileAggregateInto :: Ctx -> Type -> AggregateDest -> Expr -> CompileM [Instr]
compileAggregateInto = compileAggregateMoving []

-- compileAggregateInto と同じ。ただし movable は、式を評価した直後に無くなる、ヒープを持つ型の変数（オフセットと型）で、
-- 値がその変数そのもの（ブロック・if の末尾式を含む）なら、複製せずに写して変数の容量を 0 にする（docs/step080.md 1.4）
compileAggregateMoving :: [(Int, Type)] -> Ctx -> Type -> AggregateDest -> Expr -> CompileM [Instr]
compileAggregateMoving movable ctx ty dest e = case e of
  Var name
    | Just (LLocal off, varTy) <- lookupVar name (ctxEnv ctx), varTy == ty, (off, ty) `elem` movable -> moveLocal ctx ty off dest
  Block body@(stmts, _) | isNeverBody body -> compileNeverBody ctx stmts
  Block (stmts, tailExpr) -> do
    (env', cursor', instrs) <- compileStmtsFrom ctx {ctxEnv = Map.empty : ctxEnv ctx} stmts
    -- Some(&s) のように、ブロックの中の String を指す値を外へ出す形（compileBlock の検査と同じ）
    case ty of
      TOption _ -> lift (checkNoBlockRef (ctxDecls ctx) env' tailExpr)
      _ -> pure ()
    tailInstrs <- withTemps ctx (compileAggregateMoving (movable ++ concatMap (ownedVars ctx) (take 1 env')) ctx {ctxEnv = env', ctxCursor = cursor'} ty dest tailExpr)
    (\drops -> instrs ++ tailInstrs ++ drops) <$> dropScope ctx env'
  If branches maybeElse -> compileIf ctx (compileAggregateMoving movable ctx ty dest . Block) branches maybeElse
  Match scrutinee arms -> lift (lowerMatch (ctxDecls ctx) (ctxEnv ctx) scrutinee arms) >>= compileAggregateMoving movable ctx ty dest
  Call name args -> compileAggregateCall ctx ty dest name args
  StructLit name inits -> viaTempIfExits ctx ty dest (map snd inits) (\dest' -> compileStructLit ctx ty dest' name inits)
  PathCall "Vec" name args -> compileNewVec ctx ty dest name args
  PathCall tyName name args -> do
    valueTy <- lift (pathCallType (ctxDecls ctx) (ctxEnv ctx) tyName name args)
    if valueTy == TOwnedStr
      then compileNewString ctx ty dest (listToMaybe args)
      else viaTempIfExits ctx ty dest args (\dest' -> compileVariant ctx ty dest' tyName name args)
  PathVar enumName variant -> compileVariant ctx ty dest enumName variant []
  MethodCall recv "to_string" args -> do
    recvTy <- lift (inferMaybeType (ctxDecls ctx) (ctxEnv ctx) recv)
    _ <- lift (methodRecvType recvTy "to_string" args)
    compileNewString ctx ty dest (Just (if recvTy == Just (TPtr TStr) then Deref recv else recv))
  MethodCall recv name args | isLoweredMethod name -> compileLowered ctx ty recv name args e >>= compileAggregateMoving movable ctx ty dest
  Typed e' _ -> compileAggregateMoving movable ctx ty dest e'
  GetRange base start end | TOption viewTy <- ty -> do
    found <- lift (inferType (ctxDecls ctx) (ctxEnv ctx) e)
    when (found /= ty) $ failC ("type mismatch: expected " ++ typeName ty ++ ", found " ++ typeName found)
    (unit, _, instrs) <- rangeOperands ctx (viewTy == TStr) base start end
    -- タグ、&str・スライスの順に積まれているので、上から順に格納する
    tagAddr <- aggregateDest ctx ty dest
    valueAddr <- aggregateDest ctx ty (shiftDest (optionAlign (ctxStructs ctx) viewTy) dest)
    pure (instrs ++ [ISliceGet (fst <$> end) unit] ++ tagAddr ++ [storeInd tagType] ++ valueAddr ++ [storeInd viewTy])
  Add l r | ty == TOwnedStr -> do
    concats <- lift (isStrConcat ctx l r)
    if concats then compileConcat ctx dest l r else compileAggregateCopy ctx ty dest e
  ArrayLit es -> viaTempIfExits ctx ty dest es (\dest' -> compileArrayLit ctx ty dest' e)
  ArrayRepeat _ _ -> compileArrayLit ctx ty dest e
  _ -> compileAggregateCopy ctx ty dest e

-- 文字列 e（&str。省略なら空文字列）を複製した String を書き込み先に作る
compileNewString :: Ctx -> Type -> AggregateDest -> Maybe Expr -> CompileM [Instr]
compileNewString ctx ty dest e = do
  when (ty /= TOwnedStr) $ failC ("type mismatch: expected " ++ typeName ty ++ ", found String")
  strInstrs <- compileExprTyped ctx TStr (fromMaybe (StrLit "") e)
  destAddr <- aggregateDest ctx ty dest
  pure (strInstrs ++ destAddr ++ cloneElems 1)

-- Vec::new()・Vec::from(e)（e は配列・配列へのポインタ・スライス）の値を書き込み先に作る（docs/step087.md 1.2）
compileNewVec :: Ctx -> Type -> AggregateDest -> String -> [Expr] -> CompileM [Instr]
compileNewVec ctx ty dest name args = do
  found <- lift (inferTyOf decls (ctxEnv ctx) (PathCall "Vec" name args))
  elemTy <- case ty of
    TVec t | fitsType ty found -> pure t
    _ -> failC ("type mismatch: expected " ++ typeName ty ++ ", found " ++ typeName (defaultInferTy found))
  lift (checkTypeSize (dclStructs decls) ty)
  argTy <- mapM (fmap defaultInferTy . lift . inferTyOf decls (ctxEnv ctx)) (listToMaybe args)
  let elemSize = stackBytes structs elemTy
      heapElem = ownsHeap structs elemTy
  srcInstrs <- case args of
    [] -> pure [PushStr [], Push 0]
    (arg : _) -> do
      case fromMaybe TUnit argTy of
        -- ヒープを持つ要素は、一時領域に作った配列（変数なら複製）から、ビットのまま移す（docs/step088.md 1.3）
        TArray _ n | heapElem -> do
          let off = ctxCursor ctx - elemSize * n
          instrs <- compileAggregateInto ctx {ctxCursor = off} (TArray elemTy n) (DestLocal off) arg
          pure (instrs ++ [LoadAddr off, Push n])
        TArray _ n -> (++ [Push n]) . fst <$> aggregateOperand ctx (TArray elemTy n) arg
        TPtr (TSlice _) -> compileExprTyped ctx (TSlice elemTy) (Deref arg)
        _ -> compileExprTyped ctx (TSlice elemTy) arg
  destAddr <- aggregateDest ctx ty dest
  case argTy of
    -- スライスの要素は1つずつ複製する。スライスの2つの値は、Vec の先頭の2つと同じ表現
    Just t
      | heapElem,
        not (isArray t) -> do
          let off = ctxCursor ctx - 16
          (\clone -> srcInstrs ++ storeLocal (TSlice elemTy) off ++ clone) <$> cloneValue structs ty [LoadAddr off] destAddr
    _ -> pure (srcInstrs ++ destAddr ++ cloneElems elemSize)
  where
    decls = ctxDecls ctx
    structs = dclStructs decls
    isArray t = case t of TArray _ _ -> True; _ -> False

-- 文字列の連結 l + r（両辺は String・&String・&str）。書き込み先に l の String を作り、r を追記する。
-- l が一時値（連結・関数の戻り値など）なら、書き込み先に直接作るので複製しない（docs/step079.md 1.5）
-- r が return などで抜けうるときは、作りかけの値を解放できるよう、一時値の領域で作ってから写す（1.5）
compileConcat :: Ctx -> AggregateDest -> Expr -> Expr -> CompileM [Instr]
compileConcat ctx dest0 l r = viaTempIfExits ctx TOwnedStr dest0 [l, r] $ \dest -> do
  leftTy <- lift (inferType (ctxDecls ctx) (ctxEnv ctx) l)
  leftInstrs <-
    if leftTy == TOwnedStr
      then compileAggregateInto ctx TOwnedStr dest l
      else compileNewString ctx TOwnedStr dest (Just l)
  destAddr <- aggregateDest ctx TOwnedStr dest
  rightInstrs <- compileStrValue ctx r
  pure (leftInstrs ++ destAddr ++ rightInstrs ++ appendBytes ++ [IPop])

-- ヒープを持つ型 ty の値を、parts を順に評価しながら書き込み先に作る。2つ目以降が return などで抜けうるときは、
-- 作りかけの値を解放できるよう、一時値の領域で作ってから写す（docs/step080.md 1.5・step081.md 1.3）
viaTempIfExits :: Ctx -> Type -> AggregateDest -> [Expr] -> (AggregateDest -> CompileM [Instr]) -> CompileM [Instr]
viaTempIfExits ctx ty dest parts build
  | ownsHeap (ctxStructs ctx) ty && any mayExit (drop 1 parts) && not (isTemp dest) = do
      off <- allocTemp ctx ty
      instrs <- build (DestLocal off)
      (instrs ++) <$> moveLocal ctx ty off dest
  | otherwise = build dest
  where
    isTemp (DestLocal off) = isTempOffset off
    isTemp _ = False

-- ヒープを持つ型の代入。右辺を一時領域に作り終えてから、代入先の元の中身を解放し、写す（右辺が代入先の中身を使ってよい）。
-- 代入先のアドレスの計算が return などで抜けうるときは、右辺を一時値の領域に作る（docs/step080.md 1.5）
compileOwnedAssign :: Ctx -> Type -> AggregateDest -> Expr -> CompileM [Instr]
compileOwnedAssign ctx ty dest e = do
  let size = stackBytes (ctxStructs ctx) ty
      destExits = case dest of
        DestPlace place -> mayExit place
        _ -> False
  off <- if destExits then allocTemp ctx ty else pure (ctxCursor ctx - size)
  let ctx' = if destExits then ctx else ctx {ctxCursor = off}
  instrs <- compileAggregateInto ctx' ty (DestLocal off) e
  destAddr <- aggregateDest ctx' ty dest
  dropOld <- dropValue (ctxStructs ctx) ty
  pure (instrs ++ [LoadAddr off] ++ destAddr ++ dropOld ++ [IMemCopy size] ++ (if destExits then clearLocal ctx ty off else []))

-- オフセット off の、ヒープを持つ型の値を、複製せずに書き込み先へ移す。元の変数・一時値は、解放するものの無い状態にする
moveLocal :: Ctx -> Type -> Int -> AggregateDest -> CompileM [Instr]
moveLocal ctx ty off dest = do
  destAddr <- aggregateDest ctx ty dest
  pure ([LoadAddr off] ++ destAddr ++ [IMemCopy (stackBytes (ctxStructs ctx) ty)] ++ clearLocal ctx ty off)

-- 操作スタックの [String のアドレス, 先頭アドレス, 長さ] を取り、String の末尾に追記して 0 を積む命令列
appendBytes :: [Instr]
appendBytes = [Push 1, ICall bufAppendSym 4 1]

-- 操作スタックの [先頭アドレス, 長さ, 書き込み先のアドレス] を取り、中身を複製した String・Vec を書き込み先に作る命令列
-- （size は要素の大きさ）
cloneElems :: Int -> [Instr]
cloneElems size = [Push size, ICall bufCloneSym 4 1, IPop]

-- ヒープの領域を複製するランタイムの関数（CodeGen の bufClone）の名前。
-- 引数は 元の先頭アドレス・要素数・書き込み先・要素の大きさ で、書き込み先のアドレスを返す（docs/step078.md 1.3）
bufCloneSym :: String
bufCloneSym = ".Lbuf_clone"

-- 追記するランタイムの関数（CodeGen の bufAppend・strPush）の名前。どちらも 0 を返す（docs/step079.md 1.6）。
-- 引数は、対象のアドレス・追記元の先頭アドレス・要素数・要素の大きさ と、対象のアドレス・文字
bufAppendSym, strPushSym :: String
bufAppendSym = ".Lbuf_append"
strPushSym = ".Lstr_push"

-- String の末尾の文字を取り除くランタイムの関数（対象のアドレス → 文字。空なら 0xffffffff。docs/step086.md 1.5）と、
-- 文字列を探す関数（探される側の先頭アドレス・長さ、探す側の先頭アドレス・長さ → 位置。無ければ usize の最大値。1.6）
strPopSym, strFindSym :: String
strPopSym = ".Lstr_pop"
strFindSym = ".Lstr_find"

-- None への unwrap() のエラーを出力して終わる処理（CodeGen の unwrapError）のラベル
unwrapErrorLabel :: String
unwrapErrorLabel = ".Lunwrap_error"

-- 解放するランタイムの関数（CodeGen の bufDrop）の名前。引数は対象のアドレスで、同じアドレスを返す（docs/step080.md 1.1）
bufDropSym :: String
bufDropSym = ".Lbuf_drop"

-- 配列・構造体を返す fn の呼び出し。書き込み先のアドレスを隠し引数（第1引数）として積み、通常の実引数を続けて呼ぶ。
-- 戻ってきた戻り先のアドレス（%rax）は使わずに捨てる（docs/step051.md 1.1）
compileAggregateCall :: Ctx -> Type -> AggregateDest -> String -> [Expr] -> CompileM [Instr]
compileAggregateCall ctx ty dest name args = do
  FnSig paramTys retTy sym _ <- lift (maybe (Left ("undeclared function: " ++ name)) Right (Map.lookup name (dclSigs (ctxDecls ctx))))
  when (name == "main") $ failC "cannot call main"
  when (retTy /= ty) $ failC ("type mismatch: expected " ++ typeName ty ++ ", found " ++ typeName retTy)
  when (length paramTys /= length args) $
    failC ("wrong number of arguments for " ++ name ++ ": expected " ++ show (length paramTys) ++ ", found " ++ show (length args))
  destAddr <- aggregateDest ctx ty dest
  (argInstrs, afterCall) <- compileCallArgs ctx paramTys args
  pure (destAddr ++ argInstrs ++ [ICall sym (1 + sum (map slotCount paramTys)) 1, IPop] ++ afterCall)

-- 配列リテラルを要素ごとに書き込み先へ格納する。要素が配列なら、書き込み先をずらして compileAggregateInto で書き込む。
-- [e; N] は e を1回だけ評価して要素0へ格納し（副作用は1回のみ）、1要素ずらした位置へ前から順に写して
-- 残りの要素を埋める（写した要素が次のコピー元になる。docs/step075.md 1.2）
compileArrayLit :: Ctx -> Type -> AggregateDest -> Expr -> CompileM [Instr]
compileArrayLit ctx ty dest initExpr = do
  -- 型注釈の無いリテラル（`let a = [[0; N]; M];`）の型は、ここで初めて検査される（docs/step076.md 1.7）
  lift (checkTypeSize (ctxStructs ctx) ty)
  (elemTy, len) <- case ty of
    TArray t n -> pure (t, n)
    _ -> do
      found <- lift (inferType (ctxDecls ctx) (ctxEnv ctx) initExpr)
      failC ("type mismatch: expected " ++ typeName ty ++ ", found " ++ typeName found)
  let size = stackBytes (ctxStructs ctx) elemTy
  case initExpr of
    ArrayLit es
      | length es /= len -> lengthMismatch len (length es)
      | otherwise -> concat <$> zipWithM (\i -> writeValue ctx dest (i * size) elemTy) [0 ..] es
    ArrayRepeat e kExpr -> do
      k <- lift (evalArrayLen (ctxEnv ctx) kExpr)
      when (k /= len) $ lengthMismatch len k
      first <- writeValue ctx dest 0 elemTy e
      src <- aggregateDest ctx ty dest
      dst <- aggregateDest ctx ty (shiftDest size dest)
      (first ++)
        <$> if len == 1
          then pure []
          else
            if ownsHeap (ctxStructs ctx) elemTy
              then -- 要素ごとに中身を複製する（docs/step081.md 1.2）
                cloneValue (ctxStructs ctx) (TArray elemTy (len - 1)) src dst
              else pure (src ++ dst ++ [IMemCopy ((len - 1) * size)])
    _ -> failC "array must be initialized with an array literal"
  where
    lengthMismatch :: Int -> Int -> CompileM a
    lengthMismatch len found =
      failC ("array length mismatch: expected " ++ show len ++ ", found " ++ show found)

-- 構造体リテラルを、フィールドを書いた順に書き込み先へ格納する（docs/step053.md 0）
compileStructLit :: Ctx -> Type -> AggregateDest -> String -> [(String, Expr)] -> CompileM [Instr]
compileStructLit ctx ty dest name inits = do
  places <- lift (structLitPlaces (ctxDecls ctx) ty name inits)
  concat <$> zipWithM (\(off, fieldTy) (_, e) -> writeValue ctx dest off fieldTy e) places inits

-- 値を持つ enum の値を、書き込み先に作る。解放の関数はタグを見て値を解放するので、値の途中で抜けても
-- 作りかけの値を正しく解放できるよう、タグを先に書く（docs/step084.md 1.5）
compileVariant :: Ctx -> Type -> AggregateDest -> String -> String -> [Expr] -> CompileM [Instr]
compileVariant ctx ty dest enumName variant args = do
  (tag, valueTy, places) <- lift (variantValue (ctxDecls ctx) (ctxEnv ctx) (Just ty) enumName variant args)
  when (valueTy /= ty) $ do
    found <- lift (inferTyOf (ctxDecls ctx) (ctxEnv ctx) (if null args then PathVar enumName variant else PathCall enumName variant args))
    failC ("type mismatch: expected " ++ typeName ty ++ ", found " ++ typeName (defaultInferTy found))
  tagInstrs <- writeValue ctx dest 0 tagType (LitTyped (toInteger tag) tagType)
  (tagInstrs ++) . concat <$> zipWithM (\(off, valTy) -> writeValue ctx dest off valTy) places args

-- 型 ty の位置に書かれた構造体リテラルの、各フィールドの (オフセット, 型) を書かれた順に返す。
-- 構造体の型の一致と、フィールドの重複・未知・不足を検査する（static の初期値と共用）
structLitPlaces :: Decls -> Type -> String -> [(String, Expr)] -> Either String [(Int, Type)]
structLitPlaces decls ty litName inits = do
  name <- structLitKey decls litName
  def <- lookupStruct decls name
  when (ty /= TStruct name) $ Left ("type mismatch: expected " ++ typeName ty ++ ", found " ++ name)
  case sdPrivate def of
    (f : _) -> Left ("cannot construct " ++ name ++ ": field " ++ f ++ " is private")
    [] -> Right ()
  _ <- foldM (addInit name) Map.empty inits
  places <- mapM (fieldOfType decls (Just ty) . fst) inits
  case [f | (f, _, _) <- sdFields def, f `notElem` map fst inits] of
    (f : _) -> Left ("missing field in " ++ name ++ ": " ++ f)
    [] -> Right places
  where
    addInit name seen (field, _)
      | Map.member field seen = Left ("field specified more than once: " ++ field ++ " (" ++ name ++ ")")
      | otherwise = Right (Map.insert field () seen)

-- 配列の要素・構造体のフィールドの値 e（型 ty）を、書き込み先の先頭から off バイトの位置へ書き込む。
-- 配列・構造体なら、書き込み先をずらして compileAggregateInto で書き込む
writeValue :: Ctx -> AggregateDest -> Int -> Type -> Expr -> CompileM [Instr]
writeValue ctx dest off ty e
  | isAggregate ty = compileAggregateInto ctx ty (shiftDest off dest) e
  -- スカラーの位置に配列リテラルが書かれていれば、型の違いとして伝える
  | isArrayLiteral e = do
      found <- lift (inferType (ctxDecls ctx) (ctxEnv ctx) e)
      failC ("type mismatch: expected " ++ typeName ty ++ ", found " ++ typeName found)
  | otherwise = do
      instrs <- compileExprTyped ctx ty e
      (instrs ++) <$> case shiftDest off dest of
        DestLocal o -> pure (storeLocal ty o)
        dest' -> (++ [storeInd ty]) <$> aggregateDest ctx ty dest'

-- 配列・構造体のリテラルか
isAggregateLiteral :: Expr -> Bool
isAggregateLiteral (StructLit _ _) = True
isAggregateLiteral e = isArrayLiteral e

-- ブロックか if か（配列を返しうる with-block 式）
isBlockOrIf :: Expr -> Bool
isBlockOrIf (Block _) = True
isBlockOrIf (If _ _) = True
isBlockOrIf (Match _ _) = True
isBlockOrIf (MethodCall _ name _) = isLoweredMethod name
isBlockOrIf _ = False

-- 関数呼び出しか（String を作るものを含む）
isCall :: Expr -> Bool
isCall (Call _ _) = True
isCall (PathCall {}) = True
isCall (MethodCall _ "to_string" _) = True
isCall (GetRange {}) = True
isCall _ = False

-- Some(e)・None か（中の型は、配列リテラルの要素の型と同じく、書き込み先の型に合わせる）
isOptionValue :: Expr -> Bool
isOptionValue (PathCall "Option" _ _) = True
isOptionValue (PathVar "Option" _) = True
isOptionValue _ = False

-- 積まれたアドレスにバイト数 n を足す命令列（0 なら何もしない）
addOffset :: Int -> [Instr]
addOffset 0 = []
addOffset n = [Push n, IAdd W64]

-- 配列のコピー先・書き込み先（ローカルの領域・static の配列変数・場所の式（*p・a[i]）・
-- 配列・構造体を返す fn の戻り先スロットが指す先からのオフセット）
data AggregateDest = DestLocal Int | DestStatic String | DestPlace Expr | DestIndirect Int Int

-- 書き込み先を n バイト後ろへずらす（配列リテラルの要素の書き込み先）。
-- リテラルを直接書き込む先は、名前から触れない領域（DestLocal・DestIndirect）に限られる
shiftDest :: Int -> AggregateDest -> AggregateDest
shiftDest n (DestLocal off) = DestLocal (off + n)
shiftDest n (DestIndirect slot off) = DestIndirect slot (off + n)
shiftDest _ dest = dest

-- 式の評価に副作用がありうるか（関数呼び出し・文を含むブロックなどを含むか）
mayHaveEffects :: Expr -> Bool
mayHaveEffects e = case e of
  Call _ _ -> True
  Block _ -> True
  If _ _ -> True
  Match _ _ -> True
  While _ _ -> True
  For {} -> True
  MethodCall _ name _ | isModifyMethod name -> True
  _ -> any mayHaveEffects (subExprs e)

-- 評価しても何も起きない（副作用も実行時エラーも無い）と、形だけで分かる式か
isInert :: Expr -> Bool
isInert e = ok && all isInert (subExprs e)
  where
    ok = case e of
      Call _ _ -> False
      Block _ -> False
      If _ _ -> False
      Match _ _ -> False
      While _ _ -> False
      For {} -> False
      -- ゼロ除算・シフト量の誤り・範囲外で止まりうる
      Div _ _ -> False
      Rem _ _ -> False
      Shl _ _ -> False
      Shr _ _ -> False
      Index _ _ -> False
      SliceRange {} -> False
      MethodCall _ name _ -> name `elem` ["len", "as_str", "as_bytes", "as_ptr", "is_char_boundary", "to_string", "as_slice"]
      _ -> True

-- lowerMethod で置き換えた式（型 expected の値が要る場所に書かれた e = recv.name(args)）
compileLowered :: Ctx -> Type -> Expr -> String -> [Expr] -> Expr -> CompileM Expr
compileLowered ctx expected recv name args e = do
  ty <- lift (inferType (ctxDecls ctx) (ctxEnv ctx) e)
  when (ty /= expected) $ failC ("type mismatch: expected " ++ typeName expected ++ ", found " ++ typeName ty)
  recvTy <- lift (inferType (ctxDecls ctx) (ctxEnv ctx) recv)
  when (name == "pop") $ checkModifiable ctx recvTy recv
  lift (lowerMethod (ctxDecls ctx) (ctxEnv ctx) ty recvTy recv name args)

-- Option のメソッドと、Option を返す pop()・find() を、隠し変数と if へ置き換える（docs/step086.md 3）。ty は recv.name(args) の型。
--   o.unwrap()     →  { let $recv = &o; if $recv.$tag == 1 { $recv.Some.0 } else { （エラー） } }
--   o.unwrap_or(v) →  { let $recv = &o; if $recv.$tag == 1 { $recv.Some.0 } else { v } }
--   s.find(t)      →  { let $found = s.$find(t); if $found == 最大値 { None } else { Some($found) } }
-- v は Some のときも評価する決まりなので、評価すると何かが起きうる式なら、受け手の値と v を先に隠し変数へ入れる（1.4）
--   v.pop()        →  { let $vec = &v; if $vec.len() == 0 { None } else { $vec.$shrink(); Some(*$vec.$end()) } }
--   v.get(i)       →  { let $vec = &v; let $index = i; let $slice = $vec.as_slice(); if $index < $slice.len() { Some(&$slice[$index]) } else { None } }
lowerMethod :: Decls -> Env -> Type -> Type -> Expr -> String -> [Expr] -> Either String Expr
lowerMethod decls env ty recvTy recv name args = case (name, args) of
  ("is_some", _) -> withRecv (const isSome)
  ("is_none", _) -> withRecv (const (Not isSome))
  ("unwrap", _) -> withRecv (const (orElse ([SExpr UnwrapFailed], UnitLit)))
  ("unwrap_or", [v])
    | isInert v -> withRecv (const (orElse ([], v)))
    | otherwise -> do
        let value = case recvTy of TPtr _ -> Deref recv; _ -> recv
        Right (Block ([SLetInferred recvVar value, SLetInferred elseVar (Typed v ty)], orElse ([], Var elseVar)))
  ("pop", _) | isVecRecv recvTy -> Right (Block ([SLetInferred vecVar vecRef], If [(Eq (call vecVar "len") (LitTyped 0 TUsize), ([], none))] (Just ([SExpr (call vecVar "$shrink")], some (if ownsHeap (dclStructs decls) elemTy then call vecVar "$take" else Deref (call vecVar "$end"))))))
  ("pop", _) -> Right (found "$pop" (\c -> Eq (Cast c tagType) (LitTyped 0xffffffff tagType)))
  ("get", [idx]) -> do
    let indexLet = SLetInferred "$index" (Typed idx TUsize)
        sliceLet = SLetInferred "$slice"
        pick = If [(Lt (Var "$index") (call "$slice" "len"), ([], some (AddrOf (Index (Var "$slice") (Var "$index")))))] (Just ([], none))
    lets <- case recvTy of
      -- 添字の中で追記して領域が移ってもよいように、中身は添字の後で読む
      _ | recvTy == TVec elemTy, mayHaveEffects idx, inHeapBuf decls env recv -> pinned (\recv' -> [SLetInferred vecVar (AddrOf recv'), sliceLet (call vecVar "as_slice")]) indexLet
      _ | isVecRecv recvTy, isPlace || recvTy /= TVec elemTy -> Right [SLetInferred vecVar vecRef, indexLet, sliceLet (call vecVar "as_slice")]
      TVec _ -> Right [sliceLet (MethodCall recv "as_slice" []), indexLet]
      TArray _ _ | not isPlace -> Left "cannot take address of a temporary value"
      -- 受け手が Vec の領域の中にあれば、添字の中での追記に備えて、アドレスは添字の後で求める
      TArray _ _
        | mayHaveEffects idx && inHeapBuf decls env recv -> pinned (\recv' -> [sliceLet (Typed (AddrOf recv') (TSlice elemTy))]) indexLet
      TArray _ _ -> Right [sliceLet (Typed (AddrOf recv) (TSlice elemTy)), indexLet]
      TPtr (TSlice _) -> Right [sliceLet (Deref recv), indexLet]
      _ -> Right [sliceLet (Typed recv (TSlice elemTy)), indexLet]
    Right (Block (lets, pick))
  _ -> Right (found "$find" (\i -> Eq i (LitTyped 0xffffffffffffffff TUsize)))
  where
    recvVar = "$recv"
    elseVar = "$else"
    vecVar = "$vec"
    call var method = MethodCall (Var var) method []
    -- 受け手の中の添字を取っておき、get の引数を評価してから、受け手の場所を使う
    pinned use indexLet =
      let (binds, recv') = pinnedPlace decls env recv
       in Right ([SLetInferred pin (Typed e t) | (pin, t, e) <- binds] ++ [indexLet] ++ use recv')
    none = PathVar "Option" "None"
    some e = PathCall "Option" "Some" [e]
    isPlace = isPlaceExpr recv && not (isTemporaryPart decls env recv)
    elemTy = fromMaybe unknownTy (sliceElemType recvTy)
    vecRef = case recvTy of TPtr _ -> recv; _ -> AddrOf recv
    isSome = Eq (Field (Var recvVar) tagField) (LitTyped 1 tagType)
    orElse noneBody = If [(isSome, ([], Field (Var recvVar) (valueField "Some" 0)))] (Just noneBody)
    -- 受け手が場所なら写さずに指し、一時値なら隠し変数に入れる（lowerMatch と同じ）
    withRecv body = do
      let value = if isOption recvTy && isPlace then AddrOf recv else recv
      Right (Block ([SLetInferred recvVar value], body recvTy))
    found method isMissing =
      let result = Var "$found"
       in Block ([SLetInferred "$found" (MethodCall recv method args)], If [(isMissing result, ([], none))] (Just ([], some result)))

-- match を、対象を写した隠し変数と if へ置き換える（docs/step083.md 1.5）。if を扱う処理（期待型の伝播・解放・抜け道の検査など）が
-- そのまま働く。腕の網羅性と到達しないパターンもここで検査し、残りの無い最後の腕は比べずに else とする。
--   match e { A => x, B | C => y, D => z }  →  { let $match = e; if $match == A { x } else if $match == B || $match == C { y } else { z } }
-- 値を持つ enum では、場所にある対象は写さずにアドレスを隠し変数へ入れ、取り出す値を腕の先頭で変数に入れる（docs/step084.md 1.4）。
-- 対象がポインタなら、値の複製でなく、対象の中を指すポインタを取り出す。
--   match s { E::A(x, _) => e, ... }  →  { let $match = &s; if $match.$tag == 0 { let x = $match.A.0; { e } } else ... }
lowerMatch :: Decls -> Env -> Expr -> [([Pattern], Body)] -> Either String Expr
lowerMatch decls env scrutinee arms = do
  scrutTy <- inferType decls env scrutinee
  (enumTy, variants, value) <- case scrutTy of
    TEnum _ vs -> Right (scrutTy, vs, scrutinee)
    -- enum へのポインタは、s.x と同じく1段だけ自動で参照外しする
    TPtr ty@(TEnum _ vs) -> Right (ty, vs, Deref scrutinee)
    _
      | Just vs <- enumVariants scrutTy ->
          Right (scrutTy, vs, if isPlaceExpr scrutinee && not (isTemporaryPart decls env scrutinee) then AddrOf scrutinee else scrutinee)
    TPtr ty | isStructLike ty, Just vs <- enumVariants ty -> Right (ty, vs, scrutinee)
    _ -> Left ("cannot match on a value of type " ++ typeName scrutTy ++ " (only enums are supported)")
  remaining <- foldM (foldM (cover enumTy)) variants (map fst arms)
  unless (null remaining) $
    Left ("non-exhaustive patterns: " ++ intercalate ", " [variantLabel (enumLabel enumTy) v | v <- remaining] ++ " not covered")
  branches <- mapM (arm enumTy (scrutTy /= enumTy)) arms
  Right (Block ([SLetInferred matchVar value], chain branches))
  where
    -- まだ一致していない列挙子から、パターンが一致するものを除く
    cover _ [] PWild = Left "unreachable pattern: _"
    cover _ _ PWild = Right []
    cover enumTy remaining (PVariant enumName variant bindings) = do
      (_, ty, places) <- lookupVariantDef decls env (Just enumTy) enumName variant
      when (ty /= enumTy) $ Left ("type mismatch: expected " ++ typeName enumTy ++ ", found " ++ typeName ty)
      when (length places /= length bindings) $
        Left (wrongValues "in pattern" enumName variant (length places) (length bindings))
      when (variant `notElem` remaining) $ Left ("unreachable pattern: " ++ variantLabel enumName variant)
      Right (filter (/= variant) remaining)
    -- 腕の (条件の列, 取り出す変数の宣言を加えた本体)
    arm enumTy byRef (pats, body) = do
      tests <- mapM (test enumTy) pats
      let bound = [(name, Field (Var matchVar) (valueField variant i)) | PVariant _ variant bindings <- pats, (i, Just name) <- zip [0 ..] bindings]
          names = map fst bound
          lets = [SLetInferred name (if byRef then AddrOf place else place) | (name, place) <- bound]
      when (length pats > 1 && not (null bound)) $ Left ("cannot bind values in a pattern with |: " ++ intercalate ", " names)
      case names \\ nub names of
        (name : _) -> Left ("variable bound more than once in pattern: " ++ name)
        [] -> Right ()
      -- 本体は内側のブロックにする（取り出した変数と同じ名前の変数を、本体で宣言できるように）
      Right (tests, if null lets then body else (lets, Block body))
    chain branches = case (init branches, last branches) of
      ([], (_, body)) -> Block body
      (tested, (_, body)) -> If [(foldr1 Or tests, b) | (tests, b) <- tested] (Just body)
    test enumTy (PVariant enumName variant _) = do
      (tag, ty, _) <- lookupVariantDef decls env (Just enumTy) enumName variant
      Right $ if isStructLike ty then Eq (Field (Var matchVar) tagField) (LitTyped (toInteger tag) tagType) else Eq (Var matchVar) (PathVar enumName variant)
    test _ PWild = Right (BoolLit True)
    enumLabel (TOption _) = "Option"
    enumLabel ty = typeName ty
    -- 識別子に '$' は使えないので、ソース上の名前とは重ならない（入れ子の match では、内側のものが外側のものを隠す）
    matchVar = "$match"

-- 式の途中で return・break・continue により抜けうるか。内側のループの break なども含めて、形だけで大きめに判定する
mayExit :: Expr -> Bool
mayExit e = case e of
  Block body -> bodyExits body
  If branches maybeElse -> any (\(cond, body) -> mayExit cond || bodyExits body) branches || maybe False bodyExits maybeElse
  Match scrutinee arms -> mayExit scrutinee || any (bodyExits . snd) arms
  While cond body -> mayExit cond || bodyExits body
  For _ (ForRange start _ end) body -> mayExit start || mayExit end || bodyExits body
  For _ (ForEach iter) body -> mayExit iter || bodyExits body
  _ -> any mayExit (subExprs e)
  where
    bodyExits (stmts, tailExpr) = any stmtExits stmts || mayExit tailExpr
    stmtExits s = case s of
      SReturn _ -> True
      SBreak -> True
      SContinue -> True
      SLet _ _ a -> mayExit a
      SLetInferred _ a -> mayExit a
      SAssign _ a -> mayExit a
      SAssignPlace place a -> mayExit place || mayExit a
      SExprWithBlock a -> mayExit a
      SExpr a -> mayExit a

-- 式の途中で return・break・continue により必ず抜け、値を返さないか。条件の値は見ず、形だけで判定する。
-- mayExit と違い、実行されないことがある部分（while・for の本体、&&・|| の右辺など）は見ない（docs/step082.md 1.1）
mustExit :: Expr -> Bool
mustExit e = case e of
  UnwrapFailed -> True
  Block body -> bodyExits body
  If branches maybeElse -> any (mustExit . fst) (take 1 branches) || all bodyExits (maybe ([], UnitLit) id maybeElse : map snd branches)
  -- 腕は網羅されているので、どれか1つが必ず実行される（網羅性は lowerMatch が検査する）
  Match scrutinee arms -> mustExit scrutinee || (not (null arms) && all (bodyExits . snd) arms)
  While cond _ -> mustExit cond
  For _ (ForRange start _ end) _ -> mustExit start || mustExit end
  For _ (ForEach iter) _ -> mustExit iter
  And a _ -> mustExit a
  Or a _ -> mustExit a
  _ -> any mustExit (subExprs e)
  where
    bodyExits (stmts, tailExpr) = any stmtMustExit stmts || mustExit tailExpr

stmtMustExit :: Stmt -> Bool
stmtMustExit s = case s of
  SReturn _ -> True
  SBreak -> True
  SContinue -> True
  SLet _ _ a -> mustExit a
  SLetInferred _ a -> mustExit a
  SAssign _ a -> mustExit a
  SAssignPlace place a -> mustExit place || mustExit a
  SExprWithBlock a -> mustExit a
  SExpr a -> mustExit a

-- 型が発散型 ! のブロックか（文の列で必ず抜け、末尾の値が無い）。末尾式を書いたブロックは、抜けた後でも末尾式の型になる（Rust と同じ）。
-- 末尾式の省略はパーサが () にするので、明示した () とは区別しない
isNeverBody :: Body -> Bool
isNeverBody (stmts, tailExpr) = tailExpr == UnitLit && any stmtMustExit stmts

-- 式の直接の部分式（ブロック・if・while・for は、文を含むので空とする。使う側が別に扱う）
subExprs :: Expr -> [Expr]
subExprs e = case e of
  Neg a -> [a]
  Not a -> [a]
  Deref a -> [a]
  AddrOf a -> [a]
  Cast a _ -> [a]
  Field a _ -> [a]
  Index a b -> [a, b]
  And a b -> [a, b]
  Or a b -> [a, b]
  Add a b -> [a, b]
  Sub a b -> [a, b]
  Mul a b -> [a, b]
  Div a b -> [a, b]
  Rem a b -> [a, b]
  BitAnd a b -> [a, b]
  BitOr a b -> [a, b]
  BitXor a b -> [a, b]
  Shl a b -> [a, b]
  Shr a b -> [a, b]
  Eq a b -> [a, b]
  Neq a b -> [a, b]
  Lt a b -> [a, b]
  Le a b -> [a, b]
  Gt a b -> [a, b]
  Ge a b -> [a, b]
  SliceRange a start end -> a : maybeToList start ++ maybeToList (snd <$> end)
  GetRange a start end -> a : maybeToList start ++ maybeToList (snd <$> end)
  Typed a _ -> [a]
  UnwrapFailed -> []
  StructLit _ inits -> map snd inits
  ArrayLit es -> es
  ArrayRepeat a _ -> [a]
  Call _ args -> args
  MethodCall recv _ args -> recv : args
  PathCall _ _ args -> args
  Block _ -> []
  If _ _ -> []
  Match _ _ -> []
  While _ _ -> []
  For {} -> []
  Lit _ -> []
  LitTyped _ _ -> []
  BoolLit _ -> []
  CharLit _ -> []
  StrLit _ -> []
  ByteStrLit _ -> []
  UnitLit -> []
  Var _ -> []
  PathVar _ _ -> []

-- 配列のコピー（let の初期化・配列全体への代入）。コピー元の型を検査し、右辺（コピー元）、
-- 左辺（コピー先）のアドレスの順に積んで、全体をまとめて写す（docs/step046.md・step075.md 1.1）。
-- コピー元のアドレスは aggregateOperand が担い、代入の右辺の配列リテラルは一時領域へ格納してから写す
compileAggregateCopy :: Ctx -> Type -> AggregateDest -> Expr -> CompileM [Instr]
compileAggregateCopy ctx ty dest src = do
  -- 配列リテラルは格納するとき（compileArrayLit）に、ブロック・if は末尾式ごとに（compileAggregateInto）、
  -- コピー先の型で検査する（ブロックの中のリテラルを [i64; N] と推論しないため。docs/step048.md 1.3）
  unless (isArrayLiteral src || isBlockOrIf src || isOptionValue src) $ do
    srcTy <- lift (inferTyOf (ctxDecls ctx) (ctxEnv ctx) src)
    case inferTyToMaybe srcTy of
      -- 型の決まらない配列リテラルの要素（[[1, 2], [3, 4]][0]）は、コピー先の型に合わせる
      Just _ | fitsType ty srcTy -> pure ()
      Just t -> failC ("type mismatch: expected " ++ typeName ty ++ ", found " ++ typeName t)
      Nothing -> failC ("type mismatch: expected " ++ typeName ty ++ ", found integer literal")
  -- コピー先のアドレスの計算に副作用がありうれば、コピー元を書き換えうるので、先に一時領域へ写し終える（docs/step052.md 1.4）
  let viaTemp = case dest of
        DestPlace place -> mayHaveEffects place
        _ -> False
  (srcAddr, cursorSrc) <- if viaTemp then aggregateTemp ctx ty src else aggregateOperand ctx ty src
  -- コピー先のアドレスの計算は、コピー元の一時領域の下で行う
  dstAddr <- aggregateDest ctx {ctxCursor = cursorSrc} ty dest
  if ownsHeap (ctxStructs ctx) ty && isPlaceExpr src && not viaTemp
    then -- 場所にある値は中身を複製する。一時値ならほかから使われないので、そのまま写す（docs/step078.md 1.1）
      cloneValue (ctxStructs ctx) ty srcAddr dstAddr
    else pure (srcAddr ++ dstAddr ++ [IMemCopy (stackBytes (ctxStructs ctx) ty)])

-- 配列・構造体のコピー先・書き込み先の先頭アドレスを積む命令列
aggregateDest :: Ctx -> Type -> AggregateDest -> CompileM [Instr]
aggregateDest ctx ty dest = case dest of
  DestLocal off -> pure [LoadAddr off]
  DestStatic sym -> pure [LoadGlobalAddr sym]
  DestPlace place -> fst <$> compilePlaceAddr ctx ty place
  DestIndirect slot off -> pure (Load W64 slot : addOffset off)

-- 添字アクセスの基底の長さ。配列（へのポインタ）は型の要素数、スライスは操作スタック上の長さのスロット
-- （VecLen では Vec のアドレスだけが積まれていて、compileBounds が先頭アドレスと長さを読む）
data BaseLen = StaticLen Int | DynLen | VecLen

-- 配列要素 base[idx] の実効アドレスを計算する命令列と、その要素型を返す（読み出し・代入・&a[i] で共用）。
-- 添字は usize 型で、実行時に範囲検査を行う。配列（へのポインタ）は要素数が型から得られるため IBoundsCheck、
-- スライスは長さが実行時に決まるため IBoundsCheckDyn で検査する。
-- 添字が整数リテラルで要素数が型から得られれば、コンパイル時にも範囲検査する。
-- hint（要素の期待型）と戻り値の cursor の意味は addressOf と同じ
indexAddr :: Ctx -> Maybe Type -> Expr -> Expr -> CompileM (Type, [Instr], Int)
indexAddr ctx hint base idx
  | mayHaveEffects idx && inHeapBuf (ctxDecls ctx) (ctxEnv ctx) place = do
      (pinInstrs, ctx', place') <- pinPlace ctx place
      (elemTy, instrs, cursor) <- addressOf ctx' hint place'
      pure (elemTy, pinInstrs ++ instrs, cursor)
  | otherwise = indexAddrNow ctx hint base idx
  where
    place = Index base idx

-- 基底のアドレス → 添字の順に評価する indexAddr
indexAddrNow :: Ctx -> Maybe Type -> Expr -> Expr -> CompileM (Type, [Instr], Int)
indexAddrNow ctx hint base idx = do
  (elemTy, baseLen, baseInstrs, cursor) <- arrayBase ctx hint base
  case (baseLen, literalIndex idx) of
    (StaticLen len, Just n)
      | toU64 n >= fromIntegral len ->
          failC ("index out of bounds: the length is " ++ show len ++ " but the index is " ++ show (toU64 n))
    _ -> pure ()
  -- 基底が一時値なら、添字の式はその一時領域の下でコンパイルする
  instrs <- compileBounds ctx {ctxCursor = cursor} baseLen baseInstrs [idx]
  let elemSize = stackBytes (ctxStructs ctx) elemTy
      check = case baseLen of
        StaticLen len -> IBoundsCheck len
        _ -> IBoundsCheckDyn
  pure (elemTy, instrs ++ [check, Push elemSize, IMul W64, IAdd W64], cursor)

-- 整数リテラルの添字・範囲の端の値（コンパイル時の範囲検査用）
literalIndex :: Expr -> Maybe Int
literalIndex (Lit n) = Just (fromInteger n)
literalIndex (LitTyped n TUsize) = Just (fromInteger n)
literalIndex _ = Nothing

-- 部分スライスの範囲のうち、リテラルの端だけで不正と分かるものをエラーにする（docs/step061.md 1.3）。
-- 開始 > 終了 は基底の長さが分からなくても検査する。`..=` は開始 = 終了 + 1（空の範囲）までを認める
checkLiteralSliceRange :: BaseLen -> Maybe Expr -> Maybe (RangeEnd, Expr) -> Either String ()
checkLiteralSliceRange baseLen start end = do
  case (startLit, endLit) of
    (Just s, Just (rangeEnd, e))
      | s > e && not (rangeEnd == InclusiveEnd && s - e == 1) ->
          Left ("slice range starts at " ++ show s ++ " but ends at " ++ show e)
    _ -> Right ()
  case baseLen of
    StaticLen n -> do
      let len = fromIntegral n
      case endLit of
        Just (ExclusiveEnd, e) | e > len -> outOfBounds n "range end" e
        Just (InclusiveEnd, e) | e >= len -> outOfBounds n "inclusive range end" e
        _ -> Right ()
      case startLit of
        Just s | s > len -> outOfBounds n "range start" s
        _ -> Right ()
    _ -> Right ()
  where
    startLit = toU64 <$> (start >>= literalIndex)
    endLit = end >>= \(rangeEnd, e) -> (rangeEnd,) . toU64 <$> literalIndex e
    outOfBounds n what v =
      Left ("slice range out of bounds: the length is " ++ show n ++ " but the " ++ what ++ " is " ++ show v)

-- 添字アクセス・部分スライスの基底の (要素型, 長さ, 先頭アドレス（スライスなら続けて長さ）を積む命令列, 後に使う cursor) を返す。
--   配列（変数・*p・a[i]・s.x・一時値） → 先頭アドレス（aggregateAddr）
--   p      （&[T; N] 型の任意の式）     → 自動デリファレンス（式の値がそのまま先頭アドレス）
--   v      （Vec<T>・&Vec<T> 型の任意の式） → Vec のアドレス
--   s      （&[T] 型の任意の式）        → 式の値（先頭ポインタと長さの2スロット。&&[T] なら *s の値）
arrayBase :: Ctx -> Maybe Type -> Expr -> CompileM (Type, BaseLen, [Instr], Int)
arrayBase ctx hint base = do
  baseTy <- lift (inferTyOf (ctxDecls ctx) (ctxEnv ctx) base)
  let resolved = case (baseTy, hint) of
        -- 要素の型の決まらない配列リテラルは、要素の期待型に合わせる（docs/step057.md 1.5）
        (ITArray e n, Just ty) | fitsType ty e -> Just (TArray ty n)
        _ -> inferTyToMaybe baseTy
  case resolved of
    Just ty@(TArray elemTy len) -> do
      (instrs, cursor) <- aggregateAddr ctx ty base
      pure (elemTy, StaticLen len, instrs, cursor)
    Just ty@(TPtr (TArray elemTy len)) -> (elemTy,StaticLen len,,ctxCursor ctx) <$> compileExprTyped ctx ty base
    Just ty@(TSlice elemTy) -> (elemTy,DynLen,,ctxCursor ctx) <$> compileExprTyped ctx ty base
    Just (TPtr ty@(TSlice elemTy)) -> (elemTy,DynLen,,ctxCursor ctx) <$> compileExprTyped ctx ty (Deref base)
    Just ty@(TVec elemTy) -> (elemTy,VecLen,,ctxCursor ctx) <$> vecAddr ctx ty base
    Just (TPtr ty@(TVec elemTy)) -> (elemTy,VecLen,,ctxCursor ctx) <$> vecAddr ctx ty base
    Just ty -> failC ("cannot index into a value of type " ++ typeName ty)
    Nothing -> failC "cannot index into a value of type integer literal"

-- 整数キャストの変換命令（Rustの as と同じビットの再解釈）。
-- 32bitへの変換はキャスト先の符号で正規化する（縮小＝下位32bitの切り詰め、同幅の符号変更＝ビットの再解釈）。
-- 32bitから64bitへの拡大はキャスト元の符号で拡張する（i32 は符号拡張、u32 はゼロ拡張）。
-- 64bit同士（i64/u64/usize間の再解釈を含む）は命令不要。
castInstrs :: Signedness -> Width -> Signedness -> Width -> [Instr]
castInstrs _ _ _ W8 = [IZext8]
castInstrs _ _ dstSg W32 = [normalize32 dstSg]
-- u8 はゼロ拡張済みなので、64bit へは命令不要
castInstrs _ W8 _ W64 = []
castInstrs srcSg W32 _ W64 = [normalize32 srcSg]
castInstrs _ W64 _ W64 = []

-- Virtual machine

-- テストと、const/static の初期値（定数式）の評価で使用する
run :: [Instr] -> Either String Int
run instrs = go instrs [] Map.empty
  where
    jump lbl rest stack vars = case dropWhile (/= Label lbl) rest of
      [] -> Left ("jump target not found: " ++ lbl)
      rest' -> go rest' stack vars
    -- シフトの結果 result を積む（遅延評価なので、シフト量 n が範囲外なら計算しない）
    shift w n result rest stack vars
      | validShiftAmount w n = go rest (result : stack) vars
      | otherwise = Left "shift amount out of range"
    go [] [v] _ = Right v
    go [] _ _ = Left "invalid stack state after execution"
    go (Push n : rest) stack vars = go rest (n : stack) vars
    go (IAdd w : rest) (b : a : stack) vars = go rest (trunc w (a + b) : stack) vars
    go (ISub w : rest) (b : a : stack) vars = go rest (trunc w (a - b) : stack) vars
    go (IMul w : rest) (b : a : stack) vars = go rest (trunc w (a * b) : stack) vars
    go (IDiv w : rest) (b : a : stack) vars
      | b == 0 = Left "division by zero"
      | b == -1 = go rest (trunc w (negate a) : stack) vars
      | otherwise = go rest (trunc w (a `quot` b) : stack) vars
    go (IDivU w : rest) (b : a : stack) vars
      | b == 0 = Left "division by zero"
      | otherwise = go rest (divU w a b : stack) vars
    go (IRem w : rest) (b : a : stack) vars
      | b == 0 = Left "division by zero"
      -- 除数が -1 なら常に 0（最小値 `rem` (-1) は Haskell でもあふれるので、割らずに求める）
      | b == -1 = go rest (0 : stack) vars
      | otherwise = go rest (trunc w (a `rem` b) : stack) vars
    go (IRemU w : rest) (b : a : stack) vars
      | b == 0 = Left "division by zero"
      | otherwise = go rest (remU w a b : stack) vars
    go (IAnd : rest) (b : a : stack) vars = go rest (a .&. b : stack) vars
    go (IOr : rest) (b : a : stack) vars = go rest ((a .|. b) : stack) vars
    go (IXor : rest) (b : a : stack) vars = go rest (a `xor` b : stack) vars
    go (IShl w : rest) (b : a : stack) vars = shift w b (trunc (opWidth w) (a `shiftL` b)) rest stack vars
    go (ISar w : rest) (b : a : stack) vars = shift w b (a `shiftR` b) rest stack vars
    go (IShr w : rest) (b : a : stack) vars = shift w b (fromIntegral (toU64 a `shiftR` b)) rest stack vars
    go (INeg w : rest) (a : stack) vars = go rest (trunc w (negate a) : stack) vars
    go (Load w off : rest) stack vars =
      case Map.lookup off vars of
        Just v -> go rest (trunc w v : stack) vars
        Nothing -> Left "uninitialized variable"
    go (Store w off : rest) (v : stack) vars = go rest stack (Map.insert off (trunc w v) vars)
    go (ICmpEq : rest) (b : a : stack) vars = go rest ((if a == b then 1 else 0) : stack) vars
    go (ICmpNe : rest) (b : a : stack) vars = go rest ((if a /= b then 1 else 0) : stack) vars
    go (ICmpLt : rest) (b : a : stack) vars = go rest ((if a < b then 1 else 0) : stack) vars
    go (ICmpLe : rest) (b : a : stack) vars = go rest ((if a <= b then 1 else 0) : stack) vars
    go (ICmpGt : rest) (b : a : stack) vars = go rest ((if a > b then 1 else 0) : stack) vars
    go (ICmpGe : rest) (b : a : stack) vars = go rest ((if a >= b then 1 else 0) : stack) vars
    go (ICmpLtU : rest) (b : a : stack) vars = go rest ((if toU64 a < toU64 b then 1 else 0) : stack) vars
    go (ICmpLeU : rest) (b : a : stack) vars = go rest ((if toU64 a <= toU64 b then 1 else 0) : stack) vars
    go (ICmpGtU : rest) (b : a : stack) vars = go rest ((if toU64 a > toU64 b then 1 else 0) : stack) vars
    go (ICmpGeU : rest) (b : a : stack) vars = go rest ((if toU64 a >= toU64 b then 1 else 0) : stack) vars
    go (INot : rest) (a : stack) vars = go rest ((if a == 0 then 1 else 0) : stack) vars
    go (ISext32 : rest) (a : stack) vars = go rest (trunc W32 a : stack) vars
    go (IZext32 : rest) (a : stack) vars = go rest (zext32 a : stack) vars
    go (IZext8 : rest) (a : stack) vars = go rest (zext8 a : stack) vars
    -- vars はオフセットをキーとする抽象メモリなので、"アドレス"はオフセット値そのもの（%rbp=0とみなす）として表現する
    go (LoadAddr off : rest) stack vars = go rest (off : stack) vars
    go (LoadInd w : rest) (addr : stack) vars =
      case Map.lookup addr vars of
        Just v -> go rest (trunc w v : stack) vars
        Nothing -> Left "uninitialized variable"
    go (IBoundsCheck n : rest) stack@(i : _) vars
      | toU64 i >= fromIntegral n = Left "index out of bounds"
      | otherwise = go rest stack vars
    go (StoreInd w : rest) (addr : v : stack) vars = go rest stack (Map.insert addr (trunc w v) vars)
    go (IPop : rest) (_ : stack) vars = go rest stack vars
    -- ラベルは何もしない（main を含む関数の命令列は末尾に関数末尾ラベルを持つ）
    go (Label _ : rest) stack vars = go rest stack vars
    -- 前方へのジャンプだけを扱う（定数式の && と || のため。docs/step066.md 1.4）
    go (JmpIfZero lbl : rest) (v : stack) vars
      | v == 0 = jump lbl rest stack vars
      | otherwise = go rest stack vars
    go (Jmp lbl : rest) stack vars = jump lbl rest stack vars
    go _ _ _ = Left "stack underflow"

-- 実アセンブリの movl/movslq 等が行う切り詰め・符号拡張を再現する
trunc :: Width -> Int -> Int
-- W8 は u8 の格納幅で、movzbq のゼロ拡張を再現する（算術命令に W8 は来ない。opWidth 参照）
trunc W8 n = zext8 n
trunc W64 n = n
trunc W32 n = fromIntegral (fromIntegral n :: Int32)

-- movzbl/movzbq が行う下位8bitのゼロ拡張を再現する
zext8 :: Int -> Int
zext8 n = n `mod` 256

-- movl %eax, %eax が行うゼロ拡張を再現する
zext32 :: Int -> Int
zext32 n = fromIntegral (fromIntegral n :: Word32)

-- Int のビットパターンを符号なし64bit整数として解釈する
toU64 :: Int -> Word64
toU64 = fromIntegral

-- divl/divq による符号なし除算を再現する（結果は u32 ならゼロ拡張済みの値になる）
divU :: Width -> Int -> Int -> Int
divU W8 a b = divU W32 a b
divU W32 a b = fromIntegral ((fromIntegral a :: Word32) `quot` (fromIntegral b :: Word32))
divU W64 a b = fromIntegral (toU64 a `quot` toU64 b)

-- 符号なし剰余
remU :: Width -> Int -> Int -> Int
remU W8 a b = remU W32 a b
remU W32 a b = fromIntegral ((fromIntegral a :: Word32) `rem` (fromIntegral b :: Word32))
remU W64 a b = fromIntegral (toU64 a `rem` toU64 b)
