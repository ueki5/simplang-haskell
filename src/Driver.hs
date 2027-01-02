module Driver (Mode (..), BuildOpts (..), CodegenInput (..), Module (..), build, setUtf8Encoding) where

import CodeGen (codegen)
import Compiler (CompiledModule (..), Imports (..), Instr, StaticData, StructScope, buildFnSigs, buildGlobals, compile, enumType, layoutStructs, moduleName, publicNames, resolveStructFields, structKey, structScope, typeKind)
import Control.Exception (IOException, finally, try)
import Control.Monad (foldM, forM, forM_, unless, when, (>=>))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Data.ByteString qualified as BS
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Data.List (nub)
import Data.Map qualified as Map
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import GHC.IO.Encoding (setFileSystemEncoding, setForeignEncoding, setLocaleEncoding)
import Parser (EnumDecl (..), FnDecl (..), Program (..), StructDecl (..), Type, TypeOf (..), Visibility (..), parse, tokenize)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath (normalise, replaceExtension, takeBaseName, takeDirectory, takeExtension, (</>))
import System.IO (hSetEncoding, mkTextEncoding, stderr, stdout)
import System.Process (readProcessWithExitCode)
import Text.Pretty.Simple (pShowNoColor)

-- どこまで処理するか（-p: パースまで、-i: codegen の入力まで、-S: コンパイルまで、-c: アセンブルまで、指定なし: リンクまで）
data Mode = ParseOnly | IROnly | AsmOnly | ObjOnly | Link deriving (Show, Eq)

-- codegen の入力。-i と中間ファイル .sli はこれを整形して書き出したもの（レコードにしてフィールド名も出力する）
data CodegenInput = CodegenInput
  { -- .globl で公開するシンボル
    public :: [String],
    -- static の初期値
    statics :: [StaticData],
    -- main以外のfnの (名前, 戻り値の型, 命令列)
    fns :: [(String, Type, [Instr])],
    -- mainがあれば (mainの戻り値型, mainの命令列)
    mainPart :: Maybe (Type, [Instr])
  }
  deriving (Show)

data BuildOpts = BuildOpts
  { inputs :: [FilePath],
    output :: FilePath,
    mode :: Mode,
    -- 中間ファイルの出力先（-d）。Nothing ならシステムのテンポラリディレクトリに作り、終了時に削除する
    outDir :: Maybe FilePath
  }
  deriving (Show, Eq)

-- 入力ファイルの種類（拡張子で判定する）
data InputKind = Source | Asm | Obj deriving (Show, Eq)

type BuildM = ExceptT String IO

-- ソースの読み込み結果（表示用のパス, 重複判定用の正規化パス, プログラム）。-p と中間ファイル .slp はこれを整形して書き出したもの
data Module = Module
  { modPath :: FilePath,
    modCanonical :: FilePath,
    modProgram :: Program
  }
  deriving (Show)

-- 入力ファイル群をビルドする。中間ファイルは出力ディレクトリに「basename + 拡張子」で作り、
-- -d が無ければ（成功・失敗を問わず）終了時に削除する
build :: BuildOpts -> IO (Either String ())
build opts = do
  dir <- maybe getTemporaryDirectory pure (outDir opts)
  created <- newIORef []
  let keep = isJust (outDir opts)
      cleanup = unless keep $ readIORef created >>= mapM_ removeIfExists
  (runExceptT (buildWith opts dir created) `finally` cleanup)
  where
    removeIfExists path = do
      exists <- doesFileExist path
      when exists (removeFile path)

buildWith :: BuildOpts -> FilePath -> IORef [FilePath] -> BuildM ()
buildWith opts dir created = do
  kind <- liftEither (classifyInputs (mode opts) (inputs opts))
  forM_ (inputs opts) $ \path -> do
    exists <- liftIO (doesFileExist path)
    unless exists $ throwE ("no such file: " ++ path)
  when (isJust (outDir opts)) $ io (createDirectoryIfMissing True dir)
  let intermediate path ext = dir </> replaceExtension (takeBaseName path) ext
      -- 入力群の中間ファイル（拡張子 exts）の名前が衝突しないかを、作成を始める前にまとめて検査する
      checkExts exts paths = checkIntermediates [(p, intermediate p e) | e <- exts, p <- paths]
      -- 中間ファイルは作成前に登録しておき、途中で失敗しても削除の対象にする
      createIntermediate :: FilePath -> (FilePath -> BuildM ()) -> BuildM FilePath
      createIntermediate path make = do
        liftIO (modifyIORef created (path :))
        make path
        pure path
      -- .sl → 中間の .s（コンパイルに失敗したら .s は作らない）。withIR なら codegen の入力を中間の .sli にも書く
      toAsm withIR src = do
        ir <- compileIR src
        when withIR $ () <$ createIntermediate (intermediate src "sli") (io . (`writeFile` showPretty ir))
        createIntermediate (intermediate src "s") (io . (`writeFile` genAsm ir))
      -- .s → 中間の .o
      toObj asmPath = createIntermediate (intermediate asmPath "o") (assemble asmPath)
      -- 読み込み済みのソースのパース結果を中間の .slp に書く
      toParsed m = createIntermediate (intermediate (modPath m) "slp") (io . (`writeFile` showPretty m))
  case (mode opts, kind, inputs opts) of
    (ParseOnly, Source, [src]) -> loadModule src >>= io . writeFile (output opts) . showPretty
    (IROnly, Source, [src]) -> compileIR src >>= io . writeFile (output opts) . showPretty
    (AsmOnly, Source, [src]) -> compileIR src >>= io . writeFile (output opts) . genAsm
    (ObjOnly, Source, [src]) -> do
      checkExts ["s"] [src]
      asmPath <- toAsm False src
      assemble asmPath (output opts)
    (ObjOnly, Asm, [asmPath]) -> assemble asmPath (output opts)
    (Link, Source, srcs) -> do
      mods <- collectSources srcs
      checkLinkUnits mods
      checkExts ["slp", "sli", "s", "o"] (map modPath mods)
      objs <- forM mods $ \m -> toParsed m >> (toAsm True >=> toObj) (modPath m)
      link objs (output opts)
    (Link, Asm, asmPaths) -> do
      checkExts ["o"] asmPaths
      objs <- mapM toObj asmPaths
      link objs (output opts)
    (Link, Obj, objs) -> link objs (output opts)
    _ -> throwE "internal error: unsupported combination of mode and inputs"

-- 入力ファイルの種類と、-p/-i/-S/-c との組み合わせを検証する
classifyInputs :: Mode -> [FilePath] -> Either String InputKind
classifyInputs _ [] = Left "no input files"
classifyInputs m paths = do
  kinds <- mapM classify paths
  kind <- case nub kinds of
    [k] -> Right k
    _ -> Left "input files of different kinds (.sl/.s/.o) cannot be mixed"
  when (m /= Link && length paths > 1) $ Left "-S/-c/-i/-p accept only one input file"
  case (m, kind) of
    (ParseOnly, Source) -> Right kind
    (ParseOnly, _) -> Left "-p requires a source file (.sl)"
    (IROnly, Source) -> Right kind
    (IROnly, _) -> Left "-i requires a source file (.sl)"
    (AsmOnly, Source) -> Right kind
    (AsmOnly, _) -> Left "-S requires a source file (.sl)"
    (ObjOnly, Obj) -> Left "-c requires a source file (.sl) or an assembly file (.s)"
    _ -> Right kind
  where
    classify path = case takeExtension path of
      ".sl" -> Right Source
      ".s" -> Right Asm
      ".o" -> Right Obj
      _ -> Left ("unknown input file type (expected .sl/.s/.o): " ++ path)

-- 中間ファイルの名前は元のディレクトリを考慮しない（basenameのみ）ため、別ディレクトリの同名ファイルは衝突する
checkIntermediates :: [(FilePath, FilePath)] -> BuildM ()
checkIntermediates units = do
  canon <- forM units $ \(src, path) -> do
    c <- io (canonicalizePath path)
    pure (c, src)
  _ <- foldM addUnit Map.empty canon
  pure ()
  where
    addUnit seen (c, src) = case Map.lookup c seen of
      Just other | other /= src -> throwE ("intermediate file name conflict: " ++ other ++ " and " ++ src)
      _ -> pure (Map.insert c src seen)

-- 1ソースをコンパイルして codegen の入力を返す。取り込むのは、直接 import したソースの pub の定義と、
-- import をたどった先の構造体（importedDecls）
compileIR :: FilePath -> BuildM CodegenInput
compileIR path = do
  m <- loadModule path
  modName <- inFile path (moduleNameOf m)
  imports <- importedDecls m
  cm <- inFile path (compile modName imports (modProgram m))
  pure (CodegenInput (cmPublic cm) (cmStatics cm) (cmFns cm) (cmMain cm))

-- codegen の入力からアセンブリを作る
genAsm :: CodegenInput -> String
genAsm ir = codegen (public ir) (statics ir) (fns ir) (mainPart ir)

-- .slp（-p の出力）・.sli（-i の出力）の中身：パース結果・codegen の入力を pretty-simple で整形したもの
-- （pPrint と同じ整形で、色のエスケープは付けない）
showPretty :: (Show a) => a -> String
showPretty x = TL.unpack (pShowNoColor x) ++ "\n"

-- ソースを読み込んでパースする（エラーにはファイル名を前置する）
loadModule :: FilePath -> BuildM Module
loadModule path = do
  exists <- liftIO (doesFileExist path)
  unless exists $ throwE ("no such file: " ++ path)
  bytes <- io (BS.readFile path)
  src <- inFile path (decodeSource bytes)
  prog <- inFile path (tokenize src >>= parse)
  canon <- io (canonicalizePath path)
  pure (Module (normalise path) canon prog)

-- 標準出力・標準エラー出力・新しく開くファイル・ファイル名の文字コードを、ロケールによらず UTF-8 にする
-- （ソースを UTF-8 で読むのに合わせ、エラーメッセージの文字や import のパスを環境によらず扱えるようにする）。
-- ROUNDTRIP は UTF-8 として解読できないバイト（コマンドライン引数のファイル名など）を、元のバイトに戻せる形で保つ
setUtf8Encoding :: IO ()
setUtf8Encoding = do
  enc <- mkTextEncoding "UTF-8//ROUNDTRIP"
  setLocaleEncoding enc
  setFileSystemEncoding enc
  setForeignEncoding enc
  hSetEncoding stdout enc
  hSetEncoding stderr enc

-- ソースのバイト列を UTF-8 として解読する（ロケールによらない）。先頭の BOM は読み飛ばし、
-- 改行の CRLF は LF にそろえる（文字列リテラルの中身を改行コードによって変えないため。docs/step070.md 1.2）
decodeSource :: BS.ByteString -> Either String String
decodeSource bytes = case TE.decodeUtf8' bytes of
  Left _ -> Left "invalid UTF-8 in source file"
  Right txt -> Right (dropBom (T.unpack (T.replace (T.pack "\r\n") (T.pack "\n") txt)))
  where
    dropBom ('\xFEFF' : rest) = rest
    dropBom s = s

-- import のパスは、importを書いたソースのディレクトリからの相対パスとして解決する
resolveImports :: Module -> BuildM [FilePath]
resolveImports m =
  forM (progImports (modProgram m)) $ \imp -> do
    when (takeExtension imp /= ".sl") $
      throwE (modPath m ++ ": imported file must be a source file (.sl): " ++ imp)
    let path = normalise (takeDirectory (modPath m) </> imp)
    exists <- liftIO (doesFileExist path)
    unless exists $ throwE (modPath m ++ ": imported file not found: " ++ imp)
    pure path

-- 直接 import したソースに定義された pub の fn のシグネチャ（mainを除く）・const/static・構造体を集める。
-- 非公開の定義は取り込まない（評価はソース全体で行う。pub の const が非公開の const を参照していてもよい）。
-- importしたソース同士で同名の pub の定義があればエラー。
-- 構造体だけは、import を再帰的にたどった先のソースのものも集める。直接 import していないソースの構造体も、
-- pub の fn の戻り値や構造体のフィールドの型として現れるため（docs/step056.md 1.4）
importedDecls :: Module -> BuildM Imports
importedDecls m = do
  reachable <- collectSources [modPath m]
  views <- mapM structView reachable
  -- フィールドの型をソースごとに解決してから、すべての構造体をまとめて配置を決める（import は循環しうる）
  resolved <- forM views $ \v ->
    (,) v <$> inFile (viewPath v) (resolveStructFields (viewOwner v) (viewScope v) (progGlobals (viewProgram v)) (progStructs (viewProgram v)) (progEnums (viewProgram v)))
  _ <- foldM addTypes Map.empty [(modPath m, viewPath v, [(typeKind ty, key) | (key, ty) <- ownTypes (viewOwner v) (viewProgram v)]) | v <- views]
  direct <- directImports m
  let isDirect v = modCanonical (viewModule v) `elem` map modCanonical direct
  perFile <- forM (filter isDirect views) $ \v -> do
    let im = viewModule v
    -- 呼び出し・参照のシンボル名は、import 先のモジュール名でマングリングしたもの
    modName <- inFile (modPath im) (moduleNameOf im)
    -- フィールドの公開範囲は import 先のソースから見て判定する（自分の構造体の非公開のフィールドは使える）
    structs <- inFile (modPath m) (layoutStructs (viewOwner v) (Map.unions (map snd resolved)))
    -- シグネチャの配列の長さは import 先自身の const で解決するので、グローバルを先に作る
    (globals, _) <- inFile (modPath im) (buildGlobals modName (viewScope v) structs (progGlobals (modProgram im)))
    sigs <- inFile (modPath im) (buildFnSigs modName (viewScope v) structs globals (progFns (modProgram im)) (progExterns (modProgram im)))
    let pubNames = Map.fromList [(name, ()) | name <- publicNames (modProgram im)]
    pure (modPath im, Map.delete "main" (Map.intersection sigs pubNames), Map.intersection globals pubNames)
  -- fn・const・static は同じ名前空間を共有するため、まとめて衝突を検査する
  _ <- foldM addNames Map.empty [(path, [(n, True) | n <- Map.keys sigs] ++ [(n, False) | n <- Map.keys globals]) | (path, sigs, globals) <- perFile]
  names <- importedTypeNames m
  pure
    Imports
      { impSigs = Map.unions [sigs | (_, sigs, _) <- perFile],
        impGlobals = Map.unions [globals | (_, _, globals) <- perFile],
        impTypeNames = names,
        -- 自ソースの構造体は compile が解決する
        impStructFields = Map.unions [fields | (v, fields) <- resolved, isJust (viewOwner v)]
      }
  where
    viewPath = modPath . viewModule
    viewProgram = modProgram . viewModule
    -- コンパイル中のソース（m）の構造体は名前のまま、ほかのソースの構造体はモジュール名を付けて区別する
    ownerOf im
      | modCanonical im == modCanonical m = pure Nothing
      | otherwise = Just <$> inFile (modPath im) (moduleNameOf im)
    structView im = do
      owner <- ownerOf im
      names <- importedTypeNames im
      scope <- inFile (modPath im) (structScope owner (progStructs (modProgram im)) (progEnums (modProgram im)) names)
      pure (StructView im owner scope)
    -- im が直接 import したソースの pub の構造体・enum
    importedTypeNames im = do
      imported <- directImports im
      entries <- forM imported $ \dep -> do
        owner <- ownerOf dep
        pure
          ( [(name, (modPath dep, TStruct (structKey owner name))) | StructDecl Public name _ <- progStructs (modProgram dep)]
              ++ [(name, (modPath dep, enumType owner decl)) | decl@(EnumDecl Public name _) <- progEnums (modProgram dep)]
          )
      Map.map snd <$> foldM (addTypeName im) Map.empty (concat entries)
    addTypeName im seen (name, entry@(path, ty)) = case Map.lookup name seen of
      Just (other, _) -> throwE (modPath im ++ ": " ++ typeKind ty ++ " " ++ definedInBoth False name other path)
      Nothing -> pure (Map.insert name entry seen)
    -- ソースで定義した構造体・enum の (structKey の名前, 解決済みの型)
    ownTypes owner prog =
      [(structKey owner name, TStruct (structKey owner name)) | StructDecl _ name _ <- progStructs prog]
        ++ [(structKey owner name, enumType owner decl) | decl@(EnumDecl _ name _) <- progEnums prog]
    -- 別ディレクトリの同名のソース（-c でだけ起こる）は、モジュール名では構造体を区別できない
    addTypes owners (root, path, keys) = foldM add owners keys
      where
        add acc (kind, key) = case Map.lookup key acc of
          Just other -> throwE (root ++ ": " ++ kind ++ " " ++ definedInBoth False key other path)
          Nothing -> pure (Map.insert key path acc)
    addNames owners (path, names) =
      foldM
        ( \acc (name, isFn) -> case Map.lookup name acc of
            Just (other, otherIsFn) -> throwE (modPath m ++ ": " ++ definedInBoth (isFn && otherIsFn) name other path)
            Nothing -> pure (Map.insert name (path, isFn) acc)
        )
        owners
        names

-- 構造体を解決するときの、1つのソースの見え方
data StructView = StructView
  { viewModule :: Module,
    -- 構造体の名前に付けるモジュール名（コンパイル中のソースなら Nothing）
    viewOwner :: Maybe String,
    -- そのソースから見える構造体
    viewScope :: StructScope
  }

-- 直接 import したソース（同じファイルは1回だけ）
directImports :: Module -> BuildM [Module]
directImports m = resolveImports m >>= fmap (dedupeBy modCanonical) . mapM loadModule

-- シンボル名のマングリングに使うモジュール名（ソースファイルの basename から求める）
moduleNameOf :: Module -> Either String String
moduleNameOf = moduleName . takeBaseName . modPath

-- 同名の定義が2つのソースにあるときのメッセージ（fn同士なら従来どおり "function f ..."）
definedInBoth :: Bool -> String -> FilePath -> FilePath -> String
definedInBoth bothFns name a b =
  (if bothFns then "function " else "") ++ name ++ " is defined in both " ++ a ++ " and " ++ b

-- コンパイル〜リンク一括処理の対象となるソースを、入力から import を再帰的にたどって集める
-- （同じファイルは1回だけ。importが循環していても、共有するのはシグネチャだけなので問題ない）
collectSources :: [FilePath] -> BuildM [Module]
collectSources roots = reverse <$> foldM visit [] roots
  where
    visit acc path = do
      m <- loadModule path
      if any ((== modCanonical m) . modCanonical) acc
        then pure acc
        else do
          imports <- resolveImports m
          foldM visit (m : acc) imports

-- リンクする全ソースを通した検査: main がちょうど1つあること。
-- fn・static のシンボル名はモジュール名（basename）を含み、一括処理では中間ファイル名の検査で basename の
-- 一意性が保証されるため、シンボルの重複は起こらない（main は別扱い）
checkLinkUnits :: [Module] -> BuildM ()
checkLinkUnits mods = do
  let mains = [modPath m | m <- mods, "main" `elem` fnNames m]
  case mains of
    [] -> throwE "missing function: main"
    [_] -> pure ()
    _ -> throwE ("function main is defined in multiple files: " ++ unwords mains)
  where
    fnNames m = [name | FnDecl _ name _ _ _ <- progFns (modProgram m)]

assemble :: FilePath -> FilePath -> BuildM ()
assemble asmPath objPath = gcc ["-c", asmPath, "-g", "-o", objPath]

link :: [FilePath] -> FilePath -> BuildM ()
link objs outPath = gcc (objs ++ ["-o", outPath])

-- gcc を呼び出す（失敗時は gcc の標準エラー出力をエラーメッセージにする）
gcc :: [String] -> BuildM ()
gcc args = do
  (code, _out, err) <- io (readProcessWithExitCode "gcc" args "")
  case code of
    ExitSuccess -> pure ()
    ExitFailure _ -> throwE ("gcc failed: gcc " ++ unwords args ++ "\n" ++ err)

liftEither :: Either String a -> BuildM a
liftEither = either throwE pure

-- ファイル単位の処理のエラーにファイル名を前置する
inFile :: FilePath -> Either String a -> BuildM a
inFile path = either (throwE . ((path ++ ": ") ++)) pure

-- IO例外（ファイルの読み書きなど）をエラーメッセージへ変換する
io :: IO a -> BuildM a
io action = do
  r <- liftIO (try action)
  case r of
    Left e -> throwE (show (e :: IOException))
    Right a -> pure a

dedupeBy :: (Eq k) => (a -> k) -> [a] -> [a]
dedupeBy key = go []
  where
    go _ [] = []
    go seen (x : xs)
      | key x `elem` seen = go seen xs
      | otherwise = x : go (key x : seen) xs
