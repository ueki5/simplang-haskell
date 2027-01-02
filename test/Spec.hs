module Main where

import CodeGen (codegen)
import Compiler (CompiledModule (..), FnSig (..), Imports (..), Instr (..), Loc (..), SliceUnit (..), StaticData, StaticInit (..), StaticItem (..), compile, mangle, moduleName, noImports, run)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.ByteString qualified as BS
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf, isPrefixOf)
import Data.Map qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import Driver (BuildOpts (BuildOpts), CodegenInput (CodegenInput), Mode (..), Module (Module), build, setUtf8Encoding)
import Numeric (showHex)
import Parser (EnumDecl (..), Expr (..), ExternFn (..), FnDecl (..), ForIter (..), GlobalDecl (..), GlobalKind (..), Pattern (..), Program (..), RangeEnd (..), Signedness (..), Stmt (..), StructDecl (..), Token (..), Type, TypeOf (..), Visibility (..), Width (..), parse, tokenize)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, findExecutable, listDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath (normalise, takeDirectory, takeExtension, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess, readProcessWithExitCode)
import Test.Hspec
import Text.Pretty.Simple (pShowNoColor)

main :: IO ()
-- テストのプロセスも、ロケールによらず UTF-8 で入出力する（コンパイラの main と同じ）
main = (setUtf8Encoding >>) . hspec $ do
  describe "tokenize" $ do
    it "整数を変換する" $
      tokenize "42" `shouldBe` Right [TInt 42]
    it "空白をスキップする" $
      tokenize "1 + 2" `shouldBe` Right [TInt 1, TPlus, TInt 2]
    it "全演算子を変換する" $
      tokenize "+-*/" `shouldBe` Right [TPlus, TMinus, TStar, TSlash]
    it "括弧を変換する" $
      tokenize "(1)" `shouldBe` Right [TLParen, TInt 1, TRParen]
    it "波括弧を変換する" $
      tokenize "{ 1 }" `shouldBe` Right [TLBrace, TInt 1, TRBrace]
    it "未知の文字はエラー" $
      tokenize "1 + @" `shouldBe` Left "unexpected character: @"
    it "識別子を変換する" $
      tokenize "abc" `shouldBe` Right [TIdent "abc"]
    it "let予約語を変換する" $
      tokenize "let" `shouldBe` Right [TLet]
    it "let予約語で始まる識別子はTIdentのまま" $
      tokenize "letter" `shouldBe` Right [TIdent "letter"]
    it "コロン・代入・セミコロンを変換する" $
      tokenize "x: i64 = 1;"
        `shouldBe` Right [TIdent "x", TColon, TIdent "i64", TAssign, TInt 1, TSemicolon]
    it "==演算子を変換する" $
      tokenize "==" `shouldBe` Right [TEq]
    it "!=演算子を変換する" $
      tokenize "!=" `shouldBe` Right [TNeq]
    it "<演算子を変換する" $
      tokenize "<" `shouldBe` Right [TLt]
    it "<=演算子を変換する" $
      tokenize "<=" `shouldBe` Right [TLe]
    it ">演算子を変換する" $
      tokenize ">" `shouldBe` Right [TGt]
    it ">=演算子を変換する" $
      tokenize ">=" `shouldBe` Right [TGe]
    it "<=/>=は2文字トークンとして認識され、<+=や>+=に分割されない" $
      tokenize "<= >=" `shouldBe` Right [TLe, TGe]
    it "!演算子を変換する" $
      tokenize "!" `shouldBe` Right [TBang]
    it "=単体は引き続きTAssignになる（==との判別の回帰確認）" $
      tokenize "=" `shouldBe` Right [TAssign]
    it "true/false予約語を変換する" $
      tokenize "true false" `shouldBe` Right [TTrue, TFalse]
    it "true/falseで始まる識別子はTIdentのまま" $
      tokenize "truest falsely" `shouldBe` Right [TIdent "truest", TIdent "falsely"]
    it "as予約語を変換する" $
      tokenize "x as i64" `shouldBe` Right [TIdent "x", TAs, TIdent "i64"]
    it "asで始まる識別子はTIdentのまま" $
      tokenize "ask as_x" `shouldBe` Right [TIdent "ask", TIdent "as_x"]
    it "to_i64/to_i32は予約語ではなく識別子になる" $
      tokenize "to_i64 to_i32" `shouldBe` Right [TIdent "to_i64", TIdent "to_i32"]
    it "if/else予約語を変換する" $
      tokenize "if else" `shouldBe` Right [TIf, TElse]
    it "if/elseで始まる識別子はTIdentのまま" $
      tokenize "iffy elsewhere" `shouldBe` Right [TIdent "iffy", TIdent "elsewhere"]
    it "while/break/continue予約語を変換する" $
      tokenize "while break continue" `shouldBe` Right [TWhile, TBreak, TContinue]
    it "for/in と範囲の .. / ..= を変換する" $ do
      tokenize "for i in 0..n" `shouldBe` Right [TFor, TIdent "i", TIn, TInt 0, TDotDot, TIdent "n"]
      tokenize "1u8..=5 a.b forx int" `shouldBe` Right [TIntSuffixed 1 (TyInt Unsigned W8), TDotDotEq, TInt 5, TIdent "a", TDot, TIdent "b", TIdent "forx", TIdent "int"]
    it "while/break/continueで始まる識別子はTIdentのまま" $
      tokenize "whiley breaker continued"
        `shouldBe` Right [TIdent "whiley", TIdent "breaker", TIdent "continued"]
    it "fn/return予約語を変換する" $
      tokenize "fn return" `shouldBe` Right [TFn, TReturn]
    it "fn/returnで始まる識別子はTIdentのまま" $
      tokenize "fnord returned" `shouldBe` Right [TIdent "fnord", TIdent "returned"]
    it "->演算子を変換する" $
      tokenize "->" `shouldBe` Right [TArrow]
    it "->は2文字トークンとして認識され、-と>に分割されない" $
      tokenize "a -> b" `shouldBe` Right [TIdent "a", TArrow, TIdent "b"]
    it "-単体は引き続きTMinusになる（->との判別の回帰確認）" $
      tokenize "1 - 2" `shouldBe` Right [TInt 1, TMinus, TInt 2]
    it "カンマを変換する" $
      tokenize "a, b" `shouldBe` Right [TIdent "a", TComma, TIdent "b"]
    it "&演算子を変換する" $
      tokenize "&" `shouldBe` Right [TAmp]
    it "&で始まる識別子とは別トークンとして分割される" $
      tokenize "&a" `shouldBe` Right [TAmp, TIdent "a"]
    it "&&は1つのTAndAndになる（型と前置の位置ではパーサが & 2つに分ける）" $
      tokenize "&&i64" `shouldBe` Right [TAndAnd, TIdent "i64"]
    it "i64サフィックス付き整数リテラルを変換する" $
      tokenize "9999i64" `shouldBe` Right [TIntSuffixed 9999 (TyInt Signed W64)]
    it "i32サフィックス付き整数リテラルを変換する" $
      tokenize "123i32" `shouldBe` Right [TIntSuffixed 123 (TyInt Signed W32)]
    it "サフィックス付き整数リテラルは空白を挟まなくても後続トークンと分割される" $
      tokenize "9999i64+1" `shouldBe` Right [TIntSuffixed 9999 (TyInt Signed W64), TPlus, TInt 1]
    it "u32/u64サフィックス付き整数リテラルを変換する" $
      tokenize "5u32 7u64" `shouldBe` Right [TIntSuffixed 5 (TyInt Unsigned W32), TIntSuffixed 7 (TyInt Unsigned W64)]
    it "u64の最大値・2^64以上の値もそのまま保持する" $
      tokenize "18446744073709551615u64 18446744073709551616" `shouldBe` Right [TIntSuffixed 18446744073709551615 (TyInt Unsigned W64), TInt 18446744073709551616]
    it "u32の後に識別子文字が続く場合はエラー" $
      tokenize "5u32x" `shouldBe` Left "invalid suffix for integer literal: u32x"
    it "数字の直後の英字が型サフィックスでなければエラー" $
      tokenize "10abc" `shouldBe` Left "invalid suffix for integer literal: abc"
    it "'i64'/'i32'の直後に識別子構成文字が続く場合はエラー" $
      tokenize "10i64x" `shouldBe` Left "invalid suffix for integer literal: i64x"

  describe "parse" $ do
    it "整数リテラル" $
      parseMain [TInt 5] `shouldBe` Right ([], [], Lit 5)
    it "i64サフィックス付き整数リテラル" $
      parseMain [TIntSuffixed 9999 (TyInt Signed W64)] `shouldBe` Right ([], [], LitTyped 9999 (TyInt Signed W64))
    it "i32サフィックス付き整数リテラル" $
      parseMain [TIntSuffixed 123 (TyInt Signed W32)] `shouldBe` Right ([], [], LitTyped 123 (TyInt Signed W32))
    it "サフィックス付き整数リテラルの加算" $
      parseMain [TIntSuffixed 1 (TyInt Signed W64), TPlus, TInt 2]
        `shouldBe` Right ([], [], Add (LitTyped 1 (TyInt Signed W64)) (Lit 2))
    it "加算" $
      parseMain [TInt 1, TPlus, TInt 2] `shouldBe` Right ([], [], Add (Lit 1) (Lit 2))
    it "減算" $
      parseMain [TInt 3, TMinus, TInt 1] `shouldBe` Right ([], [], Sub (Lit 3) (Lit 1))
    it "乗算が加算より優先される" $
      parseMain [TInt 1, TPlus, TInt 2, TStar, TInt 3]
        `shouldBe` Right ([], [], Add (Lit 1) (Mul (Lit 2) (Lit 3)))
    it "括弧で優先度を変える" $
      parseMain [TLParen, TInt 1, TPlus, TInt 2, TRParen, TStar, TInt 3]
        `shouldBe` Right ([], [], Mul (Add (Lit 1) (Lit 2)) (Lit 3))
    it "単項マイナス" $
      parseMain [TMinus, TInt 5] `shouldBe` Right ([], [], Neg (Lit 5))
    it "空のmain本体は末尾式 ()" $
      parseMain [] `shouldBe` Right ([], [], UnitLit)
    it "変数参照" $
      parseMain [TIdent "x"] `shouldBe` Right ([], [], Var "x")
    it "let宣言（i64）" $
      parseMain [TLet, TIdent "x", TColon, TIdent "i64", TAssign, TInt 1, TSemicolon, TIdent "x"]
        `shouldBe` Right ([], [SLet "x" (TyInt Signed W64) (Lit 1)], Var "x")
    it "let宣言（i32）" $
      parseMain [TLet, TIdent "x", TColon, TIdent "i32", TAssign, TInt 1, TSemicolon, TIdent "x"]
        `shouldBe` Right ([], [SLet "x" (TyInt Signed W32) (Lit 1)], Var "x")
    it "let宣言（bool）" $
      parseMain [TLet, TIdent "x", TColon, TIdent "bool", TAssign, TTrue, TSemicolon, TIdent "x"]
        `shouldBe` Right ([], [SLet "x" TBool (BoolLit True)], Var "x")
    it "let宣言（&i64、アドレス取得）" $
      parseMain
        [ TLet,
          TIdent "a",
          TColon,
          TIdent "i64",
          TAssign,
          TInt 0,
          TSemicolon,
          TLet,
          TIdent "b",
          TColon,
          TAmp,
          TIdent "i64",
          TAssign,
          TAmp,
          TIdent "a",
          TSemicolon,
          TIdent "b"
        ]
        `shouldBe` Right
          ( [],
            [SLet "a" (TyInt Signed W64) (Lit 0), SLet "b" (TPtr (TyInt Signed W64)) (AddrOf (Var "a"))],
            Var "b"
          )
    it "let宣言（&&i64、ポインタのポインタ）" $
      parseMain [TLet, TIdent "b", TColon, TAmp, TAmp, TIdent "i64", TAssign, TIdent "b", TSemicolon, TIdent "b"]
        `shouldBe` Right ([], [SLet "b" (TPtr (TPtr (TyInt Signed W64))) (Var "b")], Var "b")
    it "let宣言（&bool）" $
      parseMain [TLet, TIdent "b", TColon, TAmp, TIdent "bool", TAssign, TIdent "b", TSemicolon, TIdent "b"]
        `shouldBe` Right ([], [SLet "b" (TPtr TBool) (Var "b")], Var "b")
    it "デリファレンス（*式）" $
      parseMain [TStar, TIdent "b"] `shouldBe` Right ([], [], Deref (Var "b"))
    it "二重デリファレンス（**式）" $
      parseMain [TStar, TStar, TIdent "p"] `shouldBe` Right ([], [], Deref (Deref (Var "p")))
    it "アドレス取得と乗算は位置で判別される（回帰確認）: 1 * 2 は不変" $
      parseMain [TInt 1, TStar, TInt 2] `shouldBe` Right ([], [], Mul (Lit 1) (Lit 2))
    it "被乗数側のデリファレンス: a * *b" $
      parseMain [TIdent "a", TStar, TStar, TIdent "b"]
        `shouldBe` Right ([], [], Mul (Var "a") (Deref (Var "b")))
    it "乗数側のデリファレンス: *a * b" $
      parseMain [TStar, TIdent "a", TStar, TIdent "b"]
        `shouldBe` Right ([], [], Mul (Deref (Var "a")) (Var "b"))
    it "アドレス取得演算子（&式）" $
      parseMain [TAmp, TIdent "a"] `shouldBe` Right ([], [], AddrOf (Var "a"))
    it "アドレス取得したポインタのデリファレンス（&*p）" $
      parseMain [TAmp, TStar, TIdent "p"] `shouldBe` Right ([], [], AddrOf (Deref (Var "p")))
    it "代入文" $
      parseMain
        [ TLet,
          TIdent "x",
          TColon,
          TIdent "i64",
          TAssign,
          TInt 1,
          TSemicolon,
          TIdent "x",
          TAssign,
          TInt 2,
          TSemicolon,
          TIdent "x"
        ]
        `shouldBe` Right ([], [SLet "x" (TyInt Signed W64) (Lit 1), SAssign "x" (Lit 2)], Var "x")
    it "let宣言（型注釈省略）: コロンが無ければSLetInferredとしてパースする" $
      parseMain [TLet, TIdent "x", TAssign, TInt 1, TSemicolon, TIdent "x"]
        `shouldBe` Right ([], [SLetInferred "x" (Lit 1)], Var "x")
    it "let宣言（型注釈省略、サフィックス付きリテラル）" $
      parseMain [TLet, TIdent "x", TAssign, TIntSuffixed 1 (TyInt Signed W32), TSemicolon, TIdent "x"]
        `shouldBe` Right ([], [SLetInferred "x" (LitTyped 1 (TyInt Signed W32))], Var "x")
    it "let宣言（型注釈あり・省略）が混在しても両方正しくパースされる" $
      parseMain
        [ TLet,
          TIdent "a",
          TColon,
          TIdent "i32",
          TAssign,
          TInt 1,
          TSemicolon,
          TLet,
          TIdent "b",
          TAssign,
          TIdent "a",
          TSemicolon,
          TIdent "b"
        ]
        `shouldBe` Right
          ([], [SLet "a" (TyInt Signed W32) (Lit 1), SLetInferred "b" (Var "a")], Var "b")
    it "let宣言（型注釈省略）で=が無ければエラー" $
      parseMain [TLet, TIdent "x", TInt 1, TSemicolon, TIdent "x"] `shouldSatisfy` isLeft
    it "let宣言で組み込みの型名以外は構造体名とみなす（未定義ならcompileでエラー）" $
      parseMain [TLet, TIdent "x", TColon, TIdent "i16", TAssign, TInt 1, TSemicolon, TIdent "x"]
        `shouldBe` Right ([], [SLet "x" (TStruct "i16") (Lit 1)], Var "x")
    it "let宣言で=が無ければエラー" $
      parseMain [TLet, TIdent "x", TColon, TIdent "i64", TInt 1, TSemicolon, TIdent "x"]
        `shouldSatisfy` isLeft
    it "文の終端に;が無ければエラー" $
      parseMain [TLet, TIdent "x", TColon, TIdent "i64", TAssign, TInt 1, TIdent "x"]
        `shouldSatisfy` isLeft
    it "文だけのmain本体は末尾式 () に脱糖する" $
      parseMain [TLet, TIdent "x", TColon, TIdent "i64", TAssign, TInt 1, TSemicolon]
        `shouldBe` Right ([], [SLet "x" (TyInt Signed W64) (Lit 1)], UnitLit)
    it "末尾式の後に;を書くと式文になる" $
      parseMain [TInt 1, TSemicolon] `shouldBe` Right ([], [SExpr (Lit 1)], UnitLit)
    it "boolリテラル（true）" $
      parseMain [TTrue] `shouldBe` Right ([], [], BoolLit True)
    it "boolリテラル（false）" $
      parseMain [TFalse] `shouldBe` Right ([], [], BoolLit False)
    it "等価演算子" $
      parseMain [TInt 1, TEq, TInt 2] `shouldBe` Right ([], [], Eq (Lit 1) (Lit 2))
    it "非等価演算子" $
      parseMain [TInt 1, TNeq, TInt 2] `shouldBe` Right ([], [], Neq (Lit 1) (Lit 2))
    it "小なり演算子" $
      parseMain [TInt 1, TLt, TInt 2] `shouldBe` Right ([], [], Lt (Lit 1) (Lit 2))
    it "以下演算子" $
      parseMain [TInt 1, TLe, TInt 2] `shouldBe` Right ([], [], Le (Lit 1) (Lit 2))
    it "大なり演算子" $
      parseMain [TInt 1, TGt, TInt 2] `shouldBe` Right ([], [], Gt (Lit 1) (Lit 2))
    it "以上演算子" $
      parseMain [TInt 1, TGe, TInt 2] `shouldBe` Right ([], [], Ge (Lit 1) (Lit 2))
    it "比較演算子は加減算より優先順位が低い" $
      parseMain [TInt 1, TPlus, TInt 2, TLt, TInt 3]
        `shouldBe` Right ([], [], Lt (Add (Lit 1) (Lit 2)) (Lit 3))
    it "比較演算子は等価演算子より強く結合する" $
      parseMain [TInt 1, TLt, TInt 2, TEq, TTrue]
        `shouldBe` Right ([], [], Eq (Lt (Lit 1) (Lit 2)) (BoolLit True))
    it "括弧内の比較演算子をパースできる" $
      parseMain [TLParen, TInt 1, TLt, TInt 2, TRParen]
        `shouldBe` Right ([], [], Lt (Lit 1) (Lit 2))
    it "否定演算子" $
      parseMain [TBang, TTrue] `shouldBe` Right ([], [], Not (BoolLit True))
    it "等価演算子は加減算より優先順位が低い" $
      parseMain [TInt 1, TPlus, TInt 2, TEq, TInt 3]
        `shouldBe` Right ([], [], Eq (Add (Lit 1) (Lit 2)) (Lit 3))
    it "否定演算子は等価演算子より強く結合する" $
      parseMain [TBang, TTrue, TEq, TFalse]
        `shouldBe` Right ([], [], Eq (Not (BoolLit True)) (BoolLit False))
    it "括弧内の等価演算子をパースできる" $
      parseMain [TLParen, TInt 1, TEq, TInt 1, TRParen]
        `shouldBe` Right ([], [], Eq (Lit 1) (Lit 1))
    it "as i64キャスト" $
      parseMain [TIdent "x", TAs, TIdent "i64"] `shouldBe` Right ([], [], Cast (Var "x") (TyInt Signed W64))
    it "as i32キャスト" $
      parseMain [TInt 64, TAs, TIdent "i32"] `shouldBe` Right ([], [], Cast (Lit 64) (TyInt Signed W32))
    it "キャストは左結合で連鎖できる" $
      parseMain [TIdent "x", TAs, TIdent "i32", TAs, TIdent "i64"]
        `shouldBe` Right ([], [], Cast (Cast (Var "x") (TyInt Signed W32)) (TyInt Signed W64))
    it "単項マイナスはasより強く結合する" $
      parseMain [TMinus, TIdent "x", TAs, TIdent "i64"]
        `shouldBe` Right ([], [], Cast (Neg (Var "x")) (TyInt Signed W64))
    it "デリファレンスはasより強く結合する" $
      parseMain [TStar, TIdent "p", TAs, TIdent "i64"]
        `shouldBe` Right ([], [], Cast (Deref (Var "p")) (TyInt Signed W64))
    it "asは乗算より強く結合する" $
      parseMain [TIdent "a", TStar, TIdent "b", TAs, TIdent "i64"]
        `shouldBe` Right ([], [], Mul (Var "a") (Cast (Var "b") (TyInt Signed W64)))
    it "asは加算より強く結合する" $
      parseMain [TIdent "a", TPlus, TIdent "b", TAs, TIdent "i64"]
        `shouldBe` Right ([], [], Add (Var "a") (Cast (Var "b") (TyInt Signed W64)))
    it "括弧で囲んだ式をキャストできる" $
      parseMain [TLParen, TIdent "a", TPlus, TIdent "b", TRParen, TAs, TIdent "i64"]
        `shouldBe` Right ([], [], Cast (Add (Var "a") (Var "b")) (TyInt Signed W64))
    it "boolへのキャストはエラー" $
      parseMain [TIdent "x", TAs, TIdent "bool"]
        `shouldBe` Left "invalid cast target: only integer types and char are allowed"
    it "ポインタ型へのキャストはエラー" $
      parseMain [TIdent "x", TAs, TAmp, TIdent "i64"]
        `shouldBe` Left "invalid cast target: only integer types and char are allowed"
    it "未知の型へのキャストはエラー" $
      parseMain [TIdent "x", TAs, TIdent "foo"] `shouldBe` Left "invalid cast target: only integer types and char are allowed"
    it "as u32キャスト" $
      parseMain [TIdent "x", TAs, TIdent "u32"] `shouldBe` Right ([], [], Cast (Var "x") (TyInt Unsigned W32))
    it "as u64キャスト" $
      parseMain [TIdent "x", TAs, TIdent "u64"] `shouldBe` Right ([], [], Cast (Var "x") (TyInt Unsigned W64))
    it "u32/u64の型注釈付きlet" $
      parseMain [TLet, TIdent "x", TColon, TIdent "u32", TAssign, TInt 1, TSemicolon, TIdent "x"]
        `shouldBe` Right ([], [SLet "x" (TyInt Unsigned W32) (Lit 1)], Var "x")
    it "u32サフィックス付きリテラルをパースする" $
      parseMain [TIntSuffixed 5 (TyInt Unsigned W32)] `shouldBe` Right ([], [], LitTyped 5 (TyInt Unsigned W32))
    it "asの後に型が無いとエラー" $
      parseMain [TIdent "x", TAs] `shouldSatisfy` isLeft
    it "空ブロック" $
      parseMain [TLBrace, TRBrace, TInt 5]
        `shouldBe` Right ([], [SExprWithBlock (Block ([], UnitLit))], Lit 5)
    it "ブロック内にlet文を含む" $
      parseMain
        [ TLBrace,
          TLet,
          TIdent "x",
          TColon,
          TIdent "i64",
          TAssign,
          TInt 1,
          TSemicolon,
          TRBrace,
          TInt 2
        ]
        `shouldBe` Right ([], [SExprWithBlock (Block ([SLet "x" (TyInt Signed W64) (Lit 1)], UnitLit))], Lit 2)
    it "ネストしたブロック" $
      parseMain [TLBrace, TLBrace, TRBrace, TRBrace, TInt 1]
        `shouldBe` Right ([], [SExprWithBlock (Block ([], Block ([], UnitLit)))], Lit 1)
    it "閉じ括弧がないブロックはエラー" $
      parse [TFn, TIdent "main", TLParen, TRParen, TLBrace, TLBrace] `shouldBe` Left "expected closing brace"
    it "if文（elseなし）" $
      parseMain [TIf, TTrue, TLBrace, TRBrace, TInt 1]
        `shouldBe` Right ([], [SExprWithBlock (If [(BoolLit True, ([], UnitLit))] Nothing)], Lit 1)
    it "if-else文" $
      parseMain [TIf, TTrue, TLBrace, TRBrace, TElse, TLBrace, TRBrace, TInt 1]
        `shouldBe` Right ([], [SExprWithBlock (If [(BoolLit True, ([], UnitLit))] (Just ([], UnitLit)))], Lit 1)
    it "if-else if-else文（複数のelse if）" $
      parseMain
        [ TIf,
          TTrue,
          TLBrace,
          TRBrace,
          TElse,
          TIf,
          TFalse,
          TLBrace,
          TRBrace,
          TElse,
          TIf,
          TTrue,
          TLBrace,
          TRBrace,
          TElse,
          TLBrace,
          TRBrace,
          TInt 1
        ]
        `shouldBe` Right
          ( [],
            [SExprWithBlock (If [(BoolLit True, ([], UnitLit)), (BoolLit False, ([], UnitLit)), (BoolLit True, ([], UnitLit))] (Just ([], UnitLit)))],
            Lit 1
          )
    it "if文の本体にlet文を含む" $
      parseMain
        [ TIf,
          TTrue,
          TLBrace,
          TLet,
          TIdent "x",
          TColon,
          TIdent "i64",
          TAssign,
          TInt 1,
          TSemicolon,
          TRBrace,
          TInt 2
        ]
        `shouldBe` Right ([], [SExprWithBlock (If [(BoolLit True, ([SLet "x" (TyInt Signed W64) (Lit 1)], UnitLit))] Nothing)], Lit 2)
    it "ブロックの最後のifはブロックの末尾式になる" $
      parseMain [TLBrace, TIf, TTrue, TLBrace, TRBrace, TRBrace, TInt 1]
        `shouldBe` Right ([], [SExprWithBlock (Block ([], If [(BoolLit True, ([], UnitLit))] Nothing))], Lit 1)
    it "if文の条件式が無ければエラー" $
      parseMain [TIf, TLBrace, TRBrace, TInt 1] `shouldSatisfy` isLeft
    it "if文で閉じ波括弧がなければエラー" $
      parseMain [TIf, TTrue, TLBrace, TInt 1] `shouldBe` Left "expected closing brace"
    it "elseの後にifも{もなければエラー" $
      parseMain [TIf, TTrue, TLBrace, TRBrace, TElse, TInt 1] `shouldSatisfy` isLeft
    it "elseで入力が終わるとエラー" $
      parseMain [TIf, TTrue, TLBrace, TRBrace, TElse] `shouldSatisfy` isLeft
    it "while文" $
      parseMain [TWhile, TTrue, TLBrace, TRBrace, TInt 1]
        `shouldBe` Right ([], [SExprWithBlock (While (BoolLit True) ([], UnitLit))], Lit 1)
    it "while文の本体にlet文とbreak文を含む" $
      parseMain
        [ TWhile,
          TTrue,
          TLBrace,
          TLet,
          TIdent "x",
          TColon,
          TIdent "i64",
          TAssign,
          TInt 1,
          TSemicolon,
          TBreak,
          TSemicolon,
          TRBrace,
          TInt 2
        ]
        `shouldBe` Right ([], [SExprWithBlock (While (BoolLit True) ([SLet "x" (TyInt Signed W64) (Lit 1), SBreak], UnitLit))], Lit 2)
    it "continue文" $
      parseMain [TWhile, TTrue, TLBrace, TContinue, TSemicolon, TRBrace, TInt 1]
        `shouldBe` Right ([], [SExprWithBlock (While (BoolLit True) ([SContinue], UnitLit))], Lit 1)
    it "ブロックの最後のwhileはブロックの末尾式になる" $
      parseMain [TLBrace, TWhile, TTrue, TLBrace, TRBrace, TRBrace, TInt 1]
        `shouldBe` Right ([], [SExprWithBlock (Block ([], While (BoolLit True) ([], UnitLit)))], Lit 1)
    it "while文の条件式が無ければエラー" $
      parseMain [TWhile, TLBrace, TRBrace, TInt 1] `shouldSatisfy` isLeft
    it "while文で閉じ波括弧がなければエラー" $
      parseMain [TWhile, TTrue, TLBrace, TInt 1] `shouldBe` Left "expected closing brace"
    it "break文に;が無ければエラー" $
      parseMain [TWhile, TTrue, TLBrace, TBreak, TRBrace, TInt 1] `shouldSatisfy` isLeft
    it "continue文に;が無ければエラー" $
      parseMain [TWhile, TTrue, TLBrace, TContinue, TRBrace, TInt 1] `shouldSatisfy` isLeft

  describe "parse（fn定義・呼び出し・return）" $ do
    let parseSrc src = tokenize src >>= fmap splitMain . parse
    it "引数無しのfn定義" $
      parseSrc "fn f() -> i64 {\n1\n}\nfn main() -> i64 {\n2\n}"
        `shouldBe` Right ([FnDecl Private "f" [] (TyInt Signed W64) ([], Lit 1)], [], Lit 2)
    it "引数1個のfn定義" $
      parseSrc "fn f(a: i64) -> i64 {\na\n}\nfn main() -> i64 {\n2\n}"
        `shouldBe` Right ([FnDecl Private "f" [("a", TyInt Signed W64)] (TyInt Signed W64) ([], Var "a")], [], Lit 2)
    it "引数複数個のfn定義（型が混在してもパースできる。型検査は別）" $
      parseSrc "fn f(a: i64, b: i32, c: bool) -> i64 {\na\n}\nfn main() -> i64 {\n2\n}"
        `shouldBe` Right
          ( [ FnDecl
                Private
                "f"
                [("a", TyInt Signed W64), ("b", TyInt Signed W32), ("c", TBool)]
                (TyInt Signed W64)
                ([], Var "a")
            ],
            [],
            Lit 2
          )
    it "fn本体は文の列＋末尾式を持てる" $
      parseSrc "fn f() -> i64 {\nlet x: i64 = 1;\nx\n}\nfn main() -> i64 {\n2\n}"
        `shouldBe` Right
          ( [FnDecl Private "f" [] (TyInt Signed W64) ([SLet "x" (TyInt Signed W64) (Lit 1)], Var "x")],
            [],
            Lit 2
          )
    it "fn定義は複数並べられる" $
      parseSrc "fn f() -> i64 {\n1\n}\nfn g() -> i64 {\n2\n}\nfn main() -> i64 {\n3\n}"
        `shouldBe` Right
          ( [ FnDecl Private "f" [] (TyInt Signed W64) ([], Lit 1),
              FnDecl Private "g" [] (TyInt Signed W64) ([], Lit 2)
            ],
            [],
            Lit 3
          )
    it "fn定義はmainの前後どちらにも書ける" $
      parseSrc "fn main() -> i64 {\nlet a: i64 = 1;\nlet b: i64 = 2;\na + b\n}\nfn f() -> i64 {\n1\n}"
        `shouldBe` Right
          ( [FnDecl Private "f" [] (TyInt Signed W64) ([], Lit 1)],
            [SLet "a" (TyInt Signed W64) (Lit 1), SLet "b" (TyInt Signed W64) (Lit 2)],
            Add (Var "a") (Var "b")
          )
    it "fn本体の末尾式を省略すると () に脱糖する（型の不一致はcompile側で検出）" $
      parseSrc "fn f() -> i64 {\nlet x: i64 = 1;\n}\nfn main() -> i64 {\n2\n}"
        `shouldBe` Right ([FnDecl Private "f" [] (TyInt Signed W64) ([SLet "x" (TyInt Signed W64) (Lit 1)], UnitLit)], [], Lit 2)
    it "パラメータの型注釈は省略できない" $
      parseSrc "fn add(a, b: i64) -> i64 {\na + b\n}\nfn main() -> i64 {\n0\n}"
        `shouldBe` Left "expected ':' and type after parameter name: a"
    it "戻り値型を省略すると () とする（Rustと同じ）" $
      parseSrc "fn f(a: i64) {\n}\nfn main() -> i64 {\n0\n}"
        `shouldBe` Right ([FnDecl Private "f" [("a", TyInt Signed W64)] TUnit ([], UnitLit)], [], Lit 0)
    it "-> () の明示は戻り値型の省略と同じ" $
      parseSrc "fn f(a: i64) -> () {\n}\nfn main() -> i64 {\n0\n}"
        `shouldBe` Right ([FnDecl Private "f" [("a", TyInt Signed W64)] TUnit ([], UnitLit)], [], Lit 0)
    it "引数無しの呼び出し式" $
      parseSrc "fn main() {\nf()\n}" `shouldBe` Right ([], [], Call "f" [])
    it "引数1個の呼び出し式" $
      parseSrc "fn main() {\nf(1)\n}" `shouldBe` Right ([], [], Call "f" [Lit 1])
    it "引数複数個の呼び出し式（カンマ区切り）" $
      parseSrc "fn main() {\nf(1, 2 + 3, x)\n}" `shouldBe` Right ([], [], Call "f" [Lit 1, Add (Lit 2) (Lit 3), Var "x"])
    it "呼び出し式は算術式の中で使える" $
      parseSrc "fn main() {\n1 + f(2)\n}" `shouldBe` Right ([], [], Add (Lit 1) (Call "f" [Lit 2]))
    it "呼び出し式は入れ子にできる" $
      parseSrc "fn main() {\nf(g(1))\n}" `shouldBe` Right ([], [], Call "f" [Call "g" [Lit 1]])
    it "return文（値付き）" $
      parseSrc "fn f() -> i64 {\nreturn 1;\n2\n}\nfn main() -> i64 {\n3\n}"
        `shouldBe` Right
          ( [FnDecl Private "f" [] (TyInt Signed W64) ([SReturn (Lit 1)], Lit 2)],
            [],
            Lit 3
          )
    it "値の無いreturn文は return () に脱糖する（型の不一致はcompile側で検出）" $
      parseSrc "fn f() -> i64 {\nreturn;\n1\n}\nfn main() -> i64 {\n2\n}"
        `shouldBe` Right ([FnDecl Private "f" [] (TyInt Signed W64) ([SReturn UnitLit], Lit 1)], [], Lit 2)
    it "return文に;が無ければエラー" $
      parseSrc "fn f() -> i64 {\nreturn 1\n2\n}\nfn main() {\n3\n}" `shouldSatisfy` isLeft

  describe "codegen" $ do
    it "プロローグにmainラベルを含む" $
      codegenMain [] (TyInt Signed W64) [] `shouldContain` "main:"
    it "Push nをmovabsq+pushq命令に変換する" $
      codegenMain [] (TyInt Signed W64) [Push 42] `shouldContain` "movabsq $42, %rax"
    it "IAdd W64をaddq命令に変換する" $
      codegenMain [] (TyInt Signed W64) [IAdd W64] `shouldContain` "addq"
    it "ISub W64をsubq命令に変換する" $
      codegenMain [] (TyInt Signed W64) [ISub W64] `shouldContain` "subq"
    it "IMul W64をimulq命令に変換する" $
      codegenMain [] (TyInt Signed W64) [IMul W64] `shouldContain` "imulq"
    it "IDiv W64をidivq命令に変換する" $
      codegenMain [] (TyInt Signed W64) [IDiv W64] `shouldContain` "idivq"
    it "INeg W64をnegq命令に変換する" $
      codegenMain [] (TyInt Signed W64) [INeg W64] `shouldContain` "negq"
    it "IAdd W32をaddl命令に変換する" $
      codegenMain [] (TyInt Signed W32) [IAdd W32] `shouldContain` "addl"
    it "ISub W32をsubl命令に変換する" $
      codegenMain [] (TyInt Signed W32) [ISub W32] `shouldContain` "subl"
    it "IMul W32をimull命令に変換する" $
      codegenMain [] (TyInt Signed W32) [IMul W32] `shouldContain` "imull"
    it "IDiv W32をidivl命令に変換する" $
      codegenMain [] (TyInt Signed W32) [IDiv W32] `shouldContain` "idivl"
    it "INeg W32をnegl命令に変換する" $
      codegenMain [] (TyInt Signed W32) [INeg W32] `shouldContain` "negl"
    it "IDivにゼロ除算チェックを含む" $
      codegenMain [] (TyInt Signed W64) [IDiv W64] `shouldContain` ".Ldiv_zero_error"
    it "IDiv W64は除数-1の場合に被除数を符号反転する（cmoveq）" $
      codegenMain [] (TyInt Signed W64) [IDiv W64] `shouldContain` "cmoveq"
    it "IDiv W32は除数-1の場合に被除数を符号反転する（cmovel）" $
      codegenMain [] (TyInt Signed W32) [IDiv W32] `shouldContain` "cmovel"
    it "IZext32をmovl %eax, %eaxに変換する（u32のゼロ拡張正規化）" $
      codegenMain [] (TyInt Unsigned W32) [Push 1, IZext32] `shouldContain` "movl  %eax, %eax"
    it "IDivU W32はdivlで符号なし除算する" $
      codegenMain [] (TyInt Unsigned W32) [IDivU W32] `shouldContain` "divl  %ecx"
    it "IDivU W64はdivqで符号なし除算する" $
      codegenMain [] (TyInt Unsigned W64) [IDivU W64] `shouldContain` "divq  %rcx"
    it "ICmpLtUはsetbを使う" $
      codegenMain [] TBool [ICmpLtU] `shouldContain` "setb  %al"
    it "ICmpGeUはsetaeを使う" $
      codegenMain [] TBool [ICmpGeU] `shouldContain` "setae %al"
    it "最終値がu32なら%uフォーマットを使う" $
      codegenMain [] (TyInt Unsigned W32) [] `shouldContain` "fmtU32(%rip)"
    it "最終値がu64なら%luフォーマットを使う" $
      codegenMain [] (TyInt Unsigned W64) [] `shouldContain` "fmtU64(%rip)"
    it "エピローグにprintf呼び出しを含む" $
      codegenMain [] (TyInt Signed W64) [] `shouldContain` "call  printf"
    it "最終値がi64なら%ldフォーマットを使う" $
      codegenMain [] (TyInt Signed W64) [] `shouldContain` "\"%ld\\n\""
    it "最終値がi32なら%dフォーマットを使う" $
      codegenMain [] (TyInt Signed W32) [] `shouldContain` "\"%d\\n\""
    it "Load W64をmovq+pushqに変換する" $
      codegenMain [] (TyInt Signed W64) [Load W64 (-8)] `shouldContain` "movq  -8(%rbp), %rax"
    it "Store W64をpopq+movqに変換する" $
      codegenMain [] (TyInt Signed W64) [Store W64 (-8)] `shouldContain` "movq  %rax, -8(%rbp)"
    it "Load W32をmovslq+pushqに変換する（符号拡張ロード）" $
      codegenMain [] (TyInt Signed W32) [Load W32 (-4)] `shouldContain` "movslq -4(%rbp), %rax"
    it "Store W32をpopq+movlに変換する（切り詰めストア）" $
      codegenMain [] (TyInt Signed W32) [Store W32 (-4)] `shouldContain` "movl  %eax, -4(%rbp)"
    it "変数がある場合はsubqでスタックフレームを確保する（16バイト境界へ切り上げ）" $
      codegenMain [] (TyInt Signed W64) [Store W64 (-8)] `shouldContain` "subq  $16, %rsp"
    it "変数が無ければsubqを出さない" $
      codegenMain [] (TyInt Signed W64) [] `shouldNotContain` "subq"
    it "printf呼び出し前にスタックアライメントを揃える" $
      codegenMain [] (TyInt Signed W64) [] `shouldContain` "andq  $-16, %rsp"
    it "エピローグはleave命令を使う" $
      codegenMain [] (TyInt Signed W64) [] `shouldContain` "leave"
    it "ICmpEqをcmpq+sete命令に変換する" $
      codegenMain [] (TyInt Signed W64) [ICmpEq] `shouldContain` "sete"
    it "ICmpNeをcmpq+setne命令に変換する" $
      codegenMain [] (TyInt Signed W64) [ICmpNe] `shouldContain` "setne"
    it "ICmpLtをcmpq+setl命令に変換する" $
      codegenMain [] (TyInt Signed W64) [ICmpLt] `shouldContain` "setl"
    it "ICmpLeをcmpq+setle命令に変換する" $
      codegenMain [] (TyInt Signed W64) [ICmpLe] `shouldContain` "setle"
    it "ICmpGtをcmpq+setg命令に変換する" $
      codegenMain [] (TyInt Signed W64) [ICmpGt] `shouldContain` "setg"
    it "ICmpGeをcmpq+setge命令に変換する" $
      codegenMain [] (TyInt Signed W64) [ICmpGe] `shouldContain` "setge"
    it "INotをxorq命令に変換する" $
      codegenMain [] (TyInt Signed W64) [INot] `shouldContain` "xorq"
    it "ISext32をcltq命令に変換する（as i64/as i32共通の符号拡張正規化）" $
      codegenMain [] (TyInt Signed W64) [ISext32] `shouldContain` "cltq"
    it "JmpIfZeroはpop+testq+je命令に変換する" $ do
      let asm = codegenMain [] (TyInt Signed W64) [JmpIfZero ".Lfoo"]
      asm `shouldContain` "testq %rax, %rax"
      asm `shouldContain` "je    .Lfoo"
    it "Jmpはjmp命令に変換する" $
      codegenMain [] (TyInt Signed W64) [Jmp ".Lfoo"] `shouldContain` "jmp   .Lfoo"
    it "Labelはラベル定義行に変換する" $
      codegenMain [] (TyInt Signed W64) [Label ".Lfoo"] `shouldContain` ".Lfoo:"
    it "最終値がboolなら分岐でtrue/false文字列を出力する" $ do
      let asm = codegenMain [] TBool []
      asm `shouldContain` "testq %rax, %rax"
      asm `shouldContain` "\"true\\n\""
      asm `shouldContain` "\"false\\n\""
    it "LoadAddrをleaq+pushqに変換する（実効アドレス計算）" $
      codegenMain [] (TyInt Signed W64) [LoadAddr (-8)] `shouldContain` "leaq  -8(%rbp), %rax"
    it "LoadInd W64をレジスタ間接movqに変換する" $
      codegenMain [] (TyInt Signed W64) [LoadInd W64] `shouldContain` "movq  (%rax), %rax"
    it "LoadInd W32をレジスタ間接movslqに変換する（符号拡張ロード）" $
      codegenMain [] (TyInt Signed W32) [LoadInd W32] `shouldContain` "movslq (%rax), %rax"
    it "最終値がポインタ型なら%pフォーマットを使う" $ do
      let asm = codegenMain [] (TPtr (TyInt Signed W64)) []
      asm `shouldContain` "fmtPtr"
      asm `shouldContain` "\"%p\\n\""

  describe "意味論エラー（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "let初期化式内の未宣言参照はエラー" $
      compileSource "fn main() -> i64 {\nlet x: i64 = y;\nx\n}" `shouldBe` Left "undeclared variable: y"
    it "let初期化式内の自己参照はエラー" $
      compileSource "fn main() -> i64 {\nlet x: i64 = x + 1;\nx\n}" `shouldBe` Left "undeclared variable: x"
    it "代入文右辺の未宣言参照はエラー" $
      compileSource "fn main() -> i64 {\nlet x: i64 = 1;\nx = y + 1;\nx\n}" `shouldBe` Left "undeclared variable: y"
    it "末尾式での未宣言参照はエラー" $
      compileSource "fn main() {\nlet x: i64 = 1;\ny\n}" `shouldBe` Left "undeclared variable: y"
    it "再宣言はエラー" $
      compileSource "fn main() -> i64 {\nlet x: i64 = 1;\nlet x: i64 = 2;\nx\n}"
        `shouldBe` Left "variable already declared: x"
    it "型注釈がi32/i64/bool以外はエラー" $
      compileSource "fn main() {\nlet x: i16 = 1;\nx\n}" `shouldBe` Left "unsupported type: i16"
    it "let初期化式でi32変数とi64変数を混在させるとエラー" $
      compileSource "fn main() -> i64 {\nlet x: i32 = 1;\nlet y: i64 = 2;\nlet z: i64 = x + y;\nz\n}"
        `shouldBe` Left "type mismatch: expected i64, found i32"
    it "代入文右辺でi32変数とi64変数を混在させるとエラー" $
      compileSource "fn main() -> i64 {\nlet x: i32 = 1;\nlet y: i64 = 2;\ny = x + 1;\ny\n}"
        `shouldBe` Left "type mismatch: expected i64, found i32"
    it "式文でi32変数とi64変数を混在させるとエラー" $
      compileSource "fn main() {\nlet x: i32 = 1;\nlet y: i64 = 2;\nx + y;\n}"
        `shouldBe` Left "type mismatch: i32 and i64"
    it "宣言した型と異なる型の変数を代入するとエラー" $
      compileSource "fn main() -> i32 {\nlet x: i32 = 1;\nlet y: i64 = 2;\nlet z: i32 = y;\nz\n}"
        `shouldBe` Left "type mismatch: expected i32, found i64"
    it "bool変数に整数リテラルを代入するとエラー" $
      compileSource "fn main() -> bool {\nlet x: bool = 1;\nx\n}"
        `shouldBe` Left "type mismatch: expected bool, found integer literal"
    it "整数変数にboolリテラルを代入するとエラー" $
      compileSource "fn main() -> i32 {\nlet x: i32 = true;\nx\n}"
        `shouldBe` Left "type mismatch: expected i32, found bool"
    it "i64サフィックス付きリテラル単体はi64としてコンパイルされる" $
      compileSource "fn main() -> i64 {\n9999i64\n}" `shouldBe` Right ([], TyInt Signed W64, [Push 9999, Label ".Lfn_end0"])
    it "i32サフィックス付きリテラル単体はi32としてコンパイルされる" $
      compileSource "fn main() -> i32 {\n9999i32\n}" `shouldBe` Right ([], TyInt Signed W32, [Push 9999, Label ".Lfn_end0"])
    it "i64サフィックス付きリテラルをi32変数へ代入すると幅不一致でエラー" $
      compileSource "fn main() -> i32 {\nlet x: i32 = 9999i64;\nx\n}"
        `shouldBe` Left "type mismatch: expected i32, found i64"
    it "i32サフィックス付きリテラルをi64変数へ代入すると幅不一致でエラー" $
      compileSource "fn main() -> i64 {\nlet x: i64 = 9999i32;\nx\n}"
        `shouldBe` Left "type mismatch: expected i64, found i32"
    it "サフィックス付きリテラルをbool変数へ代入するとエラー" $
      compileSource "fn main() -> bool {\nlet x: bool = 9999i64;\nx\n}"
        `shouldBe` Left "type mismatch: expected bool, found i64"
    it "無型リテラルとの混在ではサフィックス側の型に固定される" $
      compileSource "fn main() -> i32 {\n9999i32 + 5\n}" `shouldBe` Right ([], TyInt Signed W32, [Push 9999, Push 5, IAdd W32, Label ".Lfn_end0"])
    it "サフィックス付きリテラル同士でi32とi64を混在させるとエラー" $
      compileSource "fn main() {\n9999i32 + 5i64;\n}"
        `shouldBe` Left "type mismatch: i32 and i64"
    it "boolに対する算術演算はエラー" $
      compileSource "fn main() -> bool {\ntrue + 1\n}"
        `shouldBe` Left "type mismatch: expected bool, found arithmetic expression"
    it "整数変数への否定演算子は全ビットの反転" $
      compileSource "fn main() {\nlet x: i32 = 1;\n!x;\n}"
        `shouldBe` Right ([], TUnit, [Push 1, Store W32 (-4), Load W32 (-4), Push (-1), IXor, IPop, Push 0, Label ".Lfn_end0"])
    it "整数リテラルの反転は bool にならない" $
      compileSource "fn main() -> bool {\n!5\n}"
        `shouldBe` Left "type mismatch: expected bool, found integer literal"
    it "比較結果をintコンテキストで使うとエラー" $
      compileSource "fn main() -> i32 {\nlet x: i32 = 1;\nlet y: i32 = 2;\nlet z: i32 = x == y;\nz\n}"
        `shouldBe` Left "type mismatch: expected i32, found bool"
    it "式文での比較でi32とi64を混在させるとエラー" $
      compileSource "fn main() {\nlet x: i32 = 1;\nlet y: i64 = 2;\nx == y;\n}"
        `shouldBe` Left "type mismatch: i32 and i64"
    it "let宣言の右辺での比較でi32とi64を混在させるとエラー" $
      compileSource "fn main() -> bool {\nlet x: i32 = 1;\nlet y: i64 = 2;\nlet z: bool = x == y;\nz\n}"
        `shouldBe` Left "type mismatch: i32 and i64"
    it "大小比較結果をintコンテキストで使うとエラー" $
      compileSource "fn main() -> i32 {\nlet x: i32 = 1;\nlet y: i32 = 2;\nlet z: i32 = x < y;\nz\n}"
        `shouldBe` Left "type mismatch: expected i32, found bool"
    it "式文での大小比較でi32とi64を混在させるとエラー" $
      compileSource "fn main() {\nlet x: i32 = 1;\nlet y: i64 = 2;\nx < y;\n}"
        `shouldBe` Left "type mismatch: i32 and i64"
    it "bool同士の大小比較（<）はエラー" $
      compileSource "fn main() -> bool {\nlet x: bool = true;\nlet y: bool = false;\nx < y\n}"
        `shouldBe` Left "type mismatch: expected i32 or i64, found bool"
    it "bool同士の大小比較（<=）はエラー" $
      compileSource "fn main() -> bool {\ntrue <= false\n}"
        `shouldBe` Left "type mismatch: expected i32 or i64, found bool"
    it "bool同士の大小比較（>）はエラー" $
      compileSource "fn main() -> bool {\ntrue > false\n}"
        `shouldBe` Left "type mismatch: expected i32 or i64, found bool"
    it "bool同士の大小比較（>=）はエラー" $
      compileSource "fn main() -> bool {\ntrue >= false\n}"
        `shouldBe` Left "type mismatch: expected i32 or i64, found bool"
    it "i32をas i64で拡大する" $
      compileSource "fn main() -> i64 {\nlet x: i32 = 1;\nx as i64\n}"
        `shouldBe` Right ([], TyInt Signed W64, [Push 1, Store W32 (-4), Load W32 (-4), ISext32, Label ".Lfn_end0"])
    it "i64をas i32で縮小する" $
      compileSource "fn main() -> i32 {\nlet x: i64 = 1;\nx as i32\n}"
        `shouldBe` Right ([], TyInt Signed W32, [Push 1, Store W64 (-8), Load W64 (-8), ISext32, Label ".Lfn_end0"])
    it "i64をas i64でキャストすると恒等変換（変換命令なし）" $
      compileSource "fn main() -> i64 {\nlet x: i64 = 1;\nx as i64\n}"
        `shouldBe` Right ([], TyInt Signed W64, [Push 1, Store W64 (-8), Load W64 (-8), Label ".Lfn_end0"])
    it "i32をas i32でキャストするとISext32で再正規化する" $
      compileSource "fn main() -> i32 {\nlet x: i32 = 1;\nx as i32\n}"
        `shouldBe` Right ([], TyInt Signed W32, [Push 1, Store W32 (-4), Load W32 (-4), ISext32, Label ".Lfn_end0"])
    it "型なしリテラルのキャストはi64とみなす" $
      compileSource "fn main() -> i32 {\n5000000000 as i32\n}"
        `shouldBe` Right ([], TyInt Signed W32, [Push 5000000000, ISext32, Label ".Lfn_end0"])
    it "型なしリテラルのas i64は変換命令なし" $
      compileSource "fn main() -> i64 {\n1 as i64\n}" `shouldBe` Right ([], TyInt Signed W64, [Push 1, Label ".Lfn_end0"])
    it "boolのキャストはエラー" $
      compileSource "fn main() -> i64 {\nlet x: bool = true;\nx as i64\n}"
        `shouldBe` Left "invalid cast: cannot cast bool to i64"
    it "ポインタのキャストはエラー" $
      compileSource "fn main() -> i64 {\nlet x: i64 = 1;\nlet p: &i64 = &x;\np as i64\n}"
        `shouldBe` Left "invalid cast: cannot cast &i64 to i64"
    it "as i64の結果をi32コンテキストで使うとエラー" $
      compileSource "fn main() -> i32 {\nlet x: i32 = 1;\nlet y: i32 = x as i64;\ny\n}"
        `shouldBe` Left "type mismatch: expected i32, found i64"
    it "as i32の結果をi64コンテキストで使うとエラー" $
      compileSource "fn main() -> i64 {\nlet x: i64 = 1;\nlet y: i64 = x as i32;\ny\n}"
        `shouldBe` Left "type mismatch: expected i64, found i32"
    it "as i64の結果をboolコンテキストで使うとエラー" $
      compileSource "fn main() {\nlet x: i32 = 1;\nx as i64 == true\n}"
        `shouldSatisfy` isLeft
    it "キャスト無しでの幅違いの代入はエラー（暗黙の型変換は行わない）" $
      compileSource "fn main() -> i64 {\nlet x: i32 = 1;\nlet y: i64 = x;\ny\n}"
        `shouldBe` Left "type mismatch: expected i64, found i32"
    it "u32の加算はIAdd W32の後にIZext32でゼロ拡張する" $
      compileSource "fn main() -> u32 {\n1u32 + 2u32\n}"
        `shouldBe` Right ([], TyInt Unsigned W32, [Push 1, Push 2, IAdd W32, IZext32, Label ".Lfn_end0"])
    it "u32変数の読み出しはLoad W32の後にIZext32でゼロ拡張する" $
      compileSource "fn main() -> u32 {\nlet x: u32 = 1;\nx\n}"
        `shouldBe` Right ([], TyInt Unsigned W32, [Push 1, Store W32 (-4), Load W32 (-4), IZext32, Label ".Lfn_end0"])
    it "u64の加算はi64と同じ命令列" $
      compileSource "fn main() -> u64 {\n1u64 + 2u64\n}"
        `shouldBe` Right ([], TyInt Unsigned W64, [Push 1, Push 2, IAdd W64, Label ".Lfn_end0"])
    it "u32の除算はIDivU W32" $
      compileSource "fn main() -> u32 {\n7u32 / 2u32\n}"
        `shouldBe` Right ([], TyInt Unsigned W32, [Push 7, Push 2, IDivU W32, Label ".Lfn_end0"])
    it "u64の除算はIDivU W64" $
      compileSource "fn main() -> u64 {\n7u64 / 2u64\n}"
        `shouldBe` Right ([], TyInt Unsigned W64, [Push 7, Push 2, IDivU W64, Label ".Lfn_end0"])
    it "u32の大小比較は符号なし比較命令を使う" $
      compileSource "fn main() -> bool {\n1u32 < 2u32 == 3u64 >= 4u64\n}"
        `shouldBe` Right ([], TBool, [Push 1, Push 2, ICmpLtU, Push 3, Push 4, ICmpGeU, ICmpEq, Label ".Lfn_end0"])
    it "u32への型なしリテラルの代入" $
      compileSource "fn main() -> u32 {\nlet x: u32 = 5;\nx\n}"
        `shouldBe` Right ([], TyInt Unsigned W32, [Push 5, Store W32 (-4), Load W32 (-4), IZext32, Label ".Lfn_end0"])
    it "&u32のデリファレンスはLoadInd W32の後にIZext32" $
      compileSource "fn main() -> u32 {\nlet a: u32 = 7;\nlet p: &u32 = &a;\n*p\n}"
        `shouldBe` Right ([], TyInt Unsigned W32, [Push 7, Store W32 (-4), LoadAddr (-4), Store W64 (-12), Load W64 (-12), LoadInd W32, IZext32, Label ".Lfn_end0"])
    it "i32 as u64は変換元の符号で符号拡張する" $
      compileSource "fn main() -> u64 {\nlet x: i32 = 1;\nx as u64\n}"
        `shouldBe` Right ([], TyInt Unsigned W64, [Push 1, Store W32 (-4), Load W32 (-4), ISext32, Label ".Lfn_end0"])
    it "u32 as i64は変換元の符号でゼロ拡張する" $
      compileSource "fn main() -> i64 {\nlet x: u32 = 1;\nx as i64\n}"
        `shouldBe` Right ([], TyInt Signed W64, [Push 1, Store W32 (-4), Load W32 (-4), IZext32, IZext32, Label ".Lfn_end0"])
    it "i64 as u64は命令なし（ビットの再解釈）" $
      compileSource "fn main() -> u64 {\nlet x: i64 = 1;\nx as u64\n}"
        `shouldBe` Right ([], TyInt Unsigned W64, [Push 1, Store W64 (-8), Load W64 (-8), Label ".Lfn_end0"])
    it "i64 as u32はキャスト先の符号でゼロ拡張する" $
      compileSource "fn main() -> u32 {\nlet x: i64 = 1;\nx as u32\n}"
        `shouldBe` Right ([], TyInt Unsigned W32, [Push 1, Store W64 (-8), Load W64 (-8), IZext32, Label ".Lfn_end0"])
    it "u32 as i32はキャスト先の符号で符号拡張する" $
      compileSource "fn main() -> i32 {\nlet x: u32 = 1;\nx as i32\n}"
        `shouldBe` Right ([], TyInt Signed W32, [Push 1, Store W32 (-4), Load W32 (-4), IZext32, ISext32, Label ".Lfn_end0"])
    it "符号なしと符号ありの混在演算はエラー" $
      compileSource "fn main() {\n1u32 + 1i32;\n}" `shouldBe` Left "type mismatch: u32 and i32"
    it "i32変数をu32へ代入するとエラー" $
      compileSource "fn main() -> u32 {\nlet y: i32 = 1;\nlet x: u32 = y;\nx\n}"
        `shouldBe` Left "type mismatch: expected u32, found i32"
    it "u32とi32の比較はエラー" $
      compileSource "fn main() {\n1u32 < 1i32;\n}" `shouldBe` Left "type mismatch: u32 and i32"
    it "u32とu64の混在演算はエラー" $
      compileSource "fn main() {\n1u32 + 1u64;\n}" `shouldBe` Left "type mismatch: u32 and u64"
    it "符号なし変数への単項マイナスはエラー" $
      compileSource "fn main() -> u32 {\nlet x: u32 = 1;\n-x\n}"
        `shouldBe` Left "cannot apply unary minus to unsigned type u32"
    it "符号なしリテラルへの単項マイナスはエラー" $
      compileSource "fn main() -> u64 {\n-1u64\n}" `shouldBe` Left "cannot apply unary minus to unsigned type u64"
    it "u32の文脈で負の型なしリテラルはエラー" $
      compileSource "fn main() -> u32 {\nlet x: u32 = -1;\nx\n}"
        `shouldBe` Left "cannot apply unary minus to unsigned type u32"
    it "u32の文脈でbool値はエラー" $
      compileSource "fn main() -> u32 {\nlet x: u32 = true;\nx\n}" `shouldBe` Left "type mismatch: expected u32, found bool"
    it "未宣言変数への&はエラー" $
      compileSource "fn main() -> &i64 {\nlet a: &i64 = &b;\na\n}" `shouldBe` Left "undeclared variable: b"
    it "&の結果を誤った型コンテキストで使うとエラー" $
      compileSource "fn main() -> i64 {\nlet a: i64 = 0;\nlet b: i64 = &a;\nb\n}"
        `shouldBe` Left "type mismatch: expected i64, found &i64"
    it "非ポインタのデリファレンスはエラー" $
      compileSource "fn main() -> i64 {\nlet a: i64 = 0;\nlet b: i64 = *a;\nb\n}"
        `shouldBe` Left "type mismatch: expected &i64, found i64"
    it "rvalue（整数リテラル）への&はエラー（lvalueではない）" $
      compileSource "fn main() -> &i64 {\nlet a: &i64 = &5;\na\n}"
        `shouldBe` Left "invalid operand for &: not an lvalue: Lit 5"
    it "rvalue（算術式）への&はエラー" $
      compileSource "fn main() -> &i64 {\nlet a: i64 = 1;\nlet b: i64 = 2;\nlet c: &i64 = &(a + b);\nc\n}"
        `shouldBe` Left "invalid operand for &: not an lvalue: Add (Var \"a\") (Var \"b\")"
    it "ポインタの加算はエラー（ポインタ演算は未対応）" $
      compileSource "fn main() -> &i64 {\nlet a: i64 = 0;\nlet b: &i64 = &a;\nlet c: &i64 = b + 1;\nc\n}"
        `shouldBe` Left "type mismatch: expected &i64, found arithmetic expression"
    it "&*pはpと同じ型・同じ値になる" $ do
      compileSource "fn main() -> i64 {\nlet a: i64 = 9;\nlet p: &i64 = &a;\nlet q: &i64 = &*p;\n*q\n}" `shouldSatisfy` isRight
    it "ポインタ同士の等価比較は許可される" $
      compileSource "fn main() -> bool {\nlet a: i64 = 0;\nlet b: &i64 = &a;\nlet c: &i64 = &a;\nb == c\n}" `shouldSatisfy` isRight
    it "ブロックを抜けた後の内部宣言変数の参照はエラー" $
      compileSource "fn main() {\n{\nlet x: i64 = 1;\n}\nx\n}" `shouldBe` Left "undeclared variable: x"
    it "同一ブロック内での同名再宣言はエラー" $
      compileSource "fn main() -> i64 {\n{\nlet x: i64 = 1;\nlet x: i64 = 2;\n}\n1\n}"
        `shouldBe` Left "variable already declared: x"
    it "外側と同名の変数をブロック内でletしてもエラーにならない（シャドーイング）" $
      compileSource "fn main() -> i64 {\nlet x: i64 = 1;\n{\nlet x: i64 = 2;\n}\nx\n}" `shouldSatisfy` isRight
    it "let宣言（型注釈省略）: 無型リテラルはi64にデフォルトされる" $
      compileSource "fn main() -> i64 {\nlet x = 5;\nx\n}"
        `shouldBe` Right ([], TyInt Signed W64, [Push 5, Store W64 (-8), Load W64 (-8), Label ".Lfn_end0"])
    it "let宣言（型注釈省略）: サフィックス付きリテラルはその型で確定する" $
      compileSource "fn main() -> i32 {\nlet x = 5i32;\nx\n}"
        `shouldBe` Right ([], TyInt Signed W32, [Push 5, Store W32 (-4), Load W32 (-4), Label ".Lfn_end0"])
    it "let宣言（型注釈省略）: boolリテラルはboolとして推論される" $
      compileSource "fn main() -> bool {\nlet x = true;\nx\n}"
        `shouldBe` Right ([], TBool, [Push 1, Store W32 (-4), Load W32 (-4), Label ".Lfn_end0"])
    it "let宣言（型注釈省略）: &lvalueからポインタ型が推論される" $
      compileSource "fn main() -> i32 {\nlet a: i32 = 1;\nlet p = &a;\n*p\n}"
        `shouldBe` Right
          ( [],
            TyInt Signed W32,
            [Push 1, Store W32 (-4), LoadAddr (-4), Store W64 (-12), Load W64 (-12), LoadInd W32, Label ".Lfn_end0"]
          )
    it "let宣言（型注釈省略）: 関数呼び出しの戻り値型が推論される" $
      compileSource "fn f() -> i32 {\n1\n}\nfn main() -> i32 {\nlet x = f();\nx\n}"
        `shouldBe` Right
          ( [(sym "f", TyInt Signed W32, [Push 1, Label ".Lfn_end0"])],
            TyInt Signed W32,
            [ICall (sym "f") 0 1, Store W32 (-4), Load W32 (-4), Label ".Lfn_end1"]
          )
    it "let宣言（型注釈省略）: 無型リテラルとboolの算術演算は型不一致エラー（inferMaybeTypeの単一化はi32/i64のみ検出しないが、後続のcompileExprTypedで検出される）" $
      compileSource "fn main() -> bool {\nlet x = 5 + true;\nx\n}"
        `shouldBe` Left "type mismatch: expected bool, found arithmetic expression"
    it "let宣言（型注釈省略）: 推論結果と宣言済み変数のi32/i64混在はエラー" $
      compileSource "fn main() {\nlet x: i32 = 1;\nlet y = x + 1i64;\ny\n}"
        `shouldBe` Left "type mismatch: i32 and i64"
    it "let宣言（型注釈省略）と同名の再宣言（同一ブロック内）はエラー" $
      compileSource "fn main() -> i64 {\nlet x = 1;\nlet x = 2;\nx\n}"
        `shouldBe` Left "variable already declared: x"
    it "if文の条件式が整数リテラルはエラー" $
      compileSource "fn main() -> i64 {\nif 1 {\n}\n1\n}" `shouldBe` Left "type mismatch: expected bool, found integer literal"
    it "if文の条件式が整数変数はエラー" $
      compileSource "fn main() -> i64 {\nlet x: i32 = 1;\nif x {\n}\n1\n}"
        `shouldBe` Left "type mismatch: expected bool, found i32"
    it "if文の本体を抜けた後の内部宣言変数の参照はエラー" $
      compileSource "fn main() {\nif true {\nlet x: i64 = 1;\n}\nx\n}" `shouldBe` Left "undeclared variable: x"
    it "else if文の条件式が非bool式はエラー" $
      compileSource "fn main() -> i64 {\nif false {\n} else if 1 {\n}\n1\n}"
        `shouldBe` Left "type mismatch: expected bool, found integer literal"
    it "while文の条件式が整数リテラルはエラー" $
      compileSource "fn main() -> i64 {\nwhile 1 {\n}\n1\n}"
        `shouldBe` Left "type mismatch: expected bool, found integer literal"
    it "while文の条件式が整数変数はエラー" $
      compileSource "fn main() -> i64 {\nlet x: i32 = 1;\nwhile x {\n}\n1\n}"
        `shouldBe` Left "type mismatch: expected bool, found i32"
    it "while文の本体を抜けた後の内部宣言変数の参照はエラー" $
      compileSource "fn main() {\nwhile true {\nlet x: i64 = 1;\nbreak;\n}\nx\n}" `shouldBe` Left "undeclared variable: x"
    it "break文をループ外で使うとエラー" $
      compileSource "fn main() -> i64 {\nbreak;\n1\n}" `shouldBe` Left "break used outside loop"
    it "continue文をループ外で使うとエラー" $
      compileSource "fn main() -> i64 {\ncontinue;\n1\n}" `shouldBe` Left "continue used outside loop"
    it "break文をif文の中（ループ外）で使うとエラー" $
      compileSource "fn main() -> i64 {\nif true {\nbreak;\n}\n1\n}" `shouldBe` Left "break used outside loop"
    it "break文をwhileの外側のブロックで使うとエラー（ループを抜けた後は無効）" $
      compileSource "fn main() -> i64 {\nwhile true {\nbreak;\n}\n{\nbreak;\n}\n1\n}" `shouldBe` Left "break used outside loop"

  describe "意味論エラー（fn定義・呼び出し）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "未定義関数の呼び出しはエラー" $
      compileSource "fn main() {\nf()\n}" `shouldBe` Left "undeclared function: f"
    it "引数個数が足りない呼び出しはエラー" $
      compileSource "fn f(a: i64, b: i64) -> i64 {\na + b\n}\nfn main() -> i64 {\nf(1)\n}"
        `shouldBe` Left "wrong number of arguments for f: expected 2, found 1"
    it "引数個数が多すぎる呼び出しはエラー" $
      compileSource "fn f(a: i64) -> i64 {\na\n}\nfn main() -> i64 {\nf(1, 2)\n}"
        `shouldBe` Left "wrong number of arguments for f: expected 1, found 2"
    it "引数の型が宣言と異なる呼び出しはエラー（暗黙変換は行わない）" $
      compileSource "fn f(a: i64) -> i64 {\na\n}\nfn main() -> i64 {\nlet x: i32 = 1;\nf(x)\n}"
        `shouldBe` Left "type mismatch: expected i64, found i32"
    it "戻り値の型が期待と異なるとエラー" $
      compileSource "fn f() -> i64 {\n1\n}\nfn main() -> i32 {\nlet x: i32 = f();\nx\n}"
        `shouldBe` Left "type mismatch: expected i32, found i64"
    it "同名の関数を再定義するとエラー" $
      compileSource "fn f() -> i64 {\n1\n}\nfn f() -> i64 {\n2\n}\nfn main() {\n3\n}"
        `shouldBe` Left "function already declared: f"
    it "7個以上の引数でも、実引数の個数が仮引数と異なるとエラー" $
      compileSource
        "fn f(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64) -> i64 {\na\n}\nfn main() -> i64 {\nf(1,2,3,4,5,6)\n}"
        `shouldBe` Left "wrong number of arguments for f: expected 7, found 6"
    it "宣言順に依存しない相互再帰は成功する（二パスコンパイルの確認）" $
      compileSource
        "fn is_even(n: i64) -> bool {\nif n == 0 {\nreturn true;\n}\nis_odd(n - 1)\n}\nfn is_odd(n: i64) -> bool {\nif n == 0 {\nreturn false;\n}\nis_even(n - 1)\n}\nfn main() -> bool {\nis_even(4)\n}"
        `shouldSatisfy` isRight
    it "仮引数の型注釈が無いfnはエラー（推論はしない）" $
      compileSource "fn id(x) -> i64 {\nx\n}\nfn main() -> i64 {\nid(5)\n}"
        `shouldBe` Left "expected ':' and type after parameter name: x"
    it "戻り値型を省略したfnの呼び出しは () 型（値を期待する位置ではエラー）" $
      compileSource "fn f() {}\nfn main() -> i64 {\nf()\n}" `shouldSatisfy` isLeft

  describe "run（VM）" $ do
    it "Load/Storeで変数の値を保持する" $
      run [Push 1, Store W64 (-8), Load W64 (-8), Push 2, IAdd W64] `shouldBe` Right 3
    it "IAdd W32はi32範囲でラップアラウンドする" $
      run [Push 2147483647, Push 1, IAdd W32] `shouldBe` Right (-2147483648)
    it "IDiv W32で最小値を-1で割るとi32範囲でラップアラウンドする" $
      run [Push (-2147483648), Push (-1), IDiv W32] `shouldBe` Right (-2147483648)
    it "IDiv W64で最小値を-1で割るとi64範囲でラップアラウンドする" $
      run [Push minBound, Push (-1), IDiv W64] `shouldBe` Right minBound
    it "IZext32は下位32bitをゼロ拡張する" $
      run [Push (-1), IZext32] `shouldBe` Right 4294967295
    it "IDivU W32は符号なしで除算する" $
      run [Push 4294967295, Push 2, IDivU W32] `shouldBe` Right 2147483647
    it "IDivU W64は符号なしで除算する（-1をu64の最大値として扱う）" $
      run [Push (-1), Push 2, IDivU W64] `shouldBe` Right maxBound
    it "IDivUもゼロ除算はエラー" $
      run [Push 1, Push 0, IDivU W64] `shouldBe` Left "division by zero"
    it "ICmpLtUは-1をu64の最大値として比較する" $
      run [Push 1, Push (-1), ICmpLtU] `shouldBe` Right 1
    it "ICmpGtUは-1をu64の最大値として比較する" $
      run [Push (-1), Push 1, ICmpGtU] `shouldBe` Right 1
    it "Store W32はi32範囲に切り詰める" $
      run [Push 4294967296, Store W32 (-4), Load W32 (-4)] `shouldBe` Right 0
    it "ICmpEqは等しい値で1を返す" $
      run [Push 3, Push 3, ICmpEq] `shouldBe` Right 1
    it "ICmpEqは異なる値で0を返す" $
      run [Push 3, Push 4, ICmpEq] `shouldBe` Right 0
    it "ICmpNeは異なる値で1を返す" $
      run [Push 3, Push 4, ICmpNe] `shouldBe` Right 1
    it "ICmpLtはa<bで1を返す" $
      run [Push 3, Push 4, ICmpLt] `shouldBe` Right 1
    it "ICmpLtはa>=bで0を返す" $
      run [Push 4, Push 3, ICmpLt] `shouldBe` Right 0
    it "ICmpLeはa==bで1を返す" $
      run [Push 3, Push 3, ICmpLe] `shouldBe` Right 1
    it "ICmpLeはa>bで0を返す" $
      run [Push 4, Push 3, ICmpLe] `shouldBe` Right 0
    it "ICmpGtはa>bで1を返す" $
      run [Push 4, Push 3, ICmpGt] `shouldBe` Right 1
    it "ICmpGtはa<=bで0を返す" $
      run [Push 3, Push 4, ICmpGt] `shouldBe` Right 0
    it "ICmpGeはa==bで1を返す" $
      run [Push 3, Push 3, ICmpGe] `shouldBe` Right 1
    it "ICmpGeはa<bで0を返す" $
      run [Push 3, Push 4, ICmpGe] `shouldBe` Right 0
    it "INotは0を1に反転する" $
      run [Push 0, INot] `shouldBe` Right 1
    it "INotは1を0に反転する" $
      run [Push 1, INot] `shouldBe` Right 0
    it "ISext32はi32範囲内の値をそのまま保持する（as i64での値保存の確認）" $
      run [Push 42, ISext32] `shouldBe` Right 42
    it "ISext32はi32範囲外の値をラップアラウンドさせる（as i32での縮小変換の確認）" $
      run [Push 4294967296, ISext32] `shouldBe` Right 0
    it "ISext32はi32範囲外の値を符号拡張してラップアラウンドさせる" $
      run [Push 2147483648, ISext32] `shouldBe` Right (-2147483648)
    it "LoadAddr/LoadIndの往復で変数の値を読み出せる" $
      run [Push 5, Store W64 (-8), LoadAddr (-8), LoadInd W64] `shouldBe` Right 5

  describe "compile + codegen + gcc（結合テスト）" $ do
    it "リテラルを評価する" $ do
      result <- compileAndRun (TyInt Signed W64) (Lit 7)
      result `shouldBe` "7"
    it "加算を評価する" $ do
      result <- compileAndRun (TyInt Signed W64) (Add (Lit 3) (Lit 4))
      result `shouldBe` "7"
    it "減算を評価する" $ do
      result <- compileAndRun (TyInt Signed W64) (Sub (Lit 5) (Lit 3))
      result `shouldBe` "2"
    it "乗算を評価する" $ do
      result <- compileAndRun (TyInt Signed W64) (Mul (Lit 2) (Lit 6))
      result `shouldBe` "12"
    it "除算を評価する" $ do
      result <- compileAndRun (TyInt Signed W64) (Div (Lit 6) (Lit 3))
      result `shouldBe` "2"
    it "単項マイナスを評価する" $ do
      result <- compileAndRun (TyInt Signed W64) (Neg (Lit 5))
      result `shouldBe` "-5"
    it "複合式を評価する: 1 + 2 * (3 - 4) = -1" $ do
      result <- compileAndRun (TyInt Signed W64) (Add (Lit 1) (Mul (Lit 2) (Sub (Lit 3) (Lit 4))))
      result `shouldBe` "-1"
    it "boolリテラル（true）を評価する" $ do
      result <- compileAndRun TBool (BoolLit True)
      result `shouldBe` "true"
    it "boolリテラル（false）を評価する" $ do
      result <- compileAndRun TBool (BoolLit False)
      result `shouldBe` "false"
    it "等価演算子を評価する（等しい場合）" $ do
      result <- compileAndRun TBool (Eq (Lit 3) (Lit 3))
      result `shouldBe` "true"
    it "等価演算子を評価する（等しくない場合）" $ do
      result <- compileAndRun TBool (Eq (Lit 3) (Lit 4))
      result `shouldBe` "false"
    it "非等価演算子を評価する" $ do
      result <- compileAndRun TBool (Neq (Lit 3) (Lit 4))
      result `shouldBe` "true"
    it "小なり演算子を評価する（true）" $ do
      result <- compileAndRun TBool (Lt (Lit 3) (Lit 4))
      result `shouldBe` "true"
    it "小なり演算子を評価する（false）" $ do
      result <- compileAndRun TBool (Lt (Lit 4) (Lit 3))
      result `shouldBe` "false"
    it "以下演算子を評価する（等しい場合はtrue）" $ do
      result <- compileAndRun TBool (Le (Lit 3) (Lit 3))
      result `shouldBe` "true"
    it "大なり演算子を評価する（true）" $ do
      result <- compileAndRun TBool (Gt (Lit 4) (Lit 3))
      result `shouldBe` "true"
    it "大なり演算子を評価する（false）" $ do
      result <- compileAndRun TBool (Gt (Lit 3) (Lit 4))
      result `shouldBe` "false"
    it "以上演算子を評価する（等しい場合はtrue）" $ do
      result <- compileAndRun TBool (Ge (Lit 3) (Lit 3))
      result `shouldBe` "true"
    it "否定演算子を評価する" $ do
      result <- compileAndRun TBool (Not (BoolLit False))
      result `shouldBe` "true"
    it "リテラル as i32を評価する" $ do
      result <- compileAndRun (TyInt Signed W32) (Cast (Lit 64) (TyInt Signed W32))
      result `shouldBe` "64"

  describe "compile + codegen + gcc（変数を含むソースの結合テスト）" $ do
    it "複数の宣言・代入・末尾式を評価する" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 1;\nlet y: i64 = 2;\nx = x + y;\nx\n}"
      result `shouldBe` "3"
    it "変数1個（奇数オフセット）でもアライメントが崩れない" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 5;\nx + 1\n}"
      result `shouldBe` "6"
    it "i32変数の宣言・演算・出力を評価する" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = 1;\nlet y: i32 = 2;\nx = x + y;\nx\n}"
      result `shouldBe` "3"
    it "i32のオーバーフローは32bit範囲でラップアラウンドする" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = 2147483647;\nx + 1\n}"
      result `shouldBe` "-2147483648"
    it "i32の境界値（INT32_MIN）を正しく扱う（movabsq修正の確認）" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = -2147483648;\nx\n}"
      result `shouldBe` "-2147483648"
    it "i32の最小値を-1で割るとラップアラウンドする（idivlの例外を起こさない）" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = -2147483648;\nlet m: i32 = -1;\nx / m\n}"
      result `shouldBe` "-2147483648"
    it "i64の最小値を-1で割るとラップアラウンドする（idivqの例外を起こさない）" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = -9223372036854775808;\nlet m: i64 = -1;\nx / m\n}"
      result `shouldBe` "-9223372036854775808"
    it "-1での割り算は符号反転と同じ結果になる" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = 7;\nlet m: i32 = -1;\nx / m\n}"
      result `shouldBe` "-7"
    it "i32とi64が交互に宣言されてもタイトパッキングで正しく動作する（式自体は単一型を維持）" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet a: i32 = 1;\nlet b: i64 = 2;\nlet c: i32 = 3;\na + c\n}"
      result `shouldBe` "4"
    it "i64の末尾式は%ldで正しく出力される（64bit値の潜在バグ修正の確認）" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 1;\nlet y: i64 = 2;\ny\n}"
      result `shouldBe` "2"
    it "i64サフィックス付きリテラルはlet無しでもi64として%ldで出力される" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\n9999i64\n}"
      result `shouldBe` "9999"
    it "i32サフィックス付きリテラルはlet無しでもi32として%dで出力される" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\n9999i32\n}"
      result `shouldBe` "9999"
    it "i64サフィックス付きリテラルをi64変数に束縛して評価する" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 9999i64;\nx + 1\n}"
      result `shouldBe` "10000"
    it "i32サフィックス付きリテラルをi32変数に束縛して評価する" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = 9999i32;\nx + 1\n}"
      result `shouldBe` "10000"
    it "サフィックス付きリテラルと宣言型が食い違うとコンパイルエラーになる" $
      (tokenize "fn main() -> i64 {\nlet x: i64 = 9999i32;\nx\n}" >>= parse >>= compileMain)
        `shouldBe` Left "type mismatch: expected i64, found i32"
    it "let宣言（型注釈省略）: 無型リテラルはi64にデフォルトされ%ldで出力される" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x = 5;\nx + 1\n}"
      result `shouldBe` "6"
    it "let宣言（型注釈省略）: サフィックス付きリテラルからi32が推論され%dで出力される" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x = 9999i32;\nx + 1\n}"
      result `shouldBe` "10000"
    it "let宣言（型注釈省略）と型注釈ありのletが混在しても正しく動作する" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = 1;\nlet y = x + 2;\ny\n}"
      result `shouldBe` "3"
    it "let宣言（型注釈省略）: &lvalueからポインタ型を推論し、デリファレンスで元の値を復元する" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet a: i32 = 42;\nlet p = &a;\n*p\n}"
      result `shouldBe` "42"
    it "bool変数の宣言・末尾式出力を評価する" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet flag: bool = true;\nflag\n}"
      result `shouldBe` "true"
    it "bool変数への代入を評価する" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet flag: bool = true;\nflag = false;\nflag\n}"
      result `shouldBe` "false"
    it "i32変数同士の等価比較を評価する（true）" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet a: i32 = 3;\nlet b: i32 = 3;\na == b\n}"
      result `shouldBe` "true"
    it "i32変数同士の等価比較を評価する（false）" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet a: i32 = 3;\nlet b: i32 = 4;\na == b\n}"
      result `shouldBe` "false"
    it "i32変数同士の非等価比較を評価する" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet a: i32 = 3;\nlet b: i32 = 4;\na != b\n}"
      result `shouldBe` "true"
    it "i64変数同士の等価比較を評価する" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet x: i64 = 100;\nlet y: i64 = 100;\nx == y\n}"
      result `shouldBe` "true"
    it "否定演算子と括弧を組み合わせて評価する" $ do
      result <- compileSourceAndRun "fn main() -> bool {\n!(1 == 2)\n}"
      result `shouldBe` "true"
    it "算術式の結果同士の比較を評価する" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet x: i32 = 1;\nlet y: i32 = 2;\n(x + 1) == y\n}"
      result `shouldBe` "true"
    it "i32変数同士の小なり比較を評価する" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet a: i32 = 3;\nlet b: i32 = 4;\na < b\n}"
      result `shouldBe` "true"
    it "i32変数同士の以下比較を評価する（等しい場合）" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet a: i32 = 3;\nlet b: i32 = 3;\na <= b\n}"
      result `shouldBe` "true"
    it "i64変数同士の大なり比較を評価する" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet x: i64 = 100;\nlet y: i64 = 50;\nx > y\n}"
      result `shouldBe` "true"
    it "i64変数同士の以上比較を評価する（等しい場合）" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet x: i64 = 100;\nlet y: i64 = 100;\nx >= y\n}"
      result `shouldBe` "true"
    it "否定演算子と小なり比較を組み合わせて評価する" $ do
      result <- compileSourceAndRun "fn main() -> bool {\n!(1 < 2)\n}"
      result `shouldBe` "false"
    it "as i64はi32の値をそのままi64として保持する（拡大変換は値を保存する）" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i32 = 2147483647;\nlet y: i64 = x as i64;\ny\n}"
      result `shouldBe` "2147483647"
    it "as i64は負のi32値の符号を保存する" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i32 = -5;\nlet y: i64 = x as i64;\ny\n}"
      result `shouldBe` "-5"
    it "as i32はi32範囲外のi64値をラップアラウンドさせる（縮小変換）" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i64 = 4294967296;\nlet y: i32 = x as i32 + 5;\ny\n}"
      result `shouldBe` "5"
    it "as i32で縮小すると上位ビットが切り捨てられ符号拡張される" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i64 = 2147483648;\nx as i32\n}"
      result `shouldBe` "-2147483648"
    it "as i32とas i64のラウンドトリップ（i32->i64->i32）は値を保存する" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = 42;\nx as i64 as i32\n}"
      result `shouldBe` "42"
    it "被演算子をas i64で拡大すればi32の範囲を超える演算ができる" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet a: i32 = 2147483647;\nlet b: i64 = 1;\na as i64 + b\n}"
      result `shouldBe` "2147483648"
    it "to_i64は識別子として使える" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet to_i64 = 1;\nto_i64\n}"
      result `shouldBe` "1"
    it "u32の減算でアンダーフローするとラップアラウンドする" $ do
      result <- compileSourceAndRun "fn main() -> u32 {\nlet a: u32 = 1;\nlet b: u32 = 2;\na - b\n}"
      result `shouldBe` "4294967295"
    it "u64の減算でアンダーフローするとラップアラウンドする" $ do
      result <- compileSourceAndRun "fn main() -> u64 {\n0u64 - 1u64\n}"
      result `shouldBe` "18446744073709551615"
    it "u32の乗算でオーバーフローするとラップアラウンドする" $ do
      result <- compileSourceAndRun "fn main() -> u32 {\n4294967295u32 * 2u32\n}"
      result `shouldBe` "4294967294"
    it "u32の加算でオーバーフローすると0に戻る" $ do
      result <- compileSourceAndRun "fn main() -> u32 {\nlet a: u32 = 4294967295;\na + 1u32\n}"
      result `shouldBe` "0"
    it "u32の除算は符号なしで行う" $ do
      result <- compileSourceAndRun "fn main() -> u32 {\nlet a: u32 = 4294967295;\na / 2u32\n}"
      result `shouldBe` "2147483647"
    it "u64の除算は符号なしで行う" $ do
      result <- compileSourceAndRun "fn main() -> u64 {\n18446744073709551615u64 / 2u64\n}"
      result `shouldBe` "9223372036854775807"
    it "u32の大小比較は符号なしで行う" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet a: u32 = 4294967295;\na > 1u32\n}"
      result `shouldBe` "true"
    it "u64の大小比較は符号なしで行う" $ do
      result <- compileSourceAndRun "fn main() -> bool {\n18446744073709551615u64 > 1u64\n}"
      result `shouldBe` "true"
    it "-1i32 as u32は4294967295（同幅のビット再解釈）" $ do
      result <- compileSourceAndRun "fn main() -> u32 {\nlet x: i32 = -1;\nx as u32\n}"
      result `shouldBe` "4294967295"
    it "-1i32 as u64は符号拡張してから再解釈する" $ do
      result <- compileSourceAndRun "fn main() -> u64 {\nlet x: i32 = -1;\nx as u64\n}"
      result `shouldBe` "18446744073709551615"
    it "4294967295u32 as i32は-1" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: u32 = 4294967295;\nx as i32\n}"
      result `shouldBe` "-1"
    it "4294967295u32 as i64はゼロ拡張して値を保存する" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: u32 = 4294967295;\nx as i64\n}"
      result `shouldBe` "4294967295"
    it "4294967296u64 as u32は下位32bitに切り詰める" $ do
      result <- compileSourceAndRun "fn main() -> u32 {\nlet x: u64 = 4294967296;\nx as u32\n}"
      result `shouldBe` "0"
    it "u64 as i64はビットパターンを再解釈する" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\n18446744073709551615u64 as i64\n}"
      result `shouldBe` "-1"
    it "u32の引数・戻り値を持つ関数を評価する" $ do
      result <- compileSourceAndRun "fn dec(x: u32) -> u32 {\nx - 1u32\n}\nfn main() -> u32 {\ndec(0u32)\n}"
      result `shouldBe` "4294967295"
    it "&u32経由でu32の値を読み出す" $ do
      result <- compileSourceAndRun "fn main() -> u32 {\nlet a: u32 = 4294967295;\nlet p: &u32 = &a;\n*p / 2u32\n}"
      result `shouldBe` "2147483647"
    it "ブロック内からの代入は外側の変数へ反映される" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 1;\n{\nx = 2;\n}\nx\n}"
      result `shouldBe` "2"
    it "シャドーイングされた変数はブロックを抜けると外側の値に戻る" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 1;\n{\nlet x: i64 = 99;\n}\nx\n}"
      result `shouldBe` "1"
    it "兄弟ブロックはそれぞれ独立にローカル変数を持てる（同名変数の再利用を含む）" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet sum: i64 = 0;\n{\nlet y: i64 = 1;\nsum = sum + y;\n}\n{\nlet y: i64 = 2;\nsum = sum + y;\n}\nsum\n}"
      result `shouldBe` "3"
    it "空ブロックは合法で何もしない" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 1;\n{}\nx\n}"
      result `shouldBe` "1"

  describe "compile + codegen + gcc（if文の結合テスト）" $ do
    it "条件が真ならif本体を実行する" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 0;\nif true {\nx = 1;\n}\nx\n}"
      result `shouldBe` "1"
    it "条件が偽ならif本体を実行しない（elseなし）" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 0;\nif false {\nx = 1;\n}\nx\n}"
      result `shouldBe` "0"
    it "条件が偽ならelse本体を実行する" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 0;\nif false {\nx = 1;\n} else {\nx = 2;\n}\nx\n}"
      result `shouldBe` "2"
    it "条件が真ならelseは実行されない" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 0;\nif true {\nx = 1;\n} else {\nx = 2;\n}\nx\n}"
      result `shouldBe` "1"
    it "比較演算子を条件式に使える" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = 3;\nlet y: i32 = 0;\nif x == 3 {\ny = 1;\n} else {\ny = 2;\n}\ny\n}"
      result `shouldBe` "1"
    it "大小比較演算子を条件式に使える" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = 3;\nlet y: i32 = 0;\nif x < 5 {\ny = 1;\n} else {\ny = 2;\n}\ny\n}"
      result `shouldBe` "1"
    it "else ifで最初に真になった分岐だけを実行する" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet x: i64 = 2;\nlet y: i64 = 0;\nif x == 1 {\ny = 1;\n} else if x == 2 {\ny = 2;\n} else if x == 2 {\ny = 3;\n} else {\ny = 4;\n}\ny\n}"
      result `shouldBe` "2"
    it "else ifが全て偽ならelse本体を実行する" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet x: i64 = 9;\nlet y: i64 = 0;\nif x == 1 {\ny = 1;\n} else if x == 2 {\ny = 2;\n} else {\ny = 3;\n}\ny\n}"
      result `shouldBe` "3"
    it "else ifが全て偽でelseも無ければ何も実行しない" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet x: i64 = 9;\nlet y: i64 = 0;\nif x == 1 {\ny = 1;\n} else if x == 2 {\ny = 2;\n}\ny\n}"
      result `shouldBe` "0"
    it "ifをネストできる" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet x: i64 = 1;\nif x == 1 {\nif x == 1 {\nx = 42;\n}\n}\nx\n}"
      result `shouldBe` "42"
    it "ブロック内にifをネストできる" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 1;\n{\nif x == 1 {\nx = 42;\n}\n}\nx\n}"
      result `shouldBe` "42"
    it "then節とelse節はそれぞれ独立したローカル変数を持てる（同名変数の再利用を含む）" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet sum: i64 = 0;\nif true {\nlet y: i64 = 1;\nsum = sum + y;\n} else {\nlet y: i64 = 99;\nsum = sum + y;\n}\nsum\n}"
      result `shouldBe` "1"
    it "if本体を抜けるとその中で宣言した変数は不可視になる（シャドーイングも含めた回帰確認）" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet x: i64 = 1;\nif true {\nlet x: i64 = 99;\nx = 2;\n}\nx\n}"
      result `shouldBe` "1"
    it "複数のifが連続しても互いに独立して動作する" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet a: i64 = 0;\nlet b: i64 = 0;\nif true {\na = 1;\n} else {\na = 2;\n}\nif false {\nb = 1;\n} else {\nb = 2;\n}\na + b\n}"
      result `shouldBe` "3"

  describe "compile + codegen + gcc（while文の結合テスト）" $ do
    it "基本的なカウントダウンループを実行する" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet x: i64 = 3;\nlet sum: i64 = 0;\nwhile x != 0 {\nsum = sum + x;\nx = x - 1;\n}\nsum\n}"
      result `shouldBe` "6"
    it "条件が最初から偽なら本体を一度も実行しない" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 0;\nwhile x != 0 {\nx = 1;\n}\nx\n}"
      result `shouldBe` "0"
    it "breakでループを早期終了する" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet x: i64 = 0;\nwhile true {\nx = x + 1;\nif x == 3 {\nbreak;\n}\n}\nx\n}"
      result `shouldBe` "3"
    it "continueで本体の残りをスキップし条件を再評価する" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet x: i64 = 0;\nlet sum: i64 = 0;\nwhile x != 5 {\nx = x + 1;\nif x == 3 {\ncontinue;\n}\nsum = sum + x;\n}\nsum\n}"
      result `shouldBe` "12"
    it "whileをネストできる（内側のbreakは外側に影響しない）" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet i: i64 = 0;\nlet count: i64 = 0;\nwhile i != 3 {\nlet j: i64 = 0;\nwhile j != 5 {\nif j == 2 {\nbreak;\n}\ncount = count + 1;\nj = j + 1;\n}\ni = i + 1;\n}\ncount\n}"
      result `shouldBe` "6"
    it "whileのネストで内側のcontinueは外側ループに影響しない" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet i: i64 = 0;\nlet count: i64 = 0;\nwhile i != 2 {\nlet j: i64 = 0;\nwhile j != 3 {\nj = j + 1;\nif j == 2 {\ncontinue;\n}\ncount = count + 1;\n}\ni = i + 1;\n}\ncount\n}"
      result `shouldBe` "4"
    it "while本体を抜けるとその中で宣言した変数は不可視になる（毎イテレーション巻き戻る）" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet x: i64 = 0;\nlet i: i64 = 0;\nwhile i != 3 {\nlet y: i64 = 100;\ny = y + 1;\ni = i + 1;\n}\nx\n}"
      result `shouldBe` "0"
    it "ブロック内にwhileをネストできる" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet x: i64 = 0;\n{\nwhile x != 3 {\nx = x + 1;\n}\n}\nx\n}"
      result `shouldBe` "3"
    it "複数のwhileが連続しても互いに独立して動作する（ラベルの一意性の間接的な確認）" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet a: i64 = 0;\nwhile a != 2 {\na = a + 1;\n}\nlet b: i64 = 0;\nwhile b != 3 {\nb = b + 1;\n}\na + b\n}"
      result `shouldBe` "5"
    it "小なり演算子をwhileの条件式に使える（sample/src008.sl相当）" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet a: i64 = 0;\nlet sum: i64 = 0;\nwhile a < 10 {\nsum = sum + a;\na = a + 1;\n}\nsum\n}"
      result `shouldBe` "45"

  describe "compile + codegen + gcc（fn定義・呼び出しの結合テスト）" $ do
    it "単純な関数呼び出しを評価する" $ do
      result <- compileSourceAndRun "fn add(a: i64, b: i64) -> i64 {\na + b\n}\nfn main() -> i64 {\nlet x: i64 = add(1, 2);\nx\n}"
      result `shouldBe` "3"
    it "引数の型がi32の関数を評価する" $ do
      result <- compileSourceAndRun "fn add(a: i32, b: i32) -> i32 {\na + b\n}\nfn main() -> i32 {\nadd(1, 2)\n}"
      result `shouldBe` "3"
    it "戻り値がboolの関数を評価する" $ do
      result <- compileSourceAndRun "fn isPositive(x: i64) -> bool {\nx > 0\n}\nfn main() -> bool {\nisPositive(5)\n}"
      result `shouldBe` "true"
    it "早期returnを評価する" $ do
      result <-
        compileSourceAndRun
          "fn abs(x: i64) -> i64 {\nif x < 0 {\nreturn 0 - x;\n}\nx\n}\nfn main() -> i64 {\nabs(0 - 5)\n}"
      result `shouldBe` "5"
    it "自己再帰（階乗）を評価する" $ do
      result <-
        compileSourceAndRun
          "fn fact(n: i64) -> i64 {\nif n <= 1 {\nreturn 1;\n}\nn * fact(n - 1)\n}\nfn main() -> i64 {\nfact(10)\n}"
      result `shouldBe` "3628800"
    it "宣言順に依存しない相互再帰を評価する" $ do
      result <-
        compileSourceAndRun
          "fn is_even(n: i64) -> bool {\nif n == 0 {\nreturn true;\n}\nis_odd(n - 1)\n}\nfn is_odd(n: i64) -> bool {\nif n == 0 {\nreturn false;\n}\nis_even(n - 1)\n}\nfn main() -> bool {\nis_even(10)\n}"
      result `shouldBe` "true"
    it "6個の引数（レジスタ渡しの上限）を持つ関数を評価する" $ do
      result <-
        compileSourceAndRun
          "fn sum6(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64) -> i64 {\na + b + c + d + e + f\n}\nfn main() -> i64 {\nsum6(1, 2, 3, 4, 5, 6)\n}"
      result `shouldBe` "21"
    it "呼び出しは他の呼び出しの引数として入れ子にできる" $ do
      result <-
        compileSourceAndRun
          "fn inc(x: i64) -> i64 {\nx + 1\n}\nfn main() -> i64 {\ninc(inc(inc(0)))\n}"
      result `shouldBe` "3"
    it "式の途中（奇数深さ）でのユーザー関数呼び出しでもスタックアライメントが崩れない" $ do
      result <- compileSourceAndRun "fn foo(x: i64) -> i64 {\nx * 2\n}\nfn main() -> i64 {\n1 + 2 + foo(3)\n}"
      result `shouldBe` "9"
    it "mainより後に定義した関数を呼び出せる（実行結果の確認）" $ do
      result <-
        compileSourceAndRun
          "fn double(x: i64) -> i64 {\nx * 2\n}\nfn main() -> i64 {\nlet a: i64 = 1;\nlet b: i64 = double(a);\ntriple(b)\n}\nfn triple(x: i64) -> i64 {\nx * 3\n}"
      result `shouldBe` "6"
  describe "7個以上の引数（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "7個以上の引数を持つfnを定義・呼び出しできる" $
      compileSource "fn w7(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64) -> i64 {\n((((((a * 10 + b) * 10 + c) * 10 + d) * 10 + e) * 10 + f) * 10 + g)\n}\nfn main() -> i64 {\nw7(1, 2, 3, 4, 5, 6, 7)\n}"
        `shouldSatisfy` isRight

  describe "7個以上の引数（codegen）" $ do
    it "7個目の仮引数は16(%rbp)からスピルする" $
      codegenMain [("f", TyInt Signed W64, [StoreArg 6 W64 (-56)])] (TyInt Signed W64) [] `shouldContain` "movq  16(%rbp), %rax\n    movq  %rax, -56(%rbp)"
    it "8個目のi32の仮引数は24(%rbp)から32bitでスピルする" $
      codegenMain [("f", TyInt Signed W64, [StoreArg 7 W32 (-60)])] (TyInt Signed W64) [] `shouldContain` "movl  24(%rbp), %eax\n    movl  %eax, -60(%rbp)"
    it "深さが偶数なら、スタック渡しの引数を逆順に複製してパディングなしで呼び出す" $ do
      let asm = codegenMain [] (TyInt Signed W64) (map Push [1 .. 8] ++ [ICall "f" 8 1])
      asm `shouldContain` "pushq 0(%rsp)\n    pushq 16(%rsp)\n    movq  72(%rsp), %rdi"
      asm `shouldContain` "movq  32(%rsp), %r9\n    call  f\n    addq  $80, %rsp\n    pushq %rax"
      asm `shouldNotContain` "subq  $8, %rsp"
    it "深さが奇数なら、複製より先にパディングを積む" $ do
      let asm = codegenMain [] (TyInt Signed W64) (map Push [0 .. 8] ++ [ICall "f" 8 1])
      asm `shouldContain` "subq  $8, %rsp\n    pushq 8(%rsp)\n    pushq 24(%rsp)\n    movq  80(%rsp), %rdi"
      asm `shouldContain` "call  f\n    addq  $88, %rsp\n    pushq %rax"

  describe "compile + codegen + gcc（7個以上の引数の結合テスト）" $ do
    it "7個・8個・9個の引数を順序どおりに受け渡す" $
      compileSourceAndRun "fn w7(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64) -> i64 {\n((((((a * 10 + b) * 10 + c) * 10 + d) * 10 + e) * 10 + f) * 10 + g)\n}\nfn w8(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64, h: i64) -> i64 {\n(((((((a * 10 + b) * 10 + c) * 10 + d) * 10 + e) * 10 + f) * 10 + g) * 10 + h)\n}\nfn w9(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64, h: i64, i: i64) -> i64 {\n((((((((a * 10 + b) * 10 + c) * 10 + d) * 10 + e) * 10 + f) * 10 + g) * 10 + h) * 10 + i)\n}\nfn main() -> i64 {\nw7(1, 2, 3, 4, 5, 6, 7) + w8(1, 2, 3, 4, 5, 6, 7, 8) + w9(1, 2, 3, 4, 5, 6, 7, 8, 9)\n}"
        `shouldReturn` "137037034"
    it "i32・bool・配列へのポインタ・u32をスタック渡しの位置で受け渡す" $
      compileSourceAndRun
        "fn m(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i32, h: bool, p: &[i64; 3], q: u32) -> i64 {\nif !h {\nreturn 0;\n}\ng as i64 + p[2] + q as i64 + a\n}\nfn main() -> i64 {\nlet x = [10, 20, 30];\nm(1, 2, 3, 4, 5, 6, -5, true, &x, 4294967295) + m(1, 2, 3, 4, 5, 6, 1, false, &x, 1)\n}"
        `shouldReturn` "4294967321"
    it "式の途中（奇数深さ）で7個以上の引数の関数を呼び出す" $
      compileSourceAndRun "fn w8(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64, h: i64) -> i64 {\n(((((((a * 10 + b) * 10 + c) * 10 + d) * 10 + e) * 10 + f) * 10 + g) * 10 + h)\n}\nfn main() -> i64 {\n1 + w8(1, 2, 3, 4, 5, 6, 7, 8) * 2\n}"
        `shouldReturn` "24691357"
    it "7個以上の引数の呼び出しを入れ子にする" $
      compileSourceAndRun "fn w7(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64) -> i64 {\n((((((a * 10 + b) * 10 + c) * 10 + d) * 10 + e) * 10 + f) * 10 + g)\n}\nfn main() -> i64 {\nw7(w7(1, 2, 3, 4, 5, 6, 7) - 1234560, 2, 3, 4, 5, 6, w7(0, 0, 0, 0, 0, 0, 7))\n}"
        `shouldReturn` "7234567"
    it "引数を入れ替えながら再帰する" $
      compileSourceAndRun
        "fn rot(n: i64, a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64) -> i64 {\nif n == 0 {\nreturn ((((((a * 10 + b) * 10 + c) * 10 + d) * 10 + e) * 10 + f) * 10 + g);\n}\nrot(n - 1, b, c, d, e, f, g, a)\n}\nfn main() -> i64 {\nrot(3, 1, 2, 3, 4, 5, 6, 7)\n}"
        `shouldReturn` "4567123"
    it "実引数は左から右へ評価する" $
      compileSourceAndRun
        "static S: i64 = 0;\nfn t(x: i64) -> i64 {\nS = S * 10 + x;\nx\n}\nfn w8(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64, h: i64) -> i64 {\n(((((((a * 10 + b) * 10 + c) * 10 + d) * 10 + e) * 10 + f) * 10 + g) * 10 + h)\n}\nfn main() -> i64 {\nlet r = w8(t(1), t(2), t(3), t(4), t(5), t(6), t(7), t(8));\nS - r\n}"
        `shouldReturn` "0"
    it "スタック渡しの仮引数のアドレスを取って読み書きする" $
      compileSourceAndRun
        "fn inc(p: &i32) {\n*p = *p + 1i32;\n}\nfn f(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64, h: i32) -> i64 {\nlet p = &g;\n*p = *p * 2;\ninc(&h);\ng + h as i64\n}\nfn main() -> i64 {\nf(1, 2, 3, 4, 5, 6, 7, 8)\n}"
        `shouldReturn` "23"
    it "Cのmainから9個の引数でpub fnを呼び出せる（ABIの互換）"
      $ withSources
        [ ("lib.sl", "pub fn w9(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64, h: i64, i: i64) -> i64 {\n((((((((a * 10 + b) * 10 + c) * 10 + d) * 10 + e) * 10 + f) * 10 + g) * 10 + h) * 10 + i)\n}\n"),
          ("main.c", "#include <stdio.h>\nlong _SL3lib2w9(long, long, long, long, long, long, long, long, long);\nint main(void) { printf(\"%ld\\n\", _SL3lib2w9(1, 2, 3, 4, 5, 6, 7, 8, 9)); return 0; }\n")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "lib.sl"] (dir </> "lib.o") ObjOnly Nothing) `shouldReturn` Right ()
        _ <- readProcess "gcc" [dir </> "main.c", dir </> "lib.o", "-o", dir </> "prog"] ""
        readProcess (dir </> "prog") [] "" `shouldReturn` "123456789\n"

  describe "compile + codegen + gcc（ポインタ型の結合テスト）" $ do
    it "&で取得したアドレスを*で読み戻す（仕様例）" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet a:i64 = 0;\nlet b:&i64 = &a;\nlet c:i64 = *b;\nc\n}"
      result `shouldBe` "0"
    it "&aで取得したアドレスは実体を指す（aへの再代入後の*bが変更後の値を返す）" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet a:i64 = 1;\nlet b:&i64 = &a;\na = 42;\nlet c:i64 = *b;\nc\n}"
      result `shouldBe` "42"
    it "&&i64（ポインタのポインタ）の往復" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet a:i64 = 7;\nlet b:&i64 = &a;\nlet c:&&i64 = &b;\nlet d:i64 = **c;\nd\n}"
      result `shouldBe` "7"
    it "&*p はpと同じ値を指す" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet a:i64 = 9;\nlet p:&i64 = &a;\nlet q:&i64 = &*p;\n*q\n}"
      result `shouldBe` "9"
    it "ポインタ型の関数引数・戻り値を扱える" $ do
      result <-
        compileSourceAndRun
          "fn deref(p: &i64) -> i64 {\n*p\n}\nfn main() -> i64 {\nlet a:i64 = 3;\nderef(&a)\n}"
      result `shouldBe` "3"
    it "末尾式がポインタ型のとき%p形式（0xで始まる）で出力する" $ do
      result <- compileSourceAndRun "fn main() -> &i64 {\nlet a:i64 = 0;\nlet b:&i64 = &a;\nb\n}"
      take 2 result `shouldBe` "0x"

  describe "ゼロ除算の実行時エラー" $ do
    it "変数なしのゼロ除算はエラーメッセージを出力して非ゼロ終了する" $ do
      (code, out) <- compileSourceAndRunExit "fn main() -> i64 {\n1 / 0\n}"
      out `shouldBe` "division by zero"
      code `shouldNotBe` ExitSuccess
    it "変数がある状態でのゼロ除算でもアライメントが崩れない" $ do
      (code, out) <- compileSourceAndRunExit "fn main() -> i64 {\nlet x: i64 = 5;\nx / 0\n}"
      out `shouldBe` "division by zero"
      code `shouldNotBe` ExitSuccess
    it "i32変数のゼロ除算もエラーメッセージを出力して非ゼロ終了する" $ do
      (code, out) <- compileSourceAndRunExit "fn main() -> i32 {\nlet x: i32 = 5;\nx / 0\n}"
      out `shouldBe` "division by zero"
      code `shouldNotBe` ExitSuccess
    it "u32変数のゼロ除算もエラーメッセージを出力して非ゼロ終了する（IDivU W32）" $ do
      (code, out) <- compileSourceAndRunExit "fn main() -> u32 {\nlet x: u32 = 5;\nx / 0\n}"
      out `shouldBe` "division by zero"
      code `shouldNotBe` ExitSuccess
    it "u64のゼロ除算もエラーメッセージを出力して非ゼロ終了する（IDivU W64）" $ do
      (code, out) <- compileSourceAndRunExit "fn main() -> u64 {\nlet x: u64 = 5;\nx / 0\n}"
      out `shouldBe` "division by zero"
      code `shouldNotBe` ExitSuccess

  describe "配列・usize（tokenize/parse）" $ do
    it "[ ] を変換する" $
      tokenize "a[0]" `shouldBe` Right [TIdent "a", TLBracket, TInt 0, TRBracket]
    it "usizeサフィックス付き整数リテラルを変換する" $
      tokenize "5usize" `shouldBe` Right [TIntSuffixed 5 TUsize]
    it "usizeの後に識別子文字が続く場合はエラー" $
      tokenize "5usizex" `shouldBe` Left "invalid suffix for integer literal: usizex"
    let parseSource src = tokenize src >>= fmap splitMain . parse
    it "配列型の型注釈と配列リテラル" $
      parseSource "fn main() -> i64 {\nlet a: [i32; 3] = [1, 2, 3];\n0\n}"
        `shouldBe` Right ([], [SLet "a" (TArray (TyInt Signed W32) (Lit 3)) (ArrayLit [Lit 1, Lit 2, Lit 3])], Lit 0)
    it "繰り返し配列リテラル" $
      parseSource "fn main() -> i64 {\nlet a = [0; 5];\n0\n}" `shouldBe` Right ([], [SLetInferred "a" (ArrayRepeat (Lit 0) (Lit 5))], Lit 0)
    it "ポインタ型の配列" $
      parseSource "fn main() -> i64 {\nlet a: [&bool; 2] = [&x, &y];\n0\n}"
        `shouldBe` Right ([], [SLet "a" (TArray (TPtr TBool) (Lit 2)) (ArrayLit [AddrOf (Var "x"), AddrOf (Var "y")])], Lit 0)
    it "添字アクセス（末尾式のa[0]は代入文と区別される）" $
      parseSource "fn main() {\na[0]\n}" `shouldBe` Right ([], [], Index (Var "a") (Lit 0))
    it "要素への代入文" $
      parseSource "fn main() -> i64 {\na[i] = 1;\n0\n}" `shouldBe` Right ([], [SAssignPlace (Index (Var "a") (Var "i")) (Lit 1)], Lit 0)
    it "添字は単項演算子より強く結合する" $ do
      parseSource "fn main() {\n-a[0]\n}" `shouldBe` Right ([], [], Neg (Index (Var "a") (Lit 0)))
      parseSource "fn main() {\n&a[1]\n}" `shouldBe` Right ([], [], AddrOf (Index (Var "a") (Lit 1)))
      parseSource "fn main() {\n*p[1]\n}" `shouldBe` Right ([], [], Deref (Index (Var "p") (Lit 1)))
    it "as usize" $
      parseSource "fn main() -> usize {\nx as usize\n}" `shouldBe` Right ([], [], Cast (Var "x") TUsize)
    it "配列の配列" $
      parseSource "fn main() {\nlet a: [[i32; 2]; 3] = 0;\n0\n}" `shouldBe` Right ([], [SLet "a" (TArray (TArray (TyInt Signed W32) (Lit 2)) (Lit 3)) (Lit 0)], Lit 0)
    it "空の配列リテラルはエラー" $
      parseSource "fn main() {\nlet a = [];\n0\n}" `shouldBe` Left "empty array literal is not supported"
    it "長さ0の配列型はエラー" $
      parseSource "fn main() {\nlet a: [i32; 0] = 0;\n0\n}" `shouldBe` Left "array length must be at least 1"

  describe "配列・usize（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "配列リテラルは要素ごとに静的オフセットへストアし、a[i]はアドレス計算＋範囲検査＋LoadInd" $
      compileSource "fn main() -> i32 {\nlet a: [i32; 2] = [1, 2];\na[1]\n}"
        `shouldBe` Right
          ( [],
            TyInt Signed W32,
            [ Push 1,
              Store W32 (-8),
              Push 2,
              Store W32 (-4),
              LoadAddr (-8),
              Push 1,
              IBoundsCheck 2,
              Push 4,
              IMul W64,
              IAdd W64,
              LoadInd W32,
              Label ".Lfn_end0"
            ]
          )
    it "[e; N] は e を1回だけ評価し、残りの要素へコピーする（u32は読み出し後にゼロ拡張）" $
      compileSource "fn main() -> u32 {\nlet a = [5u32; 3];\na[0]\n}"
        `shouldBe` Right
          ( [],
            TyInt Unsigned W32,
            [ Push 5,
              Store W32 (-12),
              LoadAddr (-12),
              LoadAddr (-8),
              IMemCopy 8,
              LoadAddr (-12),
              Push 0,
              IBoundsCheck 3,
              Push 4,
              IMul W64,
              IAdd W64,
              LoadInd W32,
              IZext32,
              Label ".Lfn_end0"
            ]
          )
    it "要素への代入は値＋アドレス計算＋StoreInd" $
      compileSource "fn main() -> i64 {\nlet a = [1, 2];\na[0] = 3;\n0\n}"
        `shouldBe` Right
          ( [],
            TyInt Signed W64,
            [ Push 1,
              Store W64 (-16),
              Push 2,
              Store W64 (-8),
              Push 3,
              LoadAddr (-16),
              Push 0,
              IBoundsCheck 2,
              Push 8,
              IMul W64,
              IAdd W64,
              StoreInd W64,
              Push 0,
              Label ".Lfn_end0"
            ]
          )
    it "usizeの演算はu64と同じ命令列" $
      compileSource "fn main() -> usize {\nlet i: usize = 4;\ni / 2\n}"
        `shouldBe` Right ([], TUsize, [Push 4, Store W64 (-8), Load W64 (-8), Push 2, IDivU W64, Label ".Lfn_end0"])
    it "as usize は as u64 と同じ命令列" $
      compileSource "fn main() -> usize {\nlet x: i32 = 1;\nx as usize\n}"
        `shouldBe` Right ([], TUsize, [Push 1, Store W32 (-4), Load W32 (-4), ISext32, Label ".Lfn_end0"])
    it "配列の後に宣言した変数は配列全体の後ろに割り付けられる" $
      fmap (\(_, _, is) -> last [i | i@(Store _ _) <- is]) (compileSource "fn main() -> i64 {\nlet a = [true; 2];\nlet x: i64 = 1;\nx\n}")
        `shouldBe` Right (Store W64 (-16))

  describe "配列・usize（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "要素数の不一致" $
      compileSource "fn main() -> i64 {\nlet a: [i32; 3] = [1, 2];\n0\n}" `shouldBe` Left "array length mismatch: expected 3, found 2"
    it "繰り返し回数の不一致" $
      compileSource "fn main() -> i64 {\nlet a: [i32; 3] = [1; 4];\n0\n}" `shouldBe` Left "array length mismatch: expected 3, found 4"
    it "リテラル添字の範囲外はコンパイル時エラー" $
      compileSource "fn main() -> i64 {\nlet a = [1, 2, 3];\na[3]\n}" `shouldBe` Left "index out of bounds: the length is 3 but the index is 3"
    it "u64の添字はエラー（usizeとは別の型）" $
      compileSource "fn main() -> i64 {\nlet a = [1, 2];\nlet i: u64 = 0;\na[i]\n}" `shouldBe` Left "type mismatch: expected usize, found u64"
    it "i64の添字はエラー" $
      compileSource "fn main() -> i64 {\nlet a = [1, 2];\nlet i = 0;\na[i]\n}" `shouldBe` Left "type mismatch: expected usize, found i64"
    it "usizeとu64の混在はエラー" $
      compileSource "fn main() {\nlet i: usize = 1;\nlet j: u64 = 2;\ni + j;\n}" `shouldBe` Left "type mismatch: usize and u64"
    it "要素型の不一致" $
      compileSource "fn main() -> i64 {\nlet a: [i32; 2] = [1, true];\n0\n}" `shouldBe` Left "type mismatch: expected i32, found bool"
    it "要素への代入の型不一致" $
      compileSource "fn main() -> i64 {\nlet a = [1u32, 2u32];\na[0] = 1i64;\n0\n}" `shouldBe` Left "type mismatch: expected u32, found i64"
    it "配列リテラルの要素型の混在" $
      compileSource "fn main() {\nlet a = [1i32, 2i64];\n0\n}" `shouldBe` Left "type mismatch: i32 and i64"
    it "usizeへの単項マイナスはエラー" $
      compileSource "fn main() -> usize {\nlet i: usize = 1;\n-i\n}" `shouldBe` Left "cannot apply unary minus to unsigned type usize"
    it "配列を算術の値として使うとエラー" $ do
      compileSource "fn main() -> i64 {\nlet a = [1, 2];\nlet x: i64 = a + 1;\n0\n}" `shouldBe` Left "array cannot be used as a value: a"
    it "配列を配列でない値で初期化するとエラー" $
      compileSource "fn main() -> i64 {\nlet a: [i64; 2] = 1;\n0\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found integer literal"
    it "配列全体へ配列でない値を代入するとエラー" $
      compileSource "fn main() -> i64 {\nlet a = [1, 2];\na = 3;\n0\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found integer literal"
    it "配列リテラルへの直接の添字は書ける（step057）" $
      compileSource "fn main() -> i64 {\n[1, 2][0]\n}" `shouldBe` Right ()
    it "配列でない値への添字はエラー" $
      compileSource "fn main() {\nlet x = 1;\nx[0]\n}" `shouldBe` Left "cannot index into a value of type i64"
    it "mainの戻り値に配列型は使えない" $
      compileSource "fn main() -> [i64; 2] { [1, 2] }" `shouldBe` Left "invalid return type for main: [i64; 2]"

  describe "配列（VM・codegen）" $ do
    it "IBoundsCheckは範囲内なら添字を残す" $
      run [Push 1, IBoundsCheck 2] `shouldBe` Right 1
    it "IBoundsCheckは範囲外ならエラー（負の値は符号なしで巨大な値とみなす）" $ do
      run [Push 2, IBoundsCheck 2] `shouldBe` Left "index out of bounds"
      run [Push (-1), IBoundsCheck 2] `shouldBe` Left "index out of bounds"
    it "StoreIndで書き込んだ値をLoadIndで読み戻す" $
      run [Push 7, LoadAddr (-8), StoreInd W64, LoadAddr (-8), LoadInd W64] `shouldBe` Right 7
    it "IBoundsCheckは符号なし比較で.Lindex_errorへジャンプする" $
      codegenMain [] (TyInt Signed W64) [IBoundsCheck 3] `shouldContain` "jae   .Lindex_error"
    it "StoreInd W32はmovlで間接ストアする" $
      codegenMain [] (TyInt Signed W64) [StoreInd W32] `shouldContain` "movl  %eax, (%rcx)"
    it "usizeの末尾式は%luで出力する" $
      codegenMain [] TUsize [] `shouldContain` "leaq  .LfmtU64(%rip), %rdi"

  describe "compile + codegen + gcc（配列の結合テスト）" $ do
    it "i32配列の合計をusizeのwhileループで求める" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i32 {\nlet a: [i32; 5] = [1, 2, 3, 4, 5];\nlet s: i32 = 0;\nlet i: usize = 0;\nwhile i < 5 {\ns = s + a[i];\ni = i + 1;\n}\ns\n}"
      result `shouldBe` "15"
    it "[0; 5] へ書き込んで読み戻す（i64）" $ do
      result <-
        compileSourceAndRun
          "fn main() -> i64 {\nlet a = [0; 5];\nlet i: usize = 0;\nwhile i < 5 {\na[i] = (i as i64) * 10;\ni = i + 1;\n}\na[0] + a[4]\n}"
      result `shouldBe` "40"
    it "u32配列の要素はラップアラウンドする" $ do
      result <- compileSourceAndRun "fn main() -> u32 {\nlet a = [0u32; 2];\na[1] = a[0] - 1u32;\na[1]\n}"
      result `shouldBe` "4294967295"
    it "u64配列" $ do
      result <- compileSourceAndRun "fn main() -> u64 {\nlet a = [18446744073709551615u64, 1u64];\na[0] / 2u64\n}"
      result `shouldBe` "9223372036854775807"
    it "bool配列" $ do
      result <- compileSourceAndRun "fn main() -> bool {\nlet b = [true, false, true];\nb[1] = true;\nb[0] == b[1]\n}"
      result `shouldBe` "true"
    it "ポインタ型の配列" $ do
      result <-
        compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = 10;\nlet y: i32 = 20;\nlet ps: [&i32; 2] = [&x, &y];\ny = 25;\n*ps[0] + *ps[1]\n}"
      result `shouldBe` "35"
    it "&a[i] で要素のアドレスを取得し、*で読み戻す" $ do
      result <- compileSourceAndRun "fn main() -> i64 {\nlet a = [1, 2, 3];\nlet p = &a[2];\na[2] = 9;\n*p + *&a[0]\n}"
      result `shouldBe` "10"
    it "[e; N] の e は1回だけ評価される（関数呼び出し）" $ do
      result <- compileSourceAndRun "fn seven() -> i32 { 7 }\nfn main() -> i32 {\nlet a = [seven(); 3];\na[0] + a[1] + a[2]\n}"
      result `shouldBe` "21"
    it "関数内のローカル配列" $ do
      result <-
        compileSourceAndRun
          "fn sum3(x: i64, y: i64, z: i64) -> i64 {\nlet a = [x, y, z];\na[0] + a[1] + a[2]\n}\nfn main() -> i64 {\nsum3(1, 2, 3)\n}"
      result `shouldBe` "6"
    it "配列の前後の変数を壊さない" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = 1;\nlet a = [0i32; 3];\nlet y: i32 = 2;\na[0] = 5;\na[2] = 7;\nx + y\n}"
      result `shouldBe` "3"
    it "usizeの最大値を%luで出力する" $ do
      result <- compileSourceAndRun "fn main() -> usize {\n18446744073709551615usize\n}"
      result `shouldBe` "18446744073709551615"
    it "-1 as usize はusizeの最大値（as u64 と同じ）" $ do
      result <- compileSourceAndRun "fn main() -> usize {\nlet x: i32 = -1;\nx as usize\n}"
      result `shouldBe` "18446744073709551615"
    it "実行時の添字の範囲外はエラーメッセージを出力して非ゼロ終了する" $ do
      (code, out) <- compileSourceAndRunExit "fn main() -> i64 {\nlet a = [1, 2, 3];\nlet i: usize = 3;\na[i]\n}"
      out `shouldBe` "index out of bounds"
      code `shouldNotBe` ExitSuccess
    it "要素への代入でも範囲外を検出する（0 - 1 のラップアラウンド）" $ do
      (code, out) <- compileSourceAndRunExit "fn main() -> i64 {\nlet a = [1, 2];\nlet i: usize = 0;\na[i - 1] = 5;\n0\n}"
      out `shouldBe` "index out of bounds"
      code `shouldNotBe` ExitSuccess

  describe "配列へのポインタ（parse）" $ do
    let parseSource src = tokenize src >>= fmap splitMain . parse
    it "配列へのポインタ型" $
      parseSource "fn main() -> i64 {\nlet p: &[i32; 3] = &a;\n0\n}"
        `shouldBe` Right ([], [SLet "p" (TPtr (TArray (TyInt Signed W32) (Lit 3))) (AddrOf (Var "a"))], Lit 0)
    it "配列へのポインタを要素とする配列型" $
      parseSource "fn main() -> i64 {\nlet ps: [&[bool; 2]; 3] = [&a; 3];\n0\n}"
        `shouldBe` Right ([], [SLet "ps" (TArray (TPtr (TArray TBool (Lit 2))) (Lit 3)) (ArrayRepeat (AddrOf (Var "a")) (Lit 3))], Lit 0)
    it "(*p)[i] = v;" $
      parseSource "fn main() -> i64 {\n(*p)[i] = 1;\n0\n}"
        `shouldBe` Right ([], [SAssignPlace (Index (Deref (Var "p")) (Var "i")) (Lit 1)], Lit 0)
    it "*p = v;" $
      parseSource "fn main() -> i64 {\n*p = 1;\n0\n}" `shouldBe` Right ([], [SAssignPlace (Deref (Var "p")) (Lit 1)], Lit 0)
    it "末尾式の (*p)[0] / *p は代入文と誤認されない" $ do
      parseSource "fn main() {\n(*p)[0]\n}" `shouldBe` Right ([], [], Index (Deref (Var "p")) (Lit 0))
      parseSource "fn main() {\n*p\n}" `shouldBe` Right ([], [], Deref (Var "p"))
    it "末尾式のパースエラーはそのまま報告される" $
      parseSource "fn main() {\nlet x = 1;\n(x\n}" `shouldBe` Left "expected closing parenthesis"

  describe "配列へのポインタ（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "&a は配列先頭のアドレス" $
      compileSource "fn main() -> &[i64; 2] {\nlet a = [1, 2];\n&a\n}"
        `shouldBe` Right ([], TPtr (TArray (TyInt Signed W64) 2), [Push 1, Store W64 (-16), Push 2, Store W64 (-8), LoadAddr (-16), Label ".Lfn_end0"])
    it "p[i] はポインタの値を先頭アドレスとして自動デリファレンスする" $
      fmap (\(_, _, is) -> drop 5 is) (compileSource "fn main() -> i64 {\nlet a = [1, 2];\nlet p = &a;\np[1]\n}")
        `shouldBe` Right [Store W64 (-24), Load W64 (-24), Push 1, IBoundsCheck 2, Push 8, IMul W64, IAdd W64, LoadInd W64, Label ".Lfn_end0"]
    it "(*p)[i] は p[i] と同じ命令列" $
      fmap (\(_, _, is) -> is) (compileSource "fn main() -> i64 {\nlet a = [1, 2];\nlet p = &a;\n(*p)[1]\n}")
        `shouldBe` fmap (\(_, _, is) -> is) (compileSource "fn main() -> i64 {\nlet a = [1, 2];\nlet p = &a;\np[1]\n}")
    it "*p = v はポインタの値へ StoreInd する" $
      fmap (\(_, _, is) -> is) (compileSource "fn main() -> i32 {\nlet x: i32 = 1;\nlet p = &x;\n*p = 2;\nx\n}")
        `shouldBe` Right
          [Push 1, Store W32 (-4), LoadAddr (-4), Store W64 (-12), Push 2, Load W64 (-12), StoreInd W32, Load W32 (-4), Label ".Lfn_end0"]

  describe "配列へのポインタ（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "ローカル変数へのポインタを末尾式で返すとエラー" $
      compileSource "fn f() -> &i64 { let x: i64 = 1; &x }\nfn main() -> i64 {\n0\n}" `shouldBe` Left "cannot return reference to local variable: x"
    it "ローカル配列へのポインタを返すとエラー" $
      compileSource "fn f() -> &[i64; 2] { let a = [1, 2]; &a }\nfn main() -> i64 {\n0\n}" `shouldBe` Left "cannot return reference to local variable: a"
    it "ローカル配列の要素へのポインタをreturnで返すとエラー" $
      compileSource "fn f(p: &i64) -> &i64 { let a = [1, 2]; if true { return &a[1]; } p }\nfn main() -> i64 {\n0\n}"
        `shouldBe` Left "cannot return reference to local variable: a"
    it "return文でもローカルへのポインタを検出する" $
      compileSource "fn f(p: &i64) -> &i64 { let x: i64 = 1; if true { return &x; } p }\nfn main() -> i64 {\n0\n}"
        `shouldBe` Left "cannot return reference to local variable: x"
    it "仮引数へのポインタを返すとエラー" $
      compileSource "fn f(x: i64) -> &i64 { &x }\nfn main() -> i64 {\n0\n}" `shouldBe` Left "cannot return reference to local variable: x"
    it "引数のポインタ経由の &*p / &p[i] / p は返せる" $ do
      compileSource "fn f(p: &i64) -> &i64 { &*p }\nfn main() -> i64 {\n0\n}" `shouldBe` Right ()
      compileSource "fn f(p: &[i64; 2]) -> &i64 { &p[1] }\nfn main() -> i64 {\n0\n}" `shouldBe` Right ()
      compileSource "fn f(p: &[i64; 2]) -> &[i64; 2] { p }\nfn main() -> i64 {\n0\n}" `shouldBe` Right ()
    it "*p（配列）を算術の値として使うとエラー" $ do
      compileSource "fn main() -> i64 {\nlet a = [1, 2];\nlet p = &a;\nlet x = *p + 1;\n0\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found arithmetic expression"
    it "*p（配列）へ配列でない値を代入するとエラー" $
      compileSource "fn main() -> i64 {\nlet a = [1, 2];\nlet p = &a;\n*p = 3;\n0\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found integer literal"
    it "場所式でない左辺への代入はエラー" $
      compileSource "fn main() -> i64 {\n5 = 1;\n0\n}" `shouldBe` Left "invalid left-hand side of assignment"
    it "長さが異なる配列へのポインタは渡せない" $
      compileSource "fn f(p: &[i64; 3]) -> i64 { p[0] }\nfn main() -> i64 {\nlet a = [1, 2, 3, 4];\nf(&a)\n}"
        `shouldBe` Left "type mismatch: expected &[i64; 3], found &[i64; 4]"
    it "要素型が異なる配列へのポインタは渡せない" $
      compileSource "fn f(p: &[i64; 2]) -> i64 { p[0] }\nfn main() -> i64 {\nlet a = [1i32, 2i32];\nf(&a)\n}"
        `shouldBe` Left "type mismatch: expected &[i64; 2], found &[i32; 2]"
    it "配列へのポインタ経由のリテラル添字もコンパイル時に範囲検査する" $
      compileSource "fn f(p: &[i64; 2]) -> i64 { p[2] }\nfn main() -> i64 {\n0\n}" `shouldBe` Left "index out of bounds: the length is 2 but the index is 2"
    it "配列でないポインタへの添字はエラー" $
      compileSource "fn main() {\nlet x: i64 = 1;\nlet p = &x;\np[0]\n}" `shouldBe` Left "cannot index into a value of type &i64"

  describe "compile + codegen + gcc（配列へのポインタの結合テスト）" $ do
    it "出力引数で呼び出し元の配列を書き換える（p[i] / (*p)[i]）" $ do
      result <-
        compileSourceAndRun
          "fn fill(p: &[i32; 3], v: i32) -> i32 {\np[0] = v;\np[1] = v + 1;\n(*p)[2] = v + 2;\n0\n}\nfn main() -> i32 {\nlet a = [0i32; 3];\nlet d = fill(&a, 5);\na[0] + a[1] + a[2]\n}"
      result `shouldBe` "18"
    it "ポインタ経由で合計を求める" $ do
      result <-
        compileSourceAndRun
          "fn sum(p: &[i64; 4]) -> i64 {\nlet s = 0;\nlet i: usize = 0;\nwhile i < 4 {\ns = s + p[i];\ni = i + 1;\n}\ns\n}\nfn main() -> i64 {\nlet a = [1, 2, 3, 4];\nsum(&a)\n}"
      result `shouldBe` "10"
    it "引数で受け取ったポインタを返し、呼び出し側で添字アクセスする" $ do
      result <-
        compileSourceAndRun
          "fn pick(a: &[i32; 3], b: &[i32; 3], first: bool) -> &[i32; 3] {\nif first {\nreturn a;\n}\nb\n}\nfn main() -> i32 {\nlet x = [1i32; 3];\nlet y = [9i32; 3];\nlet r = pick(&x, &y, false);\nx[0] + r[2] + pick(&x, &y, true)[1]\n}"
      result `shouldBe` "11"
    it "u32配列へのポインタ（ゼロ拡張の維持）" $ do
      result <-
        compileSourceAndRun
          "fn dec(p: &[u32; 2]) -> u32 {\np[1] = p[0] - 1u32;\np[1]\n}\nfn main() -> u32 {\nlet a = [0u32, 0u32];\ndec(&a)\n}"
      result `shouldBe` "4294967295"
    it "bool配列へのポインタ" $ do
      result <- compileSourceAndRun "fn same(b: &[bool; 2]) -> bool { b[0] == b[1] }\nfn main() -> bool {\nlet t = [true, false];\nt[1] = true;\nsame(&t)\n}"
      result `shouldBe` "true"
    it "配列へのポインタを要素とする配列" $ do
      result <-
        compileSourceAndRun "fn main() -> i64 {\nlet a = [1, 2];\nlet b = [3, 4];\nlet ps = [&a, &b];\nps[1][0] = 30;\nb[0] + ps[0][1]\n}"
      result `shouldBe` "32"
    it "要素へのポインタを返し、*p = v で書き込む" $ do
      result <-
        compileSourceAndRun "fn at(p: &[i64; 3], i: usize) -> &i64 { &p[i] }\nfn main() -> i64 {\nlet a = [1, 2, 3];\nlet q = at(&a, 2);\n*q = 40;\na[2] + *at(&a, 0)\n}"
      result `shouldBe` "41"
    it "スカラーの *p = v" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = 1;\nlet p = &x;\n*p = *p + 41;\nx\n}"
      result `shouldBe` "42"
    it "末尾式が配列へのポインタなら%p形式で出力する" $ do
      result <- compileSourceAndRun "fn main() -> &[i64; 2] {\nlet a = [1, 2];\n&a\n}"
      take 2 result `shouldBe` "0x"
    it "ポインタ経由の範囲外アクセスは実行時エラー" $ do
      (code, out) <-
        compileSourceAndRunExit "fn get(p: &[i64; 2], i: usize) -> i64 { p[i] }\nfn main() -> i64 {\nlet a = [1, 2];\nget(&a, 2usize)\n}"
      out `shouldBe` "index out of bounds"
      code `shouldNotBe` ExitSuccess

  describe "ユニット型・式文（parse）" $ do
    let parseSrc src = tokenize src >>= fmap splitMain . parse
    it "() リテラル" $
      parseSrc "fn main() {\n()\n}" `shouldBe` Right ([], [], UnitLit)
    it "() 型注釈（&() / [(); N] も可）" $
      parseSrc "fn main() {\nlet u: () = ();\nlet p: &() = &u;\nlet a: [(); 2] = [(), ()];\nu\n}"
        `shouldBe` Right
          ( [],
            [ SLet "u" TUnit UnitLit,
              SLet "p" (TPtr TUnit) (AddrOf (Var "u")),
              SLet "a" (TArray TUnit (Lit 2)) (ArrayLit [UnitLit, UnitLit])
            ],
            Var "u"
          )
    it "末尾式を省略したfnは末尾式 () に脱糖する" $
      parseSrc "fn f() {\nlet x = 1;\n}\nfn main() -> i64 {\n2\n}"
        `shouldBe` Right ([FnDecl Private "f" [] TUnit ([SLetInferred "x" (Lit 1)], UnitLit)], [], Lit 2)
    it "return; は return () に脱糖する" $
      parseSrc "fn f() -> () {\nreturn;\n}\nfn main() -> i64 {\n2\n}"
        `shouldBe` Right ([FnDecl Private "f" [] TUnit ([SReturn UnitLit], UnitLit)], [], Lit 2)
    it "式文" $
      parseSrc "fn main() {\nf(1);\n1 + 2;\nx\n}"
        `shouldBe` Right ([], [SExpr (Call "f" [Lit 1]), SExpr (Add (Lit 1) (Lit 2))], Var "x")
    it "mainの末尾式を省略すると末尾式 () に脱糖する" $
      parseSrc "fn main() {\nlet x = 1;\nf(x);\n}"
        `shouldBe` Right ([], [SLetInferred "x" (Lit 1), SExpr (Call "f" [Var "x"])], UnitLit)
    it "() へのキャストはエラー" $
      parseSrc "fn main() {\n1 as ()\n}" `shouldBe` Left "invalid cast target: only integer types and char are allowed"

  describe "ユニット型・式文（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        finalTypeOf src = (\(_, t, _) -> t) <$> compileSource src
    it "末尾式を省略したmainの戻り値型は ()" $
      finalTypeOf "fn main() {\nlet x = 1;\n}" `shouldBe` Right TUnit
    it "戻り値型を省略した末尾式なしのfnの戻り値型は ()" $
      finalTypeOf "fn f() {\nlet x = 1;\n}\nfn main() {\nf()\n}" `shouldBe` Right TUnit
    it "戻り値型を省略し return; のみのfnの戻り値型は ()" $
      finalTypeOf "fn f(x: i64) {\nif x > 0 {\nreturn;\n}\n}\nfn main() {\nf(1)\n}" `shouldBe` Right TUnit
    it "() を返すfnの呼び出しで初期化した変数の型は ()" $
      finalTypeOf "fn f() {}\nfn main() {\nlet u = f();\nu\n}" `shouldBe` Right TUnit
    it "return文の値・末尾式の型は戻り値型の注釈に従う" $
      finalTypeOf "fn f(x: i64) -> i32 {\nif x > 0 {\nreturn 1i32;\n}\n2\n}\nfn main() -> i32 {\nf(1)\n}" `shouldBe` Right (TyInt Signed W32)
    it "式文は値を捨てる（IPop）" $
      (\(_, _, is) -> is) <$> compileSource "fn main() -> i64 {\n1;\n2\n}"
        `shouldBe` Right [Push 1, IPop, Push 2, Label ".Lfn_end0"]
    it "式文はVMでも値を捨てる" $
      (((\(_, _, is) -> is) <$> compileSource "fn main() -> i64 {\nlet x = 1;\nx + 1;\nx\n}") >>= run)
        `shouldBe` Right 1

  describe "ユニット型・式文（意味論エラー）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "-> i64 なのに末尾式を省略するとエラー" $
      compileSource "fn f() -> i64 {\nlet x = 1;\n}\nfn main() -> i64 {\nf()\n}"
        `shouldBe` Left "type mismatch: expected i64, found ()"
    it "-> i64 なのに return; するとエラー" $
      compileSource "fn f() -> i64 {\nreturn;\n}\nfn main() -> i64 {\nf()\n}"
        `shouldBe` Left "type mismatch: expected i64, found ()"
    it "-> () なのに値を return するとエラー" $
      compileSource "fn f() -> () {\nreturn 1i64;\n}\nfn main() {\nf()\n}"
        `shouldBe` Left "type mismatch: expected (), found i64"
    it "戻り値型を省略した（() を返す）関数で値を return するとエラー" $
      compileSource "fn f(x: i64) {\nif x > 0 {\nreturn 1i64;\n}\n}\nfn main() {\nf(1)\n}"
        `shouldBe` Left "type mismatch: expected (), found i64"
    it "() 型の変数に整数を代入するとエラー" $
      compileSource "fn main() {\nlet x: () = 5;\nx\n}" `shouldBe` Left "type mismatch: expected (), found integer literal"
    it "整数型の変数に () を代入するとエラー" $
      compileSource "fn main() -> i64 {\nlet x: i64 = ();\nx\n}" `shouldBe` Left "type mismatch: expected i64, found ()"
    it "() 同士の算術はエラー" $
      compileSource "fn main() {\n() + ()\n}" `shouldBe` Left "type mismatch: expected (), found arithmetic expression"
    it "() 同士の大小比較はエラー" $
      compileSource "fn main() -> bool {\n() < ()\n}" `shouldBe` Left "type mismatch: expected i32 or i64, found ()"
    it "if の条件に () はエラー" $
      compileSource "fn main() -> i64 {\nif () {\n}\n1\n}" `shouldBe` Left "type mismatch: expected bool, found ()"

  describe "compile + codegen + gcc（ユニット型・式文の結合テスト）" $ do
    it "() を返すfnを式文で呼び、ポインタ経由で書き込む（return; による早期脱出）" $ do
      result <-
        compileSourceAndRun
          "fn set(p: &i64, v: i64) {\nif v < 0 {\nreturn;\n}\n*p = v;\n}\nfn main() -> i64 {\nlet x: i64 = 1;\nset(&x, 5);\nset(&x, -1);\nx\n}"
      result `shouldBe` "5"
    it "-> () を明示したfnから別の () のfnを末尾式で呼ぶ" $ do
      result <-
        compileSourceAndRun
          "fn inc(p: &i64) {\n*p = *p + 1;\n}\nfn twice(p: &i64) -> () {\ninc(p);\ninc(p)\n}\nfn main() -> i64 {\nlet x = 40;\ntwice(&x);\nx\n}"
      result `shouldBe` "42"
    it "() 型の変数・ポインタ・比較" $ do
      result <- compileSourceAndRun "fn noop() {}\nfn main() -> bool {\nlet u = noop();\nlet w: () = ();\nlet p = &w;\nu == *p\n}"
      result `shouldBe` "true"
    it "() 型の仮引数" $ do
      result <- compileSourceAndRun "fn f(u: (), x: i64) -> i64 {\nx + 1\n}\nfn main() -> i64 {\nf((), 41)\n}"
      result `shouldBe` "42"
    it "式文で () 以外の値を捨てる（式中の呼び出しのアライメントを含む）" $ do
      result <-
        compileSourceAndRun "fn add(p: &i64, v: i64) -> i64 {\n*p = *p + v;\n*p\n}\nfn main() -> i64 {\nlet x = 0;\nadd(&x, 1);\n1 + add(&x, 2);\nx\n}"
      result `shouldBe` "3"
    it "戻り値が () のmainは何も出力しない" $ do
      (code, out) <- compileSourceAndRunExit "fn main() {\nlet x = 1;\nx = 2;\n}"
      out `shouldBe` ""
      code `shouldBe` ExitSuccess

  describe "明示的なmain（parse）" $ do
    let parseProgram src = tokenize src >>= parse
    it "トップレベルはfn定義の列" $
      parseProgram "fn f() -> i64 { 1 }\nfn main() -> i64 { f() }"
        `shouldBe` Right (Program [] [] [FnDecl Private "f" [] (TyInt Signed W64) ([], Lit 1), FnDecl Private "main" [] (TyInt Signed W64) ([], Call "f" [])] [] [] [])
    it "空のプログラムはfn定義0個（mainの有無はcompile側で検査）" $
      parseProgram "" `shouldBe` Right (Program [] [] [] [] [] [])
    it "トップレベルの文はエラー" $
      parseProgram "let x = 1;\nfn main() { x }" `shouldBe` Left "expected 'fn', 'const', 'static', 'struct', 'enum' or 'extern' at top level, got: TLet"
    it "トップレベルの式はエラー" $
      parseProgram "fn main() { 1 }\n2" `shouldBe` Left "expected 'fn', 'const', 'static', 'struct', 'enum' or 'extern' at top level, got: TInt 2"

  describe "明示的なmain（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        finalTypeOf src = (\(_, t, _) -> t) <$> compileSource src
    it "mainが無いとエラー" $
      compileSource "fn f() { 1 }" `shouldBe` Left "missing function: main"
    it "空のプログラムはmainが無いのでエラー" $
      compileSource "" `shouldBe` Left "missing function: main"
    it "mainの重複定義はエラー" $
      compileSource "fn main() { 1 }\nfn main() { 2 }" `shouldBe` Left "function already declared: main"
    it "mainに引数があるとエラー" $
      compileSource "fn main(x: i64) { x }" `shouldBe` Left "main function must not take parameters"
    it "mainの呼び出しはエラー（再帰）" $
      compileSource "fn main() -> i64 { main() }" `shouldBe` Left "cannot call main"
    it "mainの呼び出しはエラー（他の関数から）" $
      compileSource "fn f() -> i64 { main() }\nfn main() -> i64 { f() }" `shouldBe` Left "cannot call main"
    it "mainの呼び出しはエラー（式文）" $
      compileSource "fn main() {\nmain();\n}" `shouldBe` Left "cannot call main"
    it "mainの戻り値型は注釈のとおり" $
      finalTypeOf "fn main() -> i32 { 1i32 }" `shouldBe` Right (TyInt Signed W32)
    it "mainの戻り値型の注釈に合わせて無型リテラルの型が決まる" $
      finalTypeOf "fn main() -> u32 {\nif true {\nreturn 1;\n}\n2\n}" `shouldBe` Right (TyInt Unsigned W32)
    it "戻り値型を省略したmainの戻り値型は ()" $
      finalTypeOf "fn main() {}" `shouldBe` Right TUnit
    it "戻り値型を省略したmainが値を返すとエラー（推論はしない）" $
      compileSource "fn main() { 42 }" `shouldSatisfy` isLeft
    it "戻り値型を省略した関数が値を返すとエラー（推論はしない）" $
      compileSource "fn f() { 1 }\nfn main() -> i64 { 0 }" `shouldSatisfy` isLeft
    it "mainの戻り値型の注釈と末尾式が食い違うとエラー" $
      compileSource "fn main() -> i32 { 1i64 }" `shouldBe` Left "type mismatch: expected i32, found i64"
    it "mainのreturn文と戻り値型の注釈が食い違うとエラー" $
      compileSource "fn main() -> i64 {\nif true {\nreturn 1i32;\n}\n2i64\n}" `shouldBe` Left "type mismatch: expected i64, found i32"
    it "mainはローカル変数へのポインタを返せる（ダングリング検査の対象外）" $
      finalTypeOf "fn main() -> &i64 {\nlet x = 1;\n&x\n}" `shouldBe` Right (TPtr (TyInt Signed W64))
    it "main以外の関数の命令列にmainは含まれない" $
      (\(fns, _, _) -> [name | (name, _, _) <- fns]) <$> compileSource "fn f() -> i64 { 1 }\nfn main() -> i64 { f() }\nfn g() -> i64 { 2 }"
        `shouldBe` Right [sym "f", sym "g"]

  describe "compile + codegen + gcc（明示的なmainの結合テスト）" $ do
    it "mainからの早期return" $ do
      result <-
        compileSourceAndRun
          "fn add(a: i64, b: i64) -> i64 { a + b }\nfn main() -> i64 {\nlet x = add(1, 2);\nif x > 2 {\nreturn x * 10;\n}\nx\n}"
      result `shouldBe` "30"
    it "早期returnしない場合は末尾式の値を表示する" $ do
      result <-
        compileSourceAndRun "fn main() -> i64 {\nlet x = 1;\nif x > 2 {\nreturn x * 10;\n}\nx\n}"
      result `shouldBe` "1"
    it "mainの戻り値型を明示する（-> i32）" $ do
      result <- compileSourceAndRun "fn main() -> i32 {\nlet x: i32 = -7;\nx\n}"
      result `shouldBe` "-7"
    it "mainのreturn;（戻り値 ()）は何も出力しない" $ do
      (code, out) <- compileSourceAndRunExit "fn main() {\nlet x = 1;\nif x == 1 {\nreturn;\n}\n}"
      out `shouldBe` ""
      code `shouldBe` ExitSuccess
    it "mainがローカル配列へのポインタを返すと%p形式で表示する" $ do
      result <- compileSourceAndRun "fn main() -> &[i64; 2] {\nlet a = [1, 2];\nif a[0] == 1 {\nreturn &a;\n}\n&a\n}"
      take 2 result `shouldBe` "0x"

  describe "import（tokenize/parse）" $ do
    let parseProgram src = tokenize src >>= parse
    it "import予約語と文字列リテラルを変換する" $
      tokenize "import \"lib/util.sl\";" `shouldBe` Right [TImport, TString "lib/util.sl", TSemicolon]
    it "閉じられていない文字列リテラルはエラー" $
      tokenize "import \"lib/util.sl;" `shouldBe` Left "unterminated string literal"
    it "文字列リテラルの途中の改行は文字列に入る（step070）" $
      tokenize "import \"lib\n\";" `shouldBe` Right [TImport, TString "lib\n", TSemicolon]
    it "importの列とfn定義の列をパースする" $
      parseProgram "import \"a.sl\";\nimport \"lib/b.sl\";\nfn main() {}"
        `shouldBe` Right (Program ["a.sl", "lib/b.sl"] [] [FnDecl Private "main" [] TUnit ([], UnitLit)] [] [] [])
    it "importの後に;が無いとエラー" $
      parseProgram "import \"a.sl\"\nfn main() {}" `shouldBe` Left "expected ';' after import"
    it "importのパスが文字列リテラルでないとエラー" $
      parseProgram "import a;" `shouldBe` Left "expected string literal after import"
    it "fn定義の後のimportはエラー" $
      parseProgram "fn main() {}\nimport \"a.sl\";" `shouldBe` Left "import must appear before other definitions"

  describe "import したfnの呼び出し（compile）" $ do
    let importedSigs = Map.fromList [("add", FnSig [TyInt Signed W64, TyInt Signed W64] (TyInt Signed W64) "_SL4util3add" False)]
        compileWith sigs src = tokenize src >>= parse >>= compile testModule noImports {impSigs = sigs}
    it "importしたfnを呼び出せる" $
      fmap fst . cmMain <$> compileWith importedSigs "fn main() -> i64 { add(1, 2) }"
        `shouldBe` Right (Just (TyInt Signed W64))
    it "importしたfnの呼び出しもシグネチャで型を検査する" $
      compileWith importedSigs "fn main() -> i32 { add(1, 2) }" `shouldBe` Left "type mismatch: expected i32, found i64"
    it "importしていないfnの呼び出しはエラー" $
      compileWith Map.empty "fn main() -> i64 { add(1, 2) }" `shouldBe` Left "undeclared function: add"
    it "自ソースのfnとimportしたfnが同名だとエラー" $
      compileWith importedSigs "fn add(a: i64, b: i64) -> i64 { a }\nfn main() {}"
        `shouldBe` Left "function already declared in imported file: add"
    it "import先のmainは取り込まない" $
      compileWith (Map.fromList [("main", FnSig [] TUnit "main" False)]) "fn main() {}" `shouldSatisfy` isRight
    it "mainが無くてもコンパイルできる" $
      (\m -> ([name | (name, _, _) <- cmFns m], fmap fst (cmMain m))) <$> compileWith Map.empty "fn f() -> i64 { 1 }"
        `shouldBe` Right (["_SL4main1f"], Nothing)

  describe "codegen（公開シンボル・main の有無）" $ do
    it "各fnを.globlで公開する" $
      codegen ["add"] [] [("add", TyInt Signed W64, [Push 1])] Nothing `shouldContain` ".globl add"
    it "mainが無ければmainを出力しない" $
      codegen [] [] [("add", TyInt Signed W64, [Push 1])] Nothing `shouldNotContain` "main"
    it "mainがあれば.globl mainとmain:を出力する" $
      codegen [] [] [] (Just (TUnit, [])) `shouldContain` ".globl main\nmain:"

  describe "複数ソースからのビルド（Driver）" $ do
    it "importしたソースを再帰的にコンパイルしてリンクする" $
      withSources multiSources $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link (Just (dir </> "out")))
        result `shouldBe` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "10\n"
    it "-dを指定すると中間ファイルを残す" $
      withSources multiSources $ \dir -> do
        _ <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link (Just (dir </> "out")))
        files <- listDirectory (dir </> "out")
        all (`elem` files) ["main.s", "main.o", "util.s", "util.o", "math.s", "math.o"] `shouldBe` True
    it "-dを指定しなければテンポラリディレクトリの中間ファイルを削除する" $
      withSources multiSources $ \dir -> do
        let tmp = dir </> "tmp"
        createDirectoryIfMissing True tmp
        result <- withTmpDir tmp (build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing))
        result `shouldBe` Right ()
        listDirectory tmp `shouldReturn` []
        readProcess (dir </> "prog") [] "" `shouldReturn` "10\n"
    it "エラーで終わった場合も中間ファイルを削除する" $
      withSources [("main.sl", "import \"util.sl\";\nfn main() -> i64 { 1 }"), ("util.sl", "fn f() -> i64 { true }")] $ \dir -> do
        let tmp = dir </> "tmp"
        createDirectoryIfMissing True tmp
        result <- withTmpDir tmp (build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing))
        result `shouldSatisfy` isLeft
        listDirectory tmp `shouldReturn` []
    it "-S → -c（.s入力）→ .oのリンクを段階的に行う" $
      withSources multiSources $ \dir -> do
        let step opts = build opts `shouldReturn` Right ()
        step (BuildOpts [dir </> "lib/math.sl"] (dir </> "math.s") AsmOnly Nothing)
        step (BuildOpts [dir </> "math.s"] (dir </> "math.o") ObjOnly Nothing)
        step (BuildOpts [dir </> "lib/util.sl"] (dir </> "util.o") ObjOnly Nothing)
        step (BuildOpts [dir </> "main.sl"] (dir </> "main.o") ObjOnly Nothing)
        step (BuildOpts [dir </> "math.o", dir </> "util.o", dir </> "main.o"] (dir </> "prog") Link Nothing)
        readProcess (dir </> "prog") [] "" `shouldReturn` "10\n"
    it "-Sはmainの無いソースもコンパイルできる" $
      withSources multiSources $ \dir -> do
        build (BuildOpts [dir </> "lib/util.sl"] (dir </> "util.s") AsmOnly Nothing) `shouldReturn` Right ()
        doesFileExist (dir </> "util.s") `shouldReturn` True
    it "importのimport先のfnは呼び出せない（再帰的に取り込まない）" $
      withSources (("main.sl", "import \"lib/util.sl\";\nfn main() -> i64 { mul(2, 3) }") : drop 1 multiSources) $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
        result `shouldBe` Left (dir </> "main.sl" ++ ": undeclared function: mul")
    it "importが循環していてもビルドできる"
      $ withSources
        [ ("main.sl", "import \"a.sl\";\nfn main() -> i64 { f(3) }"),
          ("a.sl", "import \"main.sl\";\nimport \"b.sl\";\npub fn f(n: i64) -> i64 { g(n) }"),
          ("b.sl", "import \"a.sl\";\npub fn g(n: i64) -> i64 { if n > 0 { return f(n - 1) + 1; }\n0 }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "3\n"
    it "importしたソース同士で同名のfnがあるとエラー"
      $ withSources
        [ ("main.sl", "import \"a.sl\";\nimport \"b.sl\";\nfn main() {}"),
          ("a.sl", "pub fn f() {}"),
          ("b.sl", "pub fn f() {}")
        ]
      $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing)
        result `shouldBe` Left (dir </> "main.sl: function f is defined in both " ++ dir </> "a.sl and " ++ dir </> "b.sl")
    it "存在しないファイルのimportはエラー" $
      withSources [("main.sl", "import \"nothing.sl\";\nfn main() {}")] $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
        result `shouldBe` Left (dir </> "main.sl: imported file not found: nothing.sl")
    it "リンクする全ソースでmainが無いとエラー" $
      withSources multiSources $ \dir ->
        build (BuildOpts [dir </> "lib/util.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Left "missing function: main"
    it "リンクする全ソースでmainが複数あるとエラー" $
      withSources [("a.sl", "fn main() {}"), ("b.sl", "fn main() {}")] $ \dir -> do
        result <- build (BuildOpts [dir </> "a.sl", dir </> "b.sl"] (dir </> "prog") Link Nothing)
        result `shouldBe` Left ("function main is defined in multiple files: " ++ dir </> "a.sl " ++ dir </> "b.sl")
    it "別々のソースの同名のpub fnは、importで同時に見えなければリンクできる" $
      withSources [("a.sl", "import \"c.sl\";\nfn main() -> i64 { f() * 10 + g() }\npub fn f() -> i64 { 1 }"), ("b.sl", "pub fn f() -> i64 { 2 }"), ("c.sl", "import \"b.sl\";\npub fn g() -> i64 { f() }")] $ \dir -> do
        build (BuildOpts [dir </> "a.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "12\n"
    it "別ディレクトリの同名ソースは中間ファイル名が衝突するのでエラー" $
      withSources [("main.sl", "import \"x/u.sl\";\nimport \"y/u.sl\";\nfn main() {}"), ("x/u.sl", "fn f() {}"), ("y/u.sl", "fn g() {}")] $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
        result `shouldBe` Left ("intermediate file name conflict: " ++ dir </> "x/u.sl and " ++ dir </> "y/u.sl")
    it "入力ファイルの種類が混在するとエラー" $
      build (BuildOpts ["a.sl", "b.s"] "prog" Link Nothing)
        `shouldReturn` Left "input files of different kinds (.sl/.s/.o) cannot be mixed"
    it "未知の拡張子はエラー" $
      build (BuildOpts ["a.c"] "prog" Link Nothing) `shouldReturn` Left "unknown input file type (expected .sl/.s/.o): a.c"
    it "-S/-cに複数の入力を指定するとエラー" $
      build (BuildOpts ["a.sl", "b.sl"] "a.s" AsmOnly Nothing) `shouldReturn` Left "-S/-c/-i/-p accept only one input file"
    it "-Sの入力がソースでないとエラー" $
      build (BuildOpts ["a.s"] "b.s" AsmOnly Nothing) `shouldReturn` Left "-S requires a source file (.sl)"
    it "-cの入力がオブジェクトだとエラー" $
      build (BuildOpts ["a.o"] "b.o" ObjOnly Nothing)
        `shouldReturn` Left "-c requires a source file (.sl) or an assembly file (.s)"
    it "存在しない入力ファイルはエラー" $
      withSystemTempDirectory "hs024" $ \dir ->
        build (BuildOpts [dir </> "none.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Left ("no such file: " ++ dir </> "none.sl")

  describe "codegen の入力の出力（-i と .sli）" $ do
    it "-iはcodegenの入力をpretty-simpleで整形して-oに書き出す" $
      withSources [("main.sl", "fn main() -> i64 { 1 + 2 }")] $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.sli") IROnly Nothing) `shouldReturn` Right ()
        let expected = CodegenInput [] [] [] (Just (TyInt Signed W64, [Push 1, Push 2, IAdd W64, Label ".Lfn_end0"]))
        readFile (dir </> "main.sli") `shouldReturn` TL.unpack (pShowNoColor expected) ++ "\n"
    it "-iはフィールド名（public/statics/fns/mainPart）付きで、色のエスケープなしに書き出す" $
      withSources [("lib.sl", "pub static S: i64 = 7;\npub fn f() -> i64 { 1 }")] $ \dir -> do
        build (BuildOpts [dir </> "lib.sl"] (dir </> "lib.sli") IROnly Nothing) `shouldReturn` Right ()
        readFile (dir </> "lib.sli")
          `shouldReturn` unlines
            [ "CodegenInput",
              "    { public =",
              "        [ \"_SL3lib1f\"",
              "        , \"_SL3lib1S\"",
              "        ]",
              "    , statics =",
              "        [",
              "            ( \"_SL3lib1S\"",
              "            , 8",
              "            ,",
              "                [ SVal W64",
              "                    ( SInt 7 )",
              "                ]",
              "            )",
              "        ]",
              "    , fns =",
              "        [",
              "            ( \"_SL3lib1f\"",
              "            , TyInt Signed W64",
              "            ,",
              "                [ Push 1",
              "                , Label \".Lfn_end0\"",
              "                ]",
              "            )",
              "        ]",
              "    , mainPart = Nothing",
              "    }"
            ]
    it "-iは直接importしたソースのpubの定義を参照できる（mainは無くてもよい）" $
      withSources multiSources $ \dir ->
        build (BuildOpts [dir </> "lib/util.sl"] (dir </> "util.sli") IROnly Nothing) `shouldReturn` Right ()
    it "-iのコンパイルエラーにはファイル名を前置する" $
      withSources [("main.sl", "fn main() -> i64 { true }")] $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.sli") IROnly Nothing)
        result `shouldBe` Left (dir </> "main.sl: type mismatch: expected i64, found bool")
    it "-iの入力がソースでないとエラー" $ do
      build (BuildOpts ["a.s"] "a.sli" IROnly Nothing) `shouldReturn` Left "-i requires a source file (.sl)"
      build (BuildOpts ["a.o"] "a.sli" IROnly Nothing) `shouldReturn` Left "-i requires a source file (.sl)"
    it "-iに複数の入力を指定するとエラー" $
      build (BuildOpts ["a.sl", "b.sl"] "a.sli" IROnly Nothing) `shouldReturn` Left "-S/-c/-i/-p accept only one input file"
    it "一括処理で-dを指定すると各ソースの.sliを残し、内容は-iの出力と一致する" $
      withSources multiSources $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link (Just (dir </> "out"))) `shouldReturn` Right ()
        files <- listDirectory (dir </> "out")
        all (`elem` files) ["main.sli", "util.sli", "math.sli"] `shouldBe` True
        build (BuildOpts [dir </> "lib/util.sl"] (dir </> "util.sli") IROnly Nothing) `shouldReturn` Right ()
        expected <- readFile (dir </> "util.sli")
        readFile (dir </> "out" </> "util.sli") `shouldReturn` expected
        readProcess (dir </> "prog") [] "" `shouldReturn` "10\n"
    it "一括処理で-dを指定しなければ.sliも削除する" $
      withSources multiSources $ \dir -> do
        let tmp = dir </> "tmp"
        createDirectoryIfMissing True tmp
        withTmpDir tmp (build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)) `shouldReturn` Right ()
        listDirectory tmp `shouldReturn` []
    it "-cでは.sliを作らない" $
      withSources multiSources $ \dir -> do
        build (BuildOpts [dir </> "lib/math.sl"] (dir </> "math.o") ObjOnly (Just (dir </> "out"))) `shouldReturn` Right ()
        listDirectory (dir </> "out") `shouldReturn` ["math.s"]
    it "入力がアセンブリの一括処理では.sliを作らない" $
      withSources multiSources $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing) `shouldReturn` Right ()
        build (BuildOpts [dir </> "lib/util.sl"] (dir </> "util.s") AsmOnly Nothing) `shouldReturn` Right ()
        build (BuildOpts [dir </> "lib/math.sl"] (dir </> "math.s") AsmOnly Nothing) `shouldReturn` Right ()
        build (BuildOpts [dir </> "main.s", dir </> "util.s", dir </> "math.s"] (dir </> "prog") Link (Just (dir </> "out"))) `shouldReturn` Right ()
        files <- listDirectory (dir </> "out")
        filter ((== ".sli") . takeExtension) files `shouldBe` []

  describe "パース結果の出力（-p と .slp）" $ do
    -- -p の出力の期待値：loadModule と同じく Module を組み、pretty-simple で整形する
    let expectedSlp path src = do
          canon <- canonicalizePath path
          prog <- either fail pure (tokenize src >>= parse)
          pure (TL.unpack (pShowNoColor (Module (normalise path) canon prog)) ++ "\n")
    it "-pはloadModuleの結果（Module）をpretty-simpleで整形して-oに書き出す" $ do
      let src = "fn main() -> i64 { 1 + 2 }"
      withSources [("main.sl", src)] $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.slp") ParseOnly Nothing) `shouldReturn` Right ()
        expected <- expectedSlp (dir </> "main.sl") src
        readFile (dir </> "main.slp") `shouldReturn` expected
    it "-pはフィールド名（modPath/modCanonical/modProgram）付きで書き出す" $
      withSources [("main.sl", "fn main() -> i64 { 1 }")] $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.slp") ParseOnly Nothing) `shouldReturn` Right ()
        out <- readFile (dir </> "main.slp")
        take 2 (lines out) `shouldBe` ["Module", "    { modPath = " ++ show (normalise (dir </> "main.sl"))]
        ("    , modCanonical = " `isPrefixOf` (lines out !! 2)) `shouldBe` True
        ("    , modProgram = Program" `elem` lines out) `shouldBe` True
    it "-pはパースだけを行う（型エラーやimport先が無くてもよい）" $
      withSources [("main.sl", "import \"none.sl\";\nfn main() -> i64 { true }")] $ \dir ->
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.slp") ParseOnly Nothing) `shouldReturn` Right ()
    it "-pの構文エラーにはファイル名を前置する" $
      withSources [("main.sl", "fn main() -> i64 { 1 + }")] $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.slp") ParseOnly Nothing)
        result `shouldSatisfy` either ((dir </> "main.sl: ") `isPrefixOf`) (const False)
    it "-pの入力がソースでないとエラー" $ do
      build (BuildOpts ["a.s"] "a.slp" ParseOnly Nothing) `shouldReturn` Left "-p requires a source file (.sl)"
      build (BuildOpts ["a.o"] "a.slp" ParseOnly Nothing) `shouldReturn` Left "-p requires a source file (.sl)"
    it "-pに複数の入力を指定するとエラー" $
      build (BuildOpts ["a.sl", "b.sl"] "a.slp" ParseOnly Nothing) `shouldReturn` Left "-S/-c/-i/-p accept only one input file"
    it "一括処理で-dを指定すると各ソースの.slpを残し、内容は-pの出力と一致する" $
      withSources multiSources $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link (Just (dir </> "out"))) `shouldReturn` Right ()
        files <- listDirectory (dir </> "out")
        all (`elem` files) ["main.slp", "util.slp", "math.slp"] `shouldBe` True
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.slp") ParseOnly Nothing) `shouldReturn` Right ()
        expected <- readFile (dir </> "main.slp")
        readFile (dir </> "out" </> "main.slp") `shouldReturn` expected
        readProcess (dir </> "prog") [] "" `shouldReturn` "10\n"
    it "一括処理で-dを指定しなければ.slpも削除する" $
      withSources multiSources $ \dir -> do
        let tmp = dir </> "tmp"
        createDirectoryIfMissing True tmp
        withTmpDir tmp (build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)) `shouldReturn` Right ()
        listDirectory tmp `shouldReturn` []
    it "-i/-cでは.slpを作らない" $
      withSources multiSources $ \dir -> do
        build (BuildOpts [dir </> "lib/math.sl"] (dir </> "math.o") ObjOnly (Just (dir </> "out"))) `shouldReturn` Right ()
        build (BuildOpts [dir </> "lib/math.sl"] (dir </> "math.sli") IROnly (Just (dir </> "out"))) `shouldReturn` Right ()
        listDirectory (dir </> "out") `shouldReturn` ["math.s"]
    it "入力がアセンブリの一括処理では.slpを作らない" $
      withSources multiSources $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing) `shouldReturn` Right ()
        build (BuildOpts [dir </> "lib/util.sl"] (dir </> "util.s") AsmOnly Nothing) `shouldReturn` Right ()
        build (BuildOpts [dir </> "lib/math.sl"] (dir </> "math.s") AsmOnly Nothing) `shouldReturn` Right ()
        build (BuildOpts [dir </> "main.s", dir </> "util.s", dir </> "math.s"] (dir </> "prog") Link (Just (dir </> "out"))) `shouldReturn` Right ()
        files <- listDirectory (dir </> "out")
        filter ((== ".slp") . takeExtension) files `shouldBe` []

  describe "定数・static（tokenize/parse）" $ do
    let parseProgram src = tokenize src >>= parse
    it "const/static予約語を変換する" $
      tokenize "const static" `shouldBe` Right [TConst, TStatic]
    it "const/staticで始まる識別子はTIdentのまま" $
      tokenize "constant statics" `shouldBe` Right [TIdent "constant", TIdent "statics"]
    it "constとstaticの定義をパースする" $
      progGlobals <$> parseProgram "const N: usize = 5;\nstatic X: i64 = N as i64;"
        `shouldBe` Right [GlobalDecl Private GConst "N" TUsize (Lit 5), GlobalDecl Private GStatic "X" (TyInt Signed W64) (Cast (Var "N") (TyInt Signed W64))]
    it "fn定義と混在して書ける" $
      (\p -> (length (progGlobals p), length (progFns p))) <$> parseProgram "import \"a.sl\";\nconst A: i64 = 1;\nfn main() {}\nstatic B: bool = true;\nfn f() {}"
        `shouldBe` Right (2, 2)
    it "staticの配列をパースする" $
      progGlobals <$> parseProgram "static T: [i32; 2] = [0; 2];"
        `shouldBe` Right [GlobalDecl Private GStatic "T" (TArray (TyInt Signed W32) (Lit 2)) (ArrayRepeat (Lit 0) (Lit 2))]
    it "型注釈の無いconstはエラー" $
      parseProgram "const N = 5;" `shouldBe` Left "expected ':' and type after const name: N"
    it "型注釈の無いstaticはエラー" $
      parseProgram "static X = 5;" `shouldBe` Left "expected ':' and type after static name: X"
    it "constの後のimportはエラー" $
      parseProgram "const N: i64 = 1;\nimport \"a.sl\";" `shouldBe` Left "import must appear before other definitions"
    it "初期値の後の;が無いとエラー" $
      parseProgram "const N: i64 = 1\nfn main() {}" `shouldSatisfy` isLeft

  describe "定数・static（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        compileStatics src = cmStatics <$> (tokenize src >>= parse >>= compile testModule noImports)
    it "constの参照は値のPushになる" $
      compileSource "const N: i64 = 3;\nfn main() -> i64 { N }" `shouldBe` Right ([], TyInt Signed W64, [Push 3, Label ".Lfn_end0"])
    it "constは定数式をコンパイル時に評価する" $
      compileSource "const A: i64 = 5;\nconst B: i64 = (A + 1) * 2 - 10 / 3;\nfn main() -> i64 { B }"
        `shouldBe` Right ([], TyInt Signed W64, [Push 9, Label ".Lfn_end0"])
    it "後で宣言したconstも参照できる" $
      compileSource "const B: i64 = A * 2;\nconst A: i64 = 5;\nfn main() -> i64 { B }"
        `shouldBe` Right ([], TyInt Signed W64, [Push 10, Label ".Lfn_end0"])
    it "constの演算は型の幅でラップする" $
      compileSource "const C: i32 = 2147483647 + 1;\nfn main() -> i32 { C }"
        `shouldBe` Right ([], TyInt Signed W32, [Push (-2147483648), Label ".Lfn_end0"])
    it "boolのconst（比較・否定）" $
      compileSource "const A: i64 = 3;\nconst B: bool = !(A < 2);\nfn main() -> bool { B }"
        `shouldBe` Right ([], TBool, [Push 1, Label ".Lfn_end0"])
    it "asを含む定数式" $
      compileSource "const N: usize = 5;\nconst M: u32 = N as u32 - 6;\nfn main() -> u32 { M }"
        `shouldBe` Right ([], TyInt Unsigned W32, [Push 4294967295, Label ".Lfn_end0"])
    it "staticの読み出しはLoadGlobalになる" $
      compileSource "static X: i64 = 1;\nfn main() -> i64 { X }" `shouldBe` Right ([], TyInt Signed W64, [LoadGlobal W64 (sym "X"), Label ".Lfn_end0"])
    it "u32のstaticの読み出しはゼロ拡張する" $
      compileSource "static X: u32 = 1;\nfn main() -> u32 { X }"
        `shouldBe` Right ([], TyInt Unsigned W32, [LoadGlobal W32 (sym "X"), IZext32, Label ".Lfn_end0"])
    it "staticへの代入はStoreGlobalになる" $
      (\(_, _, is) -> is) <$> compileSource "static X: i32 = 1;\nfn main() { X = 2; }"
        `shouldBe` Right [Push 2, StoreGlobal W32 (sym "X"), Push 0, Label ".Lfn_end0"]
    it "staticの配列の添字アクセスはLoadGlobalAddrを基底にする" $
      (\(_, _, is) -> take 1 is) <$> compileSource "static T: [i64; 2] = [1, 2];\nfn main() -> i64 { T[1] }"
        `shouldBe` Right [LoadGlobalAddr (sym "T")]
    it "&staticはLoadGlobalAddrになる" $
      (\(_, _, is) -> is) <$> compileSource "static X: i64 = 1;\nfn main() -> &i64 { &X }"
        `shouldBe` Right [LoadGlobalAddr (sym "X"), Label ".Lfn_end0"]
    it "&staticは関数から返せる" $
      compileSource "static X: i64 = 1;\nfn f() -> &i64 { &X }\nfn main() -> i64 { *f() }" `shouldSatisfy` isRight
    it "compileはstaticの初期値を返す" $
      compileStatics "const N: i32 = 2;\nstatic A: [i32; 3] = [1, -N, 3];\nstatic B: u32 = 4294967295;\nstatic C: bool = true;\nstatic D: [i64; 3] = [7; 3];"
        `shouldBe` Right [flat (sym "A") W32 (map SInt [1, -2, 3]), flat (sym "B") W32 ([SInt 4294967295]), flat (sym "C") W32 ([SInt 1]), (sym "D", 8, [SRepeat 3 [SVal W64 (SInt 7)]])]
    it "importしたconst/staticを参照できる" $
      (tokenize "fn main() -> i64 { N + X }" >>= parse >>= compile testModule noImports {impGlobals = Map.fromList [("N", (LConst 4, TyInt Signed W64)), ("X", (LStatic "X", TyInt Signed W64))]})
        `shouldBe` Right (CompiledModule [] [] (Just (TyInt Signed W64, [Push 4, LoadGlobal W64 "X", IAdd W64, Label ".Lfn_end0"])) [])

  describe "定数・static（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        withImported globals src = fmap (const ()) (tokenize src >>= parse >>= compile testModule noImports {impGlobals = Map.fromList globals})
    it "constへの代入はエラー" $
      compileSource "const N: i64 = 1;\nfn main() { N = 2; }" `shouldBe` Left "cannot assign to constant: N"
    it "&constはエラー" $
      compileSource "const N: i64 = 1;\nfn main() -> &i64 { &N }" `shouldBe` Left "cannot take address of constant: N"
    it "定数式にstaticの参照を含むとエラー" $
      compileSource "static X: i64 = 1;\nconst N: i64 = X + 1;\nfn main() {}" `shouldBe` Left "initializer of N is not a constant expression"
    it "staticの初期値に他のstaticの参照を含むとエラー" $
      compileSource "static X: i64 = 1;\nstatic Y: i64 = X;\nfn main() {}" `shouldBe` Left "initializer of Y is not a constant expression"
    it "定数式にfnの呼び出しを含むとエラー" $
      compileSource "fn f() -> i64 { 1 }\nconst N: i64 = f();\nfn main() {}" `shouldBe` Left "initializer of N is not a constant expression"
    it "定数式に&を含むとエラー" $
      compileSource "static X: i64 = 1;\nstatic Y: i64 = *&X;\nfn main() {}" `shouldBe` Left "initializer of Y is not a constant expression"
    it "constの循環はエラー" $
      compileSource "const A: i64 = B;\nconst B: i64 = A;\nfn main() {}" `shouldBe` Left "cycle in constant definitions: A"
    it "自分自身を参照するconstはエラー" $
      compileSource "const A: i64 = A + 1;\nfn main() {}" `shouldBe` Left "cycle in constant definitions: A"
    it "定数式のゼロ除算はエラー" $
      compileSource "const Z: i64 = 0;\nconst N: i64 = 1 / Z;\nfn main() {}" `shouldBe` Left "division by zero in constant expression: N"
    it "staticの初期値のゼロ除算はエラー" $
      compileSource "static X: [i64; 2] = [1, 1 / 0];\nfn main() {}" `shouldBe` Left "division by zero in constant expression: X"
    it "未宣言の名前を参照するとエラー" $
      compileSource "const N: i64 = M;\nfn main() {}" `shouldBe` Left "undeclared variable: M"
    it "constの型と初期値の型が違うとエラー" $
      compileSource "const N: i32 = 5i64;\nfn main() {}" `shouldBe` Left "type mismatch: expected i32, found i64"
    it "constの参照も型を厳密に検査する" $
      compileSource "const N: i32 = 5;\nfn main() -> i64 { N }" `shouldBe` Left "type mismatch: expected i64, found i32"
    it "ポインタ型のconstはエラー" $
      compileSource "const P: &i64 = 1;\nfn main() {}" `shouldBe` Left "invalid type for constant: P"
    it "配列型のconstはエラー" $
      compileSource "const A: [i64; 2] = [1, 2];\nfn main() {}" `shouldBe` Left "invalid type for constant: A"
    it "staticの配列の要素数が違うとエラー" $
      compileSource "static T: [i64; 3] = [1, 2];\nfn main() {}" `shouldBe` Left "array length mismatch: expected 3, found 2"
    it "staticの配列を配列リテラル以外で初期化するとエラー" $
      compileSource "static T: [i64; 3] = 1;\nfn main() {}" `shouldBe` Left "array must be initialized with an array literal"
    it "staticの配列全体へ配列でない値を代入するとエラー" $
      compileSource "static T: [i64; 1] = [1];\nfn main() { T = 2; }" `shouldBe` Left "type mismatch: expected [i64; 1], found integer literal"
    it "staticの配列のリテラル添字はコンパイル時に範囲検査する" $
      compileSource "static T: [i64; 2] = [1, 2];\nfn main() -> i64 { T[2] }" `shouldBe` Left "index out of bounds: the length is 2 but the index is 2"
    it "const同士の重複はエラー" $
      compileSource "const A: i64 = 1;\nconst A: i64 = 2;\nfn main() {}" `shouldBe` Left "name already declared: A"
    it "constとstaticの重複はエラー" $
      compileSource "const A: i64 = 1;\nstatic A: i64 = 2;\nfn main() {}" `shouldBe` Left "name already declared: A"
    it "fnとstaticの重複はエラー" $
      compileSource "static f: i64 = 1;\nfn f() {}\nfn main() {}" `shouldBe` Left "name already declared: f"
    it "letでconstを覆い隠すとエラー" $
      compileSource "const N: i64 = 1;\nfn main() { let N = 2; }" `shouldBe` Left "cannot shadow global: N"
    it "ブロック内のletでstaticを覆い隠すとエラー" $
      compileSource "static X: i64 = 1;\nfn main() { { let X: i64 = 2; } }" `shouldBe` Left "cannot shadow global: X"
    it "仮引数でstaticを覆い隠すとエラー" $
      compileSource "static X: i64 = 1;\nfn f(X: i64) {}\nfn main() {}" `shouldBe` Left "cannot shadow global: X"
    it "importしたconstと自ソースの定義が同名だとエラー" $
      withImported [("A", (LConst 1, TyInt Signed W64))] "static A: i64 = 1;\nfn main() {}" `shouldBe` Left "name already declared in imported file: A"
    it "importしたstaticと自ソースのfnが同名だとエラー" $
      withImported [("f", (LStatic "f", TyInt Signed W64))] "fn f() {}\nfn main() {}" `shouldBe` Left "name already declared in imported file: f"

  describe "compile + codegen + gcc（定数・staticの結合テスト）" $ do
    it "staticを複数のfnから読み書きする" $
      compileSourceAndRun "static COUNT: i64 = 0;\nfn bump() { COUNT = COUNT + 1; }\nfn main() -> i64 { bump(); bump(); bump(); COUNT }"
        `shouldReturn` "3"
    it "step028の例（const・static・staticの配列）" $
      compileSourceAndRun
        "const N: usize = 5;\nconst LIMIT: i64 = N as i64 * 10 + 1;\nstatic COUNT: i64 = 0;\nstatic TABLE: [i64; 5] = [1, 2, 3, 4, 5];\nfn bump() { COUNT = COUNT + 1; }\nfn main() -> i64 {\nlet i = 0usize;\nwhile i < N { TABLE[i] = TABLE[i] * 2; bump(); i = i + 1; }\nTABLE[4] + COUNT + LIMIT\n}"
        `shouldReturn` "66"
    it "staticの配列を&で関数に渡す" $
      compileSourceAndRun "static T: [i64; 3] = [1, 2, 3];\nfn sum(p: &[i64; 3]) -> i64 { p[0] + p[1] + p[2] }\nfn main() -> i64 { T[1] = 10; sum(&T) }"
        `shouldReturn` "14"
    it "static経由のポインタで書き換える" $
      compileSourceAndRun "static X: i32 = 1;\nfn set(p: &i32, v: i32) { *p = v; }\nfn main() -> i32 { set(&X, -7); X }"
        `shouldReturn` "-7"
    it "負のi32とu32の最大値のstatic" $
      compileSourceAndRun "static A: i32 = -5;\nstatic B: u32 = 4294967295;\nfn main() -> u64 { (A as i64 + 10) as u64 + B as u64 }"
        `shouldReturn` "4294967300"
    it "boolのstaticとconst" $
      compileSourceAndRun "const T: bool = 1 < 2;\nstatic F: bool = false;\nfn main() -> bool { F = T; F }"
        `shouldReturn` "true"
    it "u32のstaticの演算結果を正規化する" $
      compileSourceAndRun "static X: u32 = 0;\nfn main() -> u32 { X = X - 1u32; X / 2u32 }"
        `shouldReturn` "2147483647"
    it "staticの配列の範囲外アクセスは実行時エラー" $
      compileSourceAndRunExit "static T: [i64; 2] = [1, 2];\nfn main() -> i64 { let i = 2usize; T[i] }"
        `shouldReturn` (ExitFailure 1, "index out of bounds")
    it "ランタイムのラベルと同名のstaticを定義できる" $
      compileSourceAndRun "static errmsg: i64 = 5;\nstatic fmt64: i64 = 6;\nfn main() -> i64 { errmsg + fmt64 }"
        `shouldReturn` "11"

  describe "定数・static（Driver）" $ do
    it "importしたソースのconst/staticを使う"
      $ withSources
        [ ("main.sl", "import \"lib.sl\";\nfn main() -> i64 { bump(); COUNT = COUNT + 1; COUNT * BASE }"),
          ("lib.sl", "pub const BASE: i64 = 10;\npub static COUNT: i64 = 0;\npub fn bump() { COUNT = COUNT + BASE; }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "110\n"
    it "importのimport先のconstは参照できない"
      $ withSources
        [ ("main.sl", "import \"a.sl\";\nfn main() -> i64 { N }"),
          ("a.sl", "import \"b.sl\";\nfn f() {}"),
          ("b.sl", "pub const N: i64 = 1;")
        ]
      $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
        result `shouldBe` Left (dir </> "main.sl: undeclared variable: N")
    it "importしたソース同士で同名のconstとfnがあるとエラー"
      $ withSources
        [ ("main.sl", "import \"a.sl\";\nimport \"b.sl\";\nfn main() {}"),
          ("a.sl", "pub const f: i64 = 1;"),
          ("b.sl", "pub fn f() {}")
        ]
      $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing)
        result `shouldBe` Left (dir </> "main.sl: f is defined in both " ++ dir </> "a.sl and " ++ dir </> "b.sl")
    it "importしたソースのconstの評価エラーはそのソース名を前置する"
      $ withSources
        [ ("main.sl", "import \"a.sl\";\nfn main() {}"),
          ("a.sl", "const N: i64 = 1 / 0;")
        ]
      $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing)
        result `shouldBe` Left (dir </> "a.sl: division by zero in constant expression: N")
    it "別々のソースの同名のpub staticは、importで同時に見えなければリンクできる" $
      withSources [("a.sl", "import \"c.sl\";\npub static X: i64 = 1;\nfn main() -> i64 { X * 10 + g() }"), ("b.sl", "pub static X: i64 = 2;"), ("c.sl", "import \"b.sl\";\npub fn g() -> i64 { X }")] $ \dir -> do
        build (BuildOpts [dir </> "a.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "12\n"
    it "importしたconstと同名のconstを定義するとエラー" $
      withSources [("a.sl", "import \"b.sl\";\nconst N: i64 = 1;\nfn main() -> i64 { N + f() }"), ("b.sl", "pub const N: i64 = 2;\npub fn f() -> i64 { N }")] $ \dir -> do
        result <- build (BuildOpts [dir </> "a.sl"] (dir </> "prog") Link Nothing)
        result `shouldBe` Left (dir </> "a.sl: name already declared in imported file: N")
    it "importで同時に見えなければconstは重複してもよい" $
      withSources [("a.sl", "import \"b.sl\";\nconst N: i64 = 1;\nfn main() -> i64 { N + f() }"), ("b.sl", "import \"c.sl\";\npub fn f() -> i64 { N }"), ("c.sl", "pub const N: i64 = 2;")] $ \dir -> do
        build (BuildOpts [dir </> "a.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "3\n"

  describe "ポインタ型のstatic（compile）" $ do
    let compileStatics src = cmStatics <$> (tokenize src >>= parse >>= compile testModule noImports)
        compileSource src = tokenize src >>= parse >>= compileMain
    it "&staticとstaticの配列の&T[i]をアドレスの定数にする" $
      compileStatics "static C: i64 = 0;\nstatic T: [i64; 4] = [1, 2, 3, 4];\nstatic P: &i64 = &C;\nstatic Q: &[i64; 4] = &T;\nstatic R: &i64 = &T[2];"
        `shouldBe` Right
          [ flat (sym "C") W64 ([SInt 0]),
            flat (sym "T") W64 (map SInt [1, 2, 3, 4]),
            flat (sym "P") W64 ([SAddr (sym "C") 0]),
            flat (sym "Q") W64 ([SAddr (sym "T") 0]),
            flat (sym "R") W64 ([SAddr (sym "T") 16])
          ]
    it "32bitの配列の要素のオフセットは4バイト単位" $
      compileStatics "const I: usize = 1;\nstatic T: [u32; 3] = [0u32; 3];\nstatic P: &u32 = &T[I + 1];"
        `shouldBe` Right [(sym "T", 4, [SRepeat 3 [SVal W32 (SInt 0)]]), flat (sym "P") W64 ([SAddr (sym "T") 8])]
    it "ポインタの配列とポインタへのポインタ" $
      compileStatics "static A: i64 = 1;\nstatic B: i64 = 2;\nstatic PS: [&i64; 2] = [&A, &B];\nstatic P: &i64 = &B;\nstatic PP: &&i64 = &P;\nstatic QS: [&i64; 2] = [&A; 2];"
        `shouldBe` Right
          [ flat (sym "A") W64 ([SInt 1]),
            flat (sym "B") W64 ([SInt 2]),
            flat (sym "PS") W64 ([SAddr (sym "A") 0, SAddr (sym "B") 0]),
            flat (sym "P") W64 ([SAddr (sym "B") 0]),
            flat (sym "PP") W64 ([SAddr (sym "P") 0]),
            (sym "QS", 8, [SRepeat 2 [SVal W64 (SAddr (sym "A") 0)]])
          ]
    it "後で宣言したstaticのアドレスも書ける" $
      compileStatics "static P: &bool = &B;\nstatic B: bool = true;"
        `shouldBe` Right [flat (sym "P") W64 ([SAddr (sym "B") 0]), flat (sym "B") W32 ([SInt 1])]
    it "ポインタ型のstaticの読み書きはLoadGlobal/StoreGlobal W64になる" $
      (\(_, _, is) -> is) <$> compileSource "static X: i64 = 1;\nstatic Y: i64 = 2;\nstatic P: &i64 = &X;\nfn main() -> i64 { P = &Y; *P }"
        `shouldBe` Right [LoadGlobalAddr (sym "Y"), StoreGlobal W64 (sym "P"), LoadGlobal W64 (sym "P"), LoadInd W64, Label ".Lfn_end0"]

  describe "ポインタ型のstatic（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "指す先の型が違うとエラー" $
      compileSource "static X: i64 = 1;\nstatic P: &i32 = &X;\nfn main() {}" `shouldBe` Left "type mismatch: expected &i32, found &i64"
    it "要素の型が違うとエラー" $
      compileSource "static T: [i32; 2] = [1, 2];\nstatic P: &i64 = &T[0];\nfn main() {}" `shouldBe` Left "type mismatch: expected &i64, found &i32"
    it "constのアドレスはエラー" $
      compileSource "const N: i64 = 1;\nstatic P: &i64 = &N;\nfn main() {}" `shouldBe` Left "cannot take address of constant: N"
    it "未宣言の名前のアドレスはエラー" $
      compileSource "static P: &i64 = &y;\nfn main() {}" `shouldBe` Left "undeclared variable: y"
    it "リテラルのアドレスはエラー" $
      compileSource "static P: &i64 = &5;\nfn main() {}" `shouldBe` Left "initializer of P is not a constant expression"
    it "&*Pはエラー" $
      compileSource "static X: i64 = 1;\nstatic P: &i64 = &X;\nstatic Q: &i64 = &*P;\nfn main() {}" `shouldBe` Left "initializer of Q is not a constant expression"
    it "ポインタ型のstaticの添字のアドレスはエラー" $
      compileSource "static T: [i64; 2] = [1, 2];\nstatic P: &[i64; 2] = &T;\nstatic Q: &i64 = &P[0];\nfn main() {}" `shouldBe` Left "initializer of Q is not a constant expression"
    it "ポインタ型のstaticを整数で初期化するとエラー" $
      compileSource "static P: &i64 = 0;\nfn main() {}" `shouldBe` Left "initializer of P is not a constant expression"
    it "整数のstaticの初期値に&を書くとエラー" $
      compileSource "static X: i64 = 1;\nstatic Y: i64 = *&X;\nfn main() {}" `shouldBe` Left "initializer of Y is not a constant expression"
    it "添字が範囲外だとエラー" $
      compileSource "static T: [i64; 4] = [0; 4];\nstatic R: &i64 = &T[4];\nfn main() {}" `shouldBe` Left "index out of bounds: the length is 4 but the index is 4"
    it "添字にstaticを使うとエラー" $
      compileSource "static I: usize = 0;\nstatic T: [i64; 4] = [0; 4];\nstatic R: &i64 = &T[I];\nfn main() {}" `shouldBe` Left "initializer of R is not a constant expression"
    it "ポインタ型のconstは引き続きエラー" $
      compileSource "static X: i64 = 1;\nconst P: &i64 = &X;\nfn main() {}" `shouldBe` Left "invalid type for constant: P"
    it "staticへ&ローカル変数を代入するとエラー" $
      compileSource "static X: i64 = 1;\nstatic P: &i64 = &X;\nfn f() { let x = 1; P = &x; }\nfn main() {}"
        `shouldBe` Left "cannot store reference to local variable in static: P"
    it "staticへ&仮引数を代入するとエラー" $
      compileSource "static X: i64 = 1;\nstatic P: &i64 = &X;\nfn f(v: i64) { P = &v; }\nfn main() {}"
        `shouldBe` Left "cannot store reference to local variable in static: P"
    it "staticの配列の要素へ&ローカル配列[i]を代入するとエラー" $
      compileSource "static X: i64 = 1;\nstatic PS: [&i64; 2] = [&X; 2];\nfn main() { let a = [1, 2]; PS[0] = &a[1]; }"
        `shouldBe` Left "cannot store reference to local variable in static: PS"
    it "中間変数を経由する代入は検出しない" $
      compileSource "static X: i64 = 1;\nstatic P: &i64 = &X;\nfn main() { let x = 1; let p = &x; P = p; }" `shouldSatisfy` isRight
    it "ローカルのポインタ変数へ&ローカルを代入するのは従来どおり可" $
      compileSource "static X: i64 = 1;\nfn main() { let x = 1; let p = &X; p = &x; }" `shouldSatisfy` isRight

  describe "compile + codegen + gcc（ポインタ型のstaticの結合テスト）" $ do
    it "step029の例（&X・&T・&T[i]・ポインタの配列・&&i64）" $
      compileSourceAndRun
        "static COUNT: i64 = 0;\nstatic TABLE: [i64; 4] = [1, 2, 3, 4];\nstatic P: &i64 = &COUNT;\nstatic Q: &[i64; 4] = &TABLE;\nstatic R: &i64 = &TABLE[2];\nstatic PS: [&i64; 2] = [&COUNT, &TABLE[0]];\nstatic PP: &&i64 = &P;\nfn main() -> i64 {\n*P = 5;\nQ[1] + *R + **PP\n}"
        `shouldReturn` "10"
    it "ポインタの配列を経由して読み書きする" $
      compileSourceAndRun "static A: i64 = 1;\nstatic B: i64 = 2;\nstatic PS: [&i64; 2] = [&A, &B];\nfn main() -> i64 { *PS[1] = 20; *PS[0] + B }"
        `shouldReturn` "21"
    it "実行時に別のstaticのアドレスを代入し直す" $
      compileSourceAndRun "static A: i32 = 1;\nstatic B: i32 = 2;\nstatic P: &i32 = &A;\nfn swap() { if P == &A { P = &B; } else { P = &A; } }\nfn main() -> i32 { swap(); let x = *P; swap(); x * 10 + *P }"
        `shouldReturn` "21"
    it "32bitの配列の要素のアドレス" $
      compileSourceAndRun "static T: [u32; 3] = [7u32, 8u32, 9u32];\nstatic P: &u32 = &T[2];\nfn main() -> u32 { *P = *P + 1u32; T[2] }"
        `shouldReturn` "10"
    it "ポインタ型のstaticを関数に渡す" $
      compileSourceAndRun "static T: [i64; 3] = [1, 2, 3];\nstatic Q: &[i64; 3] = &T;\nfn sum(p: &[i64; 3]) -> i64 { p[0] + p[1] + p[2] }\nfn main() -> i64 { sum(Q) }"
        `shouldReturn` "6"
    it "mainの戻り値としてポインタ型のstaticを返す" $
      compileSourceAndRun "static X: i64 = 1;\nstatic P: &i64 = &X;\nfn main() -> &i64 { P }" >>= (`shouldStartWith` "0x")

  describe "ポインタ型のstatic（Driver）" $ do
    it "importしたソースのポインタ型のstaticを使う"
      $ withSources
        [ ("main.sl", "import \"lib.sl\";\nfn main() -> i64 { *CUR = 7; next(); *CUR = 8; VALS[0] * 10 + VALS[1] }"),
          ("lib.sl", "pub static VALS: [i64; 2] = [0, 0];\npub static CUR: &i64 = &VALS[0];\npub fn next() { CUR = &VALS[1]; }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "78\n"

  describe "pub（tokenize/parse）" $ do
    it "pubは予約語" $
      tokenize "pub fn" `shouldBe` Right [TPub, TFn]
    it "pub付きの定義はPublic、無ければPrivate" $
      (tokenize "pub const N: i64 = 1;\nstatic X: i64 = 2;\npub fn f() {}\nfn main() {}" >>= parse)
        `shouldBe` Right
          ( Program
              []
              [GlobalDecl Public GConst "N" (TyInt Signed W64) (Lit 1), GlobalDecl Private GStatic "X" (TyInt Signed W64) (Lit 2)]
              [FnDecl Public "f" [] TUnit ([], UnitLit), FnDecl Private "main" [] TUnit ([], UnitLit)]
              []
              []
              []
          )
    it "pub staticもPublic" $
      (tokenize "pub static X: i64 = 2;" >>= parse)
        `shouldBe` Right (Program [] [GlobalDecl Public GStatic "X" (TyInt Signed W64) (Lit 2)] [] [] [] [])
    it "pubのあとにfn・const・static以外が続くとエラー" $
      (tokenize "pub let x = 1;" >>= parse) `shouldBe` Left "expected 'fn', 'const', 'static', 'struct' or 'enum' after pub"
    it "pub importはエラー" $
      (tokenize "pub import \"a.sl\";\nfn main() {}" >>= parse) `shouldBe` Left "expected 'fn', 'const', 'static', 'struct' or 'enum' after pub"
    it "末尾のpubはエラー" $
      (tokenize "fn main() {}\npub" >>= parse) `shouldBe` Left "expected 'fn', 'const', 'static', 'struct' or 'enum' after pub"

  describe "pub（codegen）" $ do
    it "公開するfnにだけ.globlを付ける" $ do
      let asm = codegen ["add"] [] [("add", TyInt Signed W64, [Push 1]), ("helper", TyInt Signed W64, [Push 2])] Nothing
      asm `shouldContain` ".globl add\nadd:"
      asm `shouldNotContain` ".globl helper"
      asm `shouldContain` "helper:"
    it "公開するstaticにだけ.globlを付ける" $ do
      let asm = codegen ["X"] [flat "X" W64 ([SInt 1]), flat "Y" W64 ([SInt 2])] [] Nothing
      asm `shouldContain` ".globl X"
      asm `shouldNotContain` ".globl Y"
      asm `shouldContain` "Y:\n    .quad 2"
    it "mainは公開の一覧に無くても.globlを付ける" $
      codegen [] [] [] (Just (TUnit, [])) `shouldContain` ".globl main\nmain:"

  describe "pub（Driver）" $ do
    it "importしたソースのpubの定義を使う（非公開の定義はそのソースの中で使える）" $
      withSources [("main.sl", "import \"lib.sl\";\nfn main() -> i64 { add(1) + LIMIT }"), pubLib] $
        \dir -> do
          build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
          readProcess (dir </> "prog") [] "" `shouldReturn` "31\n"
    it "importしたソースの非公開のfnは呼び出せない" $
      withSources [("main.sl", "import \"lib.sl\";\nfn main() -> i64 { helper(1) }"), pubLib] $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
        result `shouldBe` Left (dir </> "main.sl: undeclared function: helper")
    it "importしたソースの非公開のconstは参照できない" $
      withSources [("main.sl", "import \"lib.sl\";\nfn main() -> i64 { BASE }"), pubLib] $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
        result `shouldBe` Left (dir </> "main.sl: undeclared variable: BASE")
    it "importしたソースの非公開のstaticは参照できない" $
      withSources [("main.sl", "import \"lib.sl\";\nfn main() -> i64 { CALLS }"), pubLib] $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
        result `shouldBe` Left (dir </> "main.sl: undeclared variable: CALLS")
    it "importしたソースの非公開の定義と同名の定義を書いてもよい" $
      withSources [("main.sl", "import \"lib.sl\";\nconst BASE: i64 = 1;\nstatic CALLS: i64 = 2;\nfn helper() -> i64 { BASE + CALLS }\nfn main() -> i64 { add(1) + helper() }"), pubLib] $
        \dir -> do
          build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
          readProcess (dir </> "prog") [] "" `shouldReturn` "14\n"
    it "importした2つのソースに同名の非公開の定義があってもよい"
      $ withSources
        [ ("main.sl", "import \"a.sl\";\nimport \"b.sl\";\nfn main() -> i64 { fa() * 10 + fb() }"),
          ("a.sl", "static S: i64 = 1;\nfn f() -> i64 { S }\npub fn fa() -> i64 { f() }"),
          ("b.sl", "static S: i64 = 2;\nfn f() -> i64 { S }\npub fn fb() -> i64 { f() }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "12\n"
    it "リンクする全ソースで非公開のfn・staticが重複してもよい"
      $ withSources
        [ ("a.sl", "static X: i64 = 1;\nfn f() -> i64 { X }\nfn main() -> i64 { f() }"),
          ("b.sl", "static X: i64 = 2;\nfn f() -> i64 { X }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "a.sl", dir </> "b.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "1\n"
    it "pubと非公開のfnが重複してもよい（非公開の側はそのソースの中で解決される）"
      $ withSources
        [ ("a.sl", "fn f() -> i64 { 1 }\nfn main() -> i64 { f() }"),
          ("b.sl", "pub fn f() -> i64 { 2 }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "a.sl", dir </> "b.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "1\n"
    it "pubのstaticを通して非公開のstaticを読み書きできる"
      $ withSources
        [ ("main.sl", "import \"a.sl\";\nfn main() -> i64 { *P = 5; get() }"),
          ("a.sl", "static X: i64 = 7;\npub static P: &i64 = &X;\npub fn get() -> i64 { X }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "5\n"
    it "pub fn mainも書ける" $
      withSources [("main.sl", "pub fn main() -> i64 { 3 }")] $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "3\n"
    it "-Sの出力で非公開のfn・staticに.globlが付かない" $
      withSources [pubLib] $ \dir -> do
        build (BuildOpts [dir </> "lib.sl"] (dir </> "lib.s") AsmOnly Nothing) `shouldReturn` Right ()
        asm <- readFile (dir </> "lib.s")
        asm `shouldContain` ".globl _SL3lib3add"
        asm `shouldNotContain` ".globl _SL3lib6helper"
        asm `shouldNotContain` ".globl _SL3lib5CALLS"

  describe "名前マングリング（mangle・moduleName）" $ do
    it "_SLに長さ付きのモジュール名と名前を続ける" $
      mangle "util" "add" `shouldBe` "_SL4util3add"
    it "数字か_で始まる要素は長さの後に区切りの_を挟む" $ do
      mangle "1lib" "add" `shouldBe` "_SL4_1lib3add"
      mangle "_tmp" "add" `shouldBe` "_SL4__tmp3add"
    it "長さが2桁でも数えた長さを書く" $
      mangle "samp015_0" "fibonacci_n" `shouldBe` "_SL9samp015_011fibonacci_n"
    it "モジュール名はファイル名の-を_に置き換えたもの" $ do
      moduleName "util" `shouldBe` Right "util"
      moduleName "samp015-0" `shouldBe` Right "samp015_0"
      moduleName "1lib" `shouldBe` Right "1lib"
    it "英数字・_・-以外の文字を含むファイル名はエラー" $
      moduleName "a.b" `shouldBe` Left "invalid module name: a.b (file name must consist of letters, digits, '_' and '-')"
    it "空のファイル名はエラー" $
      moduleName "" `shouldBe` Left "invalid module name:  (file name must consist of letters, digits, '_' and '-')"

  describe "名前マングリング（compile）" $ do
    let compileAs modName src = tokenize src >>= parse >>= compile modName noImports
        libSrc = "pub static X: i64 = 1;\nstatic P: &i64 = &X;\npub fn f() -> i64 { X }\nfn g() -> i64 { f() }\npub fn main() -> i64 { g() }"
    it "fn・staticの公開シンボルはモジュール名でマングリングし、mainは含めない" $
      cmPublic <$> compileAs "util" libSrc `shouldBe` Right ["_SL4util1f", "_SL4util1X"]
    it "staticの初期値とアドレスの定数はシンボル名を使う" $
      cmStatics <$> compileAs "util" libSrc `shouldBe` Right [flat "_SL4util1X" W64 ([SInt 1]), flat "_SL4util1P" W64 ([SAddr "_SL4util1X" 0])]
    it "fnの定義・呼び出し・staticの参照はシンボル名を使う" $
      cmFns <$> compileAs "util" libSrc
        `shouldBe` Right
          [ ("_SL4util1f", TyInt Signed W64, [LoadGlobal W64 "_SL4util1X", Label ".Lfn_end0"]),
            ("_SL4util1g", TyInt Signed W64, [ICall "_SL4util1f" 0 1, Label ".Lfn_end1"])
          ]
    it "mainはマングリングしない" $
      fmap fst . cmMain <$> compileAs "util" libSrc `shouldBe` Right (Just (TyInt Signed W64))
    it "importしたfnはシグネチャのシンボル名で呼び出す" $
      (\m -> fmap snd (cmMain m)) <$> (tokenize "fn main() -> i64 { add(1) }" >>= parse >>= compile "main" noImports {impSigs = Map.fromList [("add", FnSig [TyInt Signed W64] (TyInt Signed W64) "_SL4util3add" False)]})
        `shouldBe` Right (Just [Push 1, ICall "_SL4util3add" 1 1, Label ".Lfn_end0"])
    it "エラーメッセージには元の名前を使う" $
      compileAs "util" "fn f(x: i64) -> i64 { x }\nfn main() -> i64 { f() }" `shouldBe` Left "wrong number of arguments for f: expected 1, found 0"

  describe "名前マングリング（Driver）" $ do
    it "-Sの出力はimport先のモジュール名で呼び出し、mainはそのまま" $
      withSources multiSources $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing) `shouldReturn` Right ()
        asm <- readFile (dir </> "main.s")
        asm `shouldContain` "call  _SL4util"
        asm `shouldContain` ".globl main\nmain:"
    it "ファイル名が識別子にならないソースはエラー" $
      withSources [("a.b.sl", "fn main() {}")] $ \dir -> do
        result <- build (BuildOpts [dir </> "a.b.sl"] (dir </> "prog") Link Nothing)
        result `shouldBe` Left (dir </> "a.b.sl: invalid module name: a.b (file name must consist of letters, digits, '_' and '-')")
    it "importしたソースのファイル名が識別子にならないとエラー" $
      withSources [("main.sl", "import \"x.y.sl\";\nfn main() {}"), ("x.y.sl", "pub fn f() {}")] $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing)
        result `shouldBe` Left (dir </> "x.y.sl: invalid module name: x.y (file name must consist of letters, digits, '_' and '-')")

  describe "compile + codegen + gcc（名前マングリングの結合テスト）" $ do
    it "putsと同名のfnを定義しても、ゼロ除算のエラー処理はlibcのputsを呼ぶ" $ do
      (code, out) <- compileSourceAndRunExit "fn puts(x: i64) -> i64 { x }\nfn main() -> i64 {\n1 / (puts(1) - 1)\n}"
      out `shouldBe` "division by zero"
      code `shouldBe` ExitFailure 1
    it "exitと同名のfnを定義しても、範囲外のエラー処理はlibcのexitで終了する" $ do
      (code, out) <- compileSourceAndRunExit "fn exit(x: i64) -> i64 { x }\nfn main() -> i64 {\nlet a = [1, 2, 3];\na[exit(5) as usize]\n}"
      out `shouldBe` "index out of bounds"
      code `shouldBe` ExitFailure 1
    it "printfと同名のstaticを定義しても、mainの結果を表示できる" $
      compileSourceAndRun "static printf: i64 = 42;\nfn main() -> i64 { printf }" `shouldReturn` "42"
    it "数字で始まるファイル名・-を含むファイル名のソースをimportできる" $
      withSources [("main.sl", "import \"1lib.sl\";\nimport \"my-lib.sl\";\nfn main() -> i64 { f() * 10 + g() }"), ("1lib.sl", "pub fn f() -> i64 { 1 }"), ("my-lib.sl", "pub fn g() -> i64 { 2 }")] $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "12\n"

  describe "C の関数の呼び出し（tokenize/parse）" $ do
    let parseProgram src = tokenize src >>= parse
    it "externはTExtern" $
      tokenize "extern \"C\" {}" `shouldBe` Right [TExtern, TString "C", TLBrace, TRBrace]
    it "externブロックの中の宣言を出現順に集め、pubは宣言ごとに付ける" $
      progExterns <$> parseProgram "extern \"C\" {\nfn putchar(c: i32) -> i32;\npub fn labs(x: i64) -> i64;\nfn srand(seed: u32);\n}"
        `shouldBe` Right
          [ ExternFn Private "putchar" [("c", TyInt Signed W32)] (TyInt Signed W32),
            ExternFn Public "labs" [("x", TyInt Signed W64)] (TyInt Signed W64),
            ExternFn Private "srand" [("seed", TyInt Unsigned W32)] TUnit
          ]
    it "空のexternブロックと、ほかの定義との混在" $
      (\p -> (length (progFns p), length (progGlobals p), map (\(ExternFn _ n _ _) -> n) (progExterns p)))
        <$> parseProgram "extern \"C\" {}\nfn main() {}\nextern \"C\" { fn abs(x: i32) -> i32; }\nstatic X: i64 = 1;\nextern \"C\" { fn labs(x: i64) -> i64; }"
        `shouldBe` Right (1, 1, ["abs", "labs"])
    it "ABIの文字列が無いとエラー" $
      parseProgram "extern { fn abs(x: i32) -> i32; }" `shouldBe` Left "expected ABI string after extern"
    it "C以外のABIはエラー" $
      parseProgram "extern \"Rust\" { fn abs(x: i32) -> i32; }" `shouldBe` Left "unsupported ABI: \"Rust\""
    it "ABIの文字列の後に{が無いとエラー" $
      parseProgram "extern \"C\" fn abs(x: i32) -> i32;" `shouldBe` Left "expected '{' after extern \"C\""
    it "本体付きの宣言はエラー" $
      parseProgram "extern \"C\" { fn abs(x: i32) -> i32 { x } }" `shouldBe` Left "expected ';' after extern function declaration"
    it "fn以外の定義はエラー" $
      parseProgram "extern \"C\" { static X: i64 = 1; }" `shouldBe` Left "expected 'fn' in extern block, got: TStatic"
    it "閉じ括弧が無いとエラー" $
      parseProgram "extern \"C\" { fn abs(x: i32) -> i32;" `shouldBe` Left "expected closing brace"
    it "pub extern はエラー" $
      parseProgram "pub extern \"C\" { fn abs(x: i32) -> i32; }" `shouldBe` Left "pub is not allowed on extern block (put pub on each declaration)"

  describe "C の関数の呼び出し（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        mainInstrs src = (\(_, _, is) -> is) <$> compileSource src
        callOf retTy = mainInstrs ("extern \"C\" { fn f() -> " ++ retTy ++ "; }\nfn main() { f(); }")
    it "マングリングしない名前で呼び出し、i32の戻り値は符号拡張する" $
      mainInstrs "extern \"C\" { fn putchar(c: i32) -> i32; }\nfn main() -> i32 { putchar(72) }"
        `shouldBe` Right [Push 72, ICall "putchar" 1 1, ISext32, Label ".Lfn_end0"]
    it "u32の戻り値はゼロ拡張、boolは下位8bitのゼロ拡張" $ do
      (isInfixOf [ICall "f" 0 1, IZext32] <$> callOf "u32") `shouldBe` Right True
      (isInfixOf [ICall "f" 0 1, IZext8] <$> callOf "bool") `shouldBe` Right True
    it "()の戻り値は捨てて0を積む" $
      callOf "()" `shouldBe` Right [ICall "f" 0 1, IPop, Push 0, IPop, Push 0, Label ".Lfn_end0"]
    it "64bitの戻り値はそのまま" $ do
      callOf "i64" `shouldBe` Right [ICall "f" 0 1, IPop, Push 0, Label ".Lfn_end0"]
      callOf "&i64" `shouldBe` Right [ICall "f" 0 1, IPop, Push 0, Label ".Lfn_end0"]
    it "simplangのfnの呼び出しには正規化を付けない" $
      mainInstrs "fn g() -> i32 { 1i32 }\nfn main() -> i32 { g() }" `shouldBe` Right [ICall (sym "g") 0 1, Label ".Lfn_end1"]
    it "externの宣言はcmFns・cmPublicに入らない" $
      (\m -> (cmFns m, cmPublic m)) <$> (tokenize "extern \"C\" { pub fn labs(x: i64) -> i64; }" >>= parse >>= compile testModule noImports)
        `shouldBe` Right ([], [])

  describe "C の関数の呼び出し（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "スライスの仮引数はエラー" $
      compileSource "extern \"C\" { fn f(s: &[i64]); }\nfn main() {}" `shouldBe` Left "type not allowed in extern function signature: &[i64] (f)"
    it "配列の仮引数はエラー" $
      compileSource "extern \"C\" { fn f(a: [i64; 2]); }\nfn main() {}" `shouldBe` Left "type not allowed in extern function signature: [i64; 2] (f)"
    it "()の仮引数はエラー" $
      compileSource "extern \"C\" { fn f(u: ()); }\nfn main() {}" `shouldBe` Left "type not allowed in extern function signature: () (f)"
    it "スライスの戻り値はエラー" $
      compileSource "extern \"C\" { fn f() -> &[i64]; }\nfn main() {}" `shouldBe` Left "type not allowed in extern function signature: &[i64] (f)"
    it "ポインタ・bool・usizeは使える" $
      compileSource "extern \"C\" { fn f(p: &i64, b: bool, n: usize, q: &[i32; 3]) -> &u32; }\nfn main() {}" `shouldBe` Right ()
    it "mainは宣言できない" $
      fmap (const ()) (tokenize "extern \"C\" { fn main() -> i32; }" >>= parse >>= compile testModule noImports)
        `shouldBe` Left "cannot declare main in extern block"
    it "fnと同名の宣言はエラー" $
      compileSource "extern \"C\" { fn f(); }\nfn f() {}\nfn main() {}" `shouldBe` Left "function already declared: f"
    it "同じ名前の二重の宣言はエラー" $
      compileSource "extern \"C\" { fn f(); }\nextern \"C\" { fn f(); }\nfn main() {}" `shouldBe` Left "function already declared: f"
    it "staticと同名の宣言はエラー" $
      compileSource "extern \"C\" { fn X(); }\nstatic X: i64 = 1;\nfn main() {}" `shouldBe` Left "name already declared: X"
    it "引数の型・個数はシグネチャで検査する" $ do
      compileSource "extern \"C\" { fn abs(x: i32) -> i32; }\nfn main() -> i32 { abs(true) }" `shouldBe` Left "type mismatch: expected i32, found bool"
      compileSource "extern \"C\" { fn abs(x: i32) -> i32; }\nfn main() -> i32 { abs() }" `shouldBe` Left "wrong number of arguments for abs: expected 1, found 0"
    it "未宣言の関数はエラー" $
      compileSource "fn main() -> i32 { abs(1) }" `shouldBe` Left "undeclared function: abs"

  describe "C の関数の呼び出し（Driver）" $ do
    it "pubのexternの宣言をimportして呼び出せる" $
      withSources [("main.sl", "import \"libc.sl\";\nfn main() -> i64 { labs(-4) }"), ("libc.sl", "extern \"C\" { pub fn labs(x: i64) -> i64; }")] $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "4\n"
    it "非公開のexternの宣言はimportしたソースから使えない" $
      withSources [("main.sl", "import \"libc.sl\";\nfn main() -> i64 { labs(-4) }"), ("libc.sl", "extern \"C\" { fn labs(x: i64) -> i64; }")] $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
        result `shouldBe` Left (dir </> "main.sl: undeclared function: labs")
    it "-Sの出力はマングリングしない名前でcallし、.globlを出さない" $
      withSources [("main.sl", "extern \"C\" { pub fn labs(x: i64) -> i64; }\nfn main() -> i64 { labs(-4) }")] $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing) `shouldReturn` Right ()
        asm <- readFile (dir </> "main.s")
        asm `shouldContain` "call  labs"
        asm `shouldNotContain` ".globl labs"
    it "定義の無い関数はリンクのエラー" $
      withSources [("main.sl", "extern \"C\" { fn no_such_function() -> i64; }\nfn main() -> i64 { no_such_function() }")] $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
        either (\e -> "gcc failed:" `isPrefixOf` e && "no_such_function" `isInfixOf` e) (const False) result `shouldBe` True

  describe "compile + codegen + gcc（C の関数の呼び出しの結合テスト）" $ do
    let runAll = buildAndRun (\binPath -> readProcess binPath [] "")
    it "putcharで出力し、labsの結果を表示する" $
      runAll "extern \"C\" {\nfn putchar(c: i32) -> i32;\nfn labs(x: i64) -> i64;\n}\nfn main() -> i64 {\nputchar(72);\nputchar(105);\nputchar(10);\nlabs(-5)\n}"
        `shouldReturn` "Hi\n5\n"
    it "absの結果をi32として算術に使う" $
      compileSourceAndRun "extern \"C\" { fn abs(x: i32) -> i32; }\nfn main() -> i64 { (abs(-3) - 10) as i64 * 2 }" `shouldReturn` "-14"
    it "exitで終了コードを指定して終了する" $ do
      (code, _) <- compileSourceAndRunExit "extern \"C\" { fn exit(code: i32); }\nfn main() -> i64 { exit(3); 1 }"
      code `shouldBe` ExitFailure 3
    it "自作のCの関数を9個の引数で呼び出せる（スタック渡しのABIの互換）"
      $ withSources
        [ ("main.sl", "extern \"C\" { fn w9(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, g: i64, h: i64, i: i32) -> i64; }\nfn main() -> i64 { w9(1, 2, 3, 4, 5, 6, 7, 8, -9i32) }"),
          ("w9.c", "long w9(long a, long b, long c, long d, long e, long f, long g, long h, int i) {\nreturn ((((((((a * 10 + b) * 10 + c) * 10 + d) * 10 + e) * 10 + f) * 10 + g) * 10 + h) * 10) + i;\n}\n")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.o") ObjOnly Nothing) `shouldReturn` Right ()
        _ <- readProcess "gcc" ["-c", dir </> "w9.c", "-o", dir </> "w9.o"] ""
        _ <- readProcess "gcc" [dir </> "main.o", dir </> "w9.o", "-o", dir </> "prog"] ""
        readProcess (dir </> "prog") [] "" `shouldReturn` "123456771\n"
    it "上位ビットが不定な戻り値（int・unsigned int・_Bool・void）を正規形へ揃える"
      $ withSources
        [ ( "main.sl",
            "extern \"C\" {\nfn ret_i32() -> i32;\nfn ret_u32() -> u32;\nfn ret_bool() -> bool;\nfn ret_void();\n}\n"
              ++ "fn main() -> i64 {\nlet u: () = ret_void();\nlet b = if ret_bool() == true { 1000 } else { 0 };\n(ret_i32() as i64) + (ret_u32() as i64) + b\n}"
          ),
          -- C ではなくアセンブリで書き、%rax の上位ビットにわざと不定の値を残す
          ( "garbage.s",
            unlines
              [ "    .text",
                "    .globl ret_i32, ret_u32, ret_bool, ret_void",
                "ret_i32:",
                "    movabsq $0x12345678fffffff9, %rax",
                "    ret",
                "ret_u32:",
                "    movabsq $0x1234567800000005, %rax",
                "    ret",
                "ret_bool:",
                "    movabsq $0x1234567812345601, %rax",
                "    ret",
                "ret_void:",
                "    movabsq $0x1234567812345678, %rax",
                "    ret",
                "    .section .note.GNU-stack,\"\",@progbits"
              ]
          )
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.o") ObjOnly Nothing) `shouldReturn` Right ()
        _ <- readProcess "gcc" ["-c", dir </> "garbage.s", "-o", dir </> "garbage.o"] ""
        _ <- readProcess "gcc" [dir </> "main.o", dir </> "garbage.o", "-o", dir </> "prog"] ""
        readProcess (dir </> "prog") [] "" `shouldReturn` "998\n"

  describe "スライス（tokenize/parse）" $ do
    let parseSource src = tokenize src >>= fmap splitMain . parse
    it "'.'はTDot" $
      tokenize "s.len()" `shouldBe` Right [TIdent "s", TDot, TIdent "len", TLParen, TRParen]
    it "スライス型 &[T]" $
      parseSource "fn main() -> i64 {\nlet s: &[i64] = &a;\n0\n}"
        `shouldBe` Right ([], [SLet "s" (TSlice (TyInt Signed W64)) (AddrOf (Var "a"))], Lit 0)
    it "仮引数・戻り値のスライス型" $
      parseSource "fn f(s: &[u32]) -> &[u32] { s }\nfn main() {}"
        `shouldBe` Right ([FnDecl Private "f" [("s", TSlice (TyInt Unsigned W32))] (TSlice (TyInt Unsigned W32)) ([], Var "s")], [], UnitLit)
    it "配列へのポインタのスライス &[&[T; N]]" $
      parseSource "fn main() -> i64 {\nlet s: &[&[bool; 2]] = &a;\n0\n}"
        `shouldBe` Right ([], [SLet "s" (TSlice (TPtr (TArray TBool (Lit 2)))) (AddrOf (Var "a"))], Lit 0)
    it "配列へのポインタ型 &[T; N] は従来どおり" $
      parseSource "fn main() -> i64 {\nlet p: &[i32; 3] = &a;\n0\n}"
        `shouldBe` Right ([], [SLet "p" (TPtr (TArray (TyInt Signed W32) (Lit 3))) (AddrOf (Var "a"))], Lit 0)
    it "メソッド呼び出し e.len()" $
      parseSource "fn main() {\na.len()\n}" `shouldBe` Right ([], [], MethodCall (Var "a") "len" [])
    it "メソッド呼び出しは添字と同じ優先順位（&・*より強い）" $ do
      parseSource "fn main() {\n&a.len()\n}" `shouldBe` Right ([], [], AddrOf (MethodCall (Var "a") "len" []))
      parseSource "fn main() {\nf(x)[0].len()\n}" `shouldBe` Right ([], [], MethodCall (Index (Call "f" [Var "x"]) (Lit 0)) "len" [])
    it "&のない[T]はエラー" $
      parseSource "fn main() -> i64 {\nlet s: [i64] = a;\n0\n}" `shouldBe` Left "slice type must be used behind a reference: &[T]"
    it "スライスへのポインタ &&[T]（step058）" $
      parseSource "fn main() -> i64 {\nlet p: &&[i64] = a;\n0\n}" `shouldBe` Right ([], [SLet "p" (TPtr (TSlice (TyInt Signed W64))) (Var "a")], Lit 0)
    it "スライスのスライス &[&[T]]（step058）" $
      parseSource "fn main() -> i64 {\nlet p: &[&[i64]] = a;\n0\n}" `shouldBe` Right ([], [SLet "p" (TSlice (TSlice (TyInt Signed W64))) (Var "a")], Lit 0)
    it "スライスの配列 [&[T]; N]（step058）" $
      parseSource "fn main() -> i64 {\nlet p: [&[i64]; 2] = a;\n0\n}" `shouldBe` Right ([], [SLet "p" (TArray (TSlice (TyInt Signed W64)) (Lit 2)) (Var "a")], Lit 0)
    it "要素が配列のスライス &[[T; N]]" $
      parseSource "fn main() -> i64 {\nlet p: &[[i64; 2]] = a;\n0\n}" `shouldBe` Right ([], [SLet "p" (TSlice (TArray (TyInt Signed W64) (Lit 2))) (Var "a")], Lit 0)
    it "'.'の後に名前が無ければエラー" $
      parseSource "fn main() {\na.\n}" `shouldBe` Left "expected field name or method call after '.'"

  describe "スライス（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "&[T; N] から &[T] への変換は先頭アドレスと長さを積み、2スロットをストアする" $
      compileSource "fn main() -> usize {\nlet a = [1, 2, 3];\nlet s: &[i64] = &a;\ns.len()\n}"
        `shouldBe` Right
          ( [],
            TUsize,
            [ Push 1,
              Store W64 (-24),
              Push 2,
              Store W64 (-16),
              Push 3,
              Store W64 (-8),
              LoadAddr (-24),
              Push 3,
              Store W64 (-32),
              Store W64 (-40),
              Load W64 (-32),
              Label ".Lfn_end0"
            ]
          )
    it "スライスの仮引数は2つの引数の位置を使い、添字は実行時の長さで検査する" $
      compileSource "fn f(s: &[i32], i: usize) -> i32 {\ns[i]\n}\nfn main() -> i32 {\nlet a = [1i32, 2i32];\nf(&a, 1)\n}"
        `shouldBe` Right
          ( [ ( sym "f",
                TyInt Signed W32,
                [ StoreArg 0 W64 (-16),
                  StoreArg 1 W64 (-8),
                  StoreArg 2 W64 (-24),
                  Load W64 (-16),
                  Load W64 (-8),
                  Load W64 (-24),
                  IBoundsCheckDyn,
                  Push 4,
                  IMul W64,
                  IAdd W64,
                  LoadInd W32,
                  Label ".Lfn_end0"
                ]
              )
            ],
            TyInt Signed W32,
            [Push 1, Store W32 (-8), Push 2, Store W32 (-4), LoadAddr (-8), Push 2, Push 1, ICall (sym "f") 3 1, Label ".Lfn_end1"]
          )
    it "スライスを返す関数は戻り値の型を持ち、呼び出しは2スロットを返す" $ do
      let result = compileSource "fn id(s: &[bool]) -> &[bool] {\ns\n}\nfn main() -> bool {\nlet a = [true];\nid(&a)[0]\n}"
      fmap (\(fns, _, _) -> fns) result
        `shouldBe` Right [(sym "id", TSlice TBool, [StoreArg 0 W64 (-16), StoreArg 1 W64 (-8), Load W64 (-16), Load W64 (-8), Label ".Lfn_end0"])]
      fmap (\(_, _, is) -> ICall (sym "id") 2 2 `elem` is) result `shouldBe` Right True
    it "スライスを返す呼び出しの式文は2スロットを捨てる" $
      fmap (\(_, _, is) -> take 3 (drop 4 is)) (compileSource "fn id(s: &[i64]) -> &[i64] { s }\nfn main() {\nlet a = [1];\nid(&a);\n}")
        `shouldBe` Right [ICall (sym "id") 2 2, IPop, IPop]
    it "配列のlen()は要素数、任意の式のスライスのlen()はINipで長さだけを残す" $ do
      fmap (\(_, _, is) -> drop 4 is) (compileSource "fn main() -> usize {\nlet a = [1, 2];\na.len()\n}")
        `shouldBe` Right [Push 2, Label ".Lfn_end0"]
      fmap (\(_, _, is) -> drop 2 is) (compileSource "fn id(s: &[i64]) -> &[i64] { s }\nfn main() -> usize {\nlet a = [1];\nid(&a).len()\n}")
        `shouldBe` Right [LoadAddr (-8), Push 1, ICall (sym "id") 2 2, INip, Label ".Lfn_end1"]

  describe "スライス（codegen）" $ do
    it "スライスを返す関数は末尾で%rdxと%raxへ取り出す" $
      codegenMain [("f", TSlice (TyInt Signed W64), [Push 1, Push 2])] (TyInt Signed W64) []
        `shouldContain` "popq  %rdx\n    popq  %rax\n    leave\n    ret"
    it "2スロットを返す呼び出しは%raxと%rdxを積む" $
      codegenMain [] (TyInt Signed W64) [Push 1, Push 2, ICall "f" 2 2, IAdd W64] `shouldContain` "call  f\n    pushq %rax\n    pushq %rdx"
    it "IBoundsCheckDynは長さと添字を比べ、添字を積み直す" $
      codegenMain [] (TyInt Signed W64) [IBoundsCheckDyn]
        `shouldContain` "popq  %rax\n    popq  %rcx\n    cmpq  %rcx, %rax\n    jae   .Lindex_error\n    pushq %rax"
    it "INipは2段目を捨てる" $
      codegenMain [] (TyInt Signed W64) [INip] `shouldContain` "popq  %rax\n    addq  $8, %rsp\n    pushq %rax"

  describe "スライス（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "要素型が異なる配列へのポインタは変換できない" $
      compileSource "fn f(s: &[i64]) -> i64 { s[0] }\nfn main() -> i64 {\nlet a = [1i32];\nf(&a)\n}"
        `shouldBe` Left "type mismatch: expected &[i64], found &[i32; 1]"
    it "スライスから配列へのポインタへは変換できない" $
      compileSource "fn f(p: &[i64; 1]) -> i64 { p[0] }\nfn main() -> i64 {\nlet a = [1];\nlet s: &[i64] = &a;\nf(s)\n}"
        `shouldBe` Left "type mismatch: expected &[i64; 1], found &[i64]"
    it "&のない配列はスライスにならない" $
      compileSource "fn main() -> i64 {\nlet a = [1];\nlet s: &[i64] = a;\n0\n}" `shouldBe` Left "array cannot be used as a value: a"
    it "スライスどうしは == で比べられ、大小比較はできない（step077）" $ do
      compileSource "fn main() -> bool {\nlet a = [1];\nlet s: &[i64] = &a;\nlet t: &[i64] = &a;\ns == t\n}" `shouldBe` Right ()
      compileSource "fn main() -> bool {\nlet a = [1];\nlet s: &[i64] = &a;\nlet t: &[i64] = &a;\ns < t\n}" `shouldBe` Left "slices can only be compared with == and !="
    it "スライスのアドレスを取れる（step058）" $
      fmap (const ()) (compileSource "fn main() -> i64 {\nlet a = [1];\nlet s: &[i64] = &a;\nlet p = &s;\n0\n}") `shouldBe` Right ()
    it "mainはスライスを返せない" $
      compileSource "fn main() -> &[i64] {\nlet a = [1];\n&a\n}" `shouldBe` Left "invalid return type for main: &[i64]"
    it "staticのスライス（step059）" $
      fmap (const ()) (compileSource "static S: &[i64] = &T;\nstatic T: [i64; 1] = [1];\nfn main() -> i64 { 0 }") `shouldBe` Right ()
    it "ローカル配列から作ったスライスを返すとエラー" $
      compileSource "fn f() -> &[i64] { let a = [1, 2]; &a }\nfn main() -> i64 { 0 }" `shouldBe` Left "cannot return reference to local variable: a"
    it "スライスの添字はusize" $
      compileSource "fn f(s: &[i64], i: i32) -> i64 { s[i] }\nfn main() -> i64 { 0 }" `shouldBe` Left "type mismatch: expected usize, found i32"
    it "len以外のメソッドはエラー" $
      compileSource "fn main() -> usize {\nlet a = [1];\na.size()\n}" `shouldBe` Left "no method named size for type [i64; 1]"
    it "lenに引数を渡すとエラー" $
      compileSource "fn main() -> usize {\nlet a = [1];\na.len(1)\n}" `shouldBe` Left "wrong number of arguments for len: expected 0, found 1"
    it "配列・スライス以外のlenはエラー" $
      compileSource "fn main() -> usize {\nlet x = 1;\nx.len()\n}" `shouldBe` Left "no method named len for type i64"
    it "len()の型はusize" $
      compileSource "fn main() -> i64 {\nlet a = [1];\na.len()\n}" `shouldBe` Left "type mismatch: expected i64, found usize"

  describe "compile + codegen + gcc（スライスの結合テスト）" $ do
    it "長さの異なる配列を同じ関数に渡し、スライスを返す（step032の例）" $
      compileSourceAndRun "fn sum(s: &[i64]) -> i64 {\nlet t = 0;\nlet i = 0usize;\nwhile i < s.len() {\nt = t + s[i];\ni = i + 1;\n}\nt\n}\nfn longer(a: &[i64], b: &[i64]) -> &[i64] {\nif a.len() >= b.len() {\nreturn a;\n}\nb\n}\nfn main() -> i64 {\nlet x = [1, 2, 3];\nlet y = [10, 20, 30, 40, 50];\nlet s = longer(&x, &y);\nsum(&x) + sum(s) + s.len() as i64\n}" `shouldReturn` "161"
    it "スライス経由で配列の要素を書き換える" $
      compileSourceAndRun "fn fill(s: &[i32], v: i32) {\nlet i = 0usize;\nwhile i < s.len() {\ns[i] = v;\ni = i + 1;\n}\n}\nfn main() -> i32 {\nlet a = [0i32; 4];\nfill(&a, 7);\na[0] + a[3]\n}"
        `shouldReturn` "14"
    it "スライスの範囲外アクセスは実行時エラー" $
      compileSourceAndRunExit "fn get(s: &[i64], i: usize) -> i64 { s[i] }\nfn main() -> i64 {\nlet a = [1, 2];\nget(&a, 2)\n}"
        `shouldReturn` (ExitFailure 1, "index out of bounds")
    it "スライスを返す呼び出しの結果に添字・len()を使う" $
      compileSourceAndRun "fn pick(a: &[i64], b: &[i64], first: bool) -> &[i64] {\nif first {\nreturn a;\n}\nb\n}\nfn main() -> i64 {\nlet x = [1, 2];\nlet y = [10, 20, 30];\npick(&x, &y, false)[2] + pick(&x, &y, true).len() as i64 * 100\n}"
        `shouldReturn` "230"
    it "スライスの引数がレジスタとスタックにまたがっても受け渡せる" $
      compileSourceAndRun "fn f(a: i64, b: i64, c: i64, d: i64, e: i64, s: &[i32], t: &[i64]) -> i64 { s[1] as i64 + t[2] + s.len() as i64 * 100 + t.len() as i64 * 1000 + a + e }\nfn main() -> i64 {\nlet a = [1i32, 2i32];\nlet b = [5, 6, 7];\nf(1, 2, 3, 4, 5, &a, &b)\n}"
        `shouldReturn` "3215"
    it "式文で捨てる・式の途中（奇数深さ）で呼ぶ" $
      compileSourceAndRun "fn id(s: &[i64]) -> &[i64] { s }\nfn main() -> i64 {\nlet a = [4, 5];\nid(&a);\n1 + id(&a)[1] + id(&a).len() as i64\n}"
        `shouldReturn` "8"
    it "配列へのポインタの変数・staticの配列から変換する" $
      compileSourceAndRun "static T: [u32; 3] = [1, 2, 3];\nfn sum(s: &[u32]) -> u32 {\nlet t = 0u32;\nlet i = 0usize;\nwhile i < s.len() {\nt = t + s[i];\ni = i + 1;\n}\nt\n}\nfn main() -> u32 {\nlet p = &T;\nsum(p) + sum(&T)\n}"
        `shouldReturn` "12"
    it "スライスの変数へ代入し直す・配列と配列へのポインタのlen()" $
      compileSourceAndRun "fn main() -> usize {\nlet a = [1, 2, 3];\nlet b = [4, 5];\nlet s: &[i64] = &a;\nlet n = s.len();\ns = &b;\nlet p = &a;\nn * 1000 + s.len() * 100 + a.len() * 10 + p.len() + (*p).len() - 3\n}"
        `shouldReturn` "3233"
    it "スライスを受け取って再帰する" $
      compileSourceAndRun "fn sumfrom(s: &[i64], i: usize) -> i64 {\nif i >= s.len() {\nreturn 0;\n}\ns[i] + sumfrom(s, i + 1)\n}\nfn main() -> i64 {\nlet a = [1, 2, 3, 4];\nsumfrom(&a, 0)\n}"
        `shouldReturn` "10"
    it "importしたソースのpub fnにスライスを渡す"
      $ withSources
        [ ("main.sl", "import \"lib.sl\";\nfn main() -> i64 {\nlet a = [3, 4, 5];\ntotal(&a)\n}"),
          ("lib.sl", "pub fn total(s: &[i64]) -> i64 {\nlet t = 0;\nlet i = 0usize;\nwhile i < s.len() {\nt = t + s[i];\ni = i + 1;\n}\nt\n}")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "12\n"

  describe "ブロック式（parse）" $ do
    let parseSource src = splitMain <$> (tokenize src >>= parse)
    it "letの初期化式のブロック" $
      parseSource "fn main() -> i64 {\nlet x = { 1 };\nx\n}"
        `shouldBe` Right ([], [SLetInferred "x" (Block ([], Lit 1))], Var "x")
    it "fn本体の最後のブロックは末尾式になる" $
      parseSource "fn main() -> i64 {\nlet a = 1;\n{ a }\n}"
        `shouldBe` Right ([], [SLetInferred "a" (Lit 1)], Block ([], Var "a"))
    it "文の途中のブロックはブロック文になる" $
      parseSource "fn main() {\n{ let a = 1; }\nlet b = 2;\n}"
        `shouldBe` Right ([], [SExprWithBlock (Block ([SLetInferred "a" (Lit 1)], UnitLit)), SLetInferred "b" (Lit 2)], UnitLit)
    it "ネストしたブロックの値" $
      parseSource "fn main() -> i64 {\n{ let a = 1; { a } }\n}"
        `shouldBe` Right ([], [], Block ([SLetInferred "a" (Lit 1)], Block ([], Var "a")))
    it "二項演算の被演算子のブロック" $
      parseSource "fn main() -> i64 {\n1 + { 2 }\n}"
        `shouldBe` Right ([], [], Add (Lit 1) (Block ([], Lit 2)))
    it "ifの本体の最後のブロックは本体の末尾式になる" $
      parseSource "fn main() {\nif true { {} }\n}"
        `shouldBe` Right ([], [], If [(BoolLit True, ([], Block ([], UnitLit)))] Nothing)
    it "whileの本体の末尾式" $
      parseSource "fn main() {\nwhile false { 1 }\n}"
        `shouldBe` Right ([], [], While (BoolLit False) ([], Lit 1))
    it "ifの条件式の先頭のブロック" $
      parseSource "fn main() {\nif { true } {}\n}"
        `shouldBe` Right ([], [], If [(Block ([], BoolLit True), ([], UnitLit))] Nothing)
    it "文の先頭のブロックの後に二項演算子を続けるとエラー" $
      parseSource "fn main() -> i64 {\n{ 1 } + 2\n}" `shouldBe` Left "unexpected token: TPlus"
    it "ブロックの後に ; があれば値を捨てる式文になる" $
      parseSource "fn main() {\n{ 1 };\n}" `shouldBe` Right ([], [SExpr (Block ([], Lit 1))], UnitLit)
    it "閉じ括弧の無いブロック式はエラー" $
      parseSource "fn main() -> i64 {\nlet x = { 1;\nx\n}" `shouldSatisfy` isLeft

  describe "ブロック式（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "ブロック内の変数は宣言中の変数の領域より下に置く" $
      compileSource "fn main() -> i64 {\nlet x = { let a = 1; a + 1 };\nx\n}"
        `shouldBe` Right
          ( [],
            TyInt Signed W64,
            [ Push 1,
              Store W64 (-16),
              Load W64 (-16),
              Push 1,
              IAdd W64,
              Store W64 (-8),
              Load W64 (-8),
              Label ".Lfn_end0"
            ]
          )
    it "break/continue は JmpDrop になる" $
      compileSource "fn main() {\nwhile true {\nif false { continue; }\nbreak;\n}\n}"
        `shouldBe` Right
          ( [],
            TUnit,
            [ Label ".Lwhile_start1",
              Push 1,
              JmpIfZero ".Lwhile_end2",
              Push 0,
              JmpIfZero ".Lif_next4",
              JmpDrop ".Lwhile_start1",
              Jmp ".Lif_end3",
              Label ".Lif_next4",
              Label ".Lif_end3",
              JmpDrop ".Lwhile_end2",
              Jmp ".Lwhile_start1",
              Label ".Lwhile_end2",
              Push 0,
              Label ".Lfn_end0"
            ]
          )
    it "文の位置のブロックの末尾式 () は命令を出さない" $
      compileSource "fn main() {\n{ let a = 1; }\n{ () }\n}"
        `shouldBe` Right ([], TUnit, [Push 1, Store W64 (-8), Push 0, Label ".Lfn_end0"])

  describe "ブロック式（意味論エラー）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "文の途中のブロックの値が () でないとエラー" $
      compileSource "fn main() -> i64 {\n{ 1 }\nlet y = 2;\ny\n}"
        `shouldBe` Left "type mismatch: expected (), found integer literal"
    it "ifの本体の末尾式が () でないとエラー" $
      compileSource "fn main() {\nlet x = 1;\nif true { x }\n}"
        `shouldBe` Left "type mismatch: expected (), found i64"
    it "whileの本体の末尾式が () でないとエラー" $
      compileSource "fn main() {\nwhile false { 1i32 }\n}"
        `shouldBe` Left "type mismatch: expected (), found i32"
    it "ブロック内の変数はブロックの外から見えない" $
      compileSource "fn main() -> i64 {\nlet y = { let t = 1; t };\nt\n}"
        `shouldBe` Left "undeclared variable: t"
    it "ブロックの値と期待型が一致しないとエラー" $
      compileSource "fn main() -> i32 {\nlet x: i32 = { 1i64 };\nx\n}"
        `shouldBe` Left "type mismatch: expected i32, found i64"
    it "ブロック内の変数への参照を末尾式で返すとエラー" $
      compileSource "fn f() -> &i64 {\n{ let y = 1; &y }\n}\nfn main() {}"
        `shouldBe` Left "cannot return reference to local variable: y"
    it "ローカル変数への参照をブロック経由で return するとエラー" $
      compileSource "fn f() -> &i64 {\nlet x = 1;\nreturn { &x };\n}\nfn main() {}"
        `shouldBe` Left "cannot return reference to local variable: x"
    it "ローカル変数への参照をブロック経由で static に代入するとエラー" $
      compileSource "static P: &i64 = &Z;\nstatic Z: i64 = 0;\nfn main() {\nlet x = 1;\nP = { &x };\n}"
        `shouldBe` Left "cannot store reference to local variable in static: P"
    it "const の初期値にブロックは書けない" $
      compileSource "const N: i64 = { 1 };\nfn main() -> i64 {\nN\n}"
        `shouldBe` Left "initializer of N is not a constant expression"
    it "ブロックの外で break するとエラー" $
      compileSource "fn main() -> i64 {\n{ break; 1 }\n}"
        `shouldBe` Left "break used outside loop"

  describe "ブロック式（codegen）" $ do
    it "JmpDropは飛び先のラベルの深さまで捨ててからジャンプする" $
      codegenMain [] TUnit [Label ".Ls", Push 1, Push 2, JmpDrop ".Ls"]
        `shouldContain` "addq  $16, %rsp\n    jmp   .Ls"
    it "深さが同じならJmpDropは捨てずにジャンプする" $
      codegenMain [] TUnit [Label ".Ls", JmpDrop ".Ls", Push 0]
        `shouldContain` ".Ls:\n    jmp   .Ls"
    it "return の後のラベルでは深さを分岐元に戻し、呼び出しのパディングを誤らない" $ do
      let asm = codegenMain [] (TyInt Signed W64) [Push 1, JmpIfZero ".La", Push 5, Jmp ".Lend", Label ".La", ICall "g" 0 1, Label ".Lend"]
      asm `shouldContain` ".La:\n    call  g"

  describe "compile + codegen + gcc（ブロック式の結合テスト）" $ do
    it "ブロックの値をletと末尾式で使う" $
      compileSourceAndRun "fn main() -> i64 {\nlet x = 3;\nlet y = {\nlet t = x + 1;\nt * t\n};\ny + { let z = 2; z * 10 }\n}"
        `shouldReturn` "36"
    it "ブロックの型を末尾式から推論する（u32）" $
      compileSourceAndRun "fn main() -> u32 {\nlet y = { let a = 4000000000u32; a + 500000000 };\ny\n}"
        `shouldReturn` "205032704"
    it "ブロック内のシャドーイング" $
      compileSourceAndRun "fn main() -> i64 {\nlet x = 1;\nlet y = { let x = 10; x + 1 };\nx * 100 + y\n}"
        `shouldReturn` "111"
    it "実引数・二項演算の右辺のブロック（中で関数を呼ぶ）" $
      compileSourceAndRun "fn sq(v: i64) -> i64 {\nv * v\n}\nfn main() -> i64 {\nsq({ let t = 3; t + sq(1) }) + 1 + { let u = sq(2); u }\n}"
        `shouldReturn` "21"
    it "ブロック内のwhile" $
      compileSourceAndRun "fn main() -> i64 {\nlet s = {\nlet i = 0;\nlet t = 0;\nwhile i < 5 {\nt = t + i;\ni = i + 1;\n}\nt\n};\ns\n}"
        `shouldReturn` "10"
    it "fn本体の末尾のブロック・文の位置のブロック" $
      compileSourceAndRun "fn f() -> i64 {\nlet a = 1;\n{ a + 1 }\n}\nfn main() -> i64 {\nlet x = f();\n{ x = x + 1; }\n{\nlet y = { { x * 10 } };\nx = y;\n}\nx\n}"
        `shouldReturn` "30"
    it "式の途中のbreak/continueで積んだ値を捨てる（多数回繰り返してもスタックが漏れない）" $
      compileSourceAndRun "fn id(v: i64) -> i64 {\nv\n}\nfn main() -> i64 {\nlet i = 0;\nlet t = 0;\nwhile true {\ni = i + 1;\nt = t + id(1000) * { if i > 1000000 { break; } if i == i / 2 * 2 { continue; } id(1) };\n}\nt\n}"
        `shouldReturn` "500000000"
    it "式の途中のreturn" $
      compileSourceAndRun "fn f(x: i64) -> i64 {\n100 + { if x > 0 { return x; } 1 }\n}\nfn main() -> i64 {\nf(5) * 1000 + f(-1)\n}"
        `shouldReturn` "5101"
    it "スライスを返すブロック（&[T; N] から &[T] への変換）" $
      compileSourceAndRun "fn sum(s: &[i64]) -> i64 {\nlet t = 0;\nlet i = 0usize;\nwhile i < s.len() {\nt = t + s[i];\ni = i + 1;\n}\nt\n}\nfn main() -> i64 {\nlet a = [1, 2, 3];\nlet s: &[i64] = { let p = &a; p };\nsum(s) + sum({ &a })\n}"
        `shouldReturn` "12"
    it "配列のletの要素のブロックはストア済みの要素を壊さない" $
      compileSourceAndRun "fn main() -> i64 {\nlet a = [{ let p = 1; let q = 2; p + q }, 10, { let r = 3; let s = 4; let t = 5; r + s + t }];\na[0] * 100 + a[1] * 10 + a[2]\n}"
        `shouldReturn` "412"
    it "ブロックの値をmainで表示する（bool）" $
      compileSourceAndRun "fn main() -> bool {\n{ let a = 1; a == 1 }\n}"
        `shouldReturn` "true"

  describe "if・while 式（parse）" $ do
    let parseSource src = splitMain <$> (tokenize src >>= parse)
    it "letの初期化式のif" $
      parseSource "fn main() -> i64 {\nlet x = if true { 1 } else { 2 };\nx\n}"
        `shouldBe` Right ([], [SLetInferred "x" (If [(BoolLit True, ([], Lit 1))] (Just ([], Lit 2)))], Var "x")
    it "fn本体の最後のif（else if の連鎖）は末尾式になる" $
      parseSource "fn main() -> i64 {\nif true { 1 } else if false { 2 } else { 3 }\n}"
        `shouldBe` Right ([], [], If [(BoolLit True, ([], Lit 1)), (BoolLit False, ([], Lit 2))] (Just ([], Lit 3)))
    it "式の位置のifには二項演算子を続けられる" $
      parseSource "fn main() -> i64 {\nlet x = if true { 1 } else { 2 } + 3;\nx\n}"
        `shouldBe` Right ([], [SLetInferred "x" (Add (If [(BoolLit True, ([], Lit 1))] (Just ([], Lit 2))) (Lit 3))], Var "x")
    it "実引数のif" $
      parseSource "fn main() -> i64 {\nf(if true { 1 } else { 2 })\n}"
        `shouldBe` Right ([], [], Call "f" [If [(BoolLit True, ([], Lit 1))] (Just ([], Lit 2))])
    it "文の途中のif・whileは文になる" $
      parseSource "fn main() {\nif true {}\nwhile false {}\nlet a = 1;\n}"
        `shouldBe` Right
          ( [],
            [ SExprWithBlock (If [(BoolLit True, ([], UnitLit))] Nothing),
              SExprWithBlock (While (BoolLit False) ([], UnitLit)),
              SLetInferred "a" (Lit 1)
            ],
            UnitLit
          )
    it "letの初期化式のwhile" $
      parseSource "fn main() {\nlet u = while false {};\n}"
        `shouldBe` Right ([], [SLetInferred "u" (While (BoolLit False) ([], UnitLit))], UnitLit)
    it "fn本体の最後のwhileは末尾式になる" $
      parseSource "fn main() {\nwhile false {}\n}"
        `shouldBe` Right ([], [], While (BoolLit False) ([], UnitLit))
    it "深く入れ子にしたifの末尾式を読み直さずにパースする" $ do
      let n = 40 :: Int
          src = "fn main() {\n" ++ concat (replicate n "if true { ") ++ replicate n '}' ++ "\n}"
      parseSource src `shouldSatisfy` isRight
    it "文の先頭のifの後に二項演算子を続けるとエラー" $
      parseSource "fn main() -> i64 {\nif true { 1 } else { 2 } + 3\n}" `shouldBe` Left "unexpected token: TPlus"
    it "ifの後に ; があれば値を捨てる式文になる" $
      parseSource "fn main() {\nif true {};\n}" `shouldBe` Right ([], [SExpr (If [(BoolLit True, ([], UnitLit))] Nothing)], UnitLit)

  describe "if・while 式（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "値を返すifは各分岐で値を積んで合流する" $
      compileSource "fn main() -> i64 {\nif true { 1 } else { 2 }\n}"
        `shouldBe` Right
          ( [],
            TyInt Signed W64,
            [ Push 1,
              JmpIfZero ".Lif_next2",
              Push 1,
              Jmp ".Lif_end1",
              Label ".Lif_next2",
              Push 2,
              Label ".Lif_end1",
              Label ".Lfn_end0"
            ]
          )
    it "文の位置のifは値を積まない" $
      compileSource "fn main() {\nlet x = 1;\nif true { x = 2; }\nx = 3;\n}"
        `shouldBe` Right
          ( [],
            TUnit,
            [ Push 1,
              Store W64 (-8),
              Push 1,
              JmpIfZero ".Lif_next2",
              Push 2,
              Store W64 (-8),
              Jmp ".Lif_end1",
              Label ".Lif_next2",
              Label ".Lif_end1",
              Push 3,
              Store W64 (-8),
              Push 0,
              Label ".Lfn_end0"
            ]
          )
    it "値が () の末尾のifは、値を積まないifの後に () を1つ積む" $
      compileSource "fn main() {\nif true {}\n}"
        `shouldBe` Right
          ( [],
            TUnit,
            [Push 1, JmpIfZero ".Lif_next2", Jmp ".Lif_end1", Label ".Lif_next2", Label ".Lif_end1", Push 0, Label ".Lfn_end0"]
          )

  describe "if・while 式（意味論エラー）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "elseの無いifの値を () 以外として使うとエラー" $
      compileSource "fn main() -> i64 {\nlet x: i64 = if true { 1 };\nx\n}"
        `shouldBe` Left "type mismatch: expected i64, found ()"
    it "elseの無いifの型は () と推論され、分岐の値が () でないとエラー" $
      compileSource "fn main() -> i64 {\nlet x = if true { 1 };\n0\n}"
        `shouldBe` Left "type mismatch: expected (), found integer literal"
    it "分岐の型が期待型と一致しないとエラー" $
      compileSource "fn main() -> i32 {\nlet x: i32 = if true { 1i64 } else { 2 };\nx\n}"
        `shouldBe` Left "type mismatch: expected i32, found i64"
    it "推論で分岐の型が一致しないとエラー" $
      compileSource "fn main() -> i64 {\nlet x = if true { 1i64 } else { 2i32 };\nx\n}"
        `shouldBe` Left "type mismatch: i64 and i32"
    it "whileの値を () 以外として使うとエラー" $
      compileSource "fn main() -> i64 {\nlet x: i64 = while false {};\nx\n}"
        `shouldBe` Left "type mismatch: expected i64, found ()"
    it "() 以外を返すfnの最後のwhileはエラー" $
      compileSource "fn main() -> i64 {\nwhile true { return 1; }\n}"
        `shouldBe` Left "type mismatch: expected i64, found ()"
    it "文の途中のifの値が () でないとエラー" $
      compileSource "fn main() -> i64 {\nif true { 1 } else { 2 }\nlet y = 2;\ny\n}"
        `shouldBe` Left "type mismatch: expected (), found integer literal"
    it "if式の条件がboolでないとエラー" $
      compileSource "fn main() -> i64 {\nif 1 { 1 } else { 2 }\n}"
        `shouldBe` Left "type mismatch: expected bool, found integer literal"
    it "const の初期値にifは書けない" $
      compileSource "const N: i64 = if true { 1 } else { 2 };\nfn main() -> i64 {\nN\n}"
        `shouldBe` Left "initializer of N is not a constant expression"
    it "ifの分岐からローカル変数への参照を返すとエラー" $
      compileSource "static Z: i64 = 0;\nfn f(c: bool) -> &i64 {\nlet x = 1;\nif c { &Z } else { &x }\n}\nfn main() {}"
        `shouldBe` Left "cannot return reference to local variable: x"

  describe "compile + codegen + gcc（if・while 式の結合テスト）" $ do
    it "if式・while式・単独のif/while" $
      compileSourceAndRun "fn sign(x: i64) -> i64 {\nif x < 0 { -1 } else if x == 0 { 0 } else { 1 }\n}\nfn count(n: i64) {\nlet i = 0;\nwhile i < n { i = i + 1; }\n}\nfn main() -> i64 {\nlet a = if sign(-5) < 0 { 10 } else { 20 };\nlet i = 0;\nwhile i < 3 { i = i + 1; }\nif i == 3 { a = a + 1; }\nlet u: () = while false {};\ncount(i);\na + i\n}"
        `shouldReturn` "14"
    it "if式の中のbreak/continueで積んだ値を捨てる（多数回繰り返してもスタックが漏れない）" $
      compileSourceAndRun "fn main() -> i64 {\nlet i = 0;\nlet t = 0;\nwhile true {\ni = i + 1;\nt = t + 100 + if i > 1000000 { break; 0 } else if i == i / 2 * 2 { continue; 0 } else { 1 };\n}\nt\n}"
        `shouldReturn` "50500000"
    it "if式の中のreturn" $
      compileSourceAndRun "fn f(x: i64) -> i64 {\n100 + if x > 0 { return x; 0 } else { 1 }\n}\nfn main() -> i64 {\nf(5) * 1000 + f(-1)\n}"
        `shouldReturn` "5101"
    it "実引数・二項演算の右辺のif（分岐の中で関数を呼ぶ）" $
      compileSourceAndRun "fn sq(v: i64) -> i64 {\nv * v\n}\nfn main() -> i64 {\nlet c = 3;\n1 + sq(if c > 2 { sq(2) } else { 0 }) + if c < 2 { 0 } else { sq(c) }\n}"
        `shouldReturn` "26"
    it "スライスを返すif（分岐ごとに &[T; N] から &[T] へ変換する）" $
      compileSourceAndRun "fn sum(s: &[i64]) -> i64 {\nlet t = 0;\nlet i = 0usize;\nwhile i < s.len() {\nt = t + s[i];\ni = i + 1;\n}\nt\n}\nfn main() -> i64 {\nlet a = [1, 2, 3];\nlet b = [10, 20];\nlet c = true;\nlet s: &[i64] = if c { &a } else { &b };\nsum(s) + sum(if c { &b } else { &a })\n}"
        `shouldReturn` "36"
    it "i32を返すif" $
      compileSourceAndRun "fn main() -> i32 {\nlet x = 5i32;\nlet y = if x > 3 { x * 2 } else { -x };\ny\n}"
        `shouldReturn` "10"
    it "u32を返すif" $
      compileSourceAndRun "fn main() -> u32 {\nlet c = false;\nif c { 1u32 } else { 4000000000 }\n}"
        `shouldReturn` "4000000000"
    it "boolを返すif" $
      compileSourceAndRun "fn main() -> bool {\nlet n = 7;\nif n < 0 { false } else if n == n / 2 * 2 { false } else { true }\n}"
        `shouldReturn` "true"
    it "再帰関数の本体のif式" $
      compileSourceAndRun "fn fib(n: i64) -> i64 {\nif n < 2 { n } else { fib(n - 1) + fib(n - 2) }\n}\nfn main() -> i64 {\nfib(20)\n}"
        `shouldReturn` "6765"
    it "ネストしたif式" $
      compileSourceAndRun "fn g(a: i64, b: i64) -> i64 {\nif a > 0 { if b > 0 { 1 } else { 2 } } else { if b > 0 { 3 } else { 4 } }\n}\nfn main() -> i64 {\ng(1, 1) * 1000 + g(1, -1) * 100 + g(-1, 1) * 10 + g(-1, -1)\n}"
        `shouldReturn` "1234"
    it "() を返すfnの最後のif・while" $
      compileSourceAndRun "fn bump(p: &i64) {\nif *p < 10 { *p = *p + 1; }\n}\nfn count(p: &i64) {\nwhile *p < 5 { *p = *p + 1; }\n}\nfn main() -> i64 {\nlet x = 0;\ncount(&x);\nbump(&x);\nx\n}"
        `shouldReturn` "6"

  describe "配列の長さの const（parse）" $ do
    let parseSource src = splitMain <$> (tokenize src >>= parse)
        parseProgram src = tokenize src >>= parse
    it "配列型の長さに const を書ける" $
      parseSource "fn main() {\nlet a: [i64; N] = [0; N];\n}"
        `shouldBe` Right ([], [SLet "a" (TArray (TyInt Signed W64) (Var "N")) (ArrayRepeat (Lit 0) (Var "N"))], UnitLit)
    it "長さに式を書ける" $
      parseSource "fn main() {\nlet a: [i64; N + 1] = [0; 2 * N];\n}"
        `shouldBe` Right ([], [SLet "a" (TArray (TyInt Signed W64) (Add (Var "N") (Lit 1))) (ArrayRepeat (Lit 0) (Mul (Lit 2) (Var "N")))], UnitLit)
    it "配列へのポインタの仮引数の長さに const を書ける" $
      map (\(FnDecl _ _ params _ _) -> params) . progFns <$> parseProgram "fn f(p: &[bool; N]) {}"
        `shouldBe` Right [[("p", TPtr (TArray TBool (Var "N")))]]
    it "staticの型と初期値の長さに const を書ける" $
      progGlobals <$> parseProgram "static T: [i32; N] = [0; N];"
        `shouldBe` Right [GlobalDecl Private GStatic "T" (TArray (TyInt Signed W32) (Var "N")) (ArrayRepeat (Lit 0) (Var "N"))]
    it "リテラルの長さ0はパース時のエラー" $
      parseSource "fn main() {\nlet a = [1; 0];\n}" `shouldBe` Left "array length must be at least 1"
    it "長さの後に]が無いとエラー" $
      parseSource "fn main() {\nlet a: [i64; 3 = [0; 3];\n}" `shouldBe` Left "expected ']' after array length"
    it "繰り返し配列リテラルの長さの後に]が無いとエラー" $
      parseSource "fn main() {\nlet a = [0; N;\n}" `shouldBe` Left "expected ']' after array length"

  describe "配列の長さの const（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        compileStatics src = cmStatics <$> (tokenize src >>= parse >>= compile testModule noImports)
    it "constの長さは同じ値のリテラルの長さと同じ命令列になる" $
      compileSource "const N: usize = 3;\nfn main() -> i64 {\nlet a: [i64; N] = [7; N];\na[1] + a.len() as i64\n}"
        `shouldBe` compileSource "fn main() -> i64 {\nlet a: [i64; 3] = [7; 3];\na[1] + a.len() as i64\n}"
    it "長さの定数式をコンパイル時に評価する" $
      compileSource "const N: usize = 4;\nfn main() -> i64 {\nlet a: [i32; 2 * N - 1] = [1; (N as i64 + 3) as usize];\na.len() as i64\n}"
        `shouldBe` compileSource "fn main() -> i64 {\nlet a: [i32; 7] = [1; 7];\na.len() as i64\n}"
    it "型注釈の無いletの[e; N]の長さも評価する" $
      compileSource "const N: usize = 2;\nfn main() -> i64 {\nlet a = [5; N];\na.len() as i64\n}"
        `shouldBe` compileSource "fn main() -> i64 {\nlet a = [5; 2];\na.len() as i64\n}"
    it "ブロックの中のletの長さもconstで書ける" $
      compileSource "const N: usize = 2;\nfn main() -> i64 {\n{ let a: [i64; N] = [1; N]; a[0] }\n}"
        `shouldBe` compileSource "fn main() -> i64 {\n{ let a: [i64; 2] = [1; 2]; a[0] }\n}"
    it "シグネチャの長さをconstで書ける" $
      compileSource "const N: usize = 2;\nfn f(p: &[i64; N]) -> i64 { p[1] }\nfn main() -> i64 {\nlet a: [i64; 2] = [1, 2];\nf(&a)\n}"
        `shouldBe` compileSource "fn f(p: &[i64; 2]) -> i64 { p[1] }\nfn main() -> i64 {\nlet a: [i64; 2] = [1, 2];\nf(&a)\n}"
    it "[i64; N]と[i64; 4]は同じ型" $
      compileSource "const N: usize = 4;\nfn main() -> i64 {\nlet a: [i64; N] = [0; 4];\nlet p: &[i64; 4] = &a;\np[3]\n}" `shouldSatisfy` isRight
    it "staticの型と初期値の長さをconstで書ける" $
      compileStatics "const N: usize = 3;\nstatic T: [i32; N + 1] = [9; N + 1];\nfn main() {}"
        `shouldBe` Right [(sym "T", 4, [SRepeat 4 [SVal W32 (SInt 9)]])]
    it "externの宣言の長さをconstで書ける" $
      compileSource "const N: usize = 2;\nextern \"C\" { fn g(p: &[i64; N]) -> i64; }\nfn main() -> i64 {\nlet a: [i64; 2] = [1, 2];\ng(&a)\n}" `shouldSatisfy` isRight

  describe "配列の長さの const（意味論エラー）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "長さの型がusizeでないとエラー" $
      compileSource "const K: i64 = 3;\nfn main() -> i64 {\nlet a: [i64; K] = [0; 3];\n0\n}" `shouldBe` Left "type mismatch: expected usize, found i64"
    it "ローカル変数は長さに使えない" $
      compileSource "fn main() -> i64 {\nlet n: usize = 3;\nlet a: [i64; n] = [0; 3];\n0\n}" `shouldBe` Left "array length must be a constant expression"
    it "仮引数は長さに使えない" $
      compileSource "fn f(n: usize) -> i64 {\nlet a = [0; n];\n0\n}\nfn main() -> i64 { f(1) }" `shouldBe` Left "array length must be a constant expression"
    it "staticは長さに使えない" $
      compileSource "static S: usize = 3;\nfn main() -> i64 {\nlet a: [i64; S] = [0; 3];\n0\n}" `shouldBe` Left "array length must be a constant expression"
    it "staticの型の長さにもstaticは使えない" $
      compileSource "static S: usize = 3;\nstatic T: [i64; S] = [0; 3];\nfn main() {}" `shouldBe` Left "array length must be a constant expression"
    it "fnの呼び出しは長さに使えない" $
      compileSource "fn n() -> usize { 3 }\nfn main() -> i64 {\nlet a: [i64; n()] = [0; 3];\n0\n}" `shouldBe` Left "array length must be a constant expression"
    it "未宣言の名前はエラー" $
      compileSource "fn main() -> i64 {\nlet a: [i64; X] = [0; 3];\n0\n}" `shouldBe` Left "undeclared variable: X"
    it "シグネチャの長さの未宣言の名前もエラー" $
      compileSource "fn f(p: &[i64; X]) {}\nfn main() {}" `shouldBe` Left "undeclared variable: X"
    it "長さの値が0だとエラー" $
      compileSource "const N: usize = 4;\nfn main() -> i64 {\nlet a: [i64; N - 4] = [0; 1];\n0\n}" `shouldBe` Left "array length must be at least 1"
    it "長さの定数式のゼロ除算はエラー" $
      compileSource "const N: usize = 4;\nfn main() -> i64 {\nlet a: [i64; N / 0] = [0; 1];\n0\n}" `shouldBe` Left "division by zero in constant expression: array length"
    it "型の長さと[e; N]の長さが違うとエラー" $
      compileSource "const N: usize = 2;\nfn main() -> i64 {\nlet a: [i64; 3] = [0; N];\n0\n}" `shouldBe` Left "array length mismatch: expected 3, found 2"
    it "staticの型の長さと[e; N]の長さが違うとエラー" $
      compileSource "const N: usize = 2;\nstatic T: [i64; N] = [1; N + 1];\nfn main() {}" `shouldBe` Left "array length mismatch: expected 2, found 3"
    it "constの型に配列は使えない（長さがconstでも）" $
      compileSource "const N: usize = 2;\nconst A: [i64; N] = 0;\nfn main() {}" `shouldBe` Left "invalid type for constant: A"

  describe "compile + codegen + gcc（配列の長さの const の結合テスト）" $ do
    it "step041の例（const の長さの let・static・シグネチャ）" $
      compileSourceAndRun
        "const N: usize = 4;\nstatic BUF: [i64; N + 1] = [0; N + 1];\nfn sum(p: &[i64; N]) -> i64 {\nlet t = 0;\nlet i = 0usize;\nwhile i < N { t = t + p[i]; i = i + 1; }\nt\n}\nfn main() -> i64 {\nlet a: [i64; N] = [1; N];\nBUF[N] = 100;\nsum(&a) + BUF[N] + BUF.len() as i64\n}"
        `shouldReturn` "109"
    it "定数式の長さの配列の要素を読み書きする" $
      compileSourceAndRun "const N: usize = 3;\nfn main() -> i64 {\nlet a = [2; 2 * N];\na[5] = 10;\na[0] + a[5] + a.len() as i64\n}"
        `shouldReturn` "18"
    it "constの長さの配列の範囲外アクセスは実行時エラー" $
      compileSourceAndRunExit "const N: usize = 2;\nfn main() -> i64 {\nlet a: [i64; N] = [1; N];\nlet i = N;\na[i]\n}"
        `shouldReturn` (ExitFailure 1, "index out of bounds")

  describe "配列の長さの const（Driver）" $ do
    it "fn本体の長さにはimportしたconstを使える"
      $ withSources
        [ ("main.sl", "import \"util.sl\";\nfn main() -> i64 {\nlet a: [i64; SIZE] = [5; SIZE];\ntotal(&a)\n}"),
          ("util.sl", "pub const SIZE: usize = 3;\npub fn total(p: &[i64; SIZE]) -> i64 { p[0] + p[1] + p[2] }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "15\n"
    it "import先のシグネチャの長さはimport先のconstで解決する"
      $ withSources
        [ ("main.sl", "import \"util.sl\";\nfn main() -> i64 {\nlet a: [i64; 2] = [3, 4];\ntotal(&a)\n}"),
          ("util.sl", "const N: usize = 2;\npub fn total(p: &[i64; N]) -> i64 { p[0] * p[1] }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "12\n"
    it "シグネチャの長さにimportしたconstは使えない"
      $ withSources
        [ ("main.sl", "import \"util.sl\";\nfn f(p: &[i64; SIZE]) -> i64 { p[0] }\nfn main() -> i64 { 0 }"),
          ("util.sl", "pub const SIZE: usize = 3;")
        ]
      $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing)
        result `shouldBe` Left (dir </> "main.sl: undeclared variable: SIZE")
    it "staticの型の長さにimportしたconstは使えない"
      $ withSources
        [ ("main.sl", "import \"util.sl\";\nstatic T: [i64; SIZE] = [0; 3];\nfn main() -> i64 { 0 }"),
          ("util.sl", "pub const SIZE: usize = 3;")
        ]
      $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing)
        result `shouldBe` Left (dir </> "main.sl: undeclared variable: SIZE")
    it "import先のシグネチャの長さの評価エラーはそのソース名を前置する"
      $ withSources
        [ ("main.sl", "import \"util.sl\";\nfn main() -> i64 { 0 }"),
          ("util.sl", "pub fn f(p: &[i64; M]) {}")
        ]
      $ \dir -> do
        result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing)
        result `shouldBe` Left (dir </> "util.sl: undeclared variable: M")

  describe "ソースの文字コード（tokenize）" $ do
    it "ASCII以外の文字の識別子はエラー（コードポイントも示す）" $
      tokenize "let あ = 1;" `shouldBe` Left "unexpected character: あ (U+3042)"
    it "英字の後のASCII以外の文字もエラー" $
      tokenize "let xé = 1;" `shouldBe` Left "unexpected character: é (U+00E9)"
    it "全角空白はエラー" $
      tokenize "1\x3000+ 2" `shouldBe` Left "unexpected character: \x3000 (U+3000)"
    it "Unicodeの数字は整数リテラルにならない" $
      tokenize "１" `shouldBe` Left "unexpected character: １ (U+FF11)"
    it "ASCIIの空白（タブ・復帰・改ページ・垂直タブ）は読み飛ばす" $
      tokenize "1\t+\r\n2\f\v" `shouldBe` Right [TInt 1, TPlus, TInt 2]
    it "文字列リテラルの中にはASCII以外の文字を書ける" $
      tokenize "import \"日本語/a.sl\";" `shouldBe` Right [TImport, TString "日本語/a.sl", TSemicolon]

  describe "ソースの文字コード（Driver）" $ do
    -- ソースはバイト列で書き出し、ロケールによる符号化を経ないようにする
    let withByteSources files action =
          withSystemTempDirectory "hs042" $ \dir -> do
            mapM_
              ( \(path, bytes) -> do
                  createDirectoryIfMissing True (takeDirectory (dir </> path))
                  BS.writeFile (dir </> path) bytes
              )
              files
            action dir
        utf8 = TE.encodeUtf8 . T.pack
    it "UTF-8として正しくないバイト列はエラー" $
      withByteSources [("main.sl", utf8 "fn main() -> i64 { " <> BS.pack [0xff] <> utf8 " 1 }")] $
        \dir -> do
          result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing)
          result `shouldBe` Left (dir </> "main.sl: invalid UTF-8 in source file")
    it "-pでもUTF-8として正しくないバイト列（SJISの「あ」）はエラー" $
      withByteSources [("main.sl", BS.pack [0x82, 0xa0])] $
        \dir -> do
          result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.slp") ParseOnly Nothing)
          result `shouldBe` Left (dir </> "main.sl: invalid UTF-8 in source file")
    it "先頭のBOMは読み飛ばす" $
      withByteSources [("main.sl", BS.pack [0xef, 0xbb, 0xbf] <> utf8 "fn main() -> i64 { 7 }")] $
        \dir -> do
          build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
          readProcess (dir </> "prog") [] "" `shouldReturn` "7\n"
    it "CRLFはLFにそろえる（文字列リテラルの改行・行の継続。step070）" $
      -- 文字列は "a\n b" + "cd" で、エスケープの \r\n は置き換えない
      withByteSources [("main.sl", utf8 "fn main() -> &str {\r\n\"a\r\n bc\\\r\n  \r\n  d\\r\\n\"\r\n}\r\n")] $
        \dir -> do
          build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing) `shouldReturn` Right ()
          asm <- readFile (dir </> "main.s")
          asm `shouldContain` ".byte 97, 10, 32, 98, 99, 100, 13, 10, 0"
    it "先頭以外のBOMはエラー" $
      withByteSources [("main.sl", utf8 "fn main() -> i64 {\xFEFF 7 }")] $
        \dir -> do
          result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing)
          result `shouldBe` Left (dir </> "main.sl: unexpected character: \xFEFF (U+FEFF)")
    it "ASCII以外の識別子のエラーにはファイル名を前置する" $
      withByteSources [("main.sl", utf8 "fn あ() {}\nfn main() {}")] $
        \dir -> do
          result <- build (BuildOpts [dir </> "main.sl"] (dir </> "main.s") AsmOnly Nothing)
          result `shouldBe` Left (dir </> "main.sl: unexpected character: あ (U+3042)")
    it "日本語のディレクトリにあるソースをimportできる"
      $ withByteSources
        [ ("main.sl", utf8 "import \"日本語/lib.sl\";\nfn main() -> i64 { f() }"),
          ("日本語/lib.sl", utf8 "pub fn f() -> i64 { 5 }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "5\n"

  describe "u8（tokenize/parse）" $ do
    let u8 = TyInt Unsigned W8
    it "型サフィックスu8" $
      tokenize "97u8" `shouldBe` Right [TIntSuffixed 97 u8]
    it "u8の後が識別子の構成文字ならエラー" $
      tokenize "1u8x" `shouldBe` Left "invalid suffix for integer literal: u8x"
    it "バイトリテラルはu8の整数リテラルになる" $
      tokenize "b'a'" `shouldBe` Right [TIntSuffixed 97 u8]
    it "バイトリテラルのエスケープ" $
      tokenize "b'\\n' b'\\r' b'\\t' b'\\\\' b'\\'' b'\"' b'\\0' b'\\x41' b'\\xff' b'\"'"
        `shouldBe` Right (map (`TIntSuffixed` u8) [10, 13, 9, 92, 39, 34, 0, 65, 255, 34])
    it "bで始まる識別子は従来どおり" $
      tokenize "b ba" `shouldBe` Right [TIdent "b", TIdent "ba"]
    it "2文字以上のバイトリテラルはエラー" $
      tokenize "b'ab'" `shouldBe` Left "invalid byte literal"
    it "空のバイトリテラルはエラー" $
      tokenize "b''" `shouldBe` Left "invalid byte literal"
    it "閉じていないバイトリテラルはエラー" $
      tokenize "b'a" `shouldBe` Left "invalid byte literal"
    it "バイトリテラルのASCII以外の文字はエラー" $
      tokenize "b'あ'" `shouldBe` Left "non-ASCII character in byte literal"
    it "未知のエスケープはエラー" $
      tokenize "b'\\q'" `shouldBe` Left "unknown escape sequence: \\q"
    it "\\xの後が2桁の16進でないとエラー" $
      tokenize "b'\\x4'" `shouldBe` Left "invalid \\x escape"
    it "u8の型注釈とバイトリテラルをパースする" $
      splitMain <$> (tokenize "fn main() {\nlet x: u8 = b'a';\n}" >>= parse)
        `shouldBe` Right ([], [SLet "x" (TyInt Unsigned W8) (LitTyped 97 u8)], UnitLit)

  describe "u8（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        compileStatics src = cmStatics <$> (tokenize src >>= parse >>= compile testModule noImports)
        u8 = TyInt Unsigned W8
    it "u8の加算は32bitで計算し、IZext8で8bitに揃える" $
      compileSource "fn main() -> u8 {\n1u8 + 2u8\n}"
        `shouldBe` Right ([], u8, [Push 1, Push 2, IAdd W32, IZext8, Label ".Lfn_end0"])
    it "u8の減算・乗算もIZext8で揃える" $
      compileSource "fn main() -> u8 {\n1u8 - 2u8 * 3u8\n}"
        `shouldBe` Right ([], u8, [Push 1, Push 2, Push 3, IMul W32, IZext8, ISub W32, IZext8, Label ".Lfn_end0"])
    it "u8の除算はIDivU W32" $
      compileSource "fn main() -> u8 {\n7u8 / 2u8\n}"
        `shouldBe` Right ([], u8, [Push 7, Push 2, IDivU W32, Label ".Lfn_end0"])
    it "u8の大小比較は符号なし比較命令を使う" $
      compileSource "fn main() -> bool {\n1u8 < 2u8\n}"
        `shouldBe` Right ([], TBool, [Push 1, Push 2, ICmpLtU, Label ".Lfn_end0"])
    it "u8の変数は1バイトで格納する" $
      compileSource "fn main() -> u8 {\nlet x: u8 = 5;\nx\n}"
        `shouldBe` Right ([], u8, [Push 5, Store W8 (-1), Load W8 (-1), Label ".Lfn_end0"])
    it "u8の配列の要素は1バイトずつ詰めて置く" $
      compileSource "fn main() -> i64 {\nlet a: [u8; 3] = [1, 2, 3];\nlet y: i64 = 4;\ny\n}"
        `shouldBe` Right ([], TyInt Signed W64, [Push 1, Store W8 (-3), Push 2, Store W8 (-2), Push 3, Store W8 (-1), Push 4, Store W64 (-11), Load W64 (-11), Label ".Lfn_end0"])
    it "as u8は下位8bitに切り詰める" $
      compileSource "fn main() -> u8 {\nlet x: i64 = 300;\nx as u8\n}"
        `shouldBe` Right ([], u8, [Push 300, Store W64 (-8), Load W64 (-8), IZext8, Label ".Lfn_end0"])
    it "u8から64bitへのキャストは命令不要" $
      compileSource "fn main() -> i64 {\nlet x: u8 = 5;\nx as i64\n}"
        `shouldBe` Right ([], TyInt Signed W64, [Push 5, Store W8 (-1), Load W8 (-1), Label ".Lfn_end0"])
    it "u8のconstは8bitでラップアラウンドする" $
      compileSource "const C: u8 = 200 + 100;\nfn main() -> u8 { C }"
        `shouldBe` Right ([], u8, [Push 44, Label ".Lfn_end0"])
    it "u8のstaticの配列" $
      compileStatics "static T: [u8; 3] = [1, 2, 255];\nfn main() {}"
        `shouldBe` Right [flat (sym "T") W8 ([SInt 1, SInt 2, SInt 255])]
    it "u8を返すCの関数の戻り値はIZext8で揃える" $
      compileSource "extern \"C\" { fn g() -> u8; }\nfn main() -> u8 { g() }"
        `shouldBe` Right ([], u8, [ICall "g" 0 1, IZext8, Label ".Lfn_end0"])

  describe "u8（意味論エラー）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "範囲外の型なしリテラルはエラー" $
      compileSource "fn main() -> u8 {\nlet x: u8 = 256;\nx\n}" `shouldBe` Left "literal out of range for u8: 256"
    it "範囲外の型付きリテラルはエラー" $
      compileSource "fn main() -> u8 { 300u8 }" `shouldBe` Left "literal out of range for u8: 300"
    it "u8との比較の範囲外のリテラルはエラー" $
      compileSource "fn main() -> bool {\nlet x: u8 = 1;\nx == 300\n}" `shouldBe` Left "literal out of range for u8: 300"
    it "u8の配列の範囲外の要素はエラー" $
      compileSource "fn main() -> u8 {\nlet a: [u8; 2] = [1, 256];\na[0]\n}" `shouldBe` Left "literal out of range for u8: 256"
    it "u8のconstの範囲外のリテラルはエラー" $
      compileSource "const C: u8 = 1000;\nfn main() -> u8 { C }" `shouldBe` Left "literal out of range for u8: 1000"
    it "u8の単項マイナスはエラー" $
      compileSource "fn main() -> u8 {\nlet x: u8 = 1;\n-x\n}" `shouldBe` Left "cannot apply unary minus to unsigned type u8"
    it "u8とi32の混在はエラー（暗黙の型変換は行わない）" $
      compileSource "fn main() -> u8 {\nlet x: u8 = 1;\nx + 1i32\n}" `shouldBe` Left "type mismatch: expected u8, found i32"
    it "u8とu32の混在はエラー" $
      compileSource "fn main() -> u32 {\nlet x: u8 = 1;\nlet y: u32 = x;\ny\n}" `shouldBe` Left "type mismatch: expected u32, found u8"

  describe "u8（VM・codegen）" $ do
    it "VMのLoad/Store W8は下位8bitをゼロ拡張する" $
      run [Push 300, Store W8 (-1), Load W8 (-1)] `shouldBe` Right 44
    it "VMで32bitの加算の後にIZext8で8bitへラップする" $
      run [Push 250, Push 10, IAdd W32, IZext8] `shouldBe` Right 4
    it "Load W8はmovzbqでゼロ拡張して読む" $
      codegenMain [] (TyInt Unsigned W8) [Push 1, Store W8 (-1), Load W8 (-1)] `shouldContain` "movzbq -1(%rbp), %rax"
    it "Store W8はmovbで書く" $
      codegenMain [] (TyInt Unsigned W8) [Push 1, Store W8 (-1), Load W8 (-1)] `shouldContain` "movb  %al, -1(%rbp)"
    it "StoreInd W8・LoadInd W8" $ do
      let asm = codegenMain [] (TyInt Unsigned W8) [Push 1, Store W8 (-1), Push 2, LoadAddr (-1), StoreInd W8, LoadAddr (-1), LoadInd W8]
      asm `shouldContain` "movb  %al, (%rcx)"
      asm `shouldContain` "movzbq (%rax), %rax"
    it "u8の仮引数はレジスタの下位8bitからストアする" $
      codegen [] [] [("f", TyInt Unsigned W8, [StoreArg 0 W8 (-1), Load W8 (-1)])] Nothing `shouldContain` "movb  %dil, -1(%rbp)"
    it "u8のstaticは.byteで置く" $
      codegen [] [flat "T" W8 ([SInt 1, SInt 255])] [] Nothing `shouldContain` ".byte 1, 255"
    it "mainのu8の戻り値は%uで表示する" $
      codegenMain [] (TyInt Unsigned W8) [Push 1] `shouldContain` ".LfmtU32(%rip)"

  describe "compile + codegen + gcc（u8 の結合テスト）" $ do
    it "step043の例（配列・ラップアラウンド・除算・バイトリテラル）" $
      compileSourceAndRun "fn main() -> u8 {\nlet a: [u8; 4] = [b'a', b'b', b'c', 200];\nlet x = a[3] + 100u8;\nlet c: u8 = 255;\nx + c / 5 - b'a' + 97\n}"
        `shouldReturn` "95"
    it "mainのu8の戻り値" $
      compileSourceAndRun "fn main() -> u8 { 255 }" `shouldReturn` "255"
    it "u8の配列の要素の書き込みと読み出し" $
      compileSourceAndRun "fn main() -> u8 {\nlet a = [0u8; 4];\na[3] = 255;\na[2] = a[3] / 2u8;\na[3] + 1 + a[2]\n}" `shouldReturn` "127"
    it "staticのu8の配列と、8個のu8の引数（7個目以降はスタック渡し）" $
      compileSourceAndRun
        "static T: [u8; 3] = [1, 2, 255];\nstatic B: u8 = 7;\nfn f(a: u8, b: u8, c: u8, d: u8, e: u8, g: u8, h: u8, i: u8) -> u8 { a + b + c + d + e + g + h + i }\nfn main() -> u64 { T[2] = T[2] + B; f(1, 2, 3, 4, 5, 6, 7, T[2]) as u64 * 1000 + T.len() as u64 }"
        `shouldReturn` "34003"
    it "&u8経由の書き込みとキャスト" $
      compileSourceAndRun "fn main() -> i32 {\nlet x: u8 = 250;\nlet p = &x;\n*p = *p + 10;\n(x as i32) - (300 as u8) as i32 + (-1i32 as u8) as i32\n}"
        `shouldReturn` "215"
    it "u8の比較は符号なし" $
      compileSourceAndRun "fn main() -> bool {\nlet x: u8 = 200;\nlet y: u8 = 100;\nx > y\n}" `shouldReturn` "true"
    it "Cの関数にu8を渡し、u8を受け取る（上位ビットが不定な戻り値を揃える）"
      $ withSources
        [ ("main.sl", "extern \"C\" {\nfn dbl(c: u8) -> i32;\nfn ret_u8() -> u8;\n}\nfn main() -> i32 { dbl(200) + ret_u8() as i32 }"),
          ("dbl.c", "int dbl(unsigned char c) { return c * 2; }\n"),
          -- %rax の上位ビットにわざと不定の値を残す
          ("ret.s", unlines ["    .text", "    .globl ret_u8", "ret_u8:", "    movabsq $0x1234567812345605, %rax", "    ret", "    .section .note.GNU-stack,\"\",@progbits"])
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.o") ObjOnly Nothing) `shouldReturn` Right ()
        _ <- readProcess "gcc" ["-c", dir </> "dbl.c", "-o", dir </> "dbl.o"] ""
        _ <- readProcess "gcc" ["-c", dir </> "ret.s", "-o", dir </> "ret.o"] ""
        _ <- readProcess "gcc" [dir </> "main.o", dir </> "dbl.o", dir </> "ret.o", "-o", dir </> "prog"] ""
        readProcess (dir </> "prog") [] "" `shouldReturn` "405\n"

  describe "文字列リテラル・&str（tokenize/parse）" $ do
    it "文字列リテラルのエスケープ" $
      tokenize "\"a\\n\\r\\t\\\\\\\"\\'\\0\\x41\\x7f\\u{3042}\\u{1F600}\""
        `shouldBe` Right [TString "a\n\r\t\\\"'\0A\DEL\12354\128512"]
    it "ASCII以外の文字はそのまま" $
      tokenize "\"こんにちは\"" `shouldBe` Right [TString "こんにちは"]
    it "importのパスもエスケープを処理する" $
      tokenize "import \"a\\x41.sl\";" `shouldBe` Right [TImport, TString "aA.sl", TSemicolon]
    it "\\x80以上はエラー" $
      tokenize "\"\\x80\"" `shouldBe` Left "out of range hex escape"
    it "サロゲートの\\u{…}はエラー" $
      tokenize "\"\\u{D800}\"" `shouldBe` Left "invalid unicode escape"
    it "U+10FFFFを超える\\u{…}はエラー" $
      tokenize "\"\\u{110000}\"" `shouldBe` Left "invalid unicode escape"
    it "空・7桁以上・括弧の無い\\uはエラー" $
      map tokenize ["\"\\u{}\"", "\"\\u{0000041}\"", "\"\\u41\"", "\"\\u{41\""]
        `shouldBe` replicate 4 (Left "invalid unicode escape")
    it "未知のエスケープはエラー" $
      tokenize "\"\\q\"" `shouldBe` Left "unknown escape sequence: \\q"
    it "末尾の\\で閉じていない文字列リテラルはエラー" $
      tokenize "\"a\\" `shouldBe` Left "unterminated string literal"
    it "&strの型注釈と文字列リテラルをパースする" $
      splitMain <$> (tokenize "fn main() {\nlet s: &str = \"a\";\n}" >>= parse)
        `shouldBe` Right ([], [SLet "s" TStr (StrLit "a")], UnitLit)
    it "strは予約語ではない（変数名に使える）" $
      splitMain <$> (tokenize "fn main() {\nlet str = 1;\n}" >>= parse)
        `shouldBe` Right ([], [SLetInferred "str" (Lit 1)], UnitLit)
    it "str単独の型はエラー" $
      (tokenize "fn f(s: str) {}\nfn main() {}" >>= parse) `shouldBe` Left "str type must be used behind a reference: &str"
    it "&&str・[&str; N]・&[&str]（step058）" $ do
      let paramTy ty = (\prog -> [t | FnDecl _ "f" [(_, t)] _ _ <- progFns prog]) <$> (tokenize ("fn f(s: " ++ ty ++ ") {}\nfn main() {}") >>= parse)
      paramTy "&&str" `shouldBe` Right [TPtr TStr]
      paramTy "[&str; 2]" `shouldBe` Right [TArray TStr (Lit 2)]
      paramTy "&[&str]" `shouldBe` Right [TSlice TStr]

  describe "改行を含む文字列リテラル（tokenize）" $ do
    it "改行・空行・字下げはそのまま文字列に入る" $
      tokenize "\"a\n  b\n\nc\n\" 1" `shouldBe` Right [TString "a\n  b\n\nc\n", TInt 1]
    it "行末の\\は改行と続く空白を読み飛ばす" $
      tokenize "\"a \\\n   \t b\"" `shouldBe` Right [TString "a b"]
    it "行末の\\の後の空行も読み飛ばす" $
      tokenize "\"a\\\n\n\n  b\"" `shouldBe` Right [TString "ab"]
    it "読み飛ばしはエスケープと閉じる\"で止まる" $ do
      tokenize "\"a\\\n  \\n  b\"" `shouldBe` Right [TString "a\n  b"]
      tokenize "\"a\\\n  \"" `shouldBe` Right [TString "a"]
      tokenize "\"a\\\n  \\\n  b\"" `shouldBe` Right [TString "ab"]
    it "改ページ・垂直タブ・全角空白は読み飛ばさない" $
      map (\c -> tokenize ("\"a\\\n" ++ [c] ++ " b\"")) "\f\v\x3000"
        `shouldBe` [Right [TString ('a' : c : " b")] | c <- "\f\v\x3000"]
    it "\\\\の後の改行は行の継続にならない" $
      tokenize "\"a\\\\\n b\"" `shouldBe` Right [TString "a\\\n b"]
    it "\\と改行の間に空白があるとエラー" $
      tokenize "\"a\\ \n b\"" `shouldBe` Left "unknown escape sequence: \\ "
    it "LFを伴わないCRはエラー" $
      tokenize "\"a\rb\"" `shouldBe` Left "bare CR not allowed in string literal"
    it "閉じないままファイルが終わるとエラー" $
      map tokenize ["\"a\nb\n", "\"a\\\n", "\"a\\\n  "]
        `shouldBe` replicate 3 (Left "unterminated string literal")
    it "バイトリテラルには改行を書けない" $
      tokenize "b'\n'" `shouldBe` Left "invalid byte literal"

  describe "compile + codegen + gcc（改行を含む文字列リテラルの結合テスト）" $ do
    let runAll = buildAndRun (\binPath -> readProcess binPath [] "")
    it "sample/samp070-0.sl" $
      (readFile "sample/samp070-0.sl" >>= runAll) `shouldReturn` "one two\n"
    it "改行を含む文字列を表示する" $
      runAll "fn main() -> &str { \"a\n  b\n\nc\" }" `shouldReturn` "a\n  b\n\nc\n"
    it "len()は改行を1バイトと数え、読み飛ばした空白を数えない" $
      runAll "fn main() -> usize { \"あ\n b\".len() * 10 + \"a\\\n   b\".len() }" `shouldReturn` "62\n"
    it "staticの初期値" $
      runAll "static S: &str = \"x\ny\";\nfn main() -> &str { S }" `shouldReturn` "x\ny\n"

  describe "文字列リテラル・&str（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        usize = TUsize
    it "文字列リテラルはUTF-8のバイト列の先頭アドレスとバイト長" $
      compileSource "fn main() -> &str { \"aあ\" }"
        `shouldBe` Right ([], TStr, [PushStr [97, 227, 129, 130], Push 4, Label ".Lfn_end0"])
    it "&strの変数は2スロット" $
      compileSource "fn main() -> &str {\nlet s = \"ab\";\ns\n}"
        `shouldBe` Right ([], TStr, [PushStr [97, 98], Push 2, Store W64 (-8), Store W64 (-16), Load W64 (-16), Load W64 (-8), Label ".Lfn_end0"])
    it "変数のlen()は長さのスロットだけを読む" $
      compileSource "fn main() -> usize {\nlet s = \"ab\";\ns.len()\n}"
        `shouldBe` Right ([], usize, [PushStr [97, 98], Push 2, Store W64 (-8), Store W64 (-16), Load W64 (-8), Label ".Lfn_end0"])
    it "変数のas_ptr()は先頭のスロットだけを読む" $
      compileSource "fn main() -> &u8 {\nlet s = \"ab\";\ns.as_ptr()\n}"
        `shouldBe` Right ([], TPtr (TyInt Unsigned W8), [PushStr [97, 98], Push 2, Store W64 (-8), Store W64 (-16), Load W64 (-16), Label ".Lfn_end0"])
    it "リテラルのlen()とas_ptr()は評価して不要なスロットを捨てる" $
      compileSource "fn main() -> usize {\nlet p = \"a\".as_ptr();\n\"bc\".len()\n}"
        `shouldBe` Right ([], usize, [PushStr [97], Push 1, IPop, Store W64 (-8), PushStr [98, 99], Push 2, INip, Label ".Lfn_end0"])
    it "&strの引数は2スロットで渡す" $
      compileSource "fn f(s: &str) -> usize { s.len() }\nfn main() -> usize { f(\"ab\") }"
        `shouldBe` Right
          ( [(sym "f", usize, [StoreArg 0 W64 (-16), StoreArg 1 W64 (-8), Load W64 (-8), Label ".Lfn_end0"])],
            usize,
            [PushStr [97, 98], Push 2, ICall (sym "f") 2 1, Label ".Lfn_end1"]
          )

  describe "文字列リテラル・&str（意味論エラー）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "添字アクセスはエラー" $
      compileSource "fn main() -> u8 {\nlet s = \"abc\";\ns[0]\n}" `shouldBe` Left "cannot index into a value of type &str"
    it "添字への代入はエラー" $
      compileSource "fn main() {\nlet s = \"abc\";\ns[0] = 1u8;\n}" `shouldBe` Left "cannot index into a value of type &str"
    it "文字列は比べられる（step077）" $
      fmap (const ()) (compileSource "fn main() -> bool { \"a\" == \"b\" }") `shouldBe` Right ()
    it "&strへのポインタ・型注釈の無いletの&strとスライスの配列は書ける（step058）" $ do
      fmap (const ()) (compileSource "fn main() {\nlet s = \"abc\";\nlet p = &s;\n}") `shouldBe` Right ()
      fmap (const ()) (compileSource "fn main() {\nlet a = [\"a\", \"b\"];\n}") `shouldBe` Right ()
      fmap (const ()) (compileSource "fn main() {\nlet x = [1, 2];\nlet s: &[i64] = &x;\nlet a = [s, s];\n}") `shouldBe` Right ()
    it "staticの&str（step059）" $
      fmap (const ()) (compileSource "static S: &str = \"a\";\nfn main() {}") `shouldBe` Right ()
    it "constの&strはエラー" $
      compileSource "const S: &str = \"a\";\nfn main() {}" `shouldBe` Left "invalid type for constant: S"
    it "externの仮引数の&strはエラー" $
      compileSource "extern \"C\" { fn f(s: &str); }\nfn main() {}" `shouldBe` Left "type not allowed in extern function signature: &str (f)"
    it "整数の期待型に文字列リテラルはエラー" $
      compileSource "fn main() -> i64 { \"abc\" }" `shouldBe` Left "type mismatch: expected i64, found &str"
    it "as_ptr()の結果は&u8" $
      compileSource "fn main() -> usize { \"a\".as_ptr() }" `shouldBe` Left "type mismatch: expected usize, found &u8"
    it "as_ptr()の引数の個数の誤り" $
      compileSource "fn main() {\nlet p = \"a\".as_ptr(1);\n}" `shouldBe` Left "wrong number of arguments for as_ptr: expected 0, found 1"
    it "配列にas_ptr()は無い" $
      compileSource "fn main() {\nlet x = [1];\nlet p = x.as_ptr();\n}" `shouldBe` Left "no method named as_ptr for type [i64; 1]"

  describe "文字列リテラル・&str（codegen）" $ do
    it "PushStrは.rodataのリテラルのアドレスをleaqで求める" $
      codegenMain [] TStr [PushStr [97, 98], Push 2] `shouldContain` "leaq  .LstrLit0(%rip), %rax"
    it "リテラルは.rodataにNUL付きで.byteで置く" $
      codegenMain [] TStr [PushStr [97, 98], Push 2] `shouldContain` ".LstrLit0:\n    .byte 97, 98, 0\n"
    it "同じ内容のリテラルは1つにまとめ、fnとmainで通し番号を振る" $ do
      let asm = codegen [] [] [("f", TStr, [PushStr [97], Push 1])] (Just (TStr, [PushStr [98], Push 1, IPop, IPop, PushStr [97], Push 1]))
      asm `shouldContain` ".LstrLit0:\n    .byte 97, 0\n.LstrLit1:\n    .byte 98, 0\n"
      asm `shouldNotContain` ".LstrLit2"
    it "mainの&strの戻り値は%.*sで表示する" $
      codegenMain [] TStr [PushStr [97], Push 1] `shouldContain` ".LfmtStr(%rip)"
    it "リテラルが無ければ.rodataのリテラルの節を出さない" $
      codegenMain [] (TyInt Signed W64) [Push 1] `shouldNotContain` ".LstrLit"
    it "スタックを実行不可にする注記は末尾に1回だけ置く" $ do
      let asm = codegenMain [] TStr [PushStr [97], Push 1]
      length (filter (== "    .section .note.GNU-stack,\"\",@progbits") (lines asm)) `shouldBe` 1
      last (lines asm) `shouldBe` "    .section .note.GNU-stack,\"\",@progbits"

  describe "compile + codegen + gcc（文字列リテラル・&str の結合テスト）" $ do
    it "step044の例（putsにas_ptr()を渡し、mainで&strを表示する）"
      $ withSources
        [ ( "main.sl",
            "extern \"C\" {\nfn puts(s: &u8) -> i32;\n}\nfn greet(name: &str) -> &str {\nif name.len() == 0 { \"nobody\" } else { name }\n}\n"
              ++ "fn main() -> &str {\nlet s = \"こんにちは\";\nputs(s.as_ptr());\nlet n = s.len();\ngreet(\"\")\n}"
          )
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "こんにちは\nnobody\n"
    it "len()はUTF-8のバイト数" $
      compileSourceAndRun "fn main() -> usize { \"こんにちは\".len() * 100 + \"a\\u{3042}\\x41\\n\".len() }" `shouldReturn` "1506"
    it "エスケープを含む文字列の表示" $
      compileSourceAndRun "fn main() -> &str { \"tab\\there \\\"q\\\" back\\\\slash\" }" `shouldReturn` "tab\there \"q\" back\\slash"
    it "&strの変数への再代入とブロックの値" $
      compileSourceAndRun "fn main() -> &str {\nlet s = \"abc\";\ns = \"xyz\";\nlet t: &str = { let u = s; u };\nt\n}" `shouldReturn` "xyz"
    it "7個目以降の&strの引数（レジスタとスタックにまたがる）" $
      compileSourceAndRun "fn f(a: i64, b: i64, c: i64, d: i64, e: i64, s: &str, t: &str) -> usize { s.len() * 10 + t.len() }\nfn main() -> usize { f(1, 2, 3, 4, 5, \"abc\", \"de\") }"
        `shouldReturn` "32"
    it "空の文字列" $
      compileSourceAndRun "fn main() -> usize { \"\".len() }" `shouldReturn` "0"
    it "リテラルはNUL終端で、Cの関数で長さを数えられる"
      $ withSources
        [ ("main.sl", "extern \"C\" {\nfn cnt(s: &u8) -> i32;\n}\nfn main() -> i32 { cnt(\"こんにちは\".as_ptr()) * 100 + cnt(\"ab\".as_ptr()) }"),
          ("cnt.c", "int cnt(const char *s) { int n = 0; while (s[n]) n++; return n; }\n")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "main.o") ObjOnly Nothing) `shouldReturn` Right ()
        _ <- readProcess "gcc" ["-c", dir </> "cnt.c", "-o", dir </> "cnt.o"] ""
        _ <- readProcess "gcc" [dir </> "main.o", dir </> "cnt.o", "-o", dir </> "prog"] ""
        readProcess (dir </> "prog") [] "" `shouldReturn` "1502\n"
    it "importしたソースのfnが返す&str（リテラルのラベルはファイルごと）"
      $ withSources
        [ ("main.sl", "import \"lib.sl\";\nfn main() -> &str {\nlet a = \"main\";\nif a.len() + name().len() == 7 { name() } else { a }\n}"),
          ("lib.sl", "pub fn name() -> &str { \"lib\" }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "lib\n"

  describe "配列の比較（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        mainInstrs src = (\(_, _, instrs) -> instrs) <$> compileSource src
    it "ローカルの配列どうしは、両方のアドレスを積んでIMemEqで比べる" $
      mainInstrs "fn main() -> bool {\nlet a = [1, 2];\nlet b = [1, 3];\na == b\n}"
        `shouldBe` Right
          [ Push 1,
            Store W64 (-16),
            Push 2,
            Store W64 (-8),
            Push 1,
            Store W64 (-32),
            Push 3,
            Store W64 (-24),
            LoadAddr (-16),
            LoadAddr (-32),
            IMemEq 16,
            Push 1,
            ICmpEq,
            Label ".Lfn_end0"
          ]
    it "!= は最後にICmpNeで1と比べる" $
      fmap (drop 11) (mainInstrs "fn main() -> bool {\nlet a = [1, 2];\nlet b = [1, 3];\na != b\n}")
        `shouldBe` Right [Push 1, ICmpNe, Label ".Lfn_end0"]
    it "*eは1回だけ評価し、そのアドレスを使う" $
      mainInstrs "fn main() -> bool {\nlet a: [i32; 2] = [1, 2];\nlet p = &a;\n*p == a\n}"
        `shouldBe` Right
          [ Push 1,
            Store W32 (-8),
            Push 2,
            Store W32 (-4),
            LoadAddr (-8),
            Store W64 (-16),
            Load W64 (-16),
            LoadAddr (-8),
            IMemEq 8,
            Push 1,
            ICmpEq,
            Label ".Lfn_end0"
          ]
    it "配列リテラルはcursorの下の一時領域に格納し、右辺はその下に置く" $
      mainInstrs "fn main() -> bool {\n[1u8, 2] == [1, 2]\n}"
        `shouldBe` Right
          [ Push 1,
            Store W8 (-2),
            Push 2,
            Store W8 (-1),
            LoadAddr (-2),
            Push 1,
            Store W8 (-4),
            Push 2,
            Store W8 (-3),
            LoadAddr (-4),
            IMemEq 2,
            Push 1,
            ICmpEq,
            Label ".Lfn_end0"
          ]
    it "実行した結果" $ do
      compileSourceAndRun "fn main() -> bool {\nlet a = [1, 2, 3];\nlet b = [1, 2, 3];\na == b\n}" `shouldReturn` "true"
      compileSourceAndRun "fn main() -> bool {\nlet a = [1, 2, 3];\nlet b = [1, 0, 3];\na == b\n}" `shouldReturn` "false"
      compileSourceAndRun "fn main() -> bool {\nlet a = [1, 2, 3];\nlet b = [9, 2, 9];\na != b\n}" `shouldReturn` "true"
      compileSourceAndRun "fn main() -> bool {\nlet a = [7; 3];\nlet p = &a;\n*p == [7, 7, 7]\n}" `shouldReturn` "true"
      compileSourceAndRun "fn main() -> bool {\nlet b: [u32; 2] = [4294967295, 1];\nb == [4294967295, 1]\n}" `shouldReturn` "true"
    it "配列リテラルの要素の型は他方に合わせる（型注釈の無いletの推論でも）" $ do
      compileSourceAndRun "fn main() -> bool {\nlet b: [i32; 2] = [5, 6];\nlet x = b == [5, 6];\nx\n}" `shouldReturn` "true"
      compileSourceAndRun "fn main() -> bool {\n[5, 6] != [5i32, 7]\n}" `shouldReturn` "true"

  describe "配列の比較（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "長さが違う配列どうし" $
      compileSource "fn main() -> bool {\nlet a = [1, 2];\nlet b = [1, 2, 3];\na == b\n}" `shouldBe` Left "type mismatch: [i64; 2] and [i64; 3]"
    it "要素型が違う配列どうし" $
      compileSource "fn main() -> bool {\nlet a = [1, 2];\nlet b = [1i32, 2];\na == b\n}" `shouldBe` Left "type mismatch: [i64; 2] and [i32; 2]"
    it "配列とリテラルの長さが違う" $
      compileSource "fn main() -> bool {\nlet a = [1, 2];\na == [1, 2, 3]\n}" `shouldBe` Left "array length mismatch: expected 2, found 3"
    it "配列とリテラルの要素型が違う" $
      compileSource "fn main() -> bool {\nlet a: [i32; 2] = [1, 2];\na == [1i64, 2]\n}" `shouldBe` Left "type mismatch: expected i32, found i64"
    it "配列と配列でない値" $ do
      compileSource "fn main() -> bool {\nlet a = [1, 2];\nlet x = 1;\na == x\n}" `shouldBe` Left "type mismatch: [i64; 2] and i64"
      compileSource "fn main() -> bool {\nlet x = 1;\nx == [1, 2]\n}" `shouldBe` Left "type mismatch: i64 and [i64; 2]"
    it "大小比較はエラー" $ do
      compileSource "fn main() -> bool {\nlet a = [1, 2];\nlet b = [1, 2];\na < b\n}" `shouldBe` Left "arrays can only be compared with == and !="
      compileSource "fn main() -> bool {\nlet a = [1, 2];\na >= [1, 2]\n}" `shouldBe` Left "arrays can only be compared with == and !="
    it "ブロックの中の配列リテラルの長さが違う" $
      compileSource "fn main() -> bool {\nlet b: [i32; 2] = [5, 6];\nb == { [5, 6, 7] }\n}" `shouldBe` Left "type mismatch: [i32; 2] and [i64; 3]"
    it "&[T; N]どうしはアドレスの比較のまま（型が違えばエラー）" $
      compileSource "fn main() -> bool {\nlet a = [1, 2];\nlet b = [1, 2, 3];\n&a == &b\n}" `shouldBe` Left "type mismatch: &[i64; 2] and &[i64; 3]"

  describe "compile + codegen + gcc（配列の比較の結合テスト）" $ do
    it "ローカル・static・*p・リテラルの比較" $
      compileSourceAndRun
        "static T: [i64; 3] = [1, 2, 3];\nfn same(p: &[i64; 3], q: &[i64; 3]) -> bool { *p == *q }\nfn main() -> i64 {\nlet a = [1, 2, 3];\nlet r = 0;\nif a == T { r = r + 1; }\nif same(&a, &T) { r = r + 10; }\nif a != [1, 2, 4] { r = r + 100; }\nif T == [0; 3] { r = r + 1000; }\nr\n}"
        `shouldReturn` "111"
    it "*f()のfは1回だけ呼ばれる" $
      compileSourceAndRun
        "static T: [i64; 3] = [1, 2, 3];\nstatic COUNT: i64 = 0;\nfn get() -> &[i64; 3] {\nCOUNT = COUNT + 1;\n&T\n}\nfn main() -> i64 {\nlet a = [1, 2, 3];\nlet eq = *get() == a;\nif eq { COUNT } else { 0 - COUNT }\n}"
        `shouldReturn` "1"
    it "u8・bool・u32・ポインタの配列" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet r = 0;\nlet c: [u8; 3] = [1, 2, 255];\nif c == [1, 2, 255] { r = r + 1; }\nlet f = [true, false];\nif f != [true, true] { r = r + 10; }\nlet u: [u32; 2] = [4294967295, 0];\nif u == [4294967295, 0] { r = r + 100; }\nlet x = 1;\nlet y = 2;\nlet ps = [&x, &y];\nif ps == [&x, &y] { r = r + 1000; }\nif ps != [&y, &x] { r = r + 10000; }\nr\n}"
        `shouldReturn` "11111"
    it "右辺の評価（ブロックの変数）は左辺の一時領域を壊さない" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet a = [1, 2];\nif [1, 2] == *{ let t = [9, 9]; &a } { 1 } else { 0 }\n}"
        `shouldReturn` "1"

  describe "配列のコピー（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        mainInstrs src = (\(_, _, instrs) -> instrs) <$> compileSource src
    it "let b = a; は両方のアドレスを積んでIMemCopyする" $
      mainInstrs "fn main() -> i64 {\nlet a = [1, 2];\nlet b = a;\nb[1]\n}"
        `shouldBe` Right
          [ Push 1,
            Store W64 (-16),
            Push 2,
            Store W64 (-8),
            LoadAddr (-16),
            LoadAddr (-32),
            IMemCopy 16,
            LoadAddr (-32),
            Push 1,
            IBoundsCheck 2,
            Push 8,
            IMul W64,
            IAdd W64,
            LoadInd W64,
            Label ".Lfn_end0"
          ]
    it "型注釈付きのletでコピーできる" $
      compileSourceAndRun "fn main() -> i64 {\nlet a = [3, 4];\nlet b: [i64; 2] = a;\nb[0] + b[1]\n}" `shouldReturn` "7"
    it "コピーした後に元を書き換えても写しは変わらない" $
      compileSourceAndRun "fn main() -> i64 {\nlet a = [1, 2];\nlet b = a;\na[0] = 10;\nb[0]\n}" `shouldReturn` "1"
    it "配列全体への代入" $
      compileSourceAndRun "fn main() -> i64 {\nlet a = [1, 2];\nlet b = [5, 6];\na = b;\na[0] * 10 + a[1]\n}" `shouldReturn` "56"
    it "配列リテラルの代入（要素の型は代入先に合わせる）" $
      compileSourceAndRun "fn main() -> i32 {\nlet a: [i32; 2] = [1, 2];\na = [3, 4];\na[0] * 10 + a[1]\n}" `shouldReturn` "34"
    it "右辺のリテラルが代入先を読んでも入れ替えになる" $
      compileSourceAndRun "fn main() -> i64 {\nlet a = [1, 2, 3];\na = [a[2], a[1], a[0]];\na[0] * 100 + a[1] * 10 + a[2]\n}" `shouldReturn` "321"
    it "自己代入" $
      compileSourceAndRun "fn main() -> i64 {\nlet a = [1, 2];\na = a;\na[0] * 10 + a[1]\n}" `shouldReturn` "12"
    it "u8・boolの要素" $ do
      compileSourceAndRun "fn main() -> u8 {\nlet a: [u8; 2] = [1, 255];\nlet b = a;\nb[1]\n}" `shouldReturn` "255"
      compileSourceAndRun "fn main() -> bool {\nlet a = [false, true];\nlet b = [true, false];\nb = a;\nb[1]\n}" `shouldReturn` "true"

  describe "配列のコピー（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "長さが違う配列のコピー" $ do
      compileSource "fn main() {\nlet a = [1, 2];\nlet b: [i64; 3] = a;\n}" `shouldBe` Left "type mismatch: expected [i64; 3], found [i64; 2]"
      compileSource "fn main() {\nlet a = [1, 2];\nlet b = [1, 2, 3];\nb = a;\n}" `shouldBe` Left "type mismatch: expected [i64; 3], found [i64; 2]"
    it "要素型が違う配列のコピー" $ do
      compileSource "fn main() {\nlet a = [1, 2];\nlet b: [i32; 2] = a;\n}" `shouldBe` Left "type mismatch: expected [i32; 2], found [i64; 2]"
      compileSource "fn main() {\nlet a = [1, 2];\nlet p = &a;\nlet b = [1i32, 2];\nb = *p;\n}" `shouldBe` Left "type mismatch: expected [i32; 2], found [i64; 2]"
    it "*pへ型の違う配列を代入" $
      compileSource "fn main() {\nlet a = [1, 2];\nlet p = &a;\nlet b = [1, 2, 3];\n*p = b;\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found [i64; 3]"
    it "配列でない値からのコピー" $
      compileSource "fn main() {\nlet x = 1;\nlet a: [i64; 2] = x;\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found i64"
    it "代入する配列リテラルの長さが違う" $
      compileSource "fn main() {\nlet a = [1, 2];\na = [1, 2, 3];\n}" `shouldBe` Left "array length mismatch: expected 2, found 3"
    it "代入する配列リテラルの要素型が違う" $
      compileSource "fn main() {\nlet a: [i32; 2] = [1, 2];\na = [1i64, 2];\n}" `shouldBe` Left "type mismatch: expected i32, found i64"
    it "配列を返すブロックの末尾式の型が違う" $
      compileSource "fn main() {\nlet a = [1, 2];\nlet b = [3, 4, 5];\nb = { a };\n}" `shouldBe` Left "type mismatch: expected [i64; 3], found [i64; 2]"
    it "配列の式文は書ける（step051）" $ do
      compileSource "fn main() {\nlet a = [1, 2];\na;\n}" `shouldBe` Right ()
      compileSource "fn main() {\nlet a = [1, 2];\nlet p = &a;\n*p;\n}" `shouldBe` Right ()
    it "staticの初期値は従来どおり配列リテラルだけ" $
      compileSource "static T: [i64; 2] = [1, 2];\nstatic U: [i64; 2] = T;\nfn main() {}" `shouldBe` Left "array must be initialized with an array literal"

  describe "compile + codegen + gcc（配列のコピーの結合テスト）" $ do
    it "ローカル・static・*pの間のコピー" $
      compileSourceAndRun
        "static T: [i64; 3] = [1, 2, 3];\nfn fill(p: &[i64; 3], q: &[i64; 3]) {\n*p = *q;\n}\nfn main() -> i64 {\nlet a = T;\nlet b: [i64; 3] = a;\na[0] = 10;\nb = [b[2], b[1], b[0]];\nlet c = [0; 3];\nfill(&c, &b);\nT = c;\na[0] + b[0] + c[2] + T[1]\n}"
        `shouldReturn` "16"
    it "let b = *p; と *p = リテラル" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet a = [1, 2];\nlet p = &a;\nlet b = *p;\n*p = [p[1], p[0]];\na[0] * 1000 + a[1] * 100 + b[0] * 10 + b[1]\n}"
        `shouldReturn` "2112"
    it "代入では右辺を先に評価し、*f()のfは1回だけ呼ばれる" $
      compileSourceAndRun
        "static A: [i64; 2] = [0, 0];\nstatic B: [i64; 2] = [0, 0];\nstatic LOG: i64 = 0;\nfn dst() -> &[i64; 2] {\nLOG = LOG * 10 + 1;\n&A\n}\nfn src() -> &[i64; 2] {\nLOG = LOG * 10 + 2;\n&B\n}\nfn main() -> i64 {\nB = [3, 4];\n*dst() = *src();\nLOG * 100 + A[0] * 10 + A[1]\n}"
        `shouldReturn` "2134"
    it "u8・u32・bool・ポインタの配列" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet r = 0;\nlet c: [u8; 3] = [1, 2, 255];\nlet d = c;\nif d == [1, 2, 255] { r = r + 1; }\nlet u: [u32; 2] = [4294967295, 0];\nlet v = [0u32; 2];\nv = u;\nif v == [4294967295, 0] { r = r + 10; }\nlet f = [true, false];\nlet g = f;\nif g == [true, false] { r = r + 100; }\nlet x = 1;\nlet y = 2;\nlet ps = [&x, &y];\nlet qs = ps;\n*qs[1] = 5;\nif y == 5 { r = r + 1000; }\nr\n}"
        `shouldReturn` "1111"

  describe "場所式への代入の評価順（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        mainInstrs src = (\(_, _, instrs) -> instrs) <$> compileSource src
        runMain src = mainInstrs src >>= run . filter (not . isLabel)
        isLabel (Label _) = True
        isLabel _ = False
    it "staticの配列の要素への代入は値＋アドレス計算＋StoreInd" $
      mainInstrs "static T: [i64; 2] = [1, 2];\nfn main() {\nT[1] = 5;\n}"
        `shouldBe` Right [Push 5, LoadGlobalAddr (sym "T"), Push 1, IBoundsCheck 2, Push 8, IMul W64, IAdd W64, StoreInd W64, Push 0, Label ".Lfn_end0"]
    it "*pへの配列のコピーは右辺・左辺のアドレスの順に積んでIMemCopy" $
      mainInstrs "fn main() {\nlet a = [1, 2];\nlet p = &a;\n*p = a;\n}"
        `shouldBe` Right
          [ Push 1,
            Store W64 (-16),
            Push 2,
            Store W64 (-8),
            LoadAddr (-16),
            Store W64 (-24),
            LoadAddr (-16),
            Load W64 (-24),
            IMemCopy 16,
            Push 0,
            Label ".Lfn_end0"
          ]
    it "右辺で書き換えた添字の位置に書く" $
      runMain "fn main() -> i64 {\nlet i: usize = 0;\nlet a = [1, 2, 3];\na[i] = { i = 2; 9 };\na[0] * 100 + a[1] * 10 + a[2]\n}" `shouldBe` Right 129
    it "右辺で書き換えたポインタの指す先に書く" $
      runMain "fn main() -> i64 {\nlet x = 1;\nlet y = 2;\nlet p = &x;\n*p = { p = &y; 5 };\nx * 10 + y\n}" `shouldBe` Right 15
    it "StoreIndはアドレス（先頭）、値の順にpopする" $
      run [Push 7, LoadAddr (-8), StoreInd W64, Load W64 (-8)] `shouldBe` Right 7
    it "codegenのStoreIndはアドレスを%rcx、値を%raxへpopする" $
      codegenMain [] (TyInt Signed W64) [StoreInd W64] `shouldContain` "    popq  %rcx\n    popq  %rax\n    movq  %rax, (%rcx)"

  describe "場所式への代入の評価順（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "コンパイル時の検査は従来どおり左辺が先" $ do
      compileSource "fn main() {\nlet x = 1;\nx[0] = true + 1;\n}" `shouldBe` Left "cannot index into a value of type i64"
      compileSource "fn main() {\nlet a = [1, 2];\na[2] = true + 1;\n}" `shouldBe` Left "index out of bounds: the length is 2 but the index is 2"

  describe "compile + codegen + gcc（場所式への代入の評価順の結合テスト）" $ do
    it "右辺の関数が左辺の添字の関数より先に呼ばれる" $
      compileSourceAndRun
        "static LOG: i64 = 0;\nstatic A: [i64; 3] = [0, 0, 0];\nfn idx() -> usize {\nLOG = LOG * 10 + 1;\n1\n}\nfn val() -> i64 {\nLOG = LOG * 10 + 2;\n7\n}\nfn main() -> i64 {\nA[idx()] = val();\nlet i: usize = 0;\nlet a = [1, 2, 3];\na[i] = { i = 2; 9 };\nLOG * 100 + A[1] * 10 + a[2]\n}"
        `shouldReturn` "2179"
    it "*f() = g(); は g → f の順に呼ばれる" $
      compileSourceAndRun
        "static LOG: i64 = 0;\nstatic X: i64 = 0;\nfn dst() -> &i64 {\nLOG = LOG * 10 + 1;\n&X\n}\nfn val() -> i64 {\nLOG = LOG * 10 + 2;\n5\n}\nfn main() -> i64 {\n*dst() = val();\nLOG * 10 + X\n}"
        `shouldReturn` "215"
    it "スライスの要素への代入も右辺が先" $
      compileSourceAndRun
        "static LOG: i64 = 0;\nfn idx() -> usize {\nLOG = LOG * 10 + 1;\n0\n}\nfn val() -> i64 {\nLOG = LOG * 10 + 2;\n8\n}\nfn main() -> i64 {\nlet a = [1, 2];\nlet s: &[i64] = &a;\ns[idx()] = val();\nLOG * 10 + a[0]\n}"
        `shouldReturn` "218"
    it "添字の範囲外は右辺の副作用の後に検出される" $
      compileSourceAndRunExit
        "extern \"C\" {\nfn putchar(c: i32) -> i32;\n}\nfn main() -> i64 {\nlet a = [1, 2];\nlet i: usize = 2;\na[i] = putchar(88) as i64;\n0\n}"
        `shouldReturn` (ExitFailure 1, "Xindex out of bounds")
    it "u8・u32・boolの要素とポインタ経由の代入" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet c: [u8; 2] = [0, 0];\nc[1] = 255;\nlet u: [u32; 1] = [0];\nu[0] = 4294967295;\nlet b = [false];\nb[0] = true;\nlet x: i32 = 0;\nlet p = &x;\n*p = 0 - 3;\nif b[0] { (c[1] as i64) + (u[0] as i64) + (x as i64) } else { 0 }\n}"
        `shouldReturn` "4294967547"

  describe "配列を返すブロック・if（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        mainInstrs src = (\(_, _, instrs) -> instrs) <$> compileSource src
    it "letの初期化ではブロックの末尾式を変数の領域へ直接書き込む（ブロックの変数はその下）" $
      mainInstrs "fn main() {\nlet b: [i64; 2] = { let x = 1; [x, 2] };\n}"
        `shouldBe` Right [Push 1, Store W64 (-24), Load W64 (-24), Store W64 (-16), Push 2, Store W64 (-8), Push 0, Label ".Lfn_end0"]
    it "配列変数を末尾式にするブロック" $
      compileSourceAndRun "fn main() -> i64 {\nlet a = [1, 2];\nlet b = { a };\nb[0] * 10 + b[1]\n}" `shouldReturn` "12"
    it "末尾式の配列リテラルの要素の型はコピー先に合わせる" $
      compileSourceAndRun "fn main() -> i32 {\nlet b: [i32; 2] = { let x: i32 = 5; [x, x + 1] };\nb[1]\n}" `shouldReturn` "6"
    it "ネストしたブロック" $
      compileSourceAndRun "fn main() -> i64 {\nlet a = [1, 2];\nlet b = { let t = 3; { [a[1], t] } };\nb[0] * 10 + b[1]\n}" `shouldReturn` "23"
    it "代入ではブロックの値を作り終えてから写す（入れ替えになる）" $
      compileSourceAndRun "fn main() -> i64 {\nlet a = [1, 2];\na = { [a[1], a[0]] };\na[0] * 10 + a[1]\n}" `shouldReturn` "21"
    it "ブロックの中で代入先を書き換えても、ブロックの値で上書きされる" $
      compileSourceAndRun "fn main() -> i64 {\nlet a = [1, 2];\nlet b = [7, 8];\na = { a[0] = 5; b };\na[0] * 10 + a[1]\n}" `shouldReturn` "78"
    it "ブロックを比較のオペランドにする" $
      compileSourceAndRun "fn main() -> bool {\nlet a = [1, 2];\na == { let b = [1, 2]; b }\n}" `shouldReturn` "true"

  describe "配列を返すブロック・if（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "末尾式の型が違う" $
      compileSource "fn main() {\nlet a = [1, 2];\nlet b: [i64; 3] = { a };\n}" `shouldBe` Left "type mismatch: expected [i64; 3], found [i64; 2]"
    it "分岐の配列リテラルの長さ・要素型が違う" $ do
      compileSource "fn main() {\nlet a = [1, 2];\nlet c = true;\nlet b: [i64; 2] = if c { a } else { [1, 2, 3] };\n}" `shouldBe` Left "array length mismatch: expected 2, found 3"
      compileSource "fn main() {\nlet c = true;\nlet b: [i32; 2] = if c { [1i64, 2] } else { [1, 2] };\n}" `shouldBe` Left "type mismatch: expected i32, found i64"
    it "分岐の末尾式が配列でない" $
      compileSource "fn main() {\nlet a = [1, 2];\nlet c = true;\na = if c { a } else { 5 };\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found integer literal"
    it "elseの無いifはコピー元にできない" $ do
      compileSource "fn main() {\nlet a = [1, 2];\nlet c = true;\nlet b: [i64; 2] = if c { a };\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found ()"
      compileSource "fn main() {\nlet a = [1, 2];\nlet c = true;\nlet b = if c { a };\n}" `shouldBe` Left "type mismatch: [i64; 2] and ()"
    it "型注釈の無いletで分岐の配列の長さが違う" $
      compileSource "fn main() {\nlet c = true;\nlet b = if c { [1i32, 2] } else { [3, 4, 5] };\n}" `shouldBe` Left "type mismatch: [i32; 2] and [i64; 3]"

  describe "compile + codegen + gcc（配列を返すブロック・ifの結合テスト）" $ do
    it "分岐で配列を選び、代入・比較にも使う" $
      compileSourceAndRun
        "static T: [i64; 3] = [1, 2, 3];\nfn main() -> i64 {\nlet c = true;\nlet a = if c { T } else { [0; 3] };\nlet b: [i32; 2] = {\nlet x: i32 = 5;\n[x, x + 1]\n};\na = if a[0] == 1 { [a[2], a[1], a[0]] } else { a };\nlet same = a == { [3, 2, 1] };\nif same { a[0] * 10 + (b[1] as i64) } else { 0 }\n}"
        `shouldReturn` "36"
    it "else ifの各分岐とネストしたif" $
      compileSourceAndRun
        "fn pick(n: i64) -> i64 {\nlet a = if n == 0 { [1, 1] } else if n == 1 { if true { [2, 2] } else { [0, 0] } } else { let t = [n, n]; t };\na[0] + a[1]\n}\nfn main() -> i64 {\npick(0) * 100 + pick(1) * 10 + pick(4)\n}"
        `shouldReturn` "248"
    it "*p への代入と、static への代入" $
      compileSourceAndRun
        "static S: [i64; 2] = [0, 0];\nfn set(p: &[i64; 2], c: bool) {\n*p = if c { [1, 2] } else { *p };\n}\nfn main() -> i64 {\nlet a = [9, 9];\nset(&a, true);\nlet b = [7, 7];\nset(&b, false);\nS = { let t = [a[1], b[0]]; t };\na[0] * 1000 + a[1] * 100 + b[0] * 10 + S[1] - S[0]\n}"
        `shouldReturn` "1275"
    it "*p への代入の p はブロックの外側で評価する" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet a = [0, 0];\nlet b = [0, 0];\nlet p = &a;\n*p = { let p = &b; [5, 6] };\na[0] * 10 + a[1] + b[0] + b[1]\n}"
        `shouldReturn` "56"
    it "ブロックの中からbreak・returnで抜ける" $
      compileSourceAndRun
        "fn f(n: i64) -> i64 {\nlet a = { if n < 0 { return 0 - 1; } [n, n] };\na[0] + a[1]\n}\nfn main() -> i64 {\nlet i = 0;\nlet s = 0;\nwhile true {\nlet b = { if i == 3 { break; } [i, 1] };\ns = s + b[0] + b[1];\ni = i + 1;\n}\ns * 100 + f(2) * 10 + f(0 - 5)\n}"
        `shouldReturn` "639"
    it "u8・bool・ポインタの配列" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet c = true;\nlet r = 0;\nlet u: [u8; 2] = if c { [255, 1] } else { [0, 0] };\nif u == [255, 1] { r = r + 1; }\nlet f = { [true, false] };\nif f[0] { r = r + 10; }\nlet x = 1;\nlet y = 2;\nlet ps = if c { [&x, &y] } else { [&y, &x] };\nif *ps[1] == 2 { r = r + 100; }\nr\n}"
        `shouldReturn` "111"

  describe "型の決まらない配列リテラルの型推論（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        mainInstrs src = (\(_, _, instrs) -> instrs) <$> compileSource src
        stores = filter isStore
        isStore (Store _ _) = True
        isStore _ = False
    it "分岐の配列リテラルの要素は、他の分岐の型（i32）で格納する" $
      stores <$> mainInstrs "fn main() {\nlet c = true;\nlet x = if c { [1i32, 2] } else { [3, 4] };\n}"
        `shouldBe` Right [Store W32 (-4), Store W32 (-12), Store W32 (-8), Store W32 (-12), Store W32 (-8)]
    it "分岐の配列変数の型に合わせる" $
      stores <$> mainInstrs "fn main() {\nlet c = true;\nlet b: [u8; 2] = [1, 2];\nlet x = if c { [7, 8] } else { b };\n}"
        `shouldBe` Right [Store W32 (-4), Store W8 (-6), Store W8 (-5), Store W8 (-8), Store W8 (-7)]

  describe "型の決まらない配列リテラルの型推論（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "分岐から推論した型が変数の型になる" $ do
      compileSource "fn main() {\nlet c = true;\nlet x = if c { [1i32, 2] } else { [3, 4] };\nlet y: [i64; 2] = x;\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found [i32; 2]"
      compileSource "fn main() {\nlet c = true;\nlet x = if c { [3, 4] } else { [1i32, 2] };\nlet y: [i64; 2] = x;\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found [i32; 2]"
    it "要素の型が最後まで決まらなければ [i64; N]" $
      compileSource "fn main() {\nlet c = true;\nlet x = if c { [1, 2] } else { [0; 2] };\nlet y: [i32; 2] = x;\n}" `shouldBe` Left "type mismatch: expected [i32; 2], found [i64; 2]"
    it "ブロックの末尾式・ネストしたif" $
      compileSource "fn main() {\nlet c = true;\nlet b: [u32; 2] = [1, 2];\nlet x = { if c { { [5, 6] } } else if c { [7, 8] } else { b } };\nlet y: [i64; 2] = x;\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found [u32; 2]"
    it "推論した型で要素の範囲を検査する" $
      compileSource "fn main() {\nlet c = true;\nlet x = if c { [1u8, 2] } else { [300, 4] };\n}" `shouldBe` Left "literal out of range for u8: 300"
    it "分岐の要素の型が違う" $
      compileSource "fn main() {\nlet c = true;\nlet x = if c { [1i32, 2] } else { [true, false] };\n}" `shouldBe` Left "type mismatch: [i32; 2] and [bool; 2]"
    it "比較のブロック・ifの中のリテラルを他方に合わせる" $ do
      compileSource "fn main() -> bool {\nlet b: [i32; 2] = [5, 6];\nb == { [5, 6] }\n}" `shouldBe` Right ()
      compileSource "fn main() -> bool {\nlet c = true;\nlet b: [i32; 2] = [5, 6];\n(if c { [5, 6] } else { b }) != b\n}" `shouldBe` Right ()
      compileSource "fn main() -> bool {\nlet b: [i32; 2] = [5, 6];\nb == { [5i64, 6] }\n}" `shouldBe` Left "type mismatch: [i32; 2] and [i64; 2]"

  describe "compile + codegen + gcc（型の決まらない配列リテラルの型推論の結合テスト）" $ do
    it "分岐・比較で型の決まらない配列リテラルを他方に合わせる" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet c = true;\nlet b: [i32; 2] = [5, 6];\nlet x = if c { [1i32, 2] } else { [3, 4] };\nlet y = if c { [7, 8] } else { b };\nlet z = if c { [1, 2] } else { [3, 4] };\nif b == { [5, 6] } {\n(x[1] + y[0]) as i64 + z[0]\n} else { 0 }\n}"
        `shouldReturn` "10"
    it "u8・u32の要素は他の分岐の型で格納・比較する" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet c = false;\nlet u: [u8; 2] = [1, 2];\nlet a = if c { u } else { [255, 254] };\nlet w: [u32; 1] = [0];\nlet d = if c { w } else { [4294967295] };\nlet r = 0;\nif a == { [255, 254] } { r = r + 1; }\nif d == (if c { [0] } else { [4294967295] }) { r = r + 10; }\nr + (a[0] as i64) + (d[0] as i64)\n}"
        `shouldReturn` "4294967561"

  describe "配列の値渡し（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        fnInstrs src = (\(fns, _, _) -> [instrs | (_, _, instrs) <- fns]) <$> compileSource src
        mainInstrs src = (\(_, _, instrs) -> instrs) <$> compileSource src
    it "呼ばれる側は先頭アドレスを一時スロットへスピルし、仮引数の領域へ写す" $
      fnInstrs "fn f(a: [i64; 2]) -> i64 { a[1] }\nfn main() {}"
        `shouldBe` Right
          [ [ StoreArg 0 W64 (-24),
              Load W64 (-24),
              LoadAddr (-16),
              IMemCopy 16,
              LoadAddr (-16),
              Push 1,
              IBoundsCheck 2,
              Push 8,
              IMul W64,
              IAdd W64,
              LoadInd W64,
              Label ".Lfn_end0"
            ]
          ]
    it "すべての引数をスピルしてから配列を写す" $
      fnInstrs "fn g(n: i64, a: [i32; 2], m: i64) -> i64 { n }\nfn main() {}"
        `shouldBe` Right
          [ [ StoreArg 0 W64 (-8),
              StoreArg 1 W64 (-32),
              StoreArg 2 W64 (-24),
              Load W64 (-32),
              LoadAddr (-16),
              IMemCopy 8,
              Load W64 (-8),
              Label ".Lfn_end0"
            ]
          ]
    it "呼び出し側は一時領域に写しを作り、その先頭アドレスを渡す" $
      mainInstrs "fn f(a: [i64; 2]) -> i64 { a[1] }\nfn main() -> i64 {\nlet x = [1, 2];\nf(x)\n}"
        `shouldBe` Right
          [ Push 1,
            Store W64 (-16),
            Push 2,
            Store W64 (-8),
            LoadAddr (-16),
            LoadAddr (-32),
            IMemCopy 16,
            LoadAddr (-32),
            ICall (sym "f") 1 1,
            Label ".Lfn_end1"
          ]
    it "後の実引数の一時領域は前の写しの下に取る" $
      mainInstrs "fn f(a: [i64; 1], b: [i64; 1]) {}\nfn main() {\nf([1], [2]);\n}"
        `shouldBe` Right [Push 1, Store W64 (-8), LoadAddr (-8), Push 2, Store W64 (-16), LoadAddr (-16), ICall (sym "f") 2 1, IPop, Push 0, Label ".Lfn_end1"]

  describe "配列の値渡し（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "実引数の配列の型が違う" $ do
      compileSource "fn f(a: [i64; 3]) {}\nfn main() {\nlet b = [1, 2];\nf(b);\n}" `shouldBe` Left "type mismatch: expected [i64; 3], found [i64; 2]"
      compileSource "fn f(a: [i64; 2]) {}\nfn main() {\nlet b = [1i32, 2];\nf(b);\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found [i32; 2]"
    it "実引数の配列リテラルの長さ・要素の型が違う" $ do
      compileSource "fn f(a: [i64; 3]) {}\nfn main() {\nf([1, 2]);\n}" `shouldBe` Left "array length mismatch: expected 3, found 2"
      compileSource "fn f(a: [i32; 2]) {}\nfn main() {\nf([1i64, 2]);\n}" `shouldBe` Left "type mismatch: expected i32, found i64"
    it "配列の仮引数に配列でない値を渡す" $ do
      compileSource "fn f(a: [i64; 2]) {}\nfn main() {\nf(1);\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found integer literal"
      compileSource "fn f(a: [i64; 2]) {}\nfn main() {\nlet b = [1, 2];\nf(&b);\n}" `shouldBe` Left "type mismatch: expected [i64; 2], found &[i64; 2]"
    it "要素がスライス・&strの配列の仮引数も書ける（step058）" $ do
      compileSource "fn f(a: [&[i64]; 2]) {}\nfn main() {}" `shouldBe` Right ()
      compileSource "fn f(a: [&str; 2]) {}\nfn main() {}" `shouldBe` Right ()
    it "extern \"C\" の関数には従来どおり配列型を書けない" $
      compileSource "extern \"C\" { fn h(a: [i64; 2]); }\nfn main() {}" `shouldBe` Left "type not allowed in extern function signature: [i64; 2] (h)"
    it "配列の仮引数を指すポインタを返すとエラー" $
      compileSource "fn f(a: [i64; 2]) -> &i64 { &a[0] }\nfn main() {}" `shouldBe` Left "cannot return reference to local variable: a"

  describe "compile + codegen + gcc（配列の値渡しの結合テスト）" $ do
    it "仮引数を書き換えても呼び出し側は変わらない・ブロックやifを渡す" $
      compileSourceAndRun
        "static T: [i64; 3] = [1, 2, 3];\nfn sum(a: [i64; 3]) -> i64 {\na[0] = a[0] * 100;\na[0] + a[1] + a[2]\n}\nfn main() -> i64 {\nlet x = [4, 5, 6];\nlet s = sum(x);\nlet t = sum(if s > 0 { T } else { [0; 3] });\ns + t + x[0]\n}"
        `shouldReturn` "520"
    it "後の実引数で元を書き換えても、呼び出し時点の値が渡る" $
      compileSourceAndRun
        "fn f(a: [i64; 2], n: i64) -> i64 { a[0] * 10 + n }\nfn main() -> i64 {\nlet a = [1, 2];\nf(a, { a[0] = 9; a[0] })\n}"
        `shouldReturn` "19"
    it "4個目（%rcx）と7個目以降（スタック渡し）の配列の引数" $
      compileSourceAndRun
        "fn f(p: i64, q: i64, r: i64, a: [i64; 2], s: i64, t: i64, b: [i32; 3], u: i64) -> i64 {\np + q + r + a[0] * 10 + a[1] * 100 + s + t + (b[0] + b[1] + b[2]) as i64 * 1000 + u\n}\nfn main() -> i64 {\nf(1, 2, 3, [4, 5], 6, 7, [1, 2, 3], 8)\n}"
        `shouldReturn` "6567"
    it "*p・static・リテラルを渡す、仮引数の &a と len()、再帰" $
      compileSourceAndRun
        "static T: [i64; 4] = [1, 2, 3, 4];\nfn total(p: &[i64; 4]) -> i64 { p[0] + p[1] + p[2] + p[3] }\nfn rev(a: [i64; 4], k: usize) -> i64 {\nif k == 0 { total(&a) * 100 + a.len() as i64 } else {\nlet t = a[0];\na[0] = a[3];\na[3] = t;\nrev(a, k - 1) + a[0]\n}\n}\nfn main() -> i64 {\nlet q = &T;\nrev(*q, 1) * 10 + rev([0; 4], 0) + T[0]\n}"
        `shouldReturn` "10085"
    it "u8・bool・ポインタの配列" $
      compileSourceAndRun
        "fn f(c: [u8; 2], b: [bool; 2], ps: [&i64; 2]) -> i64 {\nif b[1] { (c[0] as i64) + *ps[1] } else { 0 }\n}\nfn main() -> i64 {\nlet x = 1;\nlet y = 20;\nf([255, 0], [false, true], [&x, &y])\n}"
        `shouldReturn` "275"

  describe "配列の値返し（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        fnInstrs src = (\(fns, _, _) -> [instrs | (_, _, instrs) <- fns]) <$> compileSource src
        mainInstrs src = (\(_, _, instrs) -> instrs) <$> compileSource src
    it "呼ばれる側は戻り先のアドレスを戻り先スロットへスピルし、戻り先へ書き込んでそのアドレスを返す" $
      fnInstrs "fn f() -> [i64; 2] { [1, 2] }\nfn main() {}"
        `shouldBe` Right [[StoreArg 0 W64 (-8), Push 1, Load W64 (-8), StoreInd W64, Push 2, Load W64 (-8), Push 8, IAdd W64, StoreInd W64, Load W64 (-8), Label ".Lfn_end0"]]
    it "配列を返す関数の呼び出しを返すときは、自分の戻り先をそのまま渡す" $
      fnInstrs "fn f() -> [i64; 2] { [1, 2] }\nfn g() -> [i64; 2] { f() }\nfn main() {}"
        `shouldBe` Right
          [ [StoreArg 0 W64 (-8), Push 1, Load W64 (-8), StoreInd W64, Push 2, Load W64 (-8), Push 8, IAdd W64, StoreInd W64, Load W64 (-8), Label ".Lfn_end0"],
            [StoreArg 0 W64 (-8), Load W64 (-8), ICall (sym "f") 1 1, IPop, Load W64 (-8), Label ".Lfn_end1"]
          ]
    it "配列の仮引数は第2引数以降にずれ、一時スロットは戻り先スロットの下に取る" $
      fnInstrs "fn h(a: [i64; 1]) -> [i64; 1] { a }\nfn main() {}"
        `shouldBe` Right [[StoreArg 0 W64 (-16), StoreArg 1 W64 (-24), Load W64 (-24), LoadAddr (-8), IMemCopy 8, LoadAddr (-8), Load W64 (-16), IMemCopy 8, Load W64 (-16), Label ".Lfn_end0"]]
    it "letでは宣言する変数の領域、式文では一時領域を戻り先にする" $
      mainInstrs "fn f() -> [i64; 2] { [1, 2] }\nfn main() {\nlet a = f();\nf();\n}"
        `shouldBe` Right [LoadAddr (-16), ICall (sym "f") 1 1, IPop, LoadAddr (-32), ICall (sym "f") 1 1, IPop, Push 0, Label ".Lfn_end1"]

  describe "配列の値返し（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "返す配列の型が違う" $ do
      compileSource "fn f() -> [i64; 2] { [1, 2, 3] }\nfn main() {}" `shouldBe` Left "array length mismatch: expected 2, found 3"
      compileSource "fn f(a: [i64; 3]) -> [i64; 2] { a }\nfn main() {}" `shouldBe` Left "type mismatch: expected [i64; 2], found [i64; 3]"
      compileSource "fn f() -> [i64; 2] { 5 }\nfn main() {}" `shouldBe` Left "type mismatch: expected [i64; 2], found integer literal"
      compileSource "fn f(c: bool) -> [i64; 2] { if c { return [1, 2, 3]; } [1, 2] }\nfn main() {}" `shouldBe` Left "array length mismatch: expected 2, found 3"
    it "受け取る側の型が違う" $ do
      compileSource "fn f() -> [i64; 2] { [1, 2] }\nfn main() { let x: [i64; 3] = f(); }" `shouldBe` Left "type mismatch: expected [i64; 3], found [i64; 2]"
      compileSource "fn f() -> [i64; 2] { [1, 2] }\nfn main() -> i64 { let x: i64 = f(); x }" `shouldBe` Left "type mismatch: expected i64, found [i64; 2]"
    it "要素がスライス・&strの配列の戻り値も書ける（step058）" $
      compileSource "fn f() -> [&str; 2] { [\"a\", \"b\"] }\nfn main() {}" `shouldBe` Right ()
    it "extern \"C\" の戻り値には従来どおり配列型を書けない" $
      compileSource "extern \"C\" { fn h() -> [i64; 2]; }\nfn main() {}" `shouldBe` Left "type not allowed in extern function signature: [i64; 2] (h)"
    it "戻り値の配列への直接の添字・メソッドは書ける（step057）" $ do
      compileSource "fn f() -> [i64; 2] { [1, 2] }\nfn main() -> i64 { f()[0] }" `shouldBe` Right ()
      compileSource "fn f() -> [i64; 2] { [1, 2] }\nfn main() -> usize { f().len() }" `shouldBe` Right ()
    it "引数の個数の誤り" $
      compileSource "fn f(n: i64) -> [i64; 2] { [n, n] }\nfn main() { let a = f(); }" `shouldBe` Left "wrong number of arguments for f: expected 1, found 0"

  describe "compile + codegen + gcc（配列の値返しの結合テスト）" $ do
    it "let・代入・値渡し・式文・比較で配列を返す関数を使う" $
      compileSourceAndRun
        "fn rev(a: [i64; 3]) -> [i64; 3] {\n[a[2], a[1], a[0]]\n}\nfn pick(c: bool) -> [i64; 3] {\nif c { return rev([1, 2, 3]); }\n[0; 3]\n}\nfn main() -> i64 {\nlet a = rev([4, 5, 6]);\na = pick(true);\nlet s = rev(rev(a));\npick(false);\nif rev(s) == [1, 2, 3] { a[0] * 10 + s[2] } else { 0 }\n}"
        `shouldReturn` "31"
    it "代入では一時領域を戻り先にする（ポインタ経由で代入先を読んでも壊れない）" $
      compileSourceAndRun
        "fn swap(p: &[i64; 2]) -> [i64; 2] { [p[1], p[0]] }\nfn main() -> i64 {\nlet a = [1, 2];\na = swap(&a);\nlet p = &a;\n*p = swap(p);\n*p = swap(p);\na[0] * 10 + a[1]\n}"
        `shouldReturn` "21"
    it "ローカルの配列を返す・ブロック・if・ループの中のreturn" $
      compileSourceAndRun
        "fn make(n: i64) -> [i64; 2] {\nlet i = 0;\nwhile true {\nif i == n { let t = [i, i * i]; return t; }\ni = i + 1;\n}\n{ if n > 0 { [1, 1] } else { [0, 0] } }\n}\nfn main() -> i64 {\nlet a = make(3);\na[0] * 10 + a[1]\n}"
        `shouldReturn` "39"
    it "static・*p を返す、再帰" $
      compileSourceAndRun
        "static T: [i64; 3] = [7, 8, 9];\nfn get(p: &[i64; 3]) -> [i64; 3] { *p }\nfn fill(n: i64) -> [i64; 3] {\nif n == 0 { T } else { let a = fill(n - 1); a[0] = a[0] + 1; a }\n}\nfn main() -> i64 {\nlet q = &T;\nlet a = get(q);\nlet b = fill(5);\nT[0] = 0;\na[0] * 100 + b[0] + T[0]\n}"
        `shouldReturn` "712"
    it "7個以上の引数（スタック渡し）と配列の仮引数を持つ関数" $
      compileSourceAndRun
        "fn f(p: i64, q: i64, r: i64, s: i64, t: i64, u: i64, a: [i64; 2], v: i64) -> [i64; 2] {\n[p + q + r + s + t + u + v, a[0] * a[1]]\n}\nfn main() -> i64 {\nlet x = f(1, 2, 3, 4, 5, 6, [6, 7], 8);\nx[0] * 100 + x[1]\n}"
        `shouldReturn` "2942"
    it "u8・bool・ポインタの配列を返す" $
      compileSourceAndRun
        "fn bytes() -> [u8; 2] { [255, 1] }\nfn flags(c: bool) -> [bool; 2] { [c, !c] }\nfn ptrs(p: &i64, q: &i64) -> [&i64; 2] { [q, p] }\nfn main() -> i64 {\nlet x = 3;\nlet y = 40;\nlet b = bytes();\nlet f = flags(false);\nlet ps = ptrs(&x, &y);\nif f[1] { (b[0] as i64) + (b[1] as i64) + *ps[0] } else { 0 }\n}"
        `shouldReturn` "296"

  describe "配列の配列（parse）" $ do
    let parseSource src = tokenize src >>= fmap splitMain . parse
    it "ネストした配列リテラルと、段ごとの添字への代入" $
      parseSource "fn main() {\nlet a = [[1, 2], [3, 4]];\na[i][j] = 1;\na[i] = b;\n}"
        `shouldBe` Right
          ( [],
            [ SLetInferred "a" (ArrayLit [ArrayLit [Lit 1, Lit 2], ArrayLit [Lit 3, Lit 4]]),
              SAssignPlace (Index (Index (Var "a") (Var "i")) (Var "j")) (Lit 1),
              SAssignPlace (Index (Var "a") (Var "i")) (Var "b")
            ],
            UnitLit
          )

  describe "配列の配列（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        mainInstrs src = (\(_, _, is) -> is) <$> compileSource src
        isCopy (IMemCopy _) = True
        isCopy _ = False
    it "リテラルは末端の値を行優先で隙間なく格納する" $
      mainInstrs "fn main() { let a = [[1, 2], [3, 4]]; }"
        `shouldBe` Right
          [Push 1, Store W64 (-32), Push 2, Store W64 (-24), Push 3, Store W64 (-16), Push 4, Store W64 (-8), Push 0, Label ".Lfn_end0"]
    it "添字は段ごとに範囲を検査し、要素の実サイズを掛ける" $
      fmap (drop 8) (mainInstrs "fn main() -> i64 { let a = [[1, 2], [3, 4]]; a[1][0] }")
        `shouldBe` Right
          ( [LoadAddr (-32), Push 1, IBoundsCheck 2, Push 16, IMul W64, IAdd W64]
              ++ [Push 0, IBoundsCheck 2, Push 8, IMul W64, IAdd W64, LoadInd W64, Label ".Lfn_end0"]
          )
    it "左辺に副作用が無ければ、行のコピーに一時領域を作らない" $
      filter isCopy <$> mainInstrs "fn main() { let a = [[1, 2], [3, 4]]; a[0] = a[1]; }"
        `shouldBe` Right [IMemCopy 16]

  describe "配列の配列（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        inMain body = compileSource ("fn main() {\nlet m = [[1, 2], [3, 4]];\n" ++ body ++ "\n}")
    it "行の長さが揃わない・型注釈と違う" $ do
      inMain "let a = [[1, 2], [3]];" `shouldBe` Left "type mismatch: [i64; 2] and [i64; 1]"
      inMain "let a: [[i64; 2]; 2] = [[1, 2], [3]];" `shouldBe` Left "array length mismatch: expected 2, found 1"
      inMain "let a: [[i64; 2]; 2] = [[1u8, 2], [3, 4]];" `shouldBe` Left "type mismatch: expected i64, found u8"
    it "代入の型・段の深さが違う" $ do
      inMain "m[0] = 5;" `shouldBe` Left "type mismatch: expected [i64; 2], found integer literal"
      inMain "m[0] = [[1, 2], [3, 4]];" `shouldBe` Left "type mismatch: expected i64, found [i64; 2]"
      inMain "m[0] = m;" `shouldBe` Left "type mismatch: expected [i64; 2], found [[i64; 2]; 2]"
      inMain "let x: i64 = m[0];" `shouldBe` Left "type mismatch: expected i64, found [i64; 2]"
      inMain "m[0][0][0];" `shouldBe` Left "cannot index into a value of type i64"
    it "範囲外のリテラルの添字は段ごとに検出する" $ do
      inMain "m[2][0];" `shouldBe` Left "index out of bounds: the length is 2 but the index is 2"
      inMain "m[0][3];" `shouldBe` Left "index out of bounds: the length is 2 but the index is 3"
      inMain "m[2] = [0, 0];" `shouldBe` Left "index out of bounds: the length is 2 but the index is 2"
    it "要素がスライス・&strの配列はどの段でも書ける（step058）" $ do
      inMain "let a = [[\"a\"]];" `shouldBe` Right ()
      inMain "let s: &[i64] = &m[0];\nlet a = [[s]; 2];" `shouldBe` Right ()
      compileSource "fn main() { let a: [[&str; 1]; 1] = 0; }" `shouldBe` Left "type mismatch: expected [[&str; 1]; 1], found integer literal"
    it "ローカルの配列の要素を指すポインタを返す・staticへ入れる" $ do
      compileSource "fn f() -> &i64 { let m = [[1, 2]]; &m[0][1] }\nfn main() {}" `shouldBe` Left "cannot return reference to local variable: m"
      compileSource "fn f() -> &[i64; 2] { let m = [[1, 2]]; &m[0] }\nfn main() {}" `shouldBe` Left "cannot return reference to local variable: m"
      compileSource "fn f(p: &[[i64; 2]; 2]) -> &i64 { &p[0][1] }\nfn main() {}" `shouldBe` Right ()
      compileSource "fn f(ps: [&[i64; 2]; 2]) -> &i64 { &ps[0][1] }\nfn main() {}" `shouldBe` Right ()
      compileSource "static X: i64 = 0;\nstatic T: [[&i64; 1]; 1] = [[&X]];\nfn main() { let x = 1; T[0][0] = &x; }" `shouldBe` Left "cannot store reference to local variable in static: T"
    it "mainの戻り値・staticの初期値" $ do
      compileSource "fn main() -> [[i64; 2]; 2] { [[1, 2], [3, 4]] }" `shouldBe` Left "invalid return type for main: [[i64; 2]; 2]"
      compileSource "static T: [[i64; 2]; 2] = [[1, 2], [3]];\nfn main() {}" `shouldBe` Left "array length mismatch: expected 2, found 1"
      compileSource "static T: [[i64; 2]; 2] = [1, 2];\nfn main() {}" `shouldBe` Left "array must be initialized with an array literal"
      compileSource "static T: [[i64; 2]; 2] = [[1, 2], [3, 4]];\nstatic P: &i64 = &T[1][2];\nfn main() {}" `shouldBe` Left "index out of bounds: the length is 2 but the index is 2"

  describe "compile + codegen + gcc（配列の配列の結合テスト）" $ do
    it "行列の積・行のコピー・行のスライス（sample/samp052-0.sl）" $
      compileSourceAndRun
        "static UNIT: [[i64; 2]; 2] = [[1, 0], [0, 1]];\n\nfn mul(a: [[i64; 2]; 2], b: [[i64; 2]; 2]) -> [[i64; 2]; 2] {\n    [[a[0][0] * b[0][0] + a[0][1] * b[1][0], a[0][0] * b[0][1] + a[0][1] * b[1][1]],\n     [a[1][0] * b[0][0] + a[1][1] * b[1][0], a[1][0] * b[0][1] + a[1][1] * b[1][1]]]\n}\n\nfn sum(row: &[i64]) -> i64 {\n    let s = 0;\n    let i: usize = 0;\n    while i < row.len() {\n        s = s + row[i];\n        i = i + 1;\n    }\n    s\n}\n\nfn main() -> i64 {\n    let m = [[1, 2], [3, 4]];\n    m[1][0] = 5;\n    m[0] = m[1];\n    let r = m[0];\n    if mul(m, UNIT) == m { sum(&m[1]) + r[0] } else { 0 }\n}\n"
        `shouldReturn` "14"
    it "3重の配列" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet t: [[[i64; 2]; 3]; 2] = [[[0; 2]; 3]; 2];\nlet i: usize = 0;\nwhile i < t.len() {\nlet j: usize = 0;\nwhile j < t[i].len() {\nlet k: usize = 0;\nwhile k < t[i][j].len() { t[i][j][k] = (i * 100 + j * 10 + k) as i64; k = k + 1; }\nj = j + 1;\n}\ni = i + 1;\n}\nlet u = t;\nt[1][0] = [7, 8];\nif u == [[[0, 1], [10, 11], [20, 21]], [[100, 101], [110, 111], [120, 121]]] { if u != t { t[1][0][1] * 1000 + u[1][2][1] } else { 1 } } else { 0 }\n}"
        `shouldReturn` "8121"
    it "u8・i32・bool・ポインタの要素" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet b: [[u8; 3]; 2] = [[1, 2, 3], [4, 5, 255]];\nlet c: [[i32; 2]; 2] = [[-1, 2], [3, 4]];\nc[0][0] = -7;\nc[1] = c[0];\nlet f = [[true, false], [false, true]];\nlet x = 5;\nlet ps = [[&x, &x], [&x, &x]];\n*ps[1][0] = 9;\nb[0] = b[1];\nif f[1][1] { (b[0][2] as i64) + (c[1][0] as i64) + x } else { 0 }\n}"
        `shouldReturn` "257"
    it "値渡し・値返し（呼び出し側は変わらない）" $
      compileSourceAndRun
        "fn t(m: [[i64; 2]; 3]) -> [[i64; 3]; 2] {\nlet r = [[0; 3]; 2];\nlet i: usize = 0;\nwhile i < 3 { r[0][i] = m[i][0]; r[1][i] = m[i][1]; i = i + 1; }\nm[0][0] = 99;\nr\n}\nfn row(m: [[i64; 3]; 2], i: usize) -> [i64; 3] { m[i] }\nfn first(a: [i64; 3]) -> i64 { a[0] }\nfn main() -> i64 {\nlet m = [[1, 2], [3, 4], [5, 6]];\nlet r = t(m);\nif r == [[1, 3, 5], [2, 4, 6]] { m[0][0] * 100 + first(row(r, 1)) * 10 + first(r[0]) } else { 0 }\n}"
        `shouldReturn` "121"
    it "static（アドレスの定数・行の読み書き）" $
      compileSourceAndRun
        "const N: usize = 2;\nstatic T: [[i64; N]; 3] = [[1, 2], [3, 4], [0; N]];\nstatic P: &i64 = &T[1][1];\nstatic R: &[i64; 2] = &T[1];\nstatic B: [[u8; 2]; 2] = [[250, 1], [2, 3]];\nfn main() -> i64 {\nT[2] = T[0];\nT[0] = [8, 9];\n*P = 5;\nlet q = &T;\nq[2][0] = q[2][0] + R[1];\nT[2][0] * 100 + T[0][1] * 10 + T[2][1] + B[1][0] as i64\n}"
        `shouldReturn` "694"
    it "リテラルの要素に変数・関数呼び出し・if・ブロックを書く、[e; N] の e は1回だけ評価する" $
      compileSourceAndRun
        "static C: i64 = 0;\nfn f() -> [i64; 2] { C = C + 1; [C, C * 2] }\nfn g() -> [[i64; 2]; 2] { [f(), [5, 6]] }\nfn main() -> i64 {\nlet r = [3, 4];\nlet m = [r, f(), if C == 1 { [7, 8] } else { r }, { let t = 9; [t, t] }];\nlet n = [f(); 3];\nlet h = g();\nif m == [[3, 4], [1, 2], [7, 8], [9, 9]] { if n == [[2, 4]; 3] { h[0][0] * 10 + C } else { 1 } } else { 0 }\n}"
        `shouldReturn` "33"
    it "要素が配列のスライスと、配列の配列へのポインタ" $
      compileSourceAndRun
        "fn total(s: &[[i64; 2]]) -> i64 {\nlet t = 0;\nlet i: usize = 0;\nwhile i < s.len() { t = t + s[i][0] * s[i][1]; i = i + 1; }\ns[0] = [0, 0];\nt\n}\nfn get(p: &[[i64; 2]; 3], i: usize) -> &[i64; 2] { &p[i] }\nfn main() -> i64 {\nlet m = [[1, 2], [3, 4], [5, 6]];\nlet a = total(&m);\nlet r = get(&m, 2);\nr[0] = 7;\na * 100 + m[2][0] * 10 + (*&m)[0][0]\n}"
        `shouldReturn` "4470"
    it "右辺の行は作り終えてから写す（要素の入れ替え）" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet m = [[1, 2], [3, 4]];\nm[0] = [m[0][1], m[0][0]];\nm = [m[1], m[0]];\nm[1];\nm[0][0] * 1000 + m[0][1] * 100 + m[1][0] * 10 + m[1][1]\n}"
        `shouldReturn` "3421"
    it "左辺の評価が右辺の変数を書き換えても、書き換える前の値を写す" $
      compileSourceAndRun
        "static B: [i64; 2] = [1, 2];\nfn g(p: &[i64; 2]) -> &[i64; 2] { B[0] = B[0] + 8; p }\nfn i() -> usize { B[0] = B[0] + 8; 1 }\nfn main() -> i64 {\nlet a = [0, 0];\nlet m = [[0, 0], [0, 0]];\n*g(&a) = B;\nm[i()] = B;\na[0] * 1000 + m[1][0] * 100 + B[0]\n}"
        `shouldReturn` "1917"
    it "配列リテラルどうしの比較で要素の型を合わせる" $
      compileSourceAndRun
        "fn main() -> i64 {\nif [[1, 2]] == [[1u8, 2]] { if [[1, 2], [3, 4]] != [[1, 2], [3, 5]] { 1 } else { 2 } } else { 0 }\n}"
        `shouldReturn` "1"
    it "範囲外の添字は段ごとに実行時エラーになる" $ do
      compileSourceAndRunExit "fn main() -> i64 {\nlet m = [[1, 2], [3, 4]];\nlet i: usize = 2;\nm[i][0]\n}" `shouldReturn` (ExitFailure 1, "index out of bounds")
      compileSourceAndRunExit "fn main() -> i64 {\nlet m = [[1, 2], [3, 4]];\nlet i: usize = 2;\nm[0][i]\n}" `shouldReturn` (ExitFailure 1, "index out of bounds")
      compileSourceAndRunExit "fn main() -> i64 {\nlet m = [[1, 2], [3, 4]];\nlet i: usize = 2;\nm[i].len() as i64\n}" `shouldReturn` (ExitFailure 1, "index out of bounds")
      compileSourceAndRunExit "fn main() -> i64 {\nlet m = [[1, 2], [3, 4]];\nlet i: usize = 2;\n{ m[i] = [0, 0]; 0 }\n}" `shouldReturn` (ExitFailure 1, "index out of bounds")
      compileSourceAndRunExit "fn main() -> i64 {\nlet m = [[1, 2], [3, 4]];\nlet i: usize = 2;\n{ let r = m[i]; r[0] }\n}" `shouldReturn` (ExitFailure 1, "index out of bounds")

  describe "構造体（tokenize/parse）" $ do
    let parseSource src = tokenize src >>= parse
        parseBody src = splitMain <$> parseSource src
        point = StructLit "Point"
    it "定義（末尾の , は任意）" $ do
      fmap progStructs (parseSource "struct P { x: i64, q: &P, a: [Q; 2], }\nstruct Q { b: u8 }")
        `shouldBe` Right
          [ StructDecl Private "P" [(Private, "x", TyInt Signed W64), (Private, "q", TPtr (TStruct "P")), (Private, "a", TArray (TStruct "Q") (Lit 2))],
            StructDecl Private "Q" [(Private, "b", TyInt Unsigned W8)]
          ]
    it "構造体とフィールドの公開範囲" $
      fmap progStructs (parseSource "pub struct P { pub x: i64, y: u8 }\nstruct Q { pub z: i64 }")
        `shouldBe` Right
          [ StructDecl Public "P" [(Public, "x", TyInt Signed W64), (Private, "y", TyInt Unsigned W8)],
            StructDecl Private "Q" [(Public, "z", TyInt Signed W64)]
          ]
    it "リテラル（省略記法 { x } は { x: x }）" $
      parseBody "fn main() {\nlet p = Point { x: 1, y, };\n}"
        `shouldBe` Right ([], [SLetInferred "p" (point [("x", Lit 1), ("y", Var "y")])], UnitLit)
    it "フィールドの参照・代入は添字・メソッド呼び出しと同じ優先順位" $
      parseBody "fn main() {\na[0].p.x = -s.x;\n&s.items.len()\n}"
        `shouldBe` Right
          ( [],
            [SAssignPlace (Field (Field (Index (Var "a") (Lit 0)) "p") "x") (Neg (Field (Var "s") "x"))],
            AddrOf (MethodCall (Field (Var "s") "items") "len" [])
          )
    it "条件式の 名前 { は本体の始まりとみなす" $ do
      parseBody "fn main() {\nif x { y }\n}" `shouldBe` Right ([], [], If [(Var "x", ([], Var "y"))] Nothing)
      parseBody "fn main() {\nwhile a < b { c = 1; }\n}" `shouldBe` Right ([], [], While (Lt (Var "a") (Var "b")) ([SAssign "c" (Lit 1)], UnitLit))
    it "条件式の中のリテラルは、括弧の中にだけ書ける" $ do
      parseBody "fn main() {\nif p == Point { x: 1, y: 2 } { 1 }\n}" `shouldBe` Left "struct literal is not allowed in condition (surround it with parentheses)"
      parseBody "fn main() {\nif p == (Point { x: 1 }) { 1 }\n}" `shouldBe` Right ([], [], If [(Eq (Var "p") (point [("x", Lit 1)]), ([], Lit 1))] Nothing)
      parseBody "fn main() {\nif f(Point { x: 1 }) { 1 }\n}" `shouldBe` Right ([], [], If [(Call "f" [point [("x", Lit 1)]], ([], Lit 1))] Nothing)
    it "構文エラー" $ do
      parseSource "struct E {}" `shouldBe` Left "empty struct is not supported: E"
      parseSource "struct i64 { x: u8 }" `shouldBe` Left "cannot redefine built-in type: i64"
      parseSource "struct str { x: u8 }" `shouldBe` Left "cannot redefine built-in type: str"
      parseSource "struct P { x }" `shouldBe` Left "expected ':' and type after field name: x"
      parseSource "struct P { pub pub x: i64 }" `shouldSatisfy` isLeft

  describe "構造体（compile）" $ do
    let mainInstrs src = (\(_, _, is) -> is) <$> (tokenize src >>= parse >>= compileMain)
    it "フィールドをアラインメントに揃えて並べ、書いた順に格納する" $
      mainInstrs "struct M { a: u8, b: i64, c: u8, d: i32, e: bool }\nfn main() { let m = M { b: 2, a: 1, c: 3, d: 4, e: true }; }"
        `shouldBe` Right
          [Push 2, Store W64 (-24), Push 1, Store W8 (-32), Push 3, Store W8 (-16), Push 4, Store W32 (-12), Push 1, Store W32 (-8), Push 0, Label ".Lfn_end0"]
    it "ローカルの構造体のフィールドは直接、ポインタの先はアドレスから読む" $ do
      fmap (drop 4) (mainInstrs "struct P { x: i64, y: i64 }\nfn main() -> i64 { let p = P { x: 1, y: 2 }; p.y }")
        `shouldBe` Right [Load W64 (-8), Label ".Lfn_end0"]
      fmap (drop 6) (mainInstrs "struct P { x: i64, y: i64 }\nfn main() -> i64 { let p = P { x: 1, y: 2 }; let q = &p; q.y }")
        `shouldBe` Right [Load W64 (-24), Push 8, IAdd W64, LoadInd W64, Label ".Lfn_end0"]

  describe "構造体（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        inMain body = compileSource ("struct Point { x: i64, y: i64 }\nfn main() {\nlet p = Point { x: 1, y: 2 };\n" ++ body ++ "\n}")
    it "定義の誤り" $ do
      compileSource "struct A { x: i64 }\nstruct A { y: i64 }\nfn main() {}" `shouldBe` Left "struct already declared: A"
      compileSource "struct A { x: i64, x: u8 }\nfn main() {}" `shouldBe` Left "field already declared: x (A)"
      compileSource "struct A { x: Foo }\nfn main() {}" `shouldBe` Left "unsupported type: Foo"
      compileSource "struct A { s: &str }\nfn main() {}" `shouldBe` Right ()
      compileSource "struct A { s: &[i64], t: &[A] }\nfn main() {}" `shouldBe` Right ()
    it "自分自身を値として含む型" $ do
      compileSource "struct A { a: A }\nfn main() {}" `shouldBe` Left "recursive struct has infinite size: A"
      compileSource "struct A { b: [B; 2] }\nstruct B { a: A }\nfn main() {}" `shouldBe` Left "recursive struct has infinite size: A"
      compileSource "struct A { a: &A, b: &B }\nstruct B { a: A }\nfn main() {}" `shouldBe` Right ()
    it "未定義の型名" $ do
      compileSource "fn main() { let x: Foo = 1; }" `shouldBe` Left "unsupported type: Foo"
      compileSource "fn f(x: &Foo) {}\nfn main() {}" `shouldBe` Left "unsupported type: Foo"
      compileSource "static S: Foo = 1;\nfn main() {}" `shouldBe` Left "unsupported type: Foo"
      compileSource "extern \"C\" { fn f(x: &Foo); }\nfn main() {}" `shouldBe` Left "unsupported type: Foo"
      inMain "let q = Foo { x: 1 };" `shouldBe` Left "undeclared struct: Foo"
    it "リテラルのフィールドの過不足" $ do
      inMain "p = Point { x: 1 };" `shouldBe` Left "missing field in Point: y"
      inMain "p = Point { x: 1, y: 2, x: 3 };" `shouldBe` Left "field specified more than once: x (Point)"
      inMain "p = Point { x: 1, y: 2, z: 3 };" `shouldBe` Left "no field named z in Point"
      inMain "p = Point { x: 1, y: true };" `shouldBe` Left "type mismatch: expected i64, found bool"
      inMain "p = Point { x: 1, y: [1, 2] };" `shouldBe` Left "type mismatch: expected i64, found [i64; 2]"
    it "フィールドの参照" $ do
      inMain "p.z;" `shouldBe` Left "no field named z in Point"
      inMain "p.x.y;" `shouldBe` Left "no field named y for type i64"
      inMain "let q = &p; let r = &q; r.x;" `shouldBe` Left "no field named x for type &&Point"
      inMain "Point { x: 1, y: 2 }.x;" `shouldBe` Right ()
      inMain "let b: bool = p.x;" `shouldBe` Left "type mismatch: expected bool, found i64"
    it "構造体の型の不一致・値としての使用" $ do
      inMain "let n: i64 = p;" `shouldBe` Left "type mismatch: expected i64, found Point"
      inMain "p = 5;" `shouldBe` Left "type mismatch: expected Point, found integer literal"
      inMain "p = [1, 2];" `shouldBe` Left "type mismatch: expected Point, found [i64; 2]"
      inMain "let n: i64 = Point { x: 1, y: 2 };" `shouldBe` Left "type mismatch: expected i64, found Point"
      compileSource "struct Point { x: i64, y: i64 }\nstruct Q { x: i64, y: i64 }\nfn main() { let p = Point { x: 1, y: 2 }; let q: Q = p; }" `shouldBe` Left "type mismatch: expected Q, found Point"
      inMain "let n = p + p;" `shouldBe` Left "type mismatch: expected Point, found arithmetic expression"
    it "比較はできない（構造体の配列も）" $ do
      inMain "p == p;" `shouldBe` Left "cannot compare structs"
      inMain "p < p;" `shouldBe` Left "cannot compare structs"
      inMain "let a = [p, p]; a == a;" `shouldBe` Left "cannot compare structs"
      inMain "&p == &p;" `shouldBe` Right ()
    it "const・pubとexternのシグネチャ" $ do
      compileSource "struct Point { x: i64, y: i64 }\nconst C: Point = 0;\nfn main() {}" `shouldBe` Left "invalid type for constant: C"
      compileSource "struct Point { x: i64, y: i64 }\npub fn f(p: &Point) {}\nfn main() {}" `shouldBe` Left "private struct in public interface: Point (f)"
      compileSource "struct Point { x: i64, y: i64 }\nextern \"C\" { pub fn f(p: &Point); }\nfn main() {}" `shouldBe` Left "private struct in public interface: Point (f)"
      compileSource "struct Point { x: i64, y: i64 }\nextern \"C\" { fn f(p: Point); }\nfn main() {}" `shouldBe` Left "type not allowed in extern function signature: Point (f)"
    it "ローカルの構造体のフィールドを指すポインタを返す" $ do
      compileSource "struct Point { x: i64, y: i64 }\nfn f() -> &i64 { let p = Point { x: 1, y: 2 }; &p.x }\nfn main() {}" `shouldBe` Left "cannot return reference to local variable: p"
      compileSource "struct Point { x: i64, y: i64 }\nfn f() -> &i64 { let p = [Point { x: 1, y: 2 }]; &p[0].y }\nfn main() {}" `shouldBe` Left "cannot return reference to local variable: p"
      compileSource "struct Point { x: i64, y: i64 }\nfn f(p: &Point) -> &i64 { &p.x }\nfn main() {}" `shouldBe` Right ()

  describe "compile + codegen + gcc（構造体の結合テスト）" $ do
    it "入れ子・ポインタ経由の書き換え・構造体の配列（sample/samp053-0.sl）" $
      compileSourceAndRun
        "struct Point { x: i64, y: i64 }\n\nstruct Rect {\n    min: Point,\n    max: Point,\n    tag: u8,\n}\n\nfn area(r: &Rect) -> i64 { (r.max.x - r.min.x) * (r.max.y - r.min.y) }\nfn shift(p: &Point, d: i64) { p.x = p.x + d; }\n\nfn main() -> i64 {\n    let a = Point { x: 1, y: 2 };\n    let r = Rect { min: a, max: Point { x: 4, y: 6 }, tag: b'R' };\n    r.max.x = 5;\n    shift(&r.min, 1);\n    let rs = [r, r];\n    rs[1].min = rs[0].max;\n    area(&rs[0]) * 10 + area(&rs[1]) + a.x\n}\n"
        `shouldReturn` "121"
    it "幅の混在とパディング（隣の要素・フィールドを壊さない）" $
      compileSourceAndRun
        "struct M { a: u8, b: i64, c: u8, d: i32, e: bool, f: () }\nfn main() -> i64 {\nlet m = M { a: 1, b: 2, c: 3, d: -4, e: true, f: () };\nlet ms = [m; 3];\nms[1] = M { a: 255, b: -1, c: 254, d: -1, e: false, f: () };\nms[1].d = 7;\nlet s = 0;\nlet i: usize = 0;\nwhile i < 3 { if ms[i].e { s = s + ms[i].a as i64 + ms[i].b + ms[i].c as i64 + ms[i].d as i64; } i = i + 1; }\ns * 1000 + ms[1].a as i64 + ms[1].b + ms[1].c as i64 + ms[1].d as i64\n}"
        `shouldReturn` "4515"
    it "Cの構造体と配置が一致する（gmtime_r に struct tm を渡す）" $
      compileSourceAndRun
        "struct Tm { sec: i32, min: i32, hour: i32, mday: i32, mon: i32, year: i32, wday: i32, yday: i32, isdst: i32, gmtoff: i64, zone: &u8 }\nextern \"C\" { fn gmtime_r(t: &i64, out: &Tm) -> &Tm; }\nfn main() -> i64 {\nlet t = 86400 * 365 + 3661;\nlet tm = Tm { sec: 0, min: 0, hour: 0, mday: 0, mon: 9, year: 0, wday: 0, yday: 9, isdst: 9, gmtoff: 9, zone: \"x\".as_ptr() };\nlet r = gmtime_r(&t, &tm);\nif *tm.zone == b'G' { tm.gmtoff + (r.year * 10000 + tm.mday * 1000 + tm.wday * 100 + tm.hour * 10 + tm.sec + tm.min + tm.mon + tm.yday + tm.isdst) as i64 } else { 0 }\n}"
        `shouldReturn` "711512"
    it "自分を指すポインタ（mallocした連結リスト）" $
      compileSourceAndRun
        "struct Node { v: i64, next: &Node }\nextern \"C\" { fn malloc(n: usize) -> &Node; }\nfn main() -> i64 {\nlet end = malloc(16);\nlet head = end;\nlet i = 1;\nwhile i < 5 { let n = malloc(16); *n = Node { v: i, next: head }; head = n; i = i + 1; }\nlet s = 0;\nwhile head != end { s = s * 10 + head.v; head = head.next; }\ns\n}"
        `shouldReturn` "4321"
    it "配列のフィールド・構造体のスライス" $
      compileSourceAndRun
        "const N: usize = 3;\nstruct Row { id: u8, items: [i32; N] }\nfn total(rows: &[Row]) -> i64 {\nlet t = 0;\nlet i: usize = 0;\nwhile i < rows.len() {\nlet j: usize = 0;\nwhile j < rows[i].items.len() { t = t + rows[i].items[j] as i64; j = j + 1; }\ni = i + 1;\n}\nrows[0].items = [7, 8, 9];\nt\n}\nfn first(s: &[i32]) -> i32 { s[0] }\nfn main() -> i64 {\nlet r = Row { id: 1, items: [1, 2, 3] };\nlet rows = [r, Row { items: [0; N], id: 2 }];\nrows[1].items[2] = 40;\nlet t = total(&rows);\nlet c = rows[0].items;\nt * 100 + first(&rows[0].items) as i64 * 10 + c[2] as i64 + r.items[0] as i64\n}"
        `shouldReturn` "4680"
    it "ブロック・ifの値、省略記法、右辺のリテラルでの入れ替え" $
      compileSourceAndRun
        "struct Point { x: i64, y: i64 }\nfn main() -> i64 {\nlet x = 1;\nlet y = 2;\nlet p = if x < y { Point { x, y } } else { Point { x: 0, y: 0 } };\np = Point { x: p.y, y: p.x };\nlet q = { let t = p; t.x = t.x + 5; t };\nq;\nif { let c = Point { x: 1, y: 2 }; c.x == 1 } { p.x * 1000 + p.y * 100 + q.x * 10 + q.y } else { 0 }\n}"
        `shouldReturn` "2171"
    it "リテラルは書いた順に評価し、左辺が右辺の変数を書き換えても元の値を写す" $
      compileSourceAndRun
        "struct Point { x: i64, y: i64 }\nstatic C: i64 = 0;\nfn next() -> i64 { C = C + 1; C }\nfn at(p: &Point) -> usize { p.x = 9; 1 }\nfn main() -> i64 {\nlet p = Point { y: next(), x: next() };\nlet a = [p, p];\nlet b = Point { x: 3, y: 4 };\na[at(&b)] = b;\np.x * 1000 + p.y * 100 + a[1].x * 10 + b.x\n}"
        `shouldReturn` "2139"
    it "構造体の配列の範囲外の添字" $
      compileSourceAndRunExit
        "struct Point { x: i64, y: i64 }\nfn main() -> i64 {\nlet a = [Point { x: 1, y: 2 }];\nlet i: usize = 1;\na[i].y\n}"
        `shouldReturn` (ExitFailure 1, "index out of bounds")

  describe "構造体の値渡し・値返し（compile）" $ do
    let compileSource source = tokenize source >>= parse >>= compileMain
        src = "struct P { x: i64, t: u8 }\nfn f(p: P) -> u8 { p.t }\nfn main() -> u8 { let p = P { x: 1, t: 2 }; f(p) }"
    it "呼ばれる側は、渡されたアドレスの先から仮引数の領域へパディングごとまとめて写す" $
      fmap (\(fns, _, _) -> fns) (compileSource src)
        `shouldBe` Right
          [ ( sym "f",
              TyInt Unsigned W8,
              [StoreArg 0 W64 (-24), Load W64 (-24), LoadAddr (-16), IMemCopy 16, Load W8 (-8), Label ".Lfn_end0"]
            )
          ]
    it "呼び出し側は、一時領域に写しを作ってその先頭アドレスを渡す" $
      fmap (\(_, _, is) -> drop 4 is) (compileSource src)
        `shouldBe` Right [LoadAddr (-16), LoadAddr (-32), IMemCopy 16, LoadAddr (-32), ICall (sym "f") 1 1, Label ".Lfn_end1"]

  describe "構造体の値渡し・値返し（意味論エラー）" $ do
    let compileSource body = fmap (const ()) (tokenize (decls ++ body) >>= parse >>= compileMain)
        decls = "struct Point { x: i64, y: i64 }\nstruct Size { x: i64, y: i64 }\nfn f(p: Point) -> Point { p }\nfn g() -> Point { Point { x: 1, y: 2 } }\n"
    it "実引数・返す値の型の不一致" $ do
      compileSource "fn main() { f(Size { x: 1, y: 2 }); }" `shouldBe` Left "type mismatch: expected Point, found Size"
      compileSource "fn main() { let s = Size { x: 1, y: 2 }; f(s); }" `shouldBe` Left "type mismatch: expected Point, found Size"
      compileSource "fn main() { f(1); }" `shouldBe` Left "type mismatch: expected Point, found integer literal"
      compileSource "fn main() { let p = g(); f(&p); }" `shouldBe` Left "type mismatch: expected Point, found &Point"
      compileSource "fn main() { f(g(), g()); }" `shouldBe` Left "wrong number of arguments for f: expected 1, found 2"
      compileSource "fn h() -> Size { g() }\nfn main() {}" `shouldBe` Left "type mismatch: expected Size, found Point"
      compileSource "fn h() -> Size { return g(); g() }\nfn main() {}" `shouldBe` Left "type mismatch: expected Size, found Point"
      compileSource "fn main() { let n: i64 = g(); }" `shouldBe` Left "type mismatch: expected i64, found Point"
    it "mainの戻り値にはできない" $ do
      compileSource "fn main() -> Point { g() }" `shouldBe` Left "invalid return type for main: Point"
      compileSource "fn main() -> [Point; 2] { [g(), g()] }" `shouldBe` Left "invalid return type for main: [Point; 2]"
    it "pub・externのシグネチャには書けない" $ do
      compileSource "pub fn h(p: Point) {}\nfn main() {}" `shouldBe` Left "private struct in public interface: Point (h)"
      compileSource "pub fn h() -> [Point; 2] { [g(), g()] }\nfn main() {}" `shouldBe` Left "private struct in public interface: Point (h)"
      compileSource "extern \"C\" { fn h() -> Point; }\nfn main() {}" `shouldBe` Left "type not allowed in extern function signature: Point (h)"
    it "戻り値への直接のフィールドの参照・比較" $ do
      compileSource "fn main() { g().x; }" `shouldBe` Right ()
      compileSource "fn main() { g() == g(); }" `shouldBe` Left "cannot compare structs"
    it "仮引数の構造体のフィールドを指すポインタを返す" $
      compileSource "fn h(p: Point) -> &i64 { &p.x }\nfn main() {}" `shouldBe` Left "cannot return reference to local variable: p"

  describe "compile + codegen + gcc（構造体の値渡し・値返しの結合テスト）" $ do
    it "値渡し・値返し・構造体の配列の値返し（sample/samp054-0.sl）" $
      compileSourceAndRun
        "struct Point { x: i64, y: i64 }\n\nstruct Rect {\n    min: Point,\n    max: Point,\n    tag: u8,\n}\n\nfn add(a: Point, b: Point) -> Point {\n    a.x = a.x + b.x;\n    a.y = a.y + b.y;\n    a\n}\n\nfn corners(r: Rect) -> [Point; 2] { [r.min, r.max] }\n\nfn main() -> i64 {\n    let p = Point { x: 1, y: 2 };\n    let q = add(p, Point { x: 10, y: 20 });\n    p = add(add(p, q), q);\n    let cs = corners(Rect { min: p, max: q, tag: b'R' });\n    p.x * 100 + p.y + q.x + cs[1].y\n}\n"
        `shouldReturn` "2379"
    it "幅の混在とパディング" $
      compileSourceAndRun
        "struct M { a: u8, b: i64, c: u8, d: i32, e: bool, u: u32 }\nfn f(m: M, n: M) -> M {\nm.a = n.c;\nm.d = m.d * 2;\nM { a: m.a, b: m.b + n.b, c: n.a, d: m.d, e: !n.e, u: n.u }\n}\nfn main() -> i64 {\nlet m = M { a: 1, b: 2, c: 3, d: -4, e: true, u: 4000000000 };\nlet n = M { a: 255, b: -1, c: 254, d: 9, e: false, u: 4294967295 };\nlet r = f(m, n);\nif r.e { r.a as i64 + r.b + r.c as i64 + r.d as i64 + r.u as i64 + m.a as i64 + m.d as i64 } else { 0 }\n}"
        `shouldReturn` "4294967794"
    it "実引数はその時点の値を写し、p = swap(&p) は戻り値を作り終えてから写す" $
      compileSourceAndRun
        "struct Point { x: i64, y: i64 }\nfn swap(p: &Point) -> Point { Point { x: p.y, y: p.x } }\nfn f(p: Point, n: i64) -> i64 { p.x * 10 + n }\nfn main() -> i64 {\nlet p = Point { x: 1, y: 2 };\nlet a = f(p, { p.x = 9; 1 });\np = swap(&p);\na * 100 + p.x * 10 + p.y\n}"
        `shouldReturn` "1129"
    it "再帰・早期のreturn・ブロックとif・リテラルの中の呼び出し・場所への代入・式文" $
      compileSourceAndRun
        "struct Point { x: i64, y: i64 }\nstruct Rect { min: Point, max: Point }\nfn fib(n: i64, p: Point) -> Point {\nif n == 0 { return p; }\nfib(n - 1, Point { x: p.y, y: p.x + p.y })\n}\nfn pick(c: bool, a: Point) -> Point { if c { a } else { let t = a; t.x = 0; t } }\nfn main() -> i64 {\nlet a = [fib(10, Point { x: 0, y: 1 }), pick(false, Point { x: 7, y: 8 })];\nlet r = Rect { min: pick(true, a[0]), max: fib(0, a[1]) };\nlet q = &r.max;\n*q = pick(true, r.min);\nfib(3, a[1]);\na[1] = fib(1, a[1]);\nr.max.x * 1000 + a[1].x * 100 + a[1].y * 10 + r.min.y\n}"
        `shouldReturn` "55969"
    it "7個以上の引数（スカラー・スライス・構造体の配列との混在）" $
      compileSourceAndRun
        "struct Point { x: i64, y: i64 }\nfn g(a: i64, p: Point, b: u8, s: &[i64], q: [Point; 2], c: i64, r: Point) -> Point {\nPoint { x: a + p.x + b as i64 + s[1] + q[1].y, y: c * r.y + s.len() as i64 }\n}\nfn main() -> i64 {\nlet s = [5, 6, 7];\nlet p = g(1, Point { x: 2, y: 3 }, 4, &s, [Point { x: 8, y: 9 }, Point { x: 10, y: 11 }], 12, Point { x: 13, y: 14 });\np.x * 1000 + p.y\n}"
        `shouldReturn` "24171"

  describe "一時値への直接のフィールドの参照・添字（parse）" $ do
    it "ブロック・if・リテラル・関数呼び出しに続けて書ける" $ do
      let parseLet src = splitMain <$> (tokenize ("fn main() { let v = " ++ src ++ "; }") >>= parse)
          letV e = Right ([], [SLetInferred "v" e], UnitLit)
          block e = Block ([], e)
      parseLet "f().a[0].x" `shouldBe` letV (Field (Index (Field (Call "f" []) "a") (Lit 0)) "x")
      parseLet "{ a }[0]" `shouldBe` letV (Index (block (Var "a")) (Lit 0))
      parseLet "if c { a } else { b }.x" `shouldBe` letV (Field (If [(Var "c", ([], Var "a"))] (Just ([], Var "b"))) "x")

  describe "一時値への直接のフィールドの参照・添字（compile）" $ do
    it "関数呼び出しの値は一時領域へ作り、そのアドレスを基底にする" $ do
      let mainInstrs src = (\(_, _, is) -> is) <$> (tokenize src >>= parse >>= compileMain)
          instrs = mainInstrs "fn f() -> [i64; 2] { [1, 2] }\nfn main() -> i64 { f()[1] }"
      fmap (takeWhile (/= Push 1)) instrs `shouldBe` Right [LoadAddr (-16), ICall "_SL4main1f" 1 1, IPop, LoadAddr (-16)]

  describe "一時値への直接のフィールドの参照・添字（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        inMain body = compileSource (tempDecls ++ "fn main() {\n" ++ body ++ "\n}")
    it "一時値の一部のアドレスは取れない" $ do
      inMain "let p = &rect(1).min;" `shouldBe` Left "cannot take address of a temporary value"
      inMain "let p: &i64 = &rect(1).min.x;" `shouldBe` Left "cannot take address of a temporary value"
      inMain "&arr(1)[0];" `shouldBe` Left "cannot take address of a temporary value"
      inMain "&rect(1).ws[0];" `shouldBe` Left "cannot take address of a temporary value"
      inMain "&Point { x: 1, y: 2 }.x;" `shouldBe` Left "cannot take address of a temporary value"
      inMain "&[1, 2][0];" `shouldBe` Left "cannot take address of a temporary value"
      inMain "&{ O }.x;" `shouldBe` Left "cannot take address of a temporary value"
      inMain "let s: &[i64] = &rect(1).ws;" `shouldBe` Left "cannot take address of a temporary value"
      inMain "&pts()[0].x;" `shouldBe` Left "cannot take address of a temporary value"
    it "一時値の一部へは代入できない" $ do
      inMain "rect(1).min.x = 1;" `shouldBe` Left "cannot assign to a temporary value"
      inMain "rect(1).min = O;" `shouldBe` Left "cannot assign to a temporary value"
      inMain "arr(1)[0] = 1;" `shouldBe` Left "cannot assign to a temporary value"
      inMain "pts()[0].x = 1;" `shouldBe` Left "cannot assign to a temporary value"
      inMain "[1, 2][0] = 3;" `shouldBe` Left "cannot assign to a temporary value"
      inMain "rect(1).ws = arr(1);" `shouldBe` Left "cannot assign to a temporary value"
    it "添字の範囲・型" $ do
      inMain "arr(1)[3];" `shouldBe` Left "index out of bounds: the length is 3 but the index is 3"
      inMain "[1, 2][5];" `shouldBe` Left "index out of bounds: the length is 2 but the index is 5"
      inMain "arr(1)[true];" `shouldBe` Left "type mismatch: expected usize, found bool"
      inMain "let x: u8 = arr(1)[0];" `shouldBe` Left "type mismatch: expected u8, found i64"
      inMain "let x: bool = [1, 2][0];" `shouldBe` Left "type mismatch: expected bool, found i64"
      inMain "let x: [u8; 3] = [[1, 2], [3, 4]][0];" `shouldBe` Left "type mismatch: expected [u8; 3], found [i64; 2]"
    it "フィールドの誤り" $ do
      inMain "rect(1).z;" `shouldBe` Left "no field named z in Rect"
      inMain "rect(1).min.z;" `shouldBe` Left "no field named z in Point"
      inMain "arr(1).x;" `shouldBe` Left "no field named x for type [i64; 3]"
      inMain "rect(1)[0];" `shouldBe` Left "cannot index into a value of type Rect"
      inMain "rect(1).len();" `shouldBe` Left "no method named len for type Rect"

  describe "compile + codegen + gcc（一時値への直接のフィールドの参照・添字の結合テスト）" $ do
    it "sample/samp057-0.sl" $
      compileSourceAndRun "struct Point { x: i64, y: i64 }\nstruct Rect { min: Point, max: Point, ws: [i64; 3] }\n\nfn rect(d: i64) -> Rect {\n    Rect { min: Point { x: d, y: 2 }, max: Point { x: 10, y: 20 }, ws: [7, 8, 9] }\n}\n\nfn rev(a: [i64; 3]) -> [i64; 3] { [a[2], a[1], a[0]] }\n\nfn main() -> i64 {\n    let i: usize = 1;\n    let a = rect(1).max.x;\n    let b = rect(1).ws[i];\n    let c = rev([1, 2, 3])[0];\n    let d = [100, 200][i];\n    let p = rect(5).min;\n    a + b + c + d + p.x + rev(rect(1).ws).len() as i64\n}\n" `shouldReturn` "229"
    it "関数・リテラル・ブロック・ifの値への .x・[i]" $
      compileSourceAndRun (tempDecls ++ "fn main() -> i64 {\nlet c = true;\nlet p = Point { x: 7, y: 8 };\nlet a = [1, 2];\nlet v = if c { a } else { [3, 4] }[1];\nlet w = { let t = [8, 9]; t }[0];\nrect(1).min.x + arr(2)[1] * 10 + v * 100 + w * 1000 + Point { x: 5, y: 6 }.y * 10000 + { p }.x * 100000 + if c { p } else { O }.y * 1000000\n}") `shouldReturn` "8768231"
    it "フィールドと添字の連鎖" $
      compileSourceAndRun (tempDecls ++ "fn main() -> i64 {\nlet i: usize = 1;\npts()[i].x + rect(4).ws[i] * 10 + rect(1).max.y * 100 + [pts(), pts()][1][i].y * 10000 + [rect(6)][0].ws[2] * 100000\n}") `shouldReturn` "842053"
    it ".len() は一時値を評価する" $
      compileSourceAndRun (tempDecls ++ "fn main() -> i64 {\nlet n = arr(1).len() + rect(2).ws.len() * 10 + [arr(3)][0].len() * 100 + [idx(4), 2].len() * 1000;\nn as i64 * 10000 + LOG\n}") `shouldReturn` "23331234"
    it "評価は1回で、一時値 → 添字の順" $
      compileSourceAndRun (tempDecls ++ "fn main() -> i64 {\nlet v = arr(1)[idx(2)] + rect(3).ws[idx(4)];\nv * 10000 + LOG\n}") `shouldReturn` "61234"
    it "添字の式のブロック・別の一時値が一時領域を壊さない" $
      compileSourceAndRun (tempDecls ++ "fn main() -> i64 {\nlet a = arr(10)[{ let k = [7, 7, 7, 1]; k[3] as usize }];\nlet b = arr(20)[arr(0)[2] as usize];\nlet c = pts()[[0, 1][arr(1)[0] as usize]].x;\na * 1000 + b * 10 + c\n}") `shouldReturn` "11223"
    it "一時値の一部の配列どうしの比較" $
      compileSourceAndRun (tempDecls ++ "fn main() -> i64 {\nlet n = 0;\nif rect(1).ws == rect(1).ws { n = n + 1; }\nif rect(1).ws != rect(2).ws { n = n + 10; }\nif rect(3).ws == arr(3) { n = n + 100; }\nif [3, 4, 5] == rect(3).ws { n = n + 1000; }\nif rect(1).ws == rect(2).ws { n = n + 10000; }\nif [arr(1), arr(2)][1] == rect(2).ws { n = n + 100000; }\nn\n}") `shouldReturn` "101111"
    it "一時値の一部のコピー・値渡し・値返し・式文" $
      compileSourceAndRun (tempDecls ++ "fn main() -> i64 {\nlet p = rect(5).max;\np = pts()[1];\nlet m = [[0; 3]; 2];\nm[idx(1)] = rect(6).ws;\nm[0] = [arr(1), arr(7)][1];\nrect(1).min;\narr(1)[0];\np.x + m[1][2] * 10 + m[0][0] * 100 + add(rect(8).min, pts()[0]) * 1000 + first(9).x * 100000\n}") `shouldReturn` "909783"
    it "ポインタを経由した先の読み書き・アドレスの取得" $
      compileSourceAndRun (tempDecls ++ "fn main() -> i64 {\nrefs().p.x = 30;\nrefs().a[1] = 60;\nlet q = &refs().p.y;\n*q = 40;\nlet r = &refs().a[0];\n*r = 50;\n*refs().p = Point { x: refs().p.x + 1, y: O.y };\nO.x + O.y * 100 + T[0] * 10000 + T[1] * 1000000 + (*refs().p).x\n}") `shouldReturn` "60504062"
    it "ループの条件と本体" $
      compileSourceAndRun (tempDecls ++ "fn main() -> i64 {\nlet i: usize = 0;\nlet s = 0;\nwhile (i as i64) < rect(1).ws[2] {\ns = s * 10 + arr(i as i64)[i] + Point { x: 1, y: 2 }.x;\ni = i + 1;\n}\ns\n}") `shouldReturn` "135"
    it "型の決まらない配列リテラルの要素は使う側の型に合わせる" $
      compileSourceAndRun (tempDecls ++ "fn main() -> i64 {\nlet x: u8 = [250, 251][1];\nlet y = [[1, 2], [3, 4]][1][0] + x;\nlet z: [u8; 2] = [[1, 2], [3, 4]][1];\nlet w: i32 = { [5, 6] }[0];\nlet t = [1, 5000000000][1];\ny as i64 + z[1] as i64 * 1000 + w as i64 * 10000 + t\n}") `shouldReturn` "5000054254"
    it "範囲外の添字は実行時エラー" $ do
      compileSourceAndRunExit (tempDecls ++ "fn main() -> i64 {\nlet i: usize = 3;\narr(1)[i]\n}") `shouldReturn` (ExitFailure 1, "index out of bounds")
      compileSourceAndRunExit (tempDecls ++ "fn main() -> i64 {\nlet i: usize = 1;\n[rect(1)][i].ws.len() as i64\n}") `shouldReturn` (ExitFailure 1, "index out of bounds")

  describe "2スロットの値の間接読み書き（compile・codegen）" $ do
    it "1つのアドレスからスロットの順に読み、後ろのスロットから書く" $
      codegen [] [] [("f", TUnit, [LoadAddr (-16), LoadIndSlots 2, LoadAddr (-32), StoreIndSlots 2, Push 0])] Nothing
        `shouldContain` "    pushq %rax\n    popq  %rax\n    pushq (%rax)\n    pushq 8(%rax)\n    leaq  -32(%rbp), %rax\n    pushq %rax\n    popq  %rcx\n    popq  8(%rcx)\n    popq  (%rcx)\n"
    it "*q = *p は LoadIndSlots・StoreIndSlots になる" $ do
      let instrs = (\(_, _, is) -> is) <$> (tokenize "fn main() { let s = \"a\"; let p = &s; *p = *p; }" >>= parse >>= compileMain)
      fmap (\is -> [i | i <- is, i `elem` [LoadIndSlots 2, StoreIndSlots 2]]) instrs `shouldBe` Right [LoadIndSlots 2, StoreIndSlots 2]

  describe "スライス・&strの要素・フィールド・ポインタ（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        inMain body = compileSource (slotsDecls ++ "fn main() {\n" ++ body ++ "\n}")
    it "比較" $ do
      inMain "let a = [\"a\"];\na == a;" `shouldBe` Left "cannot compare [&str; 1] (elements of type &str cannot be compared)"
      inMain "let a = [[\"a\"]];\na != a;" `shouldBe` Left "cannot compare [[&str; 1]; 1] (elements of type &str cannot be compared)"
      inMain "let x = [1];\nlet s: &[i64] = &x;\nlet a = [s];\na == a;" `shouldBe` Left "cannot compare [&[i64]; 1] (elements of type &[i64] cannot be compared)"
      inMain "tok(1).text == \"a\";" `shouldBe` Right ()
    it "要素・フィールドの型" $ do
      inMain "let a = [\"a\", 1];" `shouldBe` Left "type mismatch: expected &str, found integer literal"
      inMain "let x = [1];\nlet y = [1, 2];\nlet a = [&x, &y];" `shouldBe` Left "type mismatch: &[i64; 1] and &[i64; 2]"
      inMain "let x = [1];\nlet s: &[i64] = &x;\nlet a = [s, &x];" `shouldBe` Left "type mismatch: &[i64] and &[i64; 1]"
      inMain "let x = [1u8];\nlet a: [&[i64]; 1] = [&x];" `shouldBe` Left "type mismatch: expected &[i64], found &[u8; 1]"
      inMain "let t = Token { text: 1, kind: 1 };" `shouldBe` Left "type mismatch: expected &str, found integer literal"
      inMain "let x = [1];\nlet a = [&x];\nlet b: [&[i64]; 1] = a;" `shouldBe` Left "type mismatch: expected [&[i64]; 1], found [&[i64; 1]; 1]"
    it "自動参照外しは1段だけ" $ do
      inMain "let x = [1];\nlet s: &[i64] = &x;\nlet p = &s;\nlet q = &p;\nq[0];" `shouldBe` Left "cannot index into a value of type &&&[i64]"
      inMain "let t = \"a\";\nlet p = &t;\nlet q = &p;\nq.len();" `shouldBe` Left "no method named len for type &&&str"
      inMain "let t = \"a\";\nlet p = &t;\np[0];" `shouldBe` Left "cannot index into a value of type &&str"
    it "staticの型にも（構造体のフィールドとしても）使える（step059）" $ do
      compileSource "static S: [&str; 1] = [\"a\"];\nfn main() {}" `shouldBe` Right ()
      compileSource "struct A { x: [&[i64]; 1] }\nstruct B { a: A }\nstatic T: [i64; 2] = [1, 2];\nstatic S: [B; 1] = [B { a: A { x: [&T] } }];\nfn main() {}" `shouldBe` Right ()
    it "ローカルの&strを指すポインタは返せない・externには構造体へのポインタを渡せる" $ do
      compileSource "fn f() -> &&str { let s = \"a\"; &s }\nfn main() {}" `shouldBe` Left "cannot return reference to local variable: s"
      compileSource "struct A { s: &str }\nextern \"C\" { fn f(a: &A, s: &&str); }\nfn main() {}" `shouldBe` Right ()

  describe "compile + codegen + gcc（スライス・&strの要素・フィールド・ポインタの結合テスト）" $ do
    it "sample/samp058-0.sl" $
      compileSourceAndRun "struct Token { text: &str, kind: i64 }\n\nfn total(names: &[&str]) -> i64 {\n    let n = 0;\n    let i: usize = 0;\n    while i < names.len() {\n        n = n + names[i].len() as i64;\n        i = i + 1;\n    }\n    n\n}\n\nfn main() -> i64 {\n    let names = [\"a\", \"bc\", \"def\"];\n    names[0] = \"wxyz\";\n    let t = Token { text: names[1], kind: 7 };\n    let a = [1, 2, 3];\n    let b = [10, 20];\n    let rows: [&[i64]; 2] = [&a, &b];\n    let s: &[i64] = &a;\n    let p = &s;\n    *p = rows[1];\n    total(&names) * 1000 + t.text.len() as i64 * 100 + t.kind * 10 + s[1] + rows[0].len() as i64\n}\n" `shouldReturn` "9293"
    it "スライスのスライス・要素の書き込み" $
      compileSourceAndRun (slotsDecls ++ "fn main() -> i64 {\nlet a = [1, 2, 3];\nlet b = [10, 20];\nlet c = [5];\nlet d = [7];\nlet rows: [&[i64]; 3] = [&a, &b, &c];\nlet x = sum2(&rows);\nrows[1] = &d;\nrows[0][0] = 1;\nx * 100 + sum2(&rows)\n}") `shouldReturn` "4118"
    it "幅の混在・パディング・入れ子のコピーと値渡し・値返し" $
      compileSourceAndRun (slotsDecls ++ "fn main() -> i64 {\nlet a = [1, 2, 3];\nlet b = [4, 5];\nlet m = M { a: 1, s: \"xy\", b: 2, v: &a, c: -3 };\nlet w = W { ms: [m, m], tag: 9 };\nlet w2 = w;\nw2.ms[1].s = \"hello\";\nw2.ms[0].v = &b;\nlet r = swap(w2);\nr.ms[0].s.len() as i64 * 10000 + r.ms[0].v[2] * 1000 + r.ms[1].v[1] * 100 + r.tag as i64 * 10 + w.ms[1].s.len() as i64 + r.ms[1].a as i64 + r.ms[1].b as i64 + r.ms[1].c as i64\n}") `shouldReturn` "53592"
    it "&&[T]・&&str の読み書きと自動参照外し" $
      compileSourceAndRun (slotsDecls ++ "fn main() -> i64 {\nlet a = [1, 2, 3];\nlet b = [7, 8];\nlet s: &[i64] = &a;\nlet p = &s;\nlet t = \"abc\";\nlet q = &t;\nlet r = p[1] + p.len() as i64 * 10 + q.len() as i64 * 100;\n*q = \"hello\";\n*p = &b;\np[0] = 5;\nlet pp = &p;\nr + (*pp)[1] * 1000 + t.len() as i64 * 10000 + (*q).len() as i64 * 100000 + *q.as_ptr() as i64 * 1000000 + b[0] * 1000000000\n}") `shouldReturn` "5104558332"
    it "要素どうしの入れ替え・一時値・[e; N]" $
      compileSourceAndRun (slotsDecls ++ "fn main() -> i64 {\nlet w = words();\nlet t = w[0];\nw[0] = w[1];\nw[1] = t;\nlet i: usize = 1;\n(w[0].len() + w[1].len() * 10 + tok(5).text.len() * 100 + words()[1].len() * 1000 + [\"a\", \"bcdef\"][i].len() * 10000 + [\"---\"; 3][2].len() * 100000) as i64\n}") `shouldReturn` "353423"
    it "右辺を左辺より先に評価する" $
      compileSourceAndRun (slotsDecls ++ "fn main() -> i64 {\nlet w = [\"a\", \"bb\"];\nw[w[0].len() - 3] = { w[0] = \"zzzz\"; w[0] };\n(w[0].len() * 10 + w[1].len()) as i64\n}") `shouldReturn` "44"
    it "7個以上の引数との組み合わせ" $
      compileSourceAndRun (slotsDecls ++ "fn main() -> i64 {\nlet w = [\"x\", \"yyyy\"];\nlet u = \"uuuuu\";\nlet a = [1, 6];\ng(1, \"ab\", &w, [\"abc\", \"d\"], &u, 5, &a, Token { text: \"sevenxx\", kind: 0 })\n}") `shouldReturn` "76553421"
    it "&strのフィールドの表示・&&strの比較はアドレスの比較" $
      compileSourceAndRun (slotsDecls ++ "fn main() -> &str {\nlet u = \"あい\";\nlet v = \"う\";\nlet t = Token { text: u, kind: 0 };\nif &u == &u { if &u != &v { t.text } else { \"x\" } } else { \"y\" }\n}") `shouldReturn` "あい"
    it "whileの中での読み書き・スライスの要素が構造体" $
      compileSourceAndRun (slotsDecls ++ "fn main() -> i64 {\nlet ts = [tok(1), tok(2), tok(3)];\nlet s: &[Token] = &ts;\nlet n = 0;\nlet i: usize = 0;\nwhile i < s.len() {\ns[i].text = words()[1];\nn = n * 100 + s[i].text.len() as i64 * 10 + ts[i].kind;\ni = i + 1;\n}\nn\n}") `shouldReturn` "313233"
    it "段ごとの範囲検査" $ do
      let src i j = slotsDecls ++ "fn main() -> i64 {\nlet a = [1, 2, 3];\nlet b = [1];\nlet rows: [&[i64]; 2] = [&a, &b];\nlet s: &[&[i64]] = &rows;\nlet i: usize = " ++ i ++ ";\nlet j: usize = " ++ j ++ ";\ns[i][j]\n}"
      compileSourceAndRunExit (src "0" "2") `shouldReturn` (ExitSuccess, "3")
      compileSourceAndRunExit (src "1" "1") `shouldReturn` (ExitFailure 1, "index out of bounds")
      compileSourceAndRunExit (src "2" "0") `shouldReturn` (ExitFailure 1, "index out of bounds")

  describe "スライス・&strのstatic（compile・codegen）" $ do
    let compileStatics src = cmStatics <$> (tokenize src >>= parse >>= compile testModule noImports)
        str bytes = [SVal W64 (SStr bytes), SVal W64 (SInt (length bytes))]
    it "先頭アドレスと長さの2つの値にする" $ do
      compileStatics "static A: [&str; 2] = [\"a\", \"あ\"];\nfn main() {}" `shouldBe` Right [(sym "A", 8, str [97] ++ str [0xE3, 0x81, 0x82])]
      compileStatics "static T: [[u8; 3]; 2] = [[0; 3]; 2];\nstatic S: &[u8] = &T[1];\nfn main() {}"
        `shouldBe` Right [(sym "T", 1, [SRepeat 2 [SRepeat 3 [SVal W8 (SInt 0)]]]), (sym "S", 8, [SVal W64 (SAddr (sym "T") 3), SVal W64 (SInt 3)])]
      compileStatics "struct A { x: u8, s: &str }\nstatic S: A = A { s: \"\", x: 1 };\nfn main() {}" `shouldBe` Right [(sym "S", 8, [SVal W8 (SInt 1), SPad 7] ++ str [])]
    it "文字列の本体はfnの中のリテラルと共有する" $ do
      let asm = codegen [] [("S", 8, str [97] ++ str [98] ++ str [97])] [("f", TStr, [PushStr [98], Push 1])] Nothing
      asm `shouldContain` "S:\n    .quad .LstrLit1, 1, .LstrLit0, 1, .LstrLit1, 1\n"
      asm `shouldNotContain` ".LstrLit2"
    it "1つのアドレスから2スロットを読み書きする" $ do
      let instrs = (\(_, _, is) -> is) <$> (tokenize "static S: &str = \"a\";\nstatic T: &str = \"b\";\nfn main() { S = T; }" >>= parse >>= compileMain)
      take 4 <$> instrs `shouldBe` Right [LoadGlobalAddr "_SL4main1T", LoadIndSlots 2, LoadGlobalAddr "_SL4main1S", StoreIndSlots 2]

  describe "スライス・&strのstatic（意味論エラー）" $ do
    let compileWith body = fmap (const ()) (tokenize (staticSlotsDecls ++ body ++ "\nfn main() {}") >>= parse >>= compileMain)
    it "初期値・ローカルを指すスライスの代入・constの誤り" $ do
      compileWith "static X: &str = 1;" `shouldBe` Left "type mismatch: expected &str, found integer literal"
      compileWith "static X: &str = S;" `shouldBe` Left "initializer of X is not a constant expression"
      compileWith "static X: i64 = \"a\";" `shouldBe` Left "initializer of X is not a constant expression"
      compileWith "static X: &[i64] = 1;" `shouldBe` Left "initializer of X is not a constant expression"
      compileWith "static X: &[i64] = V;" `shouldBe` Left "initializer of X is not a constant expression"
      compileWith "static X: &[i64] = &[1, 2];" `shouldBe` Left "initializer of X is not a constant expression"
      compileWith "static X: &[u8] = &T;" `shouldBe` Left "type mismatch: expected &[u8], found &[i64; 3]"
      compileWith "static X: &[i64] = &T[0];" `shouldBe` Left "type mismatch: expected &[i64], found &i64"
      compileWith "static X: &[i64] = &U[2];" `shouldBe` Left "index out of bounds: the length is 2 but the index is 2"
      compileWith "static X: &[i64; 2] = &T;" `shouldBe` Left "type mismatch: expected &[i64; 2], found &[i64; 3]"
      compileWith "static X: [&str; 2] = [\"a\"];" `shouldBe` Left "array length mismatch: expected 2, found 1"
      compileWith "fn f() { let a = [1]; V = &a; }" `shouldBe` Left "cannot store reference to local variable in static: V"
      compileWith "fn f() { let a = [1]; R[0] = &a; }" `shouldBe` Left "cannot store reference to local variable in static: R"
      compileWith "fn f() { let a = [1]; MS[0].v = &a; }" `shouldBe` Left "cannot store reference to local variable in static: MS"
      compileWith "const X: &str = \"a\";" `shouldBe` Left "invalid type for constant: X"

  describe "compile + codegen + gcc（スライス・&strのstaticの結合テスト）" $ do
    it "sample/samp059-0.sl" $
      compileSourceAndRun "struct Token { text: &str, kind: i64 }\n\nstatic GREETING: &str = \"hello\";\nstatic NAMES: [&str; 2] = [\"a\", \"bc\"];\nstatic TABLE: [[i64; 2]; 2] = [[1, 2], [3, 4]];\nstatic ROWS: [&[i64]; 2] = [&TABLE[0], &WIDE];\nstatic WIDE: [i64; 3] = [5, 6, 7];\nstatic KEYWORDS: [Token; 3] = [\n    Token { text: \"if\", kind: 1 },\n    Token { text: \"while\", kind: 2 },\n    Token { text: \"fn\", kind: 3 }\n];\n\nfn find(n: usize) -> i64 {\n    let i: usize = 0;\n    while i < KEYWORDS.len() {\n        if KEYWORDS[i].text.len() == n { return KEYWORDS[i].kind; }\n        i = i + 1;\n    }\n    0\n}\n\nfn main() -> i64 {\n    NAMES[0] = GREETING;\n    find(5) * 1000 + NAMES[0].len() as i64 * 100 + ROWS[0][1] * 10 + ROWS[1].len() as i64\n}\n" `shouldReturn` "2523"
    it "&str・スライスの読み出し・len・as_ptr・添字" $
      compileSourceAndRun (staticSlotsDecls ++ "fn main() -> i64 {\nV.len() as i64 + V[2] * 10 + S.len() as i64 * 100 + E.len() as i64 * 1000 + *S.as_ptr() as i64 * 10000 + D[2].len() as i64 * 10000000\n}") `shouldReturn` "22270633"
    it "行・フィールドの配列・後で定義するstaticを指すスライスの配列" $
      compileSourceAndRun (staticSlotsDecls ++ "fn main() -> i64 {\nR[0][1] + R[1].len() as i64 * 10 + R[2][3] * 100 + R[1][4] * 1000\n}") `shouldReturn` "8957"
    it "幅の混在した構造体の配列とコピー・値渡し" $
      compileSourceAndRun (staticSlotsDecls ++ "fn main() -> i64 {\nlet r = (MS[0].a + MS[0].b) as i64 + MS[0].s.len() as i64 * 10 + MS[1].s.len() as i64 * 100 + MS[1].v[1] * 1000 + MS[0].v.len() as i64 * 10000;\nlet m = MS[1];\nMS[1] = MS[0];\nr * 100 + len(m) * 10 + len(MS[1])\n}") `shouldReturn` "5551376"
    it "書き込み・アドレス経由の書き込み" $
      compileSourceAndRun (staticSlotsDecls ++ "fn main() -> i64 {\nS = \"abcd\";\nV = &U[0];\nlet p = &S;\n*p = \"xyz\";\nV[1] = 50;\nlet q = &V;\nS.len() as i64 + V.len() as i64 * 10 + U[0][1] * 100 + q.len() as i64 * 10000 + (*PS).len() as i64 * 100000 + PS.len() as i64 * 1000000\n}") `shouldReturn` "3325023"
    it "自分自身を指すstaticを番兵にした木" $
      compileSourceAndRun (staticSlotsDecls ++ "fn main() -> i64 {\nsum(&ROOT)\n}") `shouldReturn` "12"
    it "文字列の表示・fnの中の同じ内容のリテラル" $
      compileSourceAndRun (staticSlotsDecls ++ "fn main() -> &str {\nlet t = \"あい\";\nS = \"\";\nif S.len() == 0 { t } else { S }\n}") `shouldReturn` "あい"
    it "範囲外の添字は実行時エラー" $
      compileSourceAndRunExit (staticSlotsDecls ++ "fn main() -> i64 {\nlet i: usize = 2;\nR[0][i]\n}") `shouldReturn` (ExitFailure 1, "index out of bounds")

  describe "for文（parse）" $ do
    let parseSource src = splitMain <$> (tokenize ("fn main() {\n" ++ src ++ "\n}") >>= parse)
    it "範囲の端は加減乗除・比較より弱い" $
      parseSource "for i in a + 1..b * 2 { f(i); }\nlet x = 1;"
        `shouldBe` Right ([], [SExprWithBlock (For "i" (ForRange (Add (Var "a") (Lit 1)) ExclusiveEnd (Mul (Var "b") (Lit 2))) ([SExpr (Call "f" [Var "i"])], UnitLit)), SLetInferred "x" (Lit 1)], UnitLit)
    it "'}' の直前なら末尾式になる" $
      parseSource "for i in 0..=s.x {}" `shouldBe` Right ([], [], For "i" (ForRange (Lit 0) InclusiveEnd (Field (Var "s") "x")) ([], UnitLit))
    it "構文エラー" $ do
      parseSource "for i in (0..3) {}" `shouldBe` Left "expected closing parenthesis"
      parseSource "for i 0..3 {}" `shouldBe` Left "expected TIn, got: TInt 0"
      parseSource "for in 0..3 {}" `shouldBe` Left "expected identifier, got: TIn"
      parseSource "for i in 0..P { n: 1 } {}" `shouldBe` Left "struct literal is not allowed in condition (surround it with parentheses)"
      parseSource "let r = 0..3;" `shouldBe` Left "expected TSemicolon, got: TDotDot"

  describe "for文（compile）" $ do
    it "カウンタをループ変数へ写してから進め、先頭へ戻る" $ do
      let instrs = (\(_, _, is) -> is) <$> (tokenize "fn main() { for i in 0u32..3 {} }" >>= parse >>= compileMain)
          load off = [Load W32 off, IZext32]
      instrs
        `shouldBe` Right
          ( [Push 0, Store W32 (-4), Push 3, Store W32 (-8), Label ".Lfor_start1"]
              ++ load (-4)
              ++ load (-8)
              ++ [ICmpLtU, JmpIfZero ".Lfor_end2"]
              ++ load (-4)
              ++ [Store W32 (-12)]
              ++ load (-4)
              ++ [Push 1, IAdd W32, IZext32, Store W32 (-4), Jmp ".Lfor_start1", Label ".Lfor_end2", Push 0, Label ".Lfn_end0"]
          )

  describe "for文（意味論エラー）" $ do
    let inMain body = fmap (const ()) (tokenize ("static G: i64 = 0;\nfn main() {\n" ++ body ++ "\n}") >>= parse >>= compileMain)
    it "範囲の端の型" $ do
      inMain "for i in false..true {}" `shouldBe` Left "range bounds must be integers, found bool"
      inMain "let x = 1; for i in &x..&x {}" `shouldBe` Left "range bounds must be integers, found &i64"
      inMain "for i in 0i32..5i64 {}" `shouldBe` Left "type mismatch: i32 and i64"
      inMain "for i in 0..=256u8 {}" `shouldBe` Left "literal out of range for u8: 256"
    it "ループ変数の型とスコープ" $ do
      inMain "let a = [1, 2]; for i in 0..2 { a[i]; }" `shouldBe` Left "type mismatch: expected usize, found i64"
      inMain "for i in 0..2 {} i;" `shouldBe` Left "undeclared variable: i"
      inMain "for i in 0..i {}" `shouldBe` Left "undeclared variable: i"
      inMain "for G in 0..2 {}" `shouldBe` Left "cannot shadow global: G"
    it "本体・forの値は()" $ do
      inMain "for i in 0..2 { 5 }" `shouldBe` Left "type mismatch: expected (), found integer literal"
      inMain "let x: i64 = for i in 0..2 {};" `shouldBe` Left "type mismatch: expected i64, found ()"

  describe "compile + codegen + gcc（for文の結合テスト）" $ do
    it "sample/samp060-0.sl" $
      compileSourceAndRun "static NAMES: [&str; 3] = [\"a\", \"bc\", \"def\"];\n\nfn total(names: &[&str]) -> i64 {\n    let n = 0;\n    for i in 0..names.len() {\n        n = n + names[i].len() as i64;\n    }\n    n\n}\n\nfn main() -> i64 {\n    let s = 0;\n    for i in 1..=10 {\n        if i == 3 { continue; }\n        if i > 5 { break; }\n        s = s + i;\n    }\n    let t = 0;\n    for i in 0..3 { for j in i..3 { t = t + 1; } }\n    total(&NAMES) * 1000 + s * 10 + t\n}\n" `shouldReturn` "6126"
    let runMain body = compileSourceAndRun ("static LOG: i64 = 0;\nfn e(x: i64) -> i64 { LOG = LOG * 10 + x; x }\nfn g(a: i64, b: i64) -> i64 { a * 100 + b }\nfn find(a: &[i64], v: i64) -> i64 { for i in 0..a.len() { if a[i] == v { return i as i64; } } -1 }\nfn f(c: bool) -> i64 { 1 + 2 * { let n = 0; for i in 0..5 { if i < 2 { continue; } n = n + i; if c { break; } else { continue; } } n } }\n" ++ "fn main() -> i64 {\n" ++ body ++ "\n}")
    it "空の範囲・1回だけの範囲" $
      runMain "let n = 0;\nfor i in 5..2 { n = n + 1; }\nfor i in 3..3 { n = n + 10; }\nfor i in 3..=2 { n = n + 100; }\nfor i in 3..=3 { n = n + 1000; }\nn" `shouldReturn` "1000"
    it "u8の最大値で終わる ..=" $
      runMain "let n = 0;\nfor i in 253u8..=255 { n = n * 1000 + i as i64; }\nn" `shouldReturn` "253254255"
    it "i64・i32の最大値で終わる ..=" $
      runMain "let n = 0;\nfor i in 9223372036854775806..=9223372036854775807 { n = n + 1; }\nfor i in 2147483646i32..=2147483647 { n = n + 10; }\nn" `shouldReturn` "22"
    it "負の数・2^31を超えるu32（符号なしの比較）" $
      runMain "let n = 0;\nfor i in -2i32..2 { n = n * 10 + (i as i64 + 2); }\nfor i in 2147483647u32..2147483650 { n = n + i as i64; }\nn" `shouldReturn` "6442451067"
    it "端は開始・終了の順に1回だけ評価する" $
      runMain "for i in e(1)..e(4) { LOG = LOG + 100; }\nlet n = 3;\nlet c = 0;\nfor i in 0..n { n = 10; c = c + 1; }\nLOG * 100 + c * 10 + n" `shouldReturn` "31440"
    it "本体でループ変数を書き換えても回数は変わらない" $
      runMain "let s = 0;\nfor i in 0..3 { s = s + i; i = 100; s = s + i; }\nfor i in 0..=2 { let p = &i; *p = 50; s = s + i * 1000; }\ns" `shouldReturn` "150303"
    it "ループ変数は外側の同名の変数を隠す" $
      runMain "let i = 7;\nlet s = 0;\nfor i in i..i + 2 { s = s * 10 + i; }\nfor k in 0..2 { let k = k + 5; s = s * 10 + k; }\ns * 10 + i" `shouldReturn` "78567"
    it "入れ子・whileとの混在・本体の変数" $
      runMain "let s = 0;\nfor i in 0..3 {\nlet a = [i, i + 1];\nlet j = 0;\nwhile j < 5 { j = j + 1; if j == 2 { continue; } if j == 4 { break; } for k in 0..2usize { if k == 1 { continue; } s = s + a[k] + a[1]; } }\n}\ns" `shouldReturn` "18"
    it "配列の要素の書き込み・本体からのreturn" $
      runMain "let a = [0; 5];\nfor i in 0..a.len() { a[i] = i as i64 * i as i64; }\nfind(&a, 9) * 100 + find(&a, 5)" `shouldReturn` "299"
    it "本体の末尾に到達しないとき・式の途中からのbreak・continue" $
      runMain "let n = 0;\nfor i in 0..5 { n = n + 1; break; }\ng(7, { let m = 0; for i in 0..=1000 { m = m + 1; let z = g(1, { if i == 999 { break; } continue; 1 }); } m }) * 10000 + f(true) * 100 + f(false) * 10 + n" `shouldReturn` "17000691"
    it "値は()で、末尾式や変数の初期化式に書ける" $
      runMain "let u: () = for i in 0..2 {};\nlet v = for i in 0..2 { if i == 1 { break; } };\nif u == v { 1 } else { 0 }" `shouldReturn` "1"

  describe "部分スライス（parse）" $ do
    let parseTail src = (\(_, _, e) -> e) . splitMain <$> (tokenize ("fn main() {\n" ++ src ++ "\n}") >>= parse)
        a = Var "a"
        range s e = SliceRange a s e
        one = Just (Lit 1)
        upto k = Just (k, Lit 3)
    it "6種の範囲" $ do
      parseTail "&a[1..3]" `shouldBe` Right (AddrOf (range one (upto ExclusiveEnd)))
      parseTail "&a[1..=3]" `shouldBe` Right (AddrOf (range one (upto InclusiveEnd)))
      parseTail "&a[1..]" `shouldBe` Right (AddrOf (range one Nothing))
      parseTail "&a[..3]" `shouldBe` Right (AddrOf (range Nothing (upto ExclusiveEnd)))
      parseTail "&a[..=3]" `shouldBe` Right (AddrOf (range Nothing (upto InclusiveEnd)))
      parseTail "&a[..]" `shouldBe` Right (AddrOf (range Nothing Nothing))
    it "後に添字・範囲・メソッドが続けば & を補う" $ do
      parseTail "a[1..][0]" `shouldBe` Right (Index (AddrOf (range one Nothing)) (Lit 0))
      parseTail "(a[1..])[0]" `shouldBe` Right (Index (AddrOf (range one Nothing)) (Lit 0))
      parseTail "a[1..].len()" `shouldBe` Right (MethodCall (AddrOf (range one Nothing)) "len" [])
      parseTail "&a[1..][..3]" `shouldBe` Right (AddrOf (SliceRange (AddrOf (range one Nothing)) Nothing (upto ExclusiveEnd)))
    it "端は任意の式（構造体リテラルも書ける）" $
      parseTail "&a[P { n: 1 }.n + 1..b]" `shouldBe` Right (AddrOf (range (Just (Add (Field (StructLit "P" [("n", Lit 1)]) "n") (Lit 1))) (Just (ExclusiveEnd, Var "b"))))
    it "構文エラー" $ do
      parseTail "&a[1..=]" `shouldBe` Left "inclusive range with no end"
      parseTail "&a[..=]" `shouldBe` Left "inclusive range with no end"
      parseTail "&a[1..2..3]" `shouldBe` Left "expected TRBracket, got: TDotDot"

  describe "部分スライス（compile・codegen）" $ do
    let instrsOf src = (\(_, _, is) -> is) <$> (tokenize src >>= parse >>= compileMain)
    it "配列は長さを定数で積み、省略した開始は0を積む" $ do
      let program range = "fn main() { let a = [1i32, 2]; let s = &a[" ++ range ++ "]; }"
          code instrs = Right ([Push 1, Store W32 (-8), Push 2, Store W32 (-4), LoadAddr (-8), Push 2] ++ instrs ++ [Store W64 (-16), Store W64 (-24), Push 0, Label ".Lfn_end0"])
      instrsOf (program "1..2") `shouldBe` code [Push 1, Push 2, ISliceRange (Just ExclusiveEnd) (SliceElems 4)]
      instrsOf (program "..=1") `shouldBe` code [Push 0, Push 1, ISliceRange (Just InclusiveEnd) (SliceElems 4)]
      instrsOf (program "1..") `shouldBe` code [Push 1, ISliceRange Nothing (SliceElems 4)]
    it "要素の大きさは実サイズ" $ do
      let src = "struct P { a: u8, b: i64, c: i32 }\nfn f(a: &[u8], b: &[&i64], c: &[&str], d: &[P], e: &[[i64; 4]]) { a[1..].len(); b[1..].len(); c[1..].len(); d[1..].len(); e[1..].len(); }\nfn main() { }"
          sizes (fns, _, _) = [size | (_, _, is) <- fns, ISliceRange _ (SliceElems size) <- is]
      sizes <$> (tokenize src >>= parse >>= compileMain) `shouldBe` Right [1, 8, 16, 24, 32]
    it "範囲のエラー処理は添字と分ける" $
      (codegenMain [] TUnit [LoadAddr (-8), Push 1, Push 0, ISliceRange Nothing (SliceElems 8), IPop, IPop, Push 0]) `shouldSatisfy` isInfixOf "ja    .Lslice_error"

  describe "部分スライス（意味論エラー）" $ do
    let decls = "static T: [i64; 3] = [1, 2, 3];\nstatic V: &[i64] = &T;\nstruct P { n: i64 }\nfn arr() -> [i64; 3] { T }\n"
        inMain body = fmap (const ()) (tokenize (decls ++ "fn main() {\nlet a = [1, 2, 3, 4];\nlet s: &[i64] = &a;\n" ++ body ++ "\n}") >>= parse >>= compileMain)
        inFn fn = fmap (const ()) (tokenize (decls ++ fn ++ "\nfn main() { }") >>= parse >>= compileMain)
        needsRef = Left "slice type must be used behind a reference: &[T]"
    it "リテラルの端が配列の長さを超える" $ do
      inMain "&a[1..9];" `shouldBe` Left "slice range out of bounds: the length is 4 but the range end is 9"
      inMain "&a[..5usize];" `shouldBe` Left "slice range out of bounds: the length is 4 but the range end is 5"
      inMain "&a[..=4];" `shouldBe` Left "slice range out of bounds: the length is 4 but the inclusive range end is 4"
      inMain "&a[5..];" `shouldBe` Left "slice range out of bounds: the length is 4 but the range start is 5"
      inMain "&a[5..s.len()];" `shouldBe` Left "slice range out of bounds: the length is 4 but the range start is 5"
      inMain "let p = &a; &p[..5];" `shouldBe` Left "slice range out of bounds: the length is 4 but the range end is 5"
    it "リテラルの開始 > 終了（スライスでも検査する）" $ do
      inMain "&a[3..1];" `shouldBe` Left "slice range starts at 3 but ends at 1"
      inMain "&s[3..1];" `shouldBe` Left "slice range starts at 3 but ends at 1"
      inMain "&s[3..=1];" `shouldBe` Left "slice range starts at 3 but ends at 1"
    it "空の範囲・長さちょうどの端は書ける" $ do
      inMain "&a[4..]; &a[4..4]; &a[..4]; &a[..=3]; &a[2..=1]; &a[4..=3]; &s[9..]; &s[..9];" `shouldBe` Right ()
    it "& が無い" $ do
      inMain "let t = a[1..3];" `shouldBe` needsRef
      inMain "let t: [i64; 2] = a[1..3];" `shouldBe` needsRef
      inMain "let t: &[i64] = a[1..3];" `shouldBe` needsRef
      inMain "a[1..3] = a;" `shouldBe` needsRef
      inMain "*a[1..3];" `shouldBe` needsRef
      inMain "a[1..3] == a[1..3];" `shouldBe` needsRef
      inMain "a[1..3];" `shouldBe` needsRef
      inMain "a[1..3].n;" `shouldBe` needsRef
    it "配列・スライスでない" $ do
      inMain "let x = 1; &x[1..];" `shouldBe` Left "cannot slice a value of type i64"
      inMain "&5[1..];" `shouldBe` Left "cannot slice a value of type integer literal"
      inMain "let p = P { n: 1 }; &p[..];" `shouldBe` Left "cannot slice a value of type P"
      inMain "let p = &&s; &p[..];" `shouldSatisfy` isLeft
    it "型" $ do
      inMain "&a[0i32..];" `shouldBe` Left "type mismatch: expected usize, found i32"
      inMain "let n = 2; &a[..n];" `shouldBe` Left "type mismatch: expected usize, found i64"
      inMain "let t: &[i64; 2] = &a[1..3];" `shouldBe` Left "type mismatch: expected &[i64; 2], found &[i64]"
      inMain "let t: &[i32] = &a[1..3];" `shouldBe` Left "type mismatch: expected &[i32], found &[i64]"
    it "一時値の部分スライスは作れない" $ do
      inMain "&arr()[1..];" `shouldBe` Left "cannot take address of a temporary value"
      inMain "arr()[1..].len();" `shouldBe` Left "cannot take address of a temporary value"
      inMain "&[1, 2, 3][1..];" `shouldBe` Left "cannot take address of a temporary value"
    it "ダングリング" $ do
      inFn "fn f() -> &[i64] { let a = [1, 2, 3]; &a[1..] }" `shouldBe` Left "cannot return reference to local variable: a"
      inFn "fn f() -> &[i64] { let a = [1, 2, 3]; return &a[1..][..1]; }" `shouldBe` Left "cannot return reference to local variable: a"
      inFn "fn f() -> &i64 { let a = [1, 2, 3]; &a[1..][0] }" `shouldBe` Left "cannot return reference to local variable: a"
      inFn "fn f() -> &i64 { let a = [P { n: 1 }]; &a[..][0].n }" `shouldBe` Left "cannot return reference to local variable: a"
      inFn "fn f() -> &[i64] { let a = [[1, 2], [3, 4]]; &a[1][..] }" `shouldBe` Left "cannot return reference to local variable: a"
      inMain "V = &a[1..];" `shouldBe` Left "cannot store reference to local variable in static: V"
    it "呼び出し元・static を指すものは返せる" $ do
      inFn "fn f(s: &[i64]) -> &[i64] { &s[1..][..1] }" `shouldBe` Right ()
      inFn "fn f(p: &[i64; 3]) -> &[i64] { &p[1..] }" `shouldBe` Right ()
      inFn "fn f(s: &[i64]) -> &i64 { &s[1..][0] }" `shouldBe` Right ()
      inFn "fn f() -> &[i64] { &T[1..] }" `shouldBe` Right ()
      inFn "fn f() -> &[i64] { let a = [&T[..], &T[1..]]; &a[0][1..] }" `shouldBe` Right ()
    it "staticの初期値には書けない" $ do
      inFn "static W: &[i64] = &T[1..3];" `shouldBe` Left "initializer of W is not a constant expression"
      inFn "static W: &i64 = &T[1..][0];" `shouldBe` Left "initializer of W is not a constant expression"

  describe "compile + codegen + gcc（部分スライスの結合テスト）" $ do
    it "sample/samp061-0.sl" $
      compileSourceAndRun "fn sum(s: &[i64]) -> i64 {\n    let n = 0;\n    for i in 0..s.len() { n = n + s[i]; }\n    n\n}\n\nfn sum_rec(s: &[i64]) -> i64 {\n    if s.len() == 0 { 0 } else { s[0] + sum_rec(&s[1..]) }\n}\n\nfn main() -> i64 {\n    let a = [10, 20, 30, 40, 50];\n    let t = &a[1..4];\n    t[0] = 21;\n    sum(t) * 1000\n        + sum(&a[..=1]) * 10\n        + sum_rec(&t[1..])\n        + a[5..].len() as i64\n}\n" `shouldReturn` "91380"
    let decls = "static LOG: i64 = 0;\nstatic T: [i64; 4] = [1, 2, 3, 4];\nstatic V: &[i64] = &T;\nstruct P { a: u8, b: i64, c: i32 }\nstruct H { x: [i64; 4], s: &[i64] }\nfn e(x: usize) -> usize { LOG = LOG * 10 + x as i64; x }\nfn id(s: &[i64]) -> &[i64] { LOG = LOG * 10 + 9; s }\nfn d(s: &[i64]) -> i64 { let n = 0; for i in 0..s.len() { n = n * 10 + s[i]; } n }\n"
        program ty body = decls ++ "fn main() -> " ++ ty ++ " {\nlet a = [1, 2, 3, 4];\nlet s: &[i64] = &a;\n" ++ body ++ "\n}"
        runMain body = compileSourceAndRun (program "i64" body)
        fails body = compileSourceAndRunExit (program "i64" body) `shouldReturn` (ExitFailure 1, "slice range out of bounds")
    it "6種の範囲（配列）" $
      compileSourceAndRun (program "bool" "d(&a[1..3]) == 23 == (d(&a[1..=3]) == 234) == (d(&a[1..]) == 234) == (d(&a[..3]) == 123) == (d(&a[..=0]) == 1) == (d(&a[..]) == 1234)") `shouldReturn` "true"
    it "6種の範囲（スライス、実行時に決まる端）" $
      runMain "let i: usize = 1; let j: usize = 2;\nif d(&s[i..j]) != 2 { return 1; }\nif d(&s[i..=j]) != 23 { return 2; }\nif d(&s[i..]) != 234 { return 3; }\nif d(&s[..j]) != 12 { return 4; }\nif d(&s[..=j]) != 123 { return 5; }\nif d(&s[..]) != 1234 { return 6; }\n0" `shouldReturn` "0"
    it "空の部分スライス" $
      runMain "let n = s.len();\nlet m = n - 1;\n(s[n..].len() + s[n..n].len() + s[2..2].len() + s[n..=m].len() + s[..0].len() + a[4..][..].len()) as i64" `shouldReturn` "0"
    it "部分スライスの部分スライス・書き込み" $
      runMain "let t = &a[1..];\nlet u = &t[1..];\nu[0] = 7;\na[..2][1] = 8;\nlet p = &a[3..][0];\n*p = 9;\nd(&a) * 100 + d(&a[1..][1..][..1])" `shouldReturn` "187907"
    it "いろいろな基底" $
      runMain "let p = &a;\nlet q = &s;\nlet rows = [[1, 2], [3, 4]];\nlet ss = [&a[..1], &a[2..]];\nlet h = H { x: [5, 6, 7, 8], s: &a[1..] };\nlet hp = &h;\nlet r = [d(&p[2..]), d(&(*p)[3..]), d(&q[2..]), d(&rows[1][1..]), d(&ss[1][1..]), d(&h.x[2..]), d(&hp.s[1..]), d(&T[2..]), d(&V[3..]), d(&id(s)[2..])];\nlet w = [34, 4, 34, 4, 4, 78, 34, 34, 4, 34];\nif r == w { 1 } else { 0 }" `shouldReturn` "1"
    it "要素の大きさ（u8・i32・bool・構造体・配列・&str）" $
      runMain "let b = [1u8, 2, 3];\nlet c = [1i32, 2, 3];\nlet f = [false, true, false];\nlet ps = [P { a: 1, b: 2, c: 3 }, P { a: 4, b: 5, c: 6 }, P { a: 7, b: 8, c: 9 }];\nlet m = [[1, 2, 3], [4, 5, 6]];\nlet n = [\"a\", \"bc\", \"def\"];\nif !f[1..][0] { return 0; }\nb[1..][1] as i64 * 100000 + c[2..][0] as i64 * 10000 + ps[1..][1].b * 1000 + ps[1..=1][0].c as i64 * 100 + m[1..][0][2] * 10 + n[1..][1].len() as i64" `shouldReturn` "338663"
    it "&strの部分スライスの要素を表示する" $
      compileSourceAndRun (program "&str" "let n = [\"a\", \"い\", \"c\"];\nn[1..][0]") `shouldReturn` "い"
    it "関数の中でstaticへ代入する" $
      runMain "V = &T[1..3];\nT[1] = 9;\nd(V)" `shouldReturn` "93"
    it "評価順は基底 → 開始 → 終了で、1回だけ評価する" $
      runMain "let t = &id(s)[e(1)..e(3)];\nLOG * 100 + d(t)" `shouldReturn` "91323"
    it "式の途中・関数の引数の途中でも使える" $
      runMain "1 + 2 * d(&a[{ let k: usize = 2; k }..]) + { let x = 10; x + d(&s[if x == 10 { 3 } else { 0 }..]) }" `shouldReturn` "83"
    it "範囲の検査は端の評価の後に行う" $ do
      let runLines = buildAndRun $ \binPath -> (\(code, out, _) -> (code, lines out)) <$> readProcessWithExitCode binPath [] ""
      runLines "extern \"C\" { fn puts(s: &u8) -> i32; }\nfn f() -> usize { puts(\"end\".as_ptr()); 1 }\nfn main() { let a = [1, 2]; let i: usize = 5; a[i..f()].len(); }" `shouldReturn` (ExitFailure 1, ["end", "slice range out of bounds"])
    it "実行時エラー（配列）" $ do
      fails "let i: usize = 3; let j: usize = 2; d(&a[i..j])"
      fails "let j: usize = 5; d(&a[..j])"
      fails "let i: usize = 5; d(&a[i..])"
    it "実行時エラー（スライス）" $ do
      fails "d(&s[..5])"
      fails "d(&s[5..])"
      fails "d(&s[1..3][..3])"
      fails "let i: usize = 0; d(&s[i - 1..])"
    it "実行時エラー（..=）" $ do
      fails "d(&s[..=4])"
      fails "let m: usize = 0; d(&s[..=m - 1])"
      fails "let m: usize = 0; d(&s[m..=m - 1])"
      fails "let i: usize = 3; let j: usize = 1; d(&s[i..=j])"
    it "部分スライスの添字の範囲外は index out of bounds" $
      compileSourceAndRunExit (program "i64" "a[1..3][2]") `shouldReturn` (ExitFailure 1, "index out of bounds")

  describe "as_bytes・is_char_boundary（compile）" $ do
    let instrsOf body = (\(_, _, is) -> is) <$> (tokenize ("fn main() { " ++ body ++ " }") >>= parse >>= compileMain)
        end = [Push 0, Label ".Lfn_end0"]
    it "as_bytes()は&strの2スロットをそのまま使う" $
      instrsOf "\"abc\".as_bytes();" `shouldBe` Right ([PushStr [97, 98, 99], Push 3, IPop, IPop] ++ end)
    it "is_char_boundary()は受け手・引数の順に積む" $
      instrsOf "\"abc\".is_char_boundary(1);" `shouldBe` Right ([PushStr [97, 98, 99], Push 3, Push 1, IStrBoundary, IPop] ++ end)

  describe "as_bytes・is_char_boundary（意味論エラー）" $ do
    let inMain body = fmap (const ()) (tokenize ("fn f(b: &[u8]) {}\nfn main() {\nlet s = \"abc\";\nlet a = [1, 2];\n" ++ body ++ "\n}") >>= parse >>= compileMain)
    it "引数の個数" $ do
      inMain "s.as_bytes(1);" `shouldBe` Left "wrong number of arguments for as_bytes: expected 0, found 1"
      inMain "s.is_char_boundary();" `shouldBe` Left "wrong number of arguments for is_char_boundary: expected 1, found 0"
      inMain "(&s).is_char_boundary(1, 2);" `shouldBe` Left "wrong number of arguments for is_char_boundary: expected 1, found 2"
    it "引数の型" $
      inMain "let i = 1; s.is_char_boundary(i);" `shouldBe` Left "type mismatch: expected usize, found i64"
    it "受け手の型" $ do
      inMain "a.as_bytes();" `shouldBe` Left "no method named as_bytes for type [i64; 2]"
      inMain "s.as_bytes().as_bytes();" `shouldBe` Left "no method named as_bytes for type &[u8]"
      inMain "s.as_bytes().is_char_boundary(0);" `shouldBe` Left "no method named is_char_boundary for type &[u8]"
      inMain "1.as_bytes();" `shouldBe` Left "no method named as_bytes for type integer literal"
    it "結果の型" $ do
      inMain "let t: &str = s.as_bytes();" `shouldBe` Left "type mismatch: expected &str, found &[u8]"
      inMain "let t: i64 = s.is_char_boundary(0);" `shouldBe` Left "type mismatch: expected i64, found bool"
    it "&strは&[u8]に暗黙に変換されない" $
      inMain "f(s);" `shouldBe` Left "type mismatch: expected &[u8], found &str"
    it "staticの初期値には書けない" $
      fmap (const ()) (tokenize "static B: &[u8] = \"abc\".as_bytes();\nfn main() {}" >>= parse >>= compileMain)
        `shouldBe` Left "initializer of B is not a constant expression"

  describe "compile + codegen + gcc（as_bytes・is_char_boundaryの結合テスト）" $ do
    let decls =
          "static LOG: i64 = 0;\nstatic V: &str = \"aあ\";\nstatic B: &[u8] = &E;\nstatic E: [u8; 1] = [0];\nstruct H { n: i32, name: &str }\n"
            ++ "fn id(s: &str) -> &str { LOG = LOG * 10 + 1; s }\nfn at(i: usize) -> usize { LOG = LOG * 10 + 2; i }\nfn bytes(s: &str) -> &[u8] { s.as_bytes() }\n"
            ++ "fn sum(b: &[u8]) -> i64 { let n = 0; for x in b { n = n + *x as i64; } n }\n"
            ++ "fn bits(s: &str) -> i64 { let n = 1; for i in 0..=s.len() + 1 { n = n * 2 + if s.is_char_boundary(i) { 1 } else { 0 }; } n }\n"
        program body = decls ++ "fn main() -> i64 {\n" ++ body ++ "\n}"
        runMain body = compileSourceAndRun (program body)
    it "sample/samp071-0.sl" $
      (readFile "sample/samp071-0.sl" >>= compileSourceAndRun) `shouldReturn` "こんに"
    it "as_bytes()の添字・長さ・部分スライス・for" $ do
      runMain "let s = \"aあ\"; let b = s.as_bytes(); b[0] as i64 * 1000000 + b[1] as i64 * 1000 + s.as_bytes()[3] as i64" `shouldReturn` "97227130"
      runMain "let s = \"aあ\"; (s.as_bytes().len() * 100 + s.as_bytes()[1..].len() * 10 + \"\".as_bytes().len()) as i64" `shouldReturn` "430"
      runMain "let s = \"aあ\"; sum(s.as_bytes()) * 1000 + sum(&s.as_bytes()[..2])" `shouldReturn` "583324"
    it "as_bytes()を返す・staticへ代入する" $
      runMain "B = bytes(\"xyz\"); B[2] as i64 * 10 + B.len() as i64" `shouldReturn` "1223"
    it "as_bytes()の添字の範囲外は実行時エラー" $ do
      compileSourceAndRunExit (program "\"abc\".as_bytes()[3] as i64") `shouldReturn` (ExitFailure 1, "index out of bounds")
      compileSourceAndRunExit (program "\"abcdef\"[..2].as_bytes()[2] as i64") `shouldReturn` (ExitFailure 1, "index out of bounds")
    it "is_char_boundary()の全位置（1〜4バイトの文字、長さ + 1 まで）" $ do
      -- 先頭の 1 に続けて、位置 0 から長さ + 1 までの結果を2進で並べる
      runMain "if bits(\"aéあ😀\") == 0b1_1_10_100_1000_10 { 1 } else { 0 }" `shouldReturn` "1"
      runMain "if bits(\"\") == 0b1_10 { 1 } else { 0 }" `shouldReturn` "1"
    it "is_char_boundary()は部分文字列の長さで判定する" $
      runMain "let t = &\"あいう\"[3..6]; if bits(t) == 0b1_100_10 { 1 } else { 0 }" `shouldReturn` "1"
    it "is_char_boundary()の大きな位置は false" $
      runMain "let z = 0usize; if \"abc\".is_char_boundary(z - 1) || \"abc\".is_char_boundary(9223372036854775808) { 1 } else { 0 }" `shouldReturn` "0"
    it "いろいろな受け手" $
      runMain "let s = \"aあ\"; let p = &s; let names = [\"x\", s]; let h = H { n: 1, name: s }; let hp = &h;\nlet r = [p.as_bytes()[0], V.as_bytes()[0], names[1].as_bytes()[0], h.name.as_bytes()[0], hp.name.as_bytes()[0], id(s).as_bytes()[0], s[..1].as_bytes()[0]];\nlet t = [p.is_char_boundary(2), V.is_char_boundary(2), names[1].is_char_boundary(2), h.name.is_char_boundary(2), hp.name.is_char_boundary(2), id(s).is_char_boundary(2), s[1..].is_char_boundary(2)];\nif r == [97u8; 7] && t == [false; 7] { 1 } else { 0 }" `shouldReturn` "1"
    it "受け手 → 引数の順に1回だけ評価する" $
      runMain "let r = id(\"あ\").is_char_boundary(at(3)); id(\"a\").as_bytes(); if r { LOG } else { 0 }" `shouldReturn` "121"
    it "式の途中・関数の引数の途中でも使える" $
      runMain "1 + 2 * (if \"あ\".is_char_boundary({ let k = 3usize; k }) { sum(\"ab\".as_bytes()) } else { 0 })" `shouldReturn` "391"

  describe "バイト文字列（tokenize・parse）" $ do
    let mainBody src = progFns <$> (tokenize ("fn main() { " ++ src ++ " }") >>= parse)
    it "エスケープを処理したバイト列になる" $ do
      tokenize "b\"aZ 0\"" `shouldBe` Right [TByteString [97, 90, 32, 48]]
      tokenize "b\"\\n\\r\\t\\\\\\'\\\"\\0\\x00\\x7f\\x80\\xFF\"" `shouldBe` Right [TByteString [10, 13, 9, 92, 39, 34, 0, 0, 127, 128, 255]]
    it "改行はそのまま入り、行末の\\は続く空白を読み飛ばす" $
      tokenize "b\"a\n b\\\n   c\" 1" `shouldBe` Right [TByteString [97, 10, 32, 98, 99], TInt 1]
    it "識別子の末尾のbはバイト文字列の始まりにならない" $
      tokenize "ab\"c\" b" `shouldBe` Right [TIdent "ab", TString "c", TIdent "b"]
    it "ASCII以外の文字・\\uはエラー" $ do
      tokenize "b\"aあ\"" `shouldBe` Left "non-ASCII character in byte string literal"
      tokenize "b\"\\u{41}\"" `shouldBe` Left "unknown escape sequence: \\u"
      tokenize "b\"\\x4\"" `shouldBe` Left "invalid \\x escape"
    it "閉じていないもの・LFを伴わないCRはエラー" $ do
      map tokenize ["b\"a", "b\"a\n", "b\"a\\", "b\"a\\\n "] `shouldBe` replicate 4 (Left "unterminated byte string literal")
      tokenize "b\"a\rb\"" `shouldBe` Left "bare CR not allowed in byte string literal"
    it "式の位置に書ける" $
      mainBody "let a = b\"a\\xff\"; b\"b\"[0];"
        `shouldBe` Right [FnDecl Private "main" [] TUnit ([SLetInferred "a" (ByteStrLit [97, 255]), SExpr (Index (ByteStrLit [98]) (Lit 0))], UnitLit)]
    it "空のバイト文字列はエラー" $
      mainBody "b\"\";" `shouldBe` Left "empty byte string literal is not supported"
    it "importのパス・externのABIには書けない" $ do
      (tokenize "import b\"a.sl\";" >>= parse) `shouldSatisfy` isLeft
      (tokenize "extern b\"C\" { fn f(); }" >>= parse) `shouldSatisfy` isLeft

  describe "バイト文字列（compile）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        instrsOf body = (\(_, _, is) -> is) <$> compileSource ("fn main() { " ++ body ++ " }")
        end = [Push 0, Label ".Lfn_end0"]
        statics src = cmStatics <$> (tokenize src >>= parse >>= compile testModule noImports)
    it "先頭アドレスの1スロットになる" $
      instrsOf "b\"a\\xff\";" `shouldBe` Right ([PushStr [97, 255], IPop] ++ end)
    it "&[u8]が要る箇所では長さを続ける" $
      instrsOf "let s: &[u8] = b\"ab\";" `shouldBe` Right ([PushStr [97, 98], Push 2, Store W64 (-8), Store W64 (-16)] ++ end)
    it "staticの初期値はアドレスの定数になる" $ do
      (map (\(_, _, items) -> items) <$> statics "static P: &[u8; 2] = b\"ab\";") `shouldBe` Right [[SVal W64 (SStr [97, 98])]]
      (map (\(_, _, items) -> items) <$> statics "static S: &[u8] = b\"ab\";") `shouldBe` Right [[SVal W64 (SStr [97, 98]), SVal W64 (SInt 2)]]

  describe "バイト文字列（意味論エラー）" $ do
    let result src = () <$ (tokenize src >>= parse >>= compileMain)
        inMain body = result ("fn f(b: &[u8; 2]) {}\nfn main() { " ++ body ++ " }")
    it "型が合わなければエラー" $ do
      inMain "let s: &str = b\"abc\";" `shouldBe` Left "type mismatch: expected &str, found &[u8; 3]"
      inMain "let n: i64 = b\"abc\";" `shouldBe` Left "type mismatch: expected i64, found &[u8; 3]"
      inMain "let s: &[i32] = b\"abc\";" `shouldBe` Left "type mismatch: expected &[i32], found &[u8; 3]"
    it "長さが違えばエラー" $ do
      inMain "f(b\"abc\");" `shouldBe` Left "type mismatch: expected &[u8; 2], found &[u8; 3]"
      inMain "let a = [b\"a\", b\"bc\"];" `shouldBe` Left "type mismatch: &[u8; 1] and &[u8; 2]"
    it "リテラルの添字の範囲外はコンパイルエラー" $
      inMain "b\"ab\"[2];" `shouldBe` Left "index out of bounds: the length is 2 but the index is 2"
    it "staticの初期値の型が合わなければエラー" $ do
      result "static P: &[u8; 2] = b\"abc\";\nfn main() {}" `shouldBe` Left "type mismatch: expected &[u8; 2], found &[u8; 3]"
      result "static S: &[i64] = b\"abc\";\nfn main() {}" `shouldBe` Left "type mismatch: expected &[i64], found &[u8; 3]"
      result "static T: &str = b\"abc\";\nfn main() {}" `shouldSatisfy` isLeft

  describe "compile + codegen + gcc（バイト文字列の結合テスト）" $ do
    let decls =
          "static P: &[u8; 3] = b\"\\x00\\xffz\";\nstatic S: &[u8] = b\"ab\\xfe\";\nstatic T: [&[u8]; 2] = [b\"a\", b\"bcd\"];\n"
            ++ "struct H { n: i32, p: &[u8; 2], s: &[u8] }\nstatic R: H = H { n: 1, p: b\"pq\", s: b\"xyz\" };\n"
            ++ "fn sum(b: &[u8]) -> i64 { let n = 0; for x in b { n = n + *x as i64; } n }\n"
            ++ "fn ptr() -> &[u8; 2] { b\"\\x01\\x02\" }\nfn slice() -> &[u8] { b\"\\x03\\x04\\x05\" }\n"
        program body = decls ++ "fn main() -> i64 {\n" ++ body ++ "\n}"
        runMain body = compileSourceAndRun (program body)
    it "sample/samp072-0.sl" $
      (readFile "sample/samp072-0.sl" >>= compileSourceAndRun) `shouldReturn` "png"
    it "添字・長さ・部分スライス・for" $ do
      runMain "let b = b\"\\x00\\xff\\x80\"; b[1] as i64 * 1000 + b[2] as i64" `shouldReturn` "255128"
      runMain "(b\"a\\0b\".len() * 10 + b\"abcd\"[1..].len()) as i64" `shouldReturn` "33"
      runMain "sum(b\"\\x01\\x02\\xff\") * 1000 + sum(&b\"\\x01\\x02\\xff\"[..2])" `shouldReturn` "258003"
      runMain "let n = 0; for x in b\"\\x01\\x02\\x03\" { n = n * 10 + *x as i64; } n" `shouldReturn` "123"
    it "中身のコピーと比較" $ do
      runMain "let a = *b\"abc\"; a[0] = b'z'; let p = b\"abc\"; if *p == [97, 98, 99] && a == *b\"zbc\" { 1 } else { 0 }" `shouldReturn` "1"
    it "fnから返す・staticへ代入する" $
      runMain "S = slice(); P = b\"\\x07\\x08\\x09\"; sum(ptr()) * 10000 + sum(S) * 100 + sum(P)" `shouldReturn` "31224"
    it "staticの初期値" $ do
      runMain "P[1] as i64 * 1000 + S[2] as i64" `shouldReturn` "255254"
      runMain "(T[0].len() * 1000 + T[1].len() * 100 + R.p.len() * 10 + R.s.len()) as i64 * 1000 + T[1][2] as i64 + R.p[1] as i64 + R.s[2] as i64" `shouldReturn` "1323335"
    it "長さの違うものをスライスの配列に入れる" $
      runMain "let a: [&[u8]; 2] = [b\"a\", b\"bc\"]; (a[0].len() * 10 + a[1].len()) as i64" `shouldReturn` "12"
    it "同じ内容の文字列リテラルと共存する" $
      runMain "let s = \"abc\"; let b = b\"abc\"; if s.len() == 3 && s.as_bytes()[2] == b[2] { 1 } else { 0 }" `shouldReturn` "1"
    it "添字の範囲外は実行時エラー" $
      compileSourceAndRunExit (program "let i = 2usize; b\"ab\"[i] as i64") `shouldReturn` (ExitFailure 1, "index out of bounds")

  describe "char・文字リテラル（tokenize・parse）" $ do
    it "コードポイント1つを読む" $
      tokenize "'a' 'あ' '\x1F468' '\"' ' ' '\x304C'" `shouldBe` Right (map TCharLit "a\x3042\x1F468\" \x304C")
    it "エスケープは文字列リテラルと同じ" $
      tokenize "'\\n' '\\r' '\\t' '\\\\' '\\'' '\\\"' '\\0' '\\x7f' '\\u{3042}' '\\u{10FFFF}'"
        `shouldBe` Right (map TCharLit "\n\r\t\\'\"\0\x7f\x3042\x10FFFF")
    it "バイトリテラルとは別の字句" $
      tokenize "b'a' 'b'" `shouldBe` Right [TIntSuffixed 97 (TyInt Unsigned W8), TCharLit 'b']
    it "2つ以上のコードポイント（結合文字・ZWJの絵文字を含む）はエラー" $
      map tokenize ["'ab'", "'\x304B\x3099'", "'\x1F468\x200D\x1F468\x200D\x1F467'", "'\x2764\xFE0F'", "'a\\'b'", "'\\n\\n'"]
        `shouldBe` replicate 6 (Left "character literal may only contain one codepoint")
    it "空はエラー" $
      map tokenize ["''", "'' "] `shouldBe` replicate 2 (Left "empty character literal")
    it "同じ行で閉じていなければエラー" $
      map tokenize ["'", "'a", "'ab\n'", "'\\", "'a\\", "'a\\\n'"] `shouldBe` replicate 6 (Left "unterminated character literal")
    it "'・改行・タブ・CRはエスケープが要る" $
      map tokenize ["'''", "'\n'", "'\t'", "'\r'"]
        `shouldBe` [Left ("character must be escaped in character literal: " ++ e) | e <- ["\\'", "\\n", "\\t", "\\r"]]
    it "不正なエスケープはエラー" $ do
      tokenize "'\\x80'" `shouldBe` Left "out of range hex escape"
      tokenize "'\\u{D800}'" `shouldBe` Left "invalid unicode escape"
      tokenize "'\\q'" `shouldBe` Left "unknown escape sequence: \\q"
    it "型名のcharと、変数名のchar" $
      (progFns <$> (tokenize "fn main() { let char: char = 'a'; char as char; }" >>= parse))
        `shouldBe` Right [FnDecl Private "main" [] TUnit ([SLet "char" TChar (CharLit 'a'), SExpr (Cast (Var "char") TChar)], UnitLit)]
    it "charという名前の構造体は定義できない" $
      (tokenize "struct char { x: i32 }" >>= parse) `shouldBe` Left "cannot redefine built-in type: char"

  describe "char・文字リテラル（compile）" $ do
    let instrsOf body = (\(_, _, is) -> is) <$> (tokenize ("fn main() { " ++ body ++ " }") >>= parse >>= compileMain)
        end = [IPop, Push 0, Label ".Lfn_end0"]
    it "コードポイントを積む" $
      instrsOf "'あ';" `shouldBe` Right (Push 0x3042 : end)
    it "4バイトで格納し、読み出しに揃え直しは要らない" $
      instrsOf "let c = 'a'; c;" `shouldBe` Right ([Push 97, Store W32 (-4), Load W32 (-4)] ++ end)
    it "u8からの変換に命令は要らず、型の決まらない整数はu8とみなす" $ do
      instrsOf "97u8 as char;" `shouldBe` Right (Push 97 : end)
      instrsOf "65 as char;" `shouldBe` Right (Push 65 : end)
      instrsOf "'a' as char;" `shouldBe` Right (Push 97 : end)
    it "整数への変換はu32と同じ" $ do
      instrsOf "'a' as u8;" `shouldBe` Right ([Push 97, IZext8] ++ end)
      map (\ty -> instrsOf ("'a' as " ++ ty ++ ";")) ["i32", "u32", "i64", "u64", "usize"]
        `shouldBe` map (\ty -> instrsOf ("97u32 as " ++ ty ++ ";")) ["i32", "u32", "i64", "u64", "usize"]
    it "staticは4バイトで置く" $
      (cmStatics <$> (tokenize "static T: [char; 2] = ['a', 'あ'];" >>= parse >>= compile testModule noImports))
        `shouldBe` Right [("_SL4main1T", 4, [SVal W32 (SInt 97), SVal W32 (SInt 0x3042)])]

  describe "char・文字リテラル（意味論エラー）" $ do
    let result src = () <$ (tokenize src >>= parse >>= compileMain)
        inMain body = result ("fn main() { " ++ body ++ " }")
    it "整数・文字列とは別の型" $ do
      inMain "let c: char = 97;" `shouldBe` Left "type mismatch: expected char, found integer literal"
      inMain "let n: u32 = 'a';" `shouldBe` Left "type mismatch: expected u32, found char"
      inMain "let s: &str = 'a';" `shouldBe` Left "type mismatch: expected &str, found char"
      inMain "let c: char = \"a\";" `shouldBe` Left "type mismatch: expected char, found &str"
      inMain "'a' == b'a';" `shouldBe` Left "type mismatch: char and u8"
    it "算術・ビット演算・単項演算はできない" $ do
      map inMain ["'a' + 1;", "'a' & 'b';", "'a' << 1;", "-'a';"]
        `shouldBe` replicate 4 (Left "type mismatch: expected char, found arithmetic expression")
      inMain "!'a';" `shouldBe` Left "cannot apply ! to a value of type char"
    it "charへ変換できるのはu8だけ" $ do
      inMain "65u32 as char;" `shouldBe` Left "invalid cast: cannot cast u32 to char (only u8 can be cast to char)"
      inMain "let n = 65; n as char;" `shouldBe` Left "invalid cast: cannot cast i64 to char (only u8 can be cast to char)"
      inMain "true as char;" `shouldBe` Left "invalid cast: cannot cast bool to char"
      inMain "300 as char;" `shouldBe` Left "literal out of range for u8: 300"
    it "boolへは変換できない" $
      inMain "'a' as bool;" `shouldBe` Left "invalid cast target: only integer types and char are allowed"
    it "externの仮引数・戻り値には書けない" $ do
      result "extern \"C\" { fn toupper(c: char) -> i32; }\nfn main() {}" `shouldBe` Left "type not allowed in extern function signature: char (toupper)"
      result "extern \"C\" { fn getchar() -> char; }\nfn main() {}" `shouldBe` Left "type not allowed in extern function signature: char (getchar)"
      result "extern \"C\" { fn f(c: &char); }\nfn main() {}" `shouldBe` Right ()
    it "範囲のforには使えない" $
      inMain "for c in 'a'..='z' {}" `shouldBe` Left "range bounds must be integers, found char"

  describe "compile + codegen + gcc（charの結合テスト）" $ do
    let decls =
          "const C: char = 'あ';\nconst D: char = 97u8 as char;\nstatic S: char = 'x';\nstatic T: [char; 3] = ['a', 'あ', '\\u{1F468}'];\n"
            ++ "struct P { b: u8, c: char, n: i64 }\nstatic Q: P = P { b: 1, c: 'q', n: 2 };\n"
            ++ "fn next(c: char) -> char { (c as u8 + 1) as char }\n"
            ++ "fn sum(s: &[char]) -> i64 { let n = 0; for c in s { n = n + *c as i64; } n }\n"
            ++ "fn many(a: i64, b: char, c: char, d: char, e: char, f: char, g: char, h: char) -> char { if a == 1 { h } else { b } }\n"
        runMain body = compileSourceAndRun (decls ++ "fn main() -> i64 {\n" ++ body ++ "\n}")
        check cond = runMain ("if " ++ cond ++ " { 1 } else { 0 }") `shouldReturn` "1"
        showChar' c = compileSourceAndRun ("fn main() -> char { " ++ c ++ " }")
    it "sample/samp073-0.sl" $
      (readFile "sample/samp073-0.sl" >>= compileSourceAndRun) `shouldReturn` "E"
    it "UTF-8で表示する（1〜4バイトの境目）" $
      mapM (\c -> showChar' ("'\\u{" ++ showHex (fromEnum c) "}'")) "a\x7F\x80\x7FF\x800\x3042\xFFFF\x10000\x1F468\x10FFFF"
        `shouldReturn` map pure "a\x7F\x80\x7FF\x800\x3042\xFFFF\x10000\x1F468\x10FFFF"
    it "u8からの変換はコードポイントとして読む" $
      showChar' "0xffu8 as char" `shouldReturn` "\xFF"
    it "比較はコードポイントの大小" $
      check "'a' < 'b' && 'z' < 'あ' && 'あ' < '\\u{10FFFF}' && 'a' <= 'a' && 'b' > 'a' && 'a' >= 'a' && 'a' == 'a' && 'a' != 'A'"
    it "整数への変換" $
      check "'\\u{10FFFF}' as i32 == 1114111 && 'あ' as u8 == 0x42 && 'あ' as u32 == 0x3042 && 'あ' as u64 == 0x3042 && 'あ' as usize == 0x3042 && 'あ' as i64 == 0x3042"
    it "const・static" $ do
      check "C == 'あ' && D == 'a' && S == 'x' && Q.c == 'q' && Q.n == 2"
      runMain "S = 'y'; T[1] = S; T[1] as i64 * 1000 + T[0] as i64" `shouldReturn` "121097"
    it "配列・スライス・for・配列の比較" $ do
      runMain "sum(&T) - 0x1F468" `shouldReturn` show (97 + 0x3042 :: Int)
      check "{ let a = ['a', 'b']; a[1] = next(a[1]); a == ['a', 'c'] && a != ['a', 'b'] }"
      runMain "let a = ['x'; 3]; sum(&a[1..])" `shouldReturn` "240"
    it "構造体のフィールド・ポインタ・引数・戻り値・if式" $ do
      check "{ let p = P { b: 9, c: 'あ', n: 3 }; let q = &p.c; *q = next('a'); p.b == 9 && p.c == 'b' && p.n == 3 }"
      check "many(1, 'b', 'c', 'd', 'e', 'f', 'g', 'あ') == 'あ' && (if S == 'x' { 'い' } else { 'う' }) == 'い'"

  describe "chars()のfor（compile・codegen）" $ do
    let instrsOf body = (\(_, _, is) -> is) <$> (tokenize ("fn main() { " ++ body ++ " }") >>= parse >>= compileMain)
    it "次のアドレスと終わりのアドレスで繰り返す" $
      instrsOf "for c in \"aあ\".chars() { c; }"
        `shouldBe` Right
          [ PushStr [97, 227, 129, 130],
            Push 4,
            Store W64 (-8),
            Store W64 (-16),
            Load W64 (-16),
            Load W64 (-8),
            IAdd W64,
            Store W64 (-8),
            Label ".Lfor_start1",
            Load W64 (-16),
            Load W64 (-8),
            ICmpNe,
            JmpIfZero ".Lfor_end2",
            Load W64 (-16),
            IDecodeChar,
            Store W32 (-20),
            Store W64 (-16),
            Load W32 (-20),
            IPop,
            Jmp ".Lfor_start1",
            Label ".Lfor_end2",
            Push 0,
            Label ".Lfn_end0"
          ]

  describe "chars()のfor（意味論エラー）" $ do
    let result src = () <$ (tokenize src >>= parse >>= compileMain)
        inMain body = result ("fn main() { let s = \"ab\"; " ++ body ++ " }")
        onlyFor = Left "chars() can only be used in a for loop: for c in s.chars()"
    it "forのinの直後以外では使えない" $ do
      map inMain ["s.chars();", "let t = s.chars();", "let n: i64 = s.chars();", "s.chars().len();", "for c in { s.chars() } {}", "for c in if true { s.chars() } else { s.chars() } {}"]
        `shouldBe` replicate 6 onlyFor
      result "static T: &str = \"ab\".chars();\nfn main() {}" `shouldSatisfy` isLeft
    it "&str以外の受け手はエラー" $ do
      inMain "for c in s.as_bytes().chars() {}" `shouldBe` Left "no method named chars for type &[u8]"
      inMain "for c in 1.chars() {}" `shouldBe` Left "no method named chars for type integer literal"
      inMain "let p = &s; let q = &p; for c in q.chars() {}" `shouldBe` Left "no method named chars for type &&&str"
    it "引数は取らない" $
      inMain "for c in s.chars(1) {}" `shouldBe` Left "wrong number of arguments for chars: expected 0, found 1"
    it "ループ変数はcharの値" $ do
      inMain "for c in s.chars() { *c; }" `shouldBe` Left "type mismatch: expected pointer, found char"
      inMain "for c in s.chars() { let n: u32 = c; }" `shouldBe` Left "type mismatch: expected u32, found char"

  describe "compile + codegen + gcc（chars()のforの結合テスト）" $ do
    let decls =
          "static LOG: i64 = 0;\nstatic V: &str = \"aあ\";\nstruct H { n: i32, name: &str }\n"
            ++ "fn id(s: &str) -> &str { LOG = LOG + 1; s }\n"
            ++ "fn hash(s: &str) -> i64 { let h = 7; for c in s.chars() { h = h * 31 + c as i64; } h }\n"
            ++ "fn count(s: &str) -> i64 { let n = 0; for c in s.chars() { n = n + 1; } n }\n"
            ++ "fn find(s: &str, t: char) -> i64 { let i = 0; for c in s.chars() { if c == t { return i; } i = i + 1; } -1 }\n"
        runMain body = compileSourceAndRun (decls ++ "fn main() -> i64 {\n" ++ body ++ "\n}")
        hash = foldl (\h c -> h * 31 + fromEnum c) 7
    it "sample/samp074-0.sl" $
      (readFile "sample/samp074-0.sl" >>= compileSourceAndRun) `shouldReturn` "15"
    it "1〜4バイトの文字とその境目を復号する" $
      runMain "let t = ['\\0', 'a', '\\x7f', '\\u{80}', 'é', '\\u{7ff}', '\\u{800}', 'あ', '\\u{d7ff}', '\\u{e000}', '\\u{ffff}', '\\u{10000}', '\\u{1F468}', '\\u{10ffff}'];\nlet i = 0usize; let ok = 0; for c in \"\\0a\\x7f\\u{80}é\\u{7ff}\\u{800}あ\\u{d7ff}\\u{e000}\\u{ffff}\\u{10000}\\u{1F468}\\u{10ffff}\".chars() { if c == t[i] { ok = ok + 1; } i = i + 1; } ok * 100 + i as i64" `shouldReturn` "1414"
    it "結合文字・ZWJの絵文字はコードポイントに分かれる" $
      runMain "count(\"\\u{304B}\\u{3099}\") * 10 + count(\"\\u{1F468}\\u{200D}\\u{1F468}\\u{200D}\\u{1F467}\")" `shouldReturn` "25"
    it "空文字列は1回も実行せず、部分文字列はその終わりで止まる" $ do
      runMain "count(\"\") * 100 + count(&\"abc\"[1..1]) * 10 + count(&\"aあいう\"[1..7])" `shouldReturn` "2"
      runMain "hash(&\"aあいう\"[1..7])" `shouldReturn` show (hash "あい")
    it "いろいろな受け手" $
      runMain "let s = \"aあ\"; let p = &s; let names = [\"x\", s]; let h = H { n: 1, name: s }; let hp = &h; let n = 0;\nfor c in s.chars() { n = n + 1; } for c in \"aあ\".chars() { n = n + 1; } for c in V.chars() { n = n + 1; } for c in p.chars() { n = n + 1; } for c in names[1].chars() { n = n + 1; } for c in h.name.chars() { n = n + 1; } for c in hp.name.chars() { n = n + 1; } for c in s[1..].chars() { n = n + 1; } for c in (s.chars()) { n = n + 1; }\nn" `shouldReturn` "17"
    it "受け手は1回だけ評価する" $
      runMain "let n = 0; for c in id(\"abc\").chars() { n = n + 1; } n * 10 + LOG" `shouldReturn` "31"
    it "本体での受け手・ループ変数の書き換えは影響しない" $
      runMain "let s = \"あb\"; let n = 0; for c in s.chars() { s = \"xyz\"; n = n * 1000 + c as i64 % 1000; c = 'q'; if c == 'q' { n = n + 1; } } n * 10 + s.len() as i64" `shouldReturn` "3550993"
    it "break・continue・return" $ do
      runMain "let n = 0; for c in \"abcあd\".chars() { if c == 'b' { continue; } if c == 'あ' { break; } n = n * 1000 + c as i64; } n" `shouldReturn` "97099"
      runMain "find(\"abあc\", 'あ') * 10 + find(\"ab\", 'z')" `shouldReturn` "19"
    it "入れ子・ほかのループとの組み合わせ" $ do
      runMain "let s = \"abあa\"; let n = 0; for a in s.chars() { for b in s.chars() { if a == b { n = n + 1; } } } n" `shouldReturn` "6"
      runMain "let t = [\"aあ\", \"bcd\"]; let n = 0; for s in &t { for c in s.chars() { for i in 0..2 { n = n + 1; } } } n" `shouldReturn` "10"
    it "式の途中・本体での関数呼び出し" $
      runMain "1 + 2 * { let n = 0; for c in \"あい\".chars() { n = n + count(\"xyz\") * find(\"いあ\", c); } n }" `shouldReturn` "7"

  describe "配列の一括処理（compile・codegen）" $ do
    let compileModule src = tokenize src >>= parse >>= compile testModule noImports
        mainInstrs src = (\(_, _, instrs) -> instrs) <$> (tokenize src >>= parse >>= compileMain)
        staticAsm src = (\m -> codegen [] (cmStatics m) [] Nothing) <$> compileModule src
        shouldEmit src expected = either expectationFailure (`shouldContain` expected) (staticAsm src)
    it "命令列の長さは要素数によらない" $ do
      let count n = length <$> mainInstrs ("fn main() -> bool { let a = [1; " ++ n ++ "]; let b = a; b = a; a == b }")
      count "3" `shouldBe` count "100000000"
    it "N = 1 なら要素0だけを書き込む" $
      mainInstrs "fn main() { let a = [5; 1]; }" `shouldBe` Right [Push 5, Store W64 (-8), Push 0, Label ".Lfn_end0"]
    it "IMemCopy は %rdi にコピー先、%rsi にコピー元を取る" $
      codegenMain [] TUnit [LoadAddr (-16), LoadAddr (-8), IMemCopy 8, Push 0] `shouldContain` "    popq  %rdi\n    popq  %rsi\n    movabsq $8, %rcx\n    rep movsb\n"
    it "IMemEq は結果の 0/1 を積む" $
      codegenMain [] TBool [LoadAddr (-16), LoadAddr (-8), IMemEq 8] `shouldContain` "    repe cmpsb\n    sete  %al\n    movzbl %al, %eax\n    pushq %rax\n"
    it "すべて 0 の static は .zero" $ do
      "static T: [[i64; 3]; 2] = [[0; 3]; 2];" `shouldEmit` ":\n    .zero 48\n"
      "struct P { a: u8, b: i32 }\nstatic T: [P; 2] = [P { a: 0, b: 0 }; 2];" `shouldEmit` ":\n    .zero 16\n"
    it "1つの整数の繰り返しは .fill、.fill で書けなければ .rept" $ do
      "static T: [u8; 3] = [7; 3];" `shouldEmit` ":\n    .fill 3, 1, 7\n"
      "static T: [i32; 3] = [-7; 3];" `shouldEmit` ":\n    .fill 3, 4, -7\n"
      "static T: [i64; 3] = [4294967295; 3];" `shouldEmit` ":\n    .fill 3, 8, 4294967295\n"
      "static T: [i64; 3] = [4294967296; 3];" `shouldEmit` ":\n    .rept 3\n    .quad 4294967296\n    .endr\n"
      "static T: [i64; 3] = [-1; 3];" `shouldEmit` ":\n    .rept 3\n    .quad -1\n    .endr\n"

  describe "compile + codegen + gcc（配列の一括処理の結合テスト）" $ do
    it "sample/samp075-0.sl" $
      (readFile "sample/samp075-0.sl" >>= compileSourceAndRun) `shouldReturn` "1048583"
    it "要素の型ごとの初期化・コピー・比較" $ do
      let check ty v other =
            compileSourceAndRun
              ( "static X: i64 = 1;\nstatic Y: i64 = 1;\nfn main() -> i64 {\nlet l = 11;\nlet a: ["
                  ++ ty
                  ++ "; 5] = ["
                  ++ v
                  ++ "; 5];\nlet m = 22;\nlet b = a;\nlet r = 33;\nlet n = 0;\n"
                  ++ "if a == b { n = n + 1; }\nfor i in 0usize..5 {\nif b[i] == "
                  ++ v
                  ++ " { n = n + 10; }\nb = a;\nb[i] = "
                  ++ other
                  ++ ";\nif a != b { n = n + 100; }\n}\n"
                  ++ "if l == 11 && m == 22 && r == 33 { n } else { 0 - 1 }\n}"
              )
              `shouldReturn` "551"
      check "u8" "255" "0"
      check "i32" "-2" "2"
      check "u32" "4294967295" "1"
      check "i64" "-1" "4294967295"
      check "usize" "7" "8"
      check "bool" "true" "false"
      check "char" "'あ'" "'い'"
      check "&i64" "&X" "&Y"
      check "[u8; 3]" "[1, 2, 3]" "[1, 2, 4]"
    it "パディングのある構造体・&str の [e; N] とコピー" $
      compileSourceAndRun
        "struct P { a: u8, b: i64, s: &str, c: u8 }\nfn main() -> i64 {\nlet a = [P { a: 1, b: -5, s: \"abc\", c: 9 }; 4];\nlet b = a;\na[2].b = 100;\nlet n = 0;\nfor p in &b { n = n + p.a as i64 + p.b + p.s.len() as i64 + p.c as i64; }\nlet t = [\"xy\"; 3];\nlet u = t;\nn * 10 + u[2].len() as i64\n}"
        `shouldReturn` "322"
    it "自己代入・ポインタ経由・行のコピー" $
      compileSourceAndRun
        "fn main() -> i64 {\nlet m = [[1, 2, 3], [4, 5, 6]];\nm = m;\nm[0] = m[1];\nlet p = &m[1];\n*p = [7; 3];\n*p = *p;\nm[0][0] * 1000 + m[0][2] * 100 + m[1][0] * 10 + m[1][2]\n}"
        `shouldReturn` "4677"
    it "7個以上の引数の関数へ配列・構造体を渡し、配列を返す" $
      compileSourceAndRun
        "struct P { a: u8, b: i64 }\nfn f(a: i64, b: [i32; 3], c: u8, d: P, e: i64, g: bool, h: [u8; 5], i: i64) -> [i64; 4] {\nlet r = [a; 4];\nr[1] = b[2] as i64 + c as i64;\nr[2] = d.a as i64 + d.b + e;\nif g { r[3] = h[4] as i64 + i; }\nr\n}\nfn main() -> i64 {\nlet r = f(1, [2; 3], 3, P { a: 4, b: 5 }, 6, true, [7; 5], 8);\nr[0] * 10000 + r[1] * 1000 + r[2] * 100 + r[3]\n}"
        `shouldReturn` "16515"
    it "[e; N] の e は1回だけ評価する（戻り先へ直接書き込む場合も）" $
      compileSourceAndRun
        "static C: i64 = 0;\nfn next() -> i64 { C = C + 1; C }\nfn f() -> [[i64; 2]; 3] { [[next(); 2]; 3] }\nfn main() -> i64 { let a = f(); a[0][0] + a[1][1] + a[2][1] + C * 10 }"
        `shouldReturn` "13"
    it "式の途中での比較・コピー（操作スタックに値が残っている場合）" $
      compileSourceAndRun
        "fn id(a: [i64; 3]) -> [i64; 3] { a }\nfn main() -> i64 { let a = [3; 3]; 100 + { let b = a; b[2] } * (if id(a) == [3; 3] { 2 } else { 5 }) }"
        `shouldReturn` "106"
    it "static の [e; N]：入れ子・構造体・アドレスの定数・文字列" $
      compileSourceAndRun
        "struct P { a: u8, p: &i64, s: &str }\nstatic X: i64 = 5;\nstatic Q: [&i64; 3] = [&X; 3];\nstatic S: [P; 2] = [P { a: 1, p: &X, s: \"abc\" }; 2];\nstatic M: [[i32; 2]; 3] = [[-1, 2]; 3];\nstatic N: [i64; 2] = [-1; 2];\nstatic W: [i64; 2] = [1099511627776; 2];\nstatic Z: [[u8; 2]; 2] = [[0; 2]; 2];\nstatic E: i64 = 9;\nfn main() -> i64 {\nif W[1] != 1099511627776 || N[1] != -1 || Z[1][1] != 0 || E != 9 { return 0; }\n*Q[2] * 1000 + *S[1].p * 100 + S[1].s.len() as i64 * 10 + (M[2][0] + M[2][1]) as i64 + S[1].a as i64\n}"
        `shouldReturn` "5532"
    it "static の配列のコピー・比較" $
      compileSourceAndRun
        "static A: [i32; 1000] = [6; 1000];\nstatic B: [i32; 1000] = [0; 1000];\nfn main() -> i64 { let before = A == B; B = A; let l = B; if !before && A == B && l == A { l[999] as i64 } else { 0 } }"
        `shouldReturn` "6"

  describe "配列の長さ・型の大きさの上限（意味論エラー）" $ do
    let check src = fmap (const ()) (tokenize src >>= parse >>= compile testModule noImports)
        tooLong n = Left ("array length too large: " ++ n ++ " (maximum is 9223372036854775807)")
        tooLarge ty size = Left ("type too large: " ++ ty ++ " is " ++ size ++ " bytes (maximum is 9223372036854775807)")
        frameOver name size = Left ("stack frame too large: " ++ name ++ " needs " ++ size ++ " bytes (maximum is 2147483632)")
    it "長さは書く場所によらず検査する" $ do
      let wrapped = tooLong "18446744073709551615"
      check "fn main() { let a = [0; 0 - 1]; }" `shouldBe` wrapped
      check "fn main() { let a: [i64; 0 - 1] = [0; 3]; }" `shouldBe` wrapped
      check "static A: [u8; 0 - 1] = [0; 0 - 1];" `shouldBe` wrapped
      check "fn f(a: &[i64; 0 - 1]) {}" `shouldBe` wrapped
      check "fn f() -> [i64; 0 - 1] { [0; 3] }" `shouldBe` wrapped
      check "extern \"C\" { fn f(a: &[i64; 0 - 1]); }" `shouldBe` wrapped
      check "struct P { a: [u8; 0 - 1] }" `shouldBe` wrapped
      check "const N: usize = 2;\nfn f(a: &[u8; N - 3]) {}" `shouldBe` wrapped
    it "長さの境界" $ do
      check "fn f(a: &[u8; 9223372036854775807]) {}" `shouldBe` Right ()
      check "fn f(a: &[u8; 9223372036854775808]) {}" `shouldBe` tooLong "9223372036854775808"
    it "配列の大きさ（ポインタ・スライスの先、入れ子を含む）" $ do
      check "fn f(a: &[i64; 1152921504606846975]) {}" `shouldBe` Right ()
      check "fn f(a: &[i64; 1152921504606846976]) {}" `shouldBe` tooLarge "[i64; 1152921504606846976]" "9223372036854775808"
      check "fn f(a: &[[i64; 4294967296]; 4294967296]) {}" `shouldBe` tooLarge "[[i64; 4294967296]; 4294967296]" "147573952589676412928"
      check "fn f(a: &[[u8; 9223372036854775807]]) {}" `shouldBe` Right ()
      check "fn f(a: &[[i64; 2305843009213693952]]) {}" `shouldBe` tooLarge "[i64; 2305843009213693952]" "18446744073709551616"
      check "fn main() { let p: &&[i64; 2305843009213693952] = 1; }" `shouldBe` tooLarge "[i64; 2305843009213693952]" "18446744073709551616"
      check "static P: &[i64; 2305843009213693952] = &P;" `shouldBe` tooLarge "[i64; 2305843009213693952]" "18446744073709551616"
      check "extern \"C\" { fn f() -> &[i64; 2305843009213693952]; }" `shouldBe` tooLarge "[i64; 2305843009213693952]" "18446744073709551616"
    it "型注釈の無い配列リテラル" $ do
      let huge = tooLarge "[[i64; 4294967296]; 4294967296]" "147573952589676412928"
      check "fn main() { let a = [[0; 4294967296]; 4294967296]; }" `shouldBe` huge
      check "fn main() -> usize { [[0; 4294967296]; 4294967296].len() }" `shouldBe` huge
    it "構造体" $ do
      check "struct P { a: [u8; 9223372036854775800], b: u8 }" `shouldBe` Right ()
      check "struct P { a: [u8; 9223372036854775800], b: i64 }" `shouldBe` tooLarge "P" "9223372036854775808"
      check "struct P { a: [i64; 2305843009213693952], b: i64 }" `shouldBe` tooLarge "[i64; 2305843009213693952]" "18446744073709551616"
      check "struct P { a: i64, b: i64 }\nfn f(a: &[P; 576460752303423488]) {}" `shouldBe` tooLarge "[P; 576460752303423488]" "9223372036854775808"
      check "struct P { v: i64, next: &[P; 1152921504606846976] }" `shouldBe` tooLarge "[P; 1152921504606846976]" "18446744073709551616"
    it "スタックフレーム" $ do
      check "fn main() { let a = [0u8; 2147483632]; }" `shouldBe` Right ()
      check "fn main() { let a = [0u8; 2147483633]; }" `shouldBe` frameOver "main" "2147483633"
      check "fn main() { let a = [0u8; 1500000000]; let b = a; }" `shouldBe` frameOver "main" "3000000000"
      check "fn main() { { let a = [0u8; 1500000000]; }; { let b = [0u8; 1500000000]; }; }" `shouldBe` Right ()
      check "fn f(a: [u8; 3000000000]) {}" `shouldBe` frameOver "f" "3000000008"
      check "fn f(a: &[u8; 1200000000]) -> bool { ({ *a }) == { *a } }" `shouldBe` frameOver "f" "2400000008"
      check "fn g(a: [u8; 1000000000]) {}\nfn f(p: &[u8; 1000000000]) { let a = *p; let b = a; g(b); }" `shouldBe` frameOver "f" "3000000008"
    it "合計が64bitを超えるローカルも検出する" $
      check "fn main() { let a = [0u8; 9223372036854775807]; let b = a; let c = b; }" `shouldBe` frameOver "main" "9223372036854775807"
    it "static の大きさ" $ do
      check "static T: [u8; 2147483647] = [0; 2147483647];" `shouldBe` Right ()
      check "static T: [u8; 2147483648] = [0; 2147483648];" `shouldBe` Left "static too large: T is 2147483648 bytes (maximum is 2147483647)"

  describe "compile + codegen + gcc（配列の長さ・型の大きさの上限の結合テスト）" $ do
    it "2^31 を超えるオフセットのフィールド・要素のアドレス（値は作らず、ポインタだけを使う）" $
      compileSourceAndRun
        "struct P { h: i64, a: [u8; 3000000000], b: i64 }\nextern \"C\" { fn malloc(n: usize) -> &P; fn labs(p: &i64) -> i64; }\nfn main() -> i64 {\nlet p = malloc(3000000016);\np.h = 1;\np.a[2999999999] = 2;\np.b = 3;\nlet q = &p.a;\nlabs(&p.b) - labs(&p.h) + p.h * 100 + q[2999999999] as i64 * 10 + p.b\n}"
        `shouldReturn` "3000000131"

  describe "&strの部分スライス（compile・codegen）" $ do
    let instrsOf body = (\(_, _, is) -> is) <$> (tokenize ("fn main() { " ++ body ++ " }") >>= parse >>= compileMain)
        pops = [IPop, IPop, Push 0, Label ".Lfn_end0"]
    it "値の2スロットに両端を続け、文字列の単位で切る" $ do
      instrsOf "&\"abc\"[1..2];" `shouldBe` Right ([PushStr [97, 98, 99], Push 3, Push 1, Push 2, ISliceRange (Just ExclusiveEnd) SliceStr] ++ pops)
      instrsOf "&\"abc\"[1..];" `shouldBe` Right ([PushStr [97, 98, 99], Push 3, Push 1, ISliceRange Nothing SliceStr] ++ pops)
    it "境界の検査は文字列だけ、範囲の検査の後に出す" $ do
      let code unit = lines (codegenMain [] TUnit [PushStr [97], Push 1, Push 0, Push 1, ISliceRange (Just ExclusiveEnd) unit, IPop, IPop, Push 0])
          errorJumps ls = [w | l <- ls, [j, w] <- [words l], j `elem` ["ja", "jl"]]
      errorJumps (code SliceStr) `shouldBe` [".Lslice_error", ".Lslice_error", ".Lstr_boundary_error", ".Lstr_boundary_error"]
      errorJumps (code (SliceElems 1)) `shouldBe` [".Lslice_error", ".Lslice_error"]

  describe "&strの部分スライス（意味論エラー）" $ do
    let inMain body = fmap (const ()) (tokenize ("static V: &str = \"abc\";\nstruct H { name: &str }\nfn g() -> H { H { name: \"abc\" } }\nfn main() {\nlet s = \"abc\";\n" ++ body ++ "\n}") >>= parse >>= compileMain)
        inFn fn = fmap (const ()) (tokenize (fn ++ "\nfn main() { }") >>= parse >>= compileMain)
        needsRef = Left "str type must be used behind a reference: &str"
    it "& が無い" $ do
      inMain "let t = s[1..3];" `shouldBe` needsRef
      inMain "let t: &str = s[1..3];" `shouldBe` needsRef
      inMain "let p = &s; p[1..3];" `shouldBe` needsRef
      inMain "s[1..3] = s;" `shouldBe` needsRef
      inMain "*s[1..3];" `shouldBe` needsRef
    it "リテラルの開始 > 終了" $
      inMain "&s[3..1];" `shouldBe` Left "slice range starts at 3 but ends at 1"
    it "型" $ do
      inMain "let t: &[u8] = &s[1..];" `shouldBe` Left "type mismatch: expected &[u8], found &str"
      inMain "let t: &str = &[1u8, 2][1..];" `shouldBe` Left "cannot take address of a temporary value"
      inMain "&s[0i32..];" `shouldBe` Left "type mismatch: expected usize, found i32"
      inMain "s[1..][0];" `shouldBe` Left "cannot index into a value of type &str"
      inMain "&s[1..] == s;" `shouldBe` Right ()
      inMain "let p = &s; let q = &p; &q[1..];" `shouldBe` Left "cannot slice a value of type &&&str"
    it "fnから返せ、staticに代入できる（指す先はローカル変数ではない）" $ do
      inFn "fn f(s: &str) -> &str { &s[1..] }" `shouldBe` Right ()
      inFn "fn f() -> &str { let s = \"abc\"; &s[1..][..1] }" `shouldBe` Right ()
      inFn "fn f() -> &str { let a = [\"abc\"]; &a[0][1..] }" `shouldBe` Right ()
      inMain "V = &s[1..];" `shouldBe` Right ()
      inMain "&g().name[1..];" `shouldBe` Right ()
    it "staticの初期値には書けない" $
      inFn "static W: &str = &\"abc\"[1..];" `shouldBe` Left "initializer of W is not a constant expression"

  describe "compile + codegen + gcc（&strの部分スライスの結合テスト）" $ do
    it "sample/samp062-0.sl" $
      compileSourceAndRun "fn skip(s: &str, n: usize) -> &str { &s[n..] }\n\nfn main() -> &str {\n    let s = \"こんにちは、世界\";\n    let hello = &s[..15];\n    let rest = skip(s, hello.len());\n    &rest[3..]\n}\n" `shouldReturn` "世界"
    let decls = "static V: &str = \"あいう\";\nstatic LOG: i64 = 0;\nstruct H { name: &str }\nfn g() -> H { H { name: \"xあy\" } }\nfn id(s: &str) -> &str { LOG = LOG * 10 + 9; s }\nfn e(x: usize) -> usize { LOG = LOG * 10 + x as i64; x }\n"
        -- a(1) あ(3) 𠮷(4) é(2)。境界は 0, 1, 4, 8, 10
        program ty body = decls ++ "fn main() -> " ++ ty ++ " {\nlet s = \"aあ𠮷é\";\n" ++ body ++ "\n}"
        runStr body = compileSourceAndRun (program "&str" body)
        runInt body = compileSourceAndRun (program "i64" body)
        failsWith msg body = compileSourceAndRunExit (program "&str" body) `shouldReturn` (ExitFailure 1, msg)
        notBoundary = failsWith "string slice is not on a char boundary"
        outOfBounds = failsWith "slice range out of bounds"
    it "6種の範囲と1〜4バイトの文字" $ do
      runStr "&s[1..4]" `shouldReturn` "あ"
      runStr "&s[4..=7]" `shouldReturn` "𠮷"
      runStr "&s[8..]" `shouldReturn` "é"
      runStr "&s[..1]" `shouldReturn` "a"
      runStr "&s[..=3]" `shouldReturn` "aあ"
      runStr "&s[..]" `shouldReturn` "aあ𠮷é"
    it "空の部分文字列" $
      runInt "let n = s.len();\n(s[n..].len() + s[4..4].len() + s[..0].len() + s[1..=0].len() + \"\"[..].len() + s[n..][..].len()) as i64" `shouldReturn` "0"
    it "いろいろな基底" $ do
      runStr "&s[1..][3..][..4]" `shouldReturn` "𠮷"
      runStr "&\"あいう\"[3..6]" `shouldReturn` "い"
      runStr "&V[6..]" `shouldReturn` "う"
      runStr "let p = &s; &p[8..]" `shouldReturn` "é"
      runStr "let names = [\"x\", \"あい\"]; &names[1][3..]" `shouldReturn` "い"
      runStr "let h = g(); let p = &h; &p.name[1..4]" `shouldReturn` "あ"
      runStr "&g().name[4..]" `shouldReturn` "y"
      runStr "V = &V[3..]; &V[3..]" `shouldReturn` "う"
    it "評価順は基底 → 開始 → 終了で、1回だけ評価する" $
      runInt "let t = &id(s)[e(1)..e(4)];\nLOG * 10 + t.len() as i64" `shouldReturn` "9143"
    it "文字の途中のすべての位置で、開始・終了とも実行時エラーになる" $ do
      mapM_ (\i -> notBoundary ("&s[" ++ show i ++ "..]")) [2, 3, 5, 6, 7, 9 :: Int]
      mapM_ (\i -> notBoundary ("&s[.." ++ show i ++ "]")) [2, 3, 5, 6, 7, 9 :: Int]
      notBoundary "&s[1..=1]"
      notBoundary "&s[2..2]"
      notBoundary "&s[1..][1..]"
    it "範囲の誤りを先に報告する" $ do
      outOfBounds "&s[2..11]"
      outOfBounds "&s[..11]"
      outOfBounds "&s[..=10]"
      outOfBounds "&s[11..]"
      outOfBounds "let i: usize = 3; let j: usize = 2; &s[i..j]"
      outOfBounds "&s[..4][5..]"
    it "as_ptr()と長さをwriteに渡すと、部分だけを出力する" $
      compileSourceAndRun "extern \"C\" { fn write(fd: i32, buf: &u8, n: usize) -> i64; }\nfn main() { let t = &\"こんにちは、世界\"[..15]; write(1, t.as_ptr(), t.len()); }" `shouldReturn` "こんにちは"

  describe "構造体の static（compile・codegen）" $ do
    let compileStatics src = cmStatics <$> (tokenize src >>= parse >>= compile testModule noImports)
        padded = [SVal W8 (SInt 1), SPad 7, SVal W64 (SInt 2), SVal W8 (SInt 3), SPad 3, SVal W32 (SInt (-4)), SVal W32 (SInt 1), SPad 4]
    it "オフセットの順に並べ、フィールドの間と末尾をパディングで埋める" $ do
      compileStatics "struct M { a: u8, b: i64, c: u8, d: i32, e: bool }\nstatic S: M = M { d: -4, a: 1, e: true, b: 2, c: 3 };\nfn main() {}"
        `shouldBe` Right [(sym "S", 8, padded)]
      compileStatics "struct P { a: i32, b: u8 }\nstatic S: [P; 2] = [P { a: 1, b: 2 }; 2];\nfn main() {}"
        `shouldBe` Right [(sym "S", 4, [SRepeat 2 [SVal W32 (SInt 1), SVal W8 (SInt 2), SPad 3]])]
    it "フィールドのアドレスの定数（後で定義する static・自分自身も指せる）" $
      compileStatics "struct P { a: u8, b: [i32; 2] }\nstruct N { p: &i32, next: &N }\nstatic S: N = N { p: &T[1].b[1], next: &S };\nstatic T: [P; 2] = [P { a: 0, b: [0; 2] }; 2];\nfn main() {}"
        `shouldBe` Right
          [ (sym "S", 8, [SVal W64 (SAddr (sym "T") 20), SVal W64 (SAddr (sym "S") 0)]),
            (sym "T", 4, [SRepeat 2 [SVal W8 (SInt 0), SPad 3, SRepeat 2 [SVal W32 (SInt 0)]]])
          ]
    it "同じ幅の値が続く間は1行にまとめ、パディングは .zero で出力する" $
      codegen [] [("S", 8, padded)] [] Nothing
        `shouldContain` "    .balign 8\nS:\n    .byte 1\n    .zero 7\n    .quad 2\n    .byte 3\n    .zero 3\n    .long -4, 1\n    .zero 4\n"

  describe "構造体の static（意味論エラー）" $ do
    let compileSource body = fmap (const ()) (tokenize (decls ++ body ++ "\nfn main() {}") >>= parse >>= compileMain)
        decls = "struct Point { x: i64, y: i64 }\nstruct Size { x: i64, y: i64 }\nstruct R { p: &i64 }\nstatic G: i64 = 1;\n"
        notConst = Left "initializer of S is not a constant expression"
    it "リテラルの誤り" $ do
      compileSource "static S: Point = Point { x: 1 };" `shouldBe` Left "missing field in Point: y"
      compileSource "static S: Point = Point { x: 1, y: 2, x: 3 };" `shouldBe` Left "field specified more than once: x (Point)"
      compileSource "static S: Point = Point { x: 1, y: 2, z: 3 };" `shouldBe` Left "no field named z in Point"
      compileSource "static S: Point = Size { x: 1, y: 2 };" `shouldBe` Left "type mismatch: expected Point, found Size"
      compileSource "static S: Point = Foo { x: 1 };" `shouldBe` Left "undeclared struct: Foo"
      compileSource "static S: Point = Point { x: 1, y: true };" `shouldBe` Left "type mismatch: expected i64, found bool"
    it "定数式でない初期値" $ do
      compileSource "static S: Point = 0;" `shouldBe` notConst
      compileSource "static T: Point = Point { x: 1, y: 2 };\nstatic S: Point = T;" `shouldBe` notConst
      compileSource "static S: Point = Point { x: G, y: 2 };" `shouldBe` notConst
      compileSource "static S: i64 = Point { x: 1, y: 2 };" `shouldBe` notConst
      compileSource "static S: &Point = 0;" `shouldBe` notConst
    it "フィールドのアドレスの定数の誤り" $ do
      compileSource "static T: Point = Point { x: 1, y: 2 };\nstatic S: &i64 = &T.z;" `shouldBe` Left "no field named z in Point"
      compileSource "static T: Point = Point { x: 1, y: 2 };\nstatic S: &i32 = &T.x;" `shouldBe` Left "type mismatch: expected &i32, found &i64"
      compileSource "static S: &i64 = &G.x;" `shouldBe` Left "no field named x for type i64"
      compileSource "static T: Point = Point { x: 1, y: 2 };\nstatic P: &Point = &T;\nstatic S: &i64 = &P.x;" `shouldBe` notConst
    it "pub static・const・ローカルを指すポインタの代入" $ do
      compileSource "pub static S: Point = Point { x: 1, y: 2 };" `shouldBe` Left "private struct in public interface: Point (S)"
      compileSource "static T: Point = Point { x: 1, y: 2 };\npub static S: [&Point; 1] = [&T];" `shouldBe` Left "private struct in public interface: Point (S)"
      compileSource "const S: Point = Point { x: 1, y: 2 };" `shouldBe` Left "invalid type for constant: S"
      compileSource "static S: R = R { p: &G };\nfn f() { let x = 1; S.p = &x; }" `shouldBe` Left "cannot store reference to local variable in static: S"

  describe "compile + codegen + gcc（構造体の static の結合テスト）" $ do
    it "フィールドのアドレス・自分を指すポインタ・コピー（sample/samp055-0.sl）" $
      compileSourceAndRun
        "struct Point { x: i64, y: i64 }\nstruct Item { id: u8, pos: Point, next: &Item }\n\nstatic ORIGIN: Point = Point { x: 1, y: 2 };\nstatic PX: &i64 = &ORIGIN.x;\nstatic ITEMS: [Item; 2] = [\n    Item { id: 1, pos: Point { x: 3, y: 4 }, next: &ITEMS[1] },\n    Item { id: 2, pos: Point { x: 5, y: 6 }, next: &ITEMS[1] }\n];\n\nfn sum(p: &Item) -> i64 {\n    let s = p.pos.x;\n    while p != p.next { p = p.next; s = s + p.pos.x; }\n    s\n}\n\nfn main() -> i64 {\n    *PX = 10;\n    ORIGIN.y = ITEMS[0].pos.y;\n    let o = ORIGIN;\n    sum(&ITEMS[0]) * 100 + o.x + o.y\n}\n"
        `shouldReturn` "814"
    it "幅の混在とパディング・配列のフィールド・[e; N]" $
      compileSourceAndRun
        "const N: usize = 3;\nstruct M { a: u8, b: i64, c: u8, d: i32, e: bool, f: (), items: [u8; N] }\nstatic MS: [M; 3] = [M { items: [1, 2, N as u8], a: 1, b: 2, c: 3, d: -4, e: true, f: () }; 3];\nstatic G: i64 = 77;\nfn main() -> i64 {\nMS[1] = M { a: 255, b: -1, c: 254, d: -1, e: false, f: (), items: [9; N] };\nlet s = 0;\nlet i: usize = 0;\nwhile i < 3 { if MS[i].e { s = s + MS[i].a as i64 + MS[i].b + MS[i].c as i64 + MS[i].d as i64 + MS[i].items[2] as i64; } i = i + 1; }\ns * 1000 + MS[1].items.len() as i64 * 100 + G + MS[1].a as i64\n}"
        `shouldReturn` "10632"
    it "互いを指すstatic・構造体の配列の配列・値渡しと値返し・行のコピー" $
      compileSourceAndRun
        "struct Point { x: i64, y: i64 }\nstruct Node { v: i64, next: &Node }\nstatic A: Node = Node { v: 1, next: &B };\nstatic B: Node = Node { next: &A, v: 2 };\nstatic T: [[Point; 2]; 2] = [[Point { x: 1, y: 2 }; 2], [Point { x: 3, y: 4 }, Point { x: 5, y: 6 }]];\nstatic PY: &i64 = &T[1][1].y;\nstatic S: Point = Point { x: 0, y: 0 };\nfn swap(p: Point) -> Point { Point { x: p.y, y: p.x } }\nfn main() -> i64 {\nS = swap(T[1][0]);\n*PY = 9;\nT[0] = T[1];\nS.x = S.x + T[0][1].y;\nlet n = A.next.next.next.v;\nS = swap(S);\nn * 1000 + S.x * 100 + S.y\n}"
        `shouldReturn` "2313"
    it "非公開の構造体の static を持つソースを import できる"
      $ withSources
        [ ("main.sl", "import \"lib.sl\";\nstruct P { a: u8, b: i64 }\nstatic S: P = P { a: 1, b: 2 };\nfn main() -> i64 { S.b * 10 + f() }"),
          ("lib.sl", "const N: usize = 2;\nstruct P { v: [i64; N] }\nstatic S: P = P { v: [3, 4] };\npub fn f() -> i64 { S.v[1] }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "24\n"

  describe "公開する定義の型（意味論エラー）" $ do
    let compileSource body = fmap (const ()) (tokenize ("struct S { v: i64 }\n" ++ body ++ "\nfn main() {}") >>= parse >>= compileMain)
        private place = Left ("private struct in public interface: S (" ++ place ++ ")")
    it "非公開の構造体は、pubの構造体のpubのフィールドに書けない" $ do
      compileSource "pub struct P { pub s: S }" `shouldBe` private "P.s"
      compileSource "pub struct P { pub s: &[S; 2] }" `shouldBe` private "P.s"
      compileSource "pub struct P { s: S, pub v: i64 }" `shouldBe` Right ()
      compileSource "struct P { pub s: S }" `shouldBe` Right ()
    it "pubの構造体は、pubのfn・extern・staticの型に書ける" $ do
      compileSource "pub struct P { v: i64 }\npub fn f(p: P, q: &P) -> [P; 2] { [p, *q] }" `shouldBe` Right ()
      compileSource "pub struct P { v: i64 }\npub static X: P = P { v: 1 };\npub static Y: &P = &X;" `shouldBe` Right ()
      compileSource "pub struct P { v: i64 }\nextern \"C\" { pub fn g(p: &P); }" `shouldBe` Right ()

  describe "ソースをまたぐ構造体（Driver）" $ do
    let runs files expected = withSources files $ \dir -> do
          build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
          readProcess (dir </> "prog") [] "" `shouldReturn` expected
        failsWith files expected = withSources files $ \dir ->
          build (BuildOpts [dir </> "main.sl"] (dir </> "main.o") ObjOnly Nothing) `shouldReturn` Left (expected dir)
    it "&str・スライスの pub static（step059）" $
      runs
        [ ("main.sl", "import \"tok.sl\";\nstatic MINE: &str = \"ab\";\nfn main() -> i64 { NAME = \"xyz\"; VIEW[0] = 9; name_len() * 1000 + (TOKS[1].text.len() * 100 + MINE.len() * 10) as i64 + first() }"),
          ("tok.sl", "pub struct Tok { pub text: &str }\nstatic DATA: [i64; 2] = [1, 2];\npub static NAME: &str = \"ab\";\npub static VIEW: &[i64] = &DATA;\npub static TOKS: [Tok; 2] = [Tok { text: \"a\" }, Tok { text: \"hello\" }];\npub fn name_len() -> i64 { NAME.len() as i64 }\npub fn first() -> i64 { DATA[0] }")
        ]
        "3529\n"
    it "&str・スライスのフィールドを持つ pub struct（step058）" $
      runs
        [ ("main.sl", "import \"tok.sl\";\nfn main() -> i64 { let a = [3, 4]; let t = make(\"abc\", &a); let u = Tok { text: \"hello\", v: t.v }; (t.text.len() * 100 + u.text.len() * 10) as i64 + u.v[1] }"),
          ("tok.sl", "pub struct Tok { pub text: &str, pub v: &[i64] }\npub fn make(s: &str, v: &[i64]) -> Tok { Tok { text: s, v: v } }")
        ]
        "354\n"
    it "リテラル・フィールド・static・値渡しと値返し（sample/samp056-0.sl）" $
      runs
        [("main.sl", "import \"lib/samp056lib.sl\";\n\nstruct Rect { min: Point, max: Point }\nstatic ORIGIN: Point = Point { x: 1, y: 2 };\n\nfn main() -> i64 {\n    let r = Rect { min: ORIGIN, max: add(ORIGIN, Point { x: 10, y: 20 }) };\n    let c = counter(5);\n    next(&c);\n    c.step = 7;\n    r.max.x * 100 + r.max.y + next(&c)\n}\n"), ("lib/samp056lib.sl", "pub struct Point { pub x: i64, pub y: i64 }\npub struct Counter { n: i64, pub step: i64 }\n\npub fn add(a: Point, b: Point) -> Point { Point { x: a.x + b.x, y: a.y + b.y } }\npub fn counter(step: i64) -> Counter { Counter { n: 0, step } }\npub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }\n")]
        "1134\n"
    it "pub static・スライス・別のソースのconstで決まる長さとパディング" $
      runs
        [("main.sl", "import \"a.sl\";\nstruct Out { t: u8, p: In, u: u8 }\nfn main() -> i64 {\nPS[1] = In { t: 1, v: [5, 6] };\nlet o = Out { t: 9, p: PS[1], u: 7 };\nlet os = [o; 2];\nos[0].p.v[1] = 8;\nsum(&PS) * 100 + os[1].p.v[1] * 10 + os[0].u as i64\n}"), ("a.sl", "const N: usize = 2;\npub struct In { pub t: u8, pub v: [i64; N] }\npub static PS: [In; 2] = [In { t: 0, v: [1, 2] }; 2];\npub fn sum(s: &[In]) -> i64 { s[0].v[0] + s[1].v[0] }")]
        "667\n"
    it "直接importしていないソースの構造体の値を使え、同名の自分の構造体とは区別される" $
      runs
        [("main.sl", "import \"b.sl\";\nstruct Point { z: u8 }\nfn main() -> i64 {\nlet p = make();\nlet b = mkbox();\nlet q = Point { z: 3 };\np.x * 100 + b.p.y * 10 + q.z as i64\n}"), ("a.sl", "pub struct Point { pub x: i64, pub y: i64 }"), ("b.sl", "import \"a.sl\";\npub struct Box { pub p: Point, pub tag: u8 }\npub fn make() -> Point { Point { x: 1, y: 2 } }\npub fn mkbox() -> Box { Box { p: make(), tag: 4 } }")]
        "123\n"
    it "循環するimportで互いを指す構造体" $
      runs
        [("main.sl", "import \"a.sl\";\nimport \"b.sl\";\nstatic X: A = A { v: 1, b: &Y };\nstatic Y: B = B { v: 2, a: &X };\nfn main() -> i64 { X.b.a.b.v * 10 + f(&X) }"), ("a.sl", "import \"b.sl\";\npub struct A { pub v: i64, pub b: &B }\npub fn f(a: &A) -> i64 { g(a.b) }"), ("b.sl", "import \"a.sl\";\npub struct B { pub v: i64, pub a: &A }\npub fn g(b: &B) -> i64 { b.a.v }")]
        "21\n"
    it "非公開のフィールドは、定義したソースの外では使えない（コピーはできる）" $ do
      failsWith
        [("main.sl", "import \"geom.sl\";\nfn main() {\nlet c = counter(1);\nc.n;\n}"), ("geom.sl", "pub struct Point { pub x: i64, pub y: i64 }\npub struct Counter { n: i64, pub step: i64 }\nstruct Secret { v: i64 }\npub fn counter(step: i64) -> Counter { let s = Secret { v: 0 }; Counter { n: s.v, step } }\npub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }\n")]
        (\dir -> (dir </> "main.sl") ++ ": field n of struct geom::Counter is private")
      failsWith
        [("main.sl", "import \"geom.sl\";\nfn main() {\nlet c = counter(1);\nc.n = 5;\n}"), ("geom.sl", "pub struct Point { pub x: i64, pub y: i64 }\npub struct Counter { n: i64, pub step: i64 }\nstruct Secret { v: i64 }\npub fn counter(step: i64) -> Counter { let s = Secret { v: 0 }; Counter { n: s.v, step } }\npub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }\n")]
        (\dir -> (dir </> "main.sl") ++ ": field n of struct geom::Counter is private")
      failsWith
        [("main.sl", "import \"geom.sl\";\nfn main() {\nlet c = Counter { n: 0, step: 1 };\n}"), ("geom.sl", "pub struct Point { pub x: i64, pub y: i64 }\npub struct Counter { n: i64, pub step: i64 }\nstruct Secret { v: i64 }\npub fn counter(step: i64) -> Counter { let s = Secret { v: 0 }; Counter { n: s.v, step } }\npub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }\n")]
        (\dir -> (dir </> "main.sl") ++ ": cannot construct geom::Counter: field n is private")
      failsWith
        [("main.sl", "import \"geom.sl\";\nfn main() {\nlet c = Counter { step: 1 };\n}"), ("geom.sl", "pub struct Point { pub x: i64, pub y: i64 }\npub struct Counter { n: i64, pub step: i64 }\nstruct Secret { v: i64 }\npub fn counter(step: i64) -> Counter { let s = Secret { v: 0 }; Counter { n: s.v, step } }\npub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }\n")]
        (\dir -> (dir </> "main.sl") ++ ": cannot construct geom::Counter: field n is private")
      failsWith
        [("main.sl", "import \"geom.sl\";\nstatic C: Counter = Counter { n: 0, step: 1 };\nfn main() {\n\n}"), ("geom.sl", "pub struct Point { pub x: i64, pub y: i64 }\npub struct Counter { n: i64, pub step: i64 }\nstruct Secret { v: i64 }\npub fn counter(step: i64) -> Counter { let s = Secret { v: 0 }; Counter { n: s.v, step } }\npub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }\n")]
        (\dir -> (dir </> "main.sl") ++ ": cannot construct geom::Counter: field n is private")
      runs
        [("main.sl", "import \"geom.sl\";\nfn main() -> i64 { let c = counter(2); next(&c); let d = c; next(&c); let e = [d, c]; next(&e[0]) * 10 + next(&e[1]) }"), ("geom.sl", "pub struct Point { pub x: i64, pub y: i64 }\npub struct Counter { n: i64, pub step: i64 }\nstruct Secret { v: i64 }\npub fn counter(step: i64) -> Counter { let s = Secret { v: 0 }; Counter { n: s.v, step } }\npub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }\n")]
        "46\n"
    it "import先のstaticの初期値の公開範囲は、import先のソースから見て判定する" $ do
      runs
        [("main.sl", "import \"b.sl\";\nfn main() -> i64 { get() * 10 + X.w }"), ("b.sl", "pub struct P { v: i64, pub w: i64 }\npub static X: P = P { v: 1, w: 2 };\npub fn get() -> i64 { X.v }")]
        "12\n"
      failsWith
        [("main.sl", "import \"b.sl\";\nfn main() { X.w; }"), ("a.sl", "pub struct P { v: i64, pub w: i64 }"), ("b.sl", "import \"a.sl\";\npub static X: P = P { v: 1, w: 2 };")]
        (\dir -> (dir </> "b.sl") ++ ": cannot construct a::P: field v is private")
    it "見えない名前・別の構造体との取り違え" $ do
      failsWith
        [("main.sl", "import \"geom.sl\";\nfn main() {\nlet s: &Secret = 0;\n}"), ("geom.sl", "pub struct Point { pub x: i64, pub y: i64 }\npub struct Counter { n: i64, pub step: i64 }\nstruct Secret { v: i64 }\npub fn counter(step: i64) -> Counter { let s = Secret { v: 0 }; Counter { n: s.v, step } }\npub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }\n")]
        (\dir -> (dir </> "main.sl") ++ ": unsupported type: Secret")
      failsWith
        [("main.sl", "import \"geom.sl\";\nfn main() {\nSecret { v: 1 };\n}"), ("geom.sl", "pub struct Point { pub x: i64, pub y: i64 }\npub struct Counter { n: i64, pub step: i64 }\nstruct Secret { v: i64 }\npub fn counter(step: i64) -> Counter { let s = Secret { v: 0 }; Counter { n: s.v, step } }\npub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }\n")]
        (\dir -> (dir </> "main.sl") ++ ": undeclared struct: Secret")
      failsWith
        [("main.sl", "import \"b.sl\";\nfn main() { let p: Point = make(); }"), ("a.sl", "pub struct Point { pub x: i64, pub y: i64 }"), ("b.sl", "import \"a.sl\";\npub struct Box { pub p: Point, pub tag: u8 }\npub fn make() -> Point { Point { x: 1, y: 2 } }\npub fn mkbox() -> Box { Box { p: make(), tag: 4 } }")]
        (\dir -> (dir </> "main.sl") ++ ": unsupported type: Point")
      failsWith
        [("main.sl", "import \"b.sl\";\nstruct Point { x: i64, y: i64 }\nfn main() { let p: Point = make(); }"), ("a.sl", "pub struct Point { pub x: i64, pub y: i64 }"), ("b.sl", "import \"a.sl\";\npub struct Box { pub p: Point, pub tag: u8 }\npub fn make() -> Point { Point { x: 1, y: 2 } }\npub fn mkbox() -> Box { Box { p: make(), tag: 4 } }")]
        (\dir -> (dir </> "main.sl") ++ ": type mismatch: expected Point, found a::Point")
    it "名前の衝突" $ do
      failsWith
        [("main.sl", "import \"geom.sl\";\nstruct Point { z: u8 }\nfn main() {\n\n}"), ("geom.sl", "pub struct Point { pub x: i64, pub y: i64 }\npub struct Counter { n: i64, pub step: i64 }\nstruct Secret { v: i64 }\npub fn counter(step: i64) -> Counter { let s = Secret { v: 0 }; Counter { n: s.v, step } }\npub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }\n")]
        (\dir -> (dir </> "main.sl") ++ ": struct already declared in imported file: Point")
      failsWith
        [("main.sl", "import \"a.sl\";\nimport \"geom.sl\";\nfn main() {}"), ("a.sl", "pub struct Point { pub x: i64, pub y: i64 }"), ("geom.sl", "pub struct Point { pub x: i64, pub y: i64 }\npub struct Counter { n: i64, pub step: i64 }\nstruct Secret { v: i64 }\npub fn counter(step: i64) -> Counter { let s = Secret { v: 0 }; Counter { n: s.v, step } }\npub fn next(c: &Counter) -> i64 { c.n = c.n + c.step; c.n }\n")]
        (\dir -> (dir </> "main.sl") ++ ": struct Point is defined in both " ++ (dir </> "a.sl") ++ " and " ++ (dir </> "geom.sl"))
      failsWith
        [("main.sl", "import \"x/a.sl\";\nimport \"y/a.sl\";\nfn main() {}"), ("x/a.sl", "struct P { v: i64 }"), ("y/a.sl", "struct P { v: u8 }")]
        (\dir -> (dir </> "main.sl") ++ ": struct a::P is defined in both " ++ (dir </> "x/a.sl") ++ " and " ++ (dir </> "y/a.sl"))
    it "ソースをまたいで自分自身を値として含む型" $
      failsWith
        [("main.sl", "import \"a.sl\";\nfn main() {}"), ("a.sl", "import \"b.sl\";\npub struct A { pub b: B }"), ("b.sl", "import \"a.sl\";\npub struct B { pub a: A }")]
        (\dir -> (dir </> "main.sl") ++ ": recursive struct has infinite size: a::A")
    it "-cでも、直接importしていないソースまで読む" $
      failsWith
        [("main.sl", "import \"a.sl\";\nfn main() {}"), ("a.sl", "import \"b.sl\";"), ("b.sl", "struct E {}")]
        (\dir -> (dir </> "b.sl") ++ ": empty struct is not supported: E")
    it "-cで別々にコンパイルした.oをリンクできる" $
      withSources [("main.sl", "import \"b.sl\";\nfn main() -> i64 { let b = mkbox(); b.p.x + b.p.y + b.tag as i64 }"), ("a.sl", "pub struct Point { pub x: i64, pub y: i64 }"), ("b.sl", "import \"a.sl\";\npub struct Box { pub p: Point, pub tag: u8 }\npub fn make() -> Point { Point { x: 1, y: 2 } }\npub fn mkbox() -> Box { Box { p: make(), tag: 4 } }")] $ \dir -> do
        let obj name = build (BuildOpts [dir </> name ++ ".sl"] (dir </> name ++ ".o") ObjOnly Nothing)
        mapM obj ["main", "a", "b"] `shouldReturn` replicate 3 (Right ())
        build (BuildOpts [dir </> name ++ ".o" | name <- ["main", "a", "b"]] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "7\n"

  describe "構造体（Driver）" $ do
    it "構造体は定義したソースの中だけで使え、同名の構造体があってもよい"
      $ withSources
        [ ("main.sl", "import \"lib.sl\";\nstruct P { a: u8, b: i64 }\nfn main() -> i64 { let p = P { a: 1, b: 2 }; p.b * 10 + f() }"),
          ("lib.sl", "struct P { v: i64 }\nfn g(p: &P) -> i64 { p.v }\npub fn f() -> i64 { let p = P { v: 3 }; g(&p) }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing) `shouldReturn` Right ()
        readProcess (dir </> "prog") [] "" `shouldReturn` "23\n"

  describe "値を捨てる with-block 式の文（parse）" $ do
    let inMain body = splitMain <$> (tokenize ("fn main() {\n" ++ body ++ "\n}") >>= parse)
    it "while・for の後の ; も式文になる" $ do
      inMain "while false {};" `shouldBe` Right ([], [SExpr (While (BoolLit False) ([], UnitLit))], UnitLit)
      inMain "for i in 0..2 {};" `shouldBe` Right ([], [SExpr (For "i" (ForRange (Lit 0) ExclusiveEnd (Lit 2)) ([], UnitLit))], UnitLit)
    it "後に文・末尾式が続く" $
      inMain "{ 1 }; {} let x = 2; { x }"
        `shouldBe` Right ([], [SExpr (Block ([], Lit 1)), SExprWithBlock (Block ([], UnitLit)), SLetInferred "x" (Lit 2)], Block ([], Var "x"))
    it "空文は無い" $ do
      inMain "{};;" `shouldBe` Left "unexpected token: TSemicolon"
      inMain "let x = 1;;" `shouldBe` Left "unexpected token: TSemicolon"
    it "二項演算子は続けられない" $
      inMain "{ 1 } + 2;" `shouldBe` Left "unexpected token: TPlus"

  describe "値を捨てる with-block 式の文（compile）" $ do
    let mainInstrs body = (\(_, _, instrs) -> instrs) <$> (tokenize ("fn main() {\n" ++ body ++ "\nlet z = 0;\n}") >>= parse >>= compileMain)
        sameWithSemicolon stmt = do
          mainInstrs stmt `shouldSatisfy` isRight
          mainInstrs (stmt ++ ";") `shouldBe` mainInstrs stmt
    it "値が () なら ; の有無で命令列は変わらない" $ do
      sameWithSemicolon "{ let a = 1; }"
      sameWithSemicolon "if true { let a = 1; } else {}"
      sameWithSemicolon "while true { break; }"
      sameWithSemicolon "for i in 0..2 {}"
    it "値は積んでから捨てる" $
      mainInstrs "{ 1 };" `shouldBe` Right [Push 1, IPop, Push 0, Store W64 (-8), Push 0, Label ".Lfn_end0"]
    it "深く入れ子にした ; 付きのブロックをコンパイルする" $ do
      let n = 200 :: Int
      (length <$> mainInstrs (concat (replicate n "{ ") ++ "1" ++ concat (replicate n " };"))) `shouldSatisfy` isRight

  describe "値を捨てる with-block 式の文（意味論エラー）" $ do
    let inMain body = fmap (const ()) (tokenize ("fn main() {\nlet c = true;\n" ++ body ++ "\n}") >>= parse >>= compileMain)
    it "各分岐の型は一致しなければならない" $ do
      inMain "if c { 1 } else { true };" `shouldBe` Left "type mismatch: expected bool, found integer literal"
      inMain "if c { 1 };" `shouldBe` Left "type mismatch: expected (), found integer literal"
    it "; が無ければ値は () に限る" $
      inMain "{ 1 } let y = 2;" `shouldBe` Left "type mismatch: expected (), found integer literal"
    it "fn本体の最後でも ; を付ければ値は捨てられる" $
      fmap (const ()) (tokenize "fn f(c: bool) -> i64 { if c { 1 } else { 2 }; }\nfn main() {}" >>= parse >>= compileMain)
        `shouldBe` Left "type mismatch: expected i64, found ()"

  describe "compile + codegen + gcc（値を捨てる with-block 式の文の結合テスト）" $ do
    it "sample/samp063-0.sl" $
      compileSourceAndRun "static N: i64 = 0;\n\nfn next() -> i64 { N = N + 1; N }\n\nfn main() -> i64 {\n    let c = true;\n    if c { next() } else { 20 };\n    { next(); [1, 2, 3] };\n    while N < 5 { next(); };\n    { 1 };\n    N\n}\n" `shouldReturn` "5"
    let decls = "struct P { x: i64, y: i64 }\nstatic N: i64 = 0;\nfn next() -> i64 { N = N + 1; N }\n"
        runMain body = compileSourceAndRun (decls ++ "fn main() -> i64 {\nlet c = true;\n" ++ body ++ "\n}")
    it "整数・スライス・配列・構造体の値を捨て、周りの変数を壊さない" $
      runMain "let a = 7;\nif c { next() } else { 20 };\n{ next(); \"abc\" };\n{ let t = [next(), 2, 3]; t };\nif c { P { x: next(), y: 2 } } else { P { x: 3, y: 4 } };\nlet b = 8;\n{ [9, 9, 9] };\nN * 100 + a * 10 + b" `shouldReturn` "478"
    it "式の途中・ループの中で繰り返し捨ててもスタックがずれない" $
      runMain "let s = 0;\nfor i in 0..100000 { s = s + 1 * { { i }; if c { \"ab\" } else { \"c\" }; { [i, i] }; next(); 1 }; };\ns + N" `shouldReturn` "200000"
    it "捨てるブロックの中からの break・continue" $
      runMain "let i = 0;\nlet s = 0;\nwhile true { i = i + 1; { if i == 2 { continue; } if i > 4 { break; } i }; s = s * 10 + i; };\ns" `shouldReturn` "134"
    it "捨てるブロックの中からの return" $
      compileSourceAndRun "fn f(c: bool) -> i64 { 1 + { { if c { return 5; } 2 }; 10 } }\nfn main() -> i64 { f(true) * 100 + f(false) }" `shouldReturn` "511"

  describe "要素を順に取り出すfor（parse）" $ do
    let parseSource src = splitMain <$> (tokenize ("fn main() {\n" ++ src ++ "\n}") >>= parse)
    it "in の式の直後が '{' なら ForEach" $ do
      parseSource "for x in &a {}" `shouldBe` Right ([], [], For "x" (ForEach (AddrOf (Var "a"))) ([], UnitLit))
      parseSource "for x in &a[1..3] {}"
        `shouldBe` Right ([], [], For "x" (ForEach (AddrOf (SliceRange (Var "a") (Just (Lit 1)) (Just (ExclusiveEnd, Lit 3))))) ([], UnitLit))
    it "構文エラー" $ do
      parseSource "for x in a; {}" `shouldBe` Left "expected '..', '..=' or '{' in for loop"
      parseSource "for x in P { n: 1 } {}" `shouldBe` Left "struct literal is not allowed in condition (surround it with parentheses)"

  describe "要素を順に取り出すfor（compile）" $ do
    let mainInstrs src = (\(_, _, instrs) -> instrs) <$> (tokenize src >>= parse >>= compileMain)
    it "スライスの2スロットを次の要素のアドレスと残りの個数として使う" $
      mainInstrs "static T: [i32; 3] = [1, 2, 3];\nfn main() {\nfor x in &T {}\n}"
        `shouldBe` Right
          [ LoadGlobalAddr (sym "T"),
            Push 3,
            Store W64 (-8),
            Store W64 (-16),
            Label ".Lfor_start1",
            Load W64 (-8),
            JmpIfZero ".Lfor_end2",
            Load W64 (-16),
            Store W64 (-24),
            Load W64 (-16),
            Push 4,
            IAdd W64,
            Store W64 (-16),
            Load W64 (-8),
            Push 1,
            ISub W64,
            Store W64 (-8),
            Jmp ".Lfor_start1",
            Label ".Lfor_end2",
            Push 0,
            Label ".Lfn_end0"
          ]

  describe "要素を順に取り出すfor（意味論エラー）" $ do
    let inMain body = fmap (const ()) (tokenize ("struct P { n: i64 }\nstatic G: i64 = 0;\nfn f() -> [i64; 2] { [1, 2] }\nfn main() {\nlet a = [1, 2, 3];\nlet s: &[i64] = &a;\n" ++ body ++ "\n}") >>= parse >>= compileMain)
    it "配列の値は & を促す" $ do
      inMain "for x in a {}" `shouldBe` Left "cannot iterate over [i64; 3] by value (use & to iterate over references)"
      inMain "for x in [1, 2] {}" `shouldBe` Left "cannot iterate over [i64; 2] by value (use & to iterate over references)"
      inMain "for x in f() {}" `shouldBe` Left "cannot iterate over [i64; 2] by value (use & to iterate over references)"
    it "取り出せない型" $ do
      inMain "let p = &a; for x in &p {}" `shouldBe` Left "cannot iterate over a value of type &&[i64; 3]"
      inMain "for x in &s {}" `shouldBe` Left "cannot iterate over a value of type &&[i64]"
      inMain "for x in &a[0] {}" `shouldBe` Left "cannot iterate over a value of type &i64"
      inMain "for x in \"abc\" {}" `shouldBe` Left "cannot iterate over a value of type &str (use .chars() to iterate over characters)"
      inMain "let p = P { n: 1 }; for x in p {}" `shouldBe` Left "cannot iterate over a value of type P"
      inMain "for x in 5 {}" `shouldBe` Left "cannot iterate over a value of type integer literal"
      inMain "for x in y {}" `shouldBe` Left "undeclared variable: y"
    it "ループ変数はポインタで、for の中だけで見える" $ do
      inMain "let n = 0; for x in &a { n = n + x; }" `shouldSatisfy` isLeft
      inMain "for x in &a {} *x;" `shouldBe` Left "undeclared variable: x"
      inMain "for G in &a {}" `shouldBe` Left "cannot shadow global: G"
    it "本体の値は()" $
      inMain "for x in &a { 5 }" `shouldBe` Left "type mismatch: expected (), found integer literal"

  describe "compile + codegen + gcc（要素を順に取り出すforの結合テスト）" $ do
    it "sample/samp064-0.sl" $
      compileSourceAndRun "struct Item { price: i64, count: i64 }\n\nfn total(items: &[Item]) -> i64 {\n    let sum = 0;\n    for it in items {\n        if it.count == 0 { continue; }\n        sum = sum + it.price * it.count;\n    }\n    sum\n}\n\nfn main() -> i64 {\n    let a = [1, 2, 3];\n    for x in &a { *x = *x * 10; }\n    let n = 0;\n    for x in &a[1..] { n = n + *x; }\n    let items = [Item { price: 5, count: 2 }, Item { price: 9, count: 0 }];\n    total(&items) * 100 + n\n}\n" `shouldReturn` "1050"
    let decls = "struct P { tag: u8, v: i64 }\nstruct H { items: [i32; 3], names: &[&str] }\nstatic T: [i64; 3] = [4, 5, 6];\nstatic N: i64 = 0;\nfn id(s: &[i64]) -> &[i64] { N = N + 1; s }\nfn sum(s: &[i64]) -> i64 { let n = 0; for x in s { n = n * 10 + *x; } n }\nfn find(s: &[i64], v: i64) -> i64 { let i = 0; for x in s { if *x == v { return i; } i = i + 1; } -1 }\n"
        runMain body = compileSourceAndRun (decls ++ "fn main() -> i64 {\nlet a = [1, 2, 3];\nlet n = 0;\n" ++ body ++ "\n}")
    it "整数の幅ごとの間隔と符号" $ do
      runMain "let b = [250u8, 251, 252]; for x in &b { n = n * 1000 + *x as i64; } n" `shouldReturn` "250251252"
      runMain "let b = [-1i32, 2, -3]; for x in &b { n = n * 10 + *x as i64; } n" `shouldReturn` "-83"
      runMain "let b = [4000000000u32, 5]; for x in &b { n = n + *x as i64; } n" `shouldReturn` "4000000005"
    it "bool・&str・スライス・()の要素" $ do
      runMain "let b = [true, false, true]; for x in &b { n = n * 10 + if *x { 1 } else { 2 }; } n" `shouldReturn` "121"
      runMain "let b = [\"a\", \"\", \"bcd\"]; for x in &b { n = n * 10 + x.len() as i64; } n" `shouldReturn` "103"
      runMain "let b: [&[i64]; 2] = [&a, &a[1..]]; for x in &b { for y in *x { n = n * 10 + *y; } } n" `shouldReturn` "12323"
      runMain "let b = [(), ()]; for x in &b { n = n + 1; } n" `shouldReturn` "2"
    it "構造体と入れ子の配列の要素" $ do
      runMain "let b = [P { tag: 1, v: 20 }, P { tag: 3, v: 40 }]; for p in &b { p.v = p.v + p.tag as i64; } b[0].v * 100 + b[1].v" `shouldReturn` "2143"
      runMain "let m = [[1, 2, 3], [4, 5, 6]]; for r in &m { for x in r { n = n * 10 + *x; } n = n + r[0] * 0; } n" `shouldReturn` "123456"
    it "static・ポインタの変数・部分スライス・フィールド・関数の戻り値" $ do
      runMain "for x in &T { *x = *x + 1; } sum(&T)" `shouldReturn` "567"
      runMain "let p = &a; let q = &p; for x in p { n = n * 10 + *x; } for x in *q { n = n * 10 + *x; } n" `shouldReturn` "123123"
      runMain "for x in &a[1..] { n = n * 10 + *x; } n" `shouldReturn` "23"
      runMain "let names = [\"ab\", \"c\"]; let h = H { items: [7, 8, 9], names: &names }; for x in &h.items { n = n * 10 + *x as i64; } for s in h.names { n = n * 10 + s.len() as i64; } n" `shouldReturn` "78921"
      runMain "for x in id(&a) { n = n * 10 + *x; } n * 10 + N" `shouldReturn` "1231"
    it "空のスライスと1個の配列" $
      runMain "for x in &a[3..] { n = n + 100; } let b = [7]; for x in &b { n = n + *x; } n" `shouldReturn` "7"
    it "本体で元のスライス・ループ変数を書き換えても回数は変わらず、要素の書き換えは見える" $ do
      runMain "let s: &[i64] = &a; for x in s { s = &s[1..]; n = n * 10 + *x; } n * 10 + s.len() as i64" `shouldReturn` "1230"
      runMain "for x in &a { n = n * 10 + *x; x = &T[0]; a[2] = 9; } n" `shouldReturn` "129"
    it "break・continue・return と、範囲のfor・whileとの入れ子" $ do
      runMain "for x in &a { if *x == 2 { continue; } for i in 0..5 { if i == *x { break; } n = n * 10 + i; } } n" `shouldReturn` "12"
      runMain "while true { for x in &a { if *x == 2 { break; } n = n + 1; } if n > 3 { break; } } n * 100 + find(&a, 3) * 10 + find(&a, 8)" `shouldReturn` "419"
    it "式の途中のブロックの中のforと、式の途中からのbreak・continue" $
      runMain "let r = 1 + 2 * { for x in &a { n = n + 10 * { if *x == 1 { continue; } if *x == 3 { break; } *x }; } sum(&a) + n };\nr" `shouldReturn` "287"
    it "10万回繰り返してもスタックがずれない" $
      runMain "for i in 0..100000 { for x in &a { n = n + sum(&a[2..]) - *x; } } n" `shouldReturn` "300000"

  describe "ビット演算・シフト（tokenize・parse）" $ do
    let parseExprOf src = splitMain <$> (tokenize ("fn main() {\n" ++ src ++ "\n}") >>= parse)
        isTail src e = parseExprOf src `shouldBe` Right ([], [], e)
        a = Var "a"
        b = Var "b"
        c = Var "c"
        d = Var "d"
    it "<< >> は < > <= >= より先に読む" $
      tokenize "a<<b>>c<=d>=a|b^c&d" `shouldBe` Right [TIdent "a", TShl, TIdent "b", TShr, TIdent "c", TLe, TIdent "d", TGe, TIdent "a", TPipe, TIdent "b", TCaret, TIdent "c", TAmp, TIdent "d"]
    it "優先順位は強い順に + << & ^ | 比較" $ do
      "a | b ^ c & d << a + b" `isTail` BitOr a (BitXor b (BitAnd c (Shl d (Add a b))))
      "a + b >> c & d ^ a | b" `isTail` BitOr (BitXor (BitAnd (Shr (Add a b) c) d) a) b
      "a & b == c" `isTail` Eq (BitAnd a b) c
      "a < b | c" `isTail` Lt a (BitOr b c)
      "a as u32 << b" `isTail` Shl (Cast a (TyInt Unsigned W32)) b
    it "左結合" $ do
      "a << b >> c" `isTail` Shr (Shl a b) c
      "a & b & c" `isTail` BitAnd (BitAnd a b) c
    it "前置の & * ! と組み合わせる" $ do
      "a & *b" `isTail` BitAnd a (Deref b)
      "!a & b" `isTail` BitAnd (Not a) b
      "*a & b" `isTail` BitAnd (Deref a) b
    it "右辺が無ければエラー" $
      parseExprOf "a |" `shouldSatisfy` isLeft

  describe "ビット演算・シフト（compile・VM・codegen）" $ do
    let mainInstrs src = (\(_, _, instrs) -> init instrs) <$> (tokenize src >>= parse >>= compileMain)
    it "& | ^ は揃え直さず、<< だけ揃え直す" $ do
      mainInstrs "fn main() -> u32 { 6 & 3 }" `shouldBe` Right [Push 6, Push 3, IAnd]
      mainInstrs "fn main() -> u32 { 1 << 3u8 }" `shouldBe` Right [Push 1, Push 3, IShl W32, IZext32]
      mainInstrs "fn main() -> u8 { 1 << 3 }" `shouldBe` Right [Push 1, Push 3, IShl W8, IZext8]
      mainInstrs "fn main() -> i32 { 8 >> 1 }" `shouldBe` Right [Push 8, Push 1, ISar W32]
      mainInstrs "fn main() -> usize { 8 >> 1 }" `shouldBe` Right [Push 8, Push 1, IShr W64]
    it "整数の ! は全ビットが1の値とのXOR" $ do
      mainInstrs "fn main() -> i64 { !5 }" `shouldBe` Right [Push 5, Push (-1), IXor]
      mainInstrs "fn main() -> u32 { !5 }" `shouldBe` Right [Push 5, Push 4294967295, IXor]
      mainInstrs "fn main() -> u8 { !5 }" `shouldBe` Right [Push 5, Push 255, IXor]
    it "VM" $ do
      run [Push 6, Push 3, IOr] `shouldBe` Right 7
      run [Push (-8), Push 1, ISar W64] `shouldBe` Right (-4)
      run [Push (-1), Push 63, IShr W64] `shouldBe` Right 1
      run [Push 1, Push 31, IShl W32] `shouldBe` Right (-2147483648)
      run [Push 1, Push 32, IShl W32] `shouldBe` Left "shift amount out of range"
      run [Push 1, Push (-1), IShr W64] `shouldBe` Left "shift amount out of range"
    it "u8 のシフト量は3ビットに切り詰める" $ do
      codegenMain [] (TyInt Unsigned W8) [Push 200, Push 1, IShr W8] `shouldContain` "andl  $7, %ecx"
      codegenMain [] (TyInt Unsigned W32) [Push 200, Push 1, IShr W32] `shouldNotContain` "andl  $7, %ecx"

  describe "ビット演算・シフト（意味論エラー）" $ do
    let inMain body = fmap (const ()) (tokenize ("fn main() {\nlet t = true;\nlet x = 1;\nlet p = &x;\nlet i = 1i32;\n" ++ body ++ "\n}") >>= parse >>= compileMain)
        compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
    it "両辺は同じ整数型" $ do
      inMain "i & x;" `shouldBe` Left "type mismatch: i32 and i64"
      inMain "let y: i32 = x | 1;" `shouldBe` Left "type mismatch: expected i32, found i64"
      inMain "p & p;" `shouldBe` Left "type mismatch: expected &i64, found arithmetic expression"
      inMain "if x & 1 {}" `shouldBe` Left "type mismatch: expected bool, found arithmetic expression"
    it "bool には使えない" $ do
      inMain "t & false;" `shouldBe` Left "cannot apply & to a value of type bool (use &&)"
      inMain "if (x > 0) | t {}" `shouldBe` Left "cannot apply | to a value of type bool (use ||)"
      inMain "let u: bool = t ^ t;" `shouldBe` Left "cannot apply ^ to a value of type bool (use !=)"
      inMain "t << 1;" `shouldBe` Left "type mismatch: expected bool, found arithmetic expression"
    it "!" $ do
      inMain "!p;" `shouldBe` Left "cannot apply ! to a value of type &i64"
      inMain "if !x {}" `shouldBe` Left "type mismatch: expected bool, found i64"
      inMain "let y: i64 = !t;" `shouldBe` Left "type mismatch: expected i64, found bool"
      inMain "let y: () = !t;" `shouldBe` Left "type mismatch: expected (), found bool"
    it "シフト量" $ do
      inMain "x << t;" `shouldBe` Left "shift amount must be an integer, found bool"
      inMain "i << 32;" `shouldBe` Left "shift amount out of range for i32: 32"
      inMain "x >> 64u8;" `shouldBe` Left "shift amount out of range for i64: 64"
      inMain "x << -1;" `shouldBe` Left "shift amount out of range for i64: -1"
      inMain "1u8 << 8;" `shouldBe` Left "shift amount out of range for u8: 8"
      inMain "x << 63; i << 31i64; 1u8 << 7;" `shouldBe` Right ()
    it "定数式のシフト量" $ do
      compileSource "const N: i64 = 64;\nconst M: i64 = 1 << N;\nfn main() {}" `shouldBe` Left "shift amount out of range in constant expression: M"
      compileSource "const N: u8 = 32;\nstatic S: u32 = 1 >> N;\nfn main() {}" `shouldBe` Left "shift amount out of range in constant expression: S"
      compileSource "const N: usize = 64;\nfn main() { let a = [0; 1 << N]; }" `shouldBe` Left "shift amount out of range in constant expression: array length"

  describe "compile + codegen + gcc（ビット演算・シフトの結合テスト）" $ do
    it "sample/samp065-0.sl" $
      compileSourceAndRun "fn fnv1a(s: &[u8]) -> u32 {\n    let h = 2166136261u32;\n    for b in s { h = (h ^ *b as u32) * 16777619; }\n    h\n}\n\nfn popcount(x: u32) -> i64 {\n    let n = 0;\n    while x != 0 { n = n + (x & 1) as i64; x = x >> 1; }\n    n\n}\n\nfn main() -> i64 {\n    let s = [b'a', b'b', b'c'];\n    let h = fnv1a(&s);\n    (h >> 16) as i64 * 100 + popcount(h)\n}\n" `shouldReturn` "672715"
    let runAs ty body = compileSourceAndRun ("fn id(n: i64) -> i64 { n }\nfn main() -> " ++ ty ++ " {\n" ++ body ++ "\n}")
    it "& | ^ !" $ do
      runAs "i64" "let a = -6; let b = 11; (a & b) * 10000 + (a | b) * 100 + (a ^ b)" `shouldReturn` "99485"
      runAs "u32" "let a = 4026531840u32; a ^ 4294967295" `shouldReturn` "268435455"
      runAs "u32" "let a = 4026531840u32; !a" `shouldReturn` "268435455"
      runAs "u8" "let a = 200u8; !a | 1" `shouldReturn` "55"
      runAs "i32" "let a = 5i32; !a" `shouldReturn` "-6"
      runAs "u64" "let a = 0u64; !a" `shouldReturn` "18446744073709551615"
    it "右シフトは符号ありなら算術、符号なしなら論理" $ do
      runAs "i64" "let a = -9; a >> 1" `shouldReturn` "-5"
      runAs "i32" "let a = -2147483648i32; a >> 31" `shouldReturn` "-1"
      runAs "u32" "let a = 4294967288u32; a >> 1" `shouldReturn` "2147483644"
      runAs "u64" "let a = 0u64 - 1; a >> 63" `shouldReturn` "1"
      runAs "u8" "let a = 200u8; a >> 3" `shouldReturn` "25"
    it "左シフトはあふれたビットを捨てる" $ do
      runAs "i32" "let a = 3i32; a << 31" `shouldReturn` "-2147483648"
      runAs "u32" "let a = 3u32; a << 31" `shouldReturn` "2147483648"
      runAs "u8" "let a = 200u8; a << 1" `shouldReturn` "144"
      runAs "i64" "let a = 3; a << 0" `shouldReturn` "3"
    it "実行時の範囲外のシフト量は幅で割った余りにする" $ do
      runAs "u8" "let a = 200u8; a << id(9)" `shouldReturn` "144"
      runAs "u8" "let a = 200u8; a >> id(8)" `shouldReturn` "200"
      runAs "i32" "let a = 1i32; a << id(33)" `shouldReturn` "2"
      runAs "i64" "let a = 1; a << id(-1)" `shouldReturn` "-9223372036854775808"
      runAs "i64" "let a = 1; let n = 64u8; a << n" `shouldReturn` "1"
    it "結果をそのまま比較・除算・キャストに使える（正規形）" $ do
      runAs "bool" "let a = 1i32; (a << 31) < 0" `shouldReturn` "true"
      runAs "bool" "let a = 1u32; (a << 31) > 0" `shouldReturn` "true"
      runAs "bool" "let a = 0u32; !a == 4294967295" `shouldReturn` "true"
      runAs "i64" "let a = 255u8; (a << 4) as i64 + (!a) as i64 + (a / (a >> 7)) as i64" `shouldReturn` "495"
    it "const・static・配列の長さ" $
      compileSourceAndRun "const F: u32 = 1 << 4 | 1;\nconst G: u8 = !F as u8;\nstatic S: [i64; 1 << 2] = [6 & 3, 6 | 3, 6 ^ 3, -8 >> 1];\nfn main() -> i64 { F as i64 * 1000 + (G as i64) + S[0] + S[1] + S[2] + S[3] + S.len() as i64 }" `shouldReturn` "17252"
    it "副作用のある両辺を左から順に1回ずつ評価する" $
      compileSourceAndRun "static L: i64 = 0;\nfn e(x: i64) -> i64 { L = L * 10 + x; x }\nfn main() -> i64 { let r = e(1) << e(2) | e(3) & e(4); L * 10 + r }" `shouldReturn` "12344"

  describe "論理演算 && ||（tokenize・parse）" $ do
    let parseExprOf src = splitMain <$> (tokenize ("fn main() {\n" ++ src ++ "\n}") >>= parse)
        isTail src e = parseExprOf src `shouldBe` Right ([], [], e)
        a = Var "a"
        b = Var "b"
        c = Var "c"
    it "字句" $
      tokenize "a&&b||c&d|e" `shouldBe` Right [TIdent "a", TAndAnd, TIdent "b", TOrOr, TIdent "c", TAmp, TIdent "d", TPipe, TIdent "e"]
    it "優先順位は || が最も弱く、次が &&、その次が比較" $ do
      "a || b && c" `isTail` Or a (And b c)
      "a && b || c" `isTail` Or (And a b) c
      "a == b && c < a | b" `isTail` And (Eq a b) (Lt c (BitOr a b))
      "!a && b" `isTail` And (Not a) b
    it "左結合" $ do
      "a && b && c" `isTail` And (And a b) c
      "a || b || c" `isTail` Or (Or a b) c
    it "前置の & と区別する" $ do
      "a & &b" `isTail` BitAnd a (AddrOf b)
      "a && &b == c" `isTail` And a (Eq (AddrOf b) c)
      "a && *b" `isTail` And a (Deref b)
    it "ポインタの型の && は & 2つとして読む" $ do
      let paramTypes src = (\p -> [map snd params | FnDecl _ _ params _ _ <- progFns p]) <$> (tokenize src >>= parse)
          i64 = TyInt Signed W64
      paramTypes "fn f(a: &&i64, b: &&&i64, c: &&[i64], d: &&str) {}"
        `shouldBe` Right [[TPtr (TPtr i64), TPtr (TPtr (TPtr i64)), TPtr (TSlice i64), TPtr TStr]]
    it "条件式の括弧の外に構造体リテラルは書けない" $
      parseExprOf "if a && P { n: 1 } {}" `shouldBe` Left "struct literal is not allowed in condition (surround it with parentheses)"
    it "右辺が無ければエラー" $
      parseExprOf "a &&" `shouldSatisfy` isLeft

  describe "論理演算 && ||（compile・VM）" $ do
    let mainInstrs src = (\(_, _, instrs) -> instrs) <$> (tokenize src >>= parse >>= compileMain)
    it "if と同じ命令列になる" $ do
      mainInstrs "fn main() -> bool { true && false }" `shouldBe` mainInstrs "fn main() -> bool { if true { false } else { false } }"
      mainInstrs "fn main() -> bool { false || true }" `shouldBe` mainInstrs "fn main() -> bool { if false { true } else { true } }"
      mainInstrs "fn main() -> bool { false || true }"
        `shouldBe` Right [Push 0, JmpIfZero ".Lif_next2", Push 1, Jmp ".Lif_end1", Label ".Lif_next2", Push 1, Label ".Lif_end1", Label ".Lfn_end0"]
    it "VMは前方へのジャンプを扱う" $ do
      run [Push 0, JmpIfZero "a", Push 1, Jmp "b", Label "a", Push 2, Label "b"] `shouldBe` Right 2
      run [Push 1, JmpIfZero "a", Push 1, Jmp "b", Label "a", Push 2, Label "b"] `shouldBe` Right 1
      run [Label "a", Jmp "a"] `shouldBe` Left "jump target not found: a"

  describe "論理演算 && ||（意味論エラー）" $ do
    let inMain body = fmap (const ()) (tokenize ("fn main() {\nlet t = true;\nlet x = 1;\n" ++ body ++ "\n}") >>= parse >>= compileMain)
    it "両辺は bool" $ do
      inMain "1 && t;" `shouldBe` Left "type mismatch: expected bool, found integer literal"
      inMain "t && 1;" `shouldBe` Left "type mismatch: expected bool, found integer literal"
      inMain "x || t;" `shouldBe` Left "type mismatch: expected bool, found i64"
      inMain "if t || x {}" `shouldBe` Left "type mismatch: expected bool, found i64"
      inMain "t & &t;" `shouldSatisfy` isLeft
    it "結果は bool" $ do
      inMain "let n: i64 = t && t;" `shouldBe` Left "type mismatch: expected i64, found bool"
      inMain "let n = t || t; n + 1;" `shouldSatisfy` isLeft
    it "定数式でも評価しない右辺の型を検査する" $
      fmap (const ()) (tokenize "const B: bool = false && 1;\nfn main() {}" >>= parse >>= compileMain)
        `shouldBe` Left "type mismatch: expected bool, found integer literal"
    it "定数式で右辺を評価するときのゼロ除算" $
      fmap (const ()) (tokenize "const N: i64 = 0;\nconst B: bool = N == 0 && 10 / N > 1;\nfn main() {}" >>= parse >>= compileMain)
        `shouldBe` Left "division by zero in constant expression: B"

  describe "compile + codegen + gcc（論理演算 && || の結合テスト）" $ do
    it "sample/samp066-0.sl" $
      compileSourceAndRun "fn count_until_zero(a: &[i64]) -> usize {\n    let i: usize = 0;\n    while i < a.len() && a[i] != 0 { i = i + 1; }\n    i\n}\n\nfn is_word(c: u8) -> bool {\n    c >= b'a' && c <= b'z' || c >= b'A' && c <= b'Z' || c == b'_'\n}\n\nfn main() -> i64 {\n    let a = [3, 1, 0, 4];\n    let b = [5, 6, 7];\n    let s = [b'x', b'1', b'_', b'Q'];\n    let n = 0;\n    for c in &s { if is_word(*c) { n = n + 1; } }\n    (count_until_zero(&a) * 10 + count_until_zero(&b)) as i64 * 10 + n\n}\n" `shouldReturn` "233"
    let decls = "static L: i64 = 0;\nfn e(n: i64, r: bool) -> bool { L = L * 10 + n; r }\nfn b(x: bool) -> i64 { if x { 1 } else { 0 } }\nfn at(a: &[i64], i: usize) -> bool { i < a.len() && a[i] > 0 }\nfn div(a: i64, b: i64) -> bool { b == 0 || a / b > 2 }\n"
        runMain body = compileSourceAndRun (decls ++ "fn main() -> i64 {\nlet a = [1, 0, 3];\nlet t = true;\nlet f = false;\n" ++ body ++ "\n}")
    it "真理値表" $ do
      runMain "b(f && f) * 1000 + b(f && t) * 100 + b(t && f) * 10 + b(t && t)" `shouldReturn` "1"
      runMain "b(f || f) * 1000 + b(f || t) * 100 + b(t || f) * 10 + b(t || t)" `shouldReturn` "111"
    it "左辺で決まれば右辺を評価しない" $ do
      runMain "e(1, false) && e(2, true); e(3, true) && e(4, true); e(5, true) || e(6, true); e(7, false) || e(8, true); L" `shouldReturn` "134578"
      runMain "let r = e(1, true) || e(2, true) && e(3, true); let s = (e(4, false) && e(5, true)) || !e(6, false); L * 100 + b(r) * 10 + b(s)" `shouldReturn` "14611"
    it "範囲外の添字・ゼロ除算を避ける" $
      runMain "b(at(&a, 0)) * 10000 + b(at(&a, 1)) * 1000 + b(at(&a, 3)) * 100 + b(div(5, 0)) * 10 + b(div(5, 2))" `shouldReturn` "10010"
    it "if・while の条件、let、式の途中" $
      runMain "let i = 0; let n = 0; while i < 10 && !(i > 3 && i * i > 30) { i = i + 1; if i == 2 || i == 4 { n = n + 1; } } let r: bool = i == 6 && n == 2; i * 100 + n * 10 + 1 * b(r)" `shouldReturn` "621"
    it "右辺のブロックからの break・continue・return" $ do
      runMain "let n = 0; let s = 0; while true { n = n + 1; let x = 1 + 2 * b(n > 3 && { if n == 4 { continue; } break; true }); s = s + x; } n * 10 + s" `shouldReturn` "53"
      compileSourceAndRun "fn g(c: bool) -> i64 { 1 + if c || { return 7; false } { 1 } else { 2 } }\nfn main() -> i64 { g(true) * 10 + g(false) }" `shouldReturn` "27"
    it "繰り返してもスタックがずれない" $
      runMain "let n = 0; for i in 0..100000 { n = n + 1 * b(at(&a, 0) && (at(&a, 1) || e(0, i >= 0))); } n" `shouldReturn` "100000"
    it "const・static・配列の長さ" $
      compileSourceAndRun "const N: i64 = 0;\nconst B: bool = N != 0 && 10 / N > 1;\nstatic S: [bool; 3] = [B || true, N == 0 && !B, N == 1 || B];\nconst C: bool = (N == 0 || 1 / N == 1) == (true && true);\nfn b(x: bool) -> i64 { if x { 1 } else { 0 } }\nfn main() -> i64 { b(B) * 10000 + b(S[0]) * 1000 + b(S[1]) * 100 + b(S[2]) * 10 + b(C) }" `shouldReturn` "1101"
    it "ポインタへのポインタの型" $
      compileSourceAndRun "fn f(p: &&i64) -> i64 { **p }\nfn main() -> i64 { let x = 5; let p = &x; let pp: &&i64 = &p; let r: &&&i64 = &pp; if f(pp) == 5 && ***r == 5 { f(&p) } else { 0 } }" `shouldReturn` "5"

  describe "整数リテラルの範囲（意味論エラー）" $ do
    let check body = fmap (const ()) (tokenize body >>= parse >>= compileMain)
        inMain body = check ("fn main() {\n" ++ body ++ "\n}")
        outOf ty v = Left ("literal out of range for " ++ ty ++ ": " ++ v)
        ranges =
          [ ("i32", "-2147483648", "2147483647", "-2147483649", "2147483648"),
            ("i64", "-9223372036854775808", "9223372036854775807", "-9223372036854775809", "9223372036854775808"),
            ("u8", "0", "255", "", "256"),
            ("u32", "0", "4294967295", "", "4294967296"),
            ("u64", "0", "18446744073709551615", "", "18446744073709551616"),
            ("usize", "0", "18446744073709551615", "", "18446744073709551616")
          ]
    it "各整数型の最小値・最大値は書け、その外側はエラー" $
      mapM_
        ( \(ty, lo, hi, below, above) -> do
            let annotated v = inMain ("let x: " ++ ty ++ " = " ++ v ++ ";")
                suffixed v = inMain (v ++ ty ++ ";")
            mapM_ (\v -> (annotated v, suffixed v) `shouldBe` (Right (), Right ())) [lo, hi]
            mapM_ (\v -> (annotated v, suffixed v) `shouldBe` (outOf ty v, outOf ty v)) [v | v <- [below, above], v /= ""]
        )
        ranges
    it "- は値に含めて検査する" $ do
      inMain "let x: i32 = -(2147483648);" `shouldBe` Right ()
      inMain "let x: i32 = 0 - 2147483648;" `shouldBe` outOf "i32" "2147483648"
      inMain "let x: u32 = -1;" `shouldBe` Left "cannot apply unary minus to unsigned type u32"
      inMain "let x: i32 = -1i64;" `shouldBe` Left "type mismatch: expected i32, found i64"
    it "型の決まらないリテラルは i64" $ do
      inMain "let x = 5000000000;" `shouldBe` Right ()
      inMain "let x = 9223372036854775808;" `shouldBe` outOf "i64" "9223372036854775808"
      inMain "let x = 4294967295 as i32;" `shouldBe` Right ()
      inMain "let x = 100000000000000000000000000000000000000000;" `shouldBe` outOf "i64" "100000000000000000000000000000000000000000"
    it "式の中のいろいろな位置" $ do
      inMain "let x = -1i32; x & 4294967295 == x;" `shouldBe` outOf "i32" "4294967295"
      inMain "5000000000u32 == 705032704;" `shouldBe` outOf "u32" "5000000000"
      inMain "let a: [i32; 2] = [1, 2147483648];" `shouldBe` outOf "i32" "2147483648"
      inMain "for i in 0..2147483648i32 {}" `shouldBe` outOf "i32" "2147483648"
      inMain "1 << 18446744073709551616;" `shouldBe` outOf "i64" "18446744073709551616"
      check "fn f(x: u32) {}\nfn main() { f(4294967296); }" `shouldBe` outOf "u32" "4294967296"
      check "fn main() -> i32 { 2147483648 }" `shouldBe` outOf "i32" "2147483648"
      check "const C: i32 = 2147483648;\nfn main() {}" `shouldBe` outOf "i32" "2147483648"
      check "static S: [u32; 2] = [1, 4294967296];\nfn main() {}" `shouldBe` outOf "u32" "4294967296"
    it "添字・配列の長さ・部分スライスの端" $ do
      inMain "let a = [1]; a[18446744073709551616];" `shouldBe` outOf "usize" "18446744073709551616"
      inMain "let a = [1]; a[18446744073709551615];" `shouldBe` Left "index out of bounds: the length is 1 but the index is 18446744073709551615"
      inMain "let a = [0; 18446744073709551617];" `shouldBe` outOf "usize" "18446744073709551617"
      inMain "let a = [1]; &a[0..18446744073709551616];" `shouldBe` outOf "usize" "18446744073709551616"
    it "計算結果のあふれは検査しない" $
      check "const C: i32 = 2147483647 + 1;\nfn main() -> i32 { C + 2147483647 }" `shouldBe` Right ()

  describe "compile + codegen + gcc（整数リテラルの範囲の結合テスト）" $ do
    it "sample/samp067-0.sl" $
      compileSourceAndRun "fn main() -> i64 {\n    let a = -2147483648i32;\n    let b: i32 = 2147483647;\n    let c: u32 = 4294967295;\n    let d = -9223372036854775808;\n    let e = 9223372036854775807;\n    let f: u64 = 18446744073709551615;\n    let n = 0;\n    if a + b == -1 { n = n + 1; }\n    if c + 1 == 0 { n = n + 10; }\n    if d + e == -1 { n = n + 100; }\n    if f as i64 == -1 { n = n + 1000; }\n    n + a as i64 + c as i64\n}\n" `shouldReturn` "2147484758"
    it "負のマスクとの比較" $
      compileSourceAndRun "fn main() -> bool { let x = -1i32; x & -1 == x && x & -2147483648 == -2147483648 }" `shouldReturn` "true"
    it "キャストで意図して切り詰める" $
      compileSourceAndRun "fn main() -> i32 { 5000000000i64 as i32 }" `shouldReturn` "705032704"

  describe "16進・2進・8進のリテラルと桁区切り（tokenize）" $ do
    let ints src vs = tokenize src `shouldBe` Right (map TInt vs)
        u8 = TyInt Unsigned W8
        i32 = TyInt Signed W32
    it "基数の接頭辞" $ do
      ints "0xff 0xFF 0xaB09 0x0" [255, 255, 43785, 0]
      ints "0b1010 0b0 0o17 0o777" [10, 0, 15, 511]
      ints "007 010 0" [7, 10, 0]
      ints "0x1f32 0xb1 0xe" [7986, 177, 14]
      ints "0x1_0000_0000_0000_0000" [18446744073709551616]
    it "桁区切り" $
      ints "1_000 1_ 1__0 0x_ff 0b_1 0b1000_0101 0_1" [1000, 1, 10, 255, 1, 133, 1]
    it "型サフィックス" $ do
      tokenize "0xffu8 0b11u8 1_000i32 1_000_i32 0xb1i32"
        `shouldBe` Right [TIntSuffixed 255 u8, TIntSuffixed 3 u8, TIntSuffixed 1000 i32, TIntSuffixed 1000 i32, TIntSuffixed 177 i32]
      tokenize "0o17usize 0xffu64" `shouldBe` Right [TIntSuffixed 15 TUsize, TIntSuffixed 255 (TyInt Unsigned W64)]
    it "直後に記号が続く" $
      tokenize "0x1..0xf+0b1;0xf.x" `shouldBe` Right [TInt 1, TDotDot, TInt 15, TPlus, TInt 1, TSemicolon, TInt 15, TDot, TIdent "x"]
    it "'_' と 'b' で始まるものはリテラルではない" $ do
      tokenize "b1 x0ff" `shouldBe` Right [TIdent "b1", TIdent "x0ff"]
      tokenize "b'0'" `shouldBe` Right [TIntSuffixed 48 u8]
      tokenize "_1" `shouldSatisfy` isLeft
    it "数字が無い" $ do
      tokenize "0x" `shouldBe` Left "no digits in integer literal: 0x"
      tokenize "0b_" `shouldBe` Left "no digits in integer literal: 0b_"
      tokenize "0xu8" `shouldBe` Left "no digits in integer literal: 0x"
    it "基数に無い数字" $ do
      tokenize "0b12" `shouldBe` Left "invalid digit in binary literal: 2"
      tokenize "0o178" `shouldBe` Left "invalid digit in octal literal: 8"
    it "正しくないサフィックス" $ do
      tokenize "0xfg" `shouldBe` Left "invalid suffix for integer literal: g"
      tokenize "0Xff" `shouldBe` Left "invalid suffix for integer literal: Xff"
      tokenize "0b1e3" `shouldBe` Left "invalid suffix for integer literal: e3"
      tokenize "1_000x" `shouldBe` Left "invalid suffix for integer literal: x"

  describe "16進・2進・8進のリテラルと桁区切り（意味論エラー）" $ do
    let inMain body = fmap (const ()) (tokenize ("fn main() {\n" ++ body ++ "\n}") >>= parse >>= compileMain)
    it "範囲の検査は10進と同じ" $ do
      inMain "let x: i32 = 0xffff_ffff;" `shouldBe` Left "literal out of range for i32: 4294967295"
      inMain "0x1ffu8;" `shouldBe` Left "literal out of range for u8: 511"
      inMain "let x: i32 = -0x8000_0000; let y: u32 = 0xffff_ffff; let z = 0xffff_ffffu32 as i32;" `shouldBe` Right ()

  describe "compile + codegen + gcc（16進・2進・8進のリテラルの結合テスト）" $ do
    it "sample/samp068-0.sl" $
      compileSourceAndRun "const FNV_OFFSET: u32 = 0x811c_9dc5;\nconst FLAGS: u8 = 0b1000_0101;\n\nfn byte(x: u32, i: u32) -> u32 { x >> i * 8 & 0xff }\n\nfn main() -> i64 {\n    let sum = byte(FNV_OFFSET, 0) + byte(FNV_OFFSET, 3);\n    let n = if FLAGS & 0b100 != 0 { 1_000 } else { 0 };\n    n + sum as i64 + 0o17\n}\n" `shouldReturn` "1341"
    it "const・static・配列の長さ・添字・for の範囲" $
      compileSourceAndRun "const M: u64 = 0xffff_ffff_ffff_ffff;\nstatic S: [u8; 0b11] = [0x0f, 0xF0, 0o10];\nfn main() -> i64 {\nlet n = 0;\nfor i in 0x0..0x3usize { n = n * 1_000 + S[i] as i64; }\nif M == !0 && S[0b10] == 8 { n } else { 0 }\n}" `shouldReturn` "15240008"

  describe "剰余（構文解析）" $ do
    let expr src = tokenize ("fn main() -> i64 { " ++ src ++ " }") >>= parse
        same a b = expr a `shouldBe` expr b
    it "% のトークン" $
      tokenize "a%b" `shouldBe` Right [TIdent "a", TPercent, TIdent "b"]
    it "* / と同じ優先順位で左結合" $ do
      same "2 + 7 % 4 * 3" "2 + ((7 % 4) * 3)"
      same "20 / 3 % 4" "(20 / 3) % 4"
      same "20 % 7 % 4" "(20 % 7) % 4"
      same "a % b == 0" "(a % b) == 0"
      expr "20 / 3 % 4" `shouldNotBe` expr "20 / (3 % 4)"
    it "単項の - と as は % より強い" $ do
      same "-7 % 3" "(-7) % 3"
      same "a % b as i64" "a % (b as i64)"

  describe "剰余（compile・codegen・VM）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    let mainInstrs ty body = fmap (\(_, _, is) -> init is) (compileSource ("fn main() -> " ++ ty ++ " { " ++ body ++ " }"))
    it "型ごとの命令" $
      mapM_
        (\(ty, instr) -> mainInstrs ty "7 % 2" `shouldBe` Right [Push 7, Push 2, instr])
        [("i64", IRem W64), ("i32", IRem W32), ("u64", IRemU W64), ("usize", IRemU W64), ("u32", IRemU W32), ("u8", IRemU W32)]
    it "剰余のレジスタを積み、ゼロ除算を検査する" $ do
      let asm sg w instr = codegenMain [] (TyInt sg w) [instr]
      asm Signed W32 (IRem W32) `shouldContain` "movslq %edx, %rax"
      asm Signed W64 (IRem W64) `shouldContain` "pushq %rdx"
      asm Unsigned W32 (IRemU W32) `shouldContain` "pushq %rdx"
      mapM_ (\i -> asm Signed W64 i `shouldContain` "je    .Ldiv_zero_error") [IRem W64, IRem W32, IRemU W64, IRemU W32]
    it "VM: 符号は被除数に合わせる" $ do
      run [Push (-7), Push 3, IRem W64] `shouldBe` Right (-1)
      run [Push 7, Push (-3), IRem W32] `shouldBe` Right 1
    it "VM: 最小値 % -1 は 0" $ do
      run [Push minBound, Push (-1), IRem W64] `shouldBe` Right 0
      run [Push (-2147483648), Push (-1), IRem W32] `shouldBe` Right 0
    it "VM: 符号なし" $ do
      run [Push (-1), Push 10, IRemU W64] `shouldBe` Right 5
      run [Push 4294967295, Push 10, IRemU W32] `shouldBe` Right 5
    it "VM: ゼロ除算" $
      mapM_ (\i -> run [Push 1, Push 0, i] `shouldBe` Left "division by zero") [IRem W64, IRem W32, IRemU W64, IRemU W32]

  describe "剰余（意味論エラー）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
    it "型の不一致" $ do
      compileSource "fn main() { let a = 1i32 % 2i64; }" `shouldBe` Left "type mismatch: i32 and i64"
      compileSource "fn main() { let b: bool = 5 % 2; }" `shouldBe` Left "type mismatch: expected bool, found arithmetic expression"
    it "定数式のゼロ除算" $
      compileSource "const N: i64 = 1 % 0;\nfn main() {}" `shouldBe` Left "division by zero in constant expression: N"

  describe "compile + codegen + gcc（剰余の結合テスト）" $ do
    let runAs ty body = compileSourceAndRun ("fn id(n: i64) -> i64 { n }\nfn main() -> " ++ ty ++ " {\n" ++ body ++ "\n}")
    it "sample/samp069-0.sl" $
      compileSourceAndRun "fn gcd(a: i64, b: i64) -> i64 { if b == 0 { a } else { gcd(b, a % b) } }\n\nfn digit_sum(n: u32) -> u32 {\n    let s = 0u32;\n    while n != 0 { s = s + n % 10; n = n / 10; }\n    s\n}\n\nfn main() -> i64 {\n    let evens = 0;\n    for i in 0..10 { if i % 2 == 0 { evens = evens + 1; } }\n    gcd(1071, 462) * 1000 + digit_sum(4_294_967_295) as i64 * 10 + evens\n}\n" `shouldReturn` "21575"
    it "符号の組み合わせ" $ do
      runAs "i64" "id(-7) % id(3)" `shouldReturn` "-1"
      runAs "i64" "id(7) % id(-3)" `shouldReturn` "1"
      runAs "i32" "id(-7) as i32 % id(-3) as i32" `shouldReturn` "-1"
    it "最小値 % -1 は 0" $ do
      runAs "i64" "let a = -9223372036854775808; a % id(-1)" `shouldReturn` "0"
      runAs "i32" "let a = -2147483648i32; a % id(-1) as i32" `shouldReturn` "0"
    it "符号なし" $ do
      runAs "u64" "let a = 18446744073709551615u64; a % 10" `shouldReturn` "5"
      runAs "usize" "let a = 17usize; a % 5" `shouldReturn` "2"
      runAs "u32" "let a = 4294967295u32; a % 4294967290" `shouldReturn` "5"
      runAs "u8" "let a = 255u8; a % 16" `shouldReturn` "15"
    it "32bit の負の剰余をそのまま比較・キャストに使える" $
      runAs "bool" "let a = -7i32; a % 4 == -3 && (a % 4) as i64 == -3" `shouldReturn` "true"
    it "両辺は1回ずつ、左から評価する" $
      compileSourceAndRun "fn f(p: &i64, k: i64, r: i64) -> i64 { *p = *p * 10 + k; r }\nfn main() -> i64 { let n = 0; let r = f(&n, 1, 17) % f(&n, 2, 5); n * 10 + r }" `shouldReturn` "122"
    it "const・static・配列の長さ" $
      compileSourceAndRun "const N: i64 = -17 % 5;\nstatic S: [u8; 13 % 5] = [250 % 7, 1, 2];\nfn main() -> i64 { N * 100 - S[0] as i64 * 10 - S.len() as i64 }" `shouldReturn` "-253"
    it "0 での剰余は実行時エラー" $
      mapM_
        ( \ty -> do
            (code, out) <- compileSourceAndRunExit ("fn main() -> " ++ ty ++ " {\nlet z: " ++ ty ++ " = 0;\n7 % z\n}")
            out `shouldBe` "division by zero"
            code `shouldBe` ExitFailure 1
        )
        ["i64", "i32", "u64", "u32", "u8"]

  describe "文字列・スライスの比較（compile・codegen）" $ do
    let compileMainInstrs src = (\(_, _, is) -> is) <$> (tokenize src >>= parse >>= compileMain)
        strs = [PushStr [97], Push 1, PushStr [98, 99], Push 2]
        strCompare op = compileMainInstrs ("fn main() -> bool { \"a\" " ++ op ++ " \"bc\" }")
    it "&strの ==・!= はISliceEq 1" $ do
      strCompare "==" `shouldBe` Right (strs ++ [ISliceEq 1, Push 1, ICmpEq, Label ".Lfn_end0"])
      strCompare "!=" `shouldBe` Right (strs ++ [ISliceEq 1, Push 1, ICmpNe, Label ".Lfn_end0"])
    it "&strの大小比較はIStrCmpの結果と0の比較" $
      mapM_
        (\(op, instr) -> strCompare op `shouldBe` Right (strs ++ [IStrCmp, Push 0, instr, Label ".Lfn_end0"]))
        [("<", ICmpLt), ("<=", ICmpLe), (">", ICmpGt), (">=", ICmpGe)]
    it "スライスの比較は要素の大きさを渡し、配列へのポインタは長さを積んで変換する" $ do
      let instrs body = filter (`elem` [ISliceEq 4, ISliceEq 24, Push 3]) <$> compileMainInstrs ("fn f(s: &[i32; 3], t: &[i32]) -> bool { s == t }\nfn main() -> bool { " ++ body ++ " }")
      instrs "let t: &[[i64; 3]] = &[[1, 2, 3]][..]; true" `shouldBe` Left "cannot take address of a temporary value"
      instrs "let a = [[7, 8, 9]]; let t: &[[i64; 3]] = &a; t == t" `shouldBe` Right [ISliceEq 24]
      instrs "let a = [7i32, 8, 9]; let t: &[i32] = &a; t == &a" `shouldBe` Right [Push 3, Push 3, ISliceEq 4]
    it "repe cmpsb の前にフラグを「等しい」にする（長さ0のため）" $ do
      codegenMain [] TBool [Push 0, Push 0, Push 0, Push 0, ISliceEq 8] `shouldContain` "    cmpq  %rax, %rax\n    repe cmpsb\n1:\n    sete  %al\n"
      codegenMain [] TBool [Push 0, Push 0, Push 0, Push 0, IStrCmp] `shouldContain` "    cmpq  %rcx, %rcx\n    repe cmpsb\n    jne   1f\n    cmpq  %rdx, %rax\n1:\n"

  describe "文字列・スライスの比較（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        decls = "struct P { x: i64 }\nstatic PS: [P; 1] = [P { x: 1 }];\nstatic NS: [&str; 2] = [\"a\", \"b\"];\nstatic A: [i64; 2] = [1, 2];\n"
        inMain body = compileSource (decls ++ "fn main() {\nlet s: &[i64] = &A;\n" ++ body ++ "\n}")
    it "スライスの大小比較" $ do
      inMain "s < s;" `shouldBe` Left "slices can only be compared with == and !="
      inMain "s >= &A;" `shouldBe` Left "slices can only be compared with == and !="
    it "&str・スライス・構造体を要素に持つ配列・スライス" $ do
      inMain "NS == NS;" `shouldBe` Left "cannot compare [&str; 2] (elements of type &str cannot be compared)"
      inMain "let t: &[&str] = &NS; t == t;" `shouldBe` Left "cannot compare &[&str] (elements of type &str cannot be compared)"
      inMain "let a = [s]; let t: &[&[i64]] = &a; t != t;" `shouldBe` Left "cannot compare &[&[i64]] (elements of type &[i64] cannot be compared)"
      inMain "let a = [[\"a\"]]; let t: &[[&str; 1]] = &a; t == t;" `shouldBe` Left "cannot compare &[[&str; 1]] (elements of type &str cannot be compared)"
      inMain "let t: &[P] = &PS; t == t;" `shouldBe` Left "cannot compare structs"
      inMain "let t: &[P] = &PS; t == &PS;" `shouldBe` Left "cannot compare structs"
    it "型の不一致" $ do
      inMain "s == \"a\".as_bytes();" `shouldBe` Left "type mismatch: &[i64] and &[u8]"
      inMain "s == b\"ab\";" `shouldBe` Left "type mismatch: &[i64] and &[u8; 2]"
      inMain "s == A;" `shouldBe` Left "type mismatch: &[i64] and [i64; 2]"
      inMain "s == [1, 2];" `shouldBe` Left "type mismatch: &[i64] and [i64; 2]"
      inMain "\"a\" == \"a\".as_bytes();" `shouldBe` Left "type mismatch: &str and &[u8]"
      inMain "\"a\" == 'a';" `shouldBe` Left "type mismatch: &str and char"
      inMain "for x in &NS { x == \"a\"; }" `shouldBe` Left "type mismatch: &&str and &str"
      inMain "let n: i64 = \"a\" == \"a\";" `shouldBe` Left "type mismatch: expected i64, found bool"
    it "定数式には書けない" $ do
      compileSource "const B: bool = \"a\" == \"b\";\nfn main() {}" `shouldBe` Left "initializer of B is not a constant expression"
      compileSource "static B: bool = \"a\" < \"b\";\nfn main() {}" `shouldBe` Left "initializer of B is not a constant expression"

  describe "compile + codegen + gcc（文字列・スライスの比較の結合テスト）" $ do
    let decls =
          "struct T { k: u8, name: &str, v: &[i64] }\nstatic LOG: i64 = 0;\nstatic S: &str = \"abc\";\nstatic A: [i64; 3] = [1, 2, 3];\nstatic V: &[i64] = &A;\n"
            ++ "fn str(n: i64, s: &str) -> &str { LOG = LOG * 10 + n; s }\n"
            ++ "fn eq(a: &[i64], b: &[i64]) -> bool { a == b }\n"
            ++ "fn bit(b: bool, n: i64) -> i64 { if b { n } else { 0 } }\n"
            ++ "fn ops(a: &str, b: &str) -> i64 { bit(a == b, 1) + bit(a != b, 2) + bit(a < b, 4) + bit(a <= b, 8) + bit(a > b, 16) + bit(a >= b, 32) }\n"
        runAs ty body = compileSourceAndRun (decls ++ "fn main() -> " ++ ty ++ " {\n" ++ body ++ "\n}")
        -- 式の値がすべて true であること
        allTrue exprs = mapM_ (\e -> ((,) e <$> runAs "bool" e) `shouldReturn` (e, "true")) exprs
    it "sample/samp077-0.sl" $
      (readFile "sample/samp077-0.sl" >>= compileSourceAndRun) `shouldReturn` "2"
    it "&strの6つの演算子（すべての組をコードポイントの辞書式順序と比べる）" $ do
      let words' = ["", "a", "b", "ab", "abc", "abd", "xbc", "Z", "\DEL", "é", "あ", "あい", "あう", "ん", "ア", "\x1F468", "\0", "a\0"]
          lit w = "\"" ++ concatMap (\c -> "\\u{" ++ showHex (fromEnum c) "" ++ "}") w ++ "\""
          -- UTF-8 のバイト列の順序は、コードポイントの列の順序と同じ
          ops a b = sum [n | (True, n) <- [(a == b, 1), (a /= b, 2), (a < b, 4), (a <= b, 8), (a > b, 16), (a >= b, 32)]] :: Int
          expected = foldl (\h (a, b) -> h * 31 + ops a b) 7 [(a, b) | a <- words', b <- words']
      runAs "i64" ("let ws = [" ++ concatMap (\w -> lit w ++ ", ") (init words') ++ lit (last words') ++ "];\nlet h = 7;\nfor a in &ws { for b in &ws { h = h * 31 + ops(*a, *b); } }\nh")
        `shouldReturn` show expected
    it "アドレスでなく中身と長さを比べる" $
      allTrue
        [ "let s = \"abcabc\"; &s[..3] == &s[3..]",
          "let s = \"abcabc\"; &s[..3] == S && S == &s[3..]",
          "let s = \"abc\"; &s[..2] != s && &s[..2] < s && &s[..0] == \"\" && &s[3..] == &s[..0]",
          "let s = \"abxaby\"; &s[..3] != &s[3..] && &s[..3] < &s[3..]"
        ]
    it "被演算子の場所（変数・static・要素・フィールド・戻り値・ブロック・if）" $
      allTrue
        [ "let t = T { k: 1, name: \"abc\", v: V }; t.name == S && T { k: 1, name: \"abc\", v: V }.name == t.name && t.v == V",
          "let ns = [\"x\", \"abc\"]; ns[1] == S && ns[0] != S && [\"x\", \"abc\"][1] == S",
          "let p = &S; *p == \"abc\" && \"abc\" == *p",
          "S == { let t = \"abc\"; t } && S == (if LOG == 0 { \"abc\" } else { \"x\" })",
          "let b = S == \"abc\"; b",
          "S.as_bytes() == b\"abc\" && b\"abc\" == S.as_bytes() && S.as_bytes() != b\"abcd\" && S.as_bytes() != b\"abd\""
        ]
    it "スライスの要素の型" $
      allTrue
        [ "let a = [1u8, 2]; let b = [1u8, 3]; let s: &[u8] = &a; s != &b && { b[1] = 2; s == &b }",
          "let a = [-1i32, 2]; let b = [-1i32, 2, 3]; let s: &[i32] = &a; s != &b && s == &b[..2]",
          "let a = [true, false]; let b = [true, true]; let s: &[bool] = &a; s != &b && &a[..1] == &b[1..]",
          "let a = ['あ', 'い']; let b = ['い', 'あ']; let s: &[char] = &a; s != &b && &a[1..] == &b[..1]",
          "let x = 1; let y = 1; let a = [&x, &y]; let b = [&x, &x]; &a[..1] == &b[1..] && &a[1..] != &b[1..]",
          "let a = [[1, 2], [3, 4]]; let b = [[0, 0], [1, 2], [3, 4]]; let s: &[[i64; 2]] = &a; s == &b[1..] && s != &b[..2]",
          "let a = [(), ()]; let b = [()]; let s: &[()] = &a; s != &b && &s[1..] == &b"
        ]
    it "スライスの長さと位置" $
      allTrue
        [ "let b = [1, 2, 3]; eq(&A, &b) && V == &b && &b == V",
          "let b = [1, 2, 4]; !eq(&A, &b) && { b[2] = 3; b[0] = 0; V != &b }",
          "let b = [9, 2, 9]; &V[1..2] == &b[1..2] && &V[1..1] == &b[3..] && &V[..0] != &b",
          "let b = [1, 2, 3, 0]; V != &b && V == &b[..3]"
        ]
    it "配列へのポインタどうしと&&strどうしはアドレスの比較のまま" $
      allTrue
        [ "let a = [1, 2]; let b = [1, 2]; &a != &b && &a == &a && *&a == *&b && &a[..] == &b && { let s: &[i64] = &a; s == &b }",
          "let s = \"a\"; let t = \"a\"; &s != &t && *&s == *&t"
        ]
    it "左辺から1回ずつ評価する" $
      runAs "i64" "str(1, \"a\") == str(2, \"b\"); str(3, \"a\") < str(4, \"a\"); LOG" `shouldReturn` "1234"
    it "条件・論理演算・実引数（操作スタックに値がある状態）" $ do
      runAs "i64" "let s = \"aaab\"; let n = 0; while &s[..1] == \"a\" { s = &s[1..]; n = n + 1; } n * 10 + bit(s == \"b\", 1)" `shouldReturn` "31"
      runAs "i64" "100 + ops(str(1, \"a\"), str(2, \"b\")) + bit(str(3, \"b\") > \"a\" && str(4, \"x\") == \"x\", 1000) + LOG * 10000" `shouldReturn` "12341114"

  describe "String（字句・構文）" $ do
    it ":: は1つのトークン" $ do
      tokenize "a::b" `shouldBe` Right [TIdent "a", TPathSep, TIdent "b"]
      tokenize "x: :: :" `shouldBe` Right [TIdent "x", TColon, TPathSep, TColon]
    it "型名::名前(実引数) は PathCall" $ do
      (tokenize "fn main() { String::from(\"a\").len(); }" >>= parse) `shouldSatisfy` either (const False) (isInfixOf "MethodCall (PathCall \"String\" \"from\" [StrLit \"a\"]) \"len\" []" . show)

  describe "String（compile・codegen）" $ do
    let instrsOf src = (\(fs, _, is) -> concat ([i | (_, _, i) <- fs] ++ [is])) <$> (tokenize src >>= parse >>= compileMain)
        clones src = length . filter (== ICall bufClone 4 1) <$> instrsOf ("fn id(s: String) -> String { String::from(\"r\") }\nfn main() {\n" ++ src ++ "\n}")
        bufClone = ".Lbuf_clone"
        asm src = (\(fs, t, is) -> codegen [] [] fs (Just (t, is))) <$> (tokenize src >>= parse >>= compileMain)
    it "String::from は書き込み先へ直接作る" $
      (fmap (\(_, _, is) -> is) (tokenize "fn main() { let s = String::from(\"ab\"); }" >>= parse >>= compileMain))
        `shouldBe` Right [PushStr [97, 98], Push 2, LoadAddr (-24), Push 1, ICall bufClone 4 1, IPop, Push 0, LoadAddr (-24), ICall ".Lbuf_drop" 1 1, IPop, Label ".Lfn_end0"]
    -- id の中の1回と合わせた数
    it "場所からのコピーは複製し、一時値は複製しない" $ do
      clones "let a = String::new();" `shouldBe` Right 2
      clones "let a = String::new(); let b = a;" `shouldBe` Right 3
      clones "let a = String::new(); a = a; id(a);" `shouldBe` Right 4
      clones "let a = id(id(String::new()));" `shouldBe` Right 2
      clones "let a = String::new(); a = id(String::new());" `shouldBe` Right 3
      clones "let a = String::new(); let p = &a; *p = *p; a == *p; a.len(); &a[..];" `shouldBe` Right 3
    it "複製の関数は、使うファイルにだけ出力する" $ do
      fmap (isInfixOf "Lbuf_clone") (asm "fn main() { let s = \"a\"; }") `shouldBe` Right False
      fmap (length . filter (== ".Lbuf_clone:") . lines) (asm "fn f() -> String { String::new() }\nfn main() { f(); let s = f(); let t = s; }") `shouldBe` Right 1

  describe "String（意味論エラー）" $ do
    let failsWith src err = (src, fmap (const ()) (tokenize src >>= parse >>= compileMain)) `shouldBe` (src, Left err)
    it "置ける場所" $ do
      "const C: String = String::new(); fn main() {}" `failsWith` "invalid type for constant: C"
      "static S: String = \"abc\"; fn main() {}" `failsWith` "type mismatch: expected String, found &str"
      "static T: String = String::new(); static S: String = T; fn main() {}" `failsWith` "initializer of S is not a constant expression"
      "extern \"C\" { fn f(s: String); } fn main() {}" `failsWith` "type not allowed in extern function signature: String (f)"
    it "&str からの暗黙の変換は無く、String の値は &str にならない" $ do
      "fn main() { let s: String = \"abc\"; }" `failsWith` "type mismatch: expected String, found &str"
      "fn main() { String::from(1); }" `failsWith` "type mismatch: expected &str, found integer literal"
      "fn f(s: &str) {} fn main() { f(String::new()); }" `failsWith` "type mismatch: expected &str, found String"
      "fn main() { let x: i64 = String::new(); }" `failsWith` "type mismatch: expected i64, found String"
      "fn main() { let x: i64 = \"a\".to_string(); }" `failsWith` "type mismatch: expected i64, found String"
    it "String の中身を指す値を、String より長く残せない" $ do
      "fn g() -> String { String::new() } fn main() { let t = g().as_str(); }" `failsWith` "cannot keep reference to a temporary value"
      "fn g() -> String { String::new() } fn main() { let t: &str = { g().as_str() }; }" `failsWith` "cannot keep reference to a temporary value"
      "fn g() -> String { String::new() } fn f() -> &str { g().as_str() } fn main() {}" `failsWith` "cannot keep reference to a temporary value"
      "fn f() -> &str { let s = String::new(); &s } fn main() {}" `failsWith` "cannot return reference to local variable: s"
      "fn f() -> &str { let s = String::new(); &s[1..] } fn main() {}" `failsWith` "cannot return reference to local variable: s"
      "fn f(s: String) -> &u8 { s.as_ptr() } fn main() {}" `failsWith` "cannot return reference to local variable: s"
      "fn f(s: String) -> &[u8] { s.as_str().as_bytes()[1..][..0].len(); &s.as_bytes()[1..] } fn main() {}" `failsWith` "cannot return reference to local variable: s"
      "fn main() -> &str { let s = String::new(); if true { s.as_str() } else { \"a\" } }" `failsWith` "cannot return reference to local variable: s"
      "static V: &str = \"\"; fn main() { let s = String::new(); V = &s; }" `failsWith` "cannot store reference to local variable in static: V"
      "fn g() -> String { String::new() } fn main() { &g(); }" `failsWith` "invalid operand for &: not an lvalue: Call \"g\" []"
      "fn g() -> String { String::new() } fn main() { &g()[1..]; }" `failsWith` "cannot take address of a temporary value"
    it "型に属する関数・メソッド" $ do
      "fn main() { String::foo(); }" `failsWith` "no function named foo for type String"
      "fn main() { Foo::new(); }" `failsWith` "no associated function: Foo::new"
      "fn main() { String::from(); }" `failsWith` "wrong number of arguments for String::from: expected 1, found 0"
      "fn main() { String::x; }" `failsWith` "undeclared enum: String"
      "fn main() { \"a\".as_str(); }" `failsWith` "no method named as_str for type &str"
      "fn main() { let s = String::new(); s.to_string(); }" `failsWith` "no method named to_string for type String"
      "fn main() { let s = String::new(); s.clone(); }" `failsWith` "no method named clone for type String"
      "fn main() { \"a\".to_string().to_string(); }" `failsWith` "no method named to_string for type String"
    it "演算・比較・型の定義" $ do
      "struct String { x: i64 } fn main() {}" `failsWith` "cannot redefine built-in type: String"
      "fn main() { let s = String::new(); s == &s; }" `failsWith` "type mismatch: String and &String"
      "fn main() { let s = String::new(); s - s; }" `failsWith` "type mismatch: expected String, found arithmetic expression"
      "fn main() { let s = String::new(); s[0]; }" `failsWith` "cannot index into a value of type String"
      "fn main() { let s = String::new(); s.x; }" `failsWith` "no field named x for type String"
      "fn main() { let s = String::new(); s as i64; !s; -s; }" `failsWith` "invalid cast: cannot cast String to i64"
    it "式の途中で使い切る一時値・String を指さない &str は書ける" $ do
      let ok src = (src, fmap (const ()) (tokenize src >>= parse >>= compileMain)) `shouldBe` (src, Right ())
      ok "fn g() -> String { String::new() } fn f(s: &str) -> usize { s.len() } fn main() { let n = f(g().as_str()); let m = g().len(); let b = g().as_str() == \"\"; for c in g().chars() {} }"
      ok "fn f(s: &str) -> &str { &s[1..] } fn g(s: &String) -> &str { s.as_str() } fn h(s: &String) -> &str { &s[1..] } fn main() -> &str { let s = \"a\"; &s[1..] }"
      ok "static N: String = String::new(); static P: &String = &N; fn f() -> &str { &N } fn g() -> &str { N.as_str() } fn h() -> &[u8] { N.as_bytes() } fn main() { let a = [&N, P]; }"
      ok "struct R { s: &String } fn String() {} fn main() { let String = 1; String(); let t = \"\".to_string(); let r = R { s: &t }; r.s.len(); }"

  describe "compile + codegen + gcc（String の結合テスト）" $ do
    let decls =
          "extern \"C\" { fn puts(s: &u8) -> i32; fn strlen(s: &u8) -> usize; }\n"
            ++ "static N: String = String::from(\"abc\");\nstatic M: String = \"xyz\".to_string();\nstatic Z: String = String::new();\nstatic LOG: i64 = 0;\n"
            ++ "fn id(s: String) -> String { s }\nfn mk(n: i64, s: &str) -> String { LOG = LOG * 10 + n; s.to_string() }\n"
            ++ "fn mark(s: String) -> String { s.as_bytes()[0] = b'!'; s }\nfn set(s: String) { N = s; s.as_bytes()[0] = b'Q'; }\n"
            ++ "fn count(s: &str) -> i64 { let n = 0; for c in s.chars() { n = n + 1; } n }\n"
            ++ "fn many(a: i64, b: String, c: &str, d: i64, e: String, f: &String, g: String) -> String { if a + d == 3 && b == c && e == *f { g } else { b } }\n"
            ++ "fn rep(n: i64, s: String) -> String { if n == 0 { s } else { rep(n - 1, mark(s)) } }\n"
        allTrue exprs = mapM_ (\e -> ((,) e <$> compileSourceAndRun (decls ++ "fn main() -> bool {\n" ++ e ++ "\n}")) `shouldReturn` (e, "true")) exprs
    it "sample/samp078-0.sl" $
      (readFile "sample/samp078-0.sl" >>= compileSourceAndRun) `shouldReturn` "0以上"
    it "コピーした後は互いに影響しない" $
      allTrue
        [ "let a = \"abc\".to_string(); let b = a; b.as_bytes()[0] = b'X'; a == \"abc\" && b == \"Xbc\"",
          "let a = \"abc\".to_string(); let b = String::new(); b = a; a.as_bytes()[0] = b'X'; a == \"Xbc\" && b == \"abc\"",
          "let a = \"abc\".to_string(); a = a; let b = mark(a); let c = id(a); c.as_bytes()[1] = b'X'; a == \"abc\" && b == \"!bc\" && c == \"aXc\"",
          "let a = \"abc\".to_string(); let b = \"z\".to_string(); let p = &b; *p = a; let c = *p; p.as_bytes()[0] = b'X'; a == \"abc\" && b == \"Xbc\" && c == \"abc\"",
          "let a = \"abc\".to_string(); let b = { a }; let c = if b == a { a } else { b }; b.as_bytes()[0] = b'X'; c.as_bytes()[0] = b'Y'; a == \"abc\" && b == \"Xbc\" && c == \"Ybc\"",
          "let a = \"abc\".to_string(); let b = String::from(&a); let c = String::from(&a[1..]); let d = a.as_str().to_string(); a.as_bytes()[1] = b'X'; b == \"abc\" && c == \"bc\" && d == \"abc\"",
          "let a = \"abc\".to_string(); rep(3, a) == \"!bc\" && a == \"abc\""
        ]
    it "static：初期値・コピー・代入" $
      allTrue
        [ "let a = N; a.as_bytes()[0] = b'X'; N == \"abc\" && a == \"Xbc\" && M == \"xyz\" && Z == \"\" && Z.len() == 0",
          "let a = \"pq\".to_string(); set(a); let b = N; N = M; N.as_bytes()[0] = b'X'; a == \"pq\" && b == \"pq\" && N == \"Xyz\" && M == \"xyz\""
        ]
    it "空文字列・途中の NUL・C への受け渡し" $ do
      allTrue
        [ "let a = String::new(); let b = id(a); b == \"\" && b.len() == 0 && strlen(b.as_ptr()) == 0 && b.is_char_boundary(0)",
          "let a = id(\"a\\0b\".to_string()); a.len() == 3 && strlen(a.as_ptr()) == 1 && a != \"a\" && a == \"a\\0b\"",
          "let a = \"あいう\"[3..6].to_string(); strlen(a.as_ptr()) == 3 && a == \"い\" && strlen(id(a).as_ptr()) == 3"
        ]
      compileSourceAndRun (decls ++ "fn main() {\nputs(mk(1, \"終端\").as_ptr());\n}") `shouldReturn` "終端"
    it "比較（どちらか一方が &str なら &String も中身を比べる）" $
      allTrue
        [ "let a = \"b\".to_string(); let b = \"b\".to_string(); let p = &a; a == b && a == \"b\" && \"b\" == a && p == \"b\" && \"b\" == p && p != &b && p == &a && a == *&b",
          "let a = \"b\".to_string(); a < \"c\" && a <= \"b\" && \"a\" < a && a > String::new() && a >= mk(1, \"b\") && &a < \"ba\"",
          "mk(1, \"a\") != mk(2, \"b\") && mk(3, \"a\") < mk(4, \"b\") && LOG == 1234 && (if LOG > 0 { N } else { M }) == \"abc\""
        ]
    it "&str への変換・メソッド・部分文字列" $
      allTrue
        [ "let a = \"あいう\".to_string(); let s: &str = &a; let t: &str = if LOG == 0 { &a } else { \"x\" }; count(&a) == 3 && count(s) + count(t) + count(id(a).as_str()) == 9",
          "let a = \"あいう\".to_string(); let p = &a; a.len() == 9 && p.len() == 9 && id(a).len() == 9 && &a[3..] == \"いう\" && p[..3].len() == 3 && !a.is_char_boundary(1) && p.as_bytes()[0] == 0xe3",
          "let n = 0; for c in mk(1, \"xいz\").chars() { let t = mk(2, \"長い文字列\"); if c == 'い' { n = n + 1; } } n == 1",
          "let s = \"ab\"; let p = &s; p.to_string() == \"ab\" && count(&\"abc\".to_string().as_str()[1..]) == 2"
        ]
    it "7個以上の引数のスロット・途中の return・main の戻り値" $ do
      allTrue ["let a = \"e\".to_string(); many(1, \"x\".to_string(), \"x\", 2, a, &a, \"ok\".to_string()) == \"ok\" && many(0, a, \"x\", 2, a, &a, a) == \"e\""]
      compileSourceAndRun "fn main() -> String {\nlet s = \"あ\".to_string();\nlet i = 0;\nwhile true { if i == 3 { return s; } i = i + 1; }\nString::new()\n}" `shouldReturn` "あ"
      compileSourceAndRun (decls ++ "fn main() -> String { N }") `shouldReturn` "abc"
    it "範囲外は実行時エラー" $ do
      compileSourceAndRunExit (decls ++ "fn main() { &N[..4]; }") `shouldReturn` (ExitFailure 1, "slice range out of bounds")
      compileSourceAndRunExit (decls ++ "fn main() { let a = \"あ\".to_string(); &a[1..]; }") `shouldReturn` (ExitFailure 1, "string slice is not on a char boundary")
    it "確保できなければ実行時エラー" $
      -- 使えるメモリを制限し、確保できなくなるまで static の長い文字列を写す
      buildAndRun
        (\binPath -> (\(code, out, _) -> (code, out)) <$> readProcessWithExitCode "sh" ["-c", "ulimit -v 65536; exec \"$0\"", binPath] "")
        ("static N: String = String::from(\"" ++ replicate 60000 'a' ++ "\");\nfn keep(n: i64) -> usize { let s = N; if n == 0 { 0 } else { keep(n - 1) + s.len() } }\nfn main() -> usize { keep(10000) }")
        `shouldReturn` (ExitFailure 1, "memory allocation failed\n")
    it "別のソースの pub fn・pub static との受け渡し"
      $ withSources
        [ ("main.sl", "import \"lib.sl\";\nfn main() -> String { let a = NAME; let b = twice(a); if b == \"lib\" && a == NAME { b } else { a } }"),
          ("lib.sl", "pub static NAME: String = String::from(\"lib\");\npub fn twice(s: String) -> String { let t = s; t }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "out") Link (Just dir)) `shouldReturn` Right ()
        readProcess (dir </> "out") [] "" `shouldReturn` "lib\n"

  describe "String の追記・連結（compile・codegen）" $ do
    let mainInstrs src = (\(_, _, is) -> is) <$> (tokenize src >>= parse >>= compileMain)
        calls name src = length . filter (\i -> case i of ICall n _ _ -> n == name; _ -> False) <$> mainInstrs ("fn main() {\nlet a = String::new(); " ++ src ++ "\n}")
        asm src = (\(fs, t, is) -> codegen [] [] fs (Just (t, is))) <$> (tokenize src >>= parse >>= compileMain)
        labels src = fmap (\s -> [l | l <- lines s, l `elem` [".Lbuf_clone:", ".Lbuf_append:", ".Lstr_push:", ".Lalloc_error:"]]) (asm src)
    it "受け手のアドレス・引数を積んで、ランタイムの関数を呼ぶ" $ do
      mainInstrs "fn main() { let s = String::new(); s.push_str(\"ab\"); }"
        `shouldBe` Right [PushStr [], Push 0, LoadAddr (-24), Push 1, ICall ".Lbuf_clone" 4 1, IPop, LoadAddr (-24), PushStr [97, 98], Push 2, Push 1, ICall ".Lbuf_append" 4 1, IPop, Push 0, LoadAddr (-24), ICall ".Lbuf_drop" 1 1, IPop, Label ".Lfn_end0"]
      fmap (take 4 . drop 6) (mainInstrs "fn main() { let s = String::new(); s.push('あ'); }")
        `shouldBe` Right [LoadAddr (-24), Push 0x3042, ICall ".Lstr_push" 2 1, IPop]
    it "連結は左辺だけを複製し、途中の結果は複製しない" $ do
      calls ".Lbuf_clone" "let b = a + \"x\" + &a + a;" `shouldBe` Right 2
      calls ".Lbuf_append" "let b = a + \"x\" + &a + a;" `shouldBe` Right 3
      calls ".Lbuf_clone" "let b = String::from(\"x\") + a;" `shouldBe` Right 2
    it "ランタイムの関数は、使うファイルにだけ出力する" $ do
      labels "fn main() { let s = \"a\"; }" `shouldBe` Right []
      labels "fn main() { let s = String::new(); }" `shouldBe` Right [".Lbuf_clone:", ".Lalloc_error:"]
      labels "fn f(s: &String) { s.push_str(\"a\"); } fn main() {}" `shouldBe` Right [".Lbuf_append:", ".Lalloc_error:"]
      labels "fn f(s: &String) { s.push('a'); } fn main() {}" `shouldBe` Right [".Lbuf_append:", ".Lstr_push:", ".Lalloc_error:"]

  describe "String の追記・連結（意味論エラー）" $ do
    let failsWith src err = (src, fmap (const ()) (tokenize src >>= parse >>= compileMain)) `shouldBe` (src, Left err)
        decls = "static N: String = String::new(); fn g() -> String { String::new() } fn f(s: &str) {}\n"
        inBody src err = (decls ++ "fn main() { let s = String::new(); let p = &s; " ++ src ++ " }") `failsWith` err
        okBody src = (src, fmap (const ()) (tokenize (decls ++ "fn main() { let s = String::new(); let p = &s; " ++ src ++ " }") >>= parse >>= compileMain)) `shouldBe` (src, Right ())
    it "追記の引数" $ do
      "s.push_str('a');" `inBody` "type mismatch: expected &str, found char"
      "s.push_str(s);" `inBody` "type mismatch: expected &str, found String"
      "s.push(\"a\");" `inBody` "type mismatch: expected char, found &str"
      "s.push(97);" `inBody` "type mismatch: expected char, found integer literal"
      "s.push_str();" `inBody` "wrong number of arguments for push_str: expected 1, found 0"
      "s.push('a', 'b');" `inBody` "wrong number of arguments for push: expected 1, found 2"
      "let x: i64 = s.push('a');" `inBody` "type mismatch: expected i64, found ()"
    it "追記の受け手" $ do
      "\"a\".push_str(\"b\");" `inBody` "no method named push_str for type &str"
      "s.as_str().push('b');" `inBody` "no method named push for type &str"
      "5.push('b');" `inBody` "no method named push for type integer literal"
      "g().push_str(\"b\");" `inBody` "cannot modify a temporary value"
      "(s + \"a\").push('b');" `inBody` "cannot modify a temporary value"
      "({ s }).push('b');" `inBody` "cannot modify a temporary value"
    it "連結の両辺" $ do
      "s + 'a';" `inBody` "cannot add char to String (use push)"
      "\"a\" + 'a';" `inBody` "cannot add char to String (use push)"
      "'a' + s;" `inBody` "cannot add String to char"
      "s + 1;" `inBody` "cannot add i64 to String"
      "1 + s;" `inBody` "cannot add String to i64"
      "let t: String = s + 1;" `inBody` "cannot add i64 to String"
      "f(\"a\" + 1);" `inBody` "cannot add i64 to String"
      "let t = \"a\"; s + &t;" `inBody` "cannot add &&str to String"
      "let t: String = 1 + 2;" `inBody` "type mismatch: expected String, found integer literal"
      "s - \"a\";" `inBody` "type mismatch: String and &str"
    it "連結の結果は String の一時値" $ do
      "f(s + \"a\");" `inBody` "type mismatch: expected &str, found String"
      "let t: &str = \"a\" + \"b\";" `inBody` "type mismatch: expected &str, found String"
      "let t: i64 = s + s;" `inBody` "type mismatch: expected i64, found String"
      "let t = (s + \"a\").as_str();" `inBody` "cannot keep reference to a temporary value"
      "static S: String = \"a\" + \"b\"; fn main() {}" `failsWith` "initializer of S is not a constant expression"
    it "for でたどっている String への追記" $ do
      "for c in s.chars() { s.push(c); }" `inBody` "cannot modify s while iterating over it"
      "for c in s.chars() { if c == 'a' { s.push_str(\"x\"); break; } }" `inBody` "cannot modify s while iterating over it"
      "for b in s.as_bytes() { s.push('a'); }" `inBody` "cannot modify s while iterating over it"
      "for b in &s.as_bytes()[1..] { s.push('a'); }" `inBody` "cannot modify s while iterating over it"
      "for c in s[1..].chars() { s.push('a'); }" `inBody` "cannot modify s while iterating over it"
      "for c in s.as_str().chars() { for i in 0..3 { let n = { s.push(c); 1 }; } }" `inBody` "cannot modify s while iterating over it"
      "for c in p.chars() { (*p).push(c); }" `inBody` "cannot modify p while iterating over it"
      "for c in N.chars() { N.push(c); }" `inBody` "cannot modify N while iterating over it"
    it "for の中でも、別の変数・ループの外の追記は書ける" $ do
      okBody "let t = String::new(); for c in t.chars() { s.push(c); } t.push('a');"
      okBody "for c in s.chars() { let s = String::new(); s.push(c); }"
      okBody "for s in s.chars() { let t = String::new(); t.push(s); }"
      okBody "for i in 0..s.len() { s.push('a'); }"

  describe "compile + codegen + gcc（String の追記・連結の結合テスト）" $ do
    let decls =
          "extern \"C\" { fn strlen(s: &u8) -> usize; }\n"
            ++ "static N: String = String::from(\"abc\");\nstatic M: String = \"abc\".to_string();\nstatic LOG: i64 = 0;\n"
            ++ "fn mk(n: i64, s: &str) -> String { LOG = LOG * 10 + n; s.to_string() }\nfn st(n: i64, s: &str) -> &str { LOG = LOG * 10 + n; s }\n"
            ++ "fn at(n: i64, s: &String) -> &String { LOG = LOG * 10 + n; s }\n"
            ++ "fn add(s: &String, t: &str) { s.push_str(t); }\nfn local(s: String) -> String { s.push('!'); s }\n"
            ++ "fn clen(s: &String) -> bool { strlen(s.as_ptr()) == s.len() }\n"
            ++ "fn six(a: i64, b: i64, c: i64, d: String, e: i64, f: i64, g: String) -> String { d + g }\n"
            ++ "fn rep(n: i64) -> String { if n == 0 { String::new() } else { rep(n - 1) + \"ab\" } }\n"
        allTrue exprs = mapM_ (\e -> ((,) e <$> compileSourceAndRun (decls ++ "fn main() -> bool {\n" ++ e ++ "\n}")) `shouldReturn` (e, "true")) exprs
    it "sample/samp079-0.sl" $
      (readFile "sample/samp079-0.sl" >>= compileSourceAndRun) `shouldReturn` "「りんご・みかん」！"
    it "追記：空から・伸長・空文字列・NUL・1〜4バイトの文字" $
      allTrue
        [ "let s = String::new(); s.push_str(\"\"); let z = s == \"\"; s.push_str(\"ab\"); s.push_str(\"cd\"); s.push_str(\"\"); s.push_str(\"efghijk\"); z && s == \"abcdefghijk\" && s.len() == 11 && clen(&s)",
          "let s = String::new(); s.push('a'); s.push('é'); s.push('あ'); s.push('😀'); s == \"aéあ😀\" && s.len() == 10 && clen(&s)",
          "let s = \"a\".to_string(); s.push('\\0'); s.push_str(\"b\\0c\"); s.len() == 5 && s == \"a\\0b\\0c\" && strlen(s.as_ptr()) == 1",
          "let s = String::new(); for i in 0..100000 { s.push(if i % 2 == 0 { 'あ' } else { 'x' }); } let n = 0; for c in s.chars() { if c == 'あ' { n = n + 1; } } s.len() == 200000 && n == 50000 && clen(&s)"
        ]
    it "自分自身とその一部の追記" $
      allTrue
        [ "let s = \"abc\".to_string(); s.push_str(&s); s.push_str(&s[1..3]); s.push_str(s.as_str()); s == \"abcabcbcabcabcbc\" && clen(&s)",
          "let s = \"x\".to_string(); for i in 0..16 { s.push_str(&s); } s.len() == 65536 && clen(&s)",
          "let s = \"ab\".to_string(); s = s + s; s = s + \"-\" + s; s == \"abab-abab\" && clen(&s)"
        ]
    it "コピーとは独立で、ポインタ・static・関数を通しても追記できる" $
      allTrue
        [ "let a = \"ab\".to_string(); let b = a; b.push('c'); a.push('d'); let c = local(a); a == \"abd\" && b == \"abc\" && c == \"abd!\"",
          "let a = \"ab\".to_string(); let p = &a; p.push('c'); (*p).push_str(\"d\"); add(p, \"e\"); add(&a, &a[..1]); a == \"abcdea\" && p.len() == 6",
          "N.push_str(\"\"); N.push('d'); add(&N, \"e\"); let b = N; M.push_str(&M); N == \"abcde\" && b == N && M == \"abcabc\" && \"abc\".len() == 3 && &M[..3] == \"abc\""
        ]
    it "連結：両辺の組み合わせ・式の中" $
      allTrue
        [ "let a = \"a\".to_string(); let b = \"b\".to_string(); let p = &a; a + b == \"ab\" && a + &b == \"ab\" && a + \"b\" == \"ab\" && p + b == \"ab\" && p + &b == \"ab\" && p + \"b\" == \"ab\" && \"a\" + b == \"ab\" && \"a\" + &b == \"ab\" && \"a\" + \"b\" == \"ab\" && a == \"a\" && b == \"b\"",
          "let a = \"あ\".to_string(); let c = a + \"-\" + &a + a + mk(1, \"z\") + \"\"; c == \"あ-ああz\" && clen(&c) && (a + \"b\").len() == 4 && (a + \"b\").as_str()[3..].len() == 1 && a + \"b\" < a + \"c\" && \"x\" + (a + \"y\") == \"xあy\"",
          "let c = (if LOG == 0 { \"p\" } else { \"q\" }) + { let t = \"r\".to_string(); t + t }; let d: String = { c + \"s\" }; c == \"prr\" && d == \"prrs\" && local(c + \"t\") == \"prrt!\"",
          "six(1, 2, 3, \"a\" + \"b\", 5, 6, N + \"c\") == \"ababcc\" && N == \"abc\" && rep(300).len() == 600"
        ]
    it "左から1回ずつ評価し、左辺は右辺より先に写す" $
      allTrue
        [ "let t = mk(1, \"a\") + st(2, \"b\") + mk(3, \"c\"); t == \"abc\" && LOG == 123",
          "let s = \"s\".to_string(); at(1, &s).push_str(st(2, \"x\")); at(3, &s).push({ LOG = LOG * 10 + 4; 'y' }); s == \"sxy\" && LOG == 1234",
          "let a = \"a\".to_string(); let t = a + { a = \"new\".to_string(); \"b\" } + { a.push('!'); a }; t == \"abnew!\" && a == \"new!\"",
          "let s = \"s\".to_string(); s.push_str({ s.push('1'); \"2\" }); s == \"s12\""
        ]
    it "return・main の戻り値" $
      compileSourceAndRun "fn f(s: &String) -> String { if s.len() > 2 { return s + \"?\"; } s + \"!\" }\nfn main() -> String { let s = \"ab\".to_string(); let t = f(&s); s.push('c'); t + f(&s) }" `shouldReturn` "ab!abc?"
    it "伸長で確保できなければ実行時エラー" $
      buildAndRun
        (\binPath -> (\(code, out, _) -> (code, out)) <$> readProcessWithExitCode "sh" ["-c", "ulimit -v 65536; exec \"$0\"", binPath] "")
        "fn main() { let s = \"a\".to_string(); while true { s.push_str(&s); } }"
        `shouldReturn` (ExitFailure 1, "memory allocation failed\n")
    it "別のソースの pub fn・pub static での追記"
      $ withSources
        [ ("main.sl", "import \"lib.sl\";\nfn main() -> String { let s = \"m\".to_string(); tag(&s); NAME.push('2'); s + NAME }"),
          ("lib.sl", "pub static NAME: String = String::from(\"lib\");\npub fn tag(s: &String) { s.push_str(&NAME); NAME.push('1'); }")
        ]
      $ \dir -> do
        build (BuildOpts [dir </> "main.sl"] (dir </> "out") Link (Just dir)) `shouldReturn` Right ()
        readProcess (dir </> "out") [] "" `shouldReturn` "mliblib12\n"

  describe "String の自動解放（compile・codegen）" $ do
    let fnInstrs src = (\(fs, _, is) -> [i | (_, _, i) <- fs] ++ [is]) <$> (tokenize src >>= parse >>= compileMain)
        count name src = map (length . filter (\i -> case i of ICall n _ _ -> n == name; _ -> False)) <$> fnInstrs src
        asm src = (\(fs, t, is) -> codegen [] [] fs (Just (t, is))) <$> (tokenize src >>= parse >>= compileMain)
    it "変数はブロックの終わりで、宣言と逆の順に解放する" $
      fmap (\fs -> [off | is <- fs, (LoadAddr off, ICall ".Lbuf_drop" _ _) <- zip is (drop 1 is)]) (fnInstrs "fn main() { let a = String::new(); { let b = String::new(); } let c = String::new(); }")
        `shouldBe` Right [-48, -48, -24]
    it "返す変数は複製せずに写し、容量を 0 にする" $ do
      count ".Lbuf_clone" "fn f(s: String) -> String { s } fn g(s: String) -> String { let t = String::new(); if t.len() == 0 { return t; } s } fn main() {}" `shouldBe` Right [0, 1, 0]
      count ".Lbuf_clone" "fn f(s: String, c: bool) -> String { if c { s } else { { s } } } fn main() {}" `shouldBe` Right [0, 0]
      -- 外側の変数は後で使われるので複製する
      count ".Lbuf_clone" "fn f(s: String) { let t = { s }; let u = if true { s } else { t }; } fn main() {}" `shouldBe` Right [3, 0]
      count ".Lbuf_clone" "static N: String = String::new(); fn f() -> String { N } fn g(p: &String) -> String { *p } fn main() {}" `shouldBe` Right [1, 1, 0]
    it "一時値は1回だけ解放し、関数へ渡した値は呼び出し側で解放しない" $ do
      count ".Lbuf_drop" "fn g() -> String { String::new() } fn f(s: String) {} fn main() { f(g()); }" `shouldBe` Right [0, 1, 0]
      count ".Lbuf_drop" "fn g() -> String { String::new() } fn main() { g().len(); g(); }" `shouldBe` Right [0, 2]
    it "解放の関数は使うファイルにだけ出力し、確保しないファイルには確保の失敗の処理を出力しない" $ do
      fmap (isInfixOf "Lbuf") (asm "fn f(s: &String) -> usize { s.len() } fn main() {}") `shouldBe` Right False
      fmap (\s -> [l | l <- lines s, l `elem` [".Lbuf_clone:", ".Lbuf_drop:", ".Lalloc_error:"]]) (asm "fn f(s: String) {} fn main() {}") `shouldBe` Right [".Lbuf_drop:"]
      fmap (length . filter (== ".Lbuf_drop:") . lines) (asm "static N: String = String::new(); fn main() -> String { N }") `shouldBe` Right 1

  describe "String の自動解放（意味論エラー）" $ do
    let decls = "static N: String = String::new(); fn mk() -> String { String::new() } fn g(s: &str) -> &str { s }\n"
        check src = tokenize (decls ++ "fn main() { let s = mk(); let r: &str = \"\"; let p = &s; " ++ src ++ " }") >>= parse >>= compileMain
        failsWith src err = (src, fmap (const ()) (check src)) `shouldBe` (src, Left err)
        ok src = (src, fmap (const ()) (check src)) `shouldBe` (src, Right ())
        outlives = "cannot keep reference to local variable outside its block: t"
    it "ブロックの値が、その中の String を指す" $ do
      "let u = { let t = mk(); t.as_str() };" `failsWith` outlives
      "let u = { let t = mk(); &t };" `failsWith` outlives
      "let u: &str = { let t = mk(); &t };" `failsWith` outlives
      "let u = { let t = mk(); &t[1..] };" `failsWith` outlives
      "let u = { let t = mk(); if true { t.as_bytes() } else { \"a\".as_bytes() } };" `failsWith` outlives
      "let u = if true { let t = mk(); { t.as_ptr() } } else { r.as_ptr() };" `failsWith` outlives
      "g({ let t = mk(); t.as_str() });" `failsWith` outlives
      "({ let t = mk(); t.as_str() }).len();" `failsWith` outlives
      "g({ mk().as_str() });" `failsWith` "cannot keep reference to a temporary value"
    it "外側の変数に、内側の String を指す値を入れる" $ do
      "{ let t = mk(); r = &t; }" `failsWith` outlives
      "for i in 0..3 { let t = mk(); if i == 1 { r = t.as_str(); } }" `failsWith` outlives
      "{ let t = mk(); p = &t; }" `failsWith` outlives
      "let a = [r, r]; { let t = mk(); a[0] = &t[1..]; }" `failsWith` outlives
    it "for でたどっている String への代入" $ do
      "for c in s.chars() { s = mk(); }" `failsWith` "cannot modify s while iterating over it"
      "for b in s.as_bytes() { if true { s = mk(); break; } }" `failsWith` "cannot modify s while iterating over it"
      "for c in N.chars() { N = mk(); }" `failsWith` "cannot modify N while iterating over it"
      "for c in s.chars() { *&s = mk(); }" `failsWith` "cannot modify s while iterating over it"
      "for c in s.chars() { (&s).push(c); }" `failsWith` "cannot modify s while iterating over it"
      "for c in p.chars() { *p = mk(); }" `failsWith` "cannot modify p while iterating over it"
    it "近い形でも、解放した領域を指さないものは書ける" $ do
      ok "let n = { let t = mk(); t.len() }; let b = { let t = mk(); t == \"a\" }; let u = { let t = mk(); t };"
      ok "let u = { let t = mk(); s.as_str() }; let v = { let t = 1; &s }; let w = { let t = mk(); N.as_str() };"
      ok "{ let t = mk(); r = &s; } { let t = mk(); let q: &str = \"\"; q = &t; } r = { let t = mk(); g(&s) };"
      ok "let q = { let t = 1; &t }; let u = { let s = 1; &s }; g({ &s });"
      ok "for c in s.chars() { let s = mk(); s = mk(); } for c in s.chars() { p = &s; r = &s; }"

  describe "compile + codegen + gcc（String の自動解放の結合テスト）" $ do
    let decls =
          "static N: String = String::from(\"abc\");\nstatic LOG: i64 = 0;\n"
            ++ "fn mk(s: &str) -> String { s.to_string() }\nfn id(s: String) -> String { s }\nfn len2(a: String, b: String) -> usize { a.len() + b.len() }\n"
            ++ "fn view(s: &str) -> &str { &s[1..] }\nfn pick(a: String, n: i64, b: String) -> String { if n == 0 { a } else { b } }\n"
            ++ "fn rep(n: i64) -> String { if n == 0 { return mk(\"z\"); } let s = rep(n - 1); s.push('a'); s }\n"
            ++ "fn early(n: i64) -> String { let a = mk(\"first\"); if n == 0 { return a; } let b = a + \"!\"; if n == 1 { let c = b + \"?\"; return c; } while true { let d = mk(\"loop\"); if n == 2 { return b; } return d + mk(\"x\"); } a }\n"
            ++ "fn inArg(n: i64) -> usize { len2(mk(\"ab\"), { if n == 1 { return 100; } mk(\"cde\") }) }\n"
            ++ "fn inConcat(n: i64) -> String { let h = mk(\"h\"); h + mk(\"1\") + { if n == 1 { return h; } mk(\"2\") } + \"3\" }\n"
            ++ "fn inPlace(n: i64) -> String { let s = mk(\"old\"); *({ if n == 1 { return s; } &s }) = mk(\"new\"); s }\n"
            ++ "fn inRecv(n: i64) -> usize { view(mk(\"xyz\").as_str()).len() + { if n == 1 { return mk(\"q\").len(); } 1 } }\n"
        -- 式ごとに fn にまとめ、1つのプログラムとして Valgrind で実行する。結果は、false になった式の番号（無ければ 0）
        clean bodies =
          runValgrind
            ( decls
                ++ concat [fnSrc i b | (i, b) <- zip [1 :: Int ..] bodies]
                ++ "fn main() -> i64 {\n"
                ++ concat ["if !t" ++ show i ++ "() { return " ++ show i ++ "; }\n" | i <- [1 .. length bodies]]
                ++ "0\n}"
            )
            `shouldReturn` (ExitSuccess, "0\n")
        fnSrc i b = "fn t" ++ show i ++ "() -> bool {\n" ++ b ++ "\n}\n"
    it "Valgrind の補助関数は、解放漏れ・解放した領域の参照・二重の解放を検出する" $ do
      let ffi = "extern \"C\" { fn malloc(n: usize) -> &u8; fn free(p: &u8); }\n"
          code src = fst <$> runValgrind (ffi ++ src)
      code "fn main() { let p = malloc(8usize); free(p); }" `shouldReturn` ExitSuccess
      code "fn main() { malloc(8usize); }" `shouldReturn` ExitFailure 99
      code "fn main() { let p = malloc(8usize); *p = 1; free(p); *p = 2; }" `shouldReturn` ExitFailure 99
      code "fn main() { let p = malloc(8usize); free(p); free(p); }" `shouldReturn` ExitFailure 99
    it "サンプル" $ do
      let sample n = readFile ("sample/samp0" ++ n ++ "-0.sl") >>= runValgrind
      sample "78" `shouldReturn` (ExitSuccess, "0以上\n")
      sample "79" `shouldReturn` (ExitSuccess, "「りんご・みかん」！\n")
      sample "80" `shouldReturn` (ExitSuccess, "15000\n")
    it "変数・仮引数・一時値・代入" $
      clean
        [ "let a = mk(\"ab\"); let b = a; b.push('c'); let c = id(a); let d = id(id(c)); id(d); mk(\"捨てる\"); a; a == \"ab\" && b == \"abc\" && d == \"ab\"",
          "let a = mk(\"ab\"); a = a; a = a + \"x\"; a = id(a) + a; a = mk(\"q\") + a; a == \"qabxabx\"",
          "let a = mk(\"ab\"); let p = &a; *p = mk(\"cd\"); *p = *p; *p = *p + a; p.push_str(&a); a == \"cdcdcdcd\"",
          "N = N; let a = N; N = mk(\"n\") + N; N.push('!'); let b = N; N = mk(\"abc\"); a == \"abc\" && b == \"nabc!\" && N == \"abc\"",
          "let a = mk(\"ab\"); let n = mk(\"abc\").len() + view(mk(\"xyz\").as_str()).len() + (a + \"c\" + a).len(); let e = String::new(); let f = e; n == 10 && mk(\"a\") + mk(\"b\") == mk(\"ab\") && f == e",
          "let b = mk(\"1\").as_str() == \"1\" && mk(\"2\").len() == 2 && mk(\"3\").len() == 1; let c = mk(\"4\").len() == 1 || mk(\"5\").len() == 1; !b && c",
          "len2(mk(\"ab\"), N) == 5 && pick(N, 0, mk(\"b\")) == \"abc\" && pick(N, 1, mk(\"b\")) == \"b\" && id(pick(mk(\"a\"), 1, N)) == \"abc\"",
          "let x = [mk(\"ab\").len(), 7]; x[mk(\"c\").len()] = x[0] + mk(\"def\").len(); x[1] == 5"
        ]
    it "ブロック・if の値とシャドーイング" $
      clean
        [ "let a = { let t = mk(\"ab\"); let u = mk(\"u\"); t }; let b = { a }; let c = if b == a { let t = b + \"1\"; t } else { a }; let d = if false { b } else { { c } }; a == \"ab\" && b == \"ab\" && d == \"ab1\" && c == d",
          "let a = mk(\"ab\"); { let a = a + \"c\"; a.push('d'); let a2 = a; } if a.len() == 2 { let a = mk(\"z\"); a.push('y'); } a == \"ab\"",
          "let a = { let t = mk(\"ab\"); if t.len() == 2 { t } else { mk(\"no\") } }; let b = { let t = mk(\"ab\"); t + t }; let c = id({ let t = mk(\"c\"); t }); a == \"ab\" && b == \"abab\" && c == \"c\"",
          "let n = { let t = mk(\"ab\"); t.len() } + { let t = mk(\"c\"); t.len() }; let s = mk(\"s\"); s = { let t = s + \"t\"; t }; s = { s }; n == 3 && s == \"st\""
        ]
    it "ループと break・continue" $
      clean
        [ "let n = 0usize; for i in 0..10 { let s = mk(\"ab\"); if i == 2 { continue; } let t = s + \"c\"; if i == 5 { break; } n = n + (t + s).len(); } n == 20",
          "let n = 0usize; while mk(\"abc\").len() > n { let s = mk(\"x\"); n = n + s.len(); } n == 3",
          "let n = 0usize; for c in mk(\"abcd\").chars() { let s = mk(\"x\"); if c == 'c' { break; } n = n + 1; } for b in (mk(\"p\") + \"q\").as_bytes() { n = n + 10; } n == 22",
          "let n = 0usize; for i in 0..3 { let a = mk(\"a\"); for j in 0..3 { let b = a + \"b\"; if j == 1 { let c = b; continue; } if i == 1 { break; } n = n + b.len(); } } n == 8",
          "let n = 0usize; for i in 0..4 { let s = mk(\"s\") + { if i == 1 { continue; } mk(\"t\") } + { if i == 3 { break; } \"u\" }; n = n + s.len(); } n == 6",
          "let n = 0usize; for i in 0..4 { n = n + len2(mk(\"ab\"), { let w = mk(\"w\"); if i == 1 { continue; } if i == 3 { break; } w }); } n == 6",
          "let n = 0usize; for c in mk(\"ab\").chars() { for d in mk(\"cde\").chars() { if d == 'd' { continue; } if c == 'b' { break; } n = n + mk(\"x\").len(); } } n == 2"
        ]
    it "return と、式の途中で抜ける形" $
      clean
        [ "early(0) == \"first\" && early(1) == \"first!?\" && early(2) == \"first!\" && early(3) == \"loopx\"",
          "inArg(0) == 5 && inArg(1) == 100 && inConcat(0) == \"h123\" && inConcat(1) == \"h\"",
          "inPlace(0) == \"new\" && inPlace(1) == \"old\" && inRecv(0) == 3 && inRecv(1) == 1",
          "rep(50).len() == 51",
          "for c in mk(\"abc\").chars() { let s = mk(\"x\"); if c == 'b' { return s == \"x\"; } } false"
        ]
    it "main が返す String・別のソース" $ do
      runValgrind "fn main() -> String { let a = \"あ\".to_string(); let b = a; for i in 0..3 { if i == 1 { return a + \"い\"; } } b }" `shouldReturn` (ExitSuccess, "あい\n")
      runValgrind "fn main() -> String { let a = \"あ\".to_string(); let b = a + \"b\"; a }" `shouldReturn` (ExitSuccess, "あ\n")
      runValgrind "static N: String = String::from(\"n\"); fn main() -> String { N }" `shouldReturn` (ExitSuccess, "n\n")
    it "長く繰り返しても、使うメモリが増えない" $
      buildAndRun
        (\binPath -> (\(code, out, _) -> (code, out)) <$> readProcessWithExitCode "sh" ["-c", "ulimit -v 65536; exec \"$0\"", binPath] "")
        ("static N: String = String::from(\"" ++ replicate 60000 'a' ++ "\");\nfn f(s: String) -> String { s + \"b\" }\nfn main() -> usize { let n = 0usize; for i in 0..3000 { let s = N; s = f(s); n = n + (s + \"c\").len(); } n }")
        `shouldReturn` (ExitSuccess, "180006000\n")

  describe "String のフィールド・要素（compile・codegen）" $ do
    let fns src = (\(fs, _, is) -> [(n, i) | (n, _, i) <- fs] ++ [("main", is)]) <$> (tokenize src >>= parse >>= compileMain)
        glue src = filter (isPrefixOf ".L") . map fst <$> fns src
        calls name src = fmap (\fs -> [c | (n, is) <- fs, n == name, ICall c _ _ <- is]) (fns src)
        decls = "struct P { name: String, age: i64 } struct Q { ps: [P; 2], id: i64 } struct R { name: &String, age: i64 }\n"
    it "使う型の複製・解放の関数だけを、1つずつ加える" $ do
      glue (decls ++ "fn main() { let a = R { name: &String::new(), age: 1 }; }") `shouldBe` Left "invalid operand for &: not an lvalue: PathCall \"String\" \"new\" []"
      glue (decls ++ "static N: String = String::new(); fn main() { let a = R { name: &N, age: 1 }; let b = a; let s = N; }") `shouldBe` Right []
      glue (decls ++ "fn main() { let a = P { name: String::new(), age: 1 }; let b = P { name: String::new(), age: 1 }; }") `shouldBe` Right [".Ldrop_ty0"]
      glue (decls ++ "fn main() { let a = P { name: String::new(), age: 1 }; let b = a; }") `shouldBe` Right [".Lclone_ty0", ".Ldrop_ty1"]
      -- 含まれる型の関数（Q → [P; 2] → P）も加わる
      fmap length (glue (decls ++ "fn f(q: Q) {} fn main() {}")) `shouldBe` Right 3
    it "返す変数・一時値は複製せず、変数の一部は複製する" $ do
      let clones src = fmap (length . filter (\c -> "Lclone" `isInfixOf` c || c == ".Lbuf_clone")) (calls "_SL4main1f" (decls ++ src ++ " fn g() -> P { P { name: String::new(), age: 1 } } fn main() {}"))
      clones "fn f(p: P) -> P { p }" `shouldBe` Right 0
      clones "fn f(p: P, c: bool) -> P { if c { return p; } let q = g(); { q } }" `shouldBe` Right 0
      clones "fn f() { let p = g(); p = g(); g(); }" `shouldBe` Right 0
      clones "fn f(p: P) -> String { p.name }" `shouldBe` Right 1
      clones "fn f() { let n = g().name; }" `shouldBe` Right 1
      clones "fn f(p: P) { let q = p; let a = [p, g()]; p = q; }" `shouldBe` Right 3

  describe "String のフィールド・要素（意味論エラー）" $ do
    let decls = "struct P { name: String, log: String, tags: [String; 2], title: &str, age: i64 }\nfn mk() -> String { String::new() }\nfn mp() -> P { P { name: mk(), log: mk(), tags: [mk(), mk()], title: \"\", age: 1 } }\nfn g(s: &str) -> &str { s }\n"
        check src = tokenize (decls ++ src) >>= parse >>= compileMain
        body src = "fn main() { let p = mp(); let a = [mk(), mk()]; let r: &str = \"\"; let q = &p; " ++ src ++ " }"
        failsWith src err = (src, fmap (const ()) (check (body src))) `shouldBe` (src, Left err)
        ok src = (src, fmap (const ()) (check (body src))) `shouldBe` (src, Right ())
        outlives x = "cannot keep reference to local variable outside its block: " ++ x
        temp = "cannot keep reference to a temporary value"
    it "型" $ do
      ok "let b: [String; 2] = [mk(); 2]; let c: &[String] = &b; let d = [[mk(); 2]; 3]; let e = d[1][0] + a[0]; e.len() == 0;"
      "let b: [String; 3] = a;" `failsWith` "type mismatch: expected [String; 3], found [String; 2]"
      "let b: [String; 1] = [\"a\"];" `failsWith` "type mismatch: expected String, found &str"
      "let b = [mk(), \"a\"];" `failsWith` "type mismatch: String and &str"
      "a[0] = \"a\";" `failsWith` "type mismatch: expected String, found &str"
      fmap (const ()) (check "struct A { b: [A; 2], s: String } fn main() {}") `shouldBe` Left "recursive struct has infinite size: A"
      fmap (const ()) (check "extern \"C\" { fn f(p: P); } fn main() {}") `shouldBe` Left "type not allowed in extern function signature: P (f)"
    it "比較はできない" $ do
      "a == a;" `failsWith` "cannot compare [String; 2] (elements of type String cannot be compared)"
      "&a[..] == &a[..];" `failsWith` "cannot compare &[String] (elements of type String cannot be compared)"
      "p == p;" `failsWith` "cannot compare structs"
      ok "a[0] == a[1]; p.name < p.log; p.tags[0] == \"a\"; for t in &a { *t == \"a\"; }"
    it "解放した領域を指す値" $ do
      "let u = { let t = mp(); t.name.as_str() };" `failsWith` outlives "t"
      "let u = { let t = mp(); &t };" `failsWith` outlives "t"
      "let u = { let t = mp(); &t.tags };" `failsWith` outlives "t"
      "let u = { let t = mp(); &t.tags[0][1..] };" `failsWith` outlives "t"
      "let u = { let t = [mk()]; &t[..] };" `failsWith` outlives "t"
      "{ let t = [mk(), mk()]; r = &t[0]; }" `failsWith` outlives "t"
      "{ let t = mp(); q = &t; }" `failsWith` outlives "t"
      "let u = mp().name.as_str();" `failsWith` temp
      "let u = mp().tags[0].as_bytes();" `failsWith` temp
      "g({ mp().name.as_str() });" `failsWith` temp
      fmap (const ()) (check "fn f() -> &str { let t = mp(); &t.name } fn main() {}") `shouldBe` Left "cannot return reference to local variable: t"
      fmap (const ()) (check "fn main() -> &str { let t = mp(); t.tags[0].as_str() }") `shouldBe` Left "cannot return reference to local variable: t"
    it "近い形でも、解放した領域を指さないものは書ける" $ do
      ok "let u = { let t = mp(); &t.age }; let v = { let t = mp(); t.title }; let w = { let t = mp(); t.name }; let x = { let t = mp(); &p.name };"
      ok "g(mp().name.as_str()); mp().tags[0].len(); let n = mp().name; { let t = mp(); r = &p.name; r = t.title; }"
    it "for でたどっている String の変更は、フィールドまで見て判定する" $ do
      let over x y = "cannot modify " ++ x ++ " while iterating over " ++ y
      "for c in p.name.chars() { p.name.push(c); }" `failsWith` over "p.name" "it"
      "for c in p.name.chars() { p.name = mk(); }" `failsWith` over "p.name" "it"
      "for c in p.name.chars() { p = mp(); }" `failsWith` over "p" "p.name"
      "for c in q.name.chars() { *q = mp(); }" `failsWith` over "q" "q.name"
      "for c in q.name.chars() { (*q).name = mk(); }" `failsWith` over "q.name" "it"
      "for b in p.tags[0].as_bytes() { p.tags[1] = mk(); }" `failsWith` over "p.tags[_]" "it"
      "for c in p.tags[0].chars() { p.tags = [mk(), mk()]; }" `failsWith` over "p.tags" "p.tags[_]"
      "for c in (&a[0][1..]).chars() { a[1].push(c); }" `failsWith` over "a[_]" "it"
      "for t in &a { for c in t.chars() { *t = mk(); } }" `failsWith` over "t" "it"
      ok "for c in p.name.chars() { p.log.push(c); p.tags[0].push(c); p.tags = a; p.age = 2; q = &p; }"
      ok "for t in &a { a[0] = mk(); a = [mk(), mk()]; t.push('a'); } for c in p.title.chars() { p = mp(); } for c in p.name.chars() { let p = mp(); p = mp(); }"
    it "一時値の一部は変更できない" $ do
      "mp().name.push('a');" `failsWith` "cannot modify a temporary value"
      "mp().name = mk();" `failsWith` "cannot assign to a temporary value"

  describe "compile + codegen + gcc（String のフィールド・要素の結合テスト）" $ do
    let decls =
          "struct P { name: String, tags: [String; 2], age: i64 }\nstruct Q { id: u8, ps: [P; 2], note: String }\n"
            ++ "static NS: [String; 3] = [String::from(\"n0\"), String::new(), \"n2\".to_string()];\nstatic SP: P = P { age: 7, tags: [String::from(\"s\"); 2], name: String::from(\"sp\") };\n"
            ++ "fn mk(s: &str) -> String { s.to_string() }\nfn mp(s: &str) -> P { P { name: mk(s), tags: [mk(\"t0\"), mk(s) + \"1\"], age: 3 } }\n"
            ++ "fn show(p: &P) -> String { p.name + \"/\" + p.tags[0] + \"/\" + p.tags[1] }\nfn id(p: P) -> P { p }\n"
            ++ "fn ren(p: P, s: &str) -> P { p.name = mk(s); p.tags[0].push('!'); p }\nfn name(p: P) -> String { p.name }\nfn join(xs: &[String]) -> String { let r = mk(\"\"); for x in xs { r.push_str(x); r.push(','); } r }\n"
            ++ "fn arr(xs: [String; 2], n: i64) -> [String; 2] { if n == 0 { return xs; } [xs[1], xs[0]] }\nfn two(a: P, b: P) -> i64 { a.age + b.age }\n"
            ++ "fn litExit(n: i64) -> i64 { let a = [mk(\"a\"), { if n == 1 { return 1; } mk(\"b\") }, { if n == 2 { return 2; } mk(\"c\") }]; let p = P { name: mk(\"x\"), tags: [mk(\"y\"), { if n == 3 { return 3; } mk(\"z\") }], age: { if n == 4 { return 4; } 0 } }; let qs = [[p, { if n == 5 { return 5; } p }], [p; 2]]; a.len() as i64 + 10 }\n"
            ++ "fn argExit(n: i64) -> i64 { two(mp(\"a\"), { if n == 1 { return 100; } mp(\"b\") }) }\n"
            ++ "fn dstExit(n: i64) -> String { let a = [mp(\"a\"), mp(\"b\")]; a[{ if n == 1 { return a[0].name; } 1usize }] = mp(\"c\"); a[1].name }\n"
            -- 内側のブロックが使い終えた領域の残りを、大きさの違う作りかけの値の一部として解放しない
            ++ "struct D { x: String, y: String, u: i64, v: i64 }\n"
            ++ "fn reuseExit(n: i64) -> i64 { let r = { [mk(\"0123456789\"), mk(\"k\")][0].len() as i64 } + D { x: mk(\"a\"), y: { if n == 1 { return 1; } mk(\"b\") }, u: 3, v: 4 }.v; r }\n"
        clean bodies =
          runValgrind
            ( decls
                ++ concat ["fn t" ++ show i ++ "() -> bool {\n" ++ b ++ "\n}\n" | (i, b) <- zip [1 :: Int ..] bodies]
                ++ "fn main() -> i64 {\n"
                ++ concat ["if !t" ++ show i ++ "() { return " ++ show i ++ "; }\n" | i <- [1 .. length bodies]]
                ++ "0\n}"
            )
            `shouldReturn` (ExitSuccess, "0\n")
    it "sample/samp081-0.sl" $
      (readFile "sample/samp081-0.sl" >>= runValgrind) `shouldReturn` (ExitSuccess, "33\n")
    it "コピー・代入・自分自身の代入" $
      clean
        [ "let p = mp(\"a\"); let q = p; q.name.push('b'); q.tags[1] = mk(\"z\"); show(&p) == \"a/t0/a1\" && show(&q) == \"ab/t0/z\"",
          "let p = mp(\"a\"); p = p; p.tags = p.tags; p.tags[0] = p.tags[1]; p.name = p.tags[0] + p.name; let r = &p; *r = *r; r.name = r.name; r.tags = [r.tags[1], r.name]; show(&p) == \"a1a/a1/a1a\"",
          "let a = [mk(\"x\"), mk(\"y\")]; a = [a[1], a[0]]; let t = a[0]; a[0] = a[1]; a[1] = t; let b = a; b[0].push_str(&b[1]); join(&a) == \"x,y,\" && join(&b) == \"xy,y,\"",
          "let p = mp(\"a\"); let q = Q { id: 1, ps: [p, mp(\"b\")], note: p.name }; let r = q; q.ps[0] = q.ps[1]; r.ps[1].tags = q.ps[0].tags; q = r; show(&q.ps[1]) == \"b/t0/b1\" && show(&q.ps[0]) == \"a/t0/a1\" && q.note == \"a\" && q.id == 1"
        ]
    it "[e; N] は要素ごとに別の領域を持つ" $
      clean
        [ "let a = [mk(\"x\"); 4]; a[1].push('1'); a[3].push('3'); join(&a) == \"x,x1,x,x3,\"",
          "let a = [mp(\"p\"); 3]; a[2].name = mk(\"q\"); a[0].tags[1].push('!'); let b = [mk(\"o\"); 1]; show(&a[0]) == \"p/t0/p1!\" && show(&a[1]) == \"p/t0/p1\" && show(&a[2]) == \"q/t0/p1\" && join(&b) == \"o,\"",
          "let a = [[mk(\"x\"); 2]; 3]; a[1][1] = mk(\"y\"); join(&a[0]) == \"x,x,\" && join(&a[1]) == \"x,y,\" && join(&a[2]) == \"x,x,\""
        ]
    it "値渡し・値返しと一時値" $
      clean
        [ "let p = mp(\"a\"); let q = ren(p, \"b\"); let r = id(id(ren(q, \"c\"))); show(&p) == \"a/t0/a1\" && show(&q) == \"b/t0!/a1\" && show(&r) == \"c/t0!!/a1\" && name(p) == \"a\" && name(mp(\"d\")) == \"d\"",
          "let n = mp(\"a\").name; let t = mp(\"b\").tags; let u = mp(\"c\").tags[1]; let l = mp(\"d\").tags[1].len() + [mk(\"e\"), mk(\"fg\")][1].len(); mp(\"g\"); [mk(\"h\"); 3]; P { name: n, tags: t, age: 1 }; n == \"a\" && join(&t) == \"t0,b1,\" && u == \"c1\" && l == 4",
          "let x = arr([mk(\"a\"), mk(\"b\")], 0); let y = arr(x, 1); arr(y, 0)[0].len() == 1 && join(&x) == \"a,b,\" && join(&y) == \"b,a,\" && two(mp(\"a\"), id(mp(\"b\"))) == 6",
          "let p = { let t = mp(\"a\"); t.name.push('x'); t }; let q = if p.age == 3 { let u = p; u } else { mp(\"z\") }; let s = { let t = mp(\"b\"); t.tags[0] }; show(&q) == \"ax/t0/a1\" && s == \"t0\"",
          -- 評価されない一時値
          "let c = mk(\"1\").len() == 9 && mp(\"a\").age == 3; let d = { let x = mk(\"0123456789\").len(); mp(\"zz\").name.len() + x } > 5 && { mk(\"012345678901234567890123\").len() > 99 } && mp(\"b\").age == 3; !c && !d"
        ]
    it "ループ・途中で抜ける形" $
      clean
        [ "let n = 0usize; for i in 0..6 { let p = mp(\"ab\"); let a = [p.name, mk(\"c\")]; if i == 1 { continue; } let q = ren(p, \"x\"); if i == 4 { break; } n = n + q.tags[0].len() + a[0].len(); } n == 15",
          "let n = 0; for i in 0..5 { let a = [mk(\"a\"), { if i == 1 { continue; } mk(\"b\") }]; let p = P { name: a[0], tags: [a[1], { if i == 3 { break; } mk(\"c\") }], age: 1 }; n = n + p.age; } n == 2",
          "litExit(0) == 13 && litExit(1) == 1 && litExit(2) == 2 && litExit(3) == 3 && litExit(4) == 4 && litExit(5) == 5 && reuseExit(0) == 14 && reuseExit(1) == 1",
          "argExit(0) == 6 && argExit(1) == 100 && dstExit(0) == \"c\" && dstExit(1) == \"a\"",
          "let p = mp(\"abc\"); let log = mk(\"\"); for c in p.name.chars() { p.tags[0].push(c); if c == 'b' { break; } } for t in &p.tags { for c in t.chars() { log.push(c); } } for c in mp(\"xy\").name.chars() { log.push(c); } log == \"t0ababc1xy\""
        ]
    it "static" $
      clean
        [ "let a = NS; NS[1] = mk(\"new\"); NS[0].push('!'); let b = NS; NS = [mk(\"z\"); 3]; join(&a) == \"n0,,n2,\" && join(&b) == \"n0!,new,n2,\" && join(&NS) == \"z,z,z,\"",
          "let p = SP; SP.name = mk(\"q\"); SP.tags[1].push('2'); let q = SP; SP = id(p); show(&p) == \"sp/s/s\" && show(&q) == \"q/s/s2\" && SP.age == 7 && show(&SP) == \"sp/s/s\""
        ]
    it "非公開のフィールドを持つ、別のソースの構造体" $
      withSystemTempDirectory "simplang-test" $ \dir -> do
        writeFile (dir </> "lib.sl") "pub struct C { key: String, pub val: [String; 2] }\npub fn make(k: &str) -> C { C { key: k.to_string(), val: [String::from(\"v\"); 2] } }\npub fn key(c: &C) -> String { c.key }"
        writeFile (dir </> "main.sl") "import \"lib.sl\";\nfn main() -> String { let a = make(\"k\"); let b = a; b.val[0].push('w'); let cs = [a, b]; a = cs[1]; key(&a) + a.val[0] + cs[0].val[0] }"
        build (BuildOpts [dir </> "main.sl"] (dir </> "out") Link (Just dir)) `shouldReturn` Right ()
        runValgrindOn (dir </> "out") `shouldReturn` (ExitSuccess, "kvwv\n")

  describe "発散型（compile・codegen）" $ do
    let compileSource src = tokenize src >>= parse >>= compileMain
        mainInstrs src = (\(_, _, instrs) -> instrs) <$> compileSource src
        retOf body = (\(fns, _, _) -> [ty | (_, ty, _) <- fns]) <$> compileSource ("fn f(c: bool) -> i64 {\n" ++ body ++ "\n}\nfn main() {}")
    it "抜ける分岐は値を積まない" $
      mainInstrs "fn main() -> i64 { if true { 1 } else { return 2; } }"
        `shouldBe` Right [Push 1, JmpIfZero ".Lif_next2", Push 1, Jmp ".Lif_end1", Label ".Lif_next2", Push 2, Jmp ".Lfn_end0", Label ".Lif_end1", Label ".Lfn_end0"]
    it "必ず抜ける本体には、末尾の値を作らない" $
      mainInstrs "fn main() -> i64 { return 1; }" `shouldBe` Right [Push 1, Jmp ".Lfn_end0", Label ".Lfn_end0"]
    it "必ず抜ける文・式" $
      mapM_
        (\body -> retOf body `shouldBe` Right [TyInt Signed W64])
        [ "return 1;",
          "return 1; ()",
          "return 1; 2",
          "{ return 1; }",
          "{ { return 1; } }",
          "{ return 1; };",
          "return 1; let y = 2;",
          "if c { return 1; } else { return 2; }",
          "if c { return 1; } else if !c { return 2; } else { return 3; }",
          "if c { return 1; } else { return 2; };",
          "if { return 1; } { }; ",
          "let x: bool = { return 1; };",
          "let x = { return 1; };",
          "let x = 1; x = { return 1; };",
          "let a = [1, 2]; a[{ return 1; }] = 3;",
          "let x = { return 1; } && c;",
          "let x = f({ return 1; }) + 1;",
          "while { return 1; } {};",
          "for i in 0..{ return 1; } {};"
        ]
    it "if の型は、抜けない分岐だけで決まる" $
      mapM_
        (\(value, ty) -> retOf ("let x = " ++ value ++ "; let y: " ++ ty ++ " = x; 1") `shouldBe` Right [TyInt Signed W64])
        [ ("if c { 1 } else { return 2; }", "i64"),
          ("if c { return 2; } else { 1i32 }", "i32"),
          ("if c { return 2; } else if !c { 'a' } else { return 3; }", "char"),
          ("if c { [1, 2] } else { return 2; }", "[i64; 2]"),
          ("if c { [1, 2] } else if !c { return 2; } else { [3u8, 4] }", "[u8; 2]"),
          ("if c { \"a\" } else { return 2; }", "&str"),
          ("{ return 1; }", "()")
        ]

  describe "発散型（意味論エラー）" $ do
    let body `failsWith` msg =
          fmap (const ()) (tokenize ("fn f(c: bool) -> i64 {\n" ++ body ++ "\n}\nfn main() {}") >>= parse >>= compileMain) `shouldBe` Left msg
    it "必ず抜けるとは限らない本体は、末尾の値が要る" $
      mapM_
        (`failsWith` "type mismatch: expected i64, found ()")
        [ "if c { return 1; }",
          "if c { return 1; } else { }",
          "if c { return 1; } else if !c { return 2; }",
          "while true { return 1; }",
          "for i in 0..1 { return 1; }",
          "c && { return 1; };",
          "c || { return 1; };"
        ]
    it "抜けた後に書いた末尾式も検査する" $
      "return 1; true" `failsWith` "type mismatch: expected i64, found bool"
    it "抜ける分岐の return の値・ほかの分岐の型は検査する" $ do
      "let x = if c { 1 } else { return true; }; x" `failsWith` "type mismatch: expected i64, found bool"
      "let x: i64 = if c { true } else { return 1; }; x" `failsWith` "type mismatch: expected i64, found bool"
    it "値を返さない式の添字・部分スライス・ループの外の break" $ do
      "let x = { return 1; }[0]; 1" `failsWith` "cannot index into a value of type ()"
      "let x = &{ return 1; }[0..1]; 1" `failsWith` "cannot slice a value of type ()"
      "let x: i64 = { break; }; 1" `failsWith` "break used outside loop"

  describe "compile + codegen + gcc（発散型の結合テスト）" $ do
    it "sample/samp082-0.sl" $
      (readFile "sample/samp082-0.sl" >>= compileSourceAndRun) `shouldReturn` "-8"
    it "式の途中（操作スタックに値が残る位置）の if で、先・後・途中の分岐が抜ける" $
      compileSourceAndRun
        ( "fn add(a: i64, b: i64, c: i64) -> i64 { a * 100 + b * 10 + c }\n"
            ++ "fn f(n: i64) -> i64 { 1 + add(1, if n == 0 { return 7; } else { add(0, 0, 2) }, 3) }\n"
            ++ "fn g(n: i64) -> i64 { 1 + add(1, if n == 0 { add(0, 0, 2) } else { return add(0, 0, 8); }, 3) }\n"
            ++ "fn h(n: i64) -> i64 { 1 + add(1, if n == 0 { 4 } else if n == 1 { return 9; } else { 5 }, 3) }\n"
            ++ "fn main() -> bool { f(0) == 7 && f(1) == 124 && g(0) == 124 && g(1) == 8 && h(0) == 144 && h(1) == 9 && h(2) == 154 }"
        )
        `shouldReturn` "true"
    it "式の途中の break・continue" $
      compileSourceAndRun "fn main() -> i64 { let t = 0; for i in 0..10 { t = t + 10 * (1 + if i == 2 { continue; } else if i == 5 { break; } else { i }); } t }" `shouldReturn` "120"
    it "スライス・&str・配列・構造体・フィールド・要素" $
      compileSourceAndRun
        ( "struct P { x: i64, y: [i64; 2] }\n"
            ++ "fn s(c: bool) -> &str { let t = if c { \"abc\" } else { return \"z\"; }; t }\n"
            ++ "fn a(c: bool) -> [i64; 2] { let t = if c { return [7, 8]; } else { [1, 2] }; t }\n"
            ++ "fn p(c: bool) -> P { if c { return P { x: 1, y: [2, 3] }; } else { return P { x: 4, y: a(c) }; } }\n"
            ++ "fn q(c: bool) -> i64 { let v = P { x: if c { 5 } else { return 6; }, y: [1, if c { 2 } else { return 0; }] }; v.x + v.y[1] }\n"
            ++ "fn l(x: &[i64], c: bool) -> usize { let t: &[i64] = if c { x } else { return 9; }; t.len() }\n"
            ++ "fn main() -> bool { let w = [1, 2, 3]; s(true) == \"abc\" && s(false) == \"z\" && a(true) == [7, 8] && a(false) == [1, 2] && p(true).y[1] == 3 && p(false).y[1] == 2 && q(true) == 7 && q(false) == 6 && l(&w, true) == 3 && l(&w, false) == 9 }"
        )
        `shouldReturn` "true"
    it "main の中の return" $
      compileSourceAndRun "fn main() -> i64 { let x = 1 + if 1 == 2 { 3 } else { return 5; }; x }" `shouldReturn` "5"
    it "String を持つ変数・作りかけの値があるときに抜けても、漏れや二重の解放が無い" $
      runValgrind
        ( "struct N { a: String, b: String }\nfn mk(s: &str) -> String { s.to_string() }\n"
            ++ "fn f(n: i64) -> String { let a = mk(\"a\"); let b = if n == 0 { mk(\"b\") } else if n == 1 { return a; } else { return mk(\"c\") + a.as_str(); }; a = if n == 0 { b } else { return b; }; a + \"!\" }\n"
            ++ "fn g(n: i64) -> String { let k = mk(\"k\"); if n == 0 { return k; } else { let j = mk(\"j\"); return j; } }\n"
            ++ "fn h(n: i64) -> N { let v = N { a: mk(\"x\"), b: if n == 0 { mk(\"y\") } else { return N { a: mk(\"p\"), b: mk(\"q\") }; } }; v }\n"
            ++ "fn l() -> String { let r = mk(\"\"); for i in 0..4 { let t = mk(\"t\") + if i == 1 { continue; } else if i == 3 { break; } else { \"u\" }; r.push_str(&t); } return r; }\n"
            ++ "fn main() -> String { f(0) + f(1).as_str() + f(2).as_str() + g(0).as_str() + g(1).as_str() + h(0).b.as_str() + h(1).b.as_str() + l().as_str() }"
        )
        `shouldReturn` (ExitSuccess, "b!acakjyqtutu\n")

  describe "enum・match（字句・構文）" $ do
    let parseSrc src = tokenize src >>= parse
        mainTail src = (\p -> [e | FnDecl _ "main" _ _ (_, e) <- progFns p]) <$> parseSrc ("fn main() {\n" ++ src ++ "\n}")
        arm pats e = (pats, ([], e))
        a = PVariant "C" "A" []
        b = PVariant "C" "B" []
    it "定義（pub・末尾の ,）" $
      fmap progEnums (parseSrc "enum C { A, B }\npub enum D { X, }") `shouldBe` Right [EnumDecl Private "C" [("A", []), ("B", [])], EnumDecl Public "D" [("X", [])]]
    it "値は条件式の中にも書ける" $
      mainTail "if c == C::A { }" `shouldBe` Right [If [(Eq (Var "c") (PathVar "C" "A"), ([], UnitLit))] Nothing]
    it "match（, の有無・|・_・ブロックの腕）" $ do
      mainTail "match c { C::A => 1, C::B => 2, }" `shouldBe` Right [Match (Var "c") [arm [a] (Lit 1), arm [b] (Lit 2)]]
      mainTail "match c { C::A | C::B => { 1 } _ => { 2 }, }" `shouldBe` Right [Match (Var "c") [arm [a, b] (Lit 1), arm [PWild] (Lit 2)]]
      mainTail "match c { C::A => if x { 1 } else { 2 } C::B => match d { _ => 3 } }"
        `shouldBe` Right [Match (Var "c") [arm [a] (If [(Var "x", ([], Lit 1))] (Just ([], Lit 2))), arm [b] (Match (Var "d") [arm [PWild] (Lit 3)])]]
    it "文の位置の match は ; を省略できる" $
      (\p -> [length ss | FnDecl _ "main" _ _ (ss, _) <- progFns p]) <$> parseSrc "fn main() { match c { _ => () } match c { _ => 1 }; let x = match c { _ => 1 }; x }" `shouldBe` Right [3]
    it "誤った構文" $
      mapM_
        (\(src, msg) -> mainTail src `shouldBe` Left msg)
        [ ("let x = match c { Red => 1 };", "expected pattern (Enum::Variant or _), got: Red"),
          ("let x = match c { 1 => 1 };", "expected pattern (Enum::Variant or _), got: TInt 1"),
          ("let x = match c { C::A => 1 C::B => 2 };", "expected ',' or '}' after match arm, got: TIdent \"C\""),
          ("let x = match P { x: 1 } { _ => 1 };", "struct literal is not allowed in condition (surround it with parentheses)"),
          ("let x = C::;", "expected name after C::"),
          ("let match = 1;", "expected identifier, got: TMatch")
        ]
    it "誤った定義" $ do
      parseSrc "enum E { }" `shouldBe` Left "empty enum is not supported: E"
      parseSrc "enum i64 { A }" `shouldBe` Left "cannot redefine built-in type: i64"

  describe "enum・match（compile）" $ do
    let mainInstrs src = (\(_, _, instrs) -> instrs) <$> (tokenize ("enum C { A, B, D }\n" ++ src) >>= parse >>= compileMain)
    it "値はタグで、対象は1回だけ評価し、最後の腕は比べない" $
      mainInstrs "fn main() -> i64 { match C::B { C::A => 10, C::B => 20, C::D => 30 } }"
        `shouldBe` Right
          [ Push 1,
            Store W32 (-4),
            Load W32 (-4),
            Push 0,
            ICmpEq,
            JmpIfZero ".Lif_next2",
            Push 10,
            Jmp ".Lif_end1",
            Label ".Lif_next2",
            Load W32 (-4),
            Push 1,
            ICmpEq,
            JmpIfZero ".Lif_next3",
            Push 20,
            Jmp ".Lif_end1",
            Label ".Lif_next3",
            Push 30,
            Label ".Lif_end1",
            Label ".Lfn_end0"
          ]
    it "const・static の初期値と配列の長さ" $
      (cmStatics <$> (tokenize "enum C { A, B, D }\nconst K: C = C::D;\nconst N: usize = C::D as usize + 1;\nstatic S: C = K;\nstatic T: [C; N] = [C::B, C::A, K];\nstatic E: [bool; C::B as usize] = [K == C::D];" >>= parse >>= compile testModule noImports))
        `shouldBe` Right
          [ ("_SL4main1S", 4, [SVal W32 (SInt 2)]),
            ("_SL4main1T", 4, [SVal W32 (SInt 1), SVal W32 (SInt 0), SVal W32 (SInt 2)]),
            ("_SL4main1E", 4, [SVal W32 (SInt 1)])
          ]

  describe "enum・match（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        decls = "enum C { A, B, D }\nenum L { A, B }\nstruct P { x: i64 }\n"
        body `failsWith` msg = compileSource (decls ++ "fn f(c: C, p: &C) -> i64 {\n" ++ body ++ "\n}\nfn main() {}") `shouldBe` Left msg
        item `declFails` msg = compileSource (decls ++ item ++ "\nfn main() {}") `shouldBe` Left msg
    it "網羅性" $ do
      "match c { C::A => 1 }" `failsWith` "non-exhaustive patterns: C::B, C::D not covered"
      "match p { C::A | C::B => 1 }" `failsWith` "non-exhaustive patterns: C::D not covered"
      "match c { }" `failsWith` "non-exhaustive patterns: C::A, C::B, C::D not covered"
    it "到達しないパターン" $ do
      "match c { C::A => 1, C::A => 2, _ => 3 }" `failsWith` "unreachable pattern: C::A"
      "match c { C::A | C::A => 1, _ => 3 }" `failsWith` "unreachable pattern: C::A"
      "match c { _ => 1, C::A => 2 }" `failsWith` "unreachable pattern: C::A"
      "match c { C::A | C::B | C::D => 1, _ => 2 }" `failsWith` "unreachable pattern: _"
      "match c { _ | _ => 2 }" `failsWith` "unreachable pattern: _"
    it "パターン・値の enum と列挙子" $ do
      "match c { L::A => 1, _ => 2 }" `failsWith` "type mismatch: expected C, found L"
      "match c { C::X => 1, _ => 2 }" `failsWith` "no variant named X for enum C"
      "let x = C::X; 1" `failsWith` "no variant named X for enum C"
      "let x = Z::A; 1" `failsWith` "undeclared enum: Z"
      "let x = P::A; 1" `failsWith` "undeclared enum: P"
      "let x: [i64; C::X as usize] = [1]; 1" `failsWith` "no variant named X for enum C"
      "let x: C = L::A; 1" `failsWith` "type mismatch: expected C, found L"
      "let x = C { x: 1 }; 1" `failsWith` "expected struct, found enum: C"
      "let x = C::A(1); 1" `failsWith` "wrong number of values for C::A: expected 0, found 1"
    it "対象にできる型" $ do
      "match 1 { _ => 1 }" `failsWith` "cannot match on a value of type i64 (only enums are supported)"
      "let q = &p; match q { _ => 1 }" `failsWith` "cannot match on a value of type &&C (only enums are supported)"
    it "腕の型" $ do
      "match c { C::A => 1, _ => true }" `failsWith` "type mismatch: expected i64, found bool"
      "let x = match c { C::A => 1i32, _ => 1i64 }; 1" `failsWith` "type mismatch: i32 and i64"
      "match c { _ => 1 } let y = 1; y" `failsWith` "type mismatch: expected (), found integer literal"
    it "比較・変換" $ do
      "if c < C::A { } 1" `failsWith` "enums can only be compared with == and !="
      "if c == L::A { } 1" `failsWith` "type mismatch: C and L"
      "if c == 1 { } 1" `failsWith` "type mismatch: expected C, found integer literal"
      "let x = c + 1; 1" `failsWith` "type mismatch: expected C, found arithmetic expression"
    it "必ず抜ける match だけが、末尾の値を省ける" $ do
      compileSource (decls ++ "fn f(c: C) -> i64 { match c { C::A => { return 1; } _ => { return 2; } } }\nfn g(c: C) -> i64 { match c { C::A => { return 1; } _ => { return 2; } }; }\nfn main() {}") `shouldBe` Right ()
      "match c { C::A => { return 1; } _ => { } }" `failsWith` "type mismatch: expected i64, found ()"
    it "定義の重複" $ do
      "enum E { A, A }" `declFails` "variant already declared: A (E)"
      "enum C { X }" `declFails` "enum already declared: C"
      "enum P { X }" `declFails` "name already declared: P"
    it "書けない場所" $ do
      "extern \"C\" { fn f(c: C); }" `declFails` "type not allowed in extern function signature: C (f)"
      "extern \"C\" { fn f() -> C; }" `declFails` "type not allowed in extern function signature: C (f)"
      "pub fn g(c: &C) {}" `declFails` "private enum in public interface: C (g)"
      compileSource "enum C { A }\nfn main() -> C { C::A }" `shouldBe` Left "invalid return type for main: C"

  describe "compile + codegen + gcc（enum・match の結合テスト）" $ do
    it "sample/samp083-0.sl" $
      (readFile "sample/samp083-0.sl" >>= compileSourceAndRun) `shouldReturn` "15"
    it "対象を1回だけ評価し、入れ子・ループ・途中で抜ける形が動く" $
      compileSourceAndRun
        ( "enum C { A, B, D }\nstatic N: i64 = 0;\nfn next() -> C { N = N + 1; if N == 1 { C::A } else if N == 2 { C::B } else { C::D } }\n"
            ++ "fn two(a: C, b: C) -> i64 { match a { C::A => match b { C::A => 1, _ => 2 }, C::B => { match b { C::D => { return 3; } _ => 4 } } C::D => 5 } }\n"
            ++ "fn loops() -> i64 { let t = 0; for i in 0..9 { t = t * 10 + match next() { C::A => { continue; } C::B => 7, C::D => { break; } }; } t }\n"
            ++ "fn main() -> bool { loops() == 7 && N == 3 && two(C::A, C::A) == 1 && two(C::A, C::D) == 2 && two(C::B, C::D) == 3 && two(C::B, C::A) == 4 && 1 + two(C::D, C::A) == 6 }"
        )
        `shouldReturn` "true"
    it "フィールド・要素・ポインタ・static・const・比較・変換" $
      compileSourceAndRun
        ( "enum C { A, B, D }\nstruct P { t: u8, c: C, u: u8, cs: [C; 2] }\nconst K: C = C::D;\nstatic S: C = C::B;\nstatic T: [P; 2] = [P { t: 1, c: C::D, u: 2, cs: [C::A, K] }; 2];\n"
            ++ "fn set(p: &C, c: C) { *p = c; }\nfn many(a: i64, b: i64, c: i64, d: i64, e: i64, f: i64, x: C, y: C) -> i64 { x as i64 * 10 + y as i64 }\n"
            ++ "fn main() -> bool { set(&S, K); set(&T[1].cs[0], C::B); let a = [C::A, C::B]; let b = a; b[1] = C::D; let s: &[C] = &a;\n"
            ++ "S == C::D && T[1].cs == [C::B, C::D] && T[0].cs != T[1].cs && T[0].c == K && T[1].u == 2 && a != b && s != &b && a[1] as u8 == 1u8 && (C::D as usize) < 3 && many(1, 2, 3, 4, 5, 6, C::D, C::B) == 21 && &S != &T[0].c }"
        )
        `shouldReturn` "true"
    it "配列・構造体・&str を返す match" $
      compileSourceAndRun
        ( "enum C { A, B }\nstruct P { x: i64, y: [i64; 2] }\nfn p(c: C) -> P { match c { C::A => P { x: 1, y: [2, 3] }, C::B => { return P { x: 4, y: [5, 6] }; } } }\n"
            ++ "fn name(c: &C) -> &str { match c { C::A => \"a\", C::B => \"bb\" } }\n"
            ++ "fn main() -> bool { let c = C::B; let a = match c { C::A => [1, 2], C::B => [3u8, 4] }; let s: &[u8] = match c { C::A => &a[..1], C::B => &a }; a = match c { C::B => [a[1], a[0]], _ => a };\n"
            ++ "p(C::A).y[1] == 3 && p(c).x == 4 && name(&c) == \"bb\" && s.len() == 2 && a == [4, 3] && a == match c { _ => [4, 3] } }"
        )
        `shouldReturn` "true"
    it "String を返す match に、誤りも解放漏れも無い" $
      runValgrind
        ( "enum C { A, B, D }\nstruct N { s: String, c: C }\nfn mk(s: &str) -> String { s.to_string() }\nfn kind(s: &String) -> C { if s.len() == 1 { C::A } else if s.len() == 2 { C::B } else { C::D } }\n"
            ++ "fn f(s: &str) -> String { let n = N { s: mk(s), c: kind2(mk(s)) }; let r = match n.c { C::A => n.s, C::B => { let t = mk(\"t\"); t + n.s.as_str() } C::D => { return n.s; } }; match kind2(mk(s)) { C::A => { r.push('!'); } _ => { r = mk(\"z\") + r.as_str(); } } r }\n"
            ++ "fn kind2(s: String) -> C { kind(&s) }\n"
            ++ "fn main() -> String { let o = mk(\"\"); o.push_str(f(\"x\").as_str()); o.push_str(f(\"yy\").as_str()); o.push_str(f(\"www\").as_str()); o }\n"
        )
        `shouldReturn` (ExitSuccess, "x!ztyywww\n")
    it "pub enum と、別々のソースの同名の enum" $ do
      let lib = ("a.sl", "pub enum C { A, B }\nenum Hid { X, Y }\npub struct P { pub c: C, h: Hid }\npub static LAST: C = C::B;\npub fn make() -> P { P { c: C::B, h: Hid::Y } }\npub fn num(p: &P) -> i64 { match p.h { Hid::X => 1, Hid::Y => 2 } }\n")
          other = ("b.sl", "import \"a.sl\";\npub enum D { Z }\npub fn via() -> C { C::A }\n")
          buildIn srcs = withSources srcs $ \dir -> do
            r <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
            case r of
              Left e -> pure (Left (drop (length dir + 1) e))
              Right () -> Right <$> readProcess (dir </> "prog") [] ""
      buildIn [lib, ("main.sl", "import \"a.sl\";\nenum Hid { Q }\nstatic T: [i64; C::B as usize + 1] = [5, 6];\nfn main() -> i64 { let p = make(); let n = match p.c { C::A => 1, C::B => T[1] }; if LAST == p.c && Hid::Q == Hid::Q { n * 10 + num(&p) } else { 0 } }")]
        `shouldReturn` Right "62\n"
      buildIn [lib, other, ("main.sl", "import \"b.sl\";\nenum C { A }\nfn main() -> i64 { match via() { _ => 3 } }")] `shouldReturn` Right "3\n"
      buildIn [lib, other, ("main.sl", "import \"b.sl\";\nenum C { A }\nfn main() -> i64 { match via() { C::A => 3 } }")] `shouldReturn` Left "main.sl: type mismatch: expected a::C, found C"
      buildIn [lib, ("main.sl", "import \"a.sl\";\nenum C { A }\nfn main() {}")] `shouldReturn` Left "main.sl: enum already declared in imported file: C"
      buildIn [lib, ("main.sl", "import \"a.sl\";\nfn main() { let h = Hid::X; }")] `shouldReturn` Left "main.sl: undeclared enum: Hid"

  describe "値を持つ enum・match（字句・構文）" $ do
    let parseSrc src = tokenize src >>= parse
        mainTail src = (\p -> [e | FnDecl _ "main" _ _ (_, e) <- progFns p]) <$> parseSrc ("fn main() {\n" ++ src ++ "\n}")
    it "定義" $
      fmap progEnums (parseSrc "enum S { C(i64), R(&S, [u8; 2],), E }")
        `shouldBe` Right [EnumDecl Private "S" [("C", [TyInt Signed W64]), ("R", [TPtr (TStruct "S"), TArray (TyInt Unsigned W8) (Lit 2)]), ("E", [])]]
    it "値とパターン" $
      mainTail "match S::C(1) { S::C(_) | S::E => 1, S::R(x, _,) => 2 }"
        `shouldBe` Right [Match (PathCall "S" "C" [Lit 1]) [([PVariant "S" "C" [Nothing], PVariant "S" "E" []], ([], Lit 1)), ([PVariant "S" "R" [Just "x", Nothing]], ([], Lit 2))]]
    it "誤った構文" $ do
      parseSrc "enum S { C(), E }" `shouldBe` Left "empty parentheses after variant: C"
      parseSrc "enum S { C(i64 }" `shouldBe` Left "expected ',' or ')', got: TRBrace"
      mapM_
        (\(pat, msg) -> mainTail ("let x = match s { " ++ pat ++ " => 1 };") `shouldBe` Left msg)
        [ ("S::C()", "empty parentheses after variant: S::C"),
          ("S::C(K::A)", "nested patterns are not supported"),
          ("S::C(5)", "expected variable or _ in pattern, got: TInt 5"),
          ("S::C(..)", "expected variable or _ in pattern, got: TDotDot"),
          ("&S::C(x)", "expected pattern (Enum::Variant or _), got: TAmp")
        ]

  describe "値を持つ enum・match（compile）" $ do
    it "static の配置は、列挙子ごとにタグの後ろへ並べ、最も大きいものに合わせる" $
      (cmStatics <$> (tokenize "enum S { A(u8, i64), T(String), E }\nstatic X: [S; 3] = [S::A(7, 9), S::T(\"ab\".to_string()), S::E];" >>= parse >>= compile testModule noImports))
        `shouldBe` Right
          [ ( "_SL4main1X",
              8,
              [SVal W32 (SInt 0), SVal W8 (SInt 7), SPad 3, SVal W64 (SInt 9), SPad 16]
                ++ [SVal W32 (SInt 1), SPad 4, SVal W64 (SStr [97, 98]), SVal W64 (SInt 2), SVal W64 (SInt 0)]
                ++ [SVal W32 (SInt 2), SPad 28]
            )
          ]
    it "対象は写さず、取り出す値だけを読む" $
      ((\(_, _, instrs) -> instrs) <$> (tokenize "enum S { A([i64; 9]), B(i64) }\nfn main() -> i64 { let s = S::B(5); match s { S::B(x) => x, _ => 0 } }" >>= parse >>= compileMain))
        `shouldBe` Right
          [ Push 1,
            Store W32 (-80),
            Push 5,
            Store W64 (-72),
            LoadAddr (-80),
            Store W64 (-88),
            Load W64 (-88),
            LoadInd W32,
            IZext32,
            Push 1,
            ICmpEq,
            JmpIfZero ".Lif_next2",
            Load W64 (-88),
            Push 8,
            IAdd W64,
            LoadInd W64,
            Store W64 (-96),
            Load W64 (-96),
            Jmp ".Lif_end1",
            Label ".Lif_next2",
            Push 0,
            Label ".Lif_end1",
            Label ".Lfn_end0"
          ]

  describe "値を持つ enum・match（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        decls = "enum S { C(i64), R(i64, i64), T(String), E }\nenum K { A, B }\nstatic G: S = S::E;\nconst Q: i64 = 1;\nstruct P { x: i64 }\nfn mk() -> S { S::E }\n"
        body `failsWith` msg = compileSource (decls ++ "fn f(s: S, p: &S) -> i64 {\n" ++ body ++ "\n}\nfn main() {}") `shouldBe` Left msg
        item `declFails` msg = compileSource (decls ++ item ++ "\nfn main() {}") `shouldBe` Left msg
    it "値の個数と型" $ do
      "let t = S::R(1); 0" `failsWith` "wrong number of values for S::R: expected 2, found 1"
      "let t = S::C; 0" `failsWith` "wrong number of values for S::C: expected 1, found 0"
      "let t = S::E(1); 0" `failsWith` "wrong number of values for S::E: expected 0, found 1"
      "let t = S::E(); 0" `failsWith` "empty parentheses after variant: S::E"
      "let t = S::Z(1); 0" `failsWith` "no variant named Z for enum S"
      "let t = S::C(true); 0" `failsWith` "type mismatch: expected i64, found bool"
      "let t = S::T(\"a\"); 0" `failsWith` "type mismatch: expected String, found &str"
      "let t: S = K::A; 0" `failsWith` "type mismatch: expected S, found K"
      "let t: K = S::E; 0" `failsWith` "type mismatch: expected K, found S"
      "S::C(1)" `failsWith` "type mismatch: expected i64, found S"
      "let t = S { x: 1 }; 0" `failsWith` "expected struct, found enum: S"
    it "パターンの値の個数と変数" $ do
      "match s { S::R(w) => w, _ => 0 }" `failsWith` "wrong number of values in pattern S::R: expected 2, found 1"
      "match s { S::C => 1, _ => 0 }" `failsWith` "wrong number of values in pattern S::C: expected 1, found 0"
      "match s { S::E(x) => 1, _ => 0 }" `failsWith` "wrong number of values in pattern S::E: expected 0, found 1"
      "match K::A { K::A(x) => 1, _ => 0 }" `failsWith` "wrong number of values in pattern K::A: expected 0, found 1"
      "match s { S::R(x, x) => 1, _ => 0 }" `failsWith` "variable bound more than once in pattern: x"
      "match s { S::C(x) | S::E => 1, _ => 0 }" `failsWith` "cannot bind values in a pattern with |: x"
      "match s { S::C(G) => 1, _ => 0 }" `failsWith` "cannot shadow global: G"
      "match s { S::C(Q) => 1, _ => 0 }" `failsWith` "cannot shadow global: Q"
      "match s { S::C(x) => 1, _ => x }" `failsWith` "undeclared variable: x"
    it "ポインタの対象からは、ポインタを取り出す" $ do
      "match p { S::C(x) => x, _ => 0 }" `failsWith` "type mismatch: expected i64, found &i64"
      "match &s { S::C(x) => x, _ => 0 }" `failsWith` "type mismatch: expected i64, found &i64"
      "match s { S::C(x) => *x, _ => 0 }" `failsWith` "type mismatch: expected &i64, found i64"
    it "網羅性" $ do
      "match s { S::C(x) => 1, S::E => 2 }" `failsWith` "non-exhaustive patterns: S::R, S::T not covered"
      "match s { S::C(x) => 1, S::C(y) => 2, _ => 3 }" `failsWith` "unreachable pattern: S::C"
      "match s { K::A => 1, _ => 3 }" `failsWith` "type mismatch: expected S, found K"
    it "比較・変換・演算・フィールド" $ do
      "if s == S::E { } 0" `failsWith` "cannot compare enums with values: S"
      "if s < s { } 0" `failsWith` "cannot compare enums with values: S"
      "if [S::E] == [S::E] { } 0" `failsWith` "cannot compare enums with values: S"
      "s as i64" `failsWith` "invalid cast: cannot cast S to i64"
      "s.x" `failsWith` "no field named x in S"
      "let t = &S::E; 0" `failsWith` "invalid operand for &: not an lvalue: PathVar \"S\" \"E\""
    it "定義" $ do
      "enum L { N(i64, L), X }" `declFails` "recursive enum has infinite size: L"
      "struct A { l: L }\nenum L { N(A), X }" `declFails` "recursive struct has infinite size: A"
      "enum L { N(Foo), X }" `declFails` "unsupported type: Foo"
      "enum L { N(i64), N }" `declFails` "variant already declared: N (L)"
      "pub enum L { N(&P), X }" `declFails` "private struct in public interface: P (L::N)"
      "enum L { N([u8; 9223372036854775807]), X }" `declFails` "type too large: L is 9223372036854775812 bytes (maximum is 9223372036854775807)"
    it "書けない場所" $ do
      "const H: S = S::E;" `declFails` "invalid type for constant: H"
      "const H: i64 = S::E;" `declFails` "type mismatch: expected i64, found S"
      "static H: S = mk();" `declFails` "initializer of H is not a constant expression"
      "static H: S = S::C(Q + if true { 1 } else { 2 });" `declFails` "initializer of H is not a constant expression"
      "static H: S = K::A;" `declFails` "type mismatch: expected S, found K"
      "extern \"C\" { fn g(s: S); }" `declFails` "type not allowed in extern function signature: S (g)"
      compileSource "enum S { C(i64) }\nfn main() -> S { S::C(1) }" `shouldBe` Left "invalid return type for main: S"

  describe "compile + codegen + gcc（値を持つ enum・match の結合テスト）" $ do
    it "sample/samp084-0.sl" $
      (readFile "sample/samp084-0.sl" >>= compileSourceAndRun) `shouldReturn` "42"
    it "いろいろな大きさの値・値渡し・値返し・フィールド・要素・static" $
      compileSourceAndRun
        ( "enum K { A, B }\nenum In { X(i32), Y, Z(u8, K) }\nstruct P { a: u8, e: E, b: u8 }\nenum E { A(u8, i64, u8), B(&str, [i32; 3]), D(K, &[i64]), G(In, bool), U((), char), N }\n"
            ++ "static ST: [E; 3] = [E::B(\"st\", [1, 2, 3]), E::N, E::G(In::Z(4, K::B), true)];\n"
            ++ "fn num(e: E) -> i64 { let r = match e { E::A(a, b, c) => a as i64 + b * 10 + c as i64 * 100, E::B(s, t) => s.len() as i64 * 10 + t[2] as i64, E::D(k, s) => s[1] + if k == K::B { 100 } else { 0 }, E::G(i, b) => { let n = match i { In::X(v) => v as i64, In::Y => 50, In::Z(u, k) => u as i64 + k as i64 }; if b { n } else { 0 - n } } E::U(_, c) => c as i64, E::N => -1 }; e = E::N; r }\n"
            ++ "fn mk(i: i64) -> E { if i == 0 { E::A(1, 2, 3) } else { match K::A { _ => E::G(In::X(7), i == 1) } } }\n"
            ++ "fn set(p: &E, e: E) { *p = e; }\n"
            ++ "fn main() -> bool { let xs = [5, 6]; let p = P { a: 1, e: mk(0), b: 2 }; let q = p; set(&q.e, E::U((), 'A')); let a = [E::N; 3]; a[1] = p.e; a[2] = E::D(K::B, &xs); set(&ST[1], a[2]);\n"
            ++ "num(p.e) == 321 && num(q.e) == 65 && q.a + q.b == 3 && num(a[0]) == -1 && num(a[1]) == 321 && num(a[2]) == 106 && num(mk(1)) == 7 && num(mk(2)) == -7 && num(ST[0]) == 23 && num(ST[1]) == 106 && num(ST[2]) == 5 && num(E::G(In::Y, true)) == 50 }"
        )
        `shouldReturn` "true"
    it "値の対象は複製を、ポインタの対象は中を指すポインタを取り出す" $
      compileSourceAndRun
        ( "enum E { A(i64, [i64; 2]), N }\nstruct B { es: [E; 2] }\nstatic CNT: usize = 0;\nfn at() -> usize { CNT = CNT + 1; 1 }\nfn sum(e: &E) -> i64 { match e { E::A(x, y) => *x + y[0] * 10 + y[1] * 100, E::N => 0 } }\n"
            ++ "fn main() -> bool { let b = B { es: [E::N, E::A(1, [2, 3])] }; match b.es[at()] { E::A(x, y) => { x = 9; y[0] = 9; } E::N => { } } let r1 = sum(&b.es[1]);\n"
            ++ "match &b.es[at()] { E::A(x, y) => { *x = 4; y[1] = 5; } _ => { } } let r2 = sum(&b.es[1]); let p = &b.es[1]; match *p { E::A(x, _) => { let x = x + 1; r2 = r2 * 10 + x; } _ => { } }\n"
            ++ "r1 == 321 && r2 == 5245 && CNT == 2 }"
        )
        `shouldReturn` "true"
    it "ポインタを経由して自分自身を指す enum" $
      compileSourceAndRun
        ( "enum L { Cons(i64, &L), Nil }\nenum T { Node(&T, &T), Leaf(i64) }\nstatic L0: L = L::Nil;\nstatic L1: L = L::Cons(4, &L0);\nfn sum(l: &L) -> i64 { match l { L::Cons(v, next) => *v + sum(*next), L::Nil => 0 } }\n"
            ++ "fn depth(t: &T) -> i64 { match t { T::Node(a, b) => { let x = depth(*a); let y = depth(*b); 1 + if x > y { x } else { y } } T::Leaf(_) => 1 } }\n"
            ++ "fn main() -> i64 { let a = L::Cons(5, &L1); let b = L::Cons(6, &a); let x = T::Leaf(1); let y = T::Node(&x, &x); let z = T::Node(&x, &y); sum(&b) * 10 + depth(&z) }"
        )
        `shouldReturn` "153"
    it "String を含む値のコピー・代入・取り出し・一時値に、誤りも解放漏れも無い" $
      runValgrind
        ( "struct P { k: i64, s: String }\nenum E { A(String), B(u8, P, String), C([String; 2]), N(i64, i64, i64, i64, i64, i64, i64) }\nstruct H { e: E, t: String }\nstatic G: E = E::A(String::from(\"g\"));\n"
            ++ "fn mk(s: &str) -> String { s.to_string() }\nfn n() -> E { E::N(-1, -1, -1, -1, -1, -1, -1) }\n"
            ++ "fn make(i: i64) -> E { if i == 0 { E::A(mk(\"a\")) } else if i == 1 { E::B(7, P { k: 1, s: mk(\"b\") }, mk(\"c\")) } else if i == 2 { E::C([mk(\"d\"), mk(\"e\")]) } else { n() } }\n"
            ++ "fn show(e: &E) -> String { match e { E::A(s) => *s, E::B(_, p, t) => p.s + t.as_str(), E::C(a) => a[0] + a[1].as_str(), E::N(_, _, _, _, _, _, _) => mk(\"-\") } }\n"
            ++ "fn eat(e: E) -> String { let r = show(&e); e = n(); r + show(&e).as_str() }\n"
            ++ "fn main() -> String { let o = mk(\"\"); for i in 0..4 { let e = make(i); let c = e; for j in 0..4 { c = make(j); o.push_str(show(&c).as_str()); } e = e; o.push_str(eat(e).as_str()); G = e; }\n"
            ++ "let a = [make(1); 3]; a[1] = make(2); a[2] = a[1]; let h = H { e: a[2], t: mk(\"t\") }; h.e = a[0]; o.push_str(show(&h.e).as_str()); make(1); E::A(mk(\"x\"));\n"
            ++ "o.push_str((match make(0) { E::A(s) => s, _ => mk(\"?\") }).as_str()); o.push_str((match h.e { E::B(_, p, _) => p, _ => P { k: 0, s: mk(\"?\") } }).s.as_str()); match &a[1] { E::C(x) => { x[0].push('!'); x[1] = mk(\"E\"); } _ => { } } o + show(&a[1]).as_str() + show(&G).as_str() }"
        )
        `shouldReturn` (ExitSuccess, "abcde-a-abcde-bc-abcde-de-abcde---bcabd!E-\n")
    it "値を作る途中・腕の中で抜けても、誤りも解放漏れも無い" $
      runValgrind
        ( "enum E { A(i64), B(String, String), C(u8, [String; 2]) }\nstruct H { e: E, t: String }\nfn mk(s: &str) -> String { s.to_string() }\n"
            ++ "fn f(n: i64) -> E { let x = E::B(mk(\"p\"), if n == 0 { return E::C(1, [mk(\"q\"), mk(\"r\")]); } else { mk(\"s\") }); if n == 1 { return x; } let h = H { e: E::C(2, [mk(\"u\"), { if n == 2 { return x; } mk(\"v\") }]), t: if n == 3 { return E::A(1); } else { mk(\"w\") } }; h.e }\n"
            ++ "fn show(e: E) -> String { match e { E::B(a, b) => { if a == \"p\" { return a + b.as_str(); } a } E::C(_, a) => a[1] + a[0].as_str(), E::A(_) => mk(\"A\") } }\n"
            ++ "fn l() -> String { let r = mk(\"\"); for i in 0..5 { let e = E::B(mk(\"x\"), if i == 1 { continue; } else if i == 3 { break; } else { mk(\"y\") }); match e { E::B(s, t) => { if i == 0 { continue; } r = s + t.as_str(); } _ => { } } } r }\n"
            ++ "fn main() -> String { show(f(0)) + show(f(1)).as_str() + show(f(2)).as_str() + show(f(3)).as_str() + show(f(4)).as_str() + l().as_str() }"
        )
        `shouldReturn` (ExitSuccess, "rqpspsAvuxy\n")
    it "別のソースの pub enum" $ do
      let lib = ("a.sl", "struct Hid { n: i64 }\nconst W: usize = 2;\npub enum S { A([i64; W]), T(String), E }\nenum In { X(Hid), Y }\npub struct P { pub s: S, i: In }\npub static D: S = S::A([3, 4]);\npub fn make(k: i64) -> P { P { s: S::T(\"lib\".to_string()), i: if k == 0 { In::Y } else { In::X(Hid { n: k }) } } }\npub fn num(p: &P) -> i64 { match &p.i { In::X(h) => h.n, In::Y => 0 } }\n")
          buildIn srcs = withSources srcs $ \dir -> do
            r <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
            case r of
              Left e -> pure (Left (drop (length dir + 1) e))
              Right () -> Right <$> readProcess (dir </> "prog") [] ""
      buildIn [lib, ("main.sl", "import \"a.sl\";\nenum In { X(i64) }\nfn len(s: &S) -> i64 { match s { S::A(a) => a[0] * 10 + a[1], S::T(t) => t.len() as i64, S::E => 0 } }\nfn main() -> i64 { let p = make(5); let a = len(&p.s); p.s = S::A([1, 2]); let x = match In::X(6) { In::X(v) => v }; ((a * 100 + len(&p.s)) * 100 + len(&D)) ; let e = S::E2(1); 0 }")]
        `shouldReturn` Left "main.sl: no variant named E2 for enum S"
      buildIn [lib, ("main.sl", "import \"a.sl\";\nenum In { X(i64) }\nfn len(s: &S) -> i64 { match s { S::A(a) => a[0] * 10 + a[1], S::T(t) => t.len() as i64, S::E => 0 } }\nfn main() -> i64 { let p = make(5); let a = len(&p.s); p.s = S::A([1, 2]); let x = match In::X(6) { In::X(v) => v }; ((a * 100 + len(&p.s)) * 100 + len(&D)) * 100 + num(&p) * 10 + x }")]
        `shouldReturn` Right "3123456\n"
      buildIn [lib, ("main.sl", "import \"a.sl\";\nenum S { A }\nfn main() {}")] `shouldReturn` Left "main.sl: enum already declared in imported file: S"

  describe "Option・enum・match（字句・構文）" $ do
    let parseSrc src = tokenize src >>= parse
        mainBody src = (\p -> [b | FnDecl _ "main" _ _ b <- progFns p]) <$> parseSrc ("fn main() {\n" ++ src ++ "\n}")
        opt = TOption
        i64 = TyInt Signed W64
    it "型（>> と >= の読み分け）" $ do
      mainBody "let x: Option<Option<i64>>= e; let y: &Option<&[Option<u8>]> = e;"
        `shouldBe` Right [([SLet "x" (opt (opt i64)) (Var "e"), SLet "y" (TPtr (opt (TSlice (opt (TyInt Unsigned W8))))) (Var "e")], UnitLit)]
      mainBody "let x: Option<Option<Option<i64>>>= e;" `shouldBe` Right [([SLet "x" (opt (opt (opt i64))) (Var "e")], UnitLit)]
    it "値とパターン（Option:: は省ける）" $
      mainBody "match Some(1) { Some(x) => None, None => Option::Some(x), Option::Some(_) | Option::None => E::None }"
        `shouldBe` Right
          [ ( [],
              Match
                (PathCall "Option" "Some" [Lit 1])
                [ ([PVariant "Option" "Some" [Just "x"]], ([], PathVar "Option" "None")),
                  ([PVariant "Option" "None" []], ([], PathCall "Option" "Some" [Var "x"])),
                  ([PVariant "Option" "Some" [Nothing], PVariant "Option" "None" []], ([], PathVar "E" "None"))
                ]
            )
          ]
    it "誤った構文" $
      mapM_
        (\(src, msg) -> mainBody src `shouldBe` Left msg)
        [ ("let x: Option = e;", "missing type argument: Option<T>"),
          ("let x: Option<i64 = e;", "expected TGt, got: TAssign"),
          ("let x: Option<[i64]> = e;", "slice type must be used behind a reference: &[T]"),
          ("let x = match o { Some() => 1 };", "empty parentheses after variant: Some"),
          ("let x = match o { Some(None) => 1 };", "nested patterns are not supported"),
          ("let x = match o { Some(Some(y)) => 1 };", "nested patterns are not supported"),
          ("let None = 1;", "cannot redefine built-in name: None"),
          ("for Some in 0..1 { }", "cannot redefine built-in name: Some")
        ]
    it "組み込みの名前は定義できない" $ do
      parseSrc "fn Some(x: i64) {}" `shouldBe` Left "cannot redefine built-in name: Some"
      parseSrc "fn f(None: i64) {}" `shouldBe` Left "cannot redefine built-in name: None"
      parseSrc "static None: i64 = 1;" `shouldBe` Left "cannot redefine built-in name: None"
      parseSrc "struct Option { x: i64 }" `shouldBe` Left "cannot redefine built-in type: Option"
      parseSrc "enum Option { A }" `shouldBe` Left "cannot redefine built-in type: Option"

  describe "Option・enum・match（compile）" $ do
    it "static の配置（None はタグ 0、値は型のアラインメントに揃える）" $
      (cmStatics <$> (tokenize "static A: [Option<u8>; 2] = [None, Some(7)];\nstatic B: Option<&[Option<u8>; 2]> = Some(&A);\nstatic C: Option<Option<String>> = Some(None);" >>= parse >>= compile testModule noImports))
        `shouldBe` Right
          [ ("_SL4main1A", 4, [SVal W32 (SInt 0), SPad 4, SVal W32 (SInt 1), SVal W8 (SInt 7), SPad 3]),
            ("_SL4main1B", 8, [SVal W32 (SInt 1), SPad 4, SVal W64 (SAddr "_SL4main1A" 0)]),
            ("_SL4main1C", 8, [SVal W32 (SInt 1), SPad 4, SVal W32 (SInt 0), SPad 28])
          ]

  describe "Option・enum・match（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        decls = "struct H { a: i64 }\nenum S { C(i64), E }\nstatic G: Option<&i64> = None;\n"
        body `failsWith` msg = compileSource (decls ++ "fn f(o: Option<i64>, p: &Option<i64>) -> i64 {\n" ++ body ++ "\n}\nfn main() {}") `shouldBe` Left msg
        item `declFails` msg = compileSource (decls ++ item ++ "\nfn main() {}") `shouldBe` Left msg
    it "None の型が決まらない" $
      mapM_
        (`failsWith` "cannot infer type of None (add a type annotation)")
        ["let x = None; 0", "let x = [None, None]; 0", "let x = Some(None); 0", "None; 0", "match None { _ => 1 }", "let x = if true { None } else { None }; 0"]
    it "中の型" $ do
      "let x: Option<u8> = Some(true); 0" `failsWith` "type mismatch: expected u8, found bool"
      "let x: Option<u8> = Some(300); 0" `failsWith` "literal out of range for u8: 300"
      "let x: Option<u8> = o; 0" `failsWith` "type mismatch: expected Option<u8>, found Option<i64>"
      "let x = if true { Some(1u8) } else { Some(2i64) }; 0" `failsWith` "type mismatch: Option<u8> and Option<i64>"
      "let x: Option<Foo> = None; 0" `failsWith` "unsupported type: Foo"
    it "Option とほかの型" $ do
      "Some(1)" `failsWith` "type mismatch: expected i64, found Option<i64>"
      "None" `failsWith` "type mismatch: expected i64, found Option<_>"
      "let x: S = Some(1); 0" `failsWith` "type mismatch: expected S, found Option<i64>"
      "let x: H = None; 0" `failsWith` "type mismatch: expected H, found Option<_>"
      "let x: Option<i64> = S::E; 0" `failsWith` "type mismatch: expected Option<i64>, found S"
      "let x: Option<i64> = 1; 0" `failsWith` "type mismatch: expected Option<i64>, found integer literal"
    it "値の個数と列挙子" $ do
      "let x = Some(); 0" `failsWith` "wrong number of values for Some: expected 1, found 0"
      "let x = Some; 0" `failsWith` "wrong number of values for Some: expected 1, found 0"
      "let x = Some(1, 2); 0" `failsWith` "wrong number of values for Some: expected 1, found 2"
      "let x = None(1); 0" `failsWith` "wrong number of values for None: expected 0, found 1"
      "let x = None(); 0" `failsWith` "empty parentheses after variant: None"
      "let x = Option::Foo; 0" `failsWith` "no variant named Foo for enum Option"
    it "パターン" $ do
      "match o { Some(x) => x }" `failsWith` "non-exhaustive patterns: None not covered"
      "match o { Option::None => 1 }" `failsWith` "non-exhaustive patterns: Some not covered"
      "match o { None => 1, None => 2, _ => 3 }" `failsWith` "unreachable pattern: None"
      "match o { Some => 1, _ => 2 }" `failsWith` "wrong number of values in pattern Some: expected 1, found 0"
      "match o { S::E => 1, _ => 2 }" `failsWith` "type mismatch: expected Option<i64>, found S"
      "match S::E { None => 1, _ => 2 }" `failsWith` "type mismatch: expected S, found Option<_>"
      "match p { Some(x) => x, None => 0 }" `failsWith` "type mismatch: expected i64, found &i64"
    it "比較・変換・フィールド・メソッド" $ do
      "if o == None { } 0" `failsWith` "cannot compare Option<i64>"
      "if [o] == [o] { } 0" `failsWith` "cannot compare Option<i64>"
      "o as i64" `failsWith` "invalid cast: cannot cast Option<i64> to i64"
      "o.x" `failsWith` "no field named x for type Option<i64>"
      "o.foo()" `failsWith` "no method named foo for type Option<i64>"
      "let x = [0; None]; 0" `failsWith` "array length must be a constant expression"
    it "Some の中の、先に無くなる値を指すポインタ" $ do
      "fn g() -> Option<&i64> { let x = 1; Some(&x) }" `declFails` "cannot return reference to local variable: x"
      "fn g() -> Option<Option<&i64>> { let x = 1; if true { return Some(Some(&x)); } None }" `declFails` "cannot return reference to local variable: x"
      "let y = 1; G = Some(&y); 0" `failsWith` "cannot store reference to local variable in static: G"
      "let x = { let s = \"a\".to_string(); Some(&s) }; 0" `failsWith` "cannot keep reference to local variable outside its block: s"
      "let x: Option<&str> = None; { let s = \"a\".to_string(); x = Some(&s); } 0" `failsWith` "cannot keep reference to local variable outside its block: s"
      "let x = Some(\"a\".to_string().as_str()); 0" `failsWith` "cannot keep reference to a temporary value"
    it "定義・書けない場所" $ do
      "struct A { x: Option<A> }" `declFails` "recursive struct has infinite size: A"
      "pub fn g(x: Option<H>) {}" `declFails` "private struct in public interface: H (g)"
      "const C: Option<i64> = None;" `declFails` "invalid type for constant: C"
      "const C: i64 = None;" `declFails` "type mismatch: expected i64, found Option<_>"
      "static C: Option<i64> = Some(f());\nfn f() -> i64 { 1 }" `declFails` "initializer of C is not a constant expression"
      "static C: Option<[u8; 9223372036854775807]> = None;" `declFails` "type too large: Option<[u8; 9223372036854775807]> is 9223372036854775812 bytes (maximum is 9223372036854775807)"
      "extern \"C\" { fn g(x: Option<&u8>); }" `declFails` "type not allowed in extern function signature: Option<&u8> (g)"
      compileSource "fn main() -> Option<i64> { None }" `shouldBe` Left "invalid return type for main: Option<i64>"

  describe "compile + codegen + gcc（Option・enum・match の結合テスト）" $ do
    it "sample/samp085-0.sl" $
      (readFile "sample/samp085-0.sl" >>= compileSourceAndRun) `shouldReturn` "42"
    it "いろいろな中の型・入れ子・期待型による型の決定" $
      compileSourceAndRun
        ( "struct P { a: u8, o: Option<u8>, b: Option<Option<i64>>, s: Option<&str> }\nstatic SP: P = P { a: 1, o: Some(2), b: Some(Some(-3)), s: Some(\"xy\") };\n"
            ++ "fn nest(o: Option<Option<i64>>) -> i64 { match &o { Some(i) => match i { Some(v) => *v, None => 50 }, None => 60 } }\n"
            ++ "fn g(o: Option<&[i64]>) -> usize { match o { Some(s) => s.len(), None => 99 } }\nfn big(o: Option<[u8; 3]>) -> i64 { match o { Option::Some(a) => a[2] as i64, Option::None => 0 } }\n"
            ++ "fn u(o: Option<u8>) -> u8 { match o { Some(v) => v, None => 0 } }\n"
            ++ "fn main() -> bool { let arr = [1, 2, 3]; let x: Option<u8>= Some(7); let y = if true { Some(1u8) } else { None }; let z: [Option<u8>; 3] = [None, Some(4), None]; let w = [None, Some(5u8)];\n"
            ++ "let sl: Option<&[i64]> = None; sl = Some(&arr); let e: Option<()> = Some(()); let st = \"abc\".to_string(); let sr: Option<&str> = Some(&st); let p = SP; match &p.o { Some(v) => { *v = 9; } _ => { } }\n"
            ++ "let k: Option<&Option<u8>> = Some(&x); let d = match k { Some(q) => match q { Some(v) => *v, None => 0 }, None => 0 }; let c = Some(1); c = None; let c1 = c; c = Some(8); z[0] = w[1]; p.b = Some(None);\n"
            ++ "g(sl) == 3 && g(Some(&arr)) == 3 && g(Some(&arr[1..])) == 2 && g(None) == 99 && d == 7 && nest(SP.b) == -3 && nest(p.b) == 50 && nest(None) == 60 && nest(Some(Some(4))) == 4\n"
            ++ "&& big(Some([1, 2, 3])) == 3 && big(None) == 0 && u(p.o) == 9 && u(SP.o) == 2 && u(z[0]) == 5 && u(z[2]) == 0 && u(y) == 1 && (match c1 { Some(_) => 1, None => 2 }) == 2\n"
            ++ "&& (match sr { Some(s) => s == \"abc\", None => false }) && (match SP.s { Some(s) => s.len(), None => 0 }) == 2 && (match c { Some(v) => v, None => 0 }) == 8 && (match Some(3) { Some(v) => v, None => 0 }) == 3 && (match e { Some(_) => true, None => false }) }"
        )
        `shouldReturn` "true"
    it "Option<&T> で指す static と、途中で抜ける match、enum の列挙子 None" $
      compileSourceAndRun
        ( "enum L { None, Low(i64) }\nstruct N { v: i64, next: Option<&N> }\nstatic H: N = N { v: 3, next: None };\nstatic ST: [Option<&N>; 2] = [Some(&H), None];\n"
            ++ "fn half(n: i64) -> Option<i64> { if n % 2 == 0 { Some(n / 2) } else { None } }\nfn quarter(n: i64) -> Option<i64> { let h = match half(n) { Some(v) => v, None => { return None; } }; half(h) }\n"
            ++ "fn num(o: Option<i64>) -> i64 { match o { Some(v) => v, None => -1 } }\nfn low(l: L) -> i64 { match l { L::None => 0, L::Low(n) => n } }\n"
            ++ "fn main() -> bool { match ST[0] { Some(n) => { n.v = 4; n.next = Some(n); } None => { } } ST[1] = ST[0]; let t = match ST[1] { Some(n) => match n.next { Some(m) => m.v, None => 0 }, None => 0 };\n"
            ++ "t == 4 && num(quarter(12)) == 3 && num(quarter(6)) == -1 && num(quarter(5)) == -1 && low(L::None) + low(L::Low(2)) == 2 }"
        )
        `shouldReturn` "true"
    it "String を含む Option に、誤りも解放漏れも無い" $
      runValgrind
        ( "struct P { k: i64, s: Option<String> }\nfn mk(s: &str) -> String { s.to_string() }\nfn show(o: &Option<String>) -> String { match o { Some(s) => *s, None => mk(\"-\") } }\n"
            ++ "fn get(n: i64) -> Option<String> { if n == 0 { return None; } let x = Some(mk(\"x\")); if n == 1 { return x; } let y = Some({ if n == 2 { return Some(mk(\"two\")); } mk(\"y\") }); x = y; x = x; x }\n"
            ++ "fn eat(o: Option<P>) -> String { match o { Some(p) => show(&p.s), None => mk(\"none\") } }\n"
            ++ "fn main() -> String { let o = mk(\"\"); for i in 0..4 { let g = get(i); let h = g; match &h { Some(s) => { s.push('!'); } None => { if i == 9 { break; } } } o.push_str((show(&g) + show(&h).as_str()).as_str()); }\n"
            ++ "let a = [get(1); 2]; a[0] = None; let n: Option<Option<String>> = Some(a[1]); n = Some(None); n = Some(get(2)); get(3); Some(mk(\"z\"));\n"
            ++ "o.push_str(eat(Some(P { k: 1, s: a[1] })).as_str()); o.push_str(eat(None).as_str()); o.push_str((match n { Some(i) => show(&i), None => mk(\"?\") }).as_str()); o + show(&a[0]).as_str() }"
        )
        `shouldReturn` (ExitSuccess, "--xx!twotwo!yy!xnonetwo-\n")
    it "別のソースの型の Option" $ do
      let lib = ("a.sl", "pub struct P { pub v: i64, pub next: Option<&P> }\npub enum C { A, B(i64) }\npub static Z: P = P { v: 5, next: None };\npub fn find(k: i64) -> Option<C> { if k == 0 { None } else { Some(C::B(k)) } }\n")
          buildIn srcs = withSources srcs $ \dir -> do
            r <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
            case r of
              Left e -> pure (Left (drop (length dir + 1) e))
              Right () -> Right <$> readProcess (dir </> "prog") [] ""
      buildIn [lib, ("main.sl", "import \"a.sl\";\nfn n(o: Option<C>) -> i64 { match o { Some(c) => match c { C::B(k) => k, C::A => 1 }, None => 0 } }\nfn main() -> i64 { let p = P { v: 2, next: Some(&Z) }; let q = match p.next { Some(z) => z.v, None => 0 }; q * 100 + n(find(7)) * 10 + n(find(0)) + n(Some(C::A)) }")]
        `shouldReturn` Right "571\n"
      buildIn [lib, ("main.sl", "import \"a.sl\";\nfn main() { let x: Option<i64> = find(1); }")] `shouldReturn` Left "main.sl: type mismatch: expected Option<i64>, found Option<a::C>"

  describe "Option・enum・match のメソッドと String（parse）" $ do
    let parseBody body = tokenize ("fn main() { " ++ body ++ " }") >>= parse
        exprOf e = case parseBody ("let x = " ++ e ++ ";") of
          Right prog | [FnDecl _ _ _ _ ([SLetInferred _ parsed], _)] <- progFns prog -> Right parsed
          Right _ -> Left "unexpected form"
          Left err -> Left err
    it "get の引数に範囲を書ける" $ do
      exprOf "s.get(1..2)" `shouldBe` Right (GetRange (Var "s") (Just (Lit 1)) (Just (ExclusiveEnd, Lit 2)))
      exprOf "s.get(..=n)" `shouldBe` Right (GetRange (Var "s") Nothing (Just (InclusiveEnd, Var "n")))
      exprOf "s.get(1..)" `shouldBe` Right (GetRange (Var "s") (Just (Lit 1)) Nothing)
      exprOf "s[1..].get(..).unwrap()" `shouldBe` Right (MethodCall (GetRange (AddrOf (SliceRange (Var "s") (Just (Lit 1)) Nothing)) Nothing Nothing) "unwrap" [])
      exprOf "s.get(1)" `shouldBe` Right (MethodCall (Var "s") "get" [Lit 1])
      exprOf "s.get()" `shouldBe` Right (MethodCall (Var "s") "get" [])
    it "範囲を書けないところ" $ do
      exprOf "s.get(..=)" `shouldBe` Left "inclusive range with no end"
      exprOf "s.find(1..2)" `shouldBe` Left "expected ',' or ')', got: TDotDot"
      exprOf "s.get(1..2, 3)" `shouldSatisfy` isLeft

  describe "Option・enum・match のメソッドと String（compile）" $ do
    let instrsOf body = (\(_, _, is) -> is) <$> (tokenize ("fn main() { let o = Some(1); let s = \"a\"; " ++ body ++ " }") >>= parse >>= compileMain)
        jumps is = [() | Jmp ".Lunwrap_error" <- is]
    it "unwrap だけがエラーの処理へ飛ぶ" $ do
      (jumps <$> instrsOf "o.unwrap();") `shouldBe` Right [()]
      (jumps <$> instrsOf "o.unwrap_or(2); o.is_some();") `shouldBe` Right []
    it "get は範囲を検査してタグを作る" $
      ((\is -> [e | ISliceGet e SliceStr <- is]) <$> instrsOf "s.get(0..1); s.get(..=0); s.get(0..);") `shouldBe` Right [Just ExclusiveEnd, Just InclusiveEnd, Nothing]

  describe "Option・enum・match のメソッドと String（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        decls = "static G: Option<&i64> = None;\nfn mk() -> String { String::from(\"a\") }\n"
        body `failsWith` msg = compileSource (decls ++ "fn f(o: Option<i64>, p: &Option<i64>, s: String, t: &str) -> i64 {\n" ++ body ++ "\n}\nfn main() {}") `shouldBe` Left msg
        item `declFails` msg = compileSource (decls ++ item ++ "\nfn main() {}") `shouldBe` Left msg
    it "受け手と実引数" $ do
      "o.foo()" `failsWith` "no method named foo for type Option<i64>"
      "1.unwrap()" `failsWith` "no method named unwrap for type integer literal"
      "t.unwrap(); 0" `failsWith` "no method named unwrap for type &str"
      "o.unwrap(1)" `failsWith` "wrong number of arguments for unwrap: expected 0, found 1"
      "o.unwrap_or()" `failsWith` "wrong number of arguments for unwrap_or: expected 1, found 0"
      "s.pop(1); 0" `failsWith` "wrong number of arguments for pop: expected 0, found 1"
      "t.find(); 0" `failsWith` "wrong number of arguments for find: expected 1, found 0"
      "t.pop(); 0" `failsWith` "no method named pop for type &str"
      "[1].find(\"a\"); 0" `failsWith` "no method named find for type [i64; 1]"
      "t.get(1); 0" `failsWith` "get expects a range: s.get(a..b)"
      "s.get(); 0" `failsWith` "get expects a range: s.get(a..b)"
      "1.get(0..1); 0" `failsWith` "no method named get for type integer literal"
      "o.get(0..1); 0" `failsWith` "no method named get for type Option<i64>"
    it "型" $ do
      "None.unwrap()" `failsWith` "cannot infer type of None (add a type annotation)"
      "if None.is_some() { } 0" `failsWith` "cannot infer type of None (add a type annotation)"
      "o.unwrap_or(true)" `failsWith` "type mismatch: expected i64, found bool"
      "o.unwrap_or({ f(o, p, s, t); true })" `failsWith` "type mismatch: expected i64, found bool"
      "let x: u8 = o.unwrap(); 0" `failsWith` "type mismatch: expected u8, found i64"
      "o.is_some()" `failsWith` "type mismatch: expected i64, found bool"
      "s.pop()" `failsWith` "type mismatch: expected i64, found Option<char>"
      "t.find(\"a\")" `failsWith` "type mismatch: expected i64, found Option<usize>"
      "t.get(0..1)" `failsWith` "type mismatch: expected i64, found Option<&str>"
      "let x: Option<String> = t.get(0..1); 0" `failsWith` "type mismatch: expected Option<String>, found Option<&str>"
      "t.find('a'); 0" `failsWith` "type mismatch: expected &str, found char"
      "t.get(0..1i64); 0" `failsWith` "type mismatch: expected usize, found i64"
    it "書き換えられない String への pop" $ do
      "mk().pop(); 0" `failsWith` "cannot modify a temporary value"
      "for c in s.chars() { s.pop(); } 0" `failsWith` "cannot modify s while iterating over it"
      "for c in s.get(0..1).unwrap().chars() { s.pop(); } 0" `failsWith` "cannot modify s while iterating over it"
    it "先に無くなる値を指すもの" $ do
      "fn g() -> Option<&str> { let s = mk(); s.get(0..1) }" `declFails` "cannot return reference to local variable: s"
      "fn g() -> &str { let s = mk(); return s.get(0..1).unwrap(); }" `declFails` "cannot return reference to local variable: s"
      "fn g(t: Option<&str>) -> &str { let s = mk(); t.unwrap_or(s.as_str()) }" `declFails` "cannot return reference to local variable: s"
      "fn g() -> &i64 { let x = 1; Some(&x).unwrap() }" `declFails` "cannot return reference to local variable: x"
      "let x = mk().get(0..1); 0" `failsWith` "cannot keep reference to a temporary value"
      "let x = mk().get(0..1).unwrap(); 0" `failsWith` "cannot keep reference to a temporary value"
      "let x = { let u = mk(); u.get(0..1).unwrap() }; 0" `failsWith` "cannot keep reference to local variable outside its block: u"
      "match mk().get(0..1) { Some(x) => 1, None => 0 }" `failsWith` "cannot keep reference to a temporary value"

  describe "compile + codegen + gcc（Option・enum・match のメソッドと String の結合テスト）" $ do
    it "sample/samp086-0.sl" $
      (readFile "sample/samp086-0.sl" >>= compileSourceAndRun) `shouldReturn` "42"
    it "Option のメソッドに、誤りも解放漏れも無い" $
      runValgrind
        ( "struct P { s: Option<String>, k: i64 }\n"
            ++ "static G: Option<i64> = Some(4);\n"
            ++ "fn mk(s: &str) -> String { s.to_string() }\n"
            ++ "fn r(o: &Option<String>) -> String { o.unwrap() }\n"
            ++ "fn g(n: i64) -> Option<String> { if n > 0 { Some(mk(\"g\")) } else { None } }\n"
            ++ "fn early(o: Option<String>) -> String { let x = o.unwrap_or({ if true { return mk(\"early\"); } mk(\"z\") }); x }\n"
            ++ "fn nev(o: Option<i64>) -> i64 { o.unwrap_or({ return 9; }) }\n"
            ++ "fn main() -> bool {\n"
            ++ "  let o = Some(mk(\"りんご\")); let a = o.unwrap(); let b = r(&o); let n: Option<String> = None;\n"
            ++ "  let p = P { s: Some(mk(\"x\")), k: 1 }; let q = Some(p);\n"
            ++ "  let u: u8 = { let z: Option<u8> = None; z.unwrap_or(7) };\n"
            ++ "  let arr = Some([1, 2, 3]); let e: Option<Option<i64>> = Some(None); let cnt = 0;\n"
            ++ "  let w = Some(5).unwrap_or({ cnt = cnt + 1; 3 });\n"
            ++ "  let d = n.unwrap_or(mk(\"d\") + \"e\"); let d2 = o.unwrap_or(mk(\"d\")); let d3 = n.unwrap_or({ cnt = cnt + 1; a });\n"
            ++ "  g(1); g(1).unwrap(); g(0).unwrap_or(mk(\"m\"));\n"
            ++ "  a == \"りんご\" && b == a && o.unwrap() == a && n.is_none() && !o.is_none() && o.is_some() && (&o).is_some()\n"
            ++ "  && q.unwrap().s.unwrap() == \"x\" && q.unwrap().k == 1 && u == 7 && arr.unwrap()[1] == 2 && arr.unwrap_or([0, 0, 0])[2] == 3\n"
            ++ "  && e.unwrap().is_none() && e.unwrap().unwrap_or(8) == 8 && w == 5 && cnt == 2 && G.unwrap() == 4\n"
            ++ "  && d == \"de\" && d2 == a && d3 == a && g(1).unwrap() == \"g\" && g(0).unwrap_or(mk(\"h\")).len() == 1 && g(0).is_none()\n"
            ++ "  && early(Some(mk(\"q\"))) == \"early\" && nev(Some(1)) == 9 && Some(()).unwrap() == () && Some(&p).unwrap().k == 1 && Some(\"ab\").unwrap().len() == 2\n"
            ++ "  && { let qq = q.unwrap(); r(&qq.s) == \"x\" } && Some(1).unwrap() + 2 == 3\n"
            ++ "}"
        )
        `shouldReturn` (ExitSuccess, "true\n")
    it "pop・find・get に、誤りも解放漏れも無い" $
      runValgrind
        ( "static S: String = String::from(\"aあ\");\n"
            ++ "struct Q { s: String }\n"
            ++ "extern \"C\" { fn strlen(p: &u8) -> usize; }\n"
            ++ "fn mk(s: &str) -> String { s.to_string() }\n"
            ++ "fn last(p: &String) -> char { p.pop().unwrap_or('?') }\n"
            ++ "fn pre(s: &str) -> Option<&str> { s.get(..1) }\n"
            ++ "fn main() -> bool {\n"
            ++ "  let s = String::from(\"aéあ😀\"); let a = s.pop().unwrap() == '😀' && strlen(s.as_ptr()) == 6 && last(&s) == 'あ' && s == \"aé\" && s.pop().unwrap() == 'é' && strlen(s.as_ptr()) == 1;\n"
            ++ "  let b = s.pop().unwrap() == 'a' && s.pop().is_none() && s.len() == 0; s.push('z'); s.pop(); s.push_str(\"yy\");\n"
            ++ "  let c = S.pop().unwrap() == 'あ' && S == \"a\" && strlen(S.as_ptr()) == 1 && S.pop().unwrap() == 'a' && S.pop().is_none(); S.push('k');\n"
            ++ "  let q = Q { s: mk(\"ab\") }; q.s.pop(); let e = String::new(); let r = &q; let i: usize = 2;\n"
            ++ "  let sub = mk(\"hello\").get(1..3).unwrap().to_string(); let t = \"あいう\"; let pp = &t;\n"
            ++ "  a && b && s == \"yy\" && c && S == \"k\" && r.s == \"a\" && e.pop().is_none() && sub == \"el\"\n"
            ++ "  && t.find(\"い\").unwrap() == 3 && t.find(\"\").unwrap() == 0 && \"\".find(\"\").unwrap() == 0 && \"\".find(\"a\").is_none() && t.find(\"う\").unwrap() == 6 && t.find(\"うa\").is_none() && t.find(\"あいうえ\").is_none() && \"aab\".find(\"ab\").unwrap() == 1\n"
            ++ "  && mk(\"xabc\").find(mk(\"bc\").as_str()).unwrap() == 2 && pp.find(\"う\").is_some() && (mk(\"a\") + \"b\").find((mk(\"\") + \"b\").as_str()).unwrap() == 1\n"
            ++ "  && t.get(0..3).unwrap() == \"あ\" && t.get(0..2).is_none() && t.get(1..).is_none() && t.get(3..).unwrap() == \"いう\" && t.get(..).unwrap() == t && t.get(..=2).unwrap() == \"あ\" && t.get(..=8).unwrap() == t && t.get(..=9).is_none() && t.get(..=1).is_none() && t.get(9..9).unwrap() == \"\" && t.get(10..).is_none() && t.get(3..0).is_none() && t.get(0..18446744073709551615).is_none() && t.get(0..=18446744073709551615).is_none() && t.get(i..i).is_none()\n"
            ++ "  && pp.get(3..6).unwrap() == \"い\" && (&t[3..]).get(0..3).unwrap() == \"い\" && t[3..].get(3..).unwrap() == \"う\"\n"
            ++ "  && pre(mk(\"hey\").as_str()).unwrap().len() == 1 && match pre(mk(\"hey\").as_str()) { Some(x) => x == \"h\", None => false }\n"
            ++ "}"
        )
        `shouldReturn` (ExitSuccess, "true\n")
    it "unwrap_or は受け手、実引数の順に必ず評価する" $
      compileSourceAndRun
        ( "static L: i64 = 0;\nfn a(n: i64) -> Option<i64> { L = L * 10 + 1; if n > 0 { Some(n) } else { None } }\nfn b() -> i64 { L = L * 10 + 2; 5 }\n"
            ++ "static G: Option<i64> = Some(3);\nfn set() -> i64 { G = None; 7 }\n"
            ++ "fn main() -> i64 { let x = a(4).unwrap_or(b()) + a(0).unwrap_or(b()); let y = G.unwrap_or(set()); L * 1000 + x * 10 + y }"
        )
        `shouldReturn` "1212093"
    it "実行時エラー" $ do
      let fails body = runValgrindExit ("fn main() { " ++ body ++ " }")
          runValgrindExit src = withSources [("main.sl", src)] $ \dir -> do
            r <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
            r `shouldBe` Right ()
            (\(code, out, _) -> (code, out)) <$> readProcessWithExitCode (dir </> "prog") [] ""
          unwrapFailure = (ExitFailure 1, "called unwrap() on a None value\n")
      fails "let o: Option<i64> = None; o.unwrap();" `shouldReturn` unwrapFailure
      fails "let o: Option<String> = None; let x = 1 + o.unwrap().len();" `shouldReturn` unwrapFailure
      fails "\"あ\".get(0..1).unwrap();" `shouldReturn` unwrapFailure
      fails "let z = 0; Some(1).unwrap_or(1 / z);" `shouldReturn` (ExitFailure 1, "division by zero\n")

  describe "可変長の配列 Vec（parse）" $ do
    let typeOf ty = case tokenize ("fn f(x: " ++ ty ++ ") {} fn main() {}") >>= parse of
          Right prog | (FnDecl _ _ [(_, parsed)] _ _ : _) <- progFns prog -> Right parsed
          Right _ -> Left "unexpected form"
          Left err -> Left err
    it "型" $ do
      typeOf "Vec<i64>" `shouldBe` Right (TVec (TyInt Signed W64))
      typeOf "&Vec<Option<&u8>>" `shouldBe` Right (TPtr (TVec (TOption (TPtr (TyInt Unsigned W8)))))
      typeOf "Vec<Vec<i64>>" `shouldBe` Right (TVec (TVec (TyInt Signed W64)))
    it "誤った形" $ do
      typeOf "Vec" `shouldBe` Left "missing type argument: Vec<T>"
      typeOf "Vec<i64, i64>" `shouldBe` Left "expected TGt, got: TComma"

  describe "可変長の配列 Vec（compile）" $ do
    let instrsOf body = (\(_, _, is) -> is) <$> (tokenize ("fn main() { let v = Vec::from([1i32, 2]); let a = [1, 2]; " ++ body ++ " }") >>= parse >>= compileMain)
        calls is = [f | ICall f _ _ <- is, f `elem` [".Lbuf_append", ".Lbuf_clone"]]
    it "作成・コピーと追記は String と同じランタイムの関数を呼ぶ" $ do
      (calls <$> instrsOf "") `shouldBe` Right [".Lbuf_clone"]
      (calls <$> instrsOf "let w = v; w.push(3);") `shouldBe` Right [".Lbuf_clone", ".Lbuf_clone", ".Lbuf_append"]
    it "一時値は複製しない" $
      (calls <$> instrsOf "let w = Vec::from([1]); w = { let t = Vec::from([2]); t };") `shouldBe` Right (replicate 3 ".Lbuf_clone")
    it "get(a..b) は要素の大きさで範囲を検査する" $
      ((\is -> [(e, u) | ISliceGet e u <- is]) <$> instrsOf "v.get(0..1); v.get(1..); a.get(..=1);")
        `shouldBe` Right [(Just ExclusiveEnd, SliceElems 4), (Nothing, SliceElems 4), (Just InclusiveEnd, SliceElems 8)]

  describe "可変長の配列 Vec（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        decls = "struct P { s: String }\nstruct Q { v: Vec<i64> }\nfn mk() -> Vec<i64> { Vec::from([1, 2]) }\n"
        body `failsWith` msg = compileSource (decls ++ "fn f(v: Vec<i64>, p: &Vec<i64>, q: Q) {\n" ++ body ++ "\n}\nfn main() {}") `shouldBe` Left msg
        item `declFails` msg = compileSource (decls ++ item ++ "\nfn main() {}") `shouldBe` Left msg
    it "要素の型が決まらない" $ do
      "let x = Vec::new();" `failsWith` "cannot infer element type of Vec (add a type annotation)"
      "let x = Vec::new(); x.push(1);" `failsWith` "cannot infer element type of Vec (add a type annotation)"
      "let x = Some(Vec::new());" `failsWith` "cannot infer element type of Vec (add a type annotation)"
    it "作り方・メソッドと型" $ do
      "Vec::from(1);" `failsWith` "type mismatch: expected array or slice, found integer literal"
      "let x: Vec<i64> = Vec::new(1);" `failsWith` "wrong number of arguments for Vec::new: expected 0, found 1"
      "let x: Vec<i64> = Vec::foo();" `failsWith` "no function named foo for type Vec"
      "let x: Vec<i32> = v;" `failsWith` "type mismatch: expected Vec<i32>, found Vec<i64>"
      "v.push();" `failsWith` "wrong number of arguments for push: expected 1, found 0"
      "v.push(true);" `failsWith` "type mismatch: expected i64, found bool"
      "v.foo();" `failsWith` "no method named foo for type Vec<i64>"
      "[1].push(1);" `failsWith` "no method named push for type [i64; 1]"
      "v.get();" `failsWith` "wrong number of arguments for get: expected 1, found 0"
      "v.get(true);" `failsWith` "type mismatch: expected usize, found bool"
      "v[1i32];" `failsWith` "type mismatch: expected usize, found i32"
      "for x in v { }" `failsWith` "cannot iterate over Vec<i64> by value (use & to iterate over references)"
    it "比較" $ do
      "v < v;" `failsWith` "Vec can only be compared with == and !="
      "let a = [1]; v == &a;" `failsWith` "type mismatch: Vec<i64> and &[i64; 1]"
      "let x = Vec::from([\"a\"]); x == x;" `failsWith` "cannot compare Vec<&str> (elements of type &str cannot be compared)"
    it "置けない場所" $ do
      "const C: Vec<i64> = Vec::new();" `declFails` "invalid type for constant: C"
      "static C: Vec<i64> = Vec::from([1]);" `declFails` "initializer of C is not a constant expression (only Vec::new() is allowed)"
      "extern \"C\" { fn g(x: Vec<i64>); }" `declFails` "type not allowed in extern function signature: Vec<i64> (g)"
      "struct Vec { a: i64 }" `declFails` "cannot redefine built-in type: Vec"
      compileSource "fn main() -> Vec<i64> { Vec::new() }" `shouldBe` Left "invalid return type for main: Vec<i64>"
    it "書き換えられない Vec" $ do
      "mk().push(1);" `failsWith` "cannot modify a temporary value"
      "mk().pop();" `failsWith` "cannot modify a temporary value"
      "for x in &v { v.push(1); }" `failsWith` "cannot modify v while iterating over it"
      "for x in &v[1..] { v.pop(); }" `failsWith` "cannot modify v while iterating over it"
      "for x in v.as_slice() { v = Vec::new(); }" `failsWith` "cannot modify v while iterating over it"
      "for x in &q.v { q.v.push(1); }" `failsWith` "cannot modify q.v while iterating over it"
      "let w = Vec::from([[1, 2]]); for x in &w[0] { w.push([3, 4]); }" `failsWith` "cannot modify w while iterating over it"
      "let w = Vec::from([[1, 2]]); for x in &w[0][1..] { w.pop(); }" `failsWith` "cannot modify w while iterating over it"
      "let w = Vec::from([[1, 2]]); for x in w.get(0).unwrap() { w = Vec::new(); }" `failsWith` "cannot modify w while iterating over it"
    it "先に無くなる値を指すもの" $ do
      "fn g() -> &i64 { let w = mk(); &w[0] }" `declFails` "cannot return reference to local variable: w"
      "fn g() -> &[i64] { let w = mk(); &w }" `declFails` "cannot return reference to local variable: w"
      "fn g() -> &[i64] { let w = mk(); w.as_slice() }" `declFails` "cannot return reference to local variable: w"
      "fn g() -> Option<&i64> { let w = mk(); w.get(0) }" `declFails` "cannot return reference to local variable: w"
      "let x = mk().as_slice();" `failsWith` "cannot keep reference to a temporary value"
      "let x = mk().get(0);" `failsWith` "cannot keep reference to a temporary value"
      "let x = { let w = mk(); &w[0] };" `failsWith` "cannot keep reference to local variable outside its block: w"
      "let x = { let w = mk(); w.get(0).unwrap() };" `failsWith` "cannot keep reference to local variable outside its block: w"

  describe "compile + codegen + gcc（可変長の配列 Vec の結合テスト）" $ do
    it "sample/samp087-0.sl" $
      (readFile "sample/samp087-0.sl" >>= compileSourceAndRun) `shouldReturn` "42"
    it "いろいろな要素・置き場所と、添字の中での追記に、誤りも解放漏れも無い" $
      runValgrind
        ( "struct P { x: i64, c: u8 }\n"
            ++ "struct Q { v: Vec<i64>, n: i64 }\n"
            ++ "struct N { v: i64, next: Option<&N> }\n"
            ++ "enum E { A, B(Vec<u8>), C(P) }\n"
            ++ "static S: Vec<i64> = Vec::new();\n"
            ++ "static F: i64 = 0;\n"
            ++ "fn add(v: &Vec<i64>) -> usize { for i in 0..40 { v.push(i); } F = F + 1; 1 }\n"
            ++ "fn sum(a: &[i64]) -> i64 { let s = 0; for x in a { s = s + *x; } s }\n"
            ++ "fn mk(n: i64) -> Vec<i64> { let v: Vec<i64> = Vec::new(); for i in 0..n { v.push(i); } v }\n"
            ++ "fn chg(v: Vec<i64>) -> Vec<i64> { v.push(100); if v.len() > 3 { return v; } v[0] = 9; v }\n"
            ++ "fn first(v: &Vec<i64>) -> Option<&i64> { v.get(0) }\n"
            ++ "fn early(n: i64) -> i64 { let v = mk(5); let w = if n == 1 { return 1; } else { mk(2) }; for i in 0..3 { let t = mk(i); if t.len() == 2 { return sum(&t) + w.len() as i64; } } 0 }\n"
            ++ "fn main() -> bool {\n"
            ++ "  let a = Vec::from([1, 2, 3]); let b = a; b.push(4); a[0] = 10; let u: Vec<u8> = Vec::from([1, 2]); u.push(3);\n"
            ++ "  let r1 = a.len() == 3 && b.len() == 4 && b[0] == 1 && a[0] == 10 && u == Vec::from([1u8, 2, 3]) && a != b && u[2] == 3;\n"
            ++ "  let c = mk(1); let y = c[add(&c)]; let c2 = mk(1); c2[{ add(&c2); 2 }] = { add(&c2); 7 }; let z = mk(1); let zs = z.get({ add(&z); 3 }); let c4 = mk(2); let w = c4[{ add(&c4); 1 }..{ add(&c4); 3 }][1];\n"
            ++ "  let r2 = y == 0 && c.len() == 41 && c2[2] == 7 && *zs.unwrap() == 2 && w == 0 && F == 6;\n"
            ++ "  let p = Vec::from([P { x: 1, c: 2 }; 2]); p.push(P { x: 5, c: 9 }); p.push(p[2]); p[0].x = 7; match p.get(1) { Some(q) => { q.x = 20; } None => { } } let q = p.pop().unwrap();\n"
            ++ "  let r3 = p.len() == 3 && p[0].x + p[1].x == 27 && q.x == 5 && q.c == 9 && p[2].c == 9 && p.get(3).is_none() && p.get(1).unwrap().x == 20;\n"
            ++ "  let arr: Vec<[u8; 3]> = Vec::new(); for i in 0..20 { arr.push([i as u8, 1, 2]); } let st = Vec::from([\"ab\", \"c\"]); st.push(\"def\"); let un: Vec<()> = Vec::new(); un.push(()); let os = Vec::from([Some(1), None]); os.push(Some(5)); let ps = Vec::from([&a[1], &b[3]]); let bs: Vec<bool> = Vec::new(); bs.push(true); let cs = Vec::from(['a', 'あ']);\n"
            ++ "  let r4 = arr[19][0] == 19 && arr.get(7).unwrap()[0] == 7 && st[2] == \"def\" && st[1].len() == 1 && un.pop().unwrap() == () && un.pop().is_none() && os[2].unwrap() == 5 && os[1].is_none() && *ps[0] + *ps[1] == 6 && bs[0] && cs.pop().unwrap() == 'あ';\n"
            ++ "  let s = Q { v: mk(3), n: 1 }; let s2 = s; s2.v.push(8); let vs = [mk(1), mk(2)]; vs[1].push(3); vs[0] = vs[1]; let o = Some(mk(4)); let e = E::B(Vec::from([7, 8])); S.push(3); S.push(4); let s3 = S; S = Vec::new(); let e2 = e;\n"
            ++ "  let r5 = s.v.len() == 3 && s2.v[3] == 8 && vs[0].len() == 3 && vs[0] == vs[1] && o.unwrap().len() == 4 && match &e2 { E::B(k) => k[1] == 8, _ => false } && s3.len() == 2 && S.len() == 0;\n"
            ++ "  let r6 = sum(&a) == 15 && sum(a.as_slice()) == 15 && sum(&a[1..]) == 5 && sum(mk(4).as_slice()) == 6 && mk(3)[2] == 2;\n"
            ++ "  r1 && r2 && r3 && r4 && r5 && r6 }"
        )
        `shouldReturn` (ExitSuccess, "true\n")
    it "値渡し・値返し・途中で抜ける形と get に、誤りも解放漏れも無い" $
      runValgrind
        ( "fn mk(n: i64) -> Vec<i64> { let v: Vec<i64> = Vec::new(); for i in 0..n { v.push(i); } v }\n"
            ++ "fn sum(a: &[i64]) -> i64 { let s = 0; for x in a { s = s + *x; } s }\n"
            ++ "fn chg(v: Vec<i64>) -> Vec<i64> { v.push(100); if v.len() > 3 { return v; } v[0] = 9; v }\n"
            ++ "fn first(v: &Vec<i64>) -> Option<&i64> { v.get(0) }\n"
            ++ "fn pp(v: &Vec<i64>) -> i64 { v.push(1); v[0] = 5; v.pop().unwrap() + v[0] + v.len() as i64 + sum(v) + sum(&v[..1]) }\n"
            ++ "fn early(n: i64) -> i64 { let v = mk(5); let w = if n == 1 { return 1; } else { mk(2) }; for i in 0..3 { let t = mk(i); if t.len() == 2 { return sum(&t) + w.len() as i64; } } 0 }\n"
            ++ "fn main() -> bool {\n"
            ++ "  let a = mk(3); let b = chg(a); let c = chg(Vec::from([1])); let x = Some(&a); let sl = &a[..]; let arr = [5, 6, 7]; let n = 0usize;\n"
            ++ "  let d = if b.len() > 3 { Vec::new() } else { b }; d.push(1u8 as i64); let e = match first(&a) { Some(p) => Vec::from([*p]), None => Vec::new() };\n"
            ++ "  for i in 0..3 { let t = mk(i); if i == 1 { continue; } n = n + t.len(); } let s = mk(6); while s.len() > 2 { s.pop(); } for p in &s { *p = *p + 1; } a.push(a[0]); a.push(a.pop().unwrap());\n"
            ++ "  b.len() == 4 && c[0] == 9 && c.len() == 2 && d[0] == 1 && e.len() == 1 && n == 2 && s == Vec::from([1, 2]) && early(1) == 1 && early(0) == 3 && pp(&s) == 20\n"
            ++ "  && arr.get(1).is_some() && *arr.get(2).unwrap() == 7 && arr.get(3).is_none() && sl.get(0).is_some() && (&arr).get(1..).unwrap().len() == 2 && arr.get(1..=2).unwrap()[1] == 7 && arr.get(2..4).is_none() && s.get(1..2).unwrap()[0] == 2 && s.get(3..).is_none() && arr[1..].get(0).unwrap() == &arr[1]\n"
            ++ "  && mk(3).get(1).is_some() && *mk(3).get(1).unwrap() == 1 && mk(3).get(0..2).unwrap().len() == 2 && mk(4).len() == 4 && mk(2) == mk(2) && mk(2) != mk(3) && Vec::from(&arr).len() == 3 && Vec::from(&arr[1..])[0] == 6 && x.is_some() && { let g = [0, 1]; mk(2).as_slice() == &g } }"
        )
        `shouldReturn` (ExitSuccess, "true\n")
    it "Vec・String の中の場所を使う式の途中で追記しても、移った後の領域を読み書きする" $
      runValgrind
        ( "struct P { a: [i64; 2], v: i64 }\n"
            ++ "struct Q { v: Vec<P> }\n"
            ++ "fn add(v: &Vec<[i64; 2]>) -> usize { for i in 0..40 { v.push([i, i]); } 1 }\n"
            ++ "fn addp(v: &Vec<P>) -> usize { for i in 0..40 { v.push(P { a: [i, i], v: i }); } 1 }\n"
            ++ "fn addo(v: &Vec<Option<i64>>) -> i64 { for i in 0..40 { v.push(None); } 9 }\n"
            ++ "fn mk2(v: &Vec<[i64; 2]>) -> [i64; 2] { add(v); [7, 8] }\n"
            ++ "fn two(x: [i64; 2], n: usize) -> i64 { x[0] + x[1] + n as i64 }\n"
            ++ "fn grow(s: &String) -> &str { for i in 0..40 { s.push_str(\"abcdef\"); } \"ab\" }\n"
            ++ "fn i0(n: usize) -> usize { n }\n"
            ++ "static G: Vec<[i64; 2]> = Vec::new();\n"
            ++ "fn t_idx() -> bool { let v = Vec::from([[1, 2]]); v[0][add(&v)] == 2 }\n"
            ++ "fn t_idx2() -> bool { let v = Vec::from([[1, 2]]); v[i0(0)][add(&v)] == 2 }\n"
            ++ "fn t_fidx() -> bool { let p = Vec::from([P { a: [1, 2], v: 3 }]); p[0].a[addp(&p)] == 2 }\n"
            ++ "fn t_rng() -> bool { let v = Vec::from([[1, 2]]); (&v[0][add(&v)..])[0] == 2 }\n"
            ++ "fn t_rng2() -> bool { let v = Vec::from([[1, 2]]); let one = [1]; &v[0][..add(&v)] == &one[..] }\n"
            ++ "fn t_addr() -> bool { let v = Vec::from([[1, 2]]); *&v[0][add(&v)] == 2 }\n"
            ++ "fn t_ptr() -> bool { let v = Vec::from([[1, 2]]); let r = &v; r[0][add(r)] == 2 }\n"
            ++ "fn t_fld() -> bool { let v = Vec::from([[1, 2]]); let p = Vec::from([P { a: [1, 2], v: 3 }]); let q = Q { v: p }; q.v[0].a[addp(&q.v)] == 2 }\n"
            ++ "fn t_glob() -> bool { G = Vec::new(); G.push([1, 2]); G[0][add(&G)] == 2 }\n"
            ++ "fn t_get() -> bool { let v = Vec::from([[1, 2]]); *v[0].get(add(&v)).unwrap() == 2 }\n"
            ++ "fn t_getr() -> bool { let v = Vec::from([[1, 2]]); v[0].get(add(&v)..).unwrap().len() == 1 }\n"
            ++ "fn t_cmp() -> bool { let v = Vec::from([[1, 2]]); v[0] == { add(&v); [1, 2] } }\n"
            ++ "fn t_cmp2() -> bool { let v = Vec::from([[1, 2]]); (v[0] == mk2(&v)) == false }\n"
            ++ "fn t_cmpl() -> bool { let v = Vec::from([[1, 2]]); ({ add(&v); [1, 2] }) == v[0] }\n"
            ++ "fn t_vcmp() -> bool { let v = Vec::from([[1, 2]]); v != { add(&v); Vec::from([[1, 2]]) } }\n"
            ++ "fn t_scmp() -> bool { let v = Vec::from([[1, 2]]); let p = Vec::from([P { a: [1, 2], v: 3 }]); v[0] != mk2(&v) && p[0].a == { addp(&p); [1, 2] } }\n"
            ++ "fn t_str() -> bool { let s = String::from(\"ab\"); s != grow(&s) }\n"
            ++ "fn t_str2() -> bool { let s = String::from(\"ab\"); let t = s; (s < { grow(&s); t }) == false }\n"
            ++ "fn t_asl() -> bool { let v = Vec::from([[1, 2]]); v[0] = [add(&v) as i64, 5]; v[0][1] == 5 && v.len() == 41 }\n"
            ++ "fn t_asf() -> bool { let v = Vec::from([[1, 2]]); v[0] = mk2(&v); v[0][1] == 8 && v.len() == 41 }\n"
            ++ "fn t_asp() -> bool { let v = Vec::from([[1, 2]]); let p = Vec::from([P { a: [1, 2], v: 3 }]); p[0] = P { a: [3, 4], v: addp(&p) as i64 }; p[0].v == 1 }\n"
            ++ "fn t_asc() -> bool { let v = Vec::from([[1, 2]]); let w = [[0, 0], [0, 0]]; w[add(&v)] = v[0]; w[1][1] == 2 }\n"
            ++ "fn t_ascv() -> bool { let v = Vec::from([[1, 2]]); let w = Vec::from([[0, 0], [0, 0]]); w[add(&v)] = v[0]; w[1][1] == 2 }\n"
            ++ "fn t_ascs() -> bool { let v = Vec::from([[1, 2]]); v[add(&v)] = v[0]; v[1][1] == 2 }\n"
            ++ "fn t_elem() -> bool { let v = Vec::from([[1, 2]]); v[0][add(&v)] = 6; v[0][1] == 6 }\n"
            ++ "fn t_call() -> bool { let v = Vec::from([[1, 2]]); two(v[0], add(&v)) == 4 }\n"
            ++ "fn t_lit() -> bool { let v = Vec::from([[1, 2]]); let z = [v[0], { add(&v); [3, 4] }]; z[0][1] == 2 }\n"
            ++ "fn t_opt() -> bool { let o = Vec::from([Some(1)]); o[0].unwrap_or(addo(&o)) == 1 }\n"
            ++ "fn t_opt2() -> bool { let o = Vec::from([None, Some(1)]); o[0].unwrap_or(addo(&o)) == 9 }\n"
            ++ "fn t_mat() -> bool { let o = Vec::from([Some(5)]); match o[0] { Some(x) => { addo(&o); x == 5 }, None => false } }\n"
            ++ "fn t_forin() -> bool { let v = Vec::from([[1, 2]]); for x in &v[0] { add(&v); } true }\n"
            ++ "fn t_ord() -> bool { let v = Vec::from([[1, 2]]); let k = 0; let r = v[{ k = k * 10 + 1; 0 }][{ k = k * 10 + 2; add(&v) }] == 2; r && k == 12 }\n"
            ++ "fn t_ord2() -> bool { let v = Vec::from([[1, 2]]); let k = 0usize; let r = v[k][{ k = 1; add(&v); 1 }] == 2; r }\n"
            ++ "fn t_rptr() -> bool { let v = Vec::from([[1, 2]]); let w = Vec::from([[5, 6]]); let r = &w; r[0][{ r = &v; add(&w) }] == 6 }\n"
            ++ "fn t_deref() -> bool { let v = Vec::from([[1, 2]]); let r = &v; (*r)[0][add(r)] == 2 }\n"
            ++ "fn t_getp() -> bool { let p = Vec::from([P { a: [1, 2], v: 3 }]); *p[i0(0)].a.get(addp(&p)).unwrap() == 2 }\n"
            ++ "fn t_strr() -> bool { let s = String::from(\"abc\"); &s[..{ grow(&s); 2 }] == \"ab\" && s.get({ grow(&s); 1 }..3).unwrap() == \"bc\" }\n"
            ++ "fn t_strl() -> bool { let s = String::from(\"b\"); (s < { grow(&s); \"c\" }) && (s > { grow(&s); \"a\" }) && (s <= { grow(&s); \"bb\" }) && (s >= { grow(&s); \"bb\" }) == false }\n"
            ++ "fn t_strp() -> bool { let s = String::from(\"b\"); let t = &s; t == { grow(t); \"x\" } == false }\n"
            ++ "fn t_vref() -> bool { G = Vec::new(); G.push([1, 2]); G == { let c = G; add(&G); c } == false }\n"
            ++ "fn t_val() -> bool { let v = Vec::from([[1, 2]]); let x = v[0][add(&v)] + v[0][add(&v)] as i64; x == 4 && v.len() == 81 }\n"
            ++ "fn t_nest() -> bool { let m = Vec::from([[[1, 2], [3, 4]], [[5, 6], [7, 8]]]); let f = 0; m[0][{ m.push(m[0]); m.push(m[0]); 1 }][{ m.push(m[1]); m.push(m[1]); 1 }] == 4 }\n"
            ++ "fn t_tmpb() -> bool { let v = Vec::from([[1, 2]]); Vec::from([[1, 2]])[0][add(&v)] == 2 }\n"
            ++ "fn t_forok() -> bool { let v = Vec::from([[1, 2]]); for x in &v[0] { v[0][1] = 9; *x = 3; } v[0][0] == 3 }\n"
            ++ "fn t_slv() -> bool { let a = [1, 2]; let w = Vec::from([&a[..]]); let n = 0; for x in w[0] { w.push(&a[1..]); n = n + *x; } n == 3 }\n"
            ++ "fn t_find() -> bool { let s = String::from(\"xab\"); s.find(grow(&s)).unwrap() == 1 }\n"
            ++ "fn t_bnd() -> bool { let s = String::from(\"xab\"); s.is_char_boundary({ grow(&s); 2 }) }\n"
            ++ "fn t_pstr() -> bool { let s = String::from(\"xab\"); s.push_str(grow(&s)); s.len() == 245 }\n"
            ++ "fn t_conc() -> bool { let s = String::from(\"xab\"); let t = s + grow(&s); t == \"xabab\" }\n"
            ++ "fn t_rng3() -> bool { let w = Vec::from([[1, 2, 3, 4]]); let k = 0; let g = 0; let r = &w[0][{ k = k * 10 + 1; w.push([0; 4]); w.push([0; 4]); 1 }..{ k = k * 10 + 2; w.push([0; 4]); w.push([0; 4]); 3 }]; r.len() == 2 && r[0] == 2 && k == 12 && g == 0 }\n"
            ++ "fn t_rng4() -> bool { let v = Vec::from([[1, 2]]); (&v[{ add(&v); 0 }..{ add(&v); 2 }])[1][0] == 0 && v.get({ add(&v); 1 }..={ add(&v); 2 }).unwrap()[1][1] == 1 }\n"
            ++ "fn t_rng5() -> bool { let v = Vec::from([[1, 2]]); let s = String::from(\"xabc\"); s.get({ grow(&s); 1 }..{ grow(&s); 3 }).unwrap() == \"ab\" && v[0].get({ add(&v); 0 }..{ add(&v); 1 }).unwrap()[0] == 1 }\n"
            ++ "fn main() -> i64 {\n"
            ++ "if !t_idx() { return 1; }\n"
            ++ "if !t_idx2() { return 2; }\n"
            ++ "if !t_fidx() { return 3; }\n"
            ++ "if !t_rng() { return 4; }\n"
            ++ "if !t_rng2() { return 5; }\n"
            ++ "if !t_addr() { return 6; }\n"
            ++ "if !t_ptr() { return 7; }\n"
            ++ "if !t_fld() { return 8; }\n"
            ++ "if !t_glob() { return 9; }\n"
            ++ "if !t_get() { return 10; }\n"
            ++ "if !t_getr() { return 11; }\n"
            ++ "if !t_cmp() { return 12; }\n"
            ++ "if !t_cmp2() { return 13; }\n"
            ++ "if !t_cmpl() { return 14; }\n"
            ++ "if !t_vcmp() { return 15; }\n"
            ++ "if !t_scmp() { return 16; }\n"
            ++ "if !t_str() { return 17; }\n"
            ++ "if !t_str2() { return 18; }\n"
            ++ "if !t_asl() { return 19; }\n"
            ++ "if !t_asf() { return 20; }\n"
            ++ "if !t_asp() { return 21; }\n"
            ++ "if !t_asc() { return 22; }\n"
            ++ "if !t_ascv() { return 23; }\n"
            ++ "if !t_ascs() { return 24; }\n"
            ++ "if !t_elem() { return 25; }\n"
            ++ "if !t_call() { return 26; }\n"
            ++ "if !t_lit() { return 27; }\n"
            ++ "if !t_opt() { return 28; }\n"
            ++ "if !t_opt2() { return 29; }\n"
            ++ "if !t_mat() { return 30; }\n"
            ++ "if !t_forin() { return 31; }\n"
            ++ "if !t_ord() { return 32; }\n"
            ++ "if !t_ord2() { return 33; }\n"
            ++ "if !t_rptr() { return 34; }\n"
            ++ "if !t_deref() { return 35; }\n"
            ++ "if !t_getp() { return 36; }\n"
            ++ "if !t_strr() { return 37; }\n"
            ++ "if !t_strl() { return 38; }\n"
            ++ "if !t_strp() { return 39; }\n"
            ++ "if !t_vref() { return 40; }\n"
            ++ "if !t_val() { return 41; }\n"
            ++ "if !t_nest() { return 42; }\n"
            ++ "if !t_tmpb() { return 43; }\n"
            ++ "if !t_forok() { return 44; }\n"
            ++ "if !t_slv() { return 45; }\n"
            ++ "if !t_find() { return 46; }\n"
            ++ "if !t_bnd() { return 47; }\n"
            ++ "if !t_pstr() { return 48; }\n"
            ++ "if !t_conc() { return 49; }\n"
            ++ "if !t_rng3() { return 50; }\n"
            ++ "if !t_rng4() { return 51; }\n"
            ++ "if !t_rng5() { return 52; }\n"
            ++ "0 }"
        )
        `shouldReturn` (ExitSuccess, "0\n")
    it "別のソースの構造体を要素にする" $
      withSources
        [ ("lib.sl", "pub struct P { pub x: i64, pub y: u8 }\npub static ALL: Vec<P> = Vec::new();\npub fn mk(n: i64) -> Vec<P> { let v: Vec<P> = Vec::new(); for i in 0..n { v.push(P { x: i, y: 1 }); } ALL = v; v }\npub fn last(v: &Vec<P>) -> &P { &v[v.len() - 1] }"),
          ("main.sl", "import \"lib.sl\";\nfn main() -> i64 { let v = mk(5); v.push(P { x: 30, y: 7 }); ALL.push(v[1]); last(&v).x + last(&ALL).x + v.len() as i64 + ALL.len() as i64 - 1 }")
        ]
        ( \dir -> do
            r <- build (BuildOpts [dir </> "main.sl", dir </> "lib.sl"] (dir </> "prog") Link Nothing)
            r `shouldBe` Right ()
            readProcess (dir </> "prog") [] ""
        )
        `shouldReturn` "42\n"
    it "実行時エラー" $ do
      let fails body = withSources [("main.sl", "fn main() { let v = Vec::from([1]); let n = 2usize; " ++ body ++ " }")] $ \dir -> do
            r <- build (BuildOpts [dir </> "main.sl"] (dir </> "prog") Link Nothing)
            r `shouldBe` Right ()
            (\(code, out, _) -> (code, out)) <$> readProcessWithExitCode (dir </> "prog") [] ""
      fails "v[1];" `shouldReturn` (ExitFailure 1, "index out of bounds\n")
      fails "v.pop(); v[0] = 1;" `shouldReturn` (ExitFailure 1, "index out of bounds\n")
      fails "&v[0..n];" `shouldReturn` (ExitFailure 1, "slice range out of bounds\n")
      fails "v.pop(); v.pop().unwrap();" `shouldReturn` (ExitFailure 1, "called unwrap() on a None value\n")

  describe "ヒープを持つ要素の Vec（compile）" $ do
    let fnsOf body = (\(fns, _, _) -> [(n, [f | ICall f _ _ <- is, f `elem` [".Lbuf_clone", ".Lbuf_drop", ".Lclone_ty0", ".Ldrop_ty0"]]) | (n, _, is) <- fns, take 2 n == ".L"]) <$> (tokenize ("struct T { kids: Vec<T> }\nfn main() { " ++ body ++ " }") >>= parse >>= compileMain)
    it "ヒープを持たない要素なら、型ごとの関数を作らない" $
      fnsOf "let v = Vec::from([1]); let w = v;" `shouldBe` Right []
    it "要素を順に解放してから、領域を解放する" $
      fnsOf "let v: Vec<String> = Vec::new();" `shouldBe` Right [(".Ldrop_ty0", [".Lbuf_drop", ".Lbuf_drop"])]
    it "自分自身を含む型でも、関数は型ごとに1つ" $
      (map fst <$> fnsOf "let t = T { kids: Vec::new() }; let u = t;") `shouldSatisfy` either (const False) ((== 4) . length)

  describe "ヒープを持つ要素の Vec（意味論エラー）" $ do
    let compileSource src = fmap (const ()) (tokenize src >>= parse >>= compileMain)
        decls = "struct Tree { name: String, kids: Vec<Tree> }\nfn mk() -> Vec<String> { Vec::new() }\nfn leaf() -> Tree { Tree { name: String::new(), kids: Vec::new() } }\n"
        source body = decls ++ "fn f(v: Vec<String>, vv: Vec<Vec<i64>>, t: Tree) {\n" ++ body ++ "\n}\nfn main() {}"
        body `failsWith` msg = compileSource (source body) `shouldBe` Left msg
        item `declFails` msg = compileSource (decls ++ item ++ "\nfn main() {}") `shouldBe` Left msg
    it "大きさの決まらない型" $ do
      "struct A { x: Option<A> }" `declFails` "recursive struct has infinite size: A"
      "struct A { x: [A; 2], v: Vec<A> }" `declFails` "recursive struct has infinite size: A"
      compileSource (decls ++ "enum E { N(i64), L(Vec<E>) }\nstruct A { b: Vec<B> }\nstruct B { a: Option<A> }\nstatic T: Vec<Tree> = Vec::new();\nfn main() {}") `shouldBe` Right ()
    it "比較と型" $ do
      "v == v;" `failsWith` "cannot compare Vec<String> (elements of type String cannot be compared)"
      "vv == vv;" `failsWith` "cannot compare Vec<Vec<i64>> (elements of type Vec<i64> cannot be compared)"
      "t.kids == t.kids;" `failsWith` "cannot compare structs"
      "v.push(\"a\");" `failsWith` "type mismatch: expected String, found &str"
      "let x = Vec::from([Vec::new()]);" `failsWith` "cannot infer element type of Vec (add a type annotation)"
    it "先に無くなる値を指すもの" $ do
      "fn g() -> &str { let w = mk(); w[0].as_str() }" `declFails` "cannot return reference to local variable: w"
      "fn g() -> &String { let w = mk(); &w[0] }" `declFails` "cannot return reference to local variable: w"
      "fn g() -> &str { let u = leaf(); u.kids[0].name.as_str() }" `declFails` "cannot return reference to local variable: u"
      "let x = mk()[0].as_str();" `failsWith` "cannot keep reference to a temporary value"
      "mk()[0].push('a');" `failsWith` "cannot modify a temporary value"
      "let x = { let w = mk(); w[0].as_str() };" `failsWith` "cannot keep reference to local variable outside its block: w"
    it "for でたどっている間の変更" $ do
      "for s in &v { v.push(*s); }" `failsWith` "cannot modify v while iterating over it"
      "for x in &vv[0] { vv[1].push(1); }" `failsWith` "cannot modify vv[_] while iterating over it"
      "for c in &t.kids { t.kids[0].kids.push(*c); }" `failsWith` "cannot modify t.kids[_].kids while iterating over t.kids"
      "for c in v[0].chars() { v.push(String::new()); }" `failsWith` "cannot modify v while iterating over v[_]"
      compileSource (source "for s in &v { s.push('!'); } for c in &t.kids { t.name.push('a'); c.kids.push(leaf()); }") `shouldBe` Right ()

  describe "compile + codegen + gcc（ヒープを持つ要素の Vec の結合テスト）" $ do
    it "sample/samp088-0.sl" $
      (readFile "sample/samp088-0.sl" >>= compileSourceAndRun) `shouldReturn` "42"
    it "いろいろな要素・木・途中で抜ける形に、誤りも解放漏れも無い" $
      runValgrind
        ( "struct Tree { name: String, kids: Vec<Tree> }\n"
            ++ "struct P { s: String, n: i64, t: [String; 2] }\n"
            ++ "enum Expr { Num(i64), Add(Vec<Expr>), Neg(Vec<Expr>), Var(String) }\n"
            ++ "struct A { bs: Vec<B>, n: i64 }\n"
            ++ "struct B { a: Option<A2>, s: String }\n"
            ++ "struct A2 { bs: Vec<B> }\n"
            ++ "static S: Vec<String> = Vec::new();\n"
            ++ "static T: Tree = Tree { name: String::new(), kids: Vec::new() };\n"
            ++ "fn st(s: &str) -> String { s.to_string() }\n"
            ++ "fn leaf(s: &str) -> Tree { Tree { name: st(s), kids: Vec::new() } }\n"
            ++ "fn words(n: i64) -> Vec<String> { let v: Vec<String> = Vec::new(); for i in 0..n { v.push(st(\"w\")); v[v.len() - 1].push_str(\"xy\"); } v }\n"
            ++ "fn count(t: &Tree) -> i64 { let n = 1; for k in &t.kids { n = n + count(k); } n }\n"
            ++ "fn eval(e: &Expr) -> i64 { match e { Expr::Num(n) => *n, Expr::Add(es) => { let s = 0; for x in es { s = s + eval(x); } s }, Expr::Neg(es) => 0 - eval(&(*es)[0]), Expr::Var(s) => s.len() as i64 } }\n"
            ++ "fn take(v: Vec<String>) -> usize { v.push(st(\"z\")); v.len() }\n"
            ++ "fn early(c: i64) -> i64 { let v = words(2); v.push({ let q = words(3); if c == 1 { return 1; } q[0] }); let w = Vec::from([st(\"a\"), if c == 2 { return 2; } else { st(\"b\") }]); for s in &v { let u = words(2); if c == 3 { return 3; } if c == 4 { break; } } v.len() as i64 + w.len() as i64 }\n"
            ++ "fn main() -> bool {\n"
            ++ "  let v = words(5); let w = v; w[0] = st(\"new\"); w.push(v[1]); w.push(w[0]); v[2].push('!'); let p0 = w.pop().unwrap(); w.pop();\n"
            ++ "  let r1 = v[0] == \"wxy\" && w[0] == \"new\" && p0 == \"new\" && v[2] == \"wxy!\" && w[2] == \"wxy\" && w.len() == 5 && take(v) == 6 && v.len() == 5;\n"
            ++ "  let t = leaf(\"root\"); t.kids.push(leaf(\"a\")); t.kids.push(leaf(\"b\")); t.kids[1].kids.push(leaf(\"c\")); t.kids.push(t); let u = t; u.kids[0].name = st(\"zz\"); u.kids[1].kids[0].name.push_str(\"c2\"); let n1 = count(&t);\n"
            ++ "  let r2 = n1 == 8 && t.kids[0].name == \"a\" && u.kids[1].kids[0].name == \"cc2\" && t.kids[2].kids.len() == 2; t = t.kids[1]; let r3 = t.name == \"b\" && count(&t) == 2; t.kids = u.kids; t.kids.pop(); T = t; T.kids.push(leaf(\"g\")); T = T.kids[0];\n"
            ++ "  let e = Expr::Add(Vec::from([Expr::Num(3), Expr::Neg(Vec::from([Expr::Num(1)])), Expr::Var(st(\"abcd\"))])); let e2 = e; match &e2 { Expr::Add(es) => { es.push(Expr::Num(10)); } _ => { } }\n"
            ++ "  let r4 = eval(&e) == 6 && eval(&e2) == 16 && T.name == \"zz\";\n"
            ++ "  let vv: Vec<Vec<i64>> = Vec::new(); for i in 0..6 { vv.push(Vec::new()); for j in 0..i { vv[i as usize].push(j); } } let vw = vv; vw[3][0] = 9; vw[5] = vw[3]; vw[5].push(1);\n"
            ++ "  let r5 = vv[3][0] == 0 && vw[5].len() == 4 && vw[5][0] == 9 && vw[3].len() == 3 && vv[5].len() == 5 && vw.get(2).unwrap().len() == 2 && vv.get(6).is_none() && vv[4].get(1..3).unwrap()[1] == 2;\n"
            ++ "  let o: Vec<Option<String>> = Vec::from([Some(st(\"a\")), None]); o.push(Some(st(\"b\"))); let o2 = o; o2[1] = Some(st(\"c\")); let x = o2.pop().unwrap().unwrap(); let ps = Vec::from([P { s: st(\"s\"), n: 1, t: [st(\"1\"), st(\"2\")] }]); ps.push(ps[0]); ps[1].t[1].push('3'); let ar = [words(1), words(2)]; let va = Vec::from(ar); let sl = Vec::from(&ar[1..]); let sa = Vec::from(&ar); let arr: Vec<[String; 2]> = Vec::from([[st(\"p\"), st(\"q\")]]); arr.push(arr[0]);\n"
            ++ "  let r6 = x == \"b\" && o[1].is_none() && o2[1].is_some() && o2[1].unwrap() == \"c\" && ps[0].t[1] == \"2\" && ps[1].t[1] == \"23\" && va[1].len() == 2 && ar[1].len() == 2 && sl[0][1] == \"wxy\" && sa.len() == 2 && arr[1][1] == \"q\" && words(3)[1] == \"wxy\" && words(3)[2].len() == 3 && words(2).get(1).unwrap().len() == 3 && Vec::from(v.as_slice()).len() == 5;\n"
            ++ "  S.push(st(\"k\")); S.push(S[0]); let s2 = S; S = Vec::new(); let oo = Some(words(2)); let o3 = oo; let b = B { a: Some(A2 { bs: Vec::from([B { a: None, s: st(\"in\") }]) }), s: st(\"o\") }; let b2 = b; let aa = A { bs: Vec::from([b]), n: 1 }; let a3 = aa; a3.bs.pop(); words(2);\n"
            ++ "  r1 && r2 && r3 && r4 && r5 && r6 && s2.len() == 2 && s2[1] == \"k\" && S.len() == 0 && o3.unwrap().len() == 2 && aa.bs.len() == 1 && a3.bs.len() == 0 && early(1) == 1 && early(2) == 2 && early(3) == 3 && early(4) == 5 && early(0) == 5 }"
        )
        `shouldReturn` (ExitSuccess, "true\n")
    it "要素の中をたどる式の途中で追記しても、移った後の領域を読み書きする" $
      runValgrind
        ( "struct Tree { name: String, kids: Vec<Tree> }\n"
            ++ "fn st(s: &str) -> String { s.to_string() }\n"
            ++ "fn leaf(s: &str) -> Tree { Tree { name: st(s), kids: Vec::new() } }\n"
            ++ "fn add(v: &Vec<String>) -> &str { for i in 0..20 { v.push(st(\"n\")); } \"zz\" }\n"
            ++ "fn addi(v: &Vec<Vec<usize>>) -> usize { for i in 0..20 { v.push(Vec::from([7usize])); } 1 }\n"
            ++ "fn grow(t: &Tree) -> Tree { for i in 0..20 { t.kids.push(leaf(\"g\")); } leaf(\"x\") }\n"
            ++ "fn main() -> bool {\n"
            ++ "  let v = Vec::from([st(\"a\"), st(\"b\")]); v[0].push_str(add(&v)); v[1].push({ add(&v); 'c' }); v[{ v.push(st(\"q\")); 1 }].push_str(add(&v));\n"
            ++ "  let r1 = v[0] == \"azz\" && v[1] == \"bczz\" && v.len() == 63;\n"
            ++ "  let w = Vec::from([Vec::from([1usize, 2])]); w[0].push(addi(&w)); let r2 = w[0].len() == 3 && w[0][addi(&w)] == 2 && *w[0].get(addi(&w)).unwrap() == 2 && w[0].get(addi(&w)..).unwrap().len() == 2 && w[0] == { addi(&w); Vec::from([1usize, 2, 1]) };\n"
            ++ "  w[0][addi(&w)] = 5; let t = leaf(\"r\"); t.kids.push(leaf(\"k\")); t.kids[0].kids.push(grow(&t)); t.kids[0].name.push_str({ grow(&t); \"!\" });\n"
            ++ "  let r3 = w[0][1] == 5 && t.kids.len() == 41 && t.kids[0].kids[0].name == \"x\" && t.kids[0].name == \"k!\";\n"
            ++ "  let r4 = v[0].find(add(&v)).unwrap() == 1 && v[0] == { add(&v); \"azz\" } && &v[1][..{ add(&v); 2 }] == \"bc\" && v[1].get({ add(&v); 1 }..).unwrap() == \"czz\" && v[0].is_char_boundary({ add(&v); 3 });\n"
            ++ "  w[0].push({ w.push(Vec::new()); w[0].push(8); 9 }); v[0] = { add(&v); v[1] }; r1 && r2 && r3 && r4 && w[0].len() == 5 && w[0][4] == 9 && v[0] == \"bczz\" }"
        )
        `shouldReturn` (ExitSuccess, "true\n")
    it "別のソースの木を使う" $
      withSources
        [ ("lib.sl", "pub struct T { pub n: i64, pub kids: Vec<T> }\npub static ALL: Vec<T> = Vec::new();\npub fn leaf(n: i64) -> T { T { n: n, kids: Vec::new() } }\npub fn sum(t: &T) -> i64 { let s = t.n; for k in &t.kids { s = s + sum(k); } s }"),
          ("main.sl", "import \"lib.sl\";\nfn main() -> i64 { let t = leaf(1); t.kids.push(leaf(2)); t.kids[0].kids.push(T { n: 30, kids: Vec::from([leaf(4)]) }); ALL.push(t); ALL[0].n = 3; t = ALL.pop().unwrap(); sum(&t) + sum(&t.kids[0].kids[0].kids[0]) - 1 }")
        ]
        ( \dir -> do
            r <- build (BuildOpts [dir </> "main.sl", dir </> "lib.sl"] (dir </> "prog") Link Nothing)
            r `shouldBe` Right ()
            readProcess (dir </> "prog") [] ""
        )
        `shouldReturn` "42\n"

-- テストでコンパイルするソースのモジュール名（main.sl に当たる。シンボル名は _SL4main… になる）
testModule :: String
testModule = "main"

-- 幅の揃った値だけを並べた static の初期値（構造体でない static）
flat :: String -> Width -> [StaticInit] -> StaticData
flat name w vs = (name, case w of W64 -> 8; W32 -> 4; W8 -> 1, map (SVal w) vs)

-- テストのソース（testModule）で定義した fn・static のシンボル名
sym :: String -> String
sym = mangle testModule

-- 単一ソース（import なし）をコンパイルし、(main以外のfn, mainの戻り値型, mainの命令列) を返す。main は必須。
-- 命令列を検査するテスト用（static の初期値・公開シンボルは返さない）
-- スライス・&strのstaticのテストで使う定義
staticSlotsDecls :: String
staticSlotsDecls =
  "struct B { p: u8, arr: [i64; 4] }\nstruct M { a: u8, s: &str, b: u8, v: &[i64] }\nstruct Tree { v: i64, kids: &[Tree] }\nstatic S: &str = \"あい\";\nstatic E: &str = \"\";\nstatic T: [i64; 3] = [1, 2, 3];\nstatic U: [[i64; 2]; 2] = [[4, 5], [6, 7]];\nstatic V: &[i64] = &T;\nstatic R: [&[i64]; 3] = [&U[1], &LATE, &BX.arr];\nstatic MS: [M; 2] = [M { v: &LATE, b: 2, s: \"x\", a: 1 }, M { a: 3, s: \"hello\", b: 4, v: &U[0] }];\nstatic BX: B = B { p: 1, arr: [1, 1, 1, 9] };\nstatic LATE: [i64; 5] = [0, 0, 0, 0, 8];\nstatic D: [&str; 3] = [\"--\"; 3];\nstatic PS: &&str = &S;\nstatic LEAF: [Tree; 1] = [Tree { v: 0, kids: &LEAF }];\nstatic KIDS: [Tree; 2] = [Tree { v: 3, kids: &LEAF }, Tree { v: 4, kids: &LEAF }];\nstatic ROOT: Tree = Tree { v: 5, kids: &KIDS };\nfn sum(t: &Tree) -> i64 { if t == &LEAF[0] { return 0; } let n = t.v; let i: usize = 0; while i < t.kids.len() { n = n + sum(&t.kids[i]); i = i + 1; } n }\nfn len(m: M) -> i64 { (m.s.len() + m.v.len()) as i64 }\n"

-- スライス・&strの要素・フィールド・ポインタのテストで使う定義
slotsDecls :: String
slotsDecls =
  "struct Token { text: &str, kind: i64 }\nstruct M { a: u8, s: &str, b: u8, v: &[i64], c: i32 }\nstruct W { ms: [M; 2], tag: u8 }\nfn sum2(t: &[&[i64]]) -> i64 { let n = 0; let i: usize = 0; while i < t.len() { let j: usize = 0; while j < t[i].len() { n = n + t[i][j]; j = j + 1; } i = i + 1; } n }\nfn swap(w: W) -> W { let t = w.ms[0]; w.ms[0] = w.ms[1]; w.ms[1] = t; w }\nfn tok(n: i64) -> Token { Token { text: \"four\", kind: n } }\nfn words() -> [&str; 2] { [\"ab\", \"cde\"] }\nfn g(a: i64, s: &str, t: &[&str], n: [&str; 2], k: &&str, z: u8, q: &[i64], tk: Token) -> i64 { a + s.len() as i64 * 10 + t[1].len() as i64 * 100 + n[0].len() as i64 * 1000 + k.len() as i64 * 10000 + z as i64 * 100000 + q[1] * 1000000 + tk.text.len() as i64 * 10000000 }\n"

-- 一時値への直接のフィールドの参照・添字のテストで使う定義（LOG は呼び出しの順序と回数の記録）
tempDecls :: String
tempDecls =
  "struct Point { x: i64, y: i64 }\nstruct Rect { min: Point, max: Point, ws: [i64; 3] }\nstruct Ref { p: &Point, a: &[i64; 2] }\nstatic O: Point = Point { x: 3, y: 4 };\nstatic T: [i64; 2] = [5, 6];\nstatic LOG: i64 = 0;\nfn rect(d: i64) -> Rect { LOG = LOG * 10 + d; Rect { min: Point { x: d, y: 2 }, max: Point { x: 10, y: 20 }, ws: [d, d + 1, d + 2] } }\nfn arr(d: i64) -> [i64; 3] { LOG = LOG * 10 + d; [d, d + 1, d + 2] }\nfn pts() -> [Point; 2] { [Point { x: 1, y: 2 }, Point { x: 3, y: 4 }] }\nfn refs() -> Ref { Ref { p: &O, a: &T } }\nfn idx(d: i64) -> usize { LOG = LOG * 10 + d; 1 }\nfn add(a: Point, b: Point) -> i64 { a.x + b.x }\nfn first(d: i64) -> Point { if d == 0 { return pts()[0]; } rect(d).min }\n"

compileMain :: Program -> Either String ([(String, Type, [Instr])], Type, [Instr])
compileMain prog = do
  when (null [() | FnDecl _ "main" _ _ _ <- progFns prog]) $ Left "missing function: main"
  m <- compile testModule noImports prog
  case cmMain m of
    Just (mainType, mainInstrs) -> Right (cmFns m, mainType, mainInstrs)
    Nothing -> Left "missing function: main"

-- main以外のfnとmainから、1ソース分のアセンブリを組み立てる（公開シンボル・static なし）
codegenMain :: [(String, Type, [Instr])] -> Type -> [Instr] -> String
codegenMain fns finalType mainInstrs = codegen [] [] fns (Just (finalType, mainInstrs))

-- パース結果を (main以外のfn定義, mainの文の列, mainの末尾式) に分解する（main が無ければテスト失敗）
splitMain :: Program -> ([FnDecl], [Stmt], Expr)
splitMain (Program _ _ prog _ _ _) =
  case [body | FnDecl _ "main" _ _ body <- prog] of
    [(stmts, e)] -> ([d | d@(FnDecl _ name _ _ _) <- prog, name /= "main"], stmts, e)
    _ -> error "splitMain: expected exactly one main"

-- トークン列を main の本体として包んでパースする（文・式単位のパースのテスト用）
parseMain :: [Token] -> Either String ([FnDecl], [Stmt], Expr)
parseMain toks = splitMain <$> parse ([TFn, TIdent "main", TLParen, TRParen, TLBrace] ++ toks ++ [TRBrace])

compileAndRun :: TypeOf Expr -> Expr -> IO String
compileAndRun retTy expr =
  withSystemTempDirectory "hs006" $ \tmpDir -> do
    let asmPath = tmpDir </> "out.s"
        binPath = tmpDir </> "out"
    case compileMain (Program [] [] [FnDecl Private "main" [] retTy ([], expr)] [] [] []) of
      Left err -> error ("compile failed: " ++ err)
      Right (fns, finalType, instrs) -> do
        writeFile asmPath (codegenMain fns finalType instrs)
        _ <- readProcess "gcc" [asmPath, "-o", binPath] ""
        output <- readProcess binPath [] ""
        return (takeWhile (/= '\n') output)

-- ソース文字列からフルパイプライン（tokenize/parse/compile/codegen）を通して実行する。
buildAndRun :: (FilePath -> IO a) -> String -> IO a
buildAndRun runBinary src =
  withSystemTempDirectory "hs006" $ \tmpDir -> do
    let asmPath = tmpDir </> "out.s"
        binPath = tmpDir </> "out"
    case tokenize src >>= parse >>= compile testModule noImports of
      Left err -> error ("compile failed: " ++ err)
      Right m -> do
        writeFile asmPath (codegen (cmPublic m) (cmStatics m) (cmFns m) (cmMain m))
        _ <- readProcess "gcc" [asmPath, "-o", binPath] ""
        runBinary binPath

compileSourceAndRun :: String -> IO String
compileSourceAndRun = buildAndRun (\binPath -> takeWhile (/= '\n') <$> readProcess binPath [] "")

-- Valgrind で実行し、終了コードと標準出力を返す。メモリの使い方の誤り・解放漏れがあれば終了コードは 99 になる
-- （static が持つ領域は、終了時にも指されているので漏れに数えない）。Valgrind が無ければ保留にする。
-- ただし CI では失敗にし、検査されないまま成功するのを防ぐ（docs/step080.md 1.7）
runValgrind :: String -> IO (ExitCode, String)
runValgrind = buildAndRun runValgrindOn

-- ビルド済みのプログラムを Valgrind で実行する
runValgrindOn :: FilePath -> IO (ExitCode, String)
runValgrindOn binPath = do
  valgrind <- findExecutable "valgrind"
  ci <- lookupEnv "CI"
  case (valgrind, ci) of
    (Just path, _) -> readProcessWithExitCode path (opts ++ [binPath]) "" >>= checkStarted
    (Nothing, Just _) -> expectationFailure "valgrind not found" >> pure (ExitFailure 1, "")
    (Nothing, Nothing) -> pendingWith "valgrind not found (use the devShell)" >> pure (ExitFailure 1, "")
  where
    opts = ["-q", "--leak-check=full", "--errors-for-leak-kinds=definite,indirect,possible", "--error-exitcode=99"]
    -- glibc のシンボル情報（Ubuntu では libc6-dbg）が無いなど、Valgrind 自体が起動できないときは、その説明を表示する
    checkStarted (code, out, err) = do
      when ("valgrind: " `isInfixOf` err) $ expectationFailure err
      pure (code, out)

-- 非ゼロ終了するプログラム用: readProcess は非ゼロ終了時に例外を投げるため使えない。
compileSourceAndRunExit :: String -> IO (ExitCode, String)
compileSourceAndRunExit = buildAndRun $ \binPath -> do
  (code, out, _err) <- readProcessWithExitCode binPath [] ""
  return (code, takeWhile (/= '\n') out)

-- 複数ソースのビルドのテスト用: main.sl → lib/util.sl → lib/math.sl の順に import する（main の値は 10）
-- pub の Driver のテストで import するソース（非公開の const・static・fn を pub の定義から使う）
pubLib :: (FilePath, String)
pubLib =
  ( "lib.sl",
    "const BASE: i64 = 10;\npub const LIMIT: i64 = BASE * 2;\nstatic CALLS: i64 = 0;\n"
      ++ "fn helper(x: i64) -> i64 { CALLS = CALLS + 1; x + BASE }\npub fn add(x: i64) -> i64 { helper(x) }"
  )

multiSources :: [(FilePath, String)]
multiSources =
  [ ("main.sl", "import \"lib/util.sl\";\nfn main() -> i64 { add(sq(3), 1) }"),
    ("lib/util.sl", "import \"math.sl\";\npub fn add(a: i64, b: i64) -> i64 { a + b }\npub fn sq(x: i64) -> i64 { mul(x, x) }"),
    ("lib/math.sl", "pub fn mul(a: i64, b: i64) -> i64 { a * b }")
  ]

-- 一時ディレクトリにソース群を書き出してから action を実行する
withSources :: [(FilePath, String)] -> (FilePath -> IO a) -> IO a
withSources files action =
  withSystemTempDirectory "hs024" $ \dir -> do
    mapM_
      ( \(path, src) -> do
          createDirectoryIfMissing True (takeDirectory (dir </> path))
          writeFile (dir </> path) src
      )
      files
    action dir

-- システムのテンポラリディレクトリ（TMPDIR）を一時的に差し替えて action を実行する
withTmpDir :: FilePath -> IO a -> IO a
withTmpDir tmp action =
  bracket
    (lookupEnv "TMPDIR" <* setEnv "TMPDIR" tmp)
    (maybe (unsetEnv "TMPDIR") (setEnv "TMPDIR"))
    (const action)
