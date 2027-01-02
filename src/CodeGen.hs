module CodeGen (codegen) where

import Compiler (Instr (..), SliceUnit (..), StaticData, StaticInit (..), StaticItem (..), bufAppendSym, bufCloneSym, bufDropSym, frameSize, slotCount, strFindSym, strPopSym, strPushSym, unwrapErrorLabel, widthBytes)
import Data.List (elemIndex, groupBy, intercalate, mapAccumL, nub, union)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Parser (RangeEnd (..), Signedness (..), Type, TypeOf (..), Width (..))

-- -- Debug Printサンプル（pTraceShow: 純粋関数内, pTraceShowM: モナド内）
-- import Debug.Pretty.Simple (pTraceShow, pTraceShowM)

-- -- プリティ印刷が不要な場合
-- -- trace: 純粋関数内(既存の第一引数を表示、第二引数を返却)
-- -- print/putStrLn: IOモナド内
-- import Debug.Trace (trace)

-- 公開するシンボルの一覧＋static の初期値＋main以外の各fn（(名前, 戻り値の型, 命令列)）＋mainがあれば（戻り値の型, 命令列）から
-- 1ソース分のアセンブリ全体を組み立てる。
-- 一覧にある（pub の）fn・static だけを、他のオブジェクトファイルから参照できるよう .globl で公開する。
-- 非公開のものはファイルローカルなシンボルになる。mainはエントリポイントなので常に公開する（mainが無いソースもある）。
-- .text はファイル全体で一度だけ、各fnラベルはその後に、mainはmain:として
-- 最後に並べる（GASのラベル解決は出現順に依存しないため順序自体に意味はない）
codegen :: [String] -> [StaticData] -> [(String, Type, [Instr])] -> Maybe (Type, [Instr]) -> String
codegen public statics fns mainPart =
  unlines $
    ["    .section .text"]
      ++ concatMap genFn fns
      ++ maybe [] genMain mainPart
      ++ runtimeErrors
      ++ (if usesUnwrap then unwrapError else [])
      ++ bufRuntime
      ++ dataSection strLabel public statics
      ++ rodataSection
      ++ strLitSection strLits
      ++ ["    .section .note.GNU-stack,\"\",@progbits"]
  where
    allInstrs = map (\(_, _, is) -> is) fns ++ maybe [] (pure . snd) mainPart
    usesUnwrap = or [lbl == unwrapErrorLabel | instrs <- allInstrs, Jmp lbl <- instrs]
    calls name = or [callee == name | instrs <- allInstrs, ICall callee _ _ <- instrs]
    -- ヒープの領域を扱う関数（strPush は bufAppend を呼ぶ）。確保の失敗の処理は共用する
    bufRuntime =
      concat [(name ++ ":") : body | (name, body) <- allocators ++ [(bufDropSym, bufDrop) | calls bufDropSym || (fst <$> mainPart) == Just TOwnedStr] ++ [(strFindSym, strFind) | calls strFindSym]]
        ++ (if null allocators then [] else allocError)
    allocators = [(bufCloneSym, bufClone) | calls bufCloneSym || calls strPopSym] ++ [(strPopSym, strPop) | calls strPopSym] ++ [(bufAppendSym, bufAppend) | calls bufAppendSym || calls strPushSym] ++ [(strPushSym, strPush) | calls strPushSym]
    -- ファイルに現れる文字列リテラル（fn の中、static の初期値の順。同じ内容は1つにまとめる）と、そのラベル
    strLits = nub [bytes | instrs <- allInstrs, PushStr bytes <- instrs] `union` nub [bytes | (_, _, items) <- statics, SStr bytes <- concatMap itemValues items]
    strLabel bytes = strLitLabel (fromMaybe 0 (elemIndex bytes strLits))
    genFn (name, retTy, instrs) =
      globl public name
        ++ (name ++ ":")
        : prologueBody (frameSize instrs)
        ++ genBody strLabel instrs
        ++ epilogueRet retTy
    genMain (finalType, mainInstrs) =
      "    .globl main"
        : "main:"
        : prologueBody (frameSize mainInstrs)
        ++ genBody strLabel mainInstrs
        ++ epilogue finalType

-- 文字列リテラルのラベル（.L 付きのファイルローカルなラベル）
strLitLabel :: Int -> String
strLitLabel i = ".LstrLit" ++ show i

-- 文字列リテラルを .rodata に置く（UTF-8 のバイト列の後に NUL を1バイト付ける。.byte で書き、.s を ASCII に保つ）
strLitSection :: [[Int]] -> [String]
strLitSection [] = []
strLitSection strs =
  "    .section .rodata"
    : concat [[strLitLabel i ++ ":", "    .byte " ++ intercalate ", " (map show (bytes ++ [0]))] | (i, bytes) <- zip [0 :: Int ..] strs]

prologueBody :: Int -> [String]
prologueBody size =
  [ "    pushq %rbp",
    "    movq  %rsp, %rbp"
  ]
    ++ ["    subq  $" ++ show size ++ ", %rsp" | size > 0]

-- ユーザー定義関数の末尾: 操作スタックに残る戻り値を%raxへpopし、leave; retで戻る
-- （%raxはSysV AMD64の戻り値レジスタ。操作スタックは常に64bit正規化済みスロットのため、
-- 戻り値の論理型（i32/i64/bool）によらずpopq一本で正しい表現がそのまま取り出せる）。
-- 2スロットの値（スライス）は、最上段の2スロット目を%rdxへ、1スロット目を%raxへ取り出す
epilogueRet :: Type -> [String]
epilogueRet retTy =
  ["    popq  %rdx" | slotCount retTy == 2]
    ++ [ "    popq  %rax",
         "    leave",
         "    ret"
       ]

-- mainの戻り値の型ごとに printf への引数の渡し方を切り替える（main専用）。
-- 整数型・ポインタ型はそのまま値を %rsi に渡すが、bool は 0/1 を "true"/"false" 文字列へ分岐させる。
epilogue :: Type -> [String]
epilogue (TyInt sg w) = printfEpilogue (fmtLabel sg w)
epilogue TUsize = printfEpilogue ".LfmtU64"
epilogue (TPtr _) = printfEpilogue ".LfmtPtr"
-- () は何も出力しない（Rust の main と同様）
epilogue TUnit =
  [ "    xorl  %eax, %eax",
    "    leave",
    "    ret"
  ]
-- main の戻り値に配列は使えない（buildFnSigs でエラーになる。配列を返す fn は epilogueRet で戻り先のアドレスを返す）
epilogue (TArray _ _) = error "epilogue: array type cannot be the return type of main"
-- String は、アドレスを積んで終わる（compileReturnValue）。&str と同じ書式で表示してから解放する
epilogue TOwnedStr =
  [ "    popq  %rax",
    "    andq  $-16, %rsp",
    "    subq  $16, %rsp",
    "    movq  %rax, (%rsp)",
    "    movq  (%rax), %rdx",
    "    movq  8(%rax), %rsi",
    "    leaq  .LfmtStr(%rip), %rdi",
    "    xorl  %eax, %eax",
    "    call  printf",
    "    movq  (%rsp), %rdi",
    "    call  " ++ bufDropSym,
    "    xorl  %eax, %eax",
    "    leave",
    "    ret"
  ]
epilogue (TStruct _) = error "epilogue: struct type cannot be the return type of main"
epilogue (TEnum _ _) = error "epilogue: enum type cannot be the return type of main"
epilogue (TDataEnum _ _) = error "epilogue: enum type cannot be the return type of main"
epilogue (TVec _) = error "epilogue: Vec type cannot be the return type of main"
epilogue (TOption _) = error "epilogue: Option type cannot be the return type of main"
-- main の戻り値にスライスは使えない（buildFnSigs でエラーになる）
epilogue (TSlice _) = error "epilogue: slice type cannot be the return type of main"
-- &str は printf("%.*s\n", 長さ, 先頭ポインタ) で表示する（操作スタックの最上段が長さ、その下が先頭ポインタ）
epilogue TStr =
  [ "    popq  %rsi",
    "    popq  %rdx",
    "    andq  $-16, %rsp",
    "    leaq  .LfmtStr(%rip), %rdi",
    "    xorl  %eax, %eax",
    "    call  printf",
    "    xorl  %eax, %eax",
    "    leave",
    "    ret"
  ]
-- char は UTF-8 に符号化して、&str と同じ書式で表示する（ロケールによらない。docs/step073.md 1.4）。
-- 続くバイトを後ろから %rsi の位置へ書いていき、最後に先頭のバイトを書く（%edx は先頭のバイトの目印）
epilogue TChar =
  [ "    popq  %rax",
    "    andq  $-16, %rsp",
    "    subq  $16, %rsp",
    "    leaq  8(%rsp), %rsi",
    "    xorl  %edx, %edx",
    "    cmpl  $0x80, %eax",
    "    jb    .Lchar_lead",
    "    movl  $0xc0, %edx",
    "    cmpl  $0x800, %eax",
    "    jb    .Lchar_cont1",
    "    movl  $0xe0, %edx",
    "    cmpl  $0x10000, %eax",
    "    jb    .Lchar_cont2",
    "    movl  $0xf0, %edx"
  ]
    ++ contByte
    ++ [".Lchar_cont2:"]
    ++ contByte
    ++ [".Lchar_cont1:"]
    ++ contByte
    ++ [ ".Lchar_lead:",
         "    orl   %edx, %eax",
         "    decq  %rsi",
         "    movb  %al, (%rsi)",
         "    leaq  8(%rsp), %rdx",
         "    subq  %rsi, %rdx",
         "    xchgq %rsi, %rdx",
         "    leaq  .LfmtStr(%rip), %rdi",
         "    xorl  %eax, %eax",
         "    call  printf",
         "    xorl  %eax, %eax",
         "    leave",
         "    ret"
       ]
  where
    -- 下位6bitを継続バイト（0b10xxxxxx）として書き、残りを右へ詰める
    contByte =
      [ "    movl  %eax, %ecx",
        "    andl  $0x3f, %ecx",
        "    orl   $0x80, %ecx",
        "    decq  %rsi",
        "    movb  %cl, (%rsi)",
        "    shrl  $6, %eax"
      ]
epilogue TBool =
  [ "    popq  %rax",
    "    andq  $-16, %rsp",
    "    testq %rax, %rax",
    "    jne   .Lbool_true",
    "    leaq  .LstrFalse(%rip), %rdi",
    "    jmp   .Lbool_print",
    ".Lbool_true:",
    "    leaq  .LstrTrue(%rip), %rdi",
    ".Lbool_print:",
    "    xorl  %eax, %eax",
    "    call  printf",
    "    xorl  %eax, %eax",
    "    leave",
    "    ret"
  ]

-- printf(fmtLabel, 値) の形で末尾式を出力する共通処理（整数型/ポインタで共有、フォーマットラベルのみ差し替える）
printfEpilogue :: String -> [String]
printfEpilogue label =
  [ "    popq  %rsi",
    "    andq  $-16, %rsp",
    "    leaq  " ++ label ++ "(%rip), %rdi",
    "    xorl  %eax, %eax",
    "    call  printf",
    "    xorl  %eax, %eax",
    "    leave",
    "    ret"
  ]

-- ゼロ除算・配列の範囲外アクセス・部分スライスの不正な範囲（文字の途中を含む）のエラー処理は全関数で共通、ファイル全体で一度だけ出力する。
-- ユーザーの fn・static のシンボル名は _SL で始まる（Compiler の mangle）ので、puts・exit は常に libc のものに解決される
runtimeErrors :: [String]
runtimeErrors =
  [ ".Ldiv_zero_error:",
    "    andq  $-16, %rsp",
    "    leaq  .Lerrmsg(%rip), %rdi",
    "    call  puts",
    "    movl  $1, %edi",
    "    call  exit",
    ".Lindex_error:",
    "    andq  $-16, %rsp",
    "    leaq  .Lidxerrmsg(%rip), %rdi",
    "    call  puts",
    "    movl  $1, %edi",
    "    call  exit",
    ".Lslice_error:",
    "    andq  $-16, %rsp",
    "    leaq  .Lsliceerrmsg(%rip), %rdi",
    "    call  puts",
    "    movl  $1, %edi",
    "    call  exit",
    ".Lstr_boundary_error:",
    "    andq  $-16, %rsp",
    "    leaq  .Lboundaryerrmsg(%rip), %rdi",
    "    call  puts",
    "    movl  $1, %edi",
    "    call  exit"
  ]

-- None への unwrap() のエラー。unwrap() を使うファイルにだけ出力する（docs/step086.md 1.3）
unwrapError :: [String]
unwrapError =
  [ unwrapErrorLabel ++ ":",
    "    andq  $-16, %rsp",
    "    leaq  .Lunwraperrmsg(%rip), %rdi",
    "    call  puts",
    "    movl  $1, %edi",
    "    call  exit",
    "    .section .rodata",
    ".Lunwraperrmsg:",
    "    .string \"called unwrap() on a None value\"",
    "    .text"
  ]

-- ヒープの領域を複製する関数（元の先頭アドレス, 要素数, 書き込み先, 要素の大きさ）。書き込み先に 先頭アドレス・長さ・容量 を
-- 入れ、書き込み先のアドレスを返す。中身の後に、C へ渡すときのための NUL を1バイト置く。要素数 0 なら確保せず、
-- 空文字列のリテラルを指す容量 0 の値にする。String を使うファイルにだけ出力する（docs/step078.md 1.3）
bufClone :: [String]
bufClone =
  [ "    pushq %rbx",
    "    pushq %r12",
    "    pushq %r13",
    "    pushq %r14",
    "    subq  $8, %rsp",
    "    movq  %rdi, %rbx",
    "    movq  %rsi, %r12",
    "    movq  %rdx, %r13",
    "    leaq  .Lempty_buf(%rip), %rax",
    "    testq %rsi, %rsi",
    "    je    1f",
    "    imulq %rcx, %rsi",
    "    movq  %rsi, %r14",
    "    leaq  1(%rsi), %rdi",
    "    call  malloc",
    "    testq %rax, %rax",
    "    je    .Lalloc_error",
    "    movb  $0, (%rax,%r14)",
    "    movq  %rax, %rdi",
    "    movq  %rbx, %rsi",
    "    movq  %r14, %rcx",
    "    rep movsb",
    "1:",
    "    movq  %rax, (%r13)",
    "    movq  %r12, 8(%r13)",
    "    movq  %r12, 16(%r13)",
    "    movq  %r13, %rax",
    "    addq  $8, %rsp",
    "    popq  %r14",
    "    popq  %r13",
    "    popq  %r12",
    "    popq  %rbx",
    "    ret"
  ]

-- ヒープの領域を持つ値の末尾に追記する関数（対象のアドレス, 追記元, 要素数, 要素の大きさ）。0 を返す。
-- 容量が足りなければ、今の容量の2倍と必要な長さの大きいほうを確保し、元の中身と追記元を写し終えてから元の領域を
-- 解放する（追記元が元の領域の一部でもよい）。容量 0 はヒープの領域を持たないので解放しない。
-- 要素数 0 なら何も書き込まない（static の初期値は読み取り専用の領域を指すため。docs/step079.md 1.1・1.2）
bufAppend :: [String]
bufAppend =
  [ "    testq %rdx, %rdx",
    "    je    3f",
    "    pushq %rbx",
    "    pushq %r12",
    "    pushq %r13",
    "    pushq %r14",
    "    pushq %r15",
    "    movq  %rdi, %rbx",
    "    movq  %rsi, %r12",
    "    movq  %rdx, %r13",
    "    movq  %rcx, %r14",
    "    movq  8(%rbx), %rax",
    "    addq  %r13, %rax",
    "    movq  16(%rbx), %r15",
    "    cmpq  %r15, %rax",
    "    jbe   2f",
    "    addq  %r15, %r15",
    "    cmpq  %rax, %r15",
    "    cmovbq %rax, %r15",
    "    movq  %r15, %rdi",
    "    imulq %r14, %rdi",
    "    incq  %rdi",
    "    call  malloc",
    "    testq %rax, %rax",
    "    je    .Lalloc_error",
    "    movq  (%rbx), %rsi",
    "    movq  8(%rbx), %rcx",
    "    imulq %r14, %rcx",
    "    movq  %rax, %rdi",
    "    rep movsb",
    "    movq  %r13, %rcx",
    "    imulq %r14, %rcx",
    "    movq  %r12, %rsi",
    "    rep movsb",
    "    movb  $0, (%rdi)",
    "    movq  (%rbx), %rdi",
    "    movq  %rax, (%rbx)",
    "    addq  %r13, 8(%rbx)",
    "    cmpq  $0, 16(%rbx)",
    "    movq  %r15, 16(%rbx)",
    "    je    1f",
    "    call  free",
    "    jmp   1f",
    "2:",
    "    movq  8(%rbx), %rdi",
    "    imulq %r14, %rdi",
    "    addq  (%rbx), %rdi",
    "    movq  %r13, %rcx",
    "    imulq %r14, %rcx",
    "    movq  %r12, %rsi",
    "    rep movsb",
    "    movb  $0, (%rdi)",
    "    addq  %r13, 8(%rbx)",
    "1:",
    "    popq  %r15",
    "    popq  %r14",
    "    popq  %r13",
    "    popq  %r12",
    "    popq  %rbx",
    "3:",
    "    xorl  %eax, %eax",
    "    ret"
  ]

-- String の末尾に文字を追記する関数（対象のアドレス, 文字）。文字を UTF-8 にしてスタックに後ろから並べ、bufAppend を呼ぶ
strPush :: [String]
strPush =
  [ "    subq  $24, %rsp",
    "    leaq  16(%rsp), %r8",
    "    movl  %esi, %eax",
    "    movq  %r8, %rsi",
    "    xorl  %edx, %edx",
    "    cmpl  $0x80, %eax",
    "    jb    2f",
    "    movl  $0x1f, %r9d",
    "    movl  $0xc0, %edx",
    "1:",
    "    movl  %eax, %ecx",
    "    andl  $0x3f, %ecx",
    "    orl   $0x80, %ecx",
    "    decq  %rsi",
    "    movb  %cl, (%rsi)",
    "    shrl  $6, %eax",
    "    cmpl  %r9d, %eax",
    "    jbe   2f",
    "    shrl  $1, %r9d",
    "    shrl  $1, %edx",
    "    orl   $0x80, %edx",
    "    jmp   1b",
    "2:",
    "    orl   %edx, %eax",
    "    decq  %rsi",
    "    movb  %al, (%rsi)",
    "    movq  %r8, %rdx",
    "    subq  %rsi, %rdx",
    "    movl  $1, %ecx",
    "    call  .Lbuf_append",
    "    addq  $24, %rsp",
    "    ret"
  ]

-- String の末尾の文字を取り除く関数（対象のアドレス）。取り除いた文字を返す。空なら 0xffffffff を返す。
-- 末尾から継続バイトを戻って文字の先頭を %rdx に求め、復号してから、長さを縮めて末尾の NUL を書く。容量 0 なら中身は
-- 読み取り専用の領域（static の初期値）なので、書き込まずに、縮めた中身をヒープへ写す（docs/step086.md 1.5）
strPop :: [String]
strPop =
  [ "    movq  8(%rdi), %rcx",
    "    movl  $-1, %eax",
    "    testq %rcx, %rcx",
    "    je    5f",
    "    movq  (%rdi), %rsi",
    "    movq  %rcx, %rdx",
    "1:",
    "    decq  %rdx",
    "    je    2f",
    "    cmpb  $-64, (%rsi,%rdx)",
    "    jl    1b",
    "2:",
    "    movzbl (%rsi,%rdx), %eax",
    "    subq  %rdx, %rcx",
    "    cmpl  $0x80, %eax",
    "    jb    4f",
    "    movl  $0x7f, %r9d",
    "    shrl  %cl, %r9d",
    "    andl  %r9d, %eax",
    "    leaq  (%rsi,%rdx), %r8",
    "    jmp   6f",
    "3:",
    "    incq  %r8",
    "    movzbl (%r8), %r9d",
    "    andl  $0x3f, %r9d",
    "    shll  $6, %eax",
    "    orl   %r9d, %eax",
    "6:",
    "    decq  %rcx",
    "    jne   3b",
    "4:",
    "    cmpq  $0, 16(%rdi)",
    "    je    7f",
    "    movq  %rdx, 8(%rdi)",
    "    movb  $0, (%rsi,%rdx)",
    "5:",
    "    ret",
    "7:",
    "    pushq %rax",
    "    movq  %rdi, %rax",
    "    movq  %rsi, %rdi",
    "    movq  %rdx, %rsi",
    "    movq  %rax, %rdx",
    "    movl  $1, %ecx",
    "    call  " ++ bufCloneSym,
    "    popq  %rax",
    "    ret"
  ]

-- 文字列を探す関数（探される側の先頭アドレス, 長さ, 探す側の先頭アドレス, 長さ）。最初に一致する位置を返し、無ければ -1
-- （usize の最大値）を返す。先頭から1バイトずつずらして比べる（docs/step086.md 1.6）
strFind :: [String]
strFind =
  [ "    movq  %rdi, %r8",
    "    movq  %rdx, %r9",
    "    movq  %rcx, %r10",
    "    movq  %rsi, %r11",
    "    subq  %rcx, %r11",
    "    jb    2f",
    "    xorl  %eax, %eax",
    "1:",
    "    leaq  (%r8,%rax), %rdi",
    "    movq  %r9, %rsi",
    "    movq  %r10, %rcx",
    "    cmpq  %rcx, %rcx",
    "    repe cmpsb",
    "    je    3f",
    "    incq  %rax",
    "    cmpq  %r11, %rax",
    "    jbe   1b",
    "2:",
    "    movq  $-1, %rax",
    "3:",
    "    ret"
  ]

-- ヒープの領域を解放する関数（対象のアドレス）。容量 0 なら領域を持たないので何もしない。解放したら容量を 0 にし、
-- 対象のアドレスを返す（docs/step080.md 1.1）
bufDrop :: [String]
bufDrop =
  [ "    pushq %rdi",
    "    cmpq  $0, 16(%rdi)",
    "    je    1f",
    "    movq  $0, 16(%rdi)",
    "    movq  (%rdi), %rdi",
    "    call  free",
    "1:",
    "    popq  %rax",
    "    ret"
  ]

-- ヒープの領域を確保できなかったときの処理と、空文字列の領域
allocError :: [String]
allocError =
  [ ".Lalloc_error:",
    "    leaq  .Lallocerrmsg(%rip), %rdi",
    "    call  puts",
    "    movl  $1, %edi",
    "    call  exit",
    "    .section .rodata",
    ".Lempty_buf:",
    "    .byte 0",
    ".Lallocerrmsg:",
    "    .string \"memory allocation failed\""
  ]

-- static の初期値を .data セクションへ並べる（格納幅ごとに .quad/.long/.byte。static が無ければ何も出力しない）。
-- strLabel は文字列リテラルのバイト列からラベルを引く関数。.data 内のアドレスは PIE でもロード時の再配置（R_X86_64_RELATIVE）で解決される
dataSection :: ([Int] -> String) -> [String] -> [StaticData] -> [String]
dataSection _ _ [] = []
dataSection strLabel public statics = "    .section .data" : concatMap genStatic statics
  where
    genStatic (name, align, items) =
      globl public name
        ++ ["    .balign " ++ show align, name ++ ":"]
        ++ genItems items
    genItems = concatMap genGroup . groupBy sameWidth
    -- 同じ幅の値が続く間は1行にまとめる。構造体のパディングは .zero で置く
    sameWidth (SVal w1 _) (SVal w2 _) = w1 == w2
    sameWidth _ _ = False
    genGroup items = case items of
      (SVal w _ : _) -> ["    " ++ directive w ++ " " ++ intercalate ", " [initValue v | SVal _ v <- items]]
      -- 繰り返しは .rept で置く。アセンブルの速い .zero（すべて 0）・.fill（1つの整数）で書けるならそちらを使う。
      -- .fill の値は 4 バイトまでで、8 バイトの要素の上位は 0 になる（docs/step075.md 1.4）
      [SRepeat n [SVal w (SInt v)]]
        | v /= 0, w /= W64 || (v >= 0 && v < 2 ^ (32 :: Int)) -> ["    .fill " ++ intercalate ", " (map show [n, widthBytes w, v])]
      [item@(SRepeat n body)]
        | any (/= SInt 0) (itemValues item) -> ["    .rept " ++ show n] ++ genItems body ++ ["    .endr"]
      _ -> ["    .zero " ++ show (sum (map itemBytes items))]
    -- アドレスの定数はシンボル（＋オフセット）として書き、リンカ・ローダに埋めさせる
    initValue (SInt v) = show v
    initValue (SStr bytes) = strLabel bytes
    initValue (SAddr sym 0) = sym
    initValue (SAddr sym off) = sym ++ "+" ++ show off
    directive W64 = ".quad"
    directive W32 = ".long"
    directive W8 = ".byte"

-- 静的領域に並べるものに現れる値（繰り返しは1回分）
itemValues :: StaticItem -> [StaticInit]
itemValues (SVal _ v) = [v]
itemValues (SPad _) = []
itemValues (SRepeat _ items) = concatMap itemValues items

-- 静的領域に並べるものの大きさ（バイト）
itemBytes :: StaticItem -> Int
itemBytes (SVal w _) = widthBytes w
itemBytes (SPad n) = n
itemBytes (SRepeat n items) = n * sum (map itemBytes items)

-- 公開するシンボルなら .globl を出す（.globl の無いラベルはファイルローカルなシンボルになる）
globl :: [String] -> String -> [String]
globl public name = ["    .globl " ++ name | name `elem` public]

-- 書式文字列・エラーメッセージ。ラベルは .L 付きのファイルローカルなものにして、
-- ユーザーの fn・static のシンボルと衝突しないようにする
rodataSection :: [String]
rodataSection =
  [ "    .section .rodata",
    ".Lfmt32:",
    "    .string \"%d\\n\"",
    ".Lfmt64:",
    "    .string \"%ld\\n\"",
    ".LfmtU32:",
    "    .string \"%u\\n\"",
    ".LfmtU64:",
    "    .string \"%lu\\n\"",
    ".LfmtStr:",
    "    .string \"%.*s\\n\"",
    ".LfmtPtr:",
    "    .string \"%p\\n\"",
    ".LstrTrue:",
    "    .string \"true\\n\"",
    ".LstrFalse:",
    "    .string \"false\\n\"",
    ".Lerrmsg:",
    "    .string \"division by zero\"",
    ".Lidxerrmsg:",
    "    .string \"index out of bounds\"",
    ".Lsliceerrmsg:",
    "    .string \"slice range out of bounds\"",
    ".Lboundaryerrmsg:",
    "    .string \"string slice is not on a char boundary\""
  ]

fmtLabel :: Signedness -> Width -> String
fmtLabel Signed W32 = ".Lfmt32"
fmtLabel Signed W64 = ".Lfmt64"
fmtLabel Unsigned W32 = ".LfmtU32"
fmtLabel Unsigned W64 = ".LfmtU64"
-- u8 はゼロ拡張済みなので %u で表示する（i8 は無いが、同じく32bitの書式で表示できる）
fmtLabel Unsigned W8 = ".LfmtU32"
fmtLabel Signed W8 = ".Lfmt32"

-- 関数本体の命令列をアセンブリへ変換する。ICall（ユーザー関数呼び出し）の直前のスタックアライメントと、
-- JmpDrop（break/continue）で捨てる値の数を静的に決めるため、操作スタックの深さ
-- （8バイトスロット単位、プロローグ直後＝16バイト境界を0とする）を左から右へ辿りながら生成する。
-- ブロック式により if/while/break/continue/return が式の途中（操作スタックが空でない位置）にも現れるため、
-- 深さはラベルごとに labelDepths で求めておき、ラベルの位置で置き直す。
-- 無条件ジャンプの後ろ（次のラベルまで）は到達不能なので深さは不明（Nothing）とし、そこの ICall のパディングはどちらでもよい
-- strLabel は文字列リテラルのバイト列からラベルを引く関数（PushStr 用）
genBody :: ([Int] -> String) -> [Instr] -> [String]
genBody strLabel instrs = concat (snd (mapAccumL genAt (Just 0) instrs))
  where
    depths = labelDepths instrs
    genAt depth (PushStr bytes) =
      ( (+ 1) <$> depth,
        [ "    leaq  " ++ strLabel bytes ++ "(%rip), %rax",
          "    pushq %rax"
        ]
      )
    genAt _ instr@(Label lbl) = (Map.lookup lbl depths, genInstr instr)
    genAt _ instr@(Jmp _) = (Nothing, genInstr instr)
    genAt depth (JmpDrop lbl) =
      let excess = fromMaybe 0 ((-) <$> depth <*> Map.lookup lbl depths)
       in (Nothing, ["    addq  $" ++ show (8 * excess) ++ ", %rsp" | excess > 0] ++ genInstr (Jmp lbl))
    genAt depth (ICall name n r) = ((+ (r - n)) <$> depth, genCall (fromMaybe 0 depth) n r name)
    genAt depth instr = ((+ stackDelta instr) <$> depth, genInstr instr)

-- 各ラベルの位置での操作スタックの深さ。命令列を左から右へ辿り、ラベルではフォールスルーの深さを採る。
-- 無条件ジャンプ（Jmp/JmpDrop）の後ろでフォールスルーが無ければ、それより前に現れた Jmp/JmpIfZero の深さを採る。
-- JmpDrop は飛び先の深さまで捨てて飛ぶので、深さの根拠にしない。
-- return の Jmp は値の下に余分な値を残して fn 末尾へ飛ぶことがあるが、fn 末尾はエピローグ（戻り値を上から取り出して leave）
-- だけなので害は無く、fn 末尾のラベルの深さもフォールスルーの深さを優先する
labelDepths :: [Instr] -> Map String Int
labelDepths = go (Just 0) Map.empty
  where
    go _ m [] = m
    go depth m (Label lbl : rest) = case depth of
      Just d -> go depth (Map.insert lbl d m) rest
      Nothing -> go (Map.lookup lbl m) m rest
    go depth m (Jmp lbl : rest) = go Nothing (record lbl depth m) rest
    go _ m (JmpDrop _ : rest) = go Nothing m rest
    go depth m (instr@(JmpIfZero lbl) : rest) =
      let depth' = (+ stackDelta instr) <$> depth
       in go depth' (record lbl depth' m) rest
    go depth m (instr : rest) = go ((+ stackDelta instr) <$> depth) m rest
    -- 先に決まった深さを優先する（フォールスルーで決まったラベルへの後方ジャンプでは上書きしない）
    record lbl (Just d) m = Map.insertWith (\_ old -> old) lbl d m
    record _ Nothing m = m

-- 各命令の操作スタックへの正味の増減（8バイトスロット単位）
stackDelta :: Instr -> Int
stackDelta (Push _) = 1
stackDelta (PushStr _) = 1
stackDelta (Load _ _) = 1
stackDelta (IAdd _) = -1
stackDelta (ISub _) = -1
stackDelta (IMul _) = -1
stackDelta (IDiv _) = -1
stackDelta (IDivU _) = -1
stackDelta (IRem _) = -1
stackDelta (IRemU _) = -1
stackDelta IAnd = -1
stackDelta IOr = -1
stackDelta IXor = -1
stackDelta (IShl _) = -1
stackDelta (ISar _) = -1
stackDelta (IShr _) = -1
stackDelta (INeg _) = 0
stackDelta (Store _ _) = -1
stackDelta ICmpEq = -1
stackDelta ICmpNe = -1
stackDelta ICmpLt = -1
stackDelta ICmpLe = -1
stackDelta ICmpGt = -1
stackDelta ICmpGe = -1
stackDelta ICmpLtU = -1
stackDelta ICmpLeU = -1
stackDelta ICmpGtU = -1
stackDelta ICmpGeU = -1
stackDelta INot = 0
stackDelta (JmpIfZero _) = -1
stackDelta (Jmp _) = 0
stackDelta (JmpDrop _) = 0
stackDelta (Label _) = 0
stackDelta ISext32 = 0
stackDelta IZext32 = 0
stackDelta IZext8 = 0
stackDelta (LoadAddr _) = 1
stackDelta (LoadInd _) = 0
stackDelta (StoreArg _ _ _) = 0
stackDelta (IBoundsCheck _) = 0
stackDelta (StoreInd _) = -2
stackDelta (ICall _ n r) = r - n
stackDelta IBoundsCheckDyn = -1
stackDelta (ISliceRange end _) = maybe (-1) (const (-2)) end
stackDelta IStrBoundary = -2
stackDelta (ISliceGet end _) = maybe 0 (const (-1)) end
stackDelta IDecodeChar = 1
stackDelta (LoadIndSlots n) = n - 1
stackDelta (StoreIndSlots n) = -(n + 1)
stackDelta (IMemCopy _) = -2
stackDelta (IMemEq _) = -1
stackDelta (ISliceEq _) = -3
stackDelta IStrCmp = -3
stackDelta INip = -1
stackDelta IPop = -1
stackDelta (LoadGlobal _ _) = 1
stackDelta (StoreGlobal _ _) = -1
stackDelta (LoadGlobalAddr _) = 1

-- n は引数のスロット数（スライスは先頭ポインタと長さで2つ）で、スロットごとに引数の位置を割り当てる。
-- 戻り値（r スロット）は call の後に %rax（2スロットなら続けて %rdx）から積む。
-- 引数が6スロット以下なら、呼び出し直前（＝n個の引数をレジスタへpopし終えた時点）の深さ d = depthAtCall - n が奇数のとき、
-- 16バイト境界からrspが8バイトずれるため、call前後に8バイトのパディングを挟んで補正する
-- （frameSizeを16の倍数に切り上げてあるため、プロローグ直後は常に16バイト境界にあることが前提）
genCall :: Int -> Int -> Int -> String -> [String]
genCall depthAtCall n r name
  | n <= length argRegs = genRegCall
  | otherwise = genStackCall
  where
    genRegCall =
      [ "    popq  " ++ argReg64 i | i <- reverse [0 .. n - 1]
      ]
        ++ ["    subq  $8, %rsp" | needsPad]
        ++ ["    call  " ++ name]
        ++ ["    addq  $8, %rsp" | needsPad]
        ++ pushRet
      where
        needsPad = odd (depthAtCall - n)
    -- 7個目以降の引数はスタック渡し（call時点で7個目が(%rsp)、8個目が8(%rsp)…）。
    -- 引数は左から右へ評価して積んであり、操作スタック上の並びがABIと逆になるため、最後の引数から順に
    -- pushqで複製して並べ直す。パディングは複製より先に積み（元の引数と複製の間に置き）、複製とcallの間に隙間を作らない。
    -- レジスタ渡しの分は元の位置からmovqで読み、call後に複製・パディング・元のn個をまとめて捨てる
    genStackCall =
      ["    subq  $8, %rsp" | pad == 1]
        ++ [ "    pushq " ++ show (8 * (2 * m + pad)) ++ "(%rsp)"
           | m <- [0 .. k - 1]
           ]
        ++ [ "    movq  " ++ show (8 * (n - 1 - i + k + pad)) ++ "(%rsp), " ++ argReg64 i
           | i <- [0 .. length argRegs - 1]
           ]
        ++ ["    call  " ++ name]
        ++ ["    addq  $" ++ show (8 * (n + k + pad)) ++ ", %rsp"]
        ++ pushRet
      where
        -- スタック渡しの引数の個数。m番目の複製は引数 n-1-m で、元の位置 8*m に、
        -- それまでのパディングと複製の分（pad + m スロット）を足した位置にある
        k = n - length argRegs
        pad = if odd (depthAtCall + k) then 1 else 0 :: Int
    pushRet = "    pushq %rax" : ["    pushq %rdx" | r == 2]

-- SysV AMD64の整数引数レジスタ（レジスタ渡しの分。7個目以降はスタック渡し）
argRegs :: [String]
argRegs = ["%rdi", "%rsi", "%rdx", "%rcx", "%r8", "%r9"]

-- SysV AMD64の整数引数レジスタ（0始まり、レジスタ渡しの6個分）
argReg64 :: Int -> String
argReg64 0 = "%rdi"
argReg64 1 = "%rsi"
argReg64 2 = "%rdx"
argReg64 3 = "%rcx"
argReg64 4 = "%r8"
argReg64 5 = "%r9"
argReg64 i = error ("argReg64: parameter index out of range: " ++ show i)

-- スタック渡しの引数（0始まりの番号 i >= 6）の %rbp 相対オフセット
stackArgOffset :: Int -> Int
stackArgOffset i = 16 + 8 * (i - length argRegs)

argReg32 :: Int -> String
argReg32 0 = "%edi"
argReg32 1 = "%esi"
argReg32 2 = "%edx"
argReg32 3 = "%ecx"
argReg32 4 = "%r8d"
argReg32 5 = "%r9d"
argReg32 i = error ("argReg32: parameter index out of range: " ++ show i)

argReg8 :: Int -> String
argReg8 0 = "%dil"
argReg8 1 = "%sil"
argReg8 2 = "%dl"
argReg8 3 = "%cl"
argReg8 4 = "%r8b"
argReg8 5 = "%r9b"
argReg8 i = error ("argReg8: parameter index out of range: " ++ show i)

-- u8 の算術は32bitの命令で行う（compile 側の opWidth）ため、W8 の算術命令は生成されない
noArith8 :: String -> [String]
noArith8 op = error (op ++ " W8: u8 arithmetic must be computed in 32bit (opWidth)")

-- 符号あり除算（商を %rax、剰余を %rdx に求める）。
-- 除数が-1のときは被除数の符号反転・除数1に置き換える。最小値/-1 で idiv が例外（#DE）を起こすのを避け、
-- 商は他の演算と同じく最小値へラップアラウンドさせる（negl/negq は最小値を自分自身へラップする）。剰余は 0 になる
divideSigned :: Width -> [String]
divideSigned W8 = noArith8 "IDiv/IRem"
divideSigned W64 =
  [ "    popq  %rcx",
    "    cmpq  $0, %rcx",
    "    je    .Ldiv_zero_error",
    "    popq  %rax",
    "    movq  %rax, %rdx",
    "    negq  %rdx",
    "    cmpq  $-1, %rcx",
    "    cmoveq %rdx, %rax",
    "    movq  $1, %rdx",
    "    cmoveq %rdx, %rcx",
    "    cqto",
    "    idivq %rcx"
  ]
divideSigned W32 =
  [ "    popq  %rcx",
    "    cmpq  $0, %rcx",
    "    je    .Ldiv_zero_error",
    "    popq  %rax",
    "    movl  %eax, %edx",
    "    negl  %edx",
    "    cmpl  $-1, %ecx",
    "    cmovel %edx, %eax",
    "    movl  $1, %edx",
    "    cmovel %edx, %ecx",
    "    cltd",
    "    idivl %ecx"
  ]

-- 符号なし除算（商を %rax、剰余を %rdx に求める）。被除数の上位（%rdx/%edx）をゼロにして divq/divl する
-- （符号なしでは最小値/-1 の問題は起きない）
divideUnsigned :: Width -> [String]
divideUnsigned W8 = noArith8 "IDivU/IRemU"
divideUnsigned W64 =
  [ "    popq  %rcx",
    "    cmpq  $0, %rcx",
    "    je    .Ldiv_zero_error",
    "    popq  %rax",
    "    xorl  %edx, %edx",
    "    divq  %rcx"
  ]
divideUnsigned W32 =
  [ "    popq  %rcx",
    "    cmpl  $0, %ecx",
    "    je    .Ldiv_zero_error",
    "    popq  %rax",
    "    xorl  %edx, %edx",
    "    divl  %ecx"
  ]

-- 64bit のビット演算
bitwise :: String -> [String]
bitwise op =
  [ "    popq  %rax",
    "    popq  %rbx",
    "    " ++ op ++ "  %rbx, %rax",
    "    pushq %rax"
  ]

-- シフト。x86 の命令は %cl の下位ビット（64bit なら6ビット、32bit なら5ビット）だけを量として使う。
-- u8 は32bitで行うので、量を先に3ビットへ切り詰める（docs/step065.md 1.5）。
-- 32bit の結果は、論理右シフトなら上位32bitが0のまま、それ以外は符号拡張する（u32・u8 は IShl の後で arithFixup がゼロ拡張する）
shiftBy :: String -> Width -> [String]
shiftBy op w =
  ["    popq  %rcx", "    popq  %rax"]
    ++ ["    andl  $7, %ecx" | w == W8]
    ++ (if w == W64 then ["    " ++ op ++ "q  %cl, %rax"] else ("    " ++ op ++ "l  %cl, %eax") : ["    cltq" | op /= "shr"])
    ++ ["    pushq %rax"]

genInstr :: Instr -> [String]
genInstr (PushStr _) =
  error "PushStr requires the string literal labels; must be generated via genBody, not genInstr"
genInstr (Push n) =
  [ "    movabsq $" ++ show n ++ ", %rax",
    "    pushq %rax"
  ]
genInstr (IAdd W8) = noArith8 "IAdd"
genInstr (ISub W8) = noArith8 "ISub"
genInstr (IMul W8) = noArith8 "IMul"
genInstr (INeg W8) = noArith8 "INeg"
genInstr (IAdd W64) =
  [ "    popq  %rax",
    "    popq  %rbx",
    "    addq  %rbx, %rax",
    "    pushq %rax"
  ]
genInstr (IAdd W32) =
  [ "    popq  %rax",
    "    popq  %rbx",
    "    addl  %ebx, %eax",
    "    cltq",
    "    pushq %rax"
  ]
genInstr (ISub W64) =
  [ "    popq  %rax",
    "    popq  %rbx",
    "    subq  %rax, %rbx",
    "    pushq %rbx"
  ]
genInstr (ISub W32) =
  [ "    popq  %rax",
    "    popq  %rbx",
    "    subl  %eax, %ebx",
    "    movslq %ebx, %rbx",
    "    pushq %rbx"
  ]
genInstr (IMul W64) =
  [ "    popq  %rax",
    "    popq  %rbx",
    "    imulq %rbx, %rax",
    "    pushq %rax"
  ]
genInstr (IMul W32) =
  [ "    popq  %rax",
    "    popq  %rbx",
    "    imull %ebx, %eax",
    "    cltq",
    "    pushq %rax"
  ]
-- 除算と剰余。idiv/div は商を %rax、剰余を %rdx に同時に返すので、どちらを積むかだけが違う
genInstr (IDiv w) = divideSigned w ++ ["    cltq" | w == W32] ++ ["    pushq %rax"]
genInstr (IRem W32) = divideSigned W32 ++ ["    movslq %edx, %rax", "    pushq %rax"]
genInstr (IRem w) = divideSigned w ++ ["    pushq %rdx"]
-- divl の結果を %eax・%edx へ書くと上位32bitは自動的にゼロになるため、u32 のゼロ拡張済みの値がそのまま得られる
genInstr (IDivU w) = divideUnsigned w ++ ["    pushq %rax"]
genInstr (IRemU w) = divideUnsigned w ++ ["    pushq %rdx"]
genInstr IAnd = bitwise "andq"
genInstr IOr = bitwise "orq "
genInstr IXor = bitwise "xorq"
genInstr (IShl w) = shiftBy "shl" w
genInstr (ISar w) = shiftBy "sar" w
genInstr (IShr w) = shiftBy "shr" w
genInstr (INeg W64) =
  [ "    popq  %rax",
    "    negq  %rax",
    "    pushq %rax"
  ]
genInstr (INeg W32) =
  [ "    popq  %rax",
    "    negl  %eax",
    "    cltq",
    "    pushq %rax"
  ]
genInstr (Load W64 off) =
  [ "    movq  " ++ show off ++ "(%rbp), %rax",
    "    pushq %rax"
  ]
genInstr (Load W32 off) =
  [ "    movslq " ++ show off ++ "(%rbp), %rax",
    "    pushq %rax"
  ]
-- u8 は8bitをゼロ拡張して読み、下位8bitを書く
genInstr (Load W8 off) =
  [ "    movzbq " ++ show off ++ "(%rbp), %rax",
    "    pushq %rax"
  ]
genInstr (Store W8 off) =
  [ "    popq  %rax",
    "    movb  %al, " ++ show off ++ "(%rbp)"
  ]
genInstr (Store W64 off) =
  [ "    popq  %rax",
    "    movq  %rax, " ++ show off ++ "(%rbp)"
  ]
genInstr (Store W32 off) =
  [ "    popq  %rax",
    "    movl  %eax, " ++ show off ++ "(%rbp)"
  ]
genInstr ICmpEq =
  [ "    popq  %rbx",
    "    popq  %rax",
    "    cmpq  %rbx, %rax",
    "    sete  %al",
    "    movzbq %al, %rax",
    "    pushq %rax"
  ]
genInstr ICmpNe =
  [ "    popq  %rbx",
    "    popq  %rax",
    "    cmpq  %rbx, %rax",
    "    setne %al",
    "    movzbq %al, %rax",
    "    pushq %rax"
  ]
genInstr ICmpLt =
  [ "    popq  %rbx",
    "    popq  %rax",
    "    cmpq  %rbx, %rax",
    "    setl  %al",
    "    movzbq %al, %rax",
    "    pushq %rax"
  ]
genInstr ICmpLe =
  [ "    popq  %rbx",
    "    popq  %rax",
    "    cmpq  %rbx, %rax",
    "    setle %al",
    "    movzbq %al, %rax",
    "    pushq %rax"
  ]
genInstr ICmpGt =
  [ "    popq  %rbx",
    "    popq  %rax",
    "    cmpq  %rbx, %rax",
    "    setg  %al",
    "    movzbq %al, %rax",
    "    pushq %rax"
  ]
genInstr ICmpGe =
  [ "    popq  %rbx",
    "    popq  %rax",
    "    cmpq  %rbx, %rax",
    "    setge %al",
    "    movzbq %al, %rax",
    "    pushq %rax"
  ]
genInstr ICmpLtU = cmpU "setb "
genInstr ICmpLeU = cmpU "setbe"
genInstr ICmpGtU = cmpU "seta "
genInstr ICmpGeU = cmpU "setae"
genInstr INot =
  [ "    popq  %rax",
    "    xorq  $1, %rax",
    "    pushq %rax"
  ]
genInstr (JmpIfZero lbl) =
  [ "    popq  %rax",
    "    testq %rax, %rax",
    "    je    " ++ lbl
  ]
genInstr (Jmp lbl) =
  [ "    jmp   " ++ lbl
  ]
-- 捨てる値の数は genBody が飛び先の深さから決める（ここでは捨てる値が無い場合と同じ）
genInstr (JmpDrop lbl) = genInstr (Jmp lbl)
genInstr (Label lbl) =
  [ lbl ++ ":"
  ]
genInstr ISext32 =
  [ "    popq  %rax",
    "    cltq",
    "    pushq %rax"
  ]
genInstr IZext32 =
  [ "    popq  %rax",
    "    movl  %eax, %eax",
    "    pushq %rax"
  ]
genInstr IZext8 =
  [ "    popq  %rax",
    "    movzbl %al, %eax",
    "    pushq %rax"
  ]
genInstr (LoadAddr off) =
  [ "    leaq  " ++ show off ++ "(%rbp), %rax",
    "    pushq %rax"
  ]
genInstr (LoadInd W64) =
  [ "    popq  %rax",
    "    movq  (%rax), %rax",
    "    pushq %rax"
  ]
genInstr (LoadInd W8) =
  [ "    popq  %rax",
    "    movzbq (%rax), %rax",
    "    pushq %rax"
  ]
genInstr (LoadInd W32) =
  [ "    popq  %rax",
    "    movslq (%rax), %rax",
    "    pushq %rax"
  ]
-- 添字（スタック先頭）はpopせずに覗き見る。符号なしで比較するため、負の値を
-- 符号なしへ再解釈した巨大な添字も範囲外として検出される
genInstr (IBoundsCheck n) =
  [ "    movq  (%rsp), %rax",
    "    movabsq $" ++ show n ++ ", %rcx",
    "    cmpq  %rcx, %rax",
    "    jae   .Lindex_error"
  ]
genInstr IBoundsCheckDyn =
  [ "    popq  %rax",
    "    popq  %rcx",
    "    cmpq  %rcx, %rax",
    "    jae   .Lindex_error",
    "    pushq %rax"
  ]
-- %rsi = 先頭アドレス、%rcx = 長さ、%rax = 開始、%rdx = 終了（終了を含まない形に揃える）。比較はすべて符号なし。
-- `..=` は、終了 < 長さ を確かめてから1を足す（usize の最大値でも一周しない）
-- 文字列なら、続けて開始・終了が文字の境界にあることを検査する。長さと等しい位置は、バイトを読まずに境界とする。
-- 継続バイト 0b10xxxxxx は、符号付きで -64 より小さい値（docs/step062.md 1.1）
genInstr (ISliceRange end unit) =
  ["    popq  %rdx" | Just _ <- [end]]
    ++ [ "    popq  %rax",
         "    popq  %rcx",
         "    popq  %rsi"
       ]
    ++ ( case end of
           Just ExclusiveEnd ->
             [ "    cmpq  %rcx, %rdx",
               "    ja    .Lslice_error"
             ]
           Just InclusiveEnd ->
             [ "    cmpq  %rcx, %rdx",
               "    jae   .Lslice_error",
               "    incq  %rdx"
             ]
           Nothing -> ["    movq  %rcx, %rdx"]
       )
    ++ [ "    cmpq  %rdx, %rax",
         "    ja    .Lslice_error"
       ]
    ++ concat [checkBoundary "%rax" ++ concat [checkBoundary "%rdx" | Just _ <- [end]] | SliceStr <- [unit]]
    ++ ["    subq  %rax, %rdx"]
    ++ concat [["    movabsq $" ++ show size ++ ", %rcx", "    imulq %rcx, %rax"] | SliceElems size <- [unit]]
    ++ [ "    addq  %rsi, %rax",
         "    pushq %rax",
         "    pushq %rdx"
       ]
  where
    checkBoundary pos =
      [ "    cmpq  %rcx, " ++ pos,
        "    je    1f",
        "    cmpb  $-64, (%rsi," ++ pos ++ ")",
        "    jl    .Lstr_boundary_error",
        "1:"
      ]
-- %rsi = 先頭アドレス、%rcx = 長さ、%rdx = 位置。長さと等しければ 1、長さより大きければ 0 とし、どちらもバイトを読まない。
-- それ以外は、継続バイト（符号付きで -64 より小さい値）でなければ 1（docs/step071.md 1.3）
genInstr IStrBoundary =
  [ "    popq  %rdx",
    "    popq  %rcx",
    "    popq  %rsi",
    "    cmpq  %rcx, %rdx",
    "    sete  %al",
    "    jae   1f",
    "    cmpb  $-64, (%rsi,%rdx)",
    "    setge %al",
    "1:",
    "    movzbl %al, %eax",
    "    pushq %rax"
  ]
-- ISliceRange と同じ検査をし、誤りならエラーにせず 0 を3つ積む（docs/step086.md 1.7）
genInstr (ISliceGet end unit) =
  ["    popq  %rdx" | Just _ <- [end]]
    ++ [ "    popq  %rax",
         "    popq  %rcx",
         "    popq  %rsi"
       ]
    ++ ( case end of
           Just ExclusiveEnd -> ["    cmpq  %rcx, %rdx", "    ja    2f"]
           Just InclusiveEnd -> ["    cmpq  %rcx, %rdx", "    jae   2f", "    incq  %rdx"]
           Nothing -> ["    movq  %rcx, %rdx"]
       )
    ++ ["    cmpq  %rdx, %rax", "    ja    2f"]
    ++ concat [concatMap checkBoundary ("%rax" : ["%rdx" | Just _ <- [end]]) | SliceStr <- [unit]]
    ++ ["    subq  %rax, %rdx"]
    ++ concat [["    movabsq $" ++ show size ++ ", %rcx", "    imulq %rcx, %rax"] | SliceElems size <- [unit]]
    ++ [ "    addq  %rsi, %rax",
         "    pushq %rax",
         "    pushq %rdx",
         "    pushq $1",
         "    jmp   3f",
         "2:",
         "    pushq $0",
         "    pushq $0",
         "    pushq $0",
         "3:"
       ]
  where
    checkBoundary pos =
      [ "    cmpq  %rcx, " ++ pos,
        "    je    1f",
        "    cmpb  $-64, (%rsi," ++ pos ++ ")",
        "    jl    2f",
        "1:"
      ]
-- %rsi = 読む位置、%eax = 文字。先頭のバイトから続くバイトの数を %ecx に求め、1バイトにつき下位6bitをつなぐ（docs/step074.md 1.4）
genInstr IDecodeChar =
  [ "    popq  %rsi",
    "    movzbl (%rsi), %eax",
    "    incq  %rsi",
    "    cmpl  $0x80, %eax",
    "    jb    3f",
    "    movl  $1, %ecx",
    "    cmpl  $0xe0, %eax",
    "    jb    1f",
    "    movl  $2, %ecx",
    "    cmpl  $0xf0, %eax",
    "    jb    1f",
    "    movl  $3, %ecx",
    "1:",
    -- 先頭のバイトの目印を除く（続くバイトが n 個なら、値は下位 6 - n bit）
    "    movl  $0x3f, %edx",
    "    shrl  %cl, %edx",
    "    andl  %edx, %eax",
    "2:",
    "    movzbl (%rsi), %edx",
    "    incq  %rsi",
    "    andl  $0x3f, %edx",
    "    shll  $6, %eax",
    "    orl   %edx, %eax",
    "    decl  %ecx",
    "    jnz   2b",
    "3:",
    "    pushq %rsi",
    "    pushq %rax"
  ]
-- 複数スロットの値の間接読み書き（スロット i はアドレスの先の 8i バイト目）
genInstr (LoadIndSlots n) =
  "    popq  %rax" : ["    pushq " ++ slotAddr "%rax" i | i <- [0 .. n - 1]]
genInstr (StoreIndSlots n) =
  "    popq  %rcx" : ["    popq  " ++ slotAddr "%rcx" i | i <- [n - 1, n - 2 .. 0]]
-- rep の前提の DF = 0（前から順に進む）は、関数の入口で ABI が保証し、途中で変えることも無い
genInstr (IMemCopy n) =
  [ "    popq  %rdi",
    "    popq  %rsi",
    "    movabsq $" ++ show n ++ ", %rcx",
    "    rep movsb"
  ]
genInstr (IMemEq n) =
  [ "    popq  %rdi",
    "    popq  %rsi",
    "    movabsq $" ++ show n ++ ", %rcx",
    "    repe cmpsb",
    "    sete  %al",
    "    movzbl %al, %eax",
    "    pushq %rax"
  ]
-- repe cmpsb は、回数が 0 だとフラグを変えない。直前の cmpq で ZF = 1 にしておき、長さ 0 を「等しい」とする
genInstr (ISliceEq n) =
  [ "    popq  %rcx",
    "    popq  %rdi",
    "    popq  %rax",
    "    popq  %rsi",
    "    cmpq  %rcx, %rax",
    "    jne   1f",
    "    movabsq $" ++ show n ++ ", %rdx",
    "    imulq %rdx, %rcx",
    "    cmpq  %rax, %rax",
    "    repe cmpsb",
    "1:",
    "    sete  %al",
    "    movzbl %al, %eax",
    "    pushq %rax"
  ]
-- 短いほうの長さだけ比べ、すべて同じなら長さを比べる。バイト・長さとも符号なし
genInstr IStrCmp =
  [ "    popq  %rdx",
    "    popq  %rdi",
    "    popq  %rax",
    "    popq  %rsi",
    "    movq  %rax, %rcx",
    "    cmpq  %rdx, %rcx",
    "    cmovaq %rdx, %rcx",
    "    cmpq  %rcx, %rcx",
    "    repe cmpsb",
    "    jne   1f",
    "    cmpq  %rdx, %rax",
    "1:",
    "    seta  %al",
    "    setb  %dl",
    "    movzbl %al, %eax",
    "    movzbl %dl, %edx",
    "    subq  %rdx, %rax",
    "    pushq %rax"
  ]
genInstr INip =
  [ "    popq  %rax",
    "    addq  $8, %rsp",
    "    pushq %rax"
  ]
genInstr (StoreInd W64) =
  [ "    popq  %rcx",
    "    popq  %rax",
    "    movq  %rax, (%rcx)"
  ]
genInstr (StoreInd W8) =
  [ "    popq  %rcx",
    "    popq  %rax",
    "    movb  %al, (%rcx)"
  ]
genInstr (StoreInd W32) =
  [ "    popq  %rcx",
    "    popq  %rax",
    "    movl  %eax, (%rcx)"
  ]
-- 7個目以降の引数は呼び出し元のフレーム上（戻り番地と退避した%rbpの上、16(%rbp)から8バイト間隔）にある
genInstr (StoreArg i W64 off)
  | i >= length argRegs =
      [ "    movq  " ++ show (stackArgOffset i) ++ "(%rbp), %rax",
        "    movq  %rax, " ++ show off ++ "(%rbp)"
      ]
  | otherwise =
      [ "    movq  " ++ argReg64 i ++ ", " ++ show off ++ "(%rbp)"
      ]
genInstr (StoreArg i W32 off)
  | i >= length argRegs =
      [ "    movl  " ++ show (stackArgOffset i) ++ "(%rbp), %eax",
        "    movl  %eax, " ++ show off ++ "(%rbp)"
      ]
  | otherwise =
      [ "    movl  " ++ argReg32 i ++ ", " ++ show off ++ "(%rbp)"
      ]
genInstr (StoreArg i W8 off)
  | i >= length argRegs =
      [ "    movzbl " ++ show (stackArgOffset i) ++ "(%rbp), %eax",
        "    movb  %al, " ++ show off ++ "(%rbp)"
      ]
  | otherwise =
      [ "    movb  " ++ argReg8 i ++ ", " ++ show off ++ "(%rbp)"
      ]
genInstr IPop =
  [ "    addq  $8, %rsp"
  ]
genInstr (LoadGlobal W64 name) =
  [ "    movq  " ++ name ++ "(%rip), %rax",
    "    pushq %rax"
  ]
genInstr (LoadGlobal W32 name) =
  [ "    movslq " ++ name ++ "(%rip), %rax",
    "    pushq %rax"
  ]
genInstr (LoadGlobal W8 name) =
  [ "    movzbq " ++ name ++ "(%rip), %rax",
    "    pushq %rax"
  ]
genInstr (StoreGlobal W8 name) =
  [ "    popq  %rax",
    "    movb  %al, " ++ name ++ "(%rip)"
  ]
genInstr (StoreGlobal W64 name) =
  [ "    popq  %rax",
    "    movq  %rax, " ++ name ++ "(%rip)"
  ]
genInstr (StoreGlobal W32 name) =
  [ "    popq  %rax",
    "    movl  %eax, " ++ name ++ "(%rip)"
  ]
genInstr (LoadGlobalAddr name) =
  [ "    leaq  " ++ name ++ "(%rip), %rax",
    "    pushq %rax"
  ]
genInstr (ICall _ _ _) =
  error "ICall requires operand-stack-depth context; must be generated via genBody, not genInstr"

-- レジスタ reg の指す先の、スロット i のオペランド
slotAddr :: String -> Int -> String
slotAddr reg 0 = "(" ++ reg ++ ")"
slotAddr reg i = show (8 * i) ++ "(" ++ reg ++ ")"

-- 符号なし大小比較（setb/setbe/seta/setae は CF/ZF を見る。u32 はゼロ拡張済みなので64bitで比較してよい）
cmpU :: String -> [String]
cmpU setcc =
  [ "    popq  %rbx",
    "    popq  %rax",
    "    cmpq  %rbx, %rax",
    "    " ++ setcc ++ " %al",
    "    movzbq %al, %rax",
    "    pushq %rax"
  ]
