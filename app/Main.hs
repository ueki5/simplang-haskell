module Main where

import Driver (BuildOpts (..), Mode (..), build, setUtf8Encoding)
import Options.Applicative
import System.Exit (exitFailure)

optionsParser :: Parser BuildOpts
optionsParser =
  BuildOpts
    <$> some (argument str (metavar "FILES..." <> help "Input files (.sl / .s / .o, all of the same kind)"))
    <*> option str (short 'o' <> metavar "OUTPUT" <> help "Output file name")
    <*> modeParser
    <*> optional (option str (short 'd' <> metavar "OUTDIR" <> help "Directory for intermediate files (kept after the build; default: system temporary directory, removed after the build)"))

-- -p・-i・-S・-c は排他。どれも無ければリンクまで行う
modeParser :: Parser Mode
modeParser =
  flag' ParseOnly (short 'p' <> help "Parse only; output the parsed module (.slp) (single input)")
    <|> flag' IROnly (short 'i' <> help "Compile only; output the code generator input (.sli) (single input)")
    <|> flag' AsmOnly (short 'S' <> help "Compile only; output an assembly file (single input)")
    <|> flag' ObjOnly (short 'c' <> help "Compile and assemble; output an object file (single input)")
    <|> pure Link

main :: IO ()
main = do
  -- コマンドライン引数の解読より前に行う
  setUtf8Encoding
  opts <-
    execParser $
      info
        (optionsParser <**> helper)
        ( fullDesc
            <> progDesc "A simple programming language compiler written in Haskell"
            <> header "simplang-haskell - x86-64 native code generator"
        )
  result <- build opts
  case result of
    Left err -> putStrLn ("Error: " ++ err) >> exitFailure
    Right () -> pure ()
