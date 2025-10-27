module Main where

import Lexer
import Grammar
import CqlEval
import System.Environment (getArgs)


main :: IO ()
main = do
  args <- getArgs
  case args of
    [filePath] -> do
      contents <- readFile filePath
      let prog = parseTokens $ alexScanTokens contents
      ts <- eval prog
      return ()