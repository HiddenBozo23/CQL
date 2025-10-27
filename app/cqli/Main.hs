module Main where

import Lexer
import Grammar
import CqlEval
import System.IO
import Control.Exception
import qualified Data.Map as Map

-- needs to keep track of tables after each command
repl :: [Table] -> IO ()
repl ts = do
  putStr "cql> "
  hFlush stdout
  input <- getLine
  case input of
    ":quit" -> putStrLn "Closing..."
    ":q"    -> putStrLn "Closing..."
    ":ls"   -> do
      putStrLn "Defined tables:"
      let combined = Map.unions ts
      mapM_ putStrLn (Map.keys combined)
      repl ts
    _ -> do
      ts' <- handleInput ts input
      repl ts'

handleInput :: [Table] -> String -> IO [Table]
handleInput ts input =
  catch
    (let prog = parseTokens $ alexScanTokens input
     in eval1 prog ts)
    (\e -> do
        putStrLn $ "Error: " ++ show (e :: SomeException)
        return ts)


main :: IO ()
main = do
  putStrLn "Welcome to the CQL interpreter. Type :quit to exit, or :ls to get a list of defined tables"
  repl []
