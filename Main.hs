module Main where 

import Lexer
import Parser
import TypeChecker
import Interpreter

main :: IO ()
main = do
  src <- getContents
  let ast = parser (lexer src)
  case inferType [] ast of
    Left err -> putStrLn ("Type error: " ++ err)
    Right t  -> putStrLn (pretty (eval ast) ++ " : " ++ prettyTy t)
