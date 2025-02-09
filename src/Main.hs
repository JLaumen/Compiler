module Main where

import Lexer

main :: IO ()
main = putStrLn "Hello, Haskell!"

runLexer :: FilePath -> IO ()
runLexer filePath = do
    content <- readFile filePath
    let tokens = alexScanTokens content
    print tokens
