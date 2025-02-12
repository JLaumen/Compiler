module Main where

import Lexer

import Parser

import PrettyPrinter


main :: IO ()
main = putStrLn "Hello, Haskell!"

runLexer :: FilePath -> IO ()
runLexer filePath = do
    content <- readFile filePath
    let tokens = alexScanTokens content
    print tokens

runParser :: FilePath -> IO ()
runParser filePath = do
    content <- readFile filePath
    let tokens = alexScanTokens content
    let ast = parse tokens
    prettyPrint ast
