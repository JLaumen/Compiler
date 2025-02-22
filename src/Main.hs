module Main where

import Parser
import Parser.Lexer
import Parser.ParseM
import Parser.PrettyPrinter
import Parser.SPLTokens

import System.Environment

main :: IO ()
main = do
    args <- getArgs
    case args of
        (filePath:_) -> runParser filePath
        []           -> putStrLn "Please provide a file path as an argument."

runLexer :: FilePath -> IO ()
runLexer filePath = do
    content <- readFile filePath
    let tokens = alexScanTokens content
    print tokens

runParser :: FilePath -> IO ()
runParser filePath = do
    content <- readFile filePath
    let ast = parse content
    case ast of
        ParseM (Just tree) errs -> do
            print tree
            putStrLn "\n\ESC[01mPrettified tree:\ESC[0m"
            prettyPrint tree
            reportErrors filePath content errs
        ParseM Nothing errs -> do
            reportErrors filePath content errs
            putStrLn "There were some unrecoverable errors, no syntax tree could be generated!"

reportErrors :: FilePath -> String -> [ParseError] -> IO ()
reportErrors filePath content (err:errs) = do
    putStrLn ""
    reportError filePath content err
    reportErrors filePath content errs
reportErrors _ _ _ = putStrLn ""

-- This code is horrible to look at, but most of it is just
-- a lot of manual work to print a nicely formatted error message.
reportError :: FilePath -> String -> ParseError -> IO ()
reportError filePath content (Range (Position line column1) (Position _ column2), err, errType, errSev, mPoss) = do
    -- Note the concatenation of the empty string.
    -- We do this since the "lines" function does not include
    -- the last empty line, but we do need it in case we have an
    -- unexpected "EOF" error.
    let errorLine = (lines content ++ [""]) !! (line - 1)
    let indent = concat $ replicate (length (show line) + 1)  " "
    let uc = column1 - 1
    let pointerIndent = concat $ replicate column1 " "
    let len = column2 - column1
    let pointers = concat $ replicate len "^"
    putStrLn $  show errSev ++ ":\ESC[97m "++ show errType ++ " error in " ++ filePath ++ ":" ++ show line ++ ":" ++ show column1 ++ ":"
    putStrLn $ indent ++ err
    putStrLn $ indent ++ "\ESC[33m|"
    putStrLn $ show line ++ " |\ESC[0m " ++ take uc errorLine ++ "\ESC[33m" ++ take len (drop uc errorLine) ++ "\ESC[97m" ++ drop (len + uc) errorLine
    putStrLn $ indent ++ "\ESC[1m\ESC[33m|" ++ pointerIndent ++ pointers ++ "\ESC[97m"
    case mPoss of
        Just poss -> putStrLn $ indent ++ "Possible tokens: " ++ poss ++ "\ESC[0m"
        Nothing   -> putStr "\ESC[0m"
