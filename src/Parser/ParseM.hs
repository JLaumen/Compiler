module Parser.ParseM where

import Parser.SPLTokens

type Length = Int

data ErrorType = Parse | Lexer
    deriving (Eq, Show)

data ErrorSeverity = Error | Warning
    deriving (Eq)

instance Show ErrorSeverity where
    show Error   = "\ESC[1m\ESC[31mError"
    show Warning = "\ESC[1m\ESC[35mWarning"

-- Type that represents a parsing error.
-- The String is the error message.
-- The Maybe String is the possible tokens that would have given a valid parse.
type ParseError = (Range, String, ErrorType, ErrorSeverity, Maybe String)

mkParseError :: RangedToken -> String -> ErrorType -> ErrorSeverity -> Maybe String -> ParseError
mkParseError tk err errType errSev poss = (getRange tk, err ++ show (getToken tk), errType, errSev, poss)

-- Monad of the parser
-- Maybe a is the abstract syntax tree
-- [ParseError] is the list of errors that occurred during parsing
-- String stores part of the next error message that is to be added
data ParseM a = ParseM (Maybe a) [ParseError]

returnParseM :: a -> ParseM a
returnParseM a = ParseM (Just a) []

-- The bind accumulates errors.
thenParseM :: ParseM a -> (a -> ParseM b) -> ParseM b
ParseM (Just a) errs `thenParseM` f = addErrors (f a) errs
ParseM Nothing errs `thenParseM` _  = ParseM Nothing errs

addErrors :: ParseM a -> [ParseError] -> ParseM a
addErrors (ParseM a errs) errs' = ParseM a (errs' ++ errs)

-- Actual monad that is used for the parsing.
-- Note that we don't store the input string and position pointer,
-- we just pass it around.
type P a = String -> Position -> ParseM a

returnP :: a -> P a
returnP a _ _ = returnParseM a

thenP :: P a -> (a -> P b) -> P b
a `thenP` f = \s p -> a s p `thenParseM` (\x -> f x s p)
