module Parser.ParseM where

import Datastructures.CompilerM
import Datastructures.Datatypes

import Parser.SPLTokens

-- | Monad that is used by the parser and lexer.
-- Note that we don't store the input string and position pointer,
-- we just pass it around.
-- The only real reason for this is that Happy requires us to do so.
type ParseM a = String -> Position -> CompilerM a

returnParseM :: a -> ParseM a
returnParseM a _ _ = return a

-- We have to return a `ParseM b`, which means that it is a function from
-- a string and a position to a `CompilerM b`.
-- We use the `>>=` of the `CompilerM` monad to get this.
-- I should have documented this when I wrote the code,
-- because I have no idea what is going on now, but it works.
thenParseM :: ParseM a -> (a -> ParseM b) -> ParseM b
a `thenParseM` f = \s p -> a s p >>= (\x -> f x s p)

-- | Helper function to create a parse error more easily.
mkParseError :: RangedToken -> String -> ErrorType -> ErrorSeverity -> Maybe String -> CompilerError
mkParseError tk err errType errSev poss = (getRange tk, err ++ show (getToken tk), errType, errSev, poss)
