module Datastructures.Datatypes where

type Line = Int
type Column = Int

data Position = Position Line Column
    deriving (Eq)

instance Show Position where
    show (Position line column) = show line ++ ":" ++ show column

data Range = Range Position Position
    deriving (Eq)

instance Show Range where
    show (Range pos1 pos2) = show pos1 ++ "-" ++ show pos2

(<->) :: Range -> Range -> Range
Range start _ <-> Range _ end = Range start end

type Length = Int

data ErrorType = Parser | Lexer | Typing
    deriving (Eq, Show)

data ErrorSeverity = Error | Warning
    deriving (Eq)

instance Show ErrorSeverity where
    show Error   = "\ESC[1m\ESC[31mError\ESC[0m"
    show Warning = "\ESC[1m\ESC[35mWarning\ESC[0m"

-- | Type that represents a compiler error.
-- The `String` is the error message.
-- The `Maybe String` is a suggestion to fix the error.
type CompilerError = (Range, String, ErrorType, ErrorSeverity, Maybe String)
