{-# LANGUAGE RecordWildCards #-}

module SPLTokens where

data Token
    -- Brackets
    = TokenBraceL
    | TokenBraceR
    | TokenBracketL
    | TokenBracketR
    | TokenParenthesisL
    | TokenParenthesisR

    -- Identifier
    | TokenId String

    -- List operations
    | TokenHead
    | TokenTail

    -- Literals
    | TokenCharLit Char
    | TokenFalse
    | TokenIntLit  Int
    | TokenTrue

    -- Operators
    | TokenOp  String
    | TokenOp1 String
    | TokenOp2 String

    -- Punctuation
    | TokenAssign
    | TokenColon
    | TokenComma
    | TokenDot
    | TokenSemicolon

    -- Reserved keywords
    | TokenBool
    | TokenChar
    | TokenElse
    | TokenIf
    | TokenInt
    | TokenReturn
    | TokenVar
    | TokenVoid
    | TokenWhile

    deriving (Eq, Show)

data PosToken = PosToken
    { token    :: Token
    , posn :: !(Int, Int)
    }
    deriving (Eq)

instance Show PosToken where
    show PosToken{..} = show token ++ " " ++ show (fst posn) ++ ":" ++ show (snd posn)
