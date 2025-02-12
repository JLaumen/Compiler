{-# LANGUAGE RecordWildCards #-}

module SPLTokens where

data Token
    -- Brackets
    = TokenBraceL -- {
    | TokenBraceR -- }
    | TokenBracketL -- [
    | TokenBracketR -- ]
    | TokenParenL -- (
    | TokenParenR -- )
    -- Identifier
    | TokenId String -- <String>
    -- List operations
    | TokenHead -- hd
    | TokenTail -- tl
    -- Literals
    | TokenCharLit Char -- <Char>
    | TokenFalse -- False
    | TokenIntLit Int -- <Int>
    | TokenTrue -- True
    -- Unary/binary operators
    | TokenPlus -- +
    | TokenMinus -- -
    -- Unary operators
    | TokenExcl -- !
    -- Binary operators
    | TokenStar -- *
    | TokenSlash -- /
    | TokenPercent -- %
    | TokenEqEq -- ==
    | TokenLangle -- <
    | TokenRangle -- >
    | TokenLangleEq -- <=
    | TokenRangleEq -- >=
    | TokenExclEq -- !=
    | TokenAmpAmp -- &&
    | TokenPipePipe -- ||
    -- Binary operators/punctuation
    | TokenColon -- :
    -- Punctuation
    | TokenEq -- =
    | TokenComma -- ,
    | TokenDot -- .
    | TokenSemicolon -- ;
    -- Reserved keywords
    | TokenBool -- Bool
    | TokenChar -- Char
    | TokenElse -- else
    | TokenIf -- if
    | TokenInt -- Int
    | TokenReturn -- return
    | TokenVar -- var
    | TokenVoid -- Void
    | TokenWhile -- while
    deriving (Eq, Show)

data PosToken = PosToken
    { token :: Token
    , posn  :: !(Int, Int)
    }
    deriving (Eq)

instance Show PosToken where
    show PosToken{..} = show token ++ " " ++ show (fst posn) ++ ":" ++ show (snd posn)
