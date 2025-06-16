module Parser.SPLTokens where

import Datastructures.Datatypes

data Token
    -- Brackets
    = TokenBraceL
    | TokenBraceR
    | TokenBracketL
    | TokenBracketR
    | TokenParenL
    | TokenParenR
    -- Identifier
    | TokenId String
    -- List operations
    | TokenHead
    | TokenTail
    -- Literals
    | TokenCharLit Char
    | TokenFalse
    | TokenIntLit Int
    | TokenStrLit String
    | TokenTrue
    -- Unary/binary operators
    | TokenPlus
    | TokenMinus
    -- Unary operators
    | TokenExcl
    -- Binary operators
    | TokenStar
    | TokenSlash
    | TokenPercent
    | TokenEqEq
    | TokenLangle
    | TokenRangle
    | TokenLangleEq
    | TokenRangleEq
    | TokenExclEq
    | TokenAmpAmp
    | TokenPipePipe
    -- Binary operators/punctuation
    | TokenArrow
    | TokenColon
    -- Punctuation
    | TokenEq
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
    -- Other
    | TokenUnclosed
    | TokenUnopened
    | TokenError
    | TokenEOF
    deriving (Eq)

instance Show Token where
    show token = "\"" ++ (case token of
        TokenBraceL    -> "{"
        TokenBraceR    -> "}"
        TokenBracketL  -> "["
        TokenBracketR  -> "]"
        TokenParenL    -> "("
        TokenParenR    -> ")"
        TokenId s      -> s
        TokenHead      -> "hd"
        TokenTail      -> "tl"
        TokenCharLit c -> "'" ++ show c ++ "'"
        TokenFalse     -> "False"
        TokenIntLit i  -> show i
        TokenStrLit s  -> "\"" ++ s ++ "\""
        TokenTrue      -> "True"
        TokenPlus      -> "+"
        TokenMinus     -> "-"
        TokenExcl      -> "!"
        TokenStar      -> "*"
        TokenSlash     -> "/"
        TokenPercent   -> "%"
        TokenEqEq      -> "=="
        TokenLangle    -> "<"
        TokenRangle    -> ">"
        TokenLangleEq  -> "<="
        TokenRangleEq  -> ">="
        TokenExclEq    -> "!="
        TokenAmpAmp    -> "&&"
        TokenPipePipe  -> "||"
        TokenArrow     -> "->"
        TokenColon     -> ":"
        TokenEq        -> "="
        TokenComma     -> ","
        TokenDot       -> "."
        TokenSemicolon -> ";"
        TokenBool      -> "Bool"
        TokenChar      -> "Char"
        TokenElse      -> "else"
        TokenIf        -> "if"
        TokenInt       -> "Int"
        TokenReturn    -> "return"
        TokenVar       -> "var"
        TokenVoid      -> "Void"
        TokenWhile     -> "while"
        TokenUnclosed  -> "UNCLOSED_COMMENT"
        TokenUnopened  -> "UNOPENED_COMMENT"
        TokenError     -> "ERROR"
        TokenEOF       -> "EOF") ++ "\""

data RangedToken = RangedToken Token Range
    deriving (Eq)

instance Show RangedToken where
    show (RangedToken token range) = show token ++ " " ++ show range

getToken :: RangedToken -> Token
getToken (RangedToken token _) = token

getRange :: RangedToken -> Range
getRange (RangedToken _ range) = range

getId :: RangedToken -> String
getId (RangedToken (TokenId idn) _) = idn
getId _                             = error "Not a TokenId"

getChr :: RangedToken -> Char
getChr (RangedToken (TokenCharLit char) _) = char
getChr _                                   = error "Not a TokenCharLit"

getInt :: RangedToken -> Int
getInt (RangedToken (TokenIntLit int) _) = int
getInt _                                 = error "Not a TokenIntLit"

getStr :: RangedToken -> String
getStr (RangedToken (TokenStrLit str) _) = str
getStr _                                 = error "Not a TokenStrLit"
