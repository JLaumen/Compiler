{
module Parser.Lexer (lex, lexer) where

import Datastructures.CompilerM
import Datastructures.Datatypes
import Parser.ParseM
import Parser.SPLTokens
import Prelude hiding (lex)
}

%wrapper "posn"
%token   "Token"

@alpha    = [a-zA-Z]
@alphaNum = [a-zA-Z0-9]
@digit    = [0-9]
@id       = @alpha ( "_" |  @alphaNum )*

tokens :-

-- Note that the order of the regexes actually matters,
-- because there are some inputs which could match multiple tokens.
-- As some general rules, comments should come before operators,
-- and the identifier should after the reserved keywords.

-- Whitespace
$white+ ;

-- Comments
-- Nested block comments are currently not supported.
-- For now, we close the block comment on the first occurence of "*/".
-- The regex is more complicated than it should be,
-- because newlines are not properly matched otherwise.
"//" [^\n]*                        ;
"/*" ([^\*]|\n|\*([^\/]|\n))* "*/" ;
"/*" ([^\*]|\n|\*([^\/]|\n))*      { \_ _ -> TokenUnclosed }
"*/"                               { \_ _ -> TokenUnopened }

-- Brackets
"{" { \_ _ -> TokenBraceL   }
"}" { \_ _ -> TokenBraceR   }
"[" { \_ _ -> TokenBracketL }
"]" { \_ _ -> TokenBracketR }
"(" { \_ _ -> TokenParenL   }
")" { \_ _ -> TokenParenR   }

-- List operations
"hd" { \_ _ -> TokenHead }
"tl" { \_ _ -> TokenTail }

-- Literals
"'" . "'"    { \_ s -> TokenCharLit $ s!!1          }
@digit+      { \_ s -> TokenIntLit  $ read s        }
\" [^\"]* \" { \_ s -> TokenStrLit  $ init (tail s) }

-- Operators
-- The 2-character operators should come before the
-- 1-character operators because of overlapping regexes.
"->" { \_ _ -> TokenArrow    }
"==" { \_ _ -> TokenEqEq     }
"<=" { \_ _ -> TokenLangleEq }
">=" { \_ _ -> TokenRangleEq }
"!=" { \_ _ -> TokenExclEq   }
"&&" { \_ _ -> TokenAmpAmp   }
"||" { \_ _ -> TokenPipePipe }
"+"  { \_ _ -> TokenPlus     }
"-"  { \_ _ -> TokenMinus    }
"*"  { \_ _ -> TokenStar     }
"/"  { \_ _ -> TokenSlash    }
"%"  { \_ _ -> TokenPercent  }
"<"  { \_ _ -> TokenLangle   }
">"  { \_ _ -> TokenRangle   }
"!"  { \_ _ -> TokenExcl     }

-- Punctuation
"=" { \_ _ -> TokenEq        }
":" { \_ _ -> TokenColon     }
"," { \_ _ -> TokenComma     }
"." { \_ _ -> TokenDot       }
";" { \_ _ -> TokenSemicolon }

-- Reserved Keywords
"Bool"   { \_ _ -> TokenBool   }
"Char"   { \_ _ -> TokenChar   }
"else"   { \_ _ -> TokenElse   }
"False"  { \_ _ -> TokenFalse  }
"if"     { \_ _ -> TokenIf     }
"Int"    { \_ _ -> TokenInt    }
"return" { \_ _ -> TokenReturn }
"True"   { \_ _ -> TokenTrue   }
"var"    { \_ _ -> TokenVar    }
"Void"   { \_ _ -> TokenVoid   }
"while"  { \_ _ -> TokenWhile  }

-- Identifier
@id { \_ s -> TokenId s }

-- Invalid character
. { \_ _ -> TokenError }

{
mkPos :: AlexPosn -> Position
mkPos (AlexPn _ line column) = Position line column

mkAPos :: Position -> AlexPosn
mkAPos (Position line column) = AlexPn 0 line column

mkRange :: AlexPosn -> Int -> Range
mkRange pos@(AlexPn _ line column) len = Range (mkPos pos) (Position line (column + len))

-- | Lexes a string into a list of tokens.
lex :: String -> [Token]
lex = alexScanTokens

-- | Lexer function that is used by the parser.
lexer :: (RangedToken -> ParseM a) -> ParseM a
lexer cont s p = go (mkAPos p, '\n', [], s)
    where
        go inp@(pos, _, _, str) = case alexScan inp 0 of
            AlexEOF -> cont (RangedToken TokenEOF (mkRange pos 0)) str (mkPos pos)
            AlexSkip inp' _ -> go inp'
            AlexToken inp'@(p', _, _, s') len act -> case act pos (take len str) of
                TokenUnclosed -> warn (mkRange pos len, "Unclosed comment", Lexer, Warning, Nothing) >> go inp'
                TokenUnopened -> warn (mkRange pos len, "Unopened comment", Lexer, Warning, Nothing) >> go inp'
                TokenError    -> warn (mkRange pos len, "Invalid character \"" ++ take len str ++ "\"", Lexer, Error, Nothing) >> go inp'
                token         -> cont (RangedToken token (mkRange pos len)) s' (mkPos p')
            -- This case should never come up, because we match any character with the last rule.
            AlexError err -> error $ show err
}
