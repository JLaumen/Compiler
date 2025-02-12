{
module Lexer where

import SPLTokens
}

%wrapper "posn"
%token "PosToken"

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
"//" [^\n]*                        ;
"/*" ([^\*]|\n|\*([^\/]|\n))* "*/" ;
"/*"                               { \p _ -> error $ "Unclosed block comment at " ++ showPos p }
"*/"                               { \p _ -> error $ "Unopened block comment at " ++ showPos p }

-- Brackets
"{" { \p _ -> mkPosToken TokenBraceL p }
"}" { \p _ -> mkPosToken TokenBraceR p }
"[" { \p _ -> mkPosToken TokenBracketL p }
"]" { \p _ -> mkPosToken TokenBracketR p }
"(" { \p _ -> mkPosToken TokenParenL p }
")" { \p _ -> mkPosToken TokenParenR p }

-- List operations
"hd" { \p _ -> mkPosToken TokenHead p }
"tl" { \p _ -> mkPosToken TokenTail p }

-- Literals
"'" . "'"   { \p s -> mkPosToken (TokenCharLit $ s!!1) p }
@digit+     { \p s -> mkPosToken (TokenIntLit $ read s) p }

-- Operators
-- The 2-character operators should come before the
-- 1-character operators because of overlapping regexes.
"==" { \p _ -> mkPosToken TokenEqEq p }
"<=" { \p _ -> mkPosToken TokenLangleEq p }
">=" { \p _ -> mkPosToken TokenRangleEq p }
"!=" { \p _ -> mkPosToken TokenExclEq p }
"&&" { \p _ -> mkPosToken TokenAmpAmp p }
"||" { \p _ -> mkPosToken TokenPipePipe p }
"+" { \p _ -> mkPosToken TokenPlus p }
"-" { \p _ -> mkPosToken TokenMinus p }
"*" { \p _ -> mkPosToken TokenStar p }
"/" { \p _ -> mkPosToken TokenSlash p }
"%" { \p _ -> mkPosToken TokenPercent p }
"<" { \p _ -> mkPosToken TokenLangle p }
">" { \p _ -> mkPosToken TokenRangle p }
"!" { \p _ -> mkPosToken TokenExcl p }

-- Punctuation
"=" { \p _ -> mkPosToken TokenEq p }
":" { \p _ -> mkPosToken TokenColon p }
"," { \p _ -> mkPosToken TokenComma p }
"." { \p _ -> mkPosToken TokenDot p }
";" { \p _ -> mkPosToken TokenSemicolon p }

-- Reserved Keywords
"Bool"   { \p _ -> mkPosToken TokenBool p }
"Char"   { \p _ -> mkPosToken TokenChar p }
"else"   { \p _ -> mkPosToken TokenElse p }
"False"  { \p _ -> mkPosToken TokenFalse p }
"if"     { \p _ -> mkPosToken TokenIf p }
"Int"    { \p _ -> mkPosToken TokenInt p }
"return" { \p _ -> mkPosToken TokenReturn p }
"True"   { \p _ -> mkPosToken TokenTrue p }
"var"    { \p _ -> mkPosToken TokenVar p }
"Void"   { \p _ -> mkPosToken TokenVoid p }
"while"  { \p _ -> mkPosToken TokenWhile p }

-- Identifier
@id { \p s -> mkPosToken (TokenId s) p }

-- Invalid character
. { \p s -> error $ "Invalid character '" ++ s ++ "' at " ++ showPos p }

{
-- For some reason, "AlexPn" is not in scope in the type definition,
-- but it works when we use in in the function definition.
-- showPos :: AlexPn -> String
showPos (AlexPn _ line column) = show line ++ ":" ++ show column

-- mkPosToken :: Token -> AlexPn -> PosToken
mkPosToken tok (AlexPn _ line column) = PosToken tok (line, column)
}
