{
module Parser where

import Parser.AST
import Parser.Lexer
import Parser.SPLTokens
import Parser.ParseM
}

-- Ensure that we will not compile if there are any conflicts in the grammar.
%error     { parseError } { report }
%error.expected
%expect 0
%lexer     { lexer } { RangedToken TokenEOF _ }
%monad     { P } { thenP } { returnP }
%name parser SPL
%tokentype { RangedToken }

%token
    -- Brackets
    "{"     { RangedToken TokenBraceL    $$  }
    "}"     { RangedToken TokenBraceR    $$  }
    "["     { RangedToken TokenBracketL  $$  }
    "]"     { RangedToken TokenBracketR  $$  }
    "("     { RangedToken TokenParenL    $$  }
    ")"     { RangedToken TokenParenR    $$  }
    -- Identifier
    id      { RangedToken (TokenId      _) _ }
    -- List operations
    head    { RangedToken TokenHead      $$  }
    tail    { RangedToken TokenTail      $$  }
    -- Literals
    charLit { RangedToken (TokenCharLit _) _ }
    false   { RangedToken TokenFalse     $$  }
    intLit  { RangedToken (TokenIntLit  _) _ }
    true    { RangedToken TokenTrue      $$  }
    -- Operators
    "=="    { RangedToken TokenEqEq      $$  }
    "<="    { RangedToken TokenLangleEq  $$  }
    ">="    { RangedToken TokenRangleEq  $$  }
    "!="    { RangedToken TokenExclEq    $$  }
    "&&"    { RangedToken TokenAmpAmp    $$  }
    "||"    { RangedToken TokenPipePipe  $$  }
    "+"     { RangedToken TokenPlus      $$  }
    "-"     { RangedToken TokenMinus     $$  }
    "*"     { RangedToken TokenStar      $$  }
    "/"     { RangedToken TokenSlash     $$  }
    "%"     { RangedToken TokenPercent   $$  }
    "<"     { RangedToken TokenLangle    $$  }
    ">"     { RangedToken TokenRangle    $$  }
    "!"     { RangedToken TokenExcl      $$  }
    -- Punctuation
    "="     { RangedToken TokenEq        $$  }
    ":"     { RangedToken TokenColon     $$  }
    ","     { RangedToken TokenComma     $$  }
    "."     { RangedToken TokenDot       $$  }
    ";"     { RangedToken TokenSemicolon $$  }
    -- Reserved keywords
    bool    { RangedToken TokenBool      $$  }
    char    { RangedToken TokenChar      $$  }
    else    { RangedToken TokenElse      $$  }
    if      { RangedToken TokenIf        $$  }
    int     { RangedToken TokenInt       $$  }
    return  { RangedToken TokenReturn    $$  }
    var     { RangedToken TokenVar       $$  }
    void    { RangedToken TokenVoid      $$  }
    while   { RangedToken TokenWhile     $$  }

%left     "||"
%left     "&&"
%left     "==" "!="
%nonassoc "<" ">" "<=" ">="
%left     "+" "-"
%left     "*" "/" "%"
%right    ":"
%left     NEG "!"

%%

SPL : Decls  { SPL (reverse $1) }


Decls : {- empty -} { []      }
      | Decls Decl  { $2 : $1 }


Decl : VarDecl { DeclVarDecl $1 (info $1) }
     | FunDecl { DeclFunDecl $1 (info $1) }


VarDecls : {- empty -}      { []      }
         | VarDecls VarDecl { $2 : $1 }


VarDecl : var Id "=" FExp ";"   { VarDeclVar $2 $4 ($1 <-> $5)                                                                                                                  }
        | var Id "=" FExp error { %^ \tk s _ -> ParseM (Just $ VarDeclVar $2 $4 ($1 <-> info $4)) [mkParseError tk "Expected semicolon, received token " Parse Warning Nothing] }

        | Type Id "=" FExp ";"   { VarDeclType $1 $2 $4 (info $1 <-> $5)                                                                                                           }
        | Type Id "=" FExp error { %^ \tk s _ -> ParseM (Just $ VarDeclType $1 $2 $4 (cRange $1 $4)) [mkParseError tk "Expected semicolon, received token " Parse Warning Nothing] }


FunDecl : Id "(" ")" "{" VarDecls Stmts "}"                   { FunDecl $1 Nothing Nothing (reverse $5) (reverse $6)  (info $1 <-> $7)     }
        | Id "(" ")" ":" RetType "{" VarDecls Stmts "}"       { FunDecl $1 Nothing (Just $5) (reverse $7) (reverse $8) (info $1 <-> $9)    }
        | Id "(" FArgs ")" "{" VarDecls Stmts "}"             { FunDecl $1 (Just $3) Nothing (reverse $6) (reverse $7)  (info $1 <-> $8)   }
        | Id "(" FArgs ")" ":" RetType "{" VarDecls Stmts "}" { FunDecl $1 (Just $3) (Just $6) (reverse $8) (reverse $9) (info $1 <-> $10) }


RetType : Type { RetTypeType $1 (info $1) }
        | void { Void $1                  }


Type : BasicType    { TypeBasicType $1 (info $1) }
     | "[" Type "]" { List $2 ($1 <-> $3)        }
     | Id           { TypeId $1 (info $1)        }


BasicType : int  { IntType $1  }
          | bool { BoolType $1 }
          | char { CharType $1 }


FArgs : Id                    { FArgs Nothing $1 Nothing (info $1)         }
      | Id ":" Type           { FArgs Nothing $1 (Just $3) (cRange $1 $3)  }
      | FArgs "," Id          { FArgs (Just $1) $3 Nothing (cRange $1 $3)  }
      | FArgs "," Id ":" Type { FArgs (Just $1) $3 (Just $5)(cRange $1 $5) }


Stmts : {- empty -} %shift { []      }
      | Stmts Stmt         { $2 : $1 }


Stmt : if "(" FExp ")" "{" Stmts "}"                    { If $3 (reverse $6) Nothing ($1 <-> $7)     }
     | if "(" FExp ")" "{" Stmts "}" else "{" Stmts "}" { If $3 (reverse $6) (Just $10) ($1 <-> $11) }
     | while "(" FExp ")" "{" Stmts "}"                 { While $3 (reverse $6) ($1 <-> $7)          }

     | Id "=" FExp ";"   { Assign $1 Nothing $3 (info $1 <-> $4)                                                                                                           }
     | Id "=" FExp error { %^ \tk s _ -> ParseM (Just $ Assign $1 Nothing $3 (cRange $1 $3)) [mkParseError tk "Expected semicolon, received token " Parse Warning Nothing] }

     | Id Field "=" FExp ";"   { Assign $1 (Just $2) $4 (info $1 <-> $5)                                                                                                           }
     | Id Field "=" FExp error { %^ \tk s _ -> ParseM (Just $ Assign $1 (Just $2) $4 (cRange $1 $4)) [mkParseError tk "Expected semicolon, received token " Parse Warning Nothing] }

     | FunCall ";"   { StmtFunCall $1 (info $1 <-> $2)                                                                                                      }
     | FunCall error { %^ \tk s _ -> ParseM (Just $ StmtFunCall $1 (info $1)) [mkParseError tk "Expected semicolon, received token " Parse Warning Nothing] }

     | return ";"   { Return Nothing ($1 <-> $2)                                                                                                    }
     | return error { %^ \tk s _ -> ParseM (Just $ Return Nothing $1) [mkParseError tk "Expected semicolon, received token " Parse Warning Nothing] }

     | return FExp ";"   { Return (Just $2) ($1 <-> $3)                                                                                                                  }
     | return FExp error { %^ \tk s _ -> ParseM (Just $ Return (Just $2) ($1 <-> info $2)) [mkParseError tk "Expected semicolon, received token " Parse Warning Nothing] }


FExp : Exp %shift { FExp $1 Nothing (info $1)        }
     | Exp Field  { FExp $1 (Just $2) (cRange $1 $2) }


Exp : Id                 { ExpId $1 (info $1)                }
    | FExp "+" FExp      { Add $1 $3 (cRange $1 $3)          }
    | FExp "-" FExp      { Sub $1 $3 (cRange $1 $3)          }
    | FExp "*" FExp      { Mul $1 $3 (cRange $1 $3)          }
    | FExp "/" FExp      { Div $1 $3 (cRange $1 $3)          }
    | FExp "%" FExp      { Mod $1 $3 (cRange $1 $3)          }
    | FExp "==" FExp     { Eq $1 $3 (cRange $1 $3)           }
    | FExp "<" FExp      { Lt $1 $3 (cRange $1 $3)           }
    | FExp ">" FExp      { Gt $1 $3 (cRange $1 $3)           }
    | FExp "<=" FExp     { Le $1 $3 (cRange $1 $3)           }
    | FExp ">=" FExp     { Ge $1 $3 (cRange $1 $3)           }
    | FExp "!=" FExp     { Neq $1 $3 (cRange $1 $3)          }
    | FExp "&&" FExp     { And $1 $3 (cRange $1 $3)          }
    | FExp "||" FExp     { Or $1 $3 (cRange $1 $3)           }
    | FExp ":" FExp      { Cons $1 $3 (cRange $1 $3)         }
    | "!" FExp           { Not $2 ($1 <-> info $2)           }
    | "-" FExp %prec NEG { Neg $2 ($1 <-> info $2)           }
    | "+" FExp           { Pos $2 ($1 <-> info $2)           }
    | intLit             { IntLit (getInt $1) (getRange $1)  }
    | charLit            { CharLit (getChr $1) (getRange $1) }
    | false              { ExpFalse $1                       }
    | true               { ExpTrue $1                        }

    | "(" FExp ")"       { Parenthesis $2 ($1 <-> $3)}
    | "(" FExp error     { %^ \tk s _ -> ParseM (Just $ Parenthesis $2 ($1 <-> info $2)) [mkParseError tk "Unclosed parenthesis, received token " Parse Warning Nothing] }
    
    | "[" "]"   { EmptyList ($1 <-> $2)                                                                                                }
    | "[" error { %^ \tk s _ -> ParseM (Just $ EmptyList $1) [mkParseError tk "Expected \"]\", received token " Parse Warning Nothing] }

    | FunCall { ExpFunCall $1 (info $1) }

    | catch { %^ \tk s _ -> ParseM (Just $ ExpError (getRange tk)) [] }


Field : "." head { Hd ($1 <-> $2)}
      | "." tail { Tl ($1 <-> $2)}


FunCall : Id "(" ")"         { FunCall $1 Nothing (info $1 <-> $3)   }
        | Id "(" ActArgs ")" { FunCall $1 (Just $3) (info $1 <-> $4) }


ActArgs : FExp             { ActArgs $1 Nothing (info $1)  }
        | FExp "," ActArgs { ActArgs $1 (Just $3) (cRange $1 $3) }


Id : id { Id (getId $1) (getRange $1) }

{
-- Report is always called before parseErorr, so we should not log any errors here.
-- We simply return an empty AST, so that the caller of the parser knows that something went horribly wrong.
parseError :: P a
parseError = \s p -> ParseM Nothing []

report :: RangedToken -> [String] -> P a -> P a
report tk strs resume = \s p -> addErrors (resume s p) [mkParseError tk "Unexpected token " Parse Error (Just $ Happy_Prelude.intercalate ", " strs)]

-- Wrapper for the parser function, so that the caller does not have to set the intial values.
parse :: String -> ParseM (SPL Range)
parse s = parser s (Position 1 1)

-- Extract the range from two AST nodes and combine them.
cRange :: (Foldable f1, Foldable f2) => f1 Range -> f2 Range -> Range
cRange a1 a2 = info a1 <-> info a2
}
