{
module Parser (parse) where

import Datastructures.AST
import Datastructures.CompilerM
import Datastructures.Datatypes
import Data.List (foldl')
import Parser.Lexer
import Parser.ParseM
import Parser.SPLTokens
}

-- Ensure that we will not compile if there are any conflicts in the grammar.
%error     { parseError }
%error.expected
-- There are two shift/reduce conflicts that are not easy to resolve,
-- namely because of the missing %shift for the + and - unary operators.
-- Happy does not allow for multiple directives to be given, however
-- the default behaviour is to shift, which is what we want.
%expect 2
%lexer     { lexer } { RangedToken TokenEOF _ }
%monad     { ParseM } { thenParseM } { returnParseM }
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
    strLit  { RangedToken (TokenStrLit  _) _ }
    true    { RangedToken TokenTrue      $$  }
    -- Operators
    "->"    { RangedToken TokenArrow     $$  }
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
%right    ":"
%nonassoc "<" ">" "<=" ">="
%left     "+" "-"
%left     "*" "/" "%"
%left     POS NEG "!"
%left     "->"

%%

SPL : Decls  { SPL (reverse $1) }


Decls : {- empty -} { []      }
      | Decls Decl  { $2 : $1 }


Decl : VarDecl { DeclVarDecl $1 (info $1) }
     | FunDecl { DeclFunDecl $1 (info $1) }


FunDecl : Id "(" FArgs ")" "{" FunLines "}"             { FunDecl $1 (reverse $3) Nothing (reverse $6) (info $1 <-> $7)   }
        | Id "(" FArgs ")" ":" RetType "{" FunLines "}" { FunDecl $1 (reverse $3) (Just $6) (reverse $8) (info $1 <-> $9) }


FArgs : {- empty -}    { []      }
      | FArg           { [$1]    }
      | FArgs "," FArg { $3 : $1 }


FArg : Id          { FArg $1 Nothing (info $1)        }
     | Id ":" Type { FArg $1 (Just $3) (cRange $1 $3) }


RetType : Type { RetTypeType $1 (info $1) }
        | void { Void $1                  }


FunLines : {- empty -}      { []      }
         | FunLines FunLine { $2 : $1 }


FunLine : VarDecl { FunLineVarDecl $1 (info $1) }
        | Stmt    { FunLineStmt $1 (info $1)    }


Stmt : if "(" FExp ")" "{" FunLines "}"                       { If $3 (reverse $6) Nothing ($1 <-> $7)               }
     | if "(" FExp ")" "{" FunLines "}" else "{" FunLines "}" { If $3 (reverse $6) (Just (reverse $10)) ($1 <-> $11) }
     | while "(" FExp ")" "{" FunLines "}"                    { While $3 (reverse $6) ($1 <-> $7)                    }

     | Id "=" FExp ";"   { Assign $1 Nothing $3 (info $1 <-> $4)                                                                                                             }
     | Id "=" FExp error { %^ \tk s _ -> warn (mkParseError tk "Expected semicolon, received token " Parser Warning Nothing) >> return (Assign $1 Nothing $3 (cRange $1 $3)) }

     | Id Field "=" FExp ";"   { Assign $1 (Just $2) $4 (info $1 <-> $5)                                                                                                             }
     | Id Field "=" FExp error { %^ \tk s _ -> warn (mkParseError tk "Expected semicolon, received token " Parser Warning Nothing) >> return (Assign $1 (Just $2) $4 (cRange $1 $4)) }

     | FunCall ";"   { StmtFunCall $1 (info $1 <-> $2)                                                                                                        }
     | FunCall error { %^ \tk s _ -> warn (mkParseError tk "Expected semicolon, received token " Parser Warning Nothing) >> return (StmtFunCall $1 (info $1)) }

     | return ";"   { Return Nothing ($1 <-> $2)                                                                                                      }
     | return error { %^ \tk s _ -> warn (mkParseError tk "Expected semicolon, received token " Parser Warning Nothing) >> return (Return Nothing $1) }

     | return FExp ";"   { Return (Just $2) ($1 <-> $3)                                                                                                                    }
     | return FExp error { %^ \tk s _ -> warn (mkParseError tk "Expected semicolon, received token " Parser Warning Nothing) >> return (Return (Just $2) ($1 <-> info $2)) }


VarDecl : var Id "=" FExp ";"   { VarDeclVar $2 $4 ($1 <-> $5)                                                                                                                    }
        | var Id "=" FExp error { %^ \tk s _ -> warn (mkParseError tk "Expected semicolon, received token " Parser Warning Nothing) >> return (VarDeclVar $2 $4 ($1 <-> info $4)) }

        | Type Id "=" FExp ";"   { VarDeclType $1 $2 $4 (info $1 <-> $5)                                                                                                             }
        | Type Id "=" FExp error { %^ \tk s _ -> warn (mkParseError tk "Expected semicolon, received token " Parser Warning Nothing) >> return (VarDeclType $1 $2 $4 (cRange $1 $4)) }


Type : BasicType                  { TypeBasicType $1 (info $1)               }
     | "[" Type "]"               { List $2 ($1 <-> $3)                      }
     | Id                         { TypeVar $1 (info $1)                     }
     | "(" TypeArgs ")" "->" Type { TypeFun (reverse $2) $5 ($1 <-> info $5) }


TypeArgs  : Type              { [$1]    }
          | TypeArgs "," Type { $3 : $1 }


BasicType : int  { IntType $1  }
          | bool { BoolType $1 }
          | char { CharType $1 }


FExp : Exp %shift { FExp $1 Nothing (info $1)        }
     | Exp Field  { FExp $1 (Just $2) (cRange $1 $2) }


Exp : Id %shift             { ExpId $1 (info $1)                }
    | FExp "+" FExp %shift  { Add $1 $3 (cRange $1 $3)          }
    | FExp "-" FExp %shift  { Sub $1 $3 (cRange $1 $3)          }
    | FExp "*" FExp %shift  { Mul $1 $3 (cRange $1 $3)          }
    | FExp "/" FExp %shift  { Div $1 $3 (cRange $1 $3)          }
    | FExp "%" FExp %shift  { Mod $1 $3 (cRange $1 $3)          }
    | FExp "==" FExp %shift { Eq $1 $3 (cRange $1 $3)           }
    | FExp "<" FExp %shift  { Lt $1 $3 (cRange $1 $3)           }
    | FExp ">" FExp %shift  { Gt $1 $3 (cRange $1 $3)           }
    | FExp "<=" FExp %shift { Le $1 $3 (cRange $1 $3)           }
    | FExp ">=" FExp %shift { Ge $1 $3 (cRange $1 $3)           }
    | FExp "!=" FExp %shift { Neq $1 $3 (cRange $1 $3)          }
    | FExp "&&" FExp %shift { And $1 $3 (cRange $1 $3)          }
    | FExp "||" FExp %shift { Or $1 $3 (cRange $1 $3)           }
    | FExp ":" FExp %shift  { Cons $1 $3 (cRange $1 $3)         }
    | "!" FExp %shift       { Not $2 ($1 <-> info $2)           }
    | "-" FExp %prec NEG    { Neg $2 ($1 <-> info $2)           }
    | "+" FExp %prec POS    { Pos $2 ($1 <-> info $2)           }
    | intLit                { IntLit (getInt $1) (getRange $1)  }
    | charLit               { CharLit (getChr $1) (getRange $1) }

    -- We parse a string as a list of characters.
    | strLit { do
        let str = reverse $ getStr $1
        let ran = getRange $1
        let chars = map (`CharLit` ran) str
        let fChars = map (\c -> FExp c Nothing ran) chars
        foldl' (\acc c -> Cons c (FExp acc Nothing ran) (ran)) (EmptyList ran) fChars
    }

    | false { BoolLit False $1 }
    | true  { BoolLit True $1  }

    | "(" FExp ")"   { Parenthesis $2 ($1 <-> $3)                                                                                                                      }
    | "(" FExp error { %^ \tk s _ -> warn (mkParseError tk "Unclosed parenthesis, received token " Parser Warning Nothing) >> return (Parenthesis $2 ($1 <-> info $2)) }

    | "[" "]"   { EmptyList ($1 <-> $2)                                                                                                  }
    | "[" error { %^ \tk s _ -> warn (mkParseError tk "Expected \"]\", received token " Parser Warning Nothing) >> return (EmptyList $1) }

    | FunCall { ExpFunCall $1 (info $1) }


Field : "." head { Hd ($1 <-> $2) }
      | "." tail { Tl ($1 <-> $2) }


FunCall : Id "(" FExps ")"   { FunCall $1 (reverse $3) (info $1 <-> $4)    }
        | FExp "(" FExps ")" { FunCallExp $1 (reverse $3) (info $1 <-> $4) }


FExps : {- empty -}    { []      }
      | FExp           { [$1]    }
      | FExps "," FExp { $3 : $1 }


Id : id { Id (getId $1) (getRange $1) }

{
parseError :: RangedToken -> [String] -> ParseM a
parseError tk strs = \s p -> throw $ mkParseError tk "Unexpected token " Parser Error (Just ("Possible tokens: " ++ Happy_Prelude.intercalate ", " strs))

-- Extract the range from two AST nodes and combine them.
cRange :: (Foldable f1, Foldable f2) => f1 Range -> f2 Range -> Range
cRange a1 a2 = info a1 <-> info a2

-- | Parses a string into an AST.
parse :: String -> CompilerM (SPL Range)
parse s = parser s (Position 1 1)
}
