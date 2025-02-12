{
module Parser where

import AST
import Lexer
import SPLTokens
}

%name parse SPL
%tokentype { PosToken }
%error     { parseError }

%token
    -- Brackets
    "{"     { PosToken  TokenBraceL       _ }
    "}"     { PosToken  TokenBraceR       _ }
    "["     { PosToken  TokenBracketL     _ }
    "]"     { PosToken  TokenBracketR     _ }
    "("     { PosToken  TokenParenL       _ }
    ")"     { PosToken  TokenParenR       _ }
    -- Identifier
    id      { PosToken (TokenId      $$)  _ }
    -- List operations
    head    { PosToken  TokenHead         _ }
    tail    { PosToken  TokenTail         _ }
    -- Literals
    charLit { PosToken (TokenCharLit $$)  _ }
    false   { PosToken  TokenFalse        _ }
    intLit  { PosToken (TokenIntLit  $$)  _ }
    true    { PosToken  TokenTrue         _ }
    -- Operators
    "=="    { PosToken  TokenEqEq         _ }
    "<="    { PosToken  TokenLangleEq     _ }
    ">="    { PosToken  TokenRangleEq     _ }
    "!="    { PosToken  TokenExclEq       _ }
    "&&"    { PosToken  TokenAmpAmp       _ }
    "||"    { PosToken  TokenPipePipe     _ }
    "+"     { PosToken  TokenPlus         _ }
    "-"     { PosToken  TokenMinus        _ }
    "*"     { PosToken  TokenStar         _ }
    "/"     { PosToken  TokenSlash        _ }
    "%"     { PosToken  TokenPercent      _ }
    "<"     { PosToken  TokenLangle       _ }
    ">"     { PosToken  TokenRangle       _ }
    "!"     { PosToken  TokenExcl         _ }
    -- Punctuation
    "="     { PosToken  TokenEq           _ }
    ":"     { PosToken  TokenColon        _ }
    ","     { PosToken  TokenComma        _ }
    "."     { PosToken  TokenDot          _ }
    ";"     { PosToken  TokenSemicolon    _ }
    -- Reserved keywords
    bool    { PosToken  TokenBool         _ }
    char    { PosToken  TokenChar         _ }
    else    { PosToken  TokenElse         _ }
    if      { PosToken  TokenIf           _ }
    int     { PosToken  TokenInt          _ }
    return  { PosToken  TokenReturn       _ }
    var     { PosToken  TokenVar          _ }
    void    { PosToken  TokenVoid         _ }
    while   { PosToken  TokenWhile        _ }

%left "||"
%left "&&"
%left "==" "<" ">" "<=" ">=" "!="
%left "+" "-"
%left "*" "/" "%"
%right ":"
%left NEG "!"

%%

SPL : Decls  { SPL (reverse $1) }

Decls : {- empty -} { []      }
      | Decls Decl  { $2 : $1 }

Decl : VarDecl { DeclVarDecl $1 }
     | FunDecl { DeclFunDecl $1 }

VarDecls : {- empty -}      { []      }
         | VarDecls VarDecl { $2 : $1 }

VarDecl : var Id "=" FExp ";"  { VarDeclVar $2 $4     }
        | Type Id "=" FExp ";" { VarDeclType $1 $2 $4 }

FunDecl : Id "(" ")" "{" VarDecls Stmts "}"                   { FunDecl $1 Nothing Nothing (reverse $5) (reverse $6)     }
        | Id "(" ")" ":" RetType "{" VarDecls Stmts "}"       { FunDecl $1 Nothing (Just $5) (reverse $7) (reverse $8)   }
        | Id "(" FArgs ")" "{" VarDecls Stmts "}"             { FunDecl $1 (Just $3) Nothing (reverse $6) (reverse $7)   }
        | Id "(" FArgs ")" ":" RetType "{" VarDecls Stmts "}" { FunDecl $1 (Just $3) (Just $6) (reverse $8) (reverse $9) }

RetType : Type { RetTypeType $1 }
        | void { Void           }

Type : BasicType    { TypeBasicType $1 }
     | "[" Type "]" { List $2          }
     | Id           { TypeId $1        }

BasicType : int  { IntType  }
          | bool { BoolType }
          | char { CharType }

FArgs : Id                    { FArgs Nothing $1 Nothing     }
      | Id ":" Type           { FArgs Nothing $1 (Just $3)   }
      | FArgs "," Id          { FArgs (Just $1) $3 Nothing   }
      | FArgs "," Id ":" Type { FArgs (Just $1) $3 (Just $5) }

Stmts : {- empty -} %shift { []      }
      | Stmts Stmt         { $2 : $1 }

Stmt : if "(" FExp ")" "{" Stmts "}"                    { If $3 (reverse $6) Nothing    }
     | if "(" FExp ")" "{" Stmts "}" else "{" Stmts "}" { If $3 (reverse $6) (Just $10) }
     | while "(" FExp ")" "{" Stmts "}"                 { While $3 (reverse $6)         }
     | Id "=" FExp ";"                                  { Assign $1 Nothing $3          }
     | Id Field "=" FExp ";"                            { Assign $1 (Just $2) $4        }
     | FunCall ";"                                      { StmtFunCall $1                }
     | return ";"                                       { Return Nothing                }
     | return FExp ";"                                  { Return (Just $2)              }

FExp : Exp %shift { FExp $1 Nothing   }
     | Exp Field  { FExp $1 (Just $2) }

Exp : Id                 { ExpId $1       }
    | FExp "+" FExp      { Add $1 $3      }
    | FExp "-" FExp      { Sub $1 $3      }
    | FExp "*" FExp      { Mul $1 $3      }
    | FExp "/" FExp      { Div $1 $3      }
    | FExp "%" FExp      { Mod $1 $3      }
    | FExp "==" FExp     { Eq $1 $3       }
    | FExp "<" FExp      { Lt $1 $3       }
    | FExp ">" FExp      { Gt $1 $3       }
    | FExp "<=" FExp     { Le $1 $3       }
    | FExp ">=" FExp     { Ge $1 $3       }
    | FExp "!=" FExp     { Neq $1 $3      }
    | FExp "&&" FExp     { And $1 $3      }
    | FExp "||" FExp     { Or $1 $3       }
    | FExp ":" FExp      { Cons $1 $3     }
    | "!" FExp           { Not $2         }
    | "-" FExp %prec NEG { Neg $2         }
    | "+" FExp           { Pos $2         }
    | intLit             { IntLit $1      }
    | charLit            { CharLit $1     }
    | false              { ExpFalse       }
    | true               { ExpTrue        }
    | "(" FExp ")"       { Parenthesis $2 }
    | "[" "]"            { EmptyList      }
    | FunCall            { ExpFunCall $1  }

Field : "." head { Hd }
      | "." tail { Tl }

FunCall : Id "(" ")"         { FunCall $1 Nothing   }
        | Id "(" ActArgs ")" { FunCall $1 (Just $3) }

ActArgs : FExp             { ActArgs $1 Nothing   }
        | FExp "," ActArgs { ActArgs $1 (Just $3) }

Id : id { Id $1 }

{
parseError :: [PosToken] -> a
parseError ((PosToken tk (ln, col)):_) = error $ "Unexpected " ++ show tk ++ " at " ++ show ln ++ ":" ++ show col
parseError _                           = error "Parse error"
}
