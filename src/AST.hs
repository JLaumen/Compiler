module AST where

newtype SPL
    = SPL [Decl]
    deriving (Eq, Show)

data Decl
    = DeclVarDecl VarDecl
    | DeclFunDecl FunDecl
    deriving (Eq, Show)

data VarDecl
    = VarDeclVar Id FExp
    | VarDeclType Type Id FExp
    deriving (Eq, Show)

data FunDecl = FunDecl Id (Maybe FArgs) (Maybe RetType) [VarDecl] [Stmt]
    deriving (Eq, Show)

data RetType
    = RetTypeType Type
    | Void
    deriving (Eq, Show)

data Type
    = TypeBasicType BasicType
    | List Type
    | TypeId Id
    deriving (Eq, Show)

data BasicType = IntType | BoolType | CharType
    deriving (Eq, Show)

data FArgs = FArgs (Maybe FArgs) Id (Maybe Type)
    deriving (Eq, Show)

data Stmt
    = If FExp [Stmt] (Maybe [Stmt])
    | While FExp [Stmt]
    | Assign Id (Maybe Field) FExp
    | StmtFunCall FunCall
    | Return (Maybe FExp)
    deriving (Eq, Show)

data FExp = FExp Exp (Maybe Field)
    deriving (Eq, Show)

data Exp
    = ExpId Id
    | Add FExp FExp
    | Sub FExp FExp
    | Mul FExp FExp
    | Div FExp FExp
    | Mod FExp FExp
    | Eq FExp FExp
    | Lt FExp FExp
    | Gt FExp FExp
    | Le FExp FExp
    | Ge FExp FExp
    | Neq FExp FExp
    | And FExp FExp
    | Or FExp FExp
    | Cons FExp FExp
    | Not FExp
    | Neg FExp
    | Pos FExp
    | IntLit Int
    | CharLit Char
    | ExpFalse
    | ExpTrue
    | Parenthesis FExp
    | ExpFunCall FunCall
    | EmptyList
    deriving (Eq, Show)

data Field = Hd | Tl
    deriving (Eq, Show)

data FunCall = FunCall Id (Maybe ActArgs)
    deriving (Eq, Show)

data ActArgs = ActArgs FExp (Maybe ActArgs)
    deriving (Eq, Show)

newtype Id
    = Id String
    deriving (Eq, Show)
