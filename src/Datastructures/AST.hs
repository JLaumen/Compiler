{-# LANGUAGE DeriveFoldable #-}
module Datastructures.AST where

import Data.Maybe
import Data.Monoid

newtype SPL a
    = SPL [Decl a]
    deriving (Eq, Foldable, Show)

data Decl a
    = DeclVarDecl (VarDecl a) a
    | DeclFunDecl (FunDecl a) a
    deriving (Eq, Foldable, Show)

data FunDecl a = FunDecl (Id a) [FArg a] (Maybe (RetType a)) [FunLine a] a
    deriving (Eq, Foldable, Show)

data FArg a = FArg (Id a) (Maybe (Type a)) a
    deriving (Eq, Foldable, Show)

data RetType a
    = RetTypeType (Type a) a
    | Void a
    deriving (Eq, Foldable, Show)

data FunLine a
    = FunLineVarDecl (VarDecl a) a
    | FunLineStmt (Stmt a) a
    deriving (Eq, Foldable, Show)

data Stmt a
    = If (FExp a) [FunLine a] (Maybe [FunLine a]) a
    | While (FExp a) [FunLine a] a
    | Assign (Id a) (Maybe (Field a)) (FExp a) a
    | StmtFunCall (FunCall a) a
    | Return (Maybe (FExp a)) a
    deriving (Eq, Foldable, Show)

data VarDecl a
    = VarDeclVar (Id a) (FExp a) a
    | VarDeclType (Type a) (Id a) (FExp a) a
    deriving (Eq, Foldable, Show)

data Type a
    = TypeBasicType (BasicType a) a
    | List (Type a) a
    | TypeVar (Id a) a
    | TypeFun [Type a] (Type a) a
    deriving (Eq, Foldable, Show)

data BasicType a
    = IntType a
    | BoolType a
    | CharType a
    deriving (Eq, Foldable, Show)

data FExp a = FExp (Exp a) (Maybe (Field a)) a
    deriving (Eq, Foldable, Show)

data Exp a
    = ExpId (Id a) a
    | Add (FExp a) (FExp a) a
    | Sub (FExp a) (FExp a) a
    | Mul (FExp a) (FExp a) a
    | Div (FExp a) (FExp a) a
    | Mod (FExp a) (FExp a) a
    | Eq (FExp a) (FExp a) a
    | Lt (FExp a) (FExp a) a
    | Gt (FExp a) (FExp a) a
    | Le (FExp a) (FExp a) a
    | Ge (FExp a) (FExp a) a
    | Neq (FExp a) (FExp a) a
    | And (FExp a) (FExp a) a
    | Or (FExp a) (FExp a) a
    | Cons (FExp a) (FExp a) a
    | Not (FExp a) a
    | Neg (FExp a) a
    | Pos (FExp a) a
    | IntLit Int a
    | CharLit Char a
    | BoolLit Bool a
    | Parenthesis (FExp a) a
    | ExpFunCall (FunCall a) a
    | EmptyList a
    deriving (Eq, Foldable, Show)

data Field a
    = Hd a
    | Tl a
    deriving (Eq, Foldable, Show)

data FunCall a
    = FunCall (Id a) [FExp a] a
    | FunCallExp (FExp a) [FExp a] a
    deriving (Eq, Foldable, Show)

data Id a = Id String a
    deriving (Eq, Foldable, Show)

-- | Unsafely extracts the metainformation of an AST node.
info :: Foldable f => f a -> a
info = fromJust . getLast . foldMap pure
