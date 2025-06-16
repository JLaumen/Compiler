{-# LANGUAGE FlexibleInstances, InstanceSigs, RecordWildCards #-}
module TypeChecker.Substitution where

import qualified Data.Set                 as S

import           Datastructures.AST       as A
import           Datastructures.Datatypes

import           Prelude                  hiding (exp)

import           TypeChecker.Type         as E

-- | Data type representing a substitution from the first type to the second type.
data Substitution = Substitution E.Type E.Type
    deriving (Eq, Show)

class Substitutable a where
    substitute :: [Substitution] -> a -> a

instance Substitutable E.Type where
    substitute subs tp = foldl (flip substituteT) tp subs
        where
            substituteT :: Substitution -> E.Type -> E.Type
            substituteT (Substitution from to) t = if from == t then to else case t of
                TList inner -> TList (substituteT (Substitution from to) inner)
                TFunction args ret -> TFunction (map (substituteT (Substitution from to)) args) (substituteT (Substitution from to) ret)
                TTypeVar _ _ -> if t == from then to else t
                TUndetermined _ -> if t == from then to else t
                _ -> t

instance Substitutable Range where
    substitute _ r = r

instance Substitutable (Range, E.Type) where
    substitute subs (r, t) = (r, substitute subs t)

instance Substitutable Environment where
    substitute subs Environment{..} = Environment
        (fmap (substitute subs) identifiers)
        (fmap (substitute subs) parent)
        typeVarCounter
        (fmap (S.map (substitute subs)) used)

instance Substitutable a => Substitutable [a] where
    substitute subs = map (substitute subs)

instance Substitutable a => Substitutable (Maybe a) where
    substitute _ Nothing     = Nothing
    substitute subs (Just a) = Just (substitute subs a)

instance Substitutable (SPL (Range, E.Type)) where
    substitute subs (SPL decls) = SPL (substitute subs decls)

instance Substitutable (Decl (Range, E.Type)) where
    substitute subs (DeclVarDecl varDecl a) = DeclVarDecl (substitute subs varDecl) (substitute subs a)
    substitute subs (DeclFunDecl funDecl a) = DeclFunDecl (substitute subs funDecl) (substitute subs a)

instance Substitutable (FunDecl (Range, E.Type)) where
    substitute subs (FunDecl idn args retType funLines a) =
        FunDecl (substitute subs idn) (substitute subs args)
                (substitute subs retType) (substitute subs funLines)
                (substitute subs a)

instance Substitutable (FArg (Range, E.Type)) where
    substitute subs (FArg idn typ a) = FArg (substitute subs idn) (substitute subs typ) (substitute subs a)

instance Substitutable (RetType (Range, E.Type)) where
    substitute subs (RetTypeType typ a) = RetTypeType (substitute subs typ) (substitute subs a)
    substitute subs (Void a)            = Void (substitute subs a)

instance Substitutable (FunLine (Range, E.Type)) where
    substitute subs (FunLineVarDecl varDecl a) = FunLineVarDecl (substitute subs varDecl) (substitute subs a)
    substitute subs (FunLineStmt stmt a) = FunLineStmt (substitute subs stmt) (substitute subs a)

instance Substitutable (Stmt (Range, E.Type)) where
    substitute subs (If cond stmts mStmts a) =
        If (substitute subs cond) (substitute subs stmts)
           (substitute subs mStmts) (substitute subs a)
    substitute subs (While cond stmts a) =
        While (substitute subs cond) (substitute subs stmts) (substitute subs a)
    substitute subs (Assign idn field exp a) =
        Assign (substitute subs idn) (substitute subs field)
               (substitute subs exp) (substitute subs a)
    substitute subs (StmtFunCall funCall a) =
        StmtFunCall (substitute subs funCall) (substitute subs a)
    substitute subs (Return mExp a) =
        Return (substitute subs mExp) (substitute subs a)

instance Substitutable (VarDecl (Range, E.Type)) where
    substitute subs (VarDeclVar idn exp a) =
        VarDeclVar (substitute subs idn) (substitute subs exp) (substitute subs a)
    substitute subs (VarDeclType typ idn exp a) =
        VarDeclType (substitute subs typ) (substitute subs idn)
                   (substitute subs exp) (substitute subs a)

instance Substitutable (A.Type (Range, E.Type)) where
    substitute subs (TypeBasicType basicType a) =
        TypeBasicType (substitute subs basicType) (substitute subs a)
    substitute subs (List typ a) = List (substitute subs typ) (substitute subs a)
    substitute subs (TypeVar idn a) = TypeVar (substitute subs idn) (substitute subs a)
    substitute subs (TypeFun fArgs retType a) =
        TypeFun (substitute subs fArgs) (substitute subs retType) (substitute subs a)

instance Substitutable (BasicType (Range, E.Type)) where
    substitute subs (IntType a)  = IntType (substitute subs a)
    substitute subs (BoolType a) = BoolType (substitute subs a)
    substitute subs (CharType a) = CharType (substitute subs a)

instance Substitutable (FExp (Range, E.Type)) where
    substitute subs (FExp exp field a) =
        FExp (substitute subs exp) (substitute subs field) (substitute subs a)

instance Substitutable (Exp (Range, E.Type)) where
    substitute subs (ExpId idn a) = ExpId (substitute subs idn) (substitute subs a)
    substitute subs (Add e1 e2 a) = Add (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Sub e1 e2 a) = Sub (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Mul e1 e2 a) = Mul (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Div e1 e2 a) = Div (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Mod e1 e2 a) = Mod (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Eq e1 e2 a) = Eq (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Lt e1 e2 a) = Lt (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Gt e1 e2 a) = Gt (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Le e1 e2 a) = Le (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Ge e1 e2 a) = Ge (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Neq e1 e2 a) = Neq (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (And e1 e2 a) = And (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Or e1 e2 a) = Or (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Cons e1 e2 a) = Cons (substitute subs e1) (substitute subs e2) (substitute subs a)
    substitute subs (Not e a) = Not (substitute subs e) (substitute subs a)
    substitute subs (Neg e a) = Neg (substitute subs e) (substitute subs a)
    substitute subs (Pos e a) = Pos (substitute subs e) (substitute subs a)
    substitute subs (IntLit n a) = IntLit n (substitute subs a)
    substitute subs (CharLit c a) = CharLit c (substitute subs a)
    substitute subs (BoolLit b a) = BoolLit b (substitute subs a)
    substitute subs (Parenthesis e a) = Parenthesis (substitute subs e) (substitute subs a)
    substitute subs (ExpFunCall f a) = ExpFunCall (substitute subs f) (substitute subs a)
    substitute subs (EmptyList a) = EmptyList (substitute subs a)

instance Substitutable (Field (Range, E.Type)) where
    substitute subs (Hd a) = Hd (substitute subs a)
    substitute subs (Tl a) = Tl (substitute subs a)

instance Substitutable (FunCall (Range, E.Type)) where
    substitute subs (FunCall idn args a) =
        FunCall (substitute subs idn) (substitute subs args) (substitute subs a)
    substitute subs (FunCallExp fExp fExps a) =
        FunCallExp (substitute subs fExp) (substitute subs fExps) (substitute subs a)

instance Substitutable (Id (Range, E.Type)) where
    substitute subs (Id name a) = Id name (substitute subs a)
