module CodeGenerator.PolyUnfolder where

import qualified Data.Map                 as M
import qualified Data.Set                 as S

import           Datastructures.AST
import           Datastructures.Datatypes

import           TypeChecker.Substitution
import           TypeChecker.Type         as E

-- | Unfolds a polymorphic function by replacing its type variables with concrete types.
-- Each type variable is replaced with each of the concrete types includign int, char, bool, and list.
-- This means that a function with n different type variables will be replaced with 4^n different functions.
-- For example, a function with type (a -> b) will be replaced with
-- (int -> int), (int -> char), (int -> bool), (int -> list),
-- (char -> int), (char -> char), (char -> bool), (char -> list),
-- (bool -> int), (bool -> char), (bool -> bool), (bool -> list),
-- (list -> int), (list -> char), (list -> bool), (list -> list)
unfoldPoly :: SPL (Range, E.Type) -> M.Map String (S.Set E.Type) -> SPL (Range, E.Type)
unfoldPoly (SPL decls) u = SPL (concatMap (`unfoldDecl` u) decls)

unfoldDecl :: Decl (Range, E.Type) -> M.Map String (S.Set E.Type) -> [Decl (Range, E.Type)]
unfoldDecl d@(DeclFunDecl f@(FunDecl (Id name _) _ _ _ _) i) u = if name == "main" then [d] else do
    let mConcreteTypes = M.lookup name u
    case mConcreteTypes of
        Nothing -> []
        Just concreteTypes -> do
            -- Remove concrete types that contain type variables, except for the main function
            let concreteTypes' = S.filter (not . hasTypeVar) concreteTypes
            let funs = replicate (length concreteTypes') f
            map (`DeclFunDecl` i) $ zipWith monomorphise funs (S.toList concreteTypes')
unfoldDecl d _ = [d]

monomorphise :: FunDecl (Range, E.Type) -> E.Type -> FunDecl (Range, E.Type)
monomorphise f@(FunDecl (Id _ (_, funType)) _ _ _ _) concreteType = substitute (getSubs funType concreteType) f

getSubs :: E.Type -> E.Type -> [Substitution]
getSubs (E.TFunction args1 ret1) (E.TFunction args2 ret2) =
    concat (zipWith getSubs args1 args2) ++ getSubs ret1 ret2
getSubs (E.TList t1) (E.TList t2) = getSubs t1 t2
getSubs t1@(E.TTypeVar _ _) t2 = [Substitution t1 t2]
getSubs _ _ = []

hasTypeVar :: E.Type -> Bool
hasTypeVar (E.TTypeVar _ _)       = True
hasTypeVar (E.TList t)            = hasTypeVar t
hasTypeVar (E.TFunction args ret) = any hasTypeVar args || hasTypeVar ret
hasTypeVar _                      = False
