module CodeGenerator.PolyUnfolder where

import           Control.Monad            (replicateM)

import qualified Data.Map                 as M
import           Data.Set                 hiding (foldr, map)

import           Datastructures.AST
import           Datastructures.Datatypes

import           TypeChecker.Substitution
import           TypeChecker.TypeCheckM   as E

-- | Unfolds a polymorphic function by replacing its type variables with concrete types.
-- Each type variable is replaced with each of the concrete types includign int, char, bool, and list.
-- This means that a function with n different type variables will be replaced with 4^n different functions.
-- For example, a function with type (a -> b) will be replaced with
-- (int -> int), (int -> char), (int -> bool), (int -> list),
-- (char -> int), (char -> char), (char -> bool), (char -> list),
-- (bool -> int), (bool -> char), (bool -> bool), (bool -> list),
-- (list -> int), (list -> char), (list -> bool), (list -> list)
unfoldPoly :: SPL (Range, E.Type) -> M.Map String [E.Type] -> SPL (Range, E.Type)
unfoldPoly (SPL decls) _ = SPL (concatMap unfoldDecl decls)

unfoldDecl :: Decl (Range, E.Type) -> [Decl (Range, E.Type)]
unfoldDecl (DeclFunDecl f@(FunDecl {}) i) = do
    let funs = replaceFun f
    map (`DeclFunDecl` i) funs
unfoldDecl d = [d]

replaceFun :: FunDecl (Range, E.Type) -> [FunDecl (Range, E.Type)]
replaceFun f@(FunDecl (Id _ (_, funType)) _ _ _ _) = do
    let subs = getSubs (getTypeVars funType)
    let funs = replicate (length subs) f
    zipWith substitute subs funs

concreteTypes :: [E.Type]
concreteTypes = [E.TInt, E.TChar, E.TBool, E.TList TNothing]

-- | Given a list of type variables, return all combinations of substitutions
getSubs :: Set E.Type -> [[Substitution]]
getSubs ts = do
    let tvs = toList ts
    map (zipWith Substitution tvs) (replicateM (length tvs) concreteTypes)

getTypeVars :: E.Type -> Set E.Type
getTypeVars t@(E.TTypeVar _) = singleton t
getTypeVars (E.TList t) = getTypeVars t
getTypeVars (E.TFunction args retType) = do
    let argTypes = map getTypeVars args
    foldr union (getTypeVars retType) argTypes
getTypeVars _ = empty
