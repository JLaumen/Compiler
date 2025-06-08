module TypeChecker.Unification where

import Control.Monad.State

import Datastructures.CompilerM
import Datastructures.Datatypes

import TypeChecker.Substitution
import TypeChecker.TypeCheckM

substituteEnv :: [Substitution] -> TypeCheckM [Substitution]
substituteEnv subs = do
    env <- get
    put $ substitute subs env
    return subs

unify :: Range -> Type -> Type -> TypeCheckM [Substitution]
unify range t1 t2 = do
    subs <- unify' range t1 t2
    checkInfinite range subs
    return subs

unify' :: Range -> Type -> Type -> TypeCheckM [Substitution]
unify' range t1 t2
    -- If the types are the same, then no substitutions are necessary.
    | t1 == t2 = return []

    -- If one (or both) of the types are undetermined, we can just substitute it for the other type.
    | TUndetermined _ <- t1 = substituteEnv [Substitution t1 t2]
    | TUndetermined _ <- t2 = substituteEnv [Substitution t2 t1]

    -- If both types are list types, we unify the inner types.
    | TList inner1 <- t1, TList inner2 <- t2 = unify' range inner1 inner2

    -- If both types are function types, we check that the number of arguments match.
    | TFunction args1 ret1 <- t1, TFunction args2 ret2 <- t2 =
        if length args1 /= length args2 then
            lift $ throw (range, "Expected " ++ show (length args2) ++ " arguments, but received " ++ show (length args1), Typing, Error, Nothing)
        else do
            subs1 <- unifyList range args1 args2
            subs2 <- unify' range (substitute subs1 ret1) (substitute subs1 ret2)
            -- sub1 and subs2 are already substituted into the environment at this point.
            return $ subs1 ++ subs2

    -- In any other case, type unifcation fails.
    | otherwise = lift $ throw (range, "Could not unify type \"" ++ show t1 ++ "\" with expected type \"" ++ show t2 ++ "\"", Typing, Error, Nothing)

unifyList :: Range -> [Type] -> [Type] -> TypeCheckM [Substitution]
unifyList _ [] [] = return []
unifyList range (t1:ts1) (t2:ts2) = do
    subs1 <- unify' range t1 t2
    -- When we unify a function argument, we might instantiate a type variable.
    -- Thus, we need to apply the substitutions to the rest of the list.
    subs2 <- unifyList range (map (substitute subs1) ts1) (map (substitute subs1) ts2)
    return $ subs1 ++ subs2
unifyList _ _ _ = error "unifyList: Lists have different lengths"

-- | Unify two types, and return the most general unifier.
-- If the types cannot be unified, an error is returned.
-- The second type is allowed to be more general than the first type,
-- but not the other way around. For example, "Int" can be unified with "a",
-- but "a" cannot be unified with "Int". This behaviour is useful mainly for
-- type checking polymorphic function calls.
-- The second argument can be thought of as the "expected" type.
unifyF
    :: Range
    -- ^ The range which will be used for the error
    -> Type
    -- ^ The first, more specific type
    -> Type
    -- ^ The second, more general, expected type
    -> TypeCheckM [Substitution]
unifyF range t1 t2 = do
    subs <- unifyF' range t1 t2
    _ <- checkInfinite range subs
    return subs

unifyF' :: Range -> Type -> Type -> TypeCheckM [Substitution]
unifyF' range t1 t2
    -- If the types are the same, then no substitutions are necessary.
    | t1 == t2 = return []

    -- If the second type is a type variable, we can substitute it for the first type.
    | TTypeVar _ <- t2 = return [Substitution t2 t1]

    -- If one (or both) of the types are undetermined, we can just substitute it for the other type.
    | TUndetermined _ <- t1 = return [Substitution t1 t2]
    | TUndetermined _ <- t2 = return [Substitution t2 t1]

    -- If both types are list types, we unify the inner types.
    | TList inner1 <- t1, TList inner2 <- t2 = unifyF' range inner1 inner2

    -- If both types are function types, we check that the number of arguments match.
    | TFunction args1 ret1 <- t1, TFunction args2 ret2 <- t2 =
        if length args1 /= length args2 then
            lift $ throw (range, "Expected " ++ show (length args2) ++ " arguments, but received " ++ show (length args1), Typing, Error, Nothing)
        else do
            subs1 <- unifyListF range args1 args2
            subs2 <- unifyF' range (substitute subs1 ret1) (substitute subs1 ret2)
            return $ subs1 ++ subs2

    -- In any other case, type unifcation fails.
    | otherwise = lift $ throw (range, "Could not unifyF type \"" ++ show t1 ++ "\" with expected type \"" ++ show t2 ++ "\"", Typing, Error, Nothing)

unifyListF :: Range -> [Type] -> [Type] -> TypeCheckM [Substitution]
unifyListF _ [] [] = return []
unifyListF range (t1:ts1) (t2:ts2) = do
    subs1 <- unifyF' range t1 t2
    -- When we unify a function argument, we might instantiate a type variable.
    -- Thus, we need to apply the substitutions to the rest of the list.
    subs2 <- unifyListF range (map (substitute subs1) ts1) (map (substitute subs1) ts2)
    return $ subs1 ++ subs2
unifyListF _ _ _ = error "UnifyListF called with lists of different lengths"

-- Check if a substitution would create an infinite type,
-- by checking if any of the undetermined types of the first type
-- are present in the second type.
checkInfinite :: Range -> [Substitution] -> TypeCheckM ()
checkInfinite _ [] = return ()
checkInfinite range(Substitution t1 t2:subs) = do
    if checkInfinite' (Substitution t1 t2) then
        lift $ throw (range, "Could not construct the infinite type \"" ++ show t1 ++ " ~ " ++ show t2 ++ "\"", Typing, Error, Nothing)
    else checkInfinite range subs

checkInfinite' :: Substitution -> Bool
checkInfinite' (Substitution (TUndetermined i1) (TUndetermined i2)) = i1 == i2
checkInfinite' (Substitution (TList t1) t2) = checkInfinite' (Substitution t1 t2)
checkInfinite' (Substitution t1 (TList t2)) = checkInfinite' (Substitution t1 t2)
checkInfinite' (Substitution (TFunction args1 ret1) t2) = any (\x -> checkInfinite' (Substitution x t2)) args1 || checkInfinite' (Substitution ret1 t2)
checkInfinite' (Substitution t1 (TFunction args2 ret2)) = any (checkInfinite' . Substitution t1) args2 || checkInfinite' (Substitution t1 ret2)
checkInfinite' _ = False
