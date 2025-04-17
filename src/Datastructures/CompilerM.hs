{-# LANGUAGE InstanceSigs #-}
module Datastructures.CompilerM where

import Datastructures.Datatypes

-- | Monad that is used all throughout the compiler.
-- The `maybe a` is the result of the computation, which might fail.
-- The `[CompilerError]` is the list of errors that have been accumulated.
data CompilerM a = CompilerM (Maybe a) [CompilerError]
    deriving (Eq, Show)

-- The functor instance is similar to the one for `Maybe`,
-- but we also remember the errors.
instance Functor CompilerM where
    fmap :: (a -> b) -> CompilerM a -> CompilerM b
    fmap f (CompilerM (Just a) errs) = CompilerM (Just (f a)) errs
    fmap _ (CompilerM Nothing errs)  = CompilerM Nothing errs

-- The applicative instance combines the errors of the function and its argument.
instance Applicative CompilerM where
    pure :: a -> CompilerM a
    pure a = CompilerM (Just a) []

    (<*>) :: CompilerM (a -> b) -> CompilerM a -> CompilerM b
    CompilerM (Just f) errs <*> CompilerM (Just a) errs' = CompilerM (Just (f a)) (errs ++ errs')
    CompilerM _ errs <*> CompilerM _ errs'               = CompilerM Nothing (errs ++ errs')

-- | Helper function for the monad instance.
-- Notice that it seems like the new errors are added to the front of the list.
-- This is intentional, because we use it to add back the old errors after new errors are generated.
addErrors :: CompilerM a -> [CompilerError] -> CompilerM a
addErrors (CompilerM a errs') errs = CompilerM a (errs ++ errs')

-- The monad instance accumulates errors.
-- The application of `f` might generate new errors,
-- which are added to the existing list of errors.
instance Monad CompilerM where
    return :: a -> CompilerM a
    return = pure

    (>>=) :: CompilerM a -> (a -> CompilerM b) -> CompilerM b
    CompilerM (Just a) errs >>= f = addErrors (f a) errs
    CompilerM Nothing errs >>= _  = CompilerM Nothing errs
