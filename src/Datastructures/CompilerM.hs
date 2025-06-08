module Datastructures.CompilerM where

import Control.Monad
import Control.Monad.Trans.Maybe
import Control.Monad.Writer

import Data.DList

import Datastructures.Datatypes

type CompilerM = MaybeT (Writer (DList CompilerError))

runCompilerM :: CompilerM a -> (Maybe a, [CompilerError])
runCompilerM = fmap toList . runWriter . runMaybeT

abort :: CompilerM a
abort = mzero

throw :: CompilerError -> CompilerM a
throw msg = tell (singleton msg) >> abort

warn :: CompilerError -> CompilerM ()
warn msg = tell $ singleton msg
