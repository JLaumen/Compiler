module TypeChecker.Type (Type(..), Environment(..)) where

import           Data.List (intercalate)
import qualified Data.Map  as M
import           Data.Set  (Set)

data Type
    = TInt
    | TBool
    | TChar
    | TVoid
    | TList Type
    | TFunction [Type] Type
    | TTypeVar String Bool
    | TUndetermined Int
    | TNothing
    deriving (Eq, Ord)

instance Show Type where
    show TInt                 = "Int"
    show TBool                = "Bool"
    show TChar                = "Char"
    show TVoid                = "Void"
    show (TList t)            = "[" ++ show t ++ "]"
    show (TFunction args ret) = "(" ++ intercalate " -> " (map show args) ++ ") -> " ++ show ret
    show (TTypeVar name b)    = name ++ if b then "?" else ""
    show (TUndetermined i)    = "Undetermined " ++ show i
    show TNothing             = "Nothing"

data Environment = Environment
    { identifiers    :: M.Map String Type
    , parent         :: Maybe Environment
    , typeVarCounter :: Int
    , used           :: M.Map String (Set Type)
    }
    deriving (Eq, Show)
