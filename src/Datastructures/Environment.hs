module Datastructures.Environment where

import Data.List (intercalate)
import Data.Map  as M

data Type
    = TInt
    | TBool
    | TChar
    | TVoid
    | TList Type
    | TFunction [Type] Type
    | TTypeVar String
    | TUndetermined Int
    | TNothing
    deriving (Eq, Ord)

instance Show Type where
    show TInt                 = "Int"
    show TBool                = "Bool"
    show TChar                = "Char"
    show TVoid                = "Void"
    show (TList t)            = "[" ++ show t ++ "]"
    show (TFunction args ret) = "fun: " ++ intercalate " -> " (Prelude.map show args) ++ (if Prelude.null args then "" else " -> ") ++ show ret
    show (TTypeVar name)      = name
    show (TUndetermined i)    = "Undetermined " ++ show i
    show TNothing             = "Nothing"

data Environment = Environment
    { variables :: Map String Type
    , functions :: Map String Type
    , parent    :: Maybe Environment
    }
    deriving (Eq, Show)

emptyEnvironment :: Environment
emptyEnvironment = Environment empty empty Nothing

newScope :: Environment -> Environment
newScope env = Environment empty empty (Just env)

lookupVariable :: Environment -> String -> Maybe Type
lookupVariable env var = case M.lookup var (variables env) of
    Just t  -> Just t
    Nothing -> case parent env of
        Just p  -> lookupVariable p var
        Nothing -> Nothing

lookupFunction :: Environment -> String -> Maybe Type
lookupFunction env fun = case M.lookup fun (functions env) of
    Just t  -> Just t
    Nothing -> case parent env of
        Just p  -> lookupFunction p fun
        Nothing -> Nothing

existsVarParent :: Environment -> String -> Bool
existsVarParent env var = case parent env of
    Just p  -> case lookupVariable p var of
        Just _  -> True
        Nothing -> False
    Nothing -> False

existsVar :: Environment -> String -> Bool
existsVar env var = case M.lookup var (variables env) of
    Just _  -> True
    Nothing -> False

existsFun :: Environment -> String -> Bool
existsFun env fun = case lookupFunction env fun of
    Just _  -> True
    Nothing -> False

addVariable :: Environment -> String -> Type -> Environment
addVariable env var t = env { variables = insert var t (variables env) }

addFunction :: Environment -> String -> Type -> Environment
addFunction env fun t = env { functions = insert fun t (functions env) }

addFunctions :: Environment -> [(String, Type)] -> Environment
addFunctions env []            = env
addFunctions env ((fun, t):fs) = addFunctions (addFunction env fun t) fs

defaultEnvironment :: Environment
defaultEnvironment = addFunctions emptyEnvironment [("print", TFunction [TTypeVar "a"] TVoid),
                                                    ("isEmpty", TFunction [TList (TTypeVar "a")] TBool)]

newInt :: Environment -> Int
newInt env = do
    let maxScope = max (maxInt (variables env)) (maxInt (functions env))
    let maxParent = maybe (-1) newInt (parent env)
    max maxScope maxParent + 1

maxInt :: Map String Type -> Int
maxInt m = let ints = (Prelude.map (getInt . snd) . toList) m
            in if Prelude.null ints then -1 else maximum ints

getInt :: Type -> Int
getInt (TList t)            = getInt t
getInt (TFunction args ret) = maximum (getInt ret:Prelude.map getInt args)
getInt (TUndetermined i)    = i
getInt _                    = -1

-- | Add a variable with an undetermined type to the environment,
-- where the `Int` is a new integer not appearing in the environment.
addNewUndetermined :: Environment -> String -> Environment
addNewUndetermined env var = addVariable env var (TUndetermined (newInt env))

isNonVoid :: Type -> Bool
isNonVoid TVoid             = False
isNonVoid (TFunction _ ret) = isNonVoid ret
isNonVoid _                 = True
