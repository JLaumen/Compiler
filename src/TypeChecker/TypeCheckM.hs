module TypeChecker.TypeCheckM where

import           Control.Monad.State

import           Data.List
import qualified Data.Map                 as M

import           Datastructures.CompilerM
import           Datastructures.Datatypes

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
    show (TFunction args ret) = "fun: " ++ intercalate " -> " (map show args) ++ (if null args then "" else " -> ") ++ show ret
    show (TTypeVar name)      = name
    show (TUndetermined i)    = "Undetermined " ++ show i
    show TNothing             = "Nothing"

data Environment = Environment
    { identifiers    :: M.Map String Type
    , parent         :: Maybe Environment
    , typeVarCounter :: Int
    , used           :: M.Map String [Type]
    }
    deriving (Eq, Show)

emptyEnvironment :: Environment
emptyEnvironment = Environment M.empty Nothing 0 M.empty

type TypeCheckM a = StateT Environment CompilerM a

addIdentifier :: String -> Type -> TypeCheckM ()
addIdentifier name typ = do
    env <- get
    put $ env { identifiers = M.insert name typ (identifiers env) }

newScope :: TypeCheckM ()
newScope = do
    env <- get
    let newEnv = Environment
            { identifiers = M.empty
            , parent = Just env
            , typeVarCounter = typeVarCounter env
            , used = used env
            }
    put newEnv

closeScope :: TypeCheckM ()
closeScope = do
    env <- get
    case parent env of
        Just p  -> put (p { used = used env })
        Nothing -> error "No parent environment"

newTypeVar :: TypeCheckM Int
newTypeVar = do
    env <- get
    let counter = typeVarCounter env
    put $ env { typeVarCounter = counter + 1 }
    return counter

lookupIdentifier' :: String -> Environment -> Maybe Type
lookupIdentifier' name env = case M.lookup name (identifiers env) of
    Just t -> return t
    Nothing  -> case parent env of
        Just p  -> lookupIdentifier' name p
        Nothing -> Nothing

lookupIdentifier :: String -> TypeCheckM (Maybe Type)
lookupIdentifier name = gets $ lookupIdentifier' name

lookupIdentifierScope :: String -> TypeCheckM (Maybe Type)
lookupIdentifierScope name = do
    env <- get
    case M.lookup name (identifiers env) of
        Just typ -> return $ Just typ
        Nothing  -> return Nothing

lookupIdentifierParent :: String -> TypeCheckM (Maybe Type)
lookupIdentifierParent name = do
    env <- get
    case parent env of
        Just p  -> return $ lookupIdentifier' name p
        Nothing -> return Nothing

existsIdentifier :: String -> TypeCheckM Bool
existsIdentifier name = do
    env <- get
    case lookupIdentifier' name (env { parent = Nothing }) of
        Just _  -> return True
        Nothing -> return False

existsIdentifierParent :: String -> TypeCheckM Bool
existsIdentifierParent name = do
    env <- get
    case parent env of
        Just pEnv -> case lookupIdentifier' name pEnv of
            Just _  -> return True
            Nothing -> return False
        Nothing -> return False

addUse :: String -> Type -> TypeCheckM ()
addUse name t = do
    env <- get
    let newUsed = case M.lookup name (used env) of
            Just u  -> M.insert name ([t] `union` u) (used env)
            Nothing -> M.insert name [t] (used env)
    put $ env { used = newUsed }

defaultEnvironment :: TypeCheckM ()
defaultEnvironment = do
    put emptyEnvironment
    mapM_ (uncurry addIdentifier)
        [("print", TFunction [TTypeVar "a"] TVoid),
         ("isEmpty", TFunction [TList (TTypeVar "a")] TBool)]

runTypeCheckM :: TypeCheckM a -> (Maybe a, [CompilerError])
runTypeCheckM a = runCompilerM (evalStateT a emptyEnvironment)
