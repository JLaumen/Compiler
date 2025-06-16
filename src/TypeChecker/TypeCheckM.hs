module TypeChecker.TypeCheckM where

import           Control.Monad.State

import           Data.Array
import           Data.List                (minimumBy)
import qualified Data.Map                 as M
import           Data.Set                 (Set, singleton, union)

import           Datastructures.CompilerM
import           Datastructures.Datatypes

import           TypeChecker.Substitution
import           TypeChecker.Type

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
        Just p  -> put (p { used = used env, typeVarCounter = typeVarCounter env })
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

lev :: String -> String -> Int
lev s t = d!(m,n)
  where
    m = length s
    n = length t
    d = array ((0,0),(m,n))
        [((i,j), entry i j) | i <- [0..m], j <- [0..n]]
    entry 0 j = j
    entry i 0 = i
    entry i j = minimum
      [ d!(i-1,j)+1
      , d!(i,j-1)+1
      , d!(i-1,j-1) + if s!!(i-1)==t!!(j-1) then 0 else 1
      ]

closestMatch :: String -> TypeCheckM String
closestMatch name = do
    env <- get
    let allKeys e = M.keys (identifiers e) ++ maybe [] allKeys (parent e)
        keys = allKeys env
        ds = map (\k -> (lev name k, k)) keys
        bestMatch = minimumBy (\a b -> compare (fst a) (fst b)) ds
    return $ snd bestMatch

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

addUse :: String -> Type -> [Substitution] -> TypeCheckM ()
addUse name t subs = do
    env <- get
    let newUsed = case M.lookup name (used env) of
            Just u  -> M.insert name (singleton t `union` u) (used env)
            Nothing -> M.insert name (singleton t) (used env)
    let newUsed' = fmap (`addInstantiation` subs) newUsed
    put $ env { used = newUsed' }

addInstantiation :: Set Type -> [Substitution] -> Set Type
addInstantiation ts subs = foldr (union . instantiate subs) mempty ts

instantiate :: [Substitution] -> Type -> Set Type
instantiate subs t = do
    let t' = substitute subs t
    singleton t `union` singleton t'

defaultEnvironment :: TypeCheckM ()
defaultEnvironment = do
    put emptyEnvironment
    mapM_ (uncurry addIdentifier)
        [("print", TFunction [TTypeVar "a" True] TVoid),
         ("isEmpty", TFunction [TList (TTypeVar "a" True)] TBool)]

runTypeCheckM :: TypeCheckM a -> (Maybe a, [CompilerError])
runTypeCheckM a = runCompilerM (evalStateT a emptyEnvironment)
