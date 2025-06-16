module CodeGenerator.CodeGen where

import Control.Monad.State

import Data.List           (isPrefixOf)
import Data.Map            hiding (map)

import Prelude             hiding (lookup)

data SymbolTable = SymbolTable
    { symbols           :: Map String String
    , parentSymbolTable :: Maybe SymbolTable
    }

-- | Define a state for the code generator
data CodeGenState = CodeGenState
    { symbolTable      :: SymbolTable
    , instructions     :: [String]
    , initInstructions :: [String]
    , regCounter       :: Int
    , labelCounter     :: Int
    }

type CodeGen = State CodeGenState

lookupSymbol :: String -> SymbolTable -> Maybe String
lookupSymbol name (SymbolTable smbs parent) =
    case lookup name smbs of
        Just value -> Just value
        Nothing -> case parent of
            Just parentTable -> lookupSymbol name parentTable
            Nothing          -> Nothing

getSymbol :: String -> CodeGen (Maybe String)
getSymbol name =
    -- If string starts with "isEmpty__", then return "@isEmpty_list"
    -- Perhaps we could add some more abstraction in the future,
    -- But since this is the only built-in function that works for all types,
    -- this is fine for now.
    if "isEmpty__" `isPrefixOf` name then
        return $ Just "@isEmpty_list"
    else
        gets (lookupSymbol name . symbolTable)

addSymbol :: String -> String -> CodeGen ()
addSymbol name value = do
    st <- get
    let newSymbols = insert name value (symbols (symbolTable st))
    put $ st { symbolTable = (symbolTable st) { symbols = newSymbols } }

addInstruction :: String -> CodeGen ()
addInstruction instr = do
    st <- get
    let newInstructions = instructions st ++ [instr]
    put $ st { instructions = newInstructions }

addInitInstruction :: String -> CodeGen ()
addInitInstruction instr = do
    st <- get
    let newInitInstructions = initInstructions st ++ ["    " ++ instr]
    put $ st { initInstructions = newInitInstructions }

newReg :: CodeGen String
newReg = do
    st <- get
    let reg = "%r" ++ show (regCounter st)
    put $ st { regCounter = regCounter st + 1 }
    return reg

newLabel :: CodeGen String
newLabel = do
    st <- get
    let label = "L_" ++ show (labelCounter st)
    put $ st { labelCounter = labelCounter st + 1 }
    return label

newScope :: CodeGen ()
newScope = do
    st <- get
    let newSymbolTable = SymbolTable empty (Just (symbolTable st))
    put $ st { symbolTable = newSymbolTable }

closeScope :: CodeGen ()
closeScope = do
    st <- get
    case symbolTable st of
        SymbolTable _ Nothing       -> error "Cannot close the global scope"
        SymbolTable _ (Just parent) -> put $ st { symbolTable = parent }

initialTable :: Map String String
initialTable =
    ( insert "print__int_void__" "@print_int"
    . insert "print__char_void__" "@print_char"
    . insert "print__bool_void__" "@print_bool"
    . insert "print__listint_void__" "@print_listint"
    . insert "print__listchar_void__" "@print_listchar"
    . insert "print__listbool_void__" "@print_listbool"
    ) empty

-- | Initialize the code generator state
initialState :: CodeGenState
initialState = CodeGenState
    { symbolTable = SymbolTable initialTable Nothing
    , instructions = []
    , initInstructions = []
    , regCounter = 0
    , labelCounter = 0
    }
