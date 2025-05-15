module CodeGenerator.CodeGen where

import Control.Monad.State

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

lookupSymbol :: String -> SymbolTable -> String
lookupSymbol name (SymbolTable smbs parent) =
    case lookup name smbs of
        Just value -> value
        Nothing -> case parent of
            Just parentTable -> lookupSymbol name parentTable
            Nothing          -> error $ "Symbol " ++ name ++ " not found"

getSymbol :: String -> CodeGen String
getSymbol name = do
    st <- get
    let value = lookupSymbol name (symbolTable st)
    return value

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
    ( insert "isEmpty_listint_" "@isEmpty_list"
    . insert "isEmpty_listchar_" "@isEmpty_list"
    . insert "isEmpty_listbool_" "@isEmpty_list"
    . insert "isEmpty_listlist_" "@isEmpty_list"
    . insert "print_int_" "@print_int"
    . insert "print_char_" "@print_char"
    . insert "print_bool_" "@print_bool"
    . insert "print_listint_" "@print_list"
    . insert "print_listchar_" "@print_list"
    . insert "print_listbool_" "@print_list"
    . insert "print_listlist_" "@print_list"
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
