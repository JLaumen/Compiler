module CodeGenerator.InitCodeGen where

import CodeGenerator.CodeGen

import Data.Char                (ord)
import Data.List                (intercalate)
import Data.Maybe               (fromJust)

import Datastructures.AST
import Datastructures.Datatypes

import Prelude                  hiding (exp)

import TypeChecker              (getType)
import TypeChecker.Type         as E

tab :: String
tab = "    "

getSize :: E.Type -> String
getSize t = case t of
    TInt               -> "i64"
    TBool              -> "i1"
    TChar              -> "i8"
    TVoid              -> "void"
    TList _            -> "%List*"
    TFunction args ret -> getSize ret ++ " (" ++ intercalate ", " (map getSize args) ++ ")*"
    _                  -> "UNSUPPORTED"

getBits :: E.Type -> String
getBits TInt      = "64"
getBits TBool     = "1"
getBits TChar     = "8"
getBits (TList _) = "64" -- Assuming pointers are 64 bits
getBits _         = "UNSUPPORTED"

addGlobalToSymbolTable :: Decl (Range, E.Type) -> CodeGen ()
addGlobalToSymbolTable (DeclVarDecl (VarDeclVar (Id name _) _ _) _) = do
    let globalName = "@_" ++ name
    addSymbol name globalName
addGlobalToSymbolTable (DeclVarDecl (VarDeclType _ (Id name _) _ _) _) = do
    let globalName = "@_" ++ name
    addSymbol name globalName
addGlobalToSymbolTable (DeclFunDecl (FunDecl (Id name (_, t)) _ _ _ _) _) = do
    let globalName = if name == "main" then
            "@main"
        else
            "@_" ++ name ++ "_" ++ getFunTypeStr t
    addSymbol (if name == "main" then name else name ++ "_" ++ getFunTypeStr t) globalName

getFunTypeStr :: E.Type -> String
getFunTypeStr (TFunction args ret) = "_" ++ concatMap getFunTypeStr args ++ getFunTypeStr ret ++ "_"
getFunTypeStr (TList t)            = "list" ++ getFunTypeStr t
getFunTypeStr TInt                 = "int_"
getFunTypeStr TBool                = "bool_"
getFunTypeStr TChar                = "char_"
getFunTypeStr TNothing             = "nothing_"
getFunTypeStr TVoid                = "void_"
getFunTypeStr (TUndetermined i)    = error $ "getFunTypeStr: Undetermined type " ++ show i
getFunTypeStr (TTypeVar name _)      = error $ "getFunTypeStr: Type variable " ++ name ++ " encountered"

generateGlobalVarDecl :: VarDecl (Range, E.Type) -> CodeGen ()
-- The type is already determined in the type checker, so we can throw away the type in the source code
generateGlobalVarDecl (VarDeclType _ name exp i) = generateGlobalVarDecl (VarDeclVar name exp i)
generateGlobalVarDecl (VarDeclVar (Id name _) (FExp exp Nothing _) (_, t)) = do
    addInstruction $ "; Global variable declaration " ++ name
    mGlobalName <- getSymbol name
    let globalName = fromJust mGlobalName
    let sz = getSize t
    case exp of
        IntLit value _  -> do
            addInstruction $ globalName ++ " = global " ++ sz ++ " " ++ show value ++ "\n"
        CharLit value _ -> do
            addInstruction $ globalName ++ " = global " ++ sz ++ " " ++ show (ord value) ++ "\n"
        BoolLit value _ -> do
            addInstruction $ globalName ++ " = global " ++ sz ++ " " ++ show (if value then 1 :: Int else 0) ++ "\n"
        _              -> do
            addInstruction $ globalName ++ " = global " ++ sz ++ " null\n"
            addInitInstruction $ "; Start initialize global variable " ++ name
            reg <- generateInitExp exp
            addInitInstruction $ "store " ++ sz ++ " " ++ reg ++ ", " ++ sz ++ "* " ++ globalName
            addInitInstruction $ "; End initialize global variable " ++ name ++ "\n"
generateGlobalVarDecl _ = error "Unsupported global variable declaration"

generateInitFExp :: FExp (Range, E.Type) -> CodeGen String
generateInitFExp (FExp exp Nothing _) = generateInitExp exp
generateInitFExp (FExp exp (Just (Hd _)) (_, t)) = do
    reg <- generateInitExp exp
    regHead <- newReg
    addInitInstruction $ tab ++ regHead ++ " = call i8* @get_head(%List* " ++ reg ++ ")"
    -- Cast the head pointer to the correct type (from generic to specific)
    let sz = getSize t
    regHeadCast <- newReg
    addInitInstruction $ tab ++ regHeadCast ++ " = bitcast i8* " ++ regHead ++ " to " ++ sz ++ "*"
    -- Load the value from the head pointer
    regHeadVal <- newReg
    addInitInstruction $ tab ++ regHeadVal ++ " = load " ++ sz ++ ", " ++ sz ++ "* " ++ regHeadCast
    return regHeadVal
generateInitFExp (FExp exp (Just (Tl _)) _) = do
    reg <- generateInitExp exp
    regTail <- newReg
    addInitInstruction $ tab ++ regTail ++ " = call %List* @get_tail(%List* " ++ reg ++ ")"
    return regTail

generateInitExp :: Exp (Range, E.Type) -> CodeGen String
generateInitExp (ExpId (Id name _) (_, t)) = do
    reg <- newReg
    mGlobalName <- getSymbol name
    let globalName = fromJust mGlobalName
    let sz = getSize t
    addInitInstruction $ reg ++ " = load " ++ sz ++ ", " ++ sz ++ "* " ++ globalName
    return reg
generateInitExp (Add exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    addInitInstruction $ reg ++ " = add i64 " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Sub exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    addInitInstruction $ reg ++ " = sub i64 " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Mul exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    addInitInstruction $ reg ++ " = mul i64 " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Div exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    addInitInstruction $ reg ++ " = sdiv i64 " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Mod exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    addInitInstruction $ reg ++ " = srem i64 " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Eq exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInitInstruction $ reg ++ " = icmp eq " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Lt exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInitInstruction $ reg ++ " = icmp slt " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Gt exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInitInstruction $ reg ++ " = icmp sgt " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Le exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInitInstruction $ reg ++ " = icmp sle " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Ge exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInitInstruction $ reg ++ " = icmp sge " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Neq exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInitInstruction $ reg ++ " = icmp ne " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (And exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    addInitInstruction $ reg ++ " = and i1 " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Or exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    reg  <- newReg
    addInitInstruction $ reg ++ " = or i1 " ++ reg1 ++ ", " ++ reg2
    return reg
generateInitExp (Cons exp1 exp2 _) = do
    reg1 <- generateInitFExp exp1
    reg2 <- generateInitFExp exp2
    -- Allocate memory on the heap for the head value
    regHeadAlloc <- newReg
    let headSize = getBits (getType exp1)
    let headType = getSize (getType exp1) -- Get the type of exp1 (e.g., i64, i8, etc.)
    addInitInstruction $ tab ++ regHeadAlloc ++ " = call i8* @malloc(i64 " ++ headSize ++ ")"
    -- Cast the allocated space pointer to the correct type (from generic to specific)
    regHead <- newReg
    addInitInstruction $ tab ++ regHead ++ " = bitcast i8* " ++ regHeadAlloc ++ " to " ++ headType ++ "*"
    -- Store the value of exp1 into the allocated space
    addInitInstruction $ tab ++ "store " ++ headType ++ " " ++ reg1 ++ ", " ++ headType ++ "* " ++ regHead
    -- Cast the head pointer back to i8* (generic pointer)
    regHeadPtr <- newReg
    addInitInstruction $ tab ++ regHeadPtr ++ " = bitcast " ++ headType ++ "* " ++ regHead ++ " to i8*"
    -- Call the @create_list function to create a new list node
    regList <- newReg
    addInitInstruction $ tab ++ regList ++ " = call %List* @create_list(i8* " ++ regHeadPtr ++ ", %List* " ++ reg2 ++ ")"
    -- Return the register containing the new list
    return regList
generateInitExp (Not exp _) = do
    reg1 <- generateInitFExp exp
    reg  <- newReg
    addInitInstruction $ reg ++ " = xor i1 " ++ reg1 ++ ", 1"
    return reg
generateInitExp (Neg exp _) = do
    reg1 <- generateInitFExp exp
    reg  <- newReg
    addInitInstruction $ reg ++ " = sub i64 0, " ++ reg1
    return reg
generateInitExp (Pos _ _) = error "Pos operation should be handled in the type checker"
generateInitExp (IntLit value _) = do
    reg <- newReg
    addInitInstruction $ reg ++ " = add i64 0, " ++ show value
    return reg
generateInitExp (CharLit value _) = do
    reg <- newReg
    addInitInstruction $ reg ++ " = add i8 0, " ++ show (ord value)
    return reg
generateInitExp (BoolLit value _) = do
    reg <- newReg
    addInitInstruction $ reg ++ " = add i1 0, " ++ show (if value then 1 :: Int else 0)
    return reg
generateInitExp (Parenthesis exp _) = generateInitFExp exp
generateInitExp (ExpFunCall funCall _) = generateInitFunCall funCall
generateInitExp (EmptyList _) = do
    reg <- newReg
    addInitInstruction $ tab ++ reg ++ " = call %List* @create_empty_list()"
    return reg

generateInitFunCall :: FunCall (Range, E.Type) -> CodeGen String
generateInitFunCall (FunCall (Id name (_, funType)) args (_, t)) = do
    regs <- mapM generateInitFExp args
    let argTypesStr = map (getSize . getType) args
    let argTup = zip argTypesStr regs
    let argStr = intercalate ", " (map (\(t', r) -> t' ++ " " ++ r) argTup)
    let retTypeStr = getSize t
    mGlobalName <- getSymbol name
    case mGlobalName of
        Just globalName -> do
            -- Indirect call via function pointer variable
            funPtrReg <- newReg
            let funPtrType = getSize funType
            addInitInstruction $ tab ++ funPtrReg ++ " = load " ++ funPtrType ++ ", " ++ funPtrType ++ "* " ++ globalName
            if t == TVoid then do
                addInitInstruction $ "    call " ++ retTypeStr ++ " " ++ funPtrReg ++ "(" ++ argStr ++ ")"
                return $ error "Cannot use return value of void function"
            else do
                reg <- newReg
                addInitInstruction $ tab ++ reg ++ " = call " ++ retTypeStr ++ " " ++ funPtrReg ++ "(" ++ argStr ++ ")"
                return reg
        Nothing -> do
            -- Direct call to function name
            let name' = if name == "main" then name else name ++ "_" ++ getFunTypeStr funType
            mGlobalName' <- getSymbol name'
            let globalName' = case mGlobalName' of
                    Just gName -> gName
                    Nothing    -> error $ "Function " ++ name' ++ " not found in symbol table"
            if t == TVoid then do
                addInitInstruction $ "    call " ++ retTypeStr ++ " " ++ globalName' ++ "(" ++ argStr ++ ")"
                return $ error "Cannot use return value of void function"
            else do
                reg <- newReg
                addInitInstruction $ tab ++ reg ++ " = call " ++ retTypeStr ++ " " ++ globalName' ++ "(" ++ argStr ++ ")"
                return reg
generateInitFunCall (FunCallExp fExp fExps _) = do
    reg <- generateInitFExp fExp
    regs <- mapM generateInitFExp fExps
    let argTypesStr = getSize (getType fExp) : map (getSize . getType) fExps
    let argTup = zip argTypesStr (reg : regs)
    let argStr = intercalate ", " (map (\(t', r) -> t' ++ " " ++ r) argTup)
    let retTypeStr = getSize (getType fExp)
    if retTypeStr == "void" then do
        addInitInstruction $ "    call " ++ retTypeStr ++ " " ++ reg ++ "(" ++ argStr ++ ")"
        return $ error "Cannot use return value of void function"
    else do
        retReg <- newReg
        addInitInstruction $ tab ++ retReg ++ " = call " ++ retTypeStr ++ " " ++ reg ++ "(" ++ argStr ++ ")"
        return retReg
