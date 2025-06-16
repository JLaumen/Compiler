module CodeGenerator where

import           CodeGenerator.CodeGen
import           CodeGenerator.InitCodeGen
import           CodeGenerator.PolyUnfolder
import           CodeGenerator.PreludeGen

import           Control.Monad              (when)
import           Control.Monad.State

import           Data.Char                  (ord)
import           Data.List                  (intercalate)
import qualified Data.Map                   as M
import           Data.Maybe                 (fromJust)
import           Data.Set                   (Set)

import           Datastructures.AST
import           Datastructures.Datatypes

import           Prelude                    hiding (exp, lookup)

import           TypeChecker                (getType)
import           TypeChecker.Type           as E (Type (..))

-- | Generate LLVM IR code from typed AST
generate :: SPL (Range, E.Type) -> M.Map String (Set E.Type) -> String
generate spl used = evalState (generateCode (unfoldPoly spl used)) initialState

generateCode :: SPL (Range, E.Type) -> CodeGen String
generateCode (SPL decls) = do
    mapM_ addGlobalToSymbolTable decls
    generatePrelude
    mapM_ generateDecl decls
    finInstr <- gets instructions
    initInstr <- gets initInstructions
    let finInitInstr = "define void @_init_globals() {\n" ++ unlines initInstr ++ "    ret void\n}\n"
    let llvm = unlines finInstr ++ finInitInstr
    return llvm

generateDecl :: Decl (Range, E.Type) -> CodeGen ()
generateDecl (DeclVarDecl varDecl _) = generateGlobalVarDecl varDecl
generateDecl (DeclFunDecl funDecl _) = generateFunDecl funDecl

generateFunDecl :: FunDecl (Range, E.Type) -> CodeGen ()
generateFunDecl (FunDecl (Id name (_, funType)) args _ funLines _) = do
    -- Scope the function arguments
    let name' = if name == "main" then name else name ++ "_" ++ getFunTypeStr funType
    mGlobalName <- getSymbol name'
    let globalName = fromJust mGlobalName
    addInstruction $ "; Function declaration " ++ name
    let (argTypes, retType) = case funType of
            E.TFunction a r -> (a, r)
            _               -> error "Function type is somehow not a function"
    let retTypeStr = getSize retType
    let argTypesStr = map getSize argTypes
    let argNamesStr = map getArgName args
    let sigTup = zip argTypesStr argNamesStr
    let sigStr = intercalate ", " (map (\(t, n) -> t ++ " " ++ n) sigTup)
    addInstruction $ "define " ++ retTypeStr ++ " " ++ globalName ++ "(" ++ sigStr ++ ") {"
    newScope
    mapM_ scopeFunArg args
    when (name == "main") $ addInstruction "    call void @_init_globals()"
    addInstruction "    ; Function body"
    mapM_ generateFunLine funLines
    addInstruction $ tab ++ "unreachable"
    addInstruction "}\n"
    closeScope

scopeFunArg :: FArg (Range, E.Type) -> CodeGen ()
scopeFunArg (FArg (Id name _) _ (_, t)) = do
    reg <- newReg
    let globalName = reg
    addSymbol name globalName
    let sz = getSize t
    addInstruction $ "    ; Function argument " ++ name
    addInstruction $ tab ++ globalName ++ " = alloca " ++ sz
    addInstruction $ tab ++ "store " ++ sz ++ " %" ++ name ++ ", " ++ sz ++ "* " ++ globalName

getArgName :: FArg (Range, E.Type) -> String
getArgName (FArg (Id name _) _ _) = "%" ++ name

generateFunLine :: FunLine (Range, E.Type) -> CodeGen ()
generateFunLine (FunLineVarDecl varDecl _) = generateVarDecl varDecl
generateFunLine (FunLineStmt stmt _)       = generateStmt stmt

generateVarDecl :: VarDecl (Range, E.Type) -> CodeGen ()
generateVarDecl (VarDeclType _ name exp i) = generateVarDecl (VarDeclVar name exp i)
generateVarDecl (VarDeclVar (Id name _) exp _) = do
    reg <- newReg
    let globalName = reg
    addSymbol name globalName
    let sz = getSize (getType exp)
    addInstruction $ "    ; Variable declaration " ++ name
    addInstruction $ tab ++ globalName ++ " = alloca " ++ sz
    reg' <- generateFExp exp
    addInstruction $ tab ++ "store " ++ sz ++ " " ++ reg' ++ ", " ++ sz ++ "* " ++ globalName

generateStmt :: Stmt (Range, E.Type) -> CodeGen ()
generateStmt (If cond trueBlock Nothing _) = do
    condReg <- generateFExp cond
    labelTrue <- newLabel
    labelEnd <- newLabel
    let sz = getSize (getType cond)
    addInstruction $ tab ++ "br " ++ sz ++ " " ++ condReg ++ ", label %" ++ labelTrue ++ "_TRUE, label %" ++ labelEnd ++ "_END"
    addInstruction $ labelTrue ++ "_TRUE:"
    mapM_ generateFunLine trueBlock
    addInstruction $ tab ++ "br label %" ++ labelEnd ++ "_END"
    addInstruction $ labelEnd ++ "_END:"
generateStmt (If cond trueBlock (Just falseBlock) _) = do
    condReg <- generateFExp cond
    labelTrue <- newLabel
    labelFalse <- newLabel
    labelEnd <- newLabel
    let sz = getSize (getType cond)
    addInstruction $ tab ++ "br " ++ sz ++ " " ++ condReg ++ ", label %" ++ labelTrue ++ "_TRUE, label %" ++ labelFalse ++ "_FALSE"
    addInstruction $ labelTrue ++ "_TRUE:"
    mapM_ generateFunLine trueBlock
    addInstruction $ tab ++ "br label %" ++ labelEnd ++ "_END"
    addInstruction $ labelFalse ++ "_FALSE:"
    mapM_ generateFunLine falseBlock
    addInstruction $ tab ++ "br label %" ++ labelEnd ++ "_END"
    addInstruction $ labelEnd ++ "_END:"
generateStmt (While cond block _) = do
    labelCond <- newLabel
    labelBody <- newLabel
    labelEnd <- newLabel
    addInstruction $ tab ++ "br label %" ++ labelCond ++ "_COND"
    addInstruction $ labelCond ++ "_COND:"
    condReg <- generateFExp cond
    let sz = getSize (getType cond)
    addInstruction $ tab ++ "br " ++ sz ++ " " ++ condReg ++ ", label %" ++ labelBody ++ "_WHILE, label %" ++ labelEnd ++ "_END"
    addInstruction $ labelBody ++ "_WHILE:"
    mapM_ generateFunLine block
    addInstruction $ tab ++ "br label %" ++ labelCond ++ "_COND"
    addInstruction $ labelEnd ++ "_END:"
generateStmt (Assign (Id name _) Nothing exp _) = do
    reg <- generateFExp exp
    let sz = getSize (getType exp)
    mGlobalName <- getSymbol name
    let globalName = fromJust mGlobalName
    addInstruction $ tab ++ "store " ++ sz ++ " " ++ reg ++ ", " ++ sz ++ "* " ++ globalName
generateStmt (Assign (Id name _) (Just (Hd _)) exp _) = do
    reg <- generateFExp exp
    regHead <- newReg
    mGlobalName <- getSymbol name
    let globalName = fromJust mGlobalName
    -- Load the list
    addInstruction $ tab ++ regHead ++ " = load %List*, %List** " ++ globalName
    -- Call the @get_head function to get the head pointer
    regHeadPtr <- newReg
    addInstruction $ tab ++ regHeadPtr ++ " = call i8* @get_head(%List* " ++ regHead ++ ")"
    let sz = getSize (getType exp)
    -- Store the value of exp into the head pointer
    addInstruction $ tab ++ "store " ++ sz ++ " " ++ reg ++ ", " ++ sz ++ "* " ++ regHeadPtr
generateStmt (Assign (Id name _) (Just (Tl _)) exp _) = do
    -- Generate code for the new tail value (exp)
    regNewTail <- generateFExp exp
    -- Load the list pointer
    regList <- newReg
    mGlobalName <- getSymbol name
    let globalName = fromJust mGlobalName
    addInstruction $ tab ++ regList ++ " = load %List*, %List** " ++ globalName
    -- Get the pointer to the tail field
    regTailPtr <- newReg
    addInstruction $ tab ++ regTailPtr ++ " = getelementptr %List, %List* " ++ regList ++ ", i32 0, i32 1"
    -- Store the new tail value into the tail field
    addInstruction $ tab ++ "store %List* " ++ regNewTail ++ ", %List** " ++ regTailPtr
generateStmt (StmtFunCall funCall _) = do
    _ <- generateFunCall funCall
    return ()
generateStmt (Return Nothing _) = addInstruction "    ret void"
generateStmt (Return (Just exp) _) = do
    reg <- generateFExp exp
    let sz = getSize (getType exp)
    addInstruction $ "    ret " ++ sz ++ " " ++ reg

generateFunCall :: FunCall (Range, E.Type) -> CodeGen String
generateFunCall (FunCall (Id name (_, funType)) args (_, t)) = do
    regs <- mapM generateFExp args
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
            addInstruction $ tab ++ funPtrReg ++ " = load " ++ funPtrType ++ ", " ++ funPtrType ++ "* " ++ globalName
            if t == TVoid then do
                addInstruction $ "    call " ++ retTypeStr ++ " " ++ funPtrReg ++ "(" ++ argStr ++ ")"
                return $ error "Cannot use return value of void function"
            else do
                reg <- newReg
                addInstruction $ tab ++ reg ++ " = call " ++ retTypeStr ++ " " ++ funPtrReg ++ "(" ++ argStr ++ ")"
                return reg
        Nothing -> do
            -- Direct call to function name
            let name' = if name == "main" then name else name ++ "_" ++ getFunTypeStr funType
            mGlobalName' <- getSymbol name'
            let globalName' = case mGlobalName' of
                    Just g  -> g
                    Nothing -> error $ "Function " ++ name' ++ " not found in symbol table"
            if t == TVoid then do
                addInstruction $ "    call " ++ retTypeStr ++ " " ++ globalName' ++ "(" ++ argStr ++ ")"
                return $ error "Cannot use return value of void function"
            else do
                reg <- newReg
                addInstruction $ tab ++ reg ++ " = call " ++ retTypeStr ++ " " ++ globalName' ++ "(" ++ argStr ++ ")"
                return reg
generateFunCall (FunCallExp exp args (_, t)) = do
    regExp <- generateFExp exp
    regs <- mapM generateFExp args
    let argTypesStr = map (getSize . getType) args
    let argTup = zip argTypesStr regs
    let argStr = intercalate ", " (map (\(t', r) -> t' ++ " " ++ r) argTup)
    let retTypeStr = getSize t
    if t == TVoid then do
        addInstruction $ "    call " ++ retTypeStr ++ " " ++ regExp ++ "(" ++ argStr ++ ")"
        return $ error "Cannot use return value of void function"
    else do
        reg <- newReg
        addInstruction $ tab ++ reg ++ " = call " ++ retTypeStr ++ " " ++ regExp ++ "(" ++ argStr ++ ")"
        return reg

generateFExp :: FExp (Range, E.Type) -> CodeGen String
generateFExp (FExp exp Nothing _) = generateExp exp
generateFExp (FExp exp (Just (Hd _)) (_, t)) = do
    reg <- generateExp exp
    regHead <- newReg
    addInstruction $ tab ++ regHead ++ " = call i8* @get_head(%List* " ++ reg ++ ")"
    -- Cast the head pointer to the correct type (from generic to specific)
    let sz = getSize t
    regHeadCast <- newReg
    addInstruction $ tab ++ regHeadCast ++ " = bitcast i8* " ++ regHead ++ " to " ++ sz ++ "*"
    -- Load the value from the head pointer
    regHeadVal <- newReg
    addInstruction $ tab ++ regHeadVal ++ " = load " ++ sz ++ ", " ++ sz ++ "* " ++ regHeadCast
    return regHeadVal
generateFExp (FExp exp (Just (Tl _)) _) = do
    reg <- generateExp exp
    regTail <- newReg
    addInstruction $ tab ++ regTail ++ " = call %List* @get_tail(%List* " ++ reg ++ ")"
    return regTail

generateExp :: Exp (Range, E.Type) -> CodeGen String
generateExp (ExpId (Id name _) (_, t)) = do
    reg <- newReg
    let sz = getSize t
    mGlobalName <- getSymbol name
    case mGlobalName of
        Just globalName -> do
            -- Local variable or function pointer variable: load the value
            addInstruction $ tab ++ reg ++ " = load " ++ sz ++ ", " ++ sz ++ "* " ++ globalName
            return reg
        Nothing -> do
            -- Global function: assign the function pointer to the register
            let funPtr = "@_" ++ name ++ "_" ++ getFunTypeStr t
            addInstruction $ tab ++ reg ++ " = bitcast " ++ sz ++ " " ++ funPtr ++ " to " ++ sz
            return reg
generateExp (Add exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    addInstruction $ tab ++ reg ++ " = add i64 " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Sub exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    addInstruction $ tab ++ reg ++ " = sub i64 " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Mul exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    addInstruction $ tab ++ reg ++ " = mul i64 " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Div exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    addInstruction $ tab ++ reg ++ " = sdiv i64 " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Mod exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    addInstruction $ tab ++ reg ++ " = srem i64 " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Eq exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInstruction $ tab ++ reg ++ " = icmp eq " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Lt exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInstruction $ tab ++ reg ++ " = icmp slt " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Gt exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInstruction $ tab ++ reg ++ " = icmp sgt " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Le exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInstruction $ tab ++ reg ++ " = icmp sle " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Ge exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInstruction $ tab ++ reg ++ " = icmp sge " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Neq exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInstruction $ tab ++ reg ++ " = icmp ne " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (And exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInstruction $ tab ++ reg ++ " = and " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Or exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    reg  <- newReg
    let sz = getSize (getType exp1)
    addInstruction $ tab ++ reg ++ " = or " ++ sz ++ " " ++ reg1 ++ ", " ++ reg2
    return reg
generateExp (Cons exp1 exp2 _) = do
    reg1 <- generateFExp exp1
    reg2 <- generateFExp exp2
    -- Allocate memory on the heap for the head value
    regHeadAlloc <- newReg
    let headSize = getBits (getType exp1)
    let headType = getSize (getType exp1) -- Get the type of exp1 (e.g., i64, i8, etc.)
    addInstruction $ tab ++ regHeadAlloc ++ " = call i8* @malloc(i64 " ++ headSize ++ ")"
    -- Cast the allocated space pointer to the correct type (from generic to specific)
    regHead <- newReg
    addInstruction $ tab ++ regHead ++ " = bitcast i8* " ++ regHeadAlloc ++ " to " ++ headType ++ "*"
    -- Store the value of exp1 into the allocated space
    addInstruction $ tab ++ "store " ++ headType ++ " " ++ reg1 ++ ", " ++ headType ++ "* " ++ regHead
    -- Cast the head pointer back to i8* (generic pointer)
    regHeadPtr <- newReg
    addInstruction $ tab ++ regHeadPtr ++ " = bitcast " ++ headType ++ "* " ++ regHead ++ " to i8*"
    -- Call the @create_list function to create a new list node
    regList <- newReg
    addInstruction $ tab ++ regList ++ " = call %List* @create_list(i8* " ++ regHeadPtr ++ ", %List* " ++ reg2 ++ ")"
    -- Return the register containing the new list
    return regList
generateExp (Not exp _) = do
    reg <- generateFExp exp
    reg' <- newReg
    let sz = getSize (getType exp)
    addInstruction $ tab ++ reg' ++ " = xor " ++ sz ++ " " ++ reg ++ ", -1"
    return reg'
generateExp (Neg exp _) = do
    reg <- generateFExp exp
    reg' <- newReg
    let sz = getSize (getType exp)
    addInstruction $ tab ++ reg' ++ " = sub " ++ sz ++ " 0, " ++ reg
    return reg'
generateExp (Pos _ _) = error "Pos operation should be handled in the type checker"
generateExp (IntLit value _) = do
    reg <- newReg
    addInstruction $ tab ++ reg ++ " = add i64 0, " ++ show value
    return reg
generateExp (CharLit value _) = do
    reg <- newReg
    addInstruction $ tab ++ reg ++ " = add i8 0, " ++ show (ord value)
    return reg
generateExp (BoolLit value _) = do
    reg <- newReg
    addInstruction $ tab ++ reg ++ " = add i1 0, " ++ show (if value then 1 :: Int else 0)
    return reg
generateExp (Parenthesis exp _) = generateFExp exp
generateExp (ExpFunCall funCall _) = generateFunCall funCall
generateExp (EmptyList _) = do
    reg <- newReg
    addInstruction $ tab ++ reg ++ " = call %List* @create_empty_list()"
    return reg
