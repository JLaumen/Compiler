{-# LANGUAGE LambdaCase #-}
module TypeChecker (typeCheck,getType) where
import           Control.Monad
import           Control.Monad.State

import qualified Data.Graph               as G
import qualified Data.Map                 as M
import           Data.Maybe
import           Data.Set                 (Set)

import           Datastructures.AST       as A
import           Datastructures.CompilerM
import           Datastructures.Datatypes

import           Prelude                  hiding (exp)

import           TypeChecker.Substitution
import           TypeChecker.Type         as E
import           TypeChecker.TypeCheckM   as E
import           TypeChecker.Unification

typeCheck :: SPL Range -> TypeCheckM (SPL (Range, E.Type), [Substitution], M.Map String (Set E.Type))
typeCheck (SPL decls) = do
    defaultEnvironment
    getGlobalSignatures decls
    -- Build a dependency graph and sort declarations based on topological sort of SCCs
    let sortedDecls = sortDeclsByDependency decls
    typedCheckSCC <- mapM typeCheckSCC sortedDecls
    let (nDecls', nSubs) = unzip typedCheckSCC
    let decls' = concat nDecls'
    let subs = concat nSubs
    env <- get
    return (substitute subs (SPL decls'), subs, used env)

-- | Sort declarations based on their dependencies.
sortDeclsByDependency :: [Decl a] -> [[Decl a]]
sortDeclsByDependency decls = do
    let declMap = M.fromList [(getDeclName decl, decl) | decl <- decls]
    let edges = [ (decl, getDeclName decl, filter (`M.member` declMap) (getCalls decl)) | decl <- decls ]
    flattenSCCs (G.stronglyConnComp edges)

-- | Flatten SCCs into a list of declarations in topological order.
flattenSCCs :: [G.SCC (Decl a)] -> [[Decl a]]
flattenSCCs = map flattenSCC

-- | Flatten a single SCC.
flattenSCC :: G.SCC (Decl a) -> [Decl a]
flattenSCC (G.AcyclicSCC v) = [v]
flattenSCC (G.CyclicSCC vs) = vs

-- | Get the name of a declaration.
getDeclName :: Decl a -> String
getDeclName (DeclVarDecl (VarDeclVar (Id name _) _ _) _)    = name
getDeclName (DeclVarDecl (VarDeclType _ (Id name _) _ _) _) = name
getDeclName (DeclFunDecl (FunDecl (Id name _) _ _ _ _) _)   = name

-- | Get all function calls within a declaration.
getCalls :: Decl a -> [String]
getCalls (DeclVarDecl varDecl _)                    = getCallsFromVarDecl varDecl
getCalls (DeclFunDecl (FunDecl _ _ _ funLines _) _) = concatMap getCallsFromFunLine funLines

-- | Get all function calls within a variable declaration.
getCallsFromVarDecl :: VarDecl a -> [String]
getCallsFromVarDecl (VarDeclVar _ exp _)    = getCallsFromFExp exp
getCallsFromVarDecl (VarDeclType _ _ exp _) = getCallsFromFExp exp

-- | Get all function calls within a function line.
getCallsFromFunLine :: FunLine a -> [String]
getCallsFromFunLine (FunLineVarDecl varDecl _) = getCallsFromVarDecl varDecl
getCallsFromFunLine (FunLineStmt stmt _)       = getCallsFromStmt stmt

-- | Get all function calls within a statement.
getCallsFromStmt :: Stmt a -> [String]
getCallsFromStmt (If cond funLines mElseLines _) =
    getCallsFromFExp cond ++ concatMap getCallsFromFunLine funLines ++
    maybe [] (concatMap getCallsFromFunLine) mElseLines
getCallsFromStmt (While cond funLines _) =
    getCallsFromFExp cond ++ concatMap getCallsFromFunLine funLines
getCallsFromStmt (Assign _ _ exp _) = getCallsFromFExp exp
getCallsFromStmt (StmtFunCall funCall _) = getFunCallName funCall ++ concatMap getCallsFromFExp (getFunCallArgs funCall)
getCallsFromStmt (Return mExp _) = maybe [] getCallsFromFExp mExp

-- | Get the name of a function call.
getFunCallName :: FunCall a -> [String]
getFunCallName (FunCall (Id name _) _ _) = [name]
getFunCallName (FunCallExp {})           = []

-- | Get the arguments of a function call.
getFunCallArgs :: FunCall a -> [FExp a]
getFunCallArgs (FunCall _ args _)    = args
getFunCallArgs (FunCallExp _ args _) = args

-- | Get all function calls within a function expression.
getCallsFromFExp :: FExp a -> [String]
getCallsFromFExp (FExp exp Nothing _)  = getCallsFromExp exp
getCallsFromFExp (FExp exp (Just _) _) = getCallsFromExp exp

-- | Get all function calls within an expression.
getCallsFromExp :: Exp a -> [String]
getCallsFromExp (ExpId (Id name _) _) = [name]
getCallsFromExp (Add exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Sub exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Mul exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Div exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Mod exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Eq exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Lt exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Gt exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Le exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Ge exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Neq exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (And exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Or exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Cons exp1 exp2 _) = getCallsFromFExp exp1 ++ getCallsFromFExp exp2
getCallsFromExp (Not exp _) = getCallsFromFExp exp
getCallsFromExp (Neg exp _) = getCallsFromFExp exp
getCallsFromExp (Pos exp _) = getCallsFromFExp exp
getCallsFromExp (IntLit _ _) = []
getCallsFromExp (CharLit _ _) = []
getCallsFromExp (BoolLit _ _) = []
getCallsFromExp (Parenthesis exp _) = getCallsFromFExp exp
getCallsFromExp (ExpFunCall funCall _) = getFunCallName funCall ++ concatMap getCallsFromFExp (getFunCallArgs funCall)
getCallsFromExp (EmptyList _) = []

getGlobalSignatures :: [Decl Range] -> TypeCheckM ()
getGlobalSignatures [] = return ()
getGlobalSignatures (decl:decls) = case decl of
    -- If the declaration is a variable declaration, we extract the type
    DeclVarDecl (VarDeclVar (Id name range) _ _) _ -> do
        existsVar <- existsIdentifier name
        if existsVar then do
            lift $ warn (range, "Variable \"" ++ name ++ "\" already defined", Typing, Error, Nothing)
            getGlobalSignatures decls
        else do
            newInt <- newTypeVar
            let varType = TUndetermined newInt
            addIdentifier name varType
            getGlobalSignatures decls
    DeclVarDecl (VarDeclType t (Id name range) _ _) _ -> do
        existsVar <- existsIdentifier name
        if existsVar then do
            lift $ warn (range, "Variable \"" ++ name ++ "\" already defined", Typing, Error, Nothing)
            getGlobalSignatures decls
        else do
            let varType = typeToType t
            addIdentifier name varType
            getGlobalSignatures decls
    -- If the declaration is a function declaration, we extract the function signature.
    DeclFunDecl funDecl@(FunDecl (Id name range) _ _ _ _ ) _ -> do
        -- Check if the function is already defined.
        existsFun <- existsIdentifier name
        if existsFun then do
            lift $ warn (range, "Duplicate definition for function \"" ++ name ++ "\"", Typing, Error, Nothing)
            getGlobalSignatures decls
        else do
            -- Get the actual function signature
            funType <- extractFunType funDecl
            addIdentifier name funType
            getGlobalSignatures decls

extractFunType :: FunDecl Range -> TypeCheckM E.Type
extractFunType (FunDecl _ fArgs mRetType _ _) =
    case mRetType of
        Just (RetTypeType retType _) -> do
            argTypes <- extractArgTypes fArgs
            return $ TFunction argTypes (typeToType retType)
        Just (Void _) -> do
            argTypes <- extractArgTypes fArgs
            return $ TFunction argTypes TVoid
        Nothing -> do
            newInt <- newTypeVar
            argTypes <- extractArgTypes fArgs
            return $ TFunction argTypes (TUndetermined newInt)

extractArgTypes :: [FArg Range] -> TypeCheckM [E.Type]
extractArgTypes [] = return []
extractArgTypes ((FArg _ mT _):fArgs) = do
    t' <- case mT of
        Just t  -> return $ typeToType t
        Nothing -> TUndetermined <$> newTypeVar
    ts <- extractArgTypes fArgs
    return $ t':ts

typeCheckSCC :: [Decl Range] -> TypeCheckM ([Decl (Range, E.Type)], [Substitution])
typeCheckSCC decls = do
    (decls', subs) <- typeCheckDecls decls
    -- Call substitute undetermined on the types of function declarations.
    let (types, ranges) = unzip $ map getTypeList decls'
    undSubs <- substituteUndetermined (concat types) (concat ranges)
    env <- get
    put $ substitute undSubs env
    let subs' = subs ++ undSubs
    return (substitute undSubs decls', subs')

getTypeList :: Decl (Range, E.Type) -> ([E.Type], [Range])
getTypeList (DeclVarDecl (VarDeclVar {}) _) = ([], [])
getTypeList (DeclVarDecl (VarDeclType {}) _) = ([], [])
getTypeList (DeclFunDecl (FunDecl (Id name (r, t)) _ _ _ _) _) = case t of
    TFunction argTypes retType -> (argTypes ++ [retType], replicate (length argTypes + 1) r)
    _                          -> error ("Function " ++ name ++ " is not a function type")

typeCheckDecls :: [Decl Range] -> TypeCheckM ([Decl (Range, E.Type)], [Substitution])
typeCheckDecls [] = return ([], [])
typeCheckDecls (decl:decls) = do
    (decl', subs1) <- typeCheckDecl decl
    (decls', subs2) <- typeCheckDecls decls
    let decl'' = substitute subs2 decl'
    return (decl'':decls', subs1 ++ subs2)

substituteUndetermined :: [E.Type] -> [Range] -> TypeCheckM [Substitution]
substituteUndetermined [] [] = return []
substituteUndetermined (t:ts) (r:rs) = case t of
    TUndetermined i    -> do
        subs <- substituteUndetermined ts rs
        return $ Substitution t (TTypeVar ("t" ++ show i) True):subs
    TList inner        -> substituteUndetermined (inner:ts) (r:rs)
    TFunction args ret -> substituteUndetermined (args ++ [ret] ++ ts) (replicate (length args + 1) r ++ rs)
    TTypeVar a False   -> do
        subs <- substituteUndetermined ts rs
        return $ Substitution t (TTypeVar a True):subs
    TTypeVar _ True -> lift $ throw (r, "Disallowed use of higher order function", Typing, Error, Just ("It has type \"" ++ show t ++ "\""))
    _                  -> substituteUndetermined ts rs
substituteUndetermined _ _ = error "substituteUndetermined called with lists of different lengths"

typeCheckDecl :: Decl Range -> TypeCheckM (Decl (Range, E.Type), [Substitution])
typeCheckDecl (DeclVarDecl varDecl range) = do
    (varDecl', subs) <- typeCheckGlobalVarDecl varDecl
    return (DeclVarDecl varDecl' (range, TNothing), subs)
typeCheckDecl (DeclFunDecl funDecl range) = do
    (funDecl', subs) <- typeCheckFunDecl funDecl
    return (DeclFunDecl funDecl' (range, TNothing), subs)

typeCheckGlobalVarDecl :: VarDecl Range -> TypeCheckM (VarDecl (Range, E.Type), [Substitution])
-- TODO: Might need refactoring.
-- Case where the type is not specified.
typeCheckGlobalVarDecl (VarDeclVar (Id name idRange) exp range) = do
    let id' = Id name (idRange, TNothing)
    mLookupVariable <- lookupIdentifier name
    let t = fromJust mLookupVariable
    (exp', subs1) <- typeCheckFExp exp
    let t' = getType exp'
    subs2 <- unify (getRange exp') t' t
    let subs = subs1 ++ subs2
    existsVarParent <- existsIdentifierParent name
    when existsVarParent (lift $ warn (idRange, "Variable \"" ++ name ++ "\" shadows name from outer scope", Typing, Warning, Nothing))
    return (VarDeclVar id' exp' (range, t), subs)
-- Case where the type is specified.
typeCheckGlobalVarDecl (VarDeclType t1 (Id name idRange) exp range) = do
    let id' = Id name (idRange, TNothing)
    t2 <- typeCheckType t1
    (exp', subs1) <- typeCheckFExp exp
    let t3 = getType exp'
    subs2 <- unify (getRange exp') t3 (getType t2)
    let subs = subs1 ++ subs2
    existsVarParent <- existsIdentifierParent name
    when existsVarParent (lift $ warn (idRange, "Variable \"" ++ name ++ "\" shadows name from outer scope", Typing, Warning, Nothing))
    return (substitute subs2 (VarDeclType t2 id' exp' (range, getType t2)), subs)

-- | Type check a function declaration.
-- The precondition is that the function is already in the environment.
typeCheckFunDecl :: FunDecl Range -> TypeCheckM (FunDecl (Range, E.Type), [Substitution])
-- This is the case where no return type is specified.
-- This does not mean that the function returns void, but that the return type is undetermined.
typeCheckFunDecl (FunDecl (Id name idRange) fArgs mRetType funLines funRange) = do
    -- Open a new scope for the environment.
    newScope
    -- Get the function type
    mFunType <- lookupIdentifier name
    let funType = fromJust mFunType
    (argTypes, retType) <- case funType of
        TFunction argTypes retType -> return (argTypes, retType)
        _                          -> error ("Function " ++ name ++ " is somehow not a function")
    -- Scope the function arguments.
    fArgs' <- typeCheckFArgs fArgs argTypes
    -- Type check the function body.
    (funLines', subs, returns) <- typeCheckFunLines funLines retType
    -- Type check the return type.
    mRetType' <- typeCheckMRetType mRetType
    -- Extract the parent environment.
    closeScope
    -- Substitute undetermined types for type variables.
    -- let argTypes' = substitute subs argTypes
    -- let retType' = substitute subs retType
    -- undSubs <- substituteUndetermined (retType' : argTypes') (idRange : map info fArgs)
    -- env <- get
    -- put $ substitute undSubs env
    -- let subs' = subs ++ undSubs
    -- Check if the function returns in all branches.
    if not returns then lift $ throw (idRange, "Function \"" ++ name ++ "\" does not always return", Typing, Error, Nothing)
    else return (substitute subs (FunDecl (Id name (idRange, TFunction argTypes retType)) fArgs' mRetType' funLines' (funRange, TNothing)), subs)

typeCheckFArgs :: [FArg Range] -> [E.Type] -> TypeCheckM [FArg (Range, E.Type)]
typeCheckFArgs [] [] = return []
typeCheckFArgs ((FArg (Id name idRange) _ fArgRange):fArgs) (t:ts) = do
    existsVar <- existsIdentifier name
    -- Check if the variable is already defined.
    if existsVar then lift $ throw (idRange, "Variable \"" ++ name ++ "\" already defined", Typing, Error, Nothing)
    else do
        addIdentifier name t
        fArgs' <- typeCheckFArgs fArgs ts
        existsVarParent <- existsIdentifierParent name
        when existsVarParent (lift $ warn (idRange, "Variable \"" ++ name ++ "\" shadows name from outer scope", Typing, Warning, Nothing))
        return (FArg (Id name (idRange, TNothing)) Nothing (fArgRange, t):fArgs')
typeCheckFArgs _ _ = error "typeCheckFArgs called with lists of different lengths"

typeCheckMRetType :: Maybe (RetType Range) -> TypeCheckM (Maybe (RetType (Range, E.Type)))
typeCheckMRetType Nothing = return Nothing
typeCheckMRetType (Just (RetTypeType t range)) = do
    t' <- typeCheckType t
    return (Just (RetTypeType t' (range, getType t')))
typeCheckMRetType (Just (Void range)) = return (Just (Void (range, TVoid)))

typeToType :: A.Type Range -> E.Type
typeToType (TypeBasicType (IntType _) _)  = TInt
typeToType (TypeBasicType (BoolType _) _) = TBool
typeToType (TypeBasicType (CharType _) _) = TChar
typeToType (TypeVar (Id name _) _)        = TTypeVar name False
typeToType (List innerType _)             = TList (typeToType innerType)
typeToType (TypeFun fArgs retType _)      = TFunction (map typeToType fArgs) (typeToType retType)

-- | Type check multiple function lines.
-- Also checks if the function returns the correct type in all branches.
typeCheckFunLines :: [FunLine Range] -> E.Type -> TypeCheckM ([FunLine (Range, E.Type)], [Substitution], Bool)
typeCheckFunLines [] _ = return ([], [], False)
typeCheckFunLines (funLine:funLines) retType = do
    (funLine', subs1, returns1) <- typeCheckFunLine funLine retType
    -- Update the return type with the new substitutions.
    let retType' = substitute subs1 retType
    (funLines', subs2, returns2) <- typeCheckFunLines funLines retType'
    let subs = subs1 ++ subs2
    -- Check for unreachable code.
    when (not (null funLines) && returns1) (lift $ warn (getRange (head funLines'), "Unreachable code", Typing, Warning, Nothing))
    return (substitute subs (funLine':funLines'), subs, returns1 || returns2)

typeCheckFunLine :: FunLine Range -> E.Type -> TypeCheckM (FunLine (Range, E.Type), [Substitution], Bool)
typeCheckFunLine (FunLineVarDecl varDecl range) _ = do
    (varDecl', subs) <- typeCheckVarDecl varDecl
    return (FunLineVarDecl varDecl' (range, TNothing), subs, False)
typeCheckFunLine (FunLineStmt stmt range) retType = do
    (stmt', subs, returns) <- typeCheckStmt stmt retType
    return (FunLineStmt stmt' (range, TNothing), subs, returns)

-- | Type check a statement, where the type is the expected return type of the function.
-- If the statement returns (in all branches), then `True` is returned. Otherwise, `False` is returned.
typeCheckStmt :: Stmt Range -> E.Type -> TypeCheckM (Stmt (Range, E.Type), [Substitution], Bool)
-- TODO: Check for redundant if statements.
-- If statement without an else branch.
typeCheckStmt (If cond funLines Nothing ifRange) retType = do
    -- Open a new scope for the environment.
    newScope
    -- Type check the condition.
    (cond', subs1) <- typeCheckFExp cond
    -- Unify the condition with a boolean type.
    subs2 <- unify (getRange cond') (getType cond') TBool
    -- Update the return type with the new substitutions.
    let retType' = substitute (subs1 ++ subs2) retType
    -- Type check the `if` body.
    (funLines', subs3, _) <- typeCheckFunLines funLines retType'
    let subs = subs1 ++ subs2 ++ subs3
    closeScope
    return (substitute subs (If cond' funLines' Nothing (ifRange, TNothing)), subs, False)
-- If statement with an else branch,
typeCheckStmt (If cond funLines1 (Just funLines2) ifRange) retType = do
    -- Open a new scope for the environment.
    newScope
    -- Type check the condition.
    (cond', subs1) <- typeCheckFExp cond
    -- Unify the condition with a boolean type.
    subs2 <- unify (getRange cond') (getType cond') TBool
    -- Update the return type with the new substitutions.
    let retType' = substitute (subs1 ++ subs2) retType
    -- Type check the `if` body.
    (funLines1', subs3, returns1) <- typeCheckFunLines funLines1 retType'
    -- Update the return type with the new substitutions.
    let retType'' = substitute subs3 retType'
    -- Type check the `else` body.
    (funLines2', subs4, returns2) <- typeCheckFunLines funLines2 retType''
    let subs = subs1 ++ subs2 ++ subs3 ++ subs4
    closeScope
    return (substitute subs (If cond' funLines1' (Just funLines2') (ifRange, TNothing)), subs, returns1 && returns2)
-- TODO: Check for redundant while statements.
-- While statement.
typeCheckStmt (While cond funLines whileRange) retType = do
    -- Open a new scope for the environment.
    newScope
    -- Type check the condition.
    (cond', subs1) <- typeCheckFExp cond
    -- Unify the condition with a boolean type.
    subs2 <- unify (getRange cond') (getType cond') TBool
    -- Update the return type with the new substitutions.
    let retType' = substitute (subs1 ++ subs2) retType
    -- Type check the body of the while loop.
    (funLines', subs3, _) <- typeCheckFunLines funLines retType'
    let subs = subs1 ++ subs2 ++ subs3
    closeScope
    return (substitute subs (While cond' funLines' (whileRange, TNothing)), subs, False)
-- Assignment statement without a field.
typeCheckStmt (Assign (Id name idRange) Nothing fExp assignRange) _ = do
    mVarType <- lookupIdentifier name
    case mVarType of
        Nothing -> do
            suggestion <- closestMatch name
            lift $ throw (idRange, "Variable \"" ++ name ++ "\" not defined", Typing, Error, Just ("Did you mean \"" ++ suggestion ++ "\"?"))
        Just varType -> do
            -- Type check the expression.
            (fExp', subs1) <- typeCheckFExp fExp
            let varType' = substitute subs1 varType
            -- Unify the expression with the expected type of the variable.
            let eType = varType'
            subs2 <- unify (getRange fExp') (getType fExp') eType
            let subs = subs1 ++ subs2
            return (substitute subs (Assign (Id name (idRange, TNothing)) Nothing fExp' (assignRange, TNothing)), subs, False)
-- Assignment statement with a field
-- TODO: Might need refactoring.
typeCheckStmt (Assign (Id name idRange) (Just field) fExp assignRange) _ = do
    mVarType <- lookupIdentifier name
    case mVarType of
        Nothing -> do
            suggestion <- closestMatch name
            lift $ throw (idRange, "Variable \"" ++ name ++ "\" not defined", Typing, Error, Just ("Did you mean \"" ++ suggestion ++ "\"?"))
        Just varType -> do
            -- Type check the expression.
            (fExp', subs1) <- typeCheckFExp fExp
            let varType' = substitute subs1 varType
            -- Check if the variable is a list type.
            (eType, subs2) <- case (varType', field) of
                (TList innerType, Hd _) -> return (innerType, [])
                (TList _, Tl _) -> return (varType', [])
                (TUndetermined _, _) -> return (TList varType', [Substitution varType' (TList varType')])
                _ -> lift $ throw (idRange, "Expected list type, got \"" ++ show varType' ++ "\"", Typing, Error, Nothing)
            -- Update the expression
            let fExp'' = substitute subs2 fExp'
            -- Unify the expression with the expected type of the variable.
            subs3 <- unify (getRange fExp'') (getType fExp'') eType
            let subs = subs1 ++ subs2 ++ subs3
            let field' = case field of
                    Hd hdRange -> Hd (hdRange, TNothing)
                    Tl tlRange -> Tl (tlRange, TNothing)
            return (substitute subs (Assign (Id name (idRange, TNothing)) (Just field') fExp'' (assignRange, TNothing)), subs, False)
-- Function call.
typeCheckStmt (StmtFunCall funCall range) _ = do
    -- Type check the function call.
    (funCall', subs) <- typeCheckFunCall funCall
    -- Check for unused function return value.
    when (getType funCall' /= TVoid) (lift $ warn (range, "Unused function return value", Typing, Warning, Nothing))
    return (StmtFunCall funCall' (range, TNothing), subs, False)
typeCheckStmt (Return Nothing range) retType = do
    -- Unify the return type with the expected return type.
    subs <- unify range TVoid retType
    return (Return Nothing (range, TNothing), subs, True)
typeCheckStmt (Return (Just fExp) range) retType = do
    -- Type check the expression.
    (fExp', subs1) <- typeCheckFExp fExp
    -- Unify the expression with the expected return type.
    subs2 <- unify (getRange fExp') (getType fExp') retType
    let subs = subs1 ++ subs2
    return (Return (Just fExp') (range, TNothing), subs, True)

typeCheckVarDecl :: VarDecl Range -> TypeCheckM (VarDecl (Range, E.Type), [Substitution])
-- Case where the type is not specified.
typeCheckVarDecl (VarDeclVar (Id name idRange) exp range) = do
    existsVar <- existsIdentifier name
    if existsVar then
        lift $ throw (range, "Variable \"" ++ name ++ "\" already defined", Typing, Error, Nothing)
    else do
        let id' = Id name (idRange, TNothing)
        (exp', subs) <- typeCheckFExp exp
        let t = getType exp'
        -- The var declaration might give more information about the type of earlier undetermined types.
        existsVarParent <- existsIdentifierParent name
        when existsVarParent (lift $ warn (idRange, "Variable \"" ++ name ++ "\" shadows name from outer scope", Typing, Warning, Nothing))
        addIdentifier name t
        return (VarDeclVar id' exp' (range, t), subs)
-- Case where the type is specified.
typeCheckVarDecl (VarDeclType t (Id name idRange) exp range) = do
    existsVar <- existsIdentifier name
    if existsVar then
        lift $ throw (range, "Variable \"" ++ name ++ "\" already defined", Typing, Error, Nothing)
    else do
        (exp', subs1) <- typeCheckFExp exp
        let id' = Id name (idRange, TNothing)
        t' <- typeCheckType t
        -- `eType` is the expected type of the expression.
        let eType = getType t'
        subs2 <- unify (getRange exp') (getType exp') eType
        let subs = subs1 ++ subs2
        existsVarParent <- existsIdentifierParent name
        when existsVarParent (lift $ warn (idRange, "Variable \"" ++ name ++ "\" shadows name from outer scope", Typing, Warning, Nothing))
        addIdentifier name eType
        return (substitute subs2 (VarDeclType t' id' exp' (range, eType)), subs)

typeCheckType :: A.Type Range -> TypeCheckM (A.Type (Range, E.Type))
typeCheckType (TypeBasicType (IntType intRange) range) = return (TypeBasicType (IntType (intRange, TInt)) (range, TInt))
typeCheckType (TypeBasicType (BoolType boolRange) range) = return (TypeBasicType (BoolType (boolRange, TBool)) (range, TBool))
typeCheckType (TypeBasicType (CharType charRange) range) = return (TypeBasicType (CharType (charRange, TChar)) (range, TChar))
typeCheckType (TypeVar (Id name idRange) range) = return (TypeVar (Id name (idRange, TTypeVar name False)) (range, TTypeVar name False))
typeCheckType (List innerType range) = do
    innerType' <- typeCheckType innerType
    return (List innerType' (range, TList (getType innerType')))
typeCheckType (TypeFun fArgs retType range) = do
    fArgs' <- mapM typeCheckType fArgs
    retType' <- typeCheckType retType
    let fArgsTypes = map getType fArgs'
    let retTypeType = getType retType'
    return (TypeFun fArgs' retType' (range, TFunction fArgsTypes retTypeType))

typeCheckFExp :: FExp Range -> TypeCheckM (FExp (Range, E.Type), [Substitution])
-- If there is no field call, we can handle it like a normal expression.
typeCheckFExp (FExp exp Nothing _) = do
    (exp', subs) <- typeCheckExp exp
    return (FExp exp' Nothing (info exp'), subs)
-- If there is a field call, we need to handle it differently.
-- TODO: Might need some more refactoring.
typeCheckFExp (FExp exp (Just field) range) = do
    -- First, type check the expression itself.
    (exp', subs) <- typeCheckExp exp
    let (expRange, expType) = info exp'
    case (expType, field) of
        -- The type of the expression has to be a list type.
        (TList innerType, Hd hdRange) -> return (FExp exp' (Just (Hd (hdRange, TNothing))) (range, innerType), subs)
        (TList _, Tl tlRange) -> return (FExp exp' (Just (Tl (tlRange, TNothing))) (range, expType), subs)
        -- If the type was not determined yet, we can specify it further, and update the environment.
        -- We know automatically that the expression is an Id, but Haskell does not know that.
        (TUndetermined _, _) -> case exp' of
            ExpId (Id name (idRange, _)) _ -> do
                -- Generate a new undetermined type for the inner type of the list.
                newInt <- newTypeVar
                let specifiedInnerType = TUndetermined newInt
                -- We know that the original type must be a list type.
                let specifiedType = TList specifiedInnerType
                let specifiedExp = ExpId (Id name (idRange, specifiedType)) (expRange, specifiedType)
                let subs' = subs ++ [Substitution expType specifiedType]
                env <- get
                put (substitute subs' env)
                case field of
                    Hd hdRange -> return (FExp specifiedExp (Just (Hd (hdRange, TNothing))) (range, specifiedInnerType), subs')
                    Tl tlRange -> return (FExp specifiedExp (Just (Tl (tlRange, TNothing))) (range, specifiedType), subs')
            _ -> error "Received non-Id expression with undetermined type. This should not be possible"
        -- If the type was not a list type, we have an error.
        _ -> lift $ throw (expRange, "Expected list type, got \"" ++ show expType ++ "\"", Typing, Error, Nothing)

typeCheckExp :: Exp Range -> TypeCheckM (Exp (Range, E.Type), [Substitution])
-- TODO: Add more abstraction.
typeCheckExp (ExpId idn@(Id name _) range) = do
    id' <- typeCheckId idn
    addUse name (getType id') []
    return (ExpId id' (range, getType id'), [])
-- Addition
typeCheckExp (Add exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (IntLit (i1 + i2) (range, TInt), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Add exp1' exp2' (range, TInt)), subs1 ++ subs2)
-- Subtraction
typeCheckExp (Sub exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (IntLit (i1 - i2) (range, TInt), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Sub exp1' exp2' (range, TInt)), subs1 ++ subs2)
-- Multiplication
typeCheckExp (Mul exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (IntLit (i1 * i2) (range, TInt), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Mul exp1' exp2' (range, TInt)), subs1 ++ subs2)
-- Division
-- TODO: Add check for division by zero.
typeCheckExp (Div exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (IntLit (i1 `div` i2) (range, TInt), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Div exp1' exp2' (range, TInt)), subs1 ++ subs2)
-- Modulo
-- TODO: Add check for division by zero.
typeCheckExp (Mod exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (IntLit (i1 `mod` i2) (range, TInt), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Mod exp1' exp2' (range, TInt)), subs1 ++ subs2)
-- Equality
typeCheckExp (Eq exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 == i2) (range, TBool), [])
        (FExp (CharLit c1 _) Nothing _, FExp (CharLit c2 _) Nothing _) -> return (BoolLit (c1 == c2) (range, TBool), [])
        (FExp (BoolLit b1 _) Nothing _, FExp (BoolLit b2 _) Nothing _) -> return (BoolLit (b1 == b2) (range, TBool), [])
        _ -> do
            subs2 <- unify (getRange exp2') (getType exp2') (getType exp1')
            return (substitute subs2 (Eq exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Less than
typeCheckExp (Lt exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 < i2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Lt exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Greater than
typeCheckExp (Gt exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 > i2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Gt exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Less than or equal
typeCheckExp (Le exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 <= i2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Le exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Greater than or equal
typeCheckExp (Ge exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 >= i2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Ge exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Inequality
typeCheckExp (Neq exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 /= i2) (range, TBool), [])
        (FExp (CharLit c1 _) Nothing _, FExp (CharLit c2 _) Nothing _) -> return (BoolLit (c1 /= c2) (range, TBool), [])
        (FExp (BoolLit b1 _) Nothing _, FExp (BoolLit b2 _) Nothing _) -> return (BoolLit (b1 /= b2) (range, TBool), [])
        _ -> do
            subs2 <- unify (getRange exp2') (getType exp2') (getType exp1')
            return (substitute subs2 (Neq exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Conjunction
typeCheckExp (And exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (BoolLit b1 _) Nothing _, FExp (BoolLit b2 _) Nothing _) -> return (BoolLit (b1 && b2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TBool
            return (substitute subs2 (And exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Disjunction
typeCheckExp (Or exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    case (exp1', exp2') of
        (FExp (BoolLit b1 _) Nothing _, FExp (BoolLit b2 _) Nothing _) -> return (BoolLit (b1 || b2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TBool
            return (substitute subs2 (Or exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Cons
typeCheckExp (Cons exp1 exp2 range) = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2
    let (r, t1) = info exp1'
    let t2 = getType exp2'
    subs2 <- unify r (TList t1) t2
    return (substitute subs2 (Cons exp1' exp2' (range, t2)), subs1 ++ subs2)
-- Negation
typeCheckExp (Not exp range) = do
    (exp', subs1) <- typeCheckFExp exp
    case exp' of
        FExp (BoolLit b _) Nothing _ -> return (BoolLit (not b) (range, TBool), [])
        _ -> do
            let (r, t) = info exp'
            subs2 <- unify r t TBool
            return (substitute subs2 (Not exp' (range, TBool)), subs1 ++ subs2)
-- Inversion
typeCheckExp (Neg exp range) = do
    (exp', subs1) <- typeCheckFExp exp
    case exp' of
        FExp (IntLit i _) Nothing _ -> return (IntLit (-i) (range, TInt), [])
        _ -> do
            let (r, t) = info exp'
            subs2 <- unify r t TInt
            return (substitute subs2 (Neg exp' (range, TInt)), subs1 ++ subs2)
-- Identity
typeCheckExp (Pos exp range) = do
    (exp', subs1) <- typeCheckFExp exp
    case exp' of
        FExp (IntLit i _) Nothing _ -> return (IntLit i (range, TInt), [])
        _ -> do
            let (r, t) = info exp'
            subs2 <- unify r t TInt
            return (substitute subs2 (Pos exp' (range, TInt)), subs1 ++ subs2)
-- Literals
typeCheckExp (IntLit i range) = return (IntLit i (range, TInt), [])
typeCheckExp (CharLit c range) = return (CharLit c (range, TChar), [])
typeCheckExp (BoolLit b range) = return (BoolLit b (range, TBool), [])
-- Parentheses
typeCheckExp (Parenthesis exp range) = do
    (exp', subs) <- typeCheckFExp exp
    return (Parenthesis exp' (range, getType exp'), subs)
-- Function call
typeCheckExp (ExpFunCall funCall range) = do
    (funCall', subs) <- typeCheckFunCall funCall
    return (ExpFunCall funCall' (range, getType funCall'), subs)
-- Empty list
typeCheckExp (EmptyList range) = do
    newInt <- newTypeVar
    return (EmptyList (range, TList (TUndetermined newInt)), [])

typeCheck2FExp :: FExp Range -> FExp Range -> TypeCheckM (FExp (Range, E.Type), FExp (Range, E.Type), [Substitution])
typeCheck2FExp exp1 exp2 = do
    (exp1', subs1) <- typeCheckFExp exp1
    (exp2', subs2) <- typeCheckFExp exp2
    let exp1'' = substitute subs2 exp1'
    return (exp1'', exp2', subs1 ++ subs2)

-- | Unify two expressions with a given third type.
unifyWithThird :: FExp (Range, E.Type) -> FExp (Range, E.Type) -> E.Type -> TypeCheckM [Substitution]
unifyWithThird exp1 exp2 t = do
    let (r1, t1) = info exp1
    let (r2, t2) = info exp2
    subs1 <- unify r1 t1 t
    subs2 <- unify r2 t2 t
    return $ subs1 ++ subs2

-- | Type check a function call.
typeCheckFunCall :: FunCall Range -> TypeCheckM (FunCall (Range, E.Type), [Substitution])
typeCheckFunCall (FunCall (Id name idRange) fExps funRange) = do
    idType <- lookupIdentifier  name
    -- Check if the function is defined.
    case idType of
        Nothing -> do
            suggestion <- closestMatch name
            lift $ throw (funRange, "Function \"" ++ name ++ "\" not in scope", Typing, Error, Just ("Did you mean \"" ++ suggestion ++ "\"?"))
        Just funType -> do
            -- Type check the arguments of the function.
            (fExps', subs1) <- typeCheckFExps fExps
            -- Update the function type with the new substitutions.
            let funType' = substitute subs1 funType
            -- Get the return type.
            case funType' of
                TFunction _ retType -> do
                    -- Unify the function call with the function type.
                    newInt <- newTypeVar
                    let retType' = TUndetermined newInt
                    subs2 <- unifyF funRange (TFunction (map getType fExps') retType') funType'
                    -- Remove substitutions of type variables from `subs2`.
                    let subs2' = filter (\case Substitution (TTypeVar _ _) _ -> False; _ -> True) subs2
                    -- Extract subsitutions of type variables from `subs2`.
                    let subs2'' = filter (\case Substitution (TTypeVar _ _) _ -> True; _ -> False) subs2
                    env <- get
                    put $ substitute subs2' env
                    addUse name (substitute subs2 funType') subs2''
                    return (substitute subs2 (FunCall (Id name (idRange, funType')) fExps' (funRange, retType)), subs1 ++ subs2')
                TUndetermined _ -> do
                    -- If the function type is undetermined, we can assume that it is a function type.
                    newInt <- newTypeVar
                    let retType = TUndetermined newInt
                    let funType'' = TFunction (map getType fExps') retType
                    -- Unify the function call with the function type.
                    subs2 <- unifyF funRange funType'' funType'
                    -- Remove substitutions of type variables from `subs2`.
                    let subs2' = filter (\case Substitution (TTypeVar _ _) _ -> False; _ -> True) subs2
                    -- Extract subsitutions of type variables from `subs2`.
                    let subs2'' = filter (\case Substitution (TTypeVar _ _) _ -> True; _ -> False) subs2
                    env <- get
                    put $ substitute subs2' env
                    addUse name (substitute subs2 funType') subs2''
                    return (substitute subs2 (FunCall (Id name (idRange, funType')) fExps' (funRange, retType)), subs1 ++ subs2')
                _ -> lift $ throw (funRange, "Identifier \"" ++ name ++ "\" is not a function", Typing, Error, Just ("It has type \"" ++ show funType' ++ "\""))
typeCheckFunCall (FunCallExp fExp fExps funRange) = do
    (fExp', subs1) <- typeCheckFExp fExp
    (fExps', subs2) <- typeCheckFExps fExps
    let fExp'' = substitute subs2 fExp'
    let expType = getType fExp''
    case expType of
        TFunction _ _ -> do
            -- Unify the function call with the function type.
            newInt <- newTypeVar
            let retType' = TUndetermined newInt
            subs3 <- unifyF funRange (TFunction (map getType fExps') retType') expType
            -- Remove substitutions of type variables from `subs3`.
            let subs3' = filter (\case Substitution (TTypeVar _ _) _ -> False; _ -> True) subs3
            env <- get
            put $ substitute subs3' env
            return (substitute subs3 (FunCallExp fExp'' fExps' (funRange, retType')), subs1 ++ subs2 ++ subs3')
        TUndetermined _ -> do
            -- If the function type is undetermined, we can assume that it is a function type.
            newInt <- newTypeVar
            let retType = TUndetermined newInt
            let funType = TFunction (map getType fExps') retType
            -- Unify the function call with the function type.
            subs3 <- unifyF funRange funType expType
            -- Remove substitutions of type variables from `subs3`.
            let subs3' = filter (\case Substitution (TTypeVar _ _) _ -> False; _ -> True) subs3
            env <- get
            put $ substitute subs3' env
            return (substitute subs3 (FunCallExp fExp'' fExps' (funRange, retType)), subs1 ++ subs2 ++ subs3')
        _ -> lift $ throw (funRange, "Expression \"" ++ show fExp'' ++ "\" is not a function", Typing, Error, Just ("It has type \"" ++ show expType ++ "\""))

-- | Type check multiple function arguments.
typeCheckFExps :: [FExp Range] -> TypeCheckM ([FExp (Range, E.Type)], [Substitution])
typeCheckFExps [] = return ([], [])
typeCheckFExps (fExp:fExps) = do
    (fExp', subs1) <- typeCheckFExp fExp
    (fExps', subs2) <- typeCheckFExps fExps
    let fExp'' = substitute subs2 fExp'
    return (fExp'':fExps', subs1 ++ subs2)

-- | Type check an identifier, in the context of an expression.
typeCheckId :: Id Range -> TypeCheckM (Id (Range, E.Type))
typeCheckId (Id name range) = do
    varType <- lookupIdentifier name
    case varType of
        Just t  -> return $ Id name (range, t)
        Nothing -> do
            suggestion <- closestMatch name
            lift $ throw (range, "Variable \"" ++ name ++ "\" not in scope", Typing, Error, Just ("Did you mean \"" ++ suggestion ++ "\"?"))

-- | Get the range of an AST node.
getRange :: Foldable f => f (Range, a) -> Range
getRange = fst . info

-- | Get the type of an AST node.
getType :: Foldable f => f (a, E.Type) -> E.Type
getType = snd . info
