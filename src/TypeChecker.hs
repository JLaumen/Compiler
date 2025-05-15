{-# LANGUAGE LambdaCase #-}
module TypeChecker (typeCheck,getType) where
import           Control.Monad

import qualified Data.Graph                 as G
import qualified Data.Map                   as M
import           Data.Maybe

import           Datastructures.AST         as A
import           Datastructures.CompilerM
import           Datastructures.Datatypes
import           Datastructures.Environment as E

import           Prelude                    hiding (exp)

import           TypeChecker.Substitution
import           TypeChecker.Unification

typeCheck :: SPL Range -> CompilerM (SPL (Range, E.Type), Environment, [Substitution])
typeCheck (SPL decls) = do
    let env = defaultEnvironment
    env' <- getGlobalSignatures decls env
    -- Build a dependency graph and sort declarations based on topological sort of SCCs
    let sortedDecls = sortDeclsByDependency decls
    (decls', env'', subs) <- typeCheckDecls sortedDecls env'

    return (substitute subs (SPL decls'), env'', subs)

-- | Sort declarations based on their dependencies.
sortDeclsByDependency :: [Decl a] -> [Decl a]
sortDeclsByDependency decls =
    let declMap = M.fromList [(getDeclName decl, decl) | decl <- decls]

        -- Get dependencies for each declaration
        dependencies = M.fromList [(getDeclName decl, filter (`M.member` declMap) $ getCalls decl) | decl <- decls]

        -- Create edges for the graph
        edges = [(decl, getDeclName decl, M.findWithDefault [] (getDeclName decl) dependencies) | decl <- decls]

        -- Find strongly connected components
        sccs = G.stronglyConnComp edges

        -- Flatten SCCs into a list of declarations
        sortedDecls = flattenSCCs sccs
    in  sortedDecls

-- | Flatten SCCs into a list of declarations in topological order.
flattenSCCs :: [G.SCC (Decl a)] -> [Decl a]
flattenSCCs = concatMap flattenSCC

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
getCallsFromStmt (StmtFunCall funCall _) = getFunCallName funCall : concatMap getCallsFromFExp (getFunCallArgs funCall)
getCallsFromStmt (Return mExp _) = maybe [] getCallsFromFExp mExp

-- | Get the name of a function call.
getFunCallName :: FunCall a -> String
getFunCallName (FunCall (Id name _) _ _) = name

-- | Get the arguments of a function call.
getFunCallArgs :: FunCall a -> [FExp a]
getFunCallArgs (FunCall _ args _) = args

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
getCallsFromExp (ExpFunCall funCall _) = getFunCallName funCall : concatMap getCallsFromFExp (getFunCallArgs funCall)
getCallsFromExp (EmptyList _) = []

getGlobalSignatures :: [Decl Range] -> Environment -> CompilerM Environment
getGlobalSignatures [] env = return env
getGlobalSignatures (decl:decls) env = case decl of
    -- If the declaration is a variable declaration, we extract the type
    DeclVarDecl (VarDeclVar (Id name range) _ _) _ ->
        if existsVar env name then addErrors (getGlobalSignatures decls env) [(range, "Variable \"" ++ name ++ "\" already defined", Typing, Error, Nothing)]
        else do
            let varType = TUndetermined (newInt env)
            let env' = addVariable env name varType
            getGlobalSignatures decls env'
    DeclVarDecl (VarDeclType t (Id name range) _ _) _ ->
        if existsVar env name then addErrors (getGlobalSignatures decls env) [(range, "Variable \"" ++ name ++ "\" already defined", Typing, Error, Nothing)]
        else do
            let varType = typeToType t
            let env' = addVariable env name varType
            getGlobalSignatures decls env'
    -- If the declaration is a function declaration, we extract the function signature.
    DeclFunDecl funDecl@(FunDecl (Id name range) _ _ _ _ ) _ ->
        -- Check if the function is already defined.
        if existsFun env name then addErrors (getGlobalSignatures decls env) [(range, "Duplicate definition for function \"" ++ name ++ "\"", Typing, Error, Nothing)]
        else do
            -- Get the actual function signature
            let funType = extractFunType funDecl env
            let env' = addFunction env name funType
            getGlobalSignatures decls env'

extractFunType :: FunDecl Range -> Environment -> E.Type
extractFunType (FunDecl _ fArgs mRetType _ _) env =
    case mRetType of
        Just (RetTypeType retType _) -> TFunction (extractArgTypes fArgs env 0) (typeToType retType)
        Just (Void _) -> TFunction (extractArgTypes fArgs env 0) TVoid
        Nothing -> TFunction (extractArgTypes fArgs env 1) (TUndetermined (newInt env))

extractArgTypes :: [FArg Range] -> Environment -> Int -> [E.Type]
extractArgTypes [] _ _ = []
extractArgTypes ((FArg _ mT _):fArgs) env i = do
    let t' = case mT of
            Just t  -> typeToType t
            Nothing -> TUndetermined (newInt env + i)
    t':extractArgTypes fArgs env (i + 1)

typeCheckDecls :: [Decl Range] -> Environment -> CompilerM ([Decl (Range, E.Type)], Environment, [Substitution])
typeCheckDecls [] env = return ([], env, [])
typeCheckDecls (decl:decls) env = do
    (decl', env', subs1) <- typeCheckDecl decl env
    (decls', env'', subs2) <- typeCheckDecls decls env'
    let decl'' = substitute subs2 decl'
    return (decl'':decls', env'', subs1 ++ subs2)

typeCheckDecl :: Decl Range -> Environment -> CompilerM (Decl (Range, E.Type), Environment, [Substitution])
typeCheckDecl (DeclVarDecl varDecl range) env = do
    (varDecl', env', subs) <- typeCheckGlobalVarDecl varDecl env
    return (DeclVarDecl varDecl' (range, TNothing), env', subs)
typeCheckDecl (DeclFunDecl funDecl range) env = do
    (funDecl', env', subs) <- typeCheckFunDecl funDecl env
    return (DeclFunDecl funDecl' (range, TNothing), env', subs)

typeCheckGlobalVarDecl :: VarDecl Range -> Environment -> CompilerM (VarDecl (Range, E.Type), Environment, [Substitution])
-- TODO: Might need refactoring.
-- Case where the type is not specified.
typeCheckGlobalVarDecl (VarDeclVar (Id name idRange) exp range) env = do
    let id' = Id name (idRange, TNothing)
    let t = fromJust (lookupVariable env name)
    (exp', subs1) <- typeCheckFExp exp env
    let t' = getType exp'
    subs2 <- unify (getRange exp') t' t
    let subs = subs1 ++ subs2
    -- The var declaration might give more information about the type of earlier undetermined types,
    -- so we do substitute into the environment here, even though it is probably not necessary.
    let env' = substitute subs env
    let errs = ([(idRange, "Variable \"" ++ name ++ "\" shadows name from outer scope", Typing, Warning, Nothing) | existsVarParent env name])
    addErrors (return (VarDeclVar id' exp' (range, t), env', subs)) errs
-- Case where the type is specified.
typeCheckGlobalVarDecl (VarDeclType t1 (Id name idRange) exp range) env = do
    let id' = Id name (idRange, TNothing)
    t2 <- typeCheckType t1
    (exp', subs1) <- typeCheckFExp exp env
    let t3 = getType exp'
    subs2 <- unify (getRange exp') t3 (getType t2)
    -- The var declaration might give more information about the type of earlier undetermined types,
    -- so we do substitute into the environment here, even though it is probably not necessary.
    let subs = subs1 ++ subs2
    let env' = substitute subs env
    let errs = ([(idRange, "Variable \"" ++ name ++ "\" shadows name from outer scope", Typing, Warning, Nothing) | existsVarParent env name])
    addErrors (return (substitute subs2 (VarDeclType t2 id' exp' (range, getType t2)), env', subs)) errs

-- | Type check a function declaration.
-- The precondition is that the function is already in the environment.
typeCheckFunDecl :: FunDecl Range -> Environment -> CompilerM (FunDecl (Range, E.Type), Environment, [Substitution])
-- This is the case where no return type is specified.
-- This does not mean that the function returns void, but that the return type is undetermined.
typeCheckFunDecl (FunDecl (Id name idRange) fArgs mRetType funLines funRange) env = do
    -- Open a new scope for the environment.
    let scopeEnv1 = newScope env
    -- Get the function type
    let funType = fromJust (lookupFunction env name)
    (argTypes, retType) <- case funType of
        TFunction argTypes retType -> return (argTypes, retType)
        _                          -> error ("Function " ++ name ++ " is somehow not a function")
    -- Scope the function arguments.
    (fArgs', scopeEnv2) <- typeCheckFArgs fArgs argTypes scopeEnv1
    -- Type check the function body.
    (funLines', scopeEnv3, subs, returns) <- typeCheckFunLines funLines scopeEnv2 retType
    -- Type check the return type.
    mRetType' <- typeCheckMRetType mRetType
    -- Extract the parent environment.
    let env' = fromJust (parent scopeEnv3)
    -- Substitute undetermined types for type variables.
    let argTypes' = substitute subs argTypes
    let retType' = substitute subs retType
    let subs' = subs ++ substituteUndetermined (retType' : argTypes')
    let env'' = substitute subs' env'
    -- Check if the function returns in all branches.
    if not returns then CompilerM Nothing [(idRange, "Function \"" ++ name ++ "\" does not always return", Typing, Error, Nothing)]
    else return (substitute subs' (FunDecl (Id name (idRange, TFunction argTypes retType)) fArgs' mRetType' funLines' (funRange, TNothing)), env'', subs')

substituteUndetermined :: [E.Type] -> [Substitution]
substituteUndetermined [] = []
substituteUndetermined (t:ts) = case t of
    TUndetermined i    -> Substitution t (TTypeVar ("t" ++ show i)):substituteUndetermined ts
    TList inner        -> substituteUndetermined (inner:ts)
    TFunction args ret -> substituteUndetermined (args ++ [ret] ++ ts)
    _                  -> substituteUndetermined ts

typeCheckFArgs :: [FArg Range] -> [E.Type] -> Environment -> CompilerM ([FArg (Range, E.Type)], Environment)
typeCheckFArgs [] [] env = return ([], env)
typeCheckFArgs ((FArg (Id name idRange) _ fArgRange):fArgs) (t:ts) env =
    -- Check if the variable is already defined.
    if existsVar env name then CompilerM Nothing [(idRange, "Variable \"" ++ name ++ "\" already defined", Typing, Error, Nothing)]
    else do
        -- Add the variable to the environment.
        let env' = addVariable env name t
        (fArgs', env'') <- typeCheckFArgs fArgs ts env'
        let errs = ([(idRange, "Variable \"" ++ name ++ "\" shadows name from outer scope", Typing, Warning, Nothing) | existsVarParent env name])
        addErrors (return (FArg (Id name (idRange, TNothing)) Nothing (fArgRange, t):fArgs', env'')) errs
typeCheckFArgs _ _ _ = error "typeCheckFArgs called with lists of different lengths"

typeCheckMRetType :: Maybe (RetType Range) -> CompilerM (Maybe (RetType (Range, E.Type)))
typeCheckMRetType Nothing = return Nothing
typeCheckMRetType (Just (RetTypeType t range)) = do
    t' <- typeCheckType t
    return (Just (RetTypeType t' (range, getType t')))
typeCheckMRetType (Just (Void range)) = return (Just (Void (range, TVoid)))

typeToType :: A.Type Range -> E.Type
typeToType (TypeBasicType (IntType _) _)  = TInt
typeToType (TypeBasicType (BoolType _) _) = TBool
typeToType (TypeBasicType (CharType _) _) = TChar
typeToType (TypeVar (Id name _) _)        = TTypeVar name
typeToType (List innerType _)             = TList (typeToType innerType)

-- | Type check multiple function lines.
-- Also checks if the function returns the correct type in all branches.
typeCheckFunLines :: [FunLine Range] -> Environment -> E.Type -> CompilerM ([FunLine (Range, E.Type)], Environment, [Substitution], Bool)
typeCheckFunLines [] env _ = return ([], env, [], False)
typeCheckFunLines (funLine:funLines) env1 retType = do
    (funLine', env2, subs1, returns1) <- typeCheckFunLine funLine env1 retType
    -- Update the environment and return type with the new substitutions.
    let env3 = substitute subs1 env2
    let retType' = substitute subs1 retType
    (funLines', env4, subs2, returns2) <- typeCheckFunLines funLines env3 retType'
    let subs = subs1 ++ subs2
    -- Check for unreachable code.
    let errs = if null funLines then [] else ([(getRange (head funLines'), "Unreachable code", Typing, Warning, Nothing) | returns1])
    addErrors (return (substitute subs (funLine':funLines'), env4, subs, returns1 || returns2)) errs

typeCheckFunLine :: FunLine Range -> Environment -> E.Type -> CompilerM (FunLine (Range, E.Type), Environment, [Substitution], Bool)
typeCheckFunLine (FunLineVarDecl varDecl range) env _ = do
    (varDecl', env', subs) <- typeCheckVarDecl varDecl env
    return (FunLineVarDecl varDecl' (range, TNothing), env', subs, False)
typeCheckFunLine (FunLineStmt stmt range) env retType = do
    (stmt', env', subs, returns) <- typeCheckStmt stmt env retType
    return (FunLineStmt stmt' (range, TNothing), env', subs, returns)

-- | Type check a statement, where the type is the expected return type of the function.
-- If the statement returns (in all branches), then `True` is returned. Otherwise, `False` is returned.
typeCheckStmt :: Stmt Range -> Environment -> E.Type -> CompilerM (Stmt (Range, E.Type), Environment, [Substitution], Bool)
-- TODO: Check for redundant if statements.
-- If statement without an else branch.
typeCheckStmt (If cond funLines Nothing ifRange) env retType = do
    -- Open a new scope for the environment.
    let scopeEnv1 = newScope env
    -- Type check the condition.
    (cond', subs1) <- typeCheckFExp cond scopeEnv1
    -- Unify the condition with a boolean type.
    subs2 <- unify (getRange cond') (getType cond') TBool
    -- Update the environment and return type with the new substitutions.
    let scopeEnv2 = substitute (subs1 ++ subs2) scopeEnv1
    let retType' = substitute (subs1 ++ subs2) retType
    -- Type check the `if` body.
    (funLines', scopeEnv3, subs3, _) <- typeCheckFunLines funLines scopeEnv2 retType'
    -- Update the environment with the new substitutions.
    let env' = substitute subs3 (fromJust (parent scopeEnv3))
    let subs = subs1 ++ subs2 ++ subs3
    return (substitute subs (If cond' funLines' Nothing (ifRange, TNothing)), env', subs, False)
-- If statement with an else branch,
typeCheckStmt (If cond funLines1 (Just funLines2) ifRange) env retType = do
    -- Open a new scope for the environment.
    let scopeEnv1 = newScope env
    -- Type check the condition.
    (cond', subs1) <- typeCheckFExp cond scopeEnv1
    -- Unify the condition with a boolean type.
    subs2 <- unify (getRange cond') (getType cond') TBool
    -- Update the environment and return type with the new substitutions.
    let scopeEnv2 = substitute (subs1 ++ subs2) scopeEnv1
    let retType' = substitute (subs1 ++ subs2) retType
    -- Type check the `if` body.
    (funLines1', scopeEnv3, subs3, returns1) <- typeCheckFunLines funLines1 scopeEnv2 retType'
    -- Update the environment and return type with the new substitutions.
    let scopeEnv4 = substitute subs3 scopeEnv3
    let retType'' = substitute subs3 retType'
    -- Type check the `else` body.
    (funLines2', scopeEnv5, subs4, returns2) <- typeCheckFunLines funLines2 scopeEnv4 retType''
    -- Update the environment with the new substitutions.
    let env' = substitute subs4 (fromJust (parent scopeEnv5))
    let subs = subs1 ++ subs2 ++ subs3 ++ subs4
    return (substitute subs (If cond' funLines1' (Just funLines2') (ifRange, TNothing)), env', subs, returns1 && returns2)
-- TODO: Check for redundant while statements.
-- While statement.
typeCheckStmt (While cond funLines whileRange) env retType = do
    -- Open a new scope for the environment.
    let scopeEnv1 = newScope env
    -- Type check the condition.
    (cond', subs1) <- typeCheckFExp cond scopeEnv1
    -- Unify the condition with a boolean type.
    subs2 <- unify (getRange cond') (getType cond') TBool
    -- Update the environment and return type with the new substitutions.
    let scopeEnv2 = substitute (subs1 ++ subs2) scopeEnv1
    let retType' = substitute (subs1 ++ subs2) retType
    -- Type check the body of the while loop.
    (funLines', scopeEnv3, subs3, _) <- typeCheckFunLines funLines scopeEnv2 retType'
    -- Update the environment with the new substitutions.
    let env' = substitute subs3 (fromJust (parent scopeEnv3))
    let subs = subs1 ++ subs2 ++ subs3
    return (substitute subs (While cond' funLines' (whileRange, TNothing)), env', subs, False)
-- Assignment statement without a field.
typeCheckStmt (Assign (Id name idRange) Nothing fExp assignRange) env1 _ =
    -- Check if the variable is defined.
    if not (existsVar env1 name || existsVarParent env1 name) then CompilerM Nothing [(idRange, "Variable \"" ++ name ++ "\" not defined", Typing, Error, Nothing)]
    else do
        -- Type check the expression.
        (fExp', subs1) <- typeCheckFExp fExp env1
        -- Update the environment with the new substitutions.
        let env2 = substitute subs1 env1
        -- Unify the expression with the expected type of the variable.
        let eType = fromJust (lookupVariable env2 name)
        subs2 <- unify (getRange fExp') (getType fExp') eType
        -- Update the environment with the new substitutions.
        let env3 = substitute subs2 env2
        let subs = subs1 ++ subs2
        return (substitute subs (Assign (Id name (idRange, TNothing)) Nothing fExp' (assignRange, TNothing)), env3, subs, False)
-- Assignment statement with a field
-- TODO: Might need refactoring.
typeCheckStmt (Assign (Id name idRange) (Just field) fExp assignRange) env1 _ =
    -- Check if the variable is defined.
    if not (existsVar env1 name || existsVarParent env1 name) then CompilerM Nothing [(idRange, "Variable \"" ++ name ++ "\" not defined", Typing, Error, Nothing)]
    else do
        -- Type check the expression.
        (fExp', subs1) <- typeCheckFExp fExp env1
        -- Update the environment with the new substitutions.
        let env2 = substitute subs1 env1
        let varType = fromJust (lookupVariable env2 name)
        -- Check if the variable is a list type.
        (eType, subs2) <- case (varType, field) of
            (TList innerType, Hd _) -> return (innerType, [])
            (TList _, Tl _) -> return (varType, [])
            (TUndetermined _, _) -> return (TList varType, [Substitution varType (TList varType)])
            _ -> CompilerM Nothing [(idRange, "Expected list type, got \"" ++ show varType ++ "\"", Typing, Error, Nothing)]
        -- Update the expression
        let fExp'' = substitute subs2 fExp'
        -- Unify the expression with the expected type of the variable.
        subs3 <- unify (getRange fExp'') (getType fExp'') eType
        -- Update the environment with the new substitutions.
        let env3 = substitute (subs2 ++ subs3) env2
        let subs = subs1 ++ subs2 ++ subs3
        let field' = case field of
                Hd hdRange -> Hd (hdRange, TNothing)
                Tl tlRange -> Tl (tlRange, TNothing)
        return (substitute subs (Assign (Id name (idRange, TNothing)) (Just field') fExp'' (assignRange, TNothing)), env3, subs, False)
-- Function call.
typeCheckStmt (StmtFunCall funCall range) env _ = do
    -- Type check the function call.
    (funCall', subs) <- typeCheckFunCall funCall env
    -- Update the environment with the new substitutions.
    let env' = substitute subs env
    -- Check for unused function return value.
    let errs = [(range, "Unused function return value", Typing, Warning, Nothing) | getType funCall' /= TVoid]
    addErrors (return (StmtFunCall funCall' (range, TNothing), env', subs, False)) errs
typeCheckStmt (Return Nothing range) env retType = do
    -- Unify the return type with the expected return type.
    subs <- unify range TVoid retType
    -- Update the environment with the new substitutions.
    let env' = substitute subs env
    return (Return Nothing (range, TNothing), env', subs, True)
typeCheckStmt (Return (Just fExp) range) env1 retType = do
    -- Type check the expression.
    (fExp', subs1) <- typeCheckFExp fExp env1
    -- Update the environment with the new substitutions.
    let env2 = substitute subs1 env1
    -- Unify the expression with the expected return type.
    subs2 <- unify (getRange fExp') (getType fExp') retType
    -- Update the environment with the new substitutions.
    let env3 = substitute subs2 env2
    let subs = subs1 ++ subs2
    return (Return (Just fExp') (range, TNothing), env3, subs, True)

typeCheckVarDecl :: VarDecl Range -> Environment -> CompilerM (VarDecl (Range, E.Type), Environment, [Substitution])
-- Case where the type is not specified.
typeCheckVarDecl (VarDeclVar (Id name idRange) exp range) env =
    if existsVar env name then CompilerM Nothing [(range, "Variable \"" ++ name ++ "\" already defined", Typing, Error, Nothing)]
    else do
        let id' = Id name (idRange, TNothing)
        (exp', subs) <- typeCheckFExp exp env
        let t = getType exp'
        -- The var declaration might give more information about the type of earlier undetermined types.
        let env' = substitute subs (addVariable env name t)
        let errs = ([(idRange, "Variable \"" ++ name ++ "\" shadows name from outer scope", Typing, Warning, Nothing) | existsVarParent env name])
        addErrors (return (VarDeclVar id' exp' (range, t), env', subs)) errs
-- Case where the type is specified.
typeCheckVarDecl (VarDeclType t (Id name idRange) exp range) env =
    if existsVar env name then CompilerM Nothing [(range, "Variable \"" ++ name ++ "\" already defined", Typing, Error, Nothing)]
    else do
        (exp', subs1) <- typeCheckFExp exp env
        let id' = Id name (idRange, TNothing)
        t' <- typeCheckType t
        -- `eType` is the expected type of the expression.
        let eType = getType t'
        subs2 <- unify (getRange exp') (getType exp') eType
        -- The var declaration might give more information about the type of earlier undetermined types,
        -- so we do substitute into the environment here, even though it is probably not necessary.
        let subs = subs1 ++ subs2
        let env' = substitute subs (addVariable env name eType)
        let errs = ([(idRange, "Variable \"" ++ name ++ "\" shadows name from outer scope", Typing, Warning, Nothing) | existsVarParent env name])
        addErrors (return (substitute subs2 (VarDeclType t' id' exp' (range, eType)), env', subs)) errs

typeCheckType :: A.Type Range -> CompilerM (A.Type (Range, E.Type))
typeCheckType (TypeBasicType (IntType intRange) range) = return (TypeBasicType (IntType (intRange, TInt)) (range, TInt))
typeCheckType (TypeBasicType (BoolType boolRange) range) = return (TypeBasicType (BoolType (boolRange, TBool)) (range, TBool))
typeCheckType (TypeBasicType (CharType charRange) range) = return (TypeBasicType (CharType (charRange, TChar)) (range, TChar))
typeCheckType (TypeVar (Id name idRange) range) = return (TypeVar (Id name (idRange, TTypeVar name)) (range, TTypeVar name))
typeCheckType (List innerType range) = do
    innerType' <- typeCheckType innerType
    return (List innerType' (range, TList (getType innerType')))

typeCheckFExp :: FExp Range -> Environment -> CompilerM (FExp (Range, E.Type), [Substitution])
-- If there is no field call, we can handle it like a normal expression.
typeCheckFExp (FExp exp Nothing _) env = do
    (exp', subs) <- typeCheckExp exp env
    return (FExp exp' Nothing (info exp'), subs)
-- If there is a field call, we need to handle it differently.
-- TODO: Might need refactoring.
typeCheckFExp (FExp exp (Just field) range) env = do
    -- First, type check the expression itself.
    (exp', subs) <- typeCheckExp exp env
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
                let specifiedInnerType = TUndetermined (newInt (substitute subs env))
                -- We know that the original type must be a list type.
                let specifiedType = TList specifiedInnerType
                let specifiedExp = ExpId (Id name (idRange, specifiedType)) (expRange, specifiedType)
                let subs' = subs ++ [Substitution expType specifiedType]
                case field of
                    Hd hdRange -> return (FExp specifiedExp (Just (Hd (hdRange, TNothing))) (range, specifiedInnerType), subs')
                    Tl tlRange -> return (FExp specifiedExp (Just (Tl (tlRange, TNothing))) (range, specifiedType), subs')
            _ -> error "Received non-Id expression with undetermined type. This should not be possible"
        -- If the type was not a list type, we have an error.
        _ -> CompilerM Nothing [(expRange, "Expected list type, got \"" ++ show expType ++ "\"", Typing, Error, Nothing)]

typeCheckExp :: Exp Range -> Environment -> CompilerM (Exp (Range, E.Type), [Substitution])
-- TODO: Add more abstraction.
typeCheckExp (ExpId idn range) env = do
    id' <- typeCheckId idn env
    return (ExpId id' (range, getType id'), [])
-- Addition
typeCheckExp (Add exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (IntLit (i1 + i2) (range, TInt), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Add exp1' exp2' (range, TInt)), subs1 ++ subs2)
-- Subtraction
typeCheckExp (Sub exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (IntLit (i1 - i2) (range, TInt), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Sub exp1' exp2' (range, TInt)), subs1 ++ subs2)
-- Multiplication
typeCheckExp (Mul exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (IntLit (i1 * i2) (range, TInt), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Mul exp1' exp2' (range, TInt)), subs1 ++ subs2)
-- Division
-- TODO: Add check for division by zero.
typeCheckExp (Div exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (IntLit (i1 `div` i2) (range, TInt), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Div exp1' exp2' (range, TInt)), subs1 ++ subs2)
-- Modulo
-- TODO: Add check for division by zero.
typeCheckExp (Mod exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (IntLit (i1 `mod` i2) (range, TInt), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Mod exp1' exp2' (range, TInt)), subs1 ++ subs2)
-- Equality
typeCheckExp (Eq exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 == i2) (range, TBool), [])
        (FExp (CharLit c1 _) Nothing _, FExp (CharLit c2 _) Nothing _) -> return (BoolLit (c1 == c2) (range, TBool), [])
        (FExp (BoolLit b1 _) Nothing _, FExp (BoolLit b2 _) Nothing _) -> return (BoolLit (b1 == b2) (range, TBool), [])
        _ -> do
            subs2 <- unify (getRange exp2') (getType exp2') (getType exp1')
            return (substitute subs2 (Eq exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Less than
typeCheckExp (Lt exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 < i2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Lt exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Greater than
typeCheckExp (Gt exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 > i2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Gt exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Less than or equal
typeCheckExp (Le exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 <= i2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Le exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Greater than or equal
typeCheckExp (Ge exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 >= i2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TInt
            return (substitute subs2 (Ge exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Inequality
typeCheckExp (Neq exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (IntLit i1 _) Nothing _, FExp (IntLit i2 _) Nothing _) -> return (BoolLit (i1 /= i2) (range, TBool), [])
        (FExp (CharLit c1 _) Nothing _, FExp (CharLit c2 _) Nothing _) -> return (BoolLit (c1 /= c2) (range, TBool), [])
        (FExp (BoolLit b1 _) Nothing _, FExp (BoolLit b2 _) Nothing _) -> return (BoolLit (b1 /= b2) (range, TBool), [])
        _ -> do
            subs2 <- unify (getRange exp2') (getType exp2') (getType exp1')
            return (substitute subs2 (Neq exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Conjunction
typeCheckExp (And exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (BoolLit b1 _) Nothing _, FExp (BoolLit b2 _) Nothing _) -> return (BoolLit (b1 && b2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TBool
            return (substitute subs2 (And exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Disjunction
typeCheckExp (Or exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    case (exp1', exp2') of
        (FExp (BoolLit b1 _) Nothing _, FExp (BoolLit b2 _) Nothing _) -> return (BoolLit (b1 || b2) (range, TBool), [])
        _ -> do
            subs2 <- unifyWithThird exp1' exp2' TBool
            return (substitute subs2 (Or exp1' exp2' (range, TBool)), subs1 ++ subs2)
-- Cons
typeCheckExp (Cons exp1 exp2 range) env = do
    (exp1', exp2', subs1) <- typeCheck2FExp exp1 exp2 env
    let (r, t1) = info exp1'
    let t2 = getType exp2'
    subs2 <- unify r (TList t1) t2
    return (substitute subs2 (Cons exp1' exp2' (range, t2)), subs1 ++ subs2)
-- Negation
typeCheckExp (Not exp range) env = do
    (exp', subs1) <- typeCheckFExp exp env
    case exp' of
        FExp (BoolLit b _) Nothing _ -> return (BoolLit (not b) (range, TBool), [])
        _ -> do
            let (r, t) = info exp'
            subs2 <- unify r t TBool
            return (substitute subs2 (Not exp' (range, TBool)), subs1 ++ subs2)
-- Inversion
typeCheckExp (Neg exp range) env = do
    (exp', subs1) <- typeCheckFExp exp env
    case exp' of
        FExp (IntLit i _) Nothing _ -> return (IntLit (-i) (range, TInt), [])
        _ -> do
            let (r, t) = info exp'
            subs2 <- unify r t TInt
            return (substitute subs2 (Not exp' (range, TInt)), subs1 ++ subs2)
-- Identity
typeCheckExp (Pos exp range) env = do
    (exp', subs1) <- typeCheckFExp exp env
    case exp' of
        FExp (IntLit i _) Nothing _ -> return (IntLit i (range, TInt), [])
        _ -> do
            let (r, t) = info exp'
            subs2 <- unify r t TInt
            return (substitute subs2 (Pos exp' (range, TInt)), subs1 ++ subs2)
-- Literals
typeCheckExp (IntLit i range) _ = return (IntLit i (range, TInt), [])
typeCheckExp (CharLit c range) _ = return (CharLit c (range, TChar), [])
typeCheckExp (BoolLit b range) _ = return (BoolLit b (range, TBool), [])
-- Parentheses
typeCheckExp (Parenthesis exp range) env = do
    (exp', subs) <- typeCheckFExp exp env
    return (Parenthesis exp' (range, getType exp'), subs)
-- Function call
typeCheckExp (ExpFunCall funCall range) env = do
    (funCall', subs) <- typeCheckFunCall funCall env
    return (ExpFunCall funCall' (range, getType funCall'), subs)
-- Empty list
typeCheckExp (EmptyList range) env = return (EmptyList (range, TList (TUndetermined (newInt env))), [])

typeCheck2FExp :: FExp Range -> FExp Range -> Environment -> CompilerM (FExp (Range, E.Type), FExp (Range, E.Type), [Substitution])
typeCheck2FExp exp1 exp2 env = do
    (exp1', subs1) <- typeCheckFExp exp1 env
    let env' = substitute subs1 env
    (exp2', subs2) <- typeCheckFExp exp2 env'
    let exp1'' = substitute subs2 exp1'
    return (exp1'', exp2', subs1 ++ subs2)

-- | Unify two expressions with a given third type.
unifyWithThird :: FExp (Range, E.Type) -> FExp (Range, E.Type) -> E.Type -> CompilerM [Substitution]
unifyWithThird exp1 exp2 t = do
    let (r1, t1) = info exp1
    let (r2, t2) = info exp2
    subs1 <- unify r1 t1 t
    subs2 <- unify r2 t2 t
    return $ subs1 ++ subs2

-- | Type check a function call.
typeCheckFunCall :: FunCall Range -> Environment -> CompilerM (FunCall (Range, E.Type), [Substitution])
typeCheckFunCall (FunCall (Id name idRange) fExps funRange) env = case lookupFunction env name of
    -- Check if the function is defined.
    Nothing -> CompilerM Nothing [(funRange, "Function \"" ++ name ++ "\" not in scope", Typing, Error, Nothing)]
    Just funType -> do
        -- Type check the arguments of the function.
        (fExps', subs1) <- typeCheckFExps fExps env
        -- Update the function type with the new substitutions.
        let funType' = substitute subs1 funType
        -- Get the return type.
        let retType' = case funType' of TFunction _ retType -> retType ; _ -> error "Function is somehow not a function"
        -- Unify the function call with the function type.
        subs2 <- unifyF funRange (TFunction (map getType fExps') retType') funType' env
        -- Remove substitutions of type variables from `subs2`.
        let subs2' = filter (\case Substitution (TTypeVar _) _ -> False; _ -> True) subs2
        return (substitute subs2 (FunCall (Id name (idRange, funType')) fExps' (funRange, retType')), subs1 ++ subs2')

-- | Type check multiple function arguments.
typeCheckFExps :: [FExp Range] -> Environment -> CompilerM ([FExp (Range, E.Type)], [Substitution])
typeCheckFExps [] _ = return ([], [])
typeCheckFExps (fExp:fExps) env = do
    (fExp', subs1) <- typeCheckFExp fExp env
    let env' = substitute subs1 env
    (fExps', subs2) <- typeCheckFExps fExps env'
    let fExp'' = substitute subs2 fExp'
    return (fExp'':fExps', subs1 ++ subs2)

-- | Type check an identifier, in the context of an expression.
typeCheckId :: Id Range -> Environment -> CompilerM (Id (Range, E.Type))
typeCheckId (Id name range) env = case lookupVariable env name of
    Just t  -> return $ Id name (range, t)
    Nothing -> CompilerM Nothing [(range, "Variable \"" ++ name ++ "\" not in scope", Typing, Error, Nothing)]

-- | Get the range of an AST node.
getRange :: Foldable f => f (Range, a) -> Range
getRange = fst . info

-- | Get the type of an AST node.
getType :: Foldable f => f (a, E.Type) -> E.Type
getType = snd . info
