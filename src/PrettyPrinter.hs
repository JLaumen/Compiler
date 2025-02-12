module PrettyPrinter (prettyPrint) where

import AST

prettyPrint :: SPL -> IO ()
prettyPrint spl = putStrLn $ prettifySPL spl

prettifySPL :: SPL -> String
prettifySPL (SPL (decl:decls))
    | null decls = case decl of
        DeclVarDecl varDecl -> prettifyVarDecl varDecl ++ "\n"
        DeclFunDecl funDecl -> prettifyFunDecl funDecl
    | otherwise = prettifyDecl decl ++ "\n" ++ prettifySPL (SPL decls)
prettifySPL (SPL []) = "\n"

prettifyDecl :: Decl -> String
prettifyDecl (DeclVarDecl varDecl) = prettifyVarDecl varDecl
prettifyDecl (DeclFunDecl funDecl) = prettifyFunDecl funDecl

prettifyVarDecls :: [VarDecl] -> String
prettifyVarDecls (varDecl:varDecls) = "    " ++ prettifyVarDecl varDecl ++ "\n" ++ prettifyVarDecls varDecls
prettifyVarDecls _                  = ""

prettifyVarDecl :: VarDecl -> String
prettifyVarDecl (VarDeclVar idn fExp)    = "var " ++ prettifyId idn ++ " = " ++ prettifyFExp fExp ++ ";"
prettifyVarDecl (VarDeclType tp idn fExp) = prettifyType tp ++ " " ++ prettifyId idn ++ " = " ++ prettifyFExp fExp ++ ";"

prettifyFunDecl :: FunDecl -> String
prettifyFunDecl (FunDecl idn mFArgs mRetType varDecls stmts) = prettifyId idn ++ "(" ++ case (mFArgs, mRetType) of
    (Nothing, Nothing) -> ")" ++ " {\n" ++ prettifyVarDecls varDecls ++ prettifyStmts stmts 1 ++ "}\n"
    (Nothing, Just retType) -> ")" ++ " : " ++ prettifyRetType retType ++ " {\n" ++ prettifyVarDecls varDecls ++ prettifyStmts stmts 1 ++ "}\n"
    (Just fArgs, Nothing) -> prettifyFArgs fArgs ++ ")" ++ " {\n" ++ prettifyVarDecls varDecls ++ prettifyStmts stmts 1 ++ "}\n"
    (Just fArgs, Just retType) -> prettifyFArgs fArgs ++ ")" ++ " : " ++ prettifyRetType retType ++ " {\n" ++ prettifyVarDecls varDecls ++ prettifyStmts stmts 1 ++ "}\n"

prettifyRetType :: RetType -> String
prettifyRetType (RetTypeType tp) = prettifyType tp
prettifyRetType Void             = "Void"

prettifyType :: Type -> String
prettifyType (TypeBasicType basicType) = prettifyBasicType basicType
prettifyType (List tp)                 = "[" ++ prettifyType tp ++ "]"
prettifyType (TypeId idn)              = prettifyId idn

prettifyBasicType :: BasicType -> String
prettifyBasicType IntType  = "Int"
prettifyBasicType BoolType = "Bool"
prettifyBasicType CharType = "Char"

prettifyFArgs :: FArgs -> String
prettifyFArgs (FArgs mFArgs idn mType) = case (mFArgs, mType) of
    (Nothing, Nothing)    -> prettifyId idn
    (Nothing, Just tp)    -> prettifyId idn ++ " : " ++ prettifyType tp
    (Just fArgs, Nothing) -> prettifyFArgs fArgs ++ ", " ++ prettifyId idn
    (Just fArgs, Just tp) -> prettifyFArgs fArgs ++ ", " ++ prettifyId idn ++ " : " ++ prettifyType tp

indent :: Int -> String
indent ind = concat $ replicate ind "    " -- 4 spaces

prettifyStmts :: [Stmt] -> Int -> String
prettifyStmts (stmt:stmts) ind = indent ind ++ prettifyStmt stmt ind ++ "\n" ++ prettifyStmts stmts ind
prettifyStmts _ _          = ""

prettifyStmt :: Stmt -> Int -> String
prettifyStmt (If fExp stmts mStmts) ind = "if (" ++ prettifyFExp fExp ++ ") {\n" ++ prettifyStmts stmts (ind + 1) ++ indent ind ++ "}" ++ case mStmts of
    Nothing     -> ""
    Just stmts' -> " else {\n" ++ prettifyStmts stmts' (ind + 1) ++ indent ind ++ "}"
prettifyStmt (While fExp stmts) ind = "while (" ++ prettifyFExp fExp ++ ") {\n" ++ prettifyStmts stmts (ind + 1) ++ indent ind ++ "}"
prettifyStmt (Assign idn mField fExp) _ = case mField of
    Nothing    -> prettifyId idn ++ " = " ++ prettifyFExp fExp ++ ";"
    Just field -> prettifyId idn  ++ prettifyField field ++ " = " ++ prettifyFExp fExp ++ ";"
prettifyStmt (StmtFunCall funCall) _ = prettifyFunCall funCall ++ ";"
prettifyStmt (Return mFExp) _ = case mFExp of
    Nothing   -> "return;"
    Just fExp -> "return " ++ prettifyFExp fExp ++ ";"

prettifyFExp :: FExp -> String
prettifyFExp (FExp expr mField) = case mField of
    Nothing    -> "(" ++ prettifyExp expr ++ ")"
    Just field -> "(" ++ prettifyExp expr ++ ")" ++ prettifyField field

prettifyExp :: Exp -> String
prettifyExp (ExpId idn)          = prettifyId idn
prettifyExp (Add fExp1 fExp2)    = prettifyFExp fExp1 ++ " + " ++ prettifyFExp fExp2
prettifyExp (Sub fExp1 fExp2)    = prettifyFExp fExp1 ++ " - " ++ prettifyFExp fExp2
prettifyExp (Mul fExp1 fExp2)    = prettifyFExp fExp1 ++ " * " ++ prettifyFExp fExp2
prettifyExp (Div fExp1 fExp2)    = prettifyFExp fExp1 ++ " / " ++ prettifyFExp fExp2
prettifyExp (Mod fExp1 fExp2)    = prettifyFExp fExp1 ++ " % " ++ prettifyFExp fExp2
prettifyExp (Eq fExp1 fExp2)     = prettifyFExp fExp1 ++ " == " ++ prettifyFExp fExp2
prettifyExp (Lt fExp1 fExp2)     = prettifyFExp fExp1 ++ " < " ++ prettifyFExp fExp2
prettifyExp (Gt fExp1 fExp2)     = prettifyFExp fExp1 ++ " > " ++ prettifyFExp fExp2
prettifyExp (Le fExp1 fExp2)     = prettifyFExp fExp1 ++ " <= " ++ prettifyFExp fExp2
prettifyExp (Ge fExp1 fExp2)     = prettifyFExp fExp1 ++ " >= " ++ prettifyFExp fExp2
prettifyExp (Neq fExp1 fExp2)    = prettifyFExp fExp1 ++ " != " ++ prettifyFExp fExp2
prettifyExp (And fExp1 fExp2)    = prettifyFExp fExp1 ++ " && " ++ prettifyFExp fExp2
prettifyExp (Or fExp1 fExp2)     = prettifyFExp fExp1 ++ " || " ++ prettifyFExp fExp2
prettifyExp (Cons fExp1 fExp2)   = prettifyFExp fExp1 ++ " : " ++ prettifyFExp fExp2
prettifyExp (Not fExp)           = "!" ++ prettifyFExp fExp
prettifyExp (Neg fExp)           = "-" ++ prettifyFExp fExp
prettifyExp (Pos fExp)           = "+" ++ prettifyFExp fExp
prettifyExp (IntLit int)         = show int
prettifyExp (CharLit char)       = show char
prettifyExp ExpFalse             = "False"
prettifyExp ExpTrue              = "True"
prettifyExp (Parenthesis fExp)   = "(" ++ prettifyFExp fExp ++ ")"
prettifyExp (ExpFunCall funCall) = prettifyFunCall funCall
prettifyExp EmptyList            = "[]"

prettifyField :: Field -> String
prettifyField Hd = ".hd"
prettifyField Tl = ".tl"

prettifyFunCall :: FunCall -> String
prettifyFunCall (FunCall idn mActArgs) = prettifyId idn ++ case mActArgs of
    Nothing      -> "()"
    Just actArgs -> "(" ++ prettifyActArgs actArgs ++ ")"

prettifyActArgs :: ActArgs -> String
prettifyActArgs (ActArgs fExp mActArgs) = prettifyFExp fExp ++ case mActArgs of
    Nothing      -> ""
    Just actArgs -> ", " ++ prettifyActArgs actArgs

prettifyId :: Id -> String
prettifyId (Id idn) = idn
