module Parser.PrettyPrinter (prettyPrint) where

import Parser.AST

prettyPrint :: SPL a -> IO ()
prettyPrint spl = putStrLn $ prettifySPL spl

prettifySPL :: SPL a -> String
prettifySPL (SPL (decl:decls))
    | null decls = case decl of
        DeclVarDecl varDecl _ -> prettifyVarDecl varDecl ++ "\n"
        DeclFunDecl funDecl _ -> prettifyFunDecl funDecl
    | otherwise = prettifyDecl decl ++ "\n" ++ prettifySPL (SPL decls)
prettifySPL (SPL []) = "\n"

prettifyDecl :: Decl a -> String
prettifyDecl (DeclVarDecl varDecl _) = prettifyVarDecl varDecl
prettifyDecl (DeclFunDecl funDecl _) = prettifyFunDecl funDecl

prettifyVarDecls :: [VarDecl a] -> String
prettifyVarDecls (varDecl:varDecls) = "    " ++ prettifyVarDecl varDecl ++ "\n" ++ prettifyVarDecls varDecls
prettifyVarDecls _                  = ""

prettifyVarDecl :: VarDecl a -> String
prettifyVarDecl (VarDeclVar idn fExp _)    = "var " ++ prettifyId idn ++ " = " ++ prettifyFExp fExp ++ ";"
prettifyVarDecl (VarDeclType tp idn fExp _) = prettifyType tp ++ " " ++ prettifyId idn ++ " = " ++ prettifyFExp fExp ++ ";"

prettifyFunDecl :: FunDecl a -> String
prettifyFunDecl (FunDecl idn mFArgs mRetType varDecls stmts _) = prettifyId idn ++ "(" ++ case (mFArgs, mRetType) of
    (Nothing, Nothing) -> ")" ++ " {\n" ++ prettifyVarDecls varDecls ++ prettifyStmts stmts 1 ++ "}\n"
    (Nothing, Just retType) -> ")" ++ " : " ++ prettifyRetType retType ++ " {\n" ++ prettifyVarDecls varDecls ++ prettifyStmts stmts 1 ++ "}\n"
    (Just fArgs, Nothing) -> prettifyFArgs fArgs ++ ")" ++ " {\n" ++ prettifyVarDecls varDecls ++ prettifyStmts stmts 1 ++ "}\n"
    (Just fArgs, Just retType) -> prettifyFArgs fArgs ++ ")" ++ " : " ++ prettifyRetType retType ++ " {\n" ++ prettifyVarDecls varDecls ++ prettifyStmts stmts 1 ++ "}\n"

prettifyRetType :: RetType a -> String
prettifyRetType (RetTypeType tp _) = prettifyType tp
prettifyRetType (Void _)           = "Void"

prettifyType :: Type a -> String
prettifyType (TypeBasicType basicType _) = prettifyBasicType basicType
prettifyType (List tp _)                 = "[" ++ prettifyType tp ++ "]"
prettifyType (TypeId idn _)              = prettifyId idn

prettifyBasicType :: BasicType a -> String
prettifyBasicType (IntType _)  = "Int"
prettifyBasicType (BoolType _) = "Bool"
prettifyBasicType (CharType _) = "Char"

prettifyFArgs :: FArgs a -> String
prettifyFArgs (FArgs mFArgs idn mType _) = case (mFArgs, mType) of
    (Nothing, Nothing)    -> prettifyId idn
    (Nothing, Just tp)    -> prettifyId idn ++ " : " ++ prettifyType tp
    (Just fArgs, Nothing) -> prettifyFArgs fArgs ++ ", " ++ prettifyId idn
    (Just fArgs, Just tp) -> prettifyFArgs fArgs ++ ", " ++ prettifyId idn ++ " : " ++ prettifyType tp

indent :: Int -> String
indent ind = concat $ replicate ind "    " -- 4 spaces

prettifyStmts :: [Stmt a] -> Int -> String
prettifyStmts (stmt:stmts) ind = indent ind ++ prettifyStmt stmt ind ++ "\n" ++ prettifyStmts stmts ind
prettifyStmts _ _          = ""

prettifyStmt :: Stmt a -> Int -> String
prettifyStmt (If fExp stmts mStmts _) ind = "if (" ++ prettifyFExp fExp ++ ") {\n" ++ prettifyStmts stmts (ind + 1) ++ indent ind ++ "}" ++ case mStmts of
    Nothing     -> ""
    Just stmts' -> " else {\n" ++ prettifyStmts stmts' (ind + 1) ++ indent ind ++ "}"
prettifyStmt (While fExp stmts _) ind = "while (" ++ prettifyFExp fExp ++ ") {\n" ++ prettifyStmts stmts (ind + 1) ++ indent ind ++ "}"
prettifyStmt (Assign idn mField fExp _) _ = case mField of
    Nothing    -> prettifyId idn ++ " = " ++ prettifyFExp fExp ++ ";"
    Just field -> prettifyId idn  ++ prettifyField field ++ " = " ++ prettifyFExp fExp ++ ";"
prettifyStmt (StmtFunCall funCall _) _ = prettifyFunCall funCall ++ ";"
prettifyStmt (Return mFExp _) _ = case mFExp of
    Nothing   -> "return;"
    Just fExp -> "return " ++ prettifyFExp fExp ++ ";"

prettifyFExp :: FExp a -> String
prettifyFExp (FExp expr mField _) = case mField of
    Nothing    -> prettifyExp expr
    Just field -> prettifyExp expr ++ prettifyField field

prettifyExp :: Exp a -> String
prettifyExp (ExpId idn _)          = prettifyId idn
prettifyExp (Add fExp1 fExp2 _)    = prettifyFExp fExp1 ++ " + " ++ prettifyFExp fExp2
prettifyExp (Sub fExp1 fExp2 _)    = prettifyFExp fExp1 ++ " - " ++ prettifyFExp fExp2
prettifyExp (Mul fExp1 fExp2 _)    = prettifyFExp fExp1 ++ " * " ++ prettifyFExp fExp2
prettifyExp (Div fExp1 fExp2 _)    = prettifyFExp fExp1 ++ " / " ++ prettifyFExp fExp2
prettifyExp (Mod fExp1 fExp2 _)    = prettifyFExp fExp1 ++ " % " ++ prettifyFExp fExp2
prettifyExp (Eq fExp1 fExp2 _)     = prettifyFExp fExp1 ++ " == " ++ prettifyFExp fExp2
prettifyExp (Lt fExp1 fExp2 _)     = prettifyFExp fExp1 ++ " < " ++ prettifyFExp fExp2
prettifyExp (Gt fExp1 fExp2 _)     = prettifyFExp fExp1 ++ " > " ++ prettifyFExp fExp2
prettifyExp (Le fExp1 fExp2 _)     = prettifyFExp fExp1 ++ " <= " ++ prettifyFExp fExp2
prettifyExp (Ge fExp1 fExp2 _)     = prettifyFExp fExp1 ++ " >= " ++ prettifyFExp fExp2
prettifyExp (Neq fExp1 fExp2 _)    = prettifyFExp fExp1 ++ " != " ++ prettifyFExp fExp2
prettifyExp (And fExp1 fExp2 _)    = prettifyFExp fExp1 ++ " && " ++ prettifyFExp fExp2
prettifyExp (Or fExp1 fExp2 _)     = prettifyFExp fExp1 ++ " || " ++ prettifyFExp fExp2
prettifyExp (Cons fExp1 fExp2 _)   = prettifyFExp fExp1 ++ " : " ++ prettifyFExp fExp2
prettifyExp (Not fExp _)           = "!" ++ prettifyFExp fExp
prettifyExp (Neg fExp _)           = "-" ++ prettifyFExp fExp
prettifyExp (Pos fExp _)           = "+" ++ prettifyFExp fExp
prettifyExp (IntLit int _)         = show int
prettifyExp (CharLit char _)       = show char
prettifyExp (ExpFalse _)           = "False"
prettifyExp (ExpTrue _)            = "True"
prettifyExp (Parenthesis fExp _)   = "(" ++ prettifyFExp fExp ++ ")"
prettifyExp (ExpFunCall funCall _) = prettifyFunCall funCall
prettifyExp (EmptyList _)          = "[]"
prettifyExp (ExpError _)           = "EXP_ERROR"

prettifyField :: Field a -> String
prettifyField (Hd _) = ".hd"
prettifyField (Tl _) = ".tl"

prettifyFunCall :: FunCall a -> String
prettifyFunCall (FunCall idn mActArgs _) = prettifyId idn ++ case mActArgs of
    Nothing      -> "()"
    Just actArgs -> "(" ++ prettifyActArgs actArgs ++ ")"

prettifyActArgs :: ActArgs a -> String
prettifyActArgs (ActArgs fExp mActArgs _) = prettifyFExp fExp ++ case mActArgs of
    Nothing      -> ""
    Just actArgs -> ", " ++ prettifyActArgs actArgs

prettifyId :: Id a -> String
prettifyId (Id idn _) = idn
