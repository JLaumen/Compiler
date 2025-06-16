module Parser.PrettyPrinter (prettyPrint) where

import Data.List          (intercalate)

import Datastructures.AST

prettyPrint :: SPL a -> IO ()
prettyPrint spl = putStrLn $ prettifySPL spl

prettifySPL :: SPL a -> String
prettifySPL (SPL [])    = "\n"
prettifySPL (SPL decls) = intercalate "\n\n" (map prettifyDecl decls)

prettifyDecl :: Decl a -> String
prettifyDecl (DeclVarDecl varDecl _) = prettifyVarDecl varDecl
prettifyDecl (DeclFunDecl funDecl _) = prettifyFunDecl funDecl

prettifyFunDecl :: FunDecl a -> String
prettifyFunDecl (FunDecl idn fArgs mRetType funLines _) = prettifyId idn ++ "(" ++ intercalate ", " (map prettifyFArg fArgs) ++ ")"
    ++ maybe "" (\retType -> " : " ++ prettifyRetType retType) mRetType ++ " {\n" ++ prettifyFunLines funLines 1 ++ "}"

prettifyFArg :: FArg a -> String
prettifyFArg (FArg idn mType _) = prettifyId idn ++ maybe "" (\t -> " : " ++ prettifyType t) mType

prettifyRetType :: RetType a -> String
prettifyRetType (RetTypeType tp _) = prettifyType tp
prettifyRetType (Void _)           = "Void"

prettifyFunLines :: [FunLine a] -> Int -> String
prettifyFunLines [] _ = ""
prettifyFunLines (funLine:funLines) ind = prettifyFunLine funLine ind ++ "\n" ++ prettifyFunLines funLines ind

prettifyFunLine :: FunLine a -> Int -> String
prettifyFunLine (FunLineVarDecl varDecl _) ind = indent ind ++ prettifyVarDecl varDecl
prettifyFunLine (FunLineStmt stmt _) ind       = indent ind ++ prettifyStmt stmt ind

prettifyVarDecl :: VarDecl a -> String
prettifyVarDecl (VarDeclVar idn fExp _)    = "var " ++ prettifyId idn ++ " = " ++ prettifyFExp fExp ++ ";"
prettifyVarDecl (VarDeclType t idn fExp _) = prettifyType t ++ " " ++ prettifyId idn ++ " = " ++ prettifyFExp fExp ++ ";"

prettifyType :: Type a -> String
prettifyType (TypeBasicType basicType _) = prettifyBasicType basicType
prettifyType (List tp _)                 = "[" ++ prettifyType tp ++ "]"
prettifyType (TypeVar idn _)             = prettifyId idn
prettifyType (TypeFun funArgs retType _) = "(" ++ intercalate ", " (map prettifyType funArgs) ++ ") -> " ++ prettifyType retType

prettifyBasicType :: BasicType a -> String
prettifyBasicType (IntType _)  = "Int"
prettifyBasicType (BoolType _) = "Bool"
prettifyBasicType (CharType _) = "Char"

prettifyStmt :: Stmt a -> Int -> String
prettifyStmt (If fExp funLines mFunLines _) ind = "if (" ++ prettifyFExp fExp ++ ") {\n" ++ prettifyFunLines funLines (ind + 1) ++ indent ind ++ "}"
    ++ maybe "" (\funLines' -> " else {\n" ++ prettifyFunLines funLines' (ind + 1) ++ indent ind ++ "}") mFunLines
prettifyStmt (While fExp funLines _) ind = "while (" ++ prettifyFExp fExp ++ ") {\n" ++ prettifyFunLines funLines (ind + 1) ++ indent ind ++ "}"
prettifyStmt (Assign idn mField fExp _) _ = prettifyId idn ++ maybe "" prettifyField mField ++ " = " ++ prettifyFExp fExp ++ ";"
prettifyStmt (StmtFunCall funCall _) _ = prettifyFunCall funCall ++ ";"
prettifyStmt (Return mFExp _) _ = "return" ++ maybe "" (\fExp -> " " ++ prettifyFExp fExp) mFExp ++ ";"

indent :: Int -> String
indent ind = concat $ replicate ind "    " -- 4 spaces

prettifyFExp :: FExp a -> String
prettifyFExp (FExp expr mField _) = prettifyExp expr ++ maybe "" prettifyField mField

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
prettifyExp (BoolLit bool _)       = show bool
prettifyExp (Parenthesis fExp _)   = "(" ++ prettifyFExp fExp ++ ")"
prettifyExp (ExpFunCall funCall _) = prettifyFunCall funCall
prettifyExp (EmptyList _)          = "[]"

prettifyField :: Field a -> String
prettifyField (Hd _) = ".hd"
prettifyField (Tl _) = ".tl"

prettifyFunCall :: FunCall a -> String
prettifyFunCall (FunCall idn fExps _) = prettifyId idn ++ "(" ++ intercalate ", " (map prettifyFExp fExps) ++ ")"
prettifyFunCall (FunCallExp fExp fExps _) = prettifyFExp fExp ++ "(" ++ intercalate ", " (map prettifyFExp fExps) ++ ")"

prettifyId :: Id a -> String
prettifyId (Id idn _) = idn
