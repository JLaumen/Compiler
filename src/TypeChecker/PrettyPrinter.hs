module TypeChecker.PrettyPrinter (prettyPrint) where

import Data.List                (intercalate)

import Datastructures.AST       as A
import Datastructures.Datatypes

import TypeChecker.Type         as E

showType :: E.Type -> String
showType TNothing = ""
showType t        = " <" ++ show t ++ ">"

prettyPrint :: SPL (Range, E.Type) -> IO ()
prettyPrint spl = putStrLn $ prettifySPL spl

prettifySPL :: SPL (Range, E.Type) -> String
prettifySPL (SPL [])    = "\n"
prettifySPL (SPL decls) = intercalate "\n\n" (map prettifyDecl decls)

prettifyDecl :: Decl (Range, E.Type) -> String
prettifyDecl (DeclVarDecl varDecl _) = prettifyVarDecl varDecl
prettifyDecl (DeclFunDecl funDecl _) = prettifyFunDecl funDecl

prettifyFunDecl :: FunDecl (Range, E.Type) -> String
prettifyFunDecl (FunDecl idn fArgs mRetType funLines _) = prettifyId idn ++ "(" ++ intercalate ", " (map prettifyFArg fArgs) ++ ")"
    ++ maybe "" (\retType -> " : " ++ prettifyRetType retType) mRetType ++ " {\n" ++ prettifyFunLines funLines 1 ++ "}"

prettifyFArg :: FArg (Range, E.Type) -> String
prettifyFArg (FArg idn mType (_, tp)) = prettifyId idn ++ maybe "" (\t -> " : " ++ prettifyType t) mType ++ showType tp

prettifyRetType :: RetType (Range, E.Type) -> String
prettifyRetType (RetTypeType tp _) = prettifyType tp
prettifyRetType (Void _)           = "Void"

prettifyFunLines :: [FunLine (Range, E.Type)] -> Int -> String
prettifyFunLines [] _ = ""
prettifyFunLines (funLine:funLines) ind = prettifyFunLine funLine ind ++ "\n" ++ prettifyFunLines funLines ind

prettifyFunLine :: FunLine (Range, E.Type) -> Int -> String
prettifyFunLine (FunLineVarDecl varDecl _) ind = indent ind ++ prettifyVarDecl varDecl
prettifyFunLine (FunLineStmt stmt _) ind       = indent ind ++ prettifyStmt stmt ind

prettifyVarDecl :: VarDecl (Range, E.Type) -> String
prettifyVarDecl (VarDeclVar idn fExp _)    = "var " ++ prettifyId idn ++ " = " ++ prettifyFExp fExp ++ ";"
prettifyVarDecl (VarDeclType t idn fExp _) = prettifyType t ++ " " ++ prettifyId idn ++ " = " ++ prettifyFExp fExp ++ ";"

prettifyType :: A.Type (Range, E.Type) -> String
prettifyType (TypeBasicType basicType (_, t)) = prettifyBasicType basicType ++ showType t
prettifyType (List tp (_, t))                 = "[" ++ prettifyType tp ++ "]" ++ showType t
prettifyType (TypeVar idn (_, t))             = prettifyId idn ++ showType t
prettifyType (TypeFun fArgs retType (_, t))   = "(" ++ intercalate ", " (map prettifyType fArgs) ++ ") -> " ++ prettifyType retType ++ showType t

prettifyBasicType :: BasicType (Range, E.Type) -> String
prettifyBasicType (IntType _)  = "Int"
prettifyBasicType (BoolType _) = "Bool"
prettifyBasicType (CharType _) = "Char"

prettifyStmt :: Stmt (Range, E.Type) -> Int -> String
prettifyStmt (If fExp funLines mFunLines _) ind = "if (" ++ prettifyFExp fExp ++ ") {\n" ++ prettifyFunLines funLines (ind + 1) ++ indent ind ++ "}"
    ++ maybe "" (\funLines' -> " else {\n" ++ prettifyFunLines funLines' (ind + 1) ++ indent ind ++ "}") mFunLines
prettifyStmt (While fExp funLines _) ind = "while (" ++ prettifyFExp fExp ++ ") {\n" ++ prettifyFunLines funLines (ind + 1) ++ indent ind ++ "}"
prettifyStmt (Assign idn mField fExp _) _ = prettifyId idn ++ maybe "" prettifyField mField ++ " = " ++ prettifyFExp fExp ++ ";"
prettifyStmt (StmtFunCall funCall _) _ = prettifyFunCall funCall ++ ";"
prettifyStmt (Return mFExp _) _ = "return" ++ maybe "" (\fExp -> " " ++ prettifyFExp fExp) mFExp ++ ";"

indent :: Int -> String
indent ind = concat $ replicate ind "    " -- 4 spaces

prettifyFExp :: FExp (Range, E.Type) -> String
prettifyFExp (FExp expr mField (_, t)) = prettifyExp expr ++ maybe "" (\f -> prettifyField f ++ showType t) mField

prettifyExp :: Exp (Range, E.Type) -> String
prettifyExp (ExpId idn _)          = prettifyId idn
prettifyExp (Add fExp1 fExp2 (_, t))    = prettifyFExp fExp1 ++ " + " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Sub fExp1 fExp2 (_, t))    = prettifyFExp fExp1 ++ " - " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Mul fExp1 fExp2 (_, t))    = prettifyFExp fExp1 ++ " * " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Div fExp1 fExp2 (_, t))    = prettifyFExp fExp1 ++ " / " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Mod fExp1 fExp2 (_, t))    = prettifyFExp fExp1 ++ " % " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Eq fExp1 fExp2 (_, t))     = prettifyFExp fExp1 ++ " == " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Lt fExp1 fExp2 (_, t))     = prettifyFExp fExp1 ++ " < " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Gt fExp1 fExp2 (_, t))     = prettifyFExp fExp1 ++ " > " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Le fExp1 fExp2 (_, t))     = prettifyFExp fExp1 ++ " <= " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Ge fExp1 fExp2 (_, t))     = prettifyFExp fExp1 ++ " >= " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Neq fExp1 fExp2 (_, t))    = prettifyFExp fExp1 ++ " != " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (And fExp1 fExp2 (_, t))    = prettifyFExp fExp1 ++ " && " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Or fExp1 fExp2 (_, t))     = prettifyFExp fExp1 ++ " || " ++ prettifyFExp fExp2 ++ showType t
prettifyExp (Cons fExp1 fExp2 _)   = prettifyFExp fExp1 ++ " : " ++ prettifyFExp fExp2
prettifyExp (Not fExp (_, t))           = "!" ++ prettifyFExp fExp ++ showType t
prettifyExp (Neg fExp (_, t))           = "-" ++ prettifyFExp fExp ++ showType t
prettifyExp (Pos fExp (_, t))           = "+" ++ prettifyFExp fExp ++ showType t
prettifyExp (IntLit int (_, t))         = show int ++ showType t
prettifyExp (CharLit char (_, t))       = show char ++ showType t
prettifyExp (BoolLit bool (_, t))       = show bool ++ showType t
prettifyExp (Parenthesis fExp (_, t))   = "(" ++ prettifyFExp fExp ++ ")" ++ showType t
prettifyExp (ExpFunCall funCall _) = prettifyFunCall funCall
prettifyExp (EmptyList (_, t))          = "[]" ++ showType t

prettifyField :: Field (Range, E.Type) -> String
prettifyField (Hd _) = ".hd"
prettifyField (Tl _) = ".tl"

prettifyFunCall :: FunCall (Range, E.Type) -> String
prettifyFunCall (FunCall idn fExps (_, t)) = prettifyId idn ++ "(" ++ intercalate ", " (map prettifyFExp fExps) ++ ")" ++ showType t
prettifyFunCall (FunCallExp fExp fExps (_, t)) = prettifyFExp fExp ++ "(" ++ intercalate ", " (map prettifyFExp fExps) ++ ")" ++ showType t

prettifyId :: Id (Range, E.Type) -> String
prettifyId (Id idn (_, t)) = idn ++ showType t
