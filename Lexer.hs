module Lexer where 

import Data.Char (isDigit, isSpace, isAlpha, isAlphaNum)

type Id = String

data Token = TokNum Int 
           | TokTrue
           | TokFalse
           | TokVar Id
           | TokSum
           | TokSub
           | TokMult
           | TokAnd
           | TokOr
           | TokNot
           | TokEqual
           | TokLt
           | TokGt
           | TokIf
           | TokThen
           | TokElse
           | TokLet
           | TokIn
           | TokAssign
           | TokLam
           | TokDot
           | TokColon
           | TokArrow
           | TokTInt
           | TokTBool
           | TokNil
           | TokCons
           | TokHead
           | TokTail
           | TokIsNil
           | TokOpenBracket
           | TokCloseBracket
           | TokOpenPar
           | TokClosePar
           deriving (Show, Eq)

data Expr = Num Int 
          | Boolean Bool
          | Sum Expr Expr 
          | Sub Expr Expr 
          | Mult Expr Expr 
          | And Expr Expr 
          | Or Expr Expr 
          | Not Expr 
          | Equal Expr Expr 
          | Lt Expr Expr 
          | Gt Expr Expr 
          | If Expr Expr Expr 
          | Var Id 
          | Lam Id Ty Expr
          | App Expr Expr 
          | Let Id Expr Expr 
          | Nil Ty                -- lista vazia com o tipo dos elementos: nil[Int]
          | Cons Expr Expr        -- e1 :: e2
          | IsNil Expr 
          | Head Expr 
          | Tail Expr 
          deriving (Show, Eq)

data Ty = TInt 
        | TBool 
        | TFun Ty Ty
        | TList Ty
        deriving (Show, Eq)

lexer :: String -> [Token]
lexer [] = []
lexer ('-':'-':cs) = lexer (dropWhile (/= '\n') cs)   -- comentario de linha
lexer ('&':'&':cs) = TokAnd : lexer cs
lexer ('|':'|':cs) = TokOr : lexer cs
lexer ('=':'=':cs) = TokEqual : lexer cs
lexer ('-':'>':cs) = TokArrow : lexer cs
lexer ('=':cs) = TokAssign : lexer cs
lexer ('\\':cs) = TokLam : lexer cs
lexer ('.':cs) = TokDot : lexer cs
lexer (':':':':cs) = TokCons : lexer cs
lexer (':':cs) = TokColon : lexer cs
lexer ('[':cs) = TokOpenBracket : lexer cs
lexer (']':cs) = TokCloseBracket : lexer cs
lexer ('+':cs) = TokSum : lexer cs 
lexer ('-':cs) = TokSub : lexer cs 
lexer ('*':cs) = TokMult : lexer cs
lexer ('<':cs) = TokLt : lexer cs
lexer ('>':cs) = TokGt : lexer cs
lexer ('(':cs) = TokOpenPar : lexer cs
lexer (')':cs) = TokClosePar : lexer cs
lexer (c:cs) | isSpace c = lexer cs 
             | isDigit c = lexNum (c:cs)
             | isAlpha c = lexKw (c:cs)
             | otherwise = error ("Erro lexico: caracter invalido '" ++ [c] ++ "'")

lexNum :: String -> [Token]
lexNum cs = case span isDigit cs of 
              (numStr, rest) -> TokNum (read numStr) : lexer rest 

-- Le uma palavra e decide se e uma palavra reservada ou um identificador
lexKw :: String -> [Token]
lexKw cs = case span isIdChar cs of 
             ("true", rest)  -> TokTrue : lexer rest 
             ("false", rest) -> TokFalse : lexer rest 
             ("not", rest)   -> TokNot : lexer rest 
             ("if", rest)    -> TokIf : lexer rest 
             ("then", rest)  -> TokThen : lexer rest 
             ("else", rest)  -> TokElse : lexer rest 
             ("let", rest)   -> TokLet : lexer rest 
             ("in", rest)    -> TokIn : lexer rest 
             ("nil", rest)   -> TokNil : lexer rest 
             ("head", rest)  -> TokHead : lexer rest 
             ("tail", rest)  -> TokTail : lexer rest 
             ("isnil", rest) -> TokIsNil : lexer rest 
             ("Int", rest)   -> TokTInt : lexer rest 
             ("Bool", rest)  -> TokTBool : lexer rest 
             (var, rest)     -> TokVar var : lexer rest 
  where isIdChar c = isAlphaNum c || c == '_'
