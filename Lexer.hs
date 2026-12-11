module Lexer where 

import Data.Char (isDigit, isSpace, isAlpha, isAlphaNum)

type Id = String

data Token = TokNum Int 
           | TokSum
           | TokSub
           | TokMult
           | TokOpenPar
           | TokClosePar
           | TokTrue
           | TokFalse
           | TokIf
           | TokThen
           | TokElse
           | TokEqual
           | TokLess
           | TokGreater
           | TokAnd
           | TokOr
           | TokNot
           | TokVar Id
           | TokLam
           | TokArrow
           | TokColon
           | TokLet
           | TokAssign
           | TokIn
           | TokTInt
           | TokTBool
           -- Listas
           | TokNil
           | TokCons
           | TokHead
           | TokTail
           | TokIsNil
           | TokOpenBr
           | TokCloseBr
           deriving (Show, Eq)

data Expr = Num Int 
          | Boolean Bool
          | Sum Expr Expr 
          | Sub Expr Expr
          | Mult Expr Expr 
          | Equal Expr Expr 
          | Less Expr Expr
          | Greater Expr Expr
          | And Expr Expr
          | Or Expr Expr
          | Not Expr
          | If Expr Expr Expr 
          | Var Id 
          | Lam Id Ty Expr
          | App Expr Expr 
          | Let Id Expr Expr
          -- Listas
          | Nil Ty              -- lista vazia, anotada com o tipo dos elementos
          | Cons Expr Expr      -- e1 :: e2
          | Head Expr           -- primeiro elemento
          | Tail Expr           -- resto da lista
          | IsNil Expr          -- testa se a lista e vazia
          deriving (Show, Eq)

data Ty = TInt 
        | TBool 
        | TFun Ty Ty
        | TList Ty
        deriving (Show, Eq)

lexer :: String -> [Token]
lexer [] = []
lexer ('-':'>':cs) = TokArrow : lexer cs
lexer ('-':cs) = TokSub : lexer cs
lexer ('+':cs) = TokSum : lexer cs 
lexer ('*':cs) = TokMult : lexer cs
lexer ('(':cs) = TokOpenPar : lexer cs
lexer (')':cs) = TokClosePar : lexer cs
lexer ('[':cs) = TokOpenBr : lexer cs
lexer (']':cs) = TokCloseBr : lexer cs
lexer (':':':':cs) = TokCons : lexer cs
lexer (':':cs) = TokColon : lexer cs
lexer ('=':'=':cs) = TokEqual : lexer cs
lexer ('=':cs) = TokAssign : lexer cs
lexer ('<':cs) = TokLess : lexer cs
lexer ('>':cs) = TokGreater : lexer cs
lexer ('&':'&':cs) = TokAnd : lexer cs
lexer ('|':'|':cs) = TokOr : lexer cs
lexer ('!':cs) = TokNot : lexer cs
lexer ('\\':cs) = TokLam : lexer cs
lexer (c:cs) | isSpace c = lexer cs 
             | isDigit c = lexNum (c:cs)
             | isAlpha c = lexWord (c:cs)
             | otherwise = error ("Erro lexico: caracter invalido '" ++ [c] ++ "'")

lexNum :: String -> [Token]
lexNum cs = case span isDigit cs of 
              (numStr, rest) -> TokNum (read numStr) : lexer rest 

lexWord :: String -> [Token]
lexWord cs = case span isAlphaNum cs of 
               ("true", rest)  -> TokTrue : lexer rest
               ("false", rest) -> TokFalse : lexer rest
               ("if", rest)    -> TokIf : lexer rest
               ("then", rest)  -> TokThen : lexer rest
               ("else", rest)  -> TokElse : lexer rest
               ("let", rest)   -> TokLet : lexer rest
               ("in", rest)    -> TokIn : lexer rest
               ("Int", rest)   -> TokTInt : lexer rest
               ("Bool", rest)  -> TokTBool : lexer rest
               ("nil", rest)   -> TokNil : lexer rest
               ("head", rest)  -> TokHead : lexer rest
               ("tail", rest)  -> TokTail : lexer rest
               ("isnil", rest) -> TokIsNil : lexer rest
               (var, rest)     -> TokVar var : lexer rest
