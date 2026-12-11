module Interpreter where

import Data.List (intercalate)
import Lexer

-- Valores: resultados finais da avaliacao
isValue :: Expr -> Bool
isValue (Num _) = True
isValue (Boolean _) = True
isValue (Lam _ _ _) = True
isValue (Nil _) = True
isValue (Cons e1 e2) = isValue e1 && isValue e2
isValue _ = False

subst :: Expr -> Id -> Expr -> Expr 
subst (Var y) x v 
  | x == y    = v 
  | otherwise = Var y
subst (App e1 e2) x v = App (subst e1 x v) (subst e2 x v) 
subst (Lam y t body) x v 
  | x == y = Lam y t body 
  | otherwise = Lam y t (subst body x v)
subst (Let y e1 e2) x v 
  | x == y    = Let y (subst e1 x v) e2
  | otherwise = Let y (subst e1 x v) (subst e2 x v)
subst (Sum e1 e2) x v = Sum (subst e1 x v) (subst e2 x v)
subst (Sub e1 e2) x v = Sub (subst e1 x v) (subst e2 x v)
subst (Mult e1 e2) x v = Mult (subst e1 x v) (subst e2 x v)
subst (Equal e1 e2) x v = Equal (subst e1 x v) (subst e2 x v)
subst (Less e1 e2) x v = Less (subst e1 x v) (subst e2 x v)
subst (Greater e1 e2) x v = Greater (subst e1 x v) (subst e2 x v)
subst (And e1 e2) x v = And (subst e1 x v) (subst e2 x v)
subst (Or e1 e2) x v = Or (subst e1 x v) (subst e2 x v)
subst (Not e) x v = Not (subst e x v)
subst (If e1 e2 e3) x v = If (subst e1 x v) (subst e2 x v) (subst e3 x v)
subst (Cons e1 e2) x v = Cons (subst e1 x v) (subst e2 x v)
subst (Head e) x v = Head (subst e x v)
subst (Tail e) x v = Tail (subst e x v)
subst (IsNil e) x v = IsNil (subst e x v)
subst e _ _ = e 

-- Um passo de avaliacao (small-step, chamada por valor)
step :: Expr -> Expr 
-- Aritmeticos
step (Sum (Num n1) (Num n2)) = Num (n1 + n2)
step (Sum (Num n1) e2) = Sum (Num n1) (step e2)
step (Sum e1 e2) = Sum (step e1) e2 
step (Sub (Num n1) (Num n2)) = Num (n1 - n2)
step (Sub (Num n1) e2) = Sub (Num n1) (step e2)
step (Sub e1 e2) = Sub (step e1) e2 
step (Mult (Num n1) (Num n2)) = Num (n1 * n2)
step (Mult (Num n1) e2) = Mult (Num n1) (step e2)
step (Mult e1 e2) = Mult (step e1) e2 
-- Relacionais
step (Equal (Num n1) (Num n2)) = Boolean (n1 == n2)
step (Equal (Boolean b1) (Boolean b2)) = Boolean (b1 == b2)
step (Equal e1 e2) 
  | isValue e1 = Equal e1 (step e2)
  | otherwise  = Equal (step e1) e2
step (Less (Num n1) (Num n2)) = Boolean (n1 < n2)
step (Less (Num n1) e2) = Less (Num n1) (step e2)
step (Less e1 e2) = Less (step e1) e2
step (Greater (Num n1) (Num n2)) = Boolean (n1 > n2)
step (Greater (Num n1) e2) = Greater (Num n1) (step e2)
step (Greater e1 e2) = Greater (step e1) e2
-- Booleanos
step (And (Boolean True) e2) = e2
step (And (Boolean False) _) = Boolean False
step (And e1 e2) = And (step e1) e2
step (Or (Boolean True) _) = Boolean True
step (Or (Boolean False) e2) = e2
step (Or e1 e2) = Or (step e1) e2
step (Not (Boolean b)) = Boolean (not b)
step (Not e) = Not (step e)
step (If (Boolean True) e2 _) = e2
step (If (Boolean False) _ e3) = e3
step (If e1 e2 e3) = If (step e1) e2 e3
-- Lambda e let
step (App (Lam x t body) arg) 
  | isValue arg = subst body x arg
  | otherwise   = App (Lam x t body) (step arg)
step (App e1 e2) = App (step e1) e2
step (Let x e1 e2)
  | isValue e1 = subst e2 x e1
  | otherwise  = Let x (step e1) e2
-- Listas
step (Cons e1 e2)
  | not (isValue e1) = Cons (step e1) e2
  | otherwise        = Cons e1 (step e2)
step (Head (Cons v1 v2)) | isValue v1 && isValue v2 = v1
step (Head (Nil _)) = error "Erro de execucao: head de lista vazia"
step (Head e) = Head (step e)
step (Tail (Cons v1 v2)) | isValue v1 && isValue v2 = v2
step (Tail (Nil _)) = error "Erro de execucao: tail de lista vazia"
step (Tail e) = Tail (step e)
step (IsNil (Nil _)) = Boolean True
step (IsNil (Cons v1 v2)) | isValue v1 && isValue v2 = Boolean False
step (IsNil e) = IsNil (step e)
step e = e 

execute :: Expr -> [Expr]
execute e | step e == e = [e] 
          | otherwise   = e : execute (step e) 

-- Avalia ate chegar a um valor
eval :: Expr -> Expr
eval = last . execute

-- Mostra um valor de forma legivel
pretty :: Expr -> String
pretty (Num n) = show n
pretty (Boolean b) = if b then "true" else "false"
pretty (Lam x _ _) = "<funcao \\" ++ x ++ ">"
pretty (Nil _) = "[]"
pretty l@(Cons _ _) = "[" ++ intercalate ", " (map pretty (listElems l)) ++ "]"
pretty e = show e

listElems :: Expr -> [Expr]
listElems (Cons h t) = h : listElems t
listElems _ = []
