module TypeChecker where 

import Lexer

type Ctx = [(Id, Ty)]

prettyTy :: Ty -> String
prettyTy TInt = "Int"
prettyTy TBool = "Bool"
prettyTy (TFun t1 t2) = "(" ++ prettyTy t1 ++ " -> " ++ prettyTy t2 ++ ")"
prettyTy (TList t) = "[" ++ prettyTy t ++ "]"

lookupType :: Id -> Ctx -> Either String Ty 
lookupType x ctx = case lookup x ctx of 
  Just t -> Right t 
  Nothing -> Left $ "Variável não declarada " ++ x 

-- Operadores que recebem dois inteiros e devolvem inteiro
inferArith :: String -> Ctx -> Expr -> Expr -> Either String Ty
inferArith op ctx e1 e2 = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TInt 
      else Left ("Erro: " ++ op ++ " exige dois inteiros")

-- Operadores que recebem dois inteiros e devolvem booleano
inferRel :: String -> Ctx -> Expr -> Expr -> Either String Ty
inferRel op ctx e1 e2 = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TBool 
      else Left ("Erro: " ++ op ++ " exige dois inteiros")

-- Operadores que recebem dois booleanos e devolvem booleano
inferLogic :: String -> Ctx -> Expr -> Expr -> Either String Ty
inferLogic op ctx e1 e2 = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TBool && t2 == TBool 
      then Right TBool 
      else Left ("Erro: " ++ op ++ " exige dois booleanos")

inferType :: Ctx -> Expr -> Either String Ty 
inferType _ (Num _) = Right TInt 
inferType _ (Boolean _) = Right TBool 
inferType ctx (Var x) = lookupType x ctx 
inferType ctx (Lam x tArg body) = do
  let ctx' = (x, tArg) : ctx 
  tBody <- inferType ctx' body 
  return (TFun tArg tBody)
inferType ctx (App e1 e2) = do 
    tFun <- inferType ctx e1 
    tArg <- inferType ctx e2 
    case tFun of 
      (TFun tIn tOut) -> 
        if tIn == tArg 
          then Right tOut 
          else Left $ "Tipo de argumento incorreto. Esperado: " 
                      ++ prettyTy tIn ++ " Recebido: " ++ prettyTy tArg 
      _ -> Left "Erro: Tentativa de aplicar algo que não é função."  
inferType ctx (Sum e1 e2) = inferArith "a soma" ctx e1 e2
inferType ctx (Sub e1 e2) = inferArith "a subtração" ctx e1 e2
inferType ctx (Mult e1 e2) = inferArith "a multiplicação" ctx e1 e2
inferType ctx (Equal e1 e2) = do 
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2 
    if t1 == t2 && (t1 == TInt || t1 == TBool)
      then Right TBool 
      else Left "Erro: Igualdade exige dois inteiros ou dois booleanos"
inferType ctx (Less e1 e2) = inferRel "'<'" ctx e1 e2
inferType ctx (Greater e1 e2) = inferRel "'>'" ctx e1 e2
inferType ctx (And e1 e2) = inferLogic "'&&'" ctx e1 e2
inferType ctx (Or e1 e2) = inferLogic "'||'" ctx e1 e2
inferType ctx (Not e) = do 
    t <- inferType ctx e 
    if t == TBool 
      then Right TBool 
      else Left "Erro: '!' exige um booleano"
inferType ctx (If e1 e2 e3) = do 
    tCond <- inferType ctx e1 
    tThen <- inferType ctx e2 
    tElse <- inferType ctx e3 
    if tCond /= TBool 
      then Left "Erro: a condição do 'if' deve ser Booleana"
      else if tThen /= tElse 
             then Left "Erro: Ramos do 'if' devem ter o mesmo tipo"
             else Right tThen 
inferType ctx (Let x e1 e2) = do 
    t1 <- inferType ctx e1 
    inferType ((x, t1) : ctx) e2

-- Listas
inferType _ (Nil t) = Right (TList t)
inferType ctx (Cons e1 e2) = do 
    tHead <- inferType ctx e1 
    tTail <- inferType ctx e2 
    if tTail == TList tHead 
      then Right tTail 
      else Left $ "Erro: '::' exige uma lista de elementos do mesmo tipo. Esperado: " 
                  ++ prettyTy (TList tHead) ++ " Recebido: " ++ prettyTy tTail
inferType ctx (Head e) = do 
    t <- inferType ctx e 
    case t of 
      TList tElem -> Right tElem
      _ -> Left "Erro: 'head' exige uma lista"
inferType ctx (Tail e) = do 
    t <- inferType ctx e 
    case t of 
      TList tElem -> Right (TList tElem)
      _ -> Left "Erro: 'tail' exige uma lista"
inferType ctx (IsNil e) = do 
    t <- inferType ctx e 
    case t of 
      TList _ -> Right TBool
      _ -> Left "Erro: 'isnil' exige uma lista"

typecheck :: Expr -> Expr 
typecheck e = case inferType [] e of 
                Right _  -> e 
                Left err -> error ("Type error: " ++ err)
