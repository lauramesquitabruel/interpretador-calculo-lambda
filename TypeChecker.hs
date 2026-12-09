module TypeChecker where 

import Lexer

type Ctx = [(Id, Ty)]

lookupType :: Id -> Ctx -> Either String Ty 
lookupType x ctx = case lookup x ctx of 
  Just t -> Right t 
  Nothing -> Left $ "Variável não declarada " ++ x 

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
                      ++ show tIn ++ " Recebido: " ++ show tArg 
      _ -> Left "Erro: Tentativa de aplicar algo que não é função."  
inferType ctx (Sum e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TInt 
      else Left "Erro: Soma exige dois inteiros"
inferType ctx (Sub e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TInt 
      else Left "Erro: Subtração exige dois inteiros"
inferType ctx (Mult e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TInt 
      else Left "Erro: Multiplicação exige dois inteiros"
inferType ctx (And e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TBool && t2 == TBool 
      then Right TBool 
      else Left "Erro: '&&' exige dois booleanos"
inferType ctx (Or e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    if t1 == TBool && t2 == TBool 
      then Right TBool 
      else Left "Erro: '||' exige dois booleanos"
inferType ctx (Not e) = do 
    t <- inferType ctx e 
    if t == TBool 
      then Right TBool 
      else Left "Erro: 'not' exige um booleano"
inferType ctx (Equal e1 e2) = do 
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TBool 
      else Left "Erro: Comparação exige dois inteiros"
inferType ctx (Lt e1 e2) = do 
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TBool 
      else Left "Erro: '<' exige dois inteiros"
inferType ctx (Gt e1 e2) = do 
    t1 <- inferType ctx e1
    t2 <- inferType ctx e2 
    if t1 == TInt && t2 == TInt 
      then Right TBool 
      else Left "Erro: '>' exige dois inteiros"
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
inferType _ (Nil t) = Right (TList t) 
inferType ctx (Cons e1 e2) = do 
    t1 <- inferType ctx e1 
    t2 <- inferType ctx e2 
    case t2 of 
      (TList tElem) -> 
        if t1 == tElem 
          then Right (TList tElem) 
          else Left $ "Erro: elemento do tipo " ++ show t1 
                      ++ " não pode entrar em lista de " ++ show tElem 
      _ -> Left "Erro: o lado direito de '::' deve ser uma lista"
inferType ctx (IsNil e) = do 
    t <- inferType ctx e 
    case t of 
      (TList _) -> Right TBool 
      _ -> Left "Erro: 'isnil' exige uma lista"
inferType ctx (Head e) = do 
    t <- inferType ctx e 
    case t of 
      (TList tElem) -> Right tElem 
      _ -> Left "Erro: 'head' exige uma lista"
inferType ctx (Tail e) = do 
    t <- inferType ctx e 
    case t of 
      (TList tElem) -> Right (TList tElem) 
      _ -> Left "Erro: 'tail' exige uma lista"

typecheck :: Expr -> Expr 
typecheck e = case inferType [] e of 
                Right _  -> e 
                Left err -> error ("Type error: " ++ err)
