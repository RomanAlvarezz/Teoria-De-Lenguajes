module Eval2 (eval) where
-- No permite tuplas anidadas
-- Si hago x:=(1,2,3,4) en x se guarda solo 1
-- No se puede aplicar fst,snd y sap a tuplas de mas de dos elemento
import AST

-- Estados
type State = [(Variable,Integer)]

-- Estado nulo
initState :: State
initState = []

-- Busca el valor de una variable en un estado
lookfor :: Variable -> State -> Integer
lookfor var ((x,y):xs) = if var == x then y else lookfor var xs

-- Cambia el valor de una variable en un estado
update :: Variable -> Integer -> State -> State
update var valor [] = [(var, valor)]
update var valor ((x,y):xs) = if var == x then (var, valor) : xs
                                         else (x, y) : update var valor xs

-- Evalua un programa en el estado nulo
eval :: Comm -> State
eval p = evalComm p initState

-- Evalua un comando en un estado dado
evalComm :: Comm -> State -> State
evalComm Skip s = s

-- LET extendido para considerar asignaciones de tuplas
evalComm (Let var expInt) s = case evalIntExp' expInt s of
    Left n        -> evalComm Skip (update var n s)        -- n es un entero
    Right (n:_)   -> evalComm Skip (update var n s)        -- tomamos el primer elemento de la tupla
    Right []      -> error "No se puede asignar una tupla vacía a una variable"

-- Secuencia
evalComm (Seq Skip c1) s = evalComm c1 s
evalComm (Seq c0 c1) s = let s' = evalComm c0 s
                         in evalComm (Seq Skip c1) s'

-- Condicional
evalComm (Cond b c0 c1) s =
  if evalBoolExp b s then evalComm c0 s else evalComm c1 s

-- Repetición
evalComm (Repeat c b) s = evalComm (Seq c (Cond b Skip (Repeat c b))) s

-- ForIn (caso base y recursivo)
evalComm (ForIn var e1 e2 c) s =
  let n1 = evalIntExp e1 s
      n2 = evalIntExp e2 s
  in if n1 > n2
        then s  -- corresponde a Skip
        else
            let s'  = evalComm (Let var (Const n1)) s
                s'' = evalComm c s'
            in evalComm (ForIn var (Const (n1 + 1)) e2 c) s''

-- Evalua una expresion entera que puede devolver un entero o una tupla
evalIntExp' :: IntExp -> State -> Either Integer [Integer]
evalIntExp' (Const n) _ = Left n
evalIntExp' (Var v) s = Left (lookfor v s)
evalIntExp' (UMinus e) s = case evalIntExp' e s of
                             Left n -> Left (-n)
                             _      -> error "UMinus no se aplica a tuplas"
evalIntExp' (Plus e1 e2) s = binOp (+) e1 e2 s
evalIntExp' (Minus e1 e2) s = binOp (-) e1 e2 s
evalIntExp' (Times e1 e2) s = binOp (*) e1 e2 s
evalIntExp' (Div e1 e2) s = binOp div e1 e2 s

-- Evaluación de tuplas
evalIntExp' (Tup es) s = Right (map (\e -> case evalIntExp' e s of
                                             Left n  -> n
                                             Right _ -> error "Tuplas anidadas no permitidas en este evaluador") es)

-- Fst: solo válido para tuplas de 2 elementos
evalIntExp' (Fst e) s = case evalIntExp' e s of
                          Right [x, _] -> Left x
                          _            -> error "Fst solo se aplica a tuplas de 2 elementos"

-- Snd: solo válido para tuplas de 2 elementos
evalIntExp' (Snd e) s = case evalIntExp' e s of
                          Right [_, y] -> Left y
                          _            -> error "Snd solo se aplica a tuplas de 2 elementos"

-- Swap: solo válido para tuplas de 2 elementos
evalIntExp' (Swap e) s = case evalIntExp' e s of
                           Right [x, y] -> Right [y, x]
                           _            -> error "Swap solo se aplica a tuplas de 2 elementos"

-- FuncCall (no implementado en este evaluador)
evalIntExp' (FuncCall _ _) _ = error "FuncCall no está implementado en este evaluador"

-- Auxiliar para operaciones binarias sobre IntExp que devuelven enteros
binOp :: (Integer -> Integer -> Integer) -> IntExp -> IntExp -> State -> Either Integer [Integer]
binOp op e1 e2 s =
  case (evalIntExp' e1 s, evalIntExp' e2 s) of
    (Left n1, Left n2) -> Left (op n1 n2)
    _                  -> error "Operación aritmética entre tuplas no permitida"

-- Evalua una expresión entera **que se supone da entero**
evalIntExp :: IntExp -> State -> Integer
evalIntExp e s = case evalIntExp' e s of
                   Left n -> n
                   _      -> error "Se esperaba una expresión entera, pero se recibió una tupla"

-- Evalua una expresión booleana
evalBoolExp :: BoolExp -> State -> Bool
evalBoolExp BTrue _ = True
evalBoolExp BFalse _ = False
evalBoolExp (Eq e1 e2) s = evalIntExp e1 s == evalIntExp e2 s
evalBoolExp (Lt e1 e2) s = evalIntExp e1 s <  evalIntExp e2 s
evalBoolExp (Gt e1 e2) s = evalIntExp e1 s >  evalIntExp e2 s
evalBoolExp (And b1 b2) s = evalBoolExp b1 s && evalBoolExp b2 s
evalBoolExp (Or b1 b2)  s = evalBoolExp b1 s || evalBoolExp b2 s
evalBoolExp (Not b)     s = not (evalBoolExp b s)