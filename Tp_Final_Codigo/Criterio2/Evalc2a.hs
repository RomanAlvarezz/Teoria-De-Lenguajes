module Evalc2a (eval) where

import AST2

type TupInt = (Integer, Integer)

data Valor = VInt Integer | VTup TupInt deriving (Show, Eq)
-- Estados
type State = [(Variable, Valor)]

-- Estado nulo
initState :: State
initState = []

--lookfor :: Variable -> State -> Valor
lookfor :: Variable -> State -> Valor
lookfor v [] = error ("Variable no definida: " ++ v)
lookfor v ((x,val):xs) = if v == x then val else lookfor v xs

--update :: Variable -> Integer -> State -> State
update :: Variable -> Valor -> State -> State
update var val [] = [(var, val)]
update var val ((x,v):xs) = if var == x then (x, val):xs else (x, v) : update var val xs

-- Evalua un programa en el estado nulo
-- p seria el AST generado por el parser
eval :: Comm -> State
eval p = evalComm p initState

-- Evalua un comando en un estado dado
evalComm :: Comm -> State -> State
evalComm Skip s = s
evalComm (Let var expInt) s = let n = evalIntExp expInt s
                              in evalComm Skip (update var (VInt n) s)
evalComm (LetTup var intTup) s = let t = evalTup intTup s 
                                 in update var (VTup t) s
evalComm (Seq Skip c1) s = evalComm c1 s
evalComm (Seq c0 c1) s = let s' = evalComm c0 s
                                  in evalComm (Seq Skip c1) s'
evalComm (Cond b c0 c1) s = if (evalBoolExp b s )
                            then evalComm c0 s
                            else evalComm c1 s
evalComm (Repeat c b) s = evalComm (Seq c (Cond b Skip (Repeat c b))) s

evalComm (ForIn v intTup c) s = let (n1,n2) = evalTup intTup s
                                in if n1 > n2 
                                    then evalComm Skip s 
                                    else evalComm (Seq (Let v (Const n1)) (Seq c (ForIn v (Tup (Const (n1 + 1)) (Const n2)) c))) s


-- Evalua una expresion entera
evalIntExp :: IntExp -> State -> Integer
evalIntExp (Const valor) estado = valor
evalIntExp (Var variable) estado = case lookfor variable estado of
                                        VInt n -> n 
                                        _      -> error ("Variable " ++ variable ++ " no es un entero")
evalIntExp (UMinus expInt) estado = negate (evalIntExp expInt estado)
evalIntExp (Plus exp1 exp2) estado = let v1 = evalIntExp exp1 estado
                                         v2 = evalIntExp exp2 estado
                                         in  v1 + v2

evalIntExp (Minus exp1 exp2) estado = let v1 = evalIntExp exp1 estado
                                          v2 = evalIntExp exp2 estado
                                          in v1 - v2
evalIntExp (Times exp1 exp2) estado = let v1 = evalIntExp exp1 estado
                                          v2 = evalIntExp exp2 estado
                                          in v1 * v2
evalIntExp (Div exp1 exp2) estado = let v1 = evalIntExp exp1 estado
                                        v2 = evalIntExp exp2 estado
                                        in div v1 v2
evalIntExp (Fst t) s = let (n1, _) = evalTup t s in n1
evalIntExp (Snd t) s = let (_, n2) = evalTup t s in n2

-- Evalua tuplas
evalTup :: IntTup -> State -> TupInt
evalTup (Tup e1 e2) s = (evalIntExp e1 s, evalIntExp e2 s)
evalTup (Swp t) s = let (a,b) = evalTup t s in (b,a)
evalTup (VarTup t) s = case lookfor t s of
                            VTup t' -> t'
                            _      -> error ("Variable " ++ t ++ " no es una tupla")


-- Evalua una expresion entera
evalBoolExp :: BoolExp -> State -> Bool
evalBoolExp BTrue estado = True
evalBoolExp BFalse estado = False
evalBoolExp (Eq exp1 exp2) estado = let v1 = evalIntExp exp1 estado
                                        v2 = evalIntExp exp2 estado
                                        in v1 == v2

evalBoolExp (Lt exp1 exp2) estado = let v1 = evalIntExp exp1 estado
                                        v2 = evalIntExp exp2 estado
                                        in v1 < v2

evalBoolExp (Gt exp1 exp2) estado = let v1 = evalIntExp exp1 estado
                                        v2 = evalIntExp exp2 estado
                                        in v1 > v2

evalBoolExp (And exp1 exp2) estado = let v1 = evalBoolExp exp1 estado
                                         v2 = evalBoolExp exp2 estado
                                     in v1 && v2

evalBoolExp (Or exp1 exp2) estado = let v1 = evalBoolExp exp1 estado
                                        v2 = evalBoolExp exp2 estado
                                    in v1 || v2
evalBoolExp (Not exp1) estado = not (evalBoolExp exp1 estado)
