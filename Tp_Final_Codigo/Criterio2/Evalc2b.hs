module Evalc2b (eval) where

import AST2

-- Estados
type TupInt = (Integer, Integer)
type State = ([(Variable, Integer)], [(Variable, TupInt)])

-- Estado vacío
initState :: State
initState = ([], [])

-- Buscar entero
lookforInt :: Variable -> State -> Integer
lookforInt v ([], _) = error ("Variable no definida (entero): " ++ v)
lookforInt v ((x, n):xs, tups) = if v == x then n else lookforInt v (xs, tups)

-- Buscar tupla
lookforTup :: Variable -> State -> TupInt
lookforTup v (_, []) = error ("Variable no definida (tupla): " ++ v)
lookforTup v (ints, (x, t):xs) = if v == x then t else lookforTup v (ints, xs)

-- Actualizar entero
updateInt :: Variable -> Integer -> State -> State
updateInt v n (ints, tups) = (updInt v n ints, tups)
updInt v n [] = [(v,n)]
updInt v n ((x, val):xs) = if v == x then (v,n):xs else (x,val):updInt v n xs

-- Actualizar tupla
updateTup :: Variable -> TupInt -> State -> State
updateTup v t (ints, tups) = (ints, updTup v t tups)
updTup v t [] = [(v,t)]
updTup v t ((x, val):xs) = if v == x then (v,t):xs else (x,val):updTup v t xs

-- Evalua un programa en el estado nulo
-- p seria el AST generado por el parser
eval :: Comm -> State
eval p = evalComm p initState

-- Evalua un comando en un estado dado
evalComm :: Comm -> State -> State
evalComm Skip s = s
evalComm (Let var expInt) s = let n = evalIntExp expInt s
                              in evalComm Skip (updateInt var n s)
evalComm (LetTup var tup) s = let t = evalTup tup s
                              in updateTup var t s
evalComm (Seq Skip c1) s = evalComm c1 s
evalComm (Seq c0 c1) s = let s' = evalComm c0 s
                                  in evalComm (Seq Skip c1) s'
evalComm (Cond b c0 c1) s = if (evalBoolExp b s )
                            then evalComm c0 s
                            else evalComm c1 s
evalComm (Repeat c b) s = evalComm (Seq c (Cond b Skip (Repeat c b))) s
evalComm (ForIn v tup c) s = let (n1,n2) = evalTup tup s
                             in if n1 > n2 
                                then evalComm Skip s 
                                else evalComm (Seq (Let v (Const n1)) (Seq c (ForIn v (Tup (Const (n1 + 1)) (Const n2)) c))) s



-- Evalua una expresion entera
evalIntExp :: IntExp -> State -> Integer
evalIntExp (Const valor) estado = valor
evalIntExp (Var variable) estado = lookforInt variable estado
evalIntExp (UMinus expInt) estado = let valor = evalIntExp expInt estado
                                    in (-valor)
evalIntExp (Plus exp1 exp2) estado = let valor1 = evalIntExp exp1 estado
                                         valor2 = evalIntExp exp2 estado
                                         in valor1 + valor2

evalIntExp (Minus exp1 exp2) estado = let valor1 = evalIntExp exp1 estado
                                          valor2 = evalIntExp exp2 estado
                                          in valor1 - valor2
evalIntExp (Times exp1 exp2) estado = let valor1 = evalIntExp exp1 estado
                                          valor2 = evalIntExp exp2 estado
                                          in valor1 * valor2
evalIntExp (Div exp1 exp2) estado = let valor1 = evalIntExp exp1 estado
                                        valor2 = evalIntExp exp2 estado
                                        in div valor1 valor2
evalIntExp (Fst t) s = let (a, _) = evalTup t s in a
evalIntExp (Snd t) s = let (_, b) = evalTup t s in b

-- Evalua Tuplas
evalTup :: IntTup -> State -> TupInt
evalTup (Tup e1 e2) s = (evalIntExp e1 s, evalIntExp e2 s)
evalTup (Swp t) s = let (a, b) = evalTup t s in (b, a)
evalTup (VarTup v) s = lookforTup v s

-- Evalua una expresion entera
-- Completar definicion
evalBoolExp :: BoolExp -> State -> Bool
evalBoolExp BTrue estado = True
evalBoolExp BFalse estado = False
evalBoolExp (Eq exp1 exp2) estado = let valor1 = evalIntExp exp1 estado
                                        valor2 = evalIntExp exp2 estado
                                        in valor1 == valor2

evalBoolExp (Lt exp1 exp2) estado = let valor1 = evalIntExp exp1 estado
                                        valor2 = evalIntExp exp2 estado
                                        in valor1 < valor2

evalBoolExp (Gt exp1 exp2) estado = let valor1 = evalIntExp exp1 estado
                                        valor2 = evalIntExp exp2 estado
                                        in valor1 > valor2

evalBoolExp (And exp1 exp2) estado = let valor1 = evalBoolExp exp1 estado
                                         valor2 = evalBoolExp exp2 estado
                                        in valor1 && valor2

evalBoolExp (Or exp1 exp2) estado = let valor1 = evalBoolExp exp1 estado
                                        valor2 = evalBoolExp exp2 estado
                                        in valor1 || valor2
evalBoolExp (Not exp1) estado = not (evalBoolExp exp1 estado)
