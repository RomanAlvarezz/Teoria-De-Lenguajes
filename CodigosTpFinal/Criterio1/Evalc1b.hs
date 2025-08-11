-- Este evaluador es un intento fallido
module Evalc1b (eval) where
-- En este eval se usa el criterio 1 donde si se hace "x:=(1+1,45,32,66)" en x se guarda 2. Esta es la version B.
import AST

-- Estados
type State = [(Variable,Integer)]

-- Estado nulo
initState :: State
initState = []

-- Busca el valor de una variable en un estado
-- Completar la definicion
lookfor :: Variable -> State -> Integer
lookfor var [] = error $ "La variable '" ++ var ++ "' NO ha sido encontrada" 
lookfor var ((x,y):xs)= if var == x then y
                                    else lookfor var xs

-- Cambia el valor de una variable en un estado
-- Completar la definicion
update :: Variable -> Integer -> State -> State
update var valor [] = [(var,valor)]
update var valor ((x,y):xs) = if var == x then (var,valor):xs
                                          else (x,y): update var valor xs

-- Evalua un programa en el estado nulo
-- p seria el AST generado por el parser
eval :: Comm -> State
eval p = evalComm p initState

-- Evalua un comando en un estado dado
-- Completar definicion
evalComm :: Comm -> State -> State
evalComm Skip s = s
--evalComm (Let var expInt) s = let n = evalIntExp expInt s
--                              in evalComm Skip (update var n s)

evalComm (Let var expInt) s = case evalIntExp expInt s of
                                   VInt n            -> evalComm Skip (update var n s)   
                                   (VTup (n:ns)) -> evalComm Skip (update var n s)  

evalComm (Seq Skip c1) s = evalComm c1 s
evalComm (Seq c0 c1) s = let s' = evalComm c0 s
                         in evalComm (Seq Skip c1) s'
evalComm (Cond b c0 c1) s = if (evalBoolExp b s )
                            then evalComm c0 s
                            else evalComm c1 s
evalComm (Repeat c b) s = evalComm (Seq c (Cond b Skip (Repeat c b))) s
evalComm (ForIn v expInt1 expInt2 c) s = let VInt n1 = evalIntExp expInt1 s
                                             VInt n2 = evalIntExp expInt2 s
                                         in if n1 > n2 
                                               then evalComm Skip s 
                                               else evalComm (Seq (Let v (Const n1)) (Seq c (ForIn v (Const (n1 + 1)) expInt2 c))) s


-- Evalua una expresion entera
-- Completar definicion
data Valor = VTup [Integer] | VInt Integer

evalIntExp :: IntExp -> State -> Valor
evalIntExp (Const valor) estado = VInt valor
evalIntExp (Var variable) estado = VInt (lookfor variable estado)
evalIntExp (UMinus expInt) estado = let VInt valor = evalIntExp expInt estado
                                    in VInt (-valor)

-- Evaluar tuplas
evalIntExp (Tup xs) estado = VTup (map (\x -> let VInt v = evalIntExp x estado in v) xs)

-- Fst
evalIntExp (Fst exp) estado = case evalIntExp exp estado of
  VTup (x:_:[]) -> VInt x
  _ -> error "Fst solo se aplica a tuplas de 2 elementos"

-- Snd
evalIntExp (Snd exp) estado = case evalIntExp exp estado of
  VTup (_:y:[]) -> VInt y
  _ -> error "Snd solo se aplica a tuplas de 2 elementos"

-- Swap
evalIntExp (Swap exp) estado = case evalIntExp exp estado of
  VTup (x:y:[]) -> VTup [y, x]
  _ -> error "Swap solo se aplica a tuplas de 2 elementos"

evalIntExp (Plus exp1 exp2) estado = let VInt v1 = evalIntExp exp1 estado
                                         VInt v2 = evalIntExp exp2 estado
                                         in VInt (v1 + v2)

evalIntExp (Minus exp1 exp2) estado = let VInt v1 = evalIntExp exp1 estado
                                          VInt v2 = evalIntExp exp2 estado
                                          in VInt (v1 - v2)
evalIntExp (Times exp1 exp2) estado = let VInt v1 = evalIntExp exp1 estado
                                          VInt v2 = evalIntExp exp2 estado
                                          in VInt (v1 * v2)
evalIntExp (Div exp1 exp2) estado = let VInt v1 = evalIntExp exp1 estado
                                        VInt v2 = evalIntExp exp2 estado
                                        in VInt (div v1 v2)


-- Evalua una expresion entera
-- Completar definicion
evalBoolExp :: BoolExp -> State -> Bool
evalBoolExp BTrue estado = True
evalBoolExp BFalse estado = False
evalBoolExp (Eq exp1 exp2) estado = let VInt v1 = evalIntExp exp1 estado
                                        VInt v2 = evalIntExp exp2 estado
                                        in v1 == v2

evalBoolExp (Lt exp1 exp2) estado = let VInt v1 = evalIntExp exp1 estado
                                        VInt v2 = evalIntExp exp2 estado
                                        in v1 < v2

evalBoolExp (Gt exp1 exp2) estado = let VInt v1 = evalIntExp exp1 estado
                                        VInt v2 = evalIntExp exp2 estado
                                        in v1 > v2

evalBoolExp (And exp1 exp2) estado = let v1 = evalBoolExp exp1 estado
                                         v2 = evalBoolExp exp2 estado
                                         in v1 && v2

evalBoolExp (Or exp1 exp2) estado =
  let b1 = evalBoolExp exp1 estado
      b2 = evalBoolExp exp2 estado
  in b1 || b2
evalBoolExp (Not exp1) estado = not (evalBoolExp exp1 estado)