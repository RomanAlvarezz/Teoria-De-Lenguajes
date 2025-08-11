module Eval (eval) where
-- En este eval se usa el criterio 1 donde si se hace "x:=(1+1,45,32,66)" en x se guarda 2. 
-- Esta es la version A.
import AST

-- Estados
type State = [(Variable,Integer)]

-- Estado nulo
initState :: State
initState = []

-- Busca el valor de una variable en un estado
-- Completar la definicion
lookfor :: Variable -> State -> Integer
lookfor var ((x,y):xs)= if var == x then y
                                    else lookfor var xs
lookfor var [] = error ("Variable no encontrada: " ++ var)


-- Cambia el valor de una variable en un estado
-- Completar la definicion
update :: Variable -> Integer -> State -> State
update var valor [] = [(var,valor)]
update var valor ((x,y):xs) = if var == x then (var,valor):xs
                                          else (x,y): update var valor xs

deleteParams :: [Variable] -> State -> State
deleteParams _ [] = []
deleteParams params ((var,val):estado) = if elem var params 
                                         then deleteParams params estado 
                                         else ((var,val):(deleteParams params estado ))

-- Evalua un programa en el estado nulo
-- p seria el AST generado por el parser
eval :: Comm -> State
eval p = garbageCollector (evalComm p initState)


garbageCollector :: State -> State 
garbageCollector [] = []
garbageCollector ((var,val):estado) = if var == "__ret" 
                                      then garbageCollector estado
                                      else (var,val):(garbageCollector estado) 


-- Evalua un comando en un estado dado
-- Completar definicion
evalComm :: Comm -> State -> State
evalComm Skip s = s
evalComm (Let var expInt) s = let n = evalIntExp expInt s
                              in evalComm Skip (update var n s)
evalComm (Seq Skip c1) s = evalComm c1 s
evalComm (Seq c0 c1) s = let s' = evalComm c0 s
                                  in evalComm (Seq Skip c1) s'
-- Esta linea sirve para borrar todas las variables que fueron creadas a partir de los parametros de una funcion, 
-- sirve para que no haya probelmas entre los parametros de las funciones y las variables globales que tengan al 
-- mismo nombre.
evalComm (CleanVars params) s = deleteParams params s
evalComm (Cond b c0 c1) s = if (evalBoolExp b s )
                            then evalComm c0 s
                            else evalComm c1 s
evalComm (Repeat c b) s = evalComm (Seq c (Cond b Skip (Repeat c b))) s
evalComm (ForIn v expInt1 expInt2 c) s = let n1 = evalIntExp expInt1 s
                                             n2 = evalIntExp expInt2 s
                                         in if n1 > n2 
                                               then evalComm Skip s 
                                               else evalComm (Seq (Let v (Const n1)) (Seq c (ForIn v (Const (n1 + 1)) expInt2 c))) s


-- Evalua una expresion entera
-- Completar definicion
evalIntExp :: IntExp -> State -> Integer
evalIntExp (Const valor) estado = valor
evalIntExp (Var variable) estado = lookfor variable estado
evalIntExp (UMinus expInt) estado = let valor = evalIntExp expInt estado
                                    in (-valor)
--evalIntExp (Tup []) estado = error "Tupla vacía no permitida"
--evalIntExp (Tup (x:_)) estado = evalIntExp x estado
--evalIntExp (Tup xs) estado = let ts = map (\x-> evalIntExp x estado) xs in head ts
{-
evalIntExp (Fst exp) estado =
  case exp of
    Tup [e1, e2] -> evalIntExp e1 estado
    _ -> error "Fst solo se aplica a tuplas de 2 elementos"

evalIntExp (Snd exp) estado =
  case exp of
    Tup [e1, e2] -> evalIntExp e2 estado
    _ -> error "Snd solo se aplica a tuplas de 2 elementos"

evalIntExp (Swap exp) estado =
  case exp of
    Tup [e1, e2] -> evalIntExp (Tup [e2, e1]) estado
    _ -> error "Swap solo se aplica a tuplas de 2 elementos"
-}
evalIntExp (Tup (x:xs)) estado =
  let _ = map (\e -> evalIntExp e estado) xs -- fuerza evaluación de los otros elementos
  in evalIntExp x estado

evalIntExp (Fst exp) estado =
  case exp of
    Tup [a, b] -> evalIntExp a estado
    Swap (Tup [a, b]) -> evalIntExp b estado
    _ -> error "Fst solo se aplica a tuplas de 2 elementos"

evalIntExp (Snd exp) estado =
  case exp of
    Tup [a, b] -> evalIntExp b estado
    Swap (Tup [a, b]) -> evalIntExp a estado
    _ -> error "Snd solo se aplica a tuplas de 2 elementos"

evalIntExp (Swap exp) estado =
  case exp of
    Tup [a, b] -> evalIntExp (Tup [b, a]) estado
    _ -> error "Swap solo se aplica a tuplas de 2 elementos"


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
