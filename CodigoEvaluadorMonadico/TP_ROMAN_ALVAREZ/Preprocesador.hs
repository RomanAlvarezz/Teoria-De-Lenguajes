module Preprocesador (preprocesar) where

import AST

--             (Nombre de la Funcion, (Parametros, Cuerpo, Expresión de retorno))
type FuncEnv = [(String, ([Variable], Comm, IntExp))]    

-- Preprocesador principal
preprocesar :: Comm -> Either String Comm
preprocesar ast = expandFuncCalls ast (generarFuncEnv ast)

-- Recolecta las funciones del AST
generarFuncEnv :: Comm -> FuncEnv 
generarFuncEnv (Seq c1 c2) = generarFuncEnv c1 ++ generarFuncEnv c2
generarFuncEnv (FuncDef nombre params cuerpo retorno) = [(nombre, (params, cuerpo, retorno))]
generarFuncEnv _ = []

-- Busca una función por nombre en el entorno
buscarFunc :: String -> FuncEnv -> Either String ([Variable], Comm, IntExp)
buscarFunc nombre [] = Left ("La función '" ++ nombre ++ "' no está definida.")
buscarFunc nombre ((nombre', restoFunc):env) = if nombre == nombre'
                                               then Right restoFunc
                                               else buscarFunc nombre env

-- Asigna parámetros a argumentos
asignarParametros :: [String] -> [IntExp] -> String -> Either String Comm
asignarParametros params args nombre = if length params == length args
                                       then Right (asignarParametros' params args)
                                       else Left ("Cantidad incorrecta de argumentos en la funcion " ++ nombre ++ ". Se esperaban " ++ show (length params) ++ " pero se recibieron " ++ show (length args))
              
asignarParametros' [] [] = Skip
asignarParametros' (p:params) (a:args) = Seq (Let p a) (asignarParametros' params args)

-- Expansión de llamadas a funciones
expandFuncCalls :: Comm -> FuncEnv -> Either String Comm
expandFuncCalls (Let var (FuncCall nombre args)) env = do
    (params, cuerpo, retorno) <- buscarFunc nombre env
    asigParams <- asignarParametros params args nombre
    cuerpo' <- expandFuncCalls cuerpo env
    return (Seq asigParams (Seq cuerpo' (Let var retorno)))

expandFuncCalls (Seq c1 c2) env = do
    c1' <- expandFuncCalls c1 env
    c2' <- expandFuncCalls c2 env
    return (Seq c1' c2')

expandFuncCalls (Cond b c1 c2) env = do
    c1' <- expandFuncCalls c1 env
    c2' <- expandFuncCalls c2 env
    return (Cond b c1' c2')

expandFuncCalls (Repeat c b) env = do
    c' <- expandFuncCalls c env
    return (Repeat c' b)

expandFuncCalls (ForIn v t c) env = do
    c' <- expandFuncCalls c env
    return (ForIn v t c')

expandFuncCalls c _ = Right c
