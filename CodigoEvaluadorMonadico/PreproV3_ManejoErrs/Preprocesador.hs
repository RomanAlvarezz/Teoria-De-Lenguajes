module Preprocesador (preprocesar) where
import AST

--             (Nombre de la Funcion, (Parametros, Cuerpo, Expresión de retorno))
type FuncEnv = [(String, ([Variable], Comm, IntExp))]

preprocesar :: Comm -> Maybe Comm
preprocesar ast = expandFuncCalls ast (generarFuncEnv ast)

-- Recolecta funciones declaradas
generarFuncEnv :: Comm -> FuncEnv 
generarFuncEnv (FuncDef nombre params cuerpo retorno) = [(nombre, (params, cuerpo, retorno))]
generarFuncEnv (Seq c1 c2) = generarFuncEnv c1 ++ generarFuncEnv c2
generarFuncEnv _ = []

-- Busca una función por nombre (retorna Nothing si no existe)
buscarFunc :: String -> FuncEnv -> Maybe ([Variable], Comm, IntExp)
buscarFunc _ [] = Nothing -- En este caso no se encontro la funcion en el entorno, por lo que se ha escrito mal el nombre de la funcion en el llamado.
buscarFunc nombre ((nombre', resto):xs) = if nombre == nombre'
                                          then Just resto
                                          else buscarFunc nombre xs
-- Asigna argumentos a parámetros
asignarParametros :: [String] -> [IntExp] -> Maybe Comm
asignarParametros params args = if length params == length args
                                then Just (asignarParametros' params args)
                                else Nothing
              
asignarParametros' [] [] = Skip
asignarParametros' (p:params) (a:args) = Seq (Let p a) (asignarParametros' params args)

-- Expande llamadas a funciones, propagando errores con Maybe
expandFuncCalls :: Comm -> FuncEnv -> Maybe Comm
expandFuncCalls (Let var (FuncCall nombre args)) env = do
  (params, cuerpo, retorno) <- buscarFunc nombre env
  asigParams <- asignarParametros params args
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

expandFuncCalls (ForIn v tup c) env = do
  c' <- expandFuncCalls c env
  return (ForIn v tup c')

expandFuncCalls c _ = Just c
