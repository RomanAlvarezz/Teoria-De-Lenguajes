module Preprocesador (preprocesar) where
-- Este preprocesador anda bien, lo unico malo es que no resuelve el problema de la recursion.
{- 
En esta version el preprocesador genera un:
    (Seq (expandFuncCalls cuerpo env)
         (Seq (Let "__ret" retorno)
              (Seq (CleanVars (params ++ varsCuerpo))
                   (Let var (Var "__ret")))))

Y el eval se encarga de eliminar todas las variables "__ret"
 -}
import AST

--              (Nombre de la Funcion, ([Parametros],Cuerpo de la funcion, Lo que retorna la funcion))
type FuncEnv = [(String, ([Variable], Comm, IntExp))]    

preprocesar :: Comm -> Comm
preprocesar ast = let env = addFuncs ast
                      ast2 = sacarFuncs ast 
                  in expandFuncCalls ast2 env 

-- Recolecta las funciones declaradas en un arreglo
addFuncs :: Comm -> FuncEnv
addFuncs (Seq c1 c2) = (addFuncs c1) ++ (addFuncs c2)
addFuncs (FuncDef name params body retExp) = [(name, (params, body, retExp))]
addFuncs _ = []

-- Saca todas las funciones declaradas del ast
sacarFuncs :: Comm -> Comm
sacarFuncs (Seq c1 c2) = Seq (sacarFuncs c1) (sacarFuncs c2)
sacarFuncs (FuncDef _ _ _ _) = Skip
sacarFuncs c = c

buscarFunc :: String -> FuncEnv -> ([Variable], Comm, IntExp)
buscarFunc name [] = error ("La Funcion '" ++ name ++  "' es Indefinida")
buscarFunc name ((name', restoFunc):env) = if name == name' then restoFunc else buscarFunc name env 

asignarParametros :: [String] -> [IntExp] -> Comm
asignarParametros (p:params) (a:args) = Seq (Let p a) (asignarParametros params args)
asignarParametros [] [] = Skip

recolectarVars :: Comm -> [Variable]
recolectarVars (Let var exp) = [var]
recolectarVars (Seq c1 c2) = (recolectarVars c1) ++ (recolectarVars c2)
recolectarVars (Cond b c1 c2) = (recolectarVars c1) ++ (recolectarVars c2)
recolectarVars (Repeat c b) = recolectarVars c
recolectarVars (ForIn v e1 e2 c) = recolectarVars c
recolectarVars c = []

-- Se encarga de pegar en el ast final lo siguiente: la Declaracion de los parametros de la funcion como variables,
-- el Cuerpo de la funcion, la Asignacion final y por ultimo una Linea que sirve para que luego de evaluar todo lo 
-- anterior, se borren las variables que fueron creadas a partir de paramentros.
expandFuncCalls :: Comm -> FuncEnv -> Comm
expandFuncCalls (Let var (FuncCall name args)) env = 
    let (params, cuerpo, retorno) = buscarFunc name env 
        asigParams = asignarParametros params args 
        varsCuerpo = recolectarVars cuerpo 
    in Seq asigParams
        (Seq (expandFuncCalls cuerpo env)
         (Seq (Let "__ret" retorno)
              (Seq (CleanVars (params ++ varsCuerpo))
                   (Let var (Var "__ret")))))
    --in Seq asigParams (Seq (expandFuncCalls cuerpo env) (Seq (Let var retorno) (CleanVars (params ++ varsCuerpo))))
-- Seq (asignaciones de parametros) (Seq (cuerpo de funcion) (Seq (asignacion final) (limpieza de variables)))
expandFuncCalls (Seq c1 c2) env = Seq (expandFuncCalls c1 env) (expandFuncCalls c2 env)
expandFuncCalls (Cond b c1 c2) env = Cond b (expandFuncCalls c1 env) (expandFuncCalls c2 env)
expandFuncCalls (Repeat c b) env = Repeat (expandFuncCalls c env) b
expandFuncCalls (ForIn v e1 e2 c) env = ForIn v e1 e2 (expandFuncCalls c env)
expandFuncCalls c env = c

