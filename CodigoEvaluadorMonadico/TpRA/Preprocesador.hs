
module Preprocesador (preprocesar) where
import AST

--              (Nombre de la Funcion,([Parametros],Cuerpo de la funcion, Lo que retorna la funcion))
type FuncEnv = [(String, ([Variable], Comm, IntExp))]    

preprocesar :: Comm -> Comm
preprocesar ast = expandFuncCalls ast (addFuncs ast)

-- Recolecta las funciones declaradas en un arreglo (FuncEnv)
addFuncs :: Comm -> FuncEnv 
addFuncs (FuncDef name params body retExp) = [(name, (params, body, retExp))]
addFuncs (Seq c1 c2) = (addFuncs c1) ++ (addFuncs c2)
addFuncs _ = []

-- Saca todas las funciones declaradas del ast
sacarFuncs :: Comm -> Comm 
sacarFuncs (FuncDef _ _ _ _) = Skip
sacarFuncs (Seq c1 c2) = Seq (sacarFuncs c1) (sacarFuncs c2)
sacarFuncs c = c

buscarFunc :: String -> FuncEnv -> ([Variable], Comm, IntExp)
buscarFunc name ((name', restoFunc):env) = if name == name' then restoFunc else buscarFunc name env 
buscarFunc name [] = error ("La Funcion '" ++ name ++  "' es Indefinida")

asignarParametros :: [String] -> [IntExp] -> Comm
asignarParametros (p:params) (a:args) = Seq (Let p a) (asignarParametros params args)
asignarParametros [] [] = Skip

-- Se encarga de pegar en el ast final lo siguiente: la declaracion de los parametros de la funcion como variables,
-- el cuerpo de la funcion, la asignacion final.
expandFuncCalls :: Comm -> FuncEnv -> Comm
expandFuncCalls (Let var (FuncCall name args)) env = 
    let (params, cuerpo, retorno) = buscarFunc name env 
        asigParams = asignarParametros params args 
    in Seq asigParams 
           (Seq (expandFuncCalls cuerpo env) 
                (Let var retorno))
    -- Seq (asignaciones de parametros) (Seq (cuerpo de funcion) (Let var retorno))
expandFuncCalls (Seq c1 c2) env = Seq (expandFuncCalls c1 env) (expandFuncCalls c2 env)
expandFuncCalls (Cond b c1 c2) env = Cond b (expandFuncCalls c1 env) (expandFuncCalls c2 env)
expandFuncCalls (Repeat c b) env = Repeat (expandFuncCalls c env) b
expandFuncCalls (ForIn v e1 e2 c) env = ForIn v e1 e2 (expandFuncCalls c env)
expandFuncCalls c env = c

