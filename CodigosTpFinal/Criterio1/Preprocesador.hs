module Preprocesador (preprocesar) where
-- En este preprocesador intente agregarle una solucion al problema de la recusion pero no pude.
import AST

type FuncEnv = [(String, ([Variable], Comm, IntExp))]    

-- Versión con límite de expansión para manejar recursión
preprocesar :: Comm -> Comm
preprocesar ast = 
    let env = addFuncs ast
        ast2 = sacarFuncs ast 
    in expandFuncCalls ast2 env 100  -- 100 es el límite máximo de expansión

expandFuncCalls :: Comm -> FuncEnv -> Int -> Comm
expandFuncCalls comm env maxDepth = expandFuncCalls' comm env maxDepth []

expandFuncCalls' :: Comm -> FuncEnv -> Int -> [String] -> Comm
expandFuncCalls' (Let var (FuncCall name args)) env depthLeft currentStack
    | depthLeft <= 0 = Let var (FuncCall name args)  -- Límite alcanzado
    | name `elem` currentStack = 
        -- Reducir profundidad para llamadas recursivas
        expandFuncCalls' (Let var (FuncCall name args)) env (depthLeft - 1) currentStack
    | otherwise =
        case lookup name env of
            Just (params, cuerpo, retorno) ->
                let asigParams = asignarParametros params args
                    varsCuerpo = recolectarVars cuerpo
                    newStack = name : currentStack
                in Seq asigParams 
                     (Seq (expandFuncCalls' cuerpo env (depthLeft - 1) newStack) 
                     (Seq (Let var retorno) 
                         (CleanVars (params ++ varsCuerpo))))
            Nothing -> error $ "Función no definida: " ++ name

expandFuncCalls' (Seq c1 c2) env depth stack = 
    Seq (expandFuncCalls' c1 env depth stack) (expandFuncCalls' c2 env depth stack)
expandFuncCalls' (Cond b c1 c2) env depth stack = 
    Cond b (expandFuncCalls' c1 env depth stack) (expandFuncCalls' c2 env depth stack)
expandFuncCalls' (Repeat c b) env depth stack = 
    Repeat (expandFuncCalls' c env depth stack) b
expandFuncCalls' (ForIn v e1 e2 c) env depth stack = 
    ForIn v e1 e2 (expandFuncCalls' c env depth stack)
expandFuncCalls' c _ _ _ = c

-- Funciones auxiliares (sin cambios)
addFuncs :: Comm -> FuncEnv
addFuncs (FuncDef name params body retExp) = [(name, (params, body, retExp))]
addFuncs (Seq c1 c2) = addFuncs c1 ++ addFuncs c2
addFuncs _ = []

sacarFuncs :: Comm -> Comm
sacarFuncs (FuncDef _ _ _ _) = Skip
sacarFuncs (Seq c1 c2) = Seq (sacarFuncs c1) (sacarFuncs c2)
sacarFuncs c = c

buscarFunc :: String -> FuncEnv -> ([Variable], Comm, IntExp)
buscarFunc name ((name', restoFunc):env) 
    | name == name' = restoFunc 
    | otherwise = buscarFunc name env
buscarFunc name [] = error $ "La Función '" ++ name ++ "' es Indefinida"

asignarParametros :: [String] -> [IntExp] -> Comm
asignarParametros (p:params) (a:args) = Seq (Let p a) (asignarParametros params args)
asignarParametros [] [] = Skip

recolectarVars :: Comm -> [Variable]
recolectarVars (Let var _) = [var]
recolectarVars (Seq c1 c2) = recolectarVars c1 ++ recolectarVars c2
recolectarVars (Cond _ c1 c2) = recolectarVars c1 ++ recolectarVars c2
recolectarVars (Repeat c _) = recolectarVars c
recolectarVars (ForIn v _ _ c) = recolectarVars c
recolectarVars _ = []