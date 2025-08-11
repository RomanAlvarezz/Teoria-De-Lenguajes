module Preprocesador (preprocesar) where

import AST

-- Este preprocesador funciona bien en conjunto con el replaceFuncDefsWithSkips, el unico error es que despues de que el evaluador procesa el ast que da este preprocesador quedan como variables globales 

-- Entorno de funciones: mapea nombres de función a sus definiciones
type FuncEnv = [(String, ([Variable], Comm, IntExp))]    

preprocesar :: Comm -> Comm
preprocesar comm = 
    let (env, defs) = collectFuncDefs comm []
        processedMain = preprocesarWithEnv comm env
    in foldr Seq processedMain defs

collectFuncDefs :: Comm -> [Comm] -> (FuncEnv, [Comm])
collectFuncDefs (Seq c1 c2) defs = 
    let (env1, defs1) = collectFuncDefs c1 defs
        (env2, defs2) = collectFuncDefs c2 defs1
    in (env1 ++ env2, defs1 ++ defs2)
collectFuncDefs (FuncDef name params body retExp) defs = 
    ([(name, (params, body, retExp))], [FuncDef name params body retExp] ++ defs)
collectFuncDefs _ defs = ([], defs)

preprocesarWithEnv :: Comm -> FuncEnv -> Comm
preprocesarWithEnv (Let var (FuncCall name args)) env =
    case lookup name env of
        Just (params, body, retExp) ->
            if length params /= length args
            then error $ "Número incorrecto de argumentos para función " ++ name
            else
                let argAssignments = zipWith (\param arg -> Let param (preprocesarExp arg env)) params args
                    processedBody = preprocesarWithEnv body env
                    retAssignment = Let var (preprocesarExp retExp env)
                in foldr Seq retAssignment (argAssignments ++ [processedBody])
        Nothing -> error $ "Función no definida: " ++ name

preprocesarWithEnv (Seq c1 c2) env = 
    Seq (preprocesarWithEnv c1 env) (preprocesarWithEnv c2 env)

-- preprocesarWithEnv (Let var (FuncCall name args)) env =
--     case lookup name env of
--         Just (params, body, retExp) ->
--             if length params /= length args
--             then error $ "Número incorrecto de argumentos para función " ++ name
--             else
--                 let argAssignments = zipWith (\param arg -> Let param (preprocesarExp arg env)) params args
--                     processedBody = preprocesarWithEnv body env
--                     retAssignment = Let var (preprocesarExp retExp env)
--                 in foldr Seq retAssignment (argAssignments ++ [processedBody])
--         Nothing -> error $ "Función no definida: " ++ name

preprocesarWithEnv (Let v e) env = 
    Let v (preprocesarExp e env)

preprocesarWithEnv (Cond b c1 c2) env = 
    Cond (preprocesarBool b env) (preprocesarWithEnv c1 env) (preprocesarWithEnv c2 env)

preprocesarWithEnv (Repeat c b) env = 
    Repeat (preprocesarWithEnv c env) (preprocesarBool b env)

preprocesarWithEnv (ForIn v e1 e2 c) env = 
    ForIn v (preprocesarExp e1 env) (preprocesarExp e2 env) (preprocesarWithEnv c env)

preprocesarWithEnv other env = other  -- Skip y otros comandos permanecen igual

-- Preprocesamiento de expresiones
preprocesarExp :: IntExp -> FuncEnv -> IntExp
preprocesarExp (Var v) _ = Var v
preprocesarExp (Const n) _ = Const n
preprocesarExp (UMinus e) env = UMinus (preprocesarExp e env)
preprocesarExp (Plus e1 e2) env = Plus (preprocesarExp e1 env) (preprocesarExp e2 env)
preprocesarExp (Minus e1 e2) env = Minus (preprocesarExp e1 env) (preprocesarExp e2 env)
preprocesarExp (Times e1 e2) env = Times (preprocesarExp e1 env) (preprocesarExp e2 env)
preprocesarExp (Div e1 e2) env = Div (preprocesarExp e1 env) (preprocesarExp e2 env)
preprocesarExp (Tup es) env = Tup (map (`preprocesarExp` env) es)
preprocesarExp (Swap e) env = Swap (preprocesarExp e env)
preprocesarExp (Fst e) env = Fst (preprocesarExp e env)
preprocesarExp (Snd e) env = Snd (preprocesarExp e env)
preprocesarExp (FuncCall name args) env = 
    FuncCall name (map (`preprocesarExp` env) args)  -- Las llamadas se manejan en el preprocesamiento de comandos

-- Preprocesamiento de expresiones booleanas
preprocesarBool :: BoolExp -> FuncEnv -> BoolExp
preprocesarBool BTrue _ = BTrue
preprocesarBool BFalse _ = BFalse
preprocesarBool (Eq e1 e2) env = Eq (preprocesarExp e1 env) (preprocesarExp e2 env)
preprocesarBool (Lt e1 e2) env = Lt (preprocesarExp e1 env) (preprocesarExp e2 env)
preprocesarBool (Gt e1 e2) env = Gt (preprocesarExp e1 env) (preprocesarExp e2 env)
preprocesarBool (And b1 b2) env = And (preprocesarBool b1 env) (preprocesarBool b2 env)
preprocesarBool (Or b1 b2) env = Or (preprocesarBool b1 env) (preprocesarBool b2 env)
preprocesarBool (Not b) env = Not (preprocesarBool b env)
