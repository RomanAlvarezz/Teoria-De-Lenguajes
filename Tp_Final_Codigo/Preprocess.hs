type FuncEnv = [(String, ([Variable], Comm, IntExp))]

-- Recorre el AST, almacena definiciones de funciones, y reemplaza las llamadas
preprocess :: Comm -> Comm
preprocess comm = expandCalls (collectFuncs comm) comm

-- Recopila las definiciones de funciones del programa
collectFuncs :: Comm -> FuncEnv
collectFuncs (Seq c1 c2) = collectFuncs c1 ++ collectFuncs c2
collectFuncs (FuncDef name params body ret) = [(name, (params, body, ret))]
collectFuncs _ = []
