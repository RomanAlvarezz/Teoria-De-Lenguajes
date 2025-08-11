module AST2 where

-- Identificadores de Variable
type Variable = String

-- Expresiones Aritmeticas
data IntExp = Const Integer
            | Var Variable
            | UMinus IntExp
            | Plus IntExp IntExp
            | Minus IntExp IntExp
            | Times IntExp IntExp
            | Div IntExp IntExp
            | Fst IntTup 
            | Snd IntTup
            | FuncCall String [IntExp]
 deriving (Show,Eq)

-- Tuplas de Enteros
data IntTup = Tup IntExp IntExp 
            | VarTup Variable 
            | Swp IntTup
 deriving (Show,Eq)

-- Expresiones Booleanas
data BoolExp = BTrue
             | BFalse
             | Eq IntExp IntExp
             | Lt IntExp IntExp
             | Gt IntExp IntExp
             | And BoolExp BoolExp
             | Or BoolExp BoolExp
             | Not BoolExp
 deriving (Show,Eq)

-- Comandos (sentencias)
-- Observar que solo se permiten variables de un tipo (entero)
data Comm = Skip
          | Let Variable IntExp
          | LetTup Variable IntTup
          | Seq Comm Comm
          | Cond BoolExp Comm Comm
          | Repeat Comm BoolExp
          | ForIn Variable IntTup Comm
          | FuncDef String [Variable] Comm IntExp
 deriving (Show,Eq)
