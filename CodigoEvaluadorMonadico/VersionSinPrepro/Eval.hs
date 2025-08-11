-- Extensión del evaluador para manejo de funciones (definición y llamado)
module Eval (eval) where

import AST
import Control.Applicative (Applicative(..))
import Control.Monad       (liftM, ap)

-- Estado: variables y funciones
-- Separamos variables y funciones en dos entornos
-- EnvVar: [(Variable, Int)] para variables
-- EnvFun: [(String, ([Variable], Comm, IntExp))] para funciones
-- El entorno combinado es una tupla de ambos

import qualified Data.Map as Map

-- Estado de variables
type EnvVar = [(Variable, Int)]

-- Estado de funciones: nombre, argumentos, cuerpo, retorno
type EnvFun = [(String, ([Variable], Comm, IntExp))]

type Env = (EnvVar, EnvFun)

-- Estado nulo
initState :: Env
initState = ([], [])

--Errores
data EvalError = DivByZero
                | VarNotFound Variable
                | FuncNotFound String
                | ArityMismatch String Int Int
                | ForInTup Int Int
                | TupVar Variable [Char]
                | TupOp [Char] deriving (Show, Eq)

-- Mónada estado-error-tick
newtype StateErrorTick a = StateErrorTick { runStateErrorTick :: Env -> Either EvalError (a, Env, Int) }

instance Monad StateErrorTick where
    return x = StateErrorTick (\s -> Right (x, s, 0))
    m >>= f  = StateErrorTick (\s -> case runStateErrorTick m s of
                                        Left err -> Left err
                                        Right (v, s', t) -> case runStateErrorTick (f v) s' of
                                                              Left err -> Left err
                                                              Right (v', s'', t') -> Right (v', s'', t + t'))

-- Búsqueda de variable
lookforVar :: Variable -> EnvVar -> Maybe Int
lookforVar _ [] = Nothing
lookforVar name ((v,n):vs) = if name == v then Just n else lookforVar name vs

-- Actualizar o agregar variable
updateVar :: Variable -> Int -> EnvVar -> EnvVar
updateVar name val [] = [(name, val)]
updateVar name val ((v,n):vs) = if name == v then (name,val):vs else (v,n) : updateVar name val vs

-- Buscar función por nombre
lookforFunc :: String -> EnvFun -> Maybe ([Variable], Comm, IntExp)
lookforFunc _ [] = Nothing
lookforFunc f ((f',def):fs) = if f == f' then Just def else lookforFunc f fs

-- Agregar definición de función
addFunc :: String -> ([Variable], Comm, IntExp) -> EnvFun -> EnvFun
addFunc name def fs = (name, def) : fs

-- Instancia MonadState
class Monad m => MonadState m where
    lookfor :: Variable -> m Int
    update  :: Variable -> Int -> m ()

instance MonadState StateErrorTick where
    lookfor var = StateErrorTick (\(envVars, funcs) ->
      case lookforVar var envVars of
        Nothing -> Left (VarNotFound var)
        Just v  -> Right (v, (envVars, funcs), 0))

    update var val = StateErrorTick (\(envVars, funcs) ->
      Right ((), (updateVar var val envVars, funcs), 0))

-- Instancia MonadError
class Monad m => MonadError m where
    throw :: EvalError -> m a

instance MonadError StateErrorTick where
    throw err = StateErrorTick (\_ -> Left err)

-- Instancia MonadTick
class Monad m => MonadTick m where
    tick :: m ()

instance MonadTick StateErrorTick where
    tick = StateErrorTick (\s -> Right ((), s, 1))

instance Functor StateErrorTick where
    fmap = liftM

instance Applicative StateErrorTick where
    pure = return
    (<*>) = ap

-- Evaluador principal
eval :: Comm -> Either String (EnvVar, Int)
eval p = case runStateErrorTick (evalComm p) initState of
    Right (_, (vars, _), t) -> Right (vars, t)
    Left err                -> Left (showError err)

showError :: EvalError -> String
showError DivByZero = "Error: Division por cero."
showError (VarNotFound v) = "Error: Variable no definida: " ++ v
showError (FuncNotFound f) = "Error: Funcion no definida: " ++ f
showError (ArityMismatch f exp got) = "Error: Funcion '" ++ f ++ "' esperaba " ++ show exp ++ " argumentos pero recibio " ++ show got
showError (ForInTup a b) = "Error: ForIn invalido con tupla: (" ++ show a ++ "," ++ show b ++ ")"
showError (TupVar v op) = "Error: " ++ op ++ " no aplicable a variable: " ++ v
showError (TupOp op) = "Error: " ++ op ++ " solo aplicable a tuplas de 2 elementos"

-- Evaluar comandos
-- Ahora incluye definicion y llamado de funciones

evalComm :: (MonadState m, MonadError m, MonadTick m) => Comm -> m ()
evalComm Skip = return ()

-- Definir funcion: agregarla al entorno de funciones
evalComm (FuncDef name args body retExp) = StateErrorTick (\(vars, funs) ->
    Right ((), (vars, addFunc name (args, body, retExp) funs), 0))

evalComm (Let v e) = do val <- evalIntExp e
                        update v val

evalComm (Seq l r) = do evalComm l
                        evalComm r

evalComm (Cond b tc fc) = do bval <- evalBoolExp b
                             if bval then evalComm tc else evalComm fc

evalComm (While b c) = do bval <- evalBoolExp b
                          if bval then evalComm (Seq c (While b c)) else return ()

evalComm (Repeat c b) = do evalComm (Seq c (Cond b Skip (Repeat c b)))

evalComm (ForIn v i1 i2 c) = do n1 <- evalIntExp i1
                                n2 <- evalIntExp i2
                                if n1 > n2 then throw (ForInTup n1 n2)
                                else if n1 == n2 then evalComm Skip
                                     else evalComm (Seq (Let v (Const n1)) (Seq c (ForIn v (Const (n1+1)) i2 c)))

-- Evalua una expresion entera, sin efectos laterales
evalIntExp :: (MonadState m, MonadError m, MonadTick m) => IntExp -> m Int
evalIntExp (Const n)   = return n
evalIntExp (Var v)     = do val <- lookfor v
                            return val
evalIntExp (UMinus e)  = do val <- evalIntExp e
                            return (negate val)

-- FuncCall: evaluar argumentos, buscar funcion, ejecutar cuerpo con entorno nuevo
evalIntExp (FuncCall name args) = StateErrorTick (\(envVars, funs) ->
  case lookforFunc name funs of
    Nothing -> Left (FuncNotFound name)
    Just (params, body, retExp) ->
      if length params /= length args then Left (ArityMismatch name (length params) (length args))
      else case sequence (map (\e -> runStateErrorTick (evalIntExp e) (envVars, funs)) args) of
        Left err -> Left err
        Right evaledArgs ->
          let argVals = map (\(v,_,_) -> v) evaledArgs
              newEnvVars = zip params argVals
              -- Evaluar cuerpo con entorno temporal
              result = runStateErrorTick (evalComm body >> evalIntExp retExp) (newEnvVars, funs)
          in result)

evalIntExp (Tup (x:xs)) = do
    _ <- mapM evalIntExp xs  -- Evalúa todos los elementos de xs para detectar posibles errores
    evalIntExp x             -- Retorna el primer elemento

evalIntExp (Fst exp) = case exp of
                         Tup [a, b] -> evalIntExp a
                         Swap (Tup [a, b]) -> evalIntExp b 
                         (Var v) -> throw (TupVar v "Fst")
                         _ -> throw (TupOp "Fst")

evalIntExp (Snd exp) = case exp of
                            Tup [a, b] -> evalIntExp b
                            Swap (Tup [a, b]) -> evalIntExp a
                            (Var v) -> throw (TupVar v "Snd")
                            _ -> throw (TupOp "Snd")

evalIntExp (Swap exp) = case exp of
                            Tup [a, b] -> evalIntExp (Tup [b, a])
                            (Var v) -> throw (TupVar v "swap")
                            _ -> throw (TupOp "Swap")

evalIntExp (Plus l r)  = do lval <- evalIntExp l
                            rval <- evalIntExp r
                            tick
                            return (lval + rval)
evalIntExp (Minus l r) = do lval <- evalIntExp l
                            rval <- evalIntExp r
                            tick
                            return (lval - rval)
evalIntExp (Times l r) = do lval <- evalIntExp l
                            rval <- evalIntExp r
                            tick
                            return (lval * rval)
evalIntExp (Div l r)   = do lval <- evalIntExp l
                            rval <- evalIntExp r
                            if rval == 0 then throw DivByZero
                            else do tick
                                    return (div lval rval)

-- Evalua una expresion entera, sin efectos laterales
evalBoolExp :: (MonadState m, MonadError m, MonadTick m) => BoolExp -> m Bool
evalBoolExp BTrue     = return True
evalBoolExp BFalse    = return False
evalBoolExp (Eq l r)  = do lval <- evalIntExp l
                           rval <- evalIntExp r
                           return (lval == rval)
evalBoolExp (Lt l r)  = do lval <- evalIntExp l
                           rval <- evalIntExp r
                           return (lval < rval)
evalBoolExp (Gt l r)  = do lval <- evalIntExp l
                           rval <- evalIntExp r
                           return (lval > rval)
evalBoolExp (And l r) = do lval <- evalBoolExp l
                           rval <- evalBoolExp r
                           return (lval && rval)
evalBoolExp (Or l r)  = do lval <- evalBoolExp l
                           rval <- evalBoolExp r
                           return (lval || rval)
evalBoolExp (Not b)   = do bval <- evalBoolExp b
                           return (not bval)

