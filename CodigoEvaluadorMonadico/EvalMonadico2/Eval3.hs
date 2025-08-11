module Eval3 (eval) where
-- Esta version tiene evaluador monadico concontrol de errores en el evaluador
import AST
import Control.Applicative (Applicative(..))
import Control.Monad       (liftM, ap)  

-- Estado
type Env = [(Variable,Int)]

-- Estado nulo
initState :: Env
initState = []

--Errores
data EvalError = DivByZero | VarNotFound Variable deriving (Show, Eq)

-- Mónada estado-error-tick
newtype StateErrorTick a = StateErrorTick { runStateErrorTick :: Env -> Either EvalError (a, Env, Int) }

instance Monad StateErrorTick where
    return x = StateErrorTick (\s -> Right (x, s, 0))
    m >>= f  = StateErrorTick (\s -> case runStateErrorTick m s of
                                        Left err -> Left err
                                        Right (v, s', t) -> case runStateErrorTick (f v) s' of
                                                              Left err -> Left err
                                                              Right (v', s'', t') -> Right (v', s'', t + t'))
lookfor' _ [] = Nothing
lookfor' name ((varname,val):vs) = if varname == name 
                                  then Just val 
                                  else lookfor' name vs
update' name nval [] = [(name,nval)]
update' name nval ((varname,val):vs) = if name == varname 
                                      then ((name,nval):vs) 
                                      else (varname,val) : update' name nval vs

-- Clase para representar mónadas con estado de variables.
class Monad m => MonadState m where
    lookfor :: Variable -> m Int
    update :: Variable -> Int -> m ()

instance MonadState StateErrorTick where
    lookfor var = StateErrorTick (\s -> case (lookfor' var s) of
                                                Nothing -> Left (VarNotFound var)
                                                Just v -> Right (v, s, 0))
    update var val = StateErrorTick (\s -> Right ((), update' var val s, 0) )

-- Clase para representar mónadas que lanzan errores.
class Monad m => MonadError m where
    throw :: EvalError -> m a

instance MonadError StateErrorTick where
    throw err = StateErrorTick (\_ -> Left err)

-- Clase para representar mónadas que cuentan operaciones.
class Monad m => MonadTick m where
    tick :: m ()

instance MonadTick StateErrorTick where
    tick = StateErrorTick (\s -> Right ((), s, 1))

-- Para calmar al GHC
instance Functor StateErrorTick where
    fmap = liftM

instance Applicative StateErrorTick where
    pure = return
    (<*>) = ap

-- Evalua un programa en el estado nulo
eval :: Comm -> Either String (Env, Int)
eval p = case runStateErrorTick (evalComm p) initState of
    Right (v, s, t) -> Right (s, t) 
    Left err        -> Left (showError err)

showError DivByZero       = error "Error: Division por cero."
showError (VarNotFound v) = error ("Error: La variable " ++ v ++ " no esta definida.")

-- Evalua un comando en un estado dado
evalComm :: (MonadState m, MonadError m, MonadTick m) => Comm -> m ()
evalComm Skip           = return ()
evalComm (Let v e)      = do val <- evalIntExp e
                             update v val
evalComm (Seq l r)      = do evalComm l
                             evalComm r
evalComm (Cond b tc fc) = do bval <- evalBoolExp b
                             if bval then evalComm tc
                             else evalComm fc
evalComm (While b c)    = do bval <- evalBoolExp b
                             if bval then evalComm (Seq c (While b c))
                             else return ()
evalComm (Repeat c b)    = do evalComm (Seq c (Cond b Skip (Repeat c b)))

-- Evalua una expresion entera, sin efectos laterales
evalIntExp :: (MonadState m, MonadError m, MonadTick m) => IntExp -> m Int
evalIntExp (Const n)   = return n
evalIntExp (Var v)     = do val <- lookfor v
                            return val
evalIntExp (UMinus e)  = do val <- evalIntExp e
                            return (negate val)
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


