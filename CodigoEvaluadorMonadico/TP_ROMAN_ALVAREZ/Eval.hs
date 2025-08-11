module Eval (eval) where
import AST
import Control.Applicative (Applicative(..))
import Control.Monad       (liftM, ap)  

-- Estado
type Env = [(Variable,Int)]

-- Estado nulo
initState :: Env
initState = []

--Errores
data EvalError = DivByZero 
                | VarNotFound Variable 
                | ForInTup Int Int 
                | TupVar Variable [Char] 
                | TupOp [Char]
                | ForinStep0 deriving (Show, Eq)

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
update' name nval ((varname,val):xs) = if name == varname 
                                       then ((name,nval):xs) 
                                       else (varname,val) : update' name nval xs

-- Clase para representar mónadas con estado de variables.
class Monad m => MonadState m where
    lookfor :: Variable -> m Int
    update :: Variable -> Int -> m ()

instance MonadState StateErrorTick where
    lookfor var = StateErrorTick (\s -> case (lookfor' var s) of
                                                Nothing -> Left (VarNotFound var)
                                                Just v -> Right (v, s, 0))
    update var val = StateErrorTick (\s -> Right ((), update' var val s, 0))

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
eval :: Comm -> Either String Env
eval ast = case runStateErrorTick (evalComm ast) initState of
    Right (v, state, t) -> Right (garbageCollector state ast)
--  Right (v, s, t) -> Right (s, t)
    Left err            -> Left (showError err)

garbageCollector :: Env -> Comm -> Env
garbageCollector state ast = garbageCollector' (collectVars ast) state 

collectVars :: Comm -> [Variable]
collectVars (Seq c1 c2) = collectVars c1 ++ collectVars c2
collectVars (FuncDef _ params cuerpo _) = params ++ collectVars' cuerpo
collectVars _ = []

collectVars' :: Comm -> [Variable]
collectVars' (Let var _) = [var]
collectVars' (Seq c1 c2) = collectVars' c1 ++ collectVars' c2
collectVars' (Cond b c1 c2) = collectVars' c1 ++ collectVars' c2
collectVars' (Repeat c b) = collectVars' c 
collectVars' (ForIn var tup c) = [var] ++ collectVars' c
collectVars' _ = []

garbageCollector' :: [Variable] -> Env -> Env
garbageCollector' _ [] = []
garbageCollector' vars ((var,val):estado) = if elem var vars 
                                            then garbageCollector' vars estado 
                                            else (var,val) : (garbageCollector' vars estado)

showError DivByZero          = error "Error: Division por cero."
showError (VarNotFound var)  = error ("Error: La variable " ++ "'" ++ var ++ "'" ++ " no esta definida.")
showError (ForInTup n1 n2)   = error ("Error: Dentro de la tupla del forin el primer elemento es mayor al segundo. Forin(" ++ show n1 ++ "," ++ show n2 ++ ")")
showError (ForinStep0)       = error ("Error: El Step dentro del forin NO PUEDE ser 0")
showError (TupVar var tupOp) = error ("Error: No se puede aplicar " ++ tupOp ++ " a la variable " ++ "'" ++ var ++ "'")
showError (TupOp tupOp)      = error ("La operacion " ++ tupOp ++ " solo se puede aplicar a tuplas de 2 elementos")

-- Evalua un comando en un estado dado
evalComm :: (MonadState m, MonadError m, MonadTick m) => Comm -> m ()
evalComm Skip           = return ()
evalComm (FuncDef _ _ _ _) = return ()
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
evalComm (ForIn v (expInt1:expInt2:[]) c) = do n1 <- evalIntExp expInt1 
                                               n2 <- evalIntExp expInt2
                                               if n1 > n2 
                                               then throw (ForInTup n1 n2)
                                               else if n1 == n2 
                                                    then evalComm Skip
                                                    else evalComm (Seq (Let v (Const n1)) (Seq c (ForIn v [(Const (n1 + 1)) ,expInt2] c)))

evalComm (ForIn v [expInt1, expInt2, expInt3] c) = do n1 <- evalIntExp expInt1
                                                      n2 <- evalIntExp expInt2
                                                      step <- evalIntExp expInt3
                                                      if step == 0
                                                      then throw ForinStep0
                                                      else if (step > 0 && n1 > n2) || (step < 0 && n1 < n2)
                                                           then evalComm Skip  -- Termina si se pasó del límite
                                                           else evalComm (Seq (Let v (Const n1)) 
                                                                              (Seq c (ForIn v [(Const (n1 + step)), expInt2, expInt3] c)))
-- Version antigua del ForIn (tuplas de solo 2 elementos)
-- evalComm (ForIn v expInt1 expInt2 c) = do n1 <- evalIntExp expInt1 
--                                           n2 <- evalIntExp expInt2
--                                           if n1 > n2 
--                                           then throw (ForInTup n1 n2)
--                                           else if n1 == n2 
--                                                then evalComm Skip
--                                                else evalComm (Seq (Let v (Const n1)) (Seq c (ForIn v (Const (n1 + 1)) expInt2 c)))

-- Evalua una expresion entera, sin efectos laterales
evalIntExp :: (MonadState m, MonadError m, MonadTick m) => IntExp -> m Int
evalIntExp (Const n)   = return n
evalIntExp (Var v)     = do val <- lookfor v
                            return val
evalIntExp (UMinus e)  = do val <- evalIntExp e
                            return (negate val)

evalIntExp (Tup (x:xs)) = do _ <- mapM evalIntExp xs  -- Evalúa todos los elementos de xs para detectar posibles errores
                             val <- evalIntExp x      -- Retorna el primer elemento
                             return val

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


