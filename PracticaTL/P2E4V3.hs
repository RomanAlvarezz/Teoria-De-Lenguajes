import Parsing
import Control.Monad
import Control.Applicative ((<|>))
import Data.Char 

-- Practica 2 - Ejercicio 4 - Version 3 - Dado en clase con el Profe

data Expr = Num Int | BinOp Op Expr Expr  deriving Show
data Op = Add | Mul | Res | Div deriving Show

-- Implementación del parser de expresiones
expr :: Parser Expr
expr = do 
  t <- term 
  e' <- expr' 
  return (e' t)

expr' :: Parser (Expr -> Expr) 
expr' = (do 
          char '+'
          t <- term 
          e' <- expr'
          return (e' . (\x->BinOp Add x t))
        <|> (do 
          char '-'
          t <- term 
          e' <- expr' 
          return (e' . (\x->BinOp Res x t)))
        <|> return id)

term :: Parser Expr
term = do
  f <- factor 
  t' <- term' 
  return (t' f)

term' :: Parser (Expr -> Expr) 
term' = (do 
          char '*'
          f <- factor 
          t' <- term'
          return (t' . (\x->BinOp Mul x f))
        <|> (do 
          char '/'
          f <- factor 
          t' <- term' 
          return (t' . (\x->BinOp Div x f)))
        <|> return id)

factor :: Parser Expr
factor = do d <- nat
            return (Num d) <|> do char '('
                                  e <- expr 
                                  char ')'
                                  return e

eval :: String -> Expr 
eval xs = fst(head(parse expr xs))

evalPro :: String -> Expr
evalPro xs = case parse expr xs of
                [(result, _)] -> result
                _ -> error "Error de parsing"