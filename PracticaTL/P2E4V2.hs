import Parsing
import Control.Monad
import Data.Char 
import Control.Applicative ((<|>))

-- Practica 2 - Ejercicio 4 - Version 2 - Dado en clase con el Profe

-- Implementación del parser de expresiones
expr :: Parser Int 
expr = do 
  t <- term 
  e' <- expr' 
  return (e' t)

expr' :: Parser (Int -> Int) 
expr' = (do 
          char '+'
          t <- term 
          e' <- expr'
          return (e' . (+ t))
        <|> (do 
          char '-'
          t <- term 
          e' <- expr' 
          return (e' . (subtract t)))
        <|> return id)

term :: Parser Int 
term = do
  f <- factor 
  t' <- term' 
  return (t' f)

term' :: Parser (Int -> Int) 
term' = (do 
          char '*'
          f <- factor 
          t' <- term'
          return (t' . (* f))
        <|> (do 
          char '/'
          f <- factor 
          t' <- term' 
          return (t' . (`div` f)))
        <|> return id)

factor :: Parser Int
factor = nat <|> (do 
                  char '('
                  e <- expr 
                  char ')'
                  return e)

eval :: String -> Int
eval xs = case parse expr xs of
            [(result, _)] -> result
            _ -> error "Error de parsing"