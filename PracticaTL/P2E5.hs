import Parsing
import Control.Monad
import Control.Applicative ((<|>))
import Data.Char 

-- Practica 2 - Ejercicio 5

{-
expr -> term expr'
expr' -> ε |  '+' term expr' | '-' term expr'
term -> factor term'
term' -> ε | ('*' factor | '/' factor) term0
factor -> digit | '(' expr ')'
digit -> '0' | '1' | '2' | ... | '9'
-}

-- expr -> term expr'
expr :: Parser Int
expr = do t <- term
          expr' t

-- expr' -> '+' term expr' | '-' term expr' | ε
expr' :: Int -> Parser Int
expr' acc =
      (do char '+'
          t <- term
          expr' (acc + t))
  <|> (do char '-'
          t <- term
          expr' (acc - t))
  <|> return acc

-- term -> factor term'
term :: Parser Int
term = do f <- factor
          term' f

-- term' -> '*' factor term' | '/' factor term' | ε
term' :: Int -> Parser Int
term' acc =
      (do char '*'
          f <- factor
          term' (acc * f))
  <|> (do char '/'
          f <- factor
          term' (acc `div` f))
  <|> return acc

-- factor -> digit | '(' expr ')'
factor :: Parser Int
factor = (do d <- digit
             return (digitToInt d))
         <|> (do char '('
                 e <- expr
                 char ')'
                 return e)

-- Función evaluadora
eval :: String -> Int
eval xs = fst (head (parse expr xs))

-- Versión segura
evalPro :: String -> Maybe Int
evalPro xs = case parse expr xs of
                [(n, "")] -> Just n
                _         -> Nothing
