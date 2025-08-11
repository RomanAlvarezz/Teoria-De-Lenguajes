import Parsing
import Control.Monad
import Control.Applicative ((<|>))
import Data.Char 

-- Practica 2 - Ejercicio 4 - Version 1 - Dado en clase con el Profe

{-
expr -> expr ('+' term | '-' term) | term
term -> term ('*' factor | '/' factor ) | factor
factor -> digit | '(' expr ')'
digit -> '0' | '1' | '2' | ... | '9'

expr -> term expr'
expr' -> ε | ('+' term | '-' term) expr'
term -> factor term'
term' -> ε | ('*' factor | '/' factor ) term'
factor -> digit | '(' expr ')'
digit -> '0' | '1' | '2' | ... | '9'

Ejemplo: 5-3-2
expr -> term expr'
     -> term '-' term expr'
     -> term '-' term '-' term expr'
     -> term '-' term '-' term ε
     -> factor term' '-' factor term' '-' factor term' 
     -> digit ε '-' digit ε '-' digit ε
     -> 5 '-' 3 '-' 2

Lo que queremos que pase en el ejemplo es que se haga (5-3) y  al resultado de eso se le reste 2 pero lo que pasa en realidad debido a como esta hecho
el desarrollo del ejemplo (no entendi esto) o a como trabaja haskell o al orden en como se van reconociendo los '-' es que se hace primero (3-2)
y luego 5 - (3 - 2). Por lo tanto expr' no va a ser un entero, va a ser una funcion que se le va a pasar un entero y me va a empezar a armar estas
operaciones 5 - 3 - 2 al revés y devuelve un entero. En cambio term probablemente sea un entero.

Otro ejemplo: 5 - 3
(e t)
(e 5)
((e'.(/x-> x - t)) 5)
((id.(/x-> x - 3)) 5) -- id es la funcion identidad que respresentaria ε
(/5 -> 5 - 3)
5 - 3
2

-}

{-
Otro ejemplo: 5 / 2
(t f)
(t 5)
((t'.(/x-> x `div` 3)) 5)
(id.(/x-> x `div` 3)) 5
(/5 -> 5 `div` 3)
5 `div` 3

-}

-- expr -> term expr'
expr :: Parser Int 
expr = do 
  t <- term 
  e' <- expr' 
  return (e' t)

-- expr' -> ε | ('+' term | '-' term) expr'
expr' :: Parser (Int -> Int) 
expr' = (do 
          char '+'
          t <- term 
          e' <- expr'
          return (\x -> e' (x + t))
        <|> do 
          char '-'
          t <- term 
          e' <- expr' 
          return (\x -> e' (x - t))
        <|> return id)

-- term -> factor term'
term :: Parser Int 
term = do  
  f <- factor 
  t' <- term' 
  return (t' f)

-- term' -> ε | ('*' factor | '/' factor ) term'
term' :: Parser (Int -> Int) 
term' = (do 
          char '*'
          f <- factor 
          t' <- term'
          return (\x -> t' (x * f))
        <|> do 
          char '/'
          f <- factor 
          t' <- term' 
          return (\x -> t' (x `div` f))
        <|> return id)

-- factor -> digit | '(' expr ')'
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
