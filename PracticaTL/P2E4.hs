import Parsing
import Control.Monad
import Control.Applicative ((<|>))
import Data.Char 

-- Practica 2 - Ejercicio 4 - Version Mia

{-
-- expr -> term ('+' expr | '-' expr | ϵ)
expr :: Parser Int
expr = do t <- term 
          (do char '+'
              e <- expr 
              return (t + e)
           <|> do char '-'
                  e <- expr 
                  return (t - e)
           <|> return t)

-- term -> factor ('*' term | '/' term | ϵ)
term :: Parser Int
term = do f <- factor 
          (do char '*'
              t <- term 
              return (f * t)
           <|> do char '/'
                  t <- term 
                  if t == 0 then failure else return (f `div` t)  -- Evita división por cero
           <|> return f)

-- factor -> digit | '(' expr ')'
factor :: Parser Int 
factor = (do d <- digit 
             return (digitToInt d))
         <|> (do char '('
                 e <- expr 
                 char ')'
                 return e)
-}

data Expr = Num Int | BinOp Op Expr Expr  deriving Show
data Op = Add | Mul | Res | Div deriving Show

isZero :: Expr -> Bool
isZero (Num 0) = True
isZero _       = False

-- expr -> term ('+' expr | '-' expr | ϵ)
expr :: Parser Expr
expr = do t <- term 
          (do char '+'
              e <- expr 
              return (BinOp Add t e)
           <|> do char '-'
                  e <- expr 
                  return (BinOp Res t e)
           <|> return t)

-- term -> factor ('*' term | '/' term | ϵ)
term :: Parser Expr
term = do f <- factor 
          (do char '*'
              t <- term 
              return (BinOp Mul f t)
           <|> do char '/'
                  t <- term 
                  if isZero t then failure else return (BinOp Div f t)  -- Evita división por cero
           <|> return f)

-- factor -> digit | '(' expr ')'
factor :: Parser Expr 
factor = (do d <- digit 
             return (Num (digitToInt d)))
         <|> (do char '('
                 e <- expr 
                 char ')'
                 return e)

eval :: String -> Expr 
eval xs = fst (head (parse expr xs))

evalPro :: String -> Maybe Expr
evalPro xs = case parse expr xs of
                     []      -> Nothing
                     (x:_)   -> Just (fst x)