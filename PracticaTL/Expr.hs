import Parsing
import Control.Monad
import Control.Applicative ((<|>))
import Data.Char 

{-
Sintaxis Expresiones Aritmeticas Basicas
----------------------------------------
expr   -> term '+' expr | term
term   -> factor '*' term | factor
factor -> digit | '(' expr ')'
digit  -> '0' j '1' j '2' | ... | '9'
-}

-- expr -> term ('+' expr | ϵ)
expr :: Parser Int 
expr = do t <- term 
          (do char '+'
              e <- expr 
              return (t + e)
           <|> return t)

-- term -> factor ('*' term | ϵ)
term :: Parser Int 
term = do f <- factor 
          (do char '*'
              t <- term 
              return (f * t)
           <|> return f)

-- factor -> digit | '(' expr ')'
factor :: Parser Int 
factor = (do d <- digit 
             return (digitToInt d))
         <|> (do char '('
                 e <- expr 
                 char ')'
                 return e)

eval :: String -> Int 
eval xs = fst(head(parse expr xs))

evalPro :: String -> Maybe Int
evalPro xs = case parse expr xs of
               []      -> Nothing
               (x:_)   -> Just (fst x)
