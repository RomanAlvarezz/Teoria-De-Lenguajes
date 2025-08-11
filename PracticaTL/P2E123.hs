import Parsing
import Control.Monad
import Control.Applicative ((<|>))
import Data.Char 
import System.IO

-- Practica 2 - Ejercicios: 1,2,3

-- 1
transformador :: Parser a -> Parser a 
transformador p = p <|> do char '('
                           x <- p 
                           char ')'
                           return x

letters' :: Parser String 
letters' = many1 letter

-- parse (transformador letters') "(hola)" = [("hola","")]
-- parse (transformador int) "(-234)" = [(-234,"")]


-- 2
conversor :: String -> Int
conversor xs = read xs 

vectores1 :: Parser String
vectores1 = do char '['
               x <- digit 
               char '.'
               y <- digit
               xs <- do char ','
                        a <- digit 
                        char '.'
                        b <- digit
                        return ([a] ++ "." ++ [b])
               char ']'
               return ([x] ++ "." ++ [y] ++ "," ++ xs)

-- parse decimal "2.4" = [(2.4,"")] 
decimal :: Parser Float
decimal = do n1 <- digit
             char '.'
             n2 <- digit
             return (read ([n1] ++ "." ++ [n2])) 

listaDeDecimales :: Parser [Float]
listaDeDecimales = sepBy decimal (char ',')

vectores2 :: Parser [Float]
vectores2 = do char '['
               x <- digit 
               char '.'
               y <- digit
               char ','
               xs <- listaDeDecimales
               char ']'
               return ((read ([x] ++ "." ++ [y])):xs) 

listaDeDecimales' :: Parser Float 
listaDeDecimales' = decimal <|> (do char ','
                                    decimal)

vectores3 :: Parser [Float]
vectores3 = do char '['
               --xs <- many listaDeDecimales'
               xs <- listaDeDecimales
               char ']'
               return xs

-- 3
-- Le paso ['x', 34] y retorna [C 'x', I 34]

data Elemento = I Int | C Char deriving Show

type ListaH = [Elemento]

caracter :: Parser Elemento
caracter = do char '\''
              c <- letter
              char '\''
              return (C c)

numero :: Parser Elemento
numero = do n <- int 
            return (I n)

elemento :: Parser Elemento 
elemento = caracter <|> numero 

elementos :: Parser ListaH 
elementos = many (elemento <|> (do char ','
                                   elemento))

pListaH :: Parser ListaH
pListaH = do char '['
             xs <- sepBy elemento (char ',')
             char ']'
             return xs

pListaH' :: Parser ListaH 
pListaH' = do char '['
              xs <- elementos
              char ']'
              return xs