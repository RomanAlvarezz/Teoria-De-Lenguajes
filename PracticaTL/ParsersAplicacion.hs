import Parsing
import Control.Monad
import Control.Applicative ((<|>))
import Data.Char 

listaDeNumeros1 :: Parser String
listaDeNumeros1 = do char '['
                     d <- digit
                     ds <- many (do char ','
                                    digit)
                     char ']'
                     return (d : ds)

listaDeNumeros2 :: Parser Int 
listaDeNumeros2 = do char '['
                     xs <- many listarNumeros 
                     char ']'
                     return (read xs)

listarNumeros :: Parser Char 
listarNumeros = digit <|> (do char ','
                              digit)

firstTwoLetters :: Parser (Char,Char)
firstTwoLetters = do a <- item
                     item 
                     c <- item 
                     return (a,c)

letters :: Parser String
letters = do xs <- many1 letter 
             return xs

letters' :: Parser String 
letters' = many letter

minuscula :: Parser Char
minuscula = sat isLower

minusculas :: Parser String
minusculas = many (sat isLower)

mayuscula :: Parser Char
mayuscula = sat isUpper

mayusculas :: Parser String
mayusculas = many (sat isUpper)

secuenciaAbAb :: Parser String       -- Parse una scuencia de mayuscula minuscula mayuscula minuscula, ejemplo: TiEcIo.....
secuenciaAbAb = sepBy mayuscula minuscula

secuenciauBuB :: Parser String  -- Parsea unasecuencia de minusculas (cero o mas) seguida de 1 mayuscula y asi sucesivamente
secuenciauBuB = many (do many1 minuscula
                         m <- mayuscula 
                         return m)

