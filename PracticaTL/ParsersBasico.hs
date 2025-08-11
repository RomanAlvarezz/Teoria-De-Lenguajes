type Parser a = String -> [(a,String)]

item :: Parser Char
item = \input -> case input of
                      [] -> []
                      (x:xs) -> [(x,xs)]

failure :: Parser a
failure = \input -> []

returnn :: a -> Parser a
returnn v = \input -> [(v,input)] 

parse :: Parser a -> String -> [(a,String)]
parse p inp = p inp 

(<|>) :: Parser a -> Parser a -> Parser a
p <|> q = \inp -> case p inp of
            [] -> parse q inp
            [(v, out)] -> [(v, out)]