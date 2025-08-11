-- Este es en realidad el ParserExtension3.hs
module Parser3 where
import Text.ParserCombinators.Parsec
import Text.Parsec.Token
import Text.Parsec.Language (emptyDef)
import AST2

-- Este Parser implementa tuplas de 2 elementos NO anidados, func(falta preprocesamiento) y forin.

-- Funcion para facilitar el testing del parser.
totParser :: Parser a -> Parser a
totParser p = do
  whiteSpace lis
  t <- p
  eof
  return t

-- Analizador de Tokens | Configuracion del Lenguaje
lis :: TokenParser u
lis = makeTokenParser (emptyDef
  { commentStart    = "/*"
  , commentEnd      = "*/"
  , commentLine     = "//"
  , reservedNames   = ["true","false","skip","if","then","else","end",
                        "while","do","repeat","until","for","in",
                        "func", "return"]
  , reservedOpNames = ["+","-","*","/","<",">","&","|","=",";","~",":=","::="]
  })

-----------------------------------
-- Parser de expresiones enteras --
-----------------------------------
intexp :: Parser IntExp
intexp = chainl1 term addopp

term = chainl1 factor multopp

factor = try fstTup
     <|> try sndTup
     <|> try funcCallExpr
     <|> try (parens lis intexp)
     <|> try exprNegativa
     <|> try exprConstante
     <|> try exprVariable

exprVariable = do 
  str <- identifier lis
  return (Var str)

exprConstante = do 
  n <- integer lis
  return (Const n)

exprNegativa = do 
  reservedOp lis "-"
  f <- factor
  return (UMinus f)

fstTup = do
  reserved lis "fst"
  t <- intTup
  return (Fst t)

sndTup = do
  reserved lis "snd"
  t <- intTup
  return (Snd t)

funcCallExpr = do
  nombreFuncion <- identifier lis
  args <- parens lis (intexp `sepBy` comma lis)
  return (FuncCall nombreFuncion args)

multopp = try parseMultiplicacion <|> try parseDivision

parseMultiplicacion = do
  reservedOp lis "*"
  return Times

parseDivision = do
  reservedOp lis "/"
  return Div

addopp = try parseSuma <|> try parseResta

parseSuma = do 
  reservedOp lis "+"
  return Plus 

parseResta = do 
  reservedOp lis "-"
  return Minus

-------------------------------------
-- Parser de tuplas de enteros ------
-------------------------------------

intTup :: Parser IntTup
intTup = try (parens lis tup) 
     <|> try swpTup
     <|> try tupVar

tup :: Parser IntTup 
tup = do 
  e1 <- intexp 
  comma lis
  e2 <- intexp 
  return (Tup e1 e2) 

swpTup:: Parser IntTup
swpTup = do
  reserved lis "swap"
  t <- intTup
  return (Swp t)

tupVar :: Parser IntTup 
tupVar = do
  str <- identifier lis 
  return (VarTup str)

-------------------------------------
-- Parser de expresiones booleanas --
-------------------------------------
boolexp :: Parser BoolExp

boolexp = chainl1 boolexp2 (try parseOr)
parseOr = do 
  reservedOp lis "|"
  return Or

boolexp2 = chainl1 boolexp3 (try parseAnd)

parseAnd = do 
  reservedOp lis "&"
  return And

boolexp3 = try (parens lis boolexp)
       <|> try boolexpNegada
       <|> intcomp
       <|> boolvalue

boolexpNegada = do
  reservedOp lis "~"
  b <- boolexp3
  return (Not b)

intcomp = do
  i1 <- intexp
  op <- compopp
  i2 <- intexp
  return (op i1 i2)

compopp = try parseIgualdad <|> try parseMenor <|> try parseMayor

parseIgualdad = do
  reservedOp lis "="
  return Eq 

parseMenor = do 
  reservedOp lis "<"
  return Lt

parseMayor = do
  reservedOp lis ">"
  return Gt

boolvalue = try parseTrue <|> try parseFalse

parseTrue = do 
  reservedOp lis "true"
  return BTrue 

parseFalse = do 
  reservedOp lis "false"
  return BFalse

------------------------
-- Parser de comandos --
------------------------

comm :: Parser Comm
comm = chainl1 comm2 (try parseSecuencia)

parseSecuencia = do 
  reservedOp lis ";"
  return Seq

comm2 = try skipComm
    <|> try ifComm
    <|> try repeatComm
    <|> try forInComm
    <|> try letComm
    <|> try funcDefComm
    <|> try letTup

skipComm = do reserved lis "skip"
              return Skip

ifComm = do
  reserved lis "if"
  cond <- boolexp
  reserved lis "then"
  c1 <- comm
  reserved lis "else"
  c2 <- comm
  reserved lis "end"
  return (Cond cond c1 c2)

repeatComm = do
  reserved lis "repeat"
  c <- comm
  reserved lis "until"
  cond <- boolexp
  reserved lis "end"
  return (Repeat c cond)

forInComm = do
  reserved lis "for"
  v <- identifier lis
  reserved lis "in"
  t <- tup
  reserved lis "do"
  c <- comm
  reserved lis "end"
  return (ForIn v t c)

tuplaForIn = do 
  a <- intexp
  comma lis
  b <- intexp
  return (a, b)

-- Parser de definición de funciones (FuncDef)
funcDefComm = do
  reserved lis "func"
  nombreFuncion <- identifier lis
  parametros <- parens lis (identifier lis `sepBy` comma lis)
  symbol lis "{"
  cuerpo <- comm
  reserved lis "return"
  retorno <- intexp
  symbol lis "}"
  return (FuncDef nombreFuncion parametros cuerpo retorno)


letComm = do
  str <- identifier lis
  reservedOp lis ":="
  e <- intexp
  return (Let str e)

letTup = do
  str <- identifier lis
  reservedOp lis "::="
  t <- intTup
  return (LetTup str t)

------------------------------------
-- Preprocesamiento (mock)
------------------------------------
expandFunctionCall :: String -> [IntExp] -> IntExp
expandFunctionCall name args = error "FuncCall expansion should be handled in preprocessing after parsing."

------------------------------------
-- Funcion de parseo
------------------------------------
parseComm :: SourceName -> String -> Either ParseError Comm
parseComm = parse (totParser comm)
