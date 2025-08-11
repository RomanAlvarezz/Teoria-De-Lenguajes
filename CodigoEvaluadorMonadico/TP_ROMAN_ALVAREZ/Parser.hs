module Parser where
import Text.ParserCombinators.Parsec
import Text.Parsec.Token
import Text.Parsec.Language (emptyDef)
import AST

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
                        "func", "return","swap","snd","fst"]
  , reservedOpNames = ["+","-","*","/","<",">","&","|","=",";","~",":="]
  })

-----------------------------------
-- Parser de expresiones enteras --
-----------------------------------
intexp :: Parser IntExp
intexp = chainl1 term addopp

term = chainl1 factor multopp

factor = try exprTupla
     <|> try exprSwap
     <|> try exprFst
     <|> try exprSnd
     <|> try exprFuncCall
     <|> try (parens lis intexp)
     <|> try exprNegativa
     <|> try exprConstante
     <|> try exprVariable

exprVariable = do 
  var <- identifier lis
  return (Var var)

exprConstante = do 
  n <- integer lis
  return (Const (fromInteger n))

exprNegativa = do 
  reservedOp lis "-"
  f <- factor
  return (UMinus f)

exprTupla = do
  xs <- parens lis (intexp `sepBy1` comma lis)
  return (Tup xs)

exprSwap = do
  reserved lis "swap"
  n <- factor
  return (Swap n)

exprFst = do
  reserved lis "fst"
  n <- factor
  return (Fst n)

exprSnd = do
  reserved lis "snd"
  n <- factor
  return (Snd n)

exprFuncCall = do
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
  b1 <- intexp
  op <- compopp
  b2 <- intexp
  return (op b1 b2)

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
    <|> try whileComm
    <|> try repeatComm
    <|> try letComm
    <|> try forInComm
    <|> try funcDefComm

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

whileComm = do 
  reserved lis "while"
  cond <- boolexp
  reserved lis "do"
  cuerpo <- comm
  reserved lis "end"
  return (While cond cuerpo)

repeatComm = do
  reserved lis "repeat"
  c <- comm
  reserved lis "until"
  cond <- boolexp
  reserved lis "end"
  return (Repeat c cond)

-- Parser del comando For
forInComm = do
  reserved lis "for"
  var <- identifier lis
  reserved lis "in"
  tup <- tuplaForIn
  reserved lis "do"
  c <- comm
  reserved lis "end"
  return (ForIn var tup c)

tuplaForIn = do
  xs <- parens lis (intexp `sepBy1` comma lis)
  return xs

-- FORIN CLASICO (solo trabaja con tuplas de dos elementos)
-- forInComm = do
--   reserved lis "for"
--   v <- identifier lis
--   reserved lis "in"
--   (e1, e2) <- parens lis tuplaForIn
--   reserved lis "do"
--   c <- comm
--   reserved lis "end"
--   return (ForIn v e1 e2 c)

-- tuplaForIn = do 
--   a <- intexp
--   comma lis
--   b <- intexp
--   return (a, b)

-- Parser de definición de funciones (FuncDef)
funcDefComm = do
  reserved lis "func"
  nombreFuncion <- identifier lis
  params <- parens lis (identifier lis `sepBy` comma lis)
  symbol lis "{"
  cuerpo <- comm
  reserved lis "return"
  retorno <- intexp
  symbol lis "}"
  return (FuncDef nombreFuncion params cuerpo retorno)

letComm = do
  str <- identifier lis
  reservedOp lis ":="
  e <- intexp
  return (Let str e)

------------------------------------
-- Funcion de parseo
------------------------------------
parseComm :: SourceName -> String -> Either ParseError Comm
parseComm = parse (totParser comm)
