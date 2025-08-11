-- Parser.hs actualizado con tuplas, ForIn y Func (con preprocessing)
-- Este es en realidad el ParserExtension2.hs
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

-- Analizador de Tokens
lis :: TokenParser u
lis = makeTokenParser (emptyDef
  { commentStart    = "/*"
  , commentEnd      = "*/"
  , commentLine     = "//"
  , reservedNames   = ["true","false","skip","if","then","else","end",
                        "while","do","repeat","until","for","in",
                        "func","return"]
  , reservedOpNames = ["+","-","*","/","<",">","&","|","=",";","~",":="]
  })

----------------------------------
-- Parser de expresiones enteras
----------------------------------
intexp :: Parser IntExp
intexp = chainl1 term addopp

term = chainl1 factor multopp

factor = try tupleExpr
     <|> try swapExpr
     <|> try fstExpr
     <|> try sndExpr
     <|> try funcCallExpr
     <|> try (parens lis intexp)
     <|> try (do { reservedOp lis "-"; f <- factor; return (UMinus f) })
     <|> try (do { n <- integer lis; return (Const n) })
     <|> try (do { str <- identifier lis; return (Var str) })

tupleExpr = do
  es <- parens lis (intExpList `sepBy1` comma lis)
  return (Tup es)

swapExpr = do
  reserved lis "swap"
  e <- factor
  return (Swap e)

fstExpr = do
  reserved lis "fst"
  e <- factor
  return (Fst e)

sndExpr = do
  reserved lis "snd"
  e <- factor
  return (Snd e)

funcCallExpr = do
  fname <- identifier lis
  args <- parens lis (intExpList `sepBy` comma lis)
  return (expandFunctionCall fname args) -- el preprocesamiento ocurre aqui

intExpList :: Parser IntExp
intExpList = intexp

multopp = (reservedOp lis "*" >> return Times)
      <|> (reservedOp lis "/" >> return Div)

addopp = (reservedOp lis "+" >> return Plus)
     <|> (reservedOp lis "-" >> return Minus)

----------------------------------
-- Parser de expresiones booleanas
----------------------------------
boolexp :: Parser BoolExp
boolexp = chainl1 boolexp2 (reservedOp lis "|" >> return Or)
boolexp2 = chainl1 boolexp3 (reservedOp lis "&" >> return And)
boolexp3 = try (parens lis boolexp)
       <|> try (reservedOp lis "~" >> boolexp3 >>= return . Not)
       <|> intcomp
       <|> boolvalue

intcomp = do
  i1 <- intexp
  op <- compopp
  i2 <- intexp
  return (op i1 i2)

compopp = (reservedOp lis "=" >> return Eq)
      <|> (reservedOp lis "<" >> return Lt)
      <|> (reservedOp lis ">" >> return Gt)

boolvalue = (reserved lis "true" >> return BTrue)
        <|> (reserved lis "false" >> return BFalse)

----------------------------------
-- Parser de comandos
----------------------------------
comm :: Parser Comm
comm = chainl1 comm2 (reservedOp lis ";" >> return Seq)

comm2 = try (reserved lis "skip" >> return Skip)
    <|> try ifComm
    <|> try repeatComm
    <|> try forInComm
    <|> try funcDefComm
    <|> try letComm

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
  (e1, e2) <- parens lis $ do
    a <- intexp
    comma lis
    b <- intexp
    return (a, b)
  reserved lis "do"
  c <- comm
  reserved lis "end"
  return (ForIn v e1 e2 c)

funcDefComm = do
  reserved lis "func"
  fname <- identifier lis
  ps <- parens lis (identifier lis `sepBy` comma lis)
  body <- braces lis $ do
    c <- comm
    reserved lis "return"
    e <- intexp
    return (c, e)
  return (FuncDef fname ps (fst body) (snd body))

letComm = do
  str <- identifier lis
  reservedOp lis ":="
  e <- intexp
  return (Let str e)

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
