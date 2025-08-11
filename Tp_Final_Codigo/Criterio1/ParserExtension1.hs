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
lis = makeTokenParser (emptyDef   { commentStart  = "/*"
                                  , commentEnd    = "*/"
                                  , commentLine   = "//"
                                  , reservedNames = ["true","false","skip","if",
                                                     "then","else","end",
                                                     "while","do", "repeat", "for", "in", "func", "return"]
                                  , reservedOpNames = [  "+"
                                                       , "-"
                                                       , "*"
                                                       , "/"
                                                       , "<"
                                                       , ">"
                                                       , "&"
                                                       , "|"
                                                       , "="
                                                       , ";"
                                                       , "~"
                                                       , ":="
                                                       , ","
                                                       ]
                                   }
                                 )

------------------------------------
-- Parser de expressiones enteras --
------------------------------------
intexp :: Parser IntExp
intexp = try tupleExpr
      <|> try swapExpr
      <|> try fstExpr
      <|> try sndExpr
      <|> try funcCallExpr
      <|> chainl1 term addopp

term = chainl1 factor multopp

factor = try (parens lis intexp)
         <|> try (do reservedOp lis "-"
                     f <- factor
                     return (UMinus f))
         <|> try (do n <- integer lis
                     return (Const n))
         <|> try (do str <- identifier lis
                     return (Var str))

addopp = try (do reservedOp lis "+"; return Plus)
      <|> try (do reservedOp lis "-"; return Minus)

multopp = try (do reservedOp lis "*"; return Times)
        <|> try (do reservedOp lis "/"; return Div)

intExpList :: Parser [IntExp]
intExpList = sepBy1 intexp (reservedOp lis ",")

tupleExpr :: Parser IntExp
tupleExpr = do
  es <- parens lis intExpList
  return (Tup es)

swapExpr :: Parser IntExp
swapExpr = do
  reserved lis "swap"
  e <- intexp
  return (Swap e)

fstExpr :: Parser IntExp
fstExpr = do
  reserved lis "fst"
  e <- intexp
  return (Fst e)

sndExpr :: Parser IntExp
sndExpr = do
  reserved lis "snd"
  e <- intexp
  return (Snd e)

funcCallExpr :: Parser IntExp
funcCallExpr = do
  fname <- identifier lis
  args <- parens lis intExpList
  return (expandFuncCall fname args) -- placeholder que implementarás para reemplazar llamadas

-----------------------------------
--- Parser de expressiones booleanas
------------------------------------
boolexp :: Parser BoolExp
boolexp  = chainl1 boolexp2 (try (do reservedOp lis "|"; return Or))
boolexp2 = chainl1 boolexp3 (try (do reservedOp lis "&"; return And))
boolexp3 = try (parens lis boolexp)
       <|> try (do reservedOp lis "~"
                   b <- boolexp3
                   return (Not b))
       <|> intcomp
       <|> boolvalue

intcomp = try (do i <- intexp
                  c <- compopp
                  j <- intexp
                  return (c i j))

compopp = try (do reservedOp lis "="; return Eq)
      <|> try (do reservedOp lis "<"; return Lt)
      <|> try (do reservedOp lis ">"; return Gt)

boolvalue = try (do reserved lis "true"; return BTrue)
        <|> try (do reserved lis "false"; return BFalse)

-----------------------------------
--- Parser de comandos
-----------------------------------
comm :: Parser Comm
comm = chainl1 comm2 (try (do reservedOp lis ";"; return Seq))

comm2 = try (do reserved lis "skip"; return Skip)
    <|> try ifComm
    <|> try repeatComm
    <|> try forinComm
    <|> try funcDefComm
    <|> try (do str <- identifier lis
                reservedOp lis ":="
                e <- intexp
                return (Let str e))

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

forinComm = do
  reserved lis "for"
  v <- identifier lis
  reserved lis "in"
  symbol lis "("
  e1 <- intexp
  reservedOp lis ","
  e2 <- intexp
  symbol lis ")"
  reserved lis "do"
  c <- comm
  reserved lis "end"
  return (ForIn v e1 e2 c)

funcDefComm = do
  reserved lis "func"
  fname <- identifier lis
  params <- parens lis (sepBy (identifier lis) (reservedOp lis ","))
  symbol lis "{" -- opcional si se quiere simular bloque
  body <- comm
  reserved lis "return"
  ret <- intexp
  symbol lis "}"
  return (FuncDef fname params body ret)

------------------------------------
-- Funcion de parseo
------------------------------------
parseComm :: SourceName -> String -> Either ParseError Comm
parseComm = parse (totParser comm)
