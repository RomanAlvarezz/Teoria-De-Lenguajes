module Main where

{- 
En esta version el preprocesador genera un:
    Seq asigParams 
        (Seq (expandFuncCalls cuerpo env) (Let var retorno))

Y el eval se encarga de eliminar todas las variables que fueron creadas a partir de los parametros de funciones y dentro 
del cuerpo de funciones.
 -}

import System.Environment (getArgs,getProgName)
import Parser(parseComm)
import Preprocesador (preprocesar)

-- Modificar este import para usar diferentes evaluadores
import Eval
import AST
---------------------------------------------------------

main :: IO ()
main = do args <- getArgs
          case args of
             []      -> printHelp
             (arg:_) -> run arg

-- Ejecuta un programa a partir de su archivo fuente
run :: [Char] -> IO ()
run ifile = do
    s <- readFile ifile
    --putStrLn $ "Contenido del archivo:\n" ++ s  -- Debug: mostrar contenido
    case parseComm ifile s of 
        Left err -> error ("Error de parsing: " ++ show err)  -- Manejar errores del parser
        --Right comm -> print (eval comm)  -- Evaluar el comando si el parsing fue exitoso
        --Right comm -> print (preprocesar comm)
        Right comm -> print (eval (preprocesar comm))
        --Right comm -> print comm
printHelp :: IO ()
printHelp = do name <- getProgName
               if name /= "<interactive>" then
                  putStrLn ("Intérprete de LIS (TP4).\n" ++
                         "Pase como argumento el nombre del archivo a ejecutar.\n"++
                         "Por ejemplo: "++name++" fact.lis\n")
                                         else
                  putStrLn ("Intérprete de LIS (TP4) en modo interactivo.\n" ++
                         "Pase como argumento a la función run "++
                         "una cadena con el nombre del archivo a ejecutar.\n"++
                         "Por ejemplo: run \"fact.lis\"\n")