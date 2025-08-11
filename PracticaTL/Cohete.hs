import Control.Concurrent (threadDelay)

countdown :: Int -> IO ()
countdown n = do
    putStrLn (show n ++ "...")
    threadDelay 1000000  -- 1 segundo
    if n > 1 then countdown (n-1) else return ()

main :: IO ()
main = do
    putStrLn "Iniciando cuenta regresiva:"
    countdown 10
    putStrLn "¡Despegue!"