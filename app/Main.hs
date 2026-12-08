module Main (main) where

import HaskLab.Audit (Audit, Reportable (..), runAudit)
import HaskLab.Engine (analyzeNumber, pythagorean)
import HaskLab.Query (Command (..), evalQuery, parseCommand)
import System.IO (hFlush, isEOF, stdout)

main :: IO ()
main = replLoop False --domyslnie wylaczone wyswietlanie krokow posrednich

--petla glowna
replLoop :: Bool -> IO ()
replLoop traceOn = do
    putStr "hasklab> "
    hFlush stdout --wyswietla napis przed wpisaniem wartosci
    eof <- isEOF
    if eof
        then return ()
        else do
            line <- getLine
            case words line of --podzial wczytanego wiersza na pojedyncze slowa
                [] -> replLoop traceOn
                [":quit"] -> return ()
                [":help"] -> do
                    printHelp
                    replLoop traceOn
                [":trace", "on"] -> do
                    putStrLn "[INFO] Sledzenie monady Audit: WLACZONE"
                    replLoop True
                [":trace", "off"] -> do
                    putStrLn "[INFO] Sledzenie monady Audit: WYLACZONE"
                    replLoop False
                _ -> case parseCommand line of --zapytanie do query
                    Left err -> do --query zwqrocilo blad
                        putStrLn ("[BLAD] " ++ err)
                        replLoop traceOn
                    Right cmd -> do
                        executeCommand traceOn cmd --przekazanie polecenia
                        replLoop traceOn --powrot wyniku

--wywolanie logiki obliczeniowej (wywolanie funkcji z modulu i przekazanie zwroconej wartosci do wypisania)
executeCommand :: Bool -> Command -> IO ()
executeCommand traceOn cmd = case cmd of
    CmdAnalyze n -> printAudited traceOn (analyzeNumber n)
    CmdQuery q -> printAudited traceOn (evalQuery q)
    CmdVariant arg -> printAudited traceOn (pythagorean arg)

--wyswietlanie wyniku
printAudited :: Reportable a => Bool -> Audit a -> IO ()
printAudited traceOn auditVal = do
    let (result, logMsgs) = runAudit auditVal --rozdzielenie wyniku i listy logow
    if traceOn
        then mapM_ (\msg -> putStrLn ("[AUDIT] " ++ msg)) logMsgs
        else return ()
    putStrLn ("Wynik: " ++ toReport result)

printHelp :: IO ()
printHelp = do
    putStrLn "Dostepne polecenia:"
    putStrLn "  analyze <n>"
    putStrLn "  <list|count|sum|max> <take|upto> <n> <primes|fib|nat> [ONP...]"
    putStrLn "  :trace on | :trace off | :help | :quit"