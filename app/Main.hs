module Main (main) where

import Data.Char (isSpace)
import HaskLab.Audit (Audit, Reportable (..), runAudit)
import HaskLab.Engine (analyzeNumber, pythagorean)
import HaskLab.Query
    ( BST (..)
    , Command (..)
    , evalQuery
    , insertBST
    , lookupBST
    , parseCommand
    , parseLetCommand
    , toListBST
    )
import System.IO (hFlush, isEOF, stdout)

main :: IO ()
main = replLoop False Empty --domyslnie wylaczone sledzenie i puste drzewo zmiennych

--petla glowna przekazujaca flage traceOn oraz aktualne drzewo zmiennych
replLoop :: Bool -> BST String String -> IO ()
replLoop traceOn vars = do
    putStr "hasklab> "
    hFlush stdout --wyswietla napis przed wpisaniem wartosci
    eof <- isEOF
    if eof
        then return ()
        else do
            line <- getLine
            case words line of --podzial wczytanego wiersza na pojedyncze slowa
                [] -> replLoop traceOn vars
                [":quit"] -> return ()
                [":help"] -> do
                    printHelp
                    replLoop traceOn vars
                [":trace", "on"] -> do
                    putStrLn "[INFO] Sledzenie monady Audit: WLACZONE"
                    replLoop True vars
                [":trace", "off"] -> do
                    putStrLn "[INFO] Sledzenie monady Audit: WYLACZONE"
                    replLoop False vars
                -- wyswietlenie wszystkich zapisanych zmiennych z drzewa BST
                [":vars"] -> do
                    printVars vars
                    replLoop traceOn vars
                (":vars" : _) -> do
                    putStrLn "[BLAD] Uzycie: :vars"
                    replLoop traceOn vars
                -- wyswietlenie konkretnej zmiennej z drzewa BST
                [":show", varName] -> do
                    case lookupBST varName vars of
                        Just val -> putStrLn ("[BST] " ++ varName ++ " = " ++ val)
                        Nothing -> putStrLn ("[BLAD] Nie znaleziono zmiennej: " ++ varName)
                    replLoop traceOn vars
                (":show" : _) -> do
                    putStrLn "[BLAD] Uzycie: :show <nazwa>"
                    replLoop traceOn vars
                -- zapisanie wyniku polecenia pod nowa nazwa w drzewie BST
                (":let" : _) -> do
                    -- ucinamy spacje z poczatku i 4 znaki ":let", reszte oddajemy do parsera
                    let rawAfterLet = drop 4 (dropWhile isSpace line)
                    case parseLetCommand rawAfterLet of
                        Left err -> do
                            putStrLn ("[BLAD] " ++ err)
                            replLoop traceOn vars
                        Right (varName, cmd) -> do
                            reportText <- executeCommand traceOn cmd
                            -- tworzymy zaktualizowane drzewo z nowa zmienna
                            let updatedVars = insertBST varName reportText vars
                            putStrLn ("[BST] Zapisano zmienna: " ++ varName)
                            replLoop traceOn updatedVars
                _ -> case parseCommand line of --zapytanie do query
                    Left err -> do --query zwqrocilo blad
                        putStrLn ("[BLAD] " ++ err)
                        replLoop traceOn vars
                    Right cmd -> do
                        _ <- executeCommand traceOn cmd --przekazanie polecenia
                        replLoop traceOn vars --powrot do petli z niezmienionym drzewem

--wywolanie logiki obliczeniowej i zwrocenie wyniku jako napis (przydatne dla :let)
executeCommand :: Bool -> Command -> IO String
executeCommand traceOn cmd = case cmd of
    CmdAnalyze n -> printAudited traceOn (analyzeNumber n)
    CmdQuery q -> printAudited traceOn (evalQuery q)
    CmdVariant arg -> printAudited traceOn (pythagorean arg)

--wyswietlanie wyniku oraz zwrocenie jego tekstowej postaci
printAudited :: Reportable a => Bool -> Audit a -> IO String
printAudited traceOn auditVal = do
    let (result, logMsgs) = runAudit auditVal --rozdzielenie wyniku i listy logow
        reportText = toReport result
    if traceOn
        then mapM_ (\msg -> putStrLn ("[AUDIT] " ++ msg)) logMsgs
        else return ()
    putStrLn ("Wynik: " ++ reportText)
    return reportText

-- wypisuje wszystkie zmienne zapisane w drzewie BST
printVars :: BST String String -> IO ()
printVars vars = case toListBST vars of
    [] -> putStrLn "Brak zapisanych zmiennych."
    entries -> mapM_ (\(k, v) -> putStrLn (k ++ " = " ++ v)) entries

printHelp :: IO ()
printHelp = do
    putStrLn "Dostepne polecenia:"
    putStrLn "  analyze <n>"
    putStrLn "  pythagorean <n>"
    putStrLn "  <list|count|sum|max> <take|upto> <n> <primes|fib|nat> [ONP...]"
    putStrLn "  :let <nazwa> = <polecenie> | :vars | :show <nazwa>"
    putStrLn "  :trace on | :trace off | :help | :quit"