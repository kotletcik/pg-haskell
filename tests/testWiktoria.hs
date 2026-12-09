module Main (main) where

import Data.Char (isSpace)
import Data.List (isPrefixOf)
import HaskLab.Audit (Audit (..), evalAudit, runAudit, tellAudit)
import HaskLab.Query
    ( BST (..)
    , Command (..)
    , insertBST
    , lookupBST
    , parseCommand
    , parseLetCommand
    , toListBST
    )
import System.Exit (exitFailure, exitSuccess)

-- funkcja pomocnicza: sprawdza, czy oczekiwany wynik (expected) jest rowny otrzymanemu (actual)
-- zwraca True jesli test przeszedl, albo False i wypisuje blad w konsoli
assertEqual :: (Eq a, Show a) => String -> a -> a -> IO Bool
assertEqual label expected actual
    | expected == actual = do
        putStrLn ("[OK]   " ++ label)
        return True
    | otherwise = do
        putStrLn ("[FAIL] " ++ label ++ " | oczekiwano: " ++ show expected ++ ", otrzymano: " ++ show actual)
        return False

-- skrot do sprawdzania warunkow logicznych (czy wyrazenie zwraca True)
assertTrue :: String -> Bool -> IO Bool
assertTrue label cond = assertEqual label True cond

-- sprawdza, czy parser zwrocil blad (czyli konstruktor Left), a nie poprawny wynik Right
assertLeft :: Show a => String -> Either String a -> IO Bool
assertLeft label (Left _) = do
    putStrLn ("[OK]   " ++ label)
    return True
assertLeft label (Right val) = do
    putStrLn ("[FAIL] " ++ label ++ " | oczekiwano Left, otrzymano: Right " ++ show val)
    return False

-- zestaw testow sprawdzajacych wlasna monade Audit oraz jej instancje (Functor, Applicative, Monad)
testAudit :: IO [Bool]
testAudit =
    let -- przykladowa wartosc w monadzie Audit z jednym wpisem w dzienniku
        m :: Audit Integer
        m = Audit ["krok1"] 10
        -- dwie przykladowe funkcje monadyczne dopisujace swoje logi
        f :: Integer -> Audit Integer
        f x = Audit ["f"] (x * 2)
        g :: Integer -> Audit Integer
        g x = Audit ["g"] (x + 5)
    in sequence
        [ -- prawo funktora 1: fmap id nie zmienia ani wartosci, ani logow
          assertEqual "Audit Functor: id" m (fmap id m)
        , -- prawo funktora 2: zlozenie funkcji w fmap dziala tak samo jak dwa osobne fmap
          assertEqual "Audit Functor: kompozycja"
            (fmap ((+ 1) . (* 2)) m)
            ((fmap (+ 1) . fmap (* 2)) m)
        , -- Applicative: przy laczeniu funkcji z wartoscia listy logow sklejaja sie po kolei
          assertEqual "Audit Applicative: laczenie logow"
            (Audit ["f", "x"] (5 :: Integer))
            (Audit ["f"] (+ 1) <*> Audit ["x"] (4 :: Integer))
        , -- prawo monady 1 (lewa identycznosc): return x >>= f daje to samo co f x
          assertEqual "Audit Monad: lewa identycznosc" (f 10) (return 10 >>= f)
        , -- prawo monady 2 (prawa identycznosc): m >>= return nie zmienia m
          assertEqual "Audit Monad: prawa identycznosc" m (m >>= return)
        , -- prawo monady 3 (lacznosc): kolejnosc nawiasow przy laczeniu >>= nie ma znaczenia
          assertEqual "Audit Monad: lacznosc" ((m >>= f) >>= g) (m >>= (\x -> f x >>= g))
        , -- sprawdzamy, czy tellAudit dopisuje komunikat, a runAudit zwraca pare (wynik, logi)
          assertEqual "Audit: tellAudit i runAudit"
            (42 :: Integer, ["log"])
            (runAudit (tellAudit "log" >> return 42))
        , -- sprawdzamy, czy evalAudit wyciaga sam wynik i odrzuca logi
          assertEqual "Audit: evalAudit"
            "wynik"
            (evalAudit (Audit ["a", "b"] "wynik"))
        ]

-- zestaw testow sprawdzajacych drzewo BST oraz parser polecenia :let
testBST :: IO [Bool]
testBST =
    let -- puste drzewo startowe
        tree0 :: BST String String
        tree0 = Empty
        -- wstawiamy trzy zmienne w roznej kolejnosci ("m", potem "a", potem "x")
        tree1 = insertBST "x" "44" (insertBST "a" "12" (insertBST "m" "99" tree0))
        -- nadpisujemy istniejaca zmienna "x" nowa wartoscia "100"
        tree2 = insertBST "x" "100" tree1
    in sequence
        [ -- puste drzewo po zamianie na liste powinno byc puste
          assertEqual "BST: puste drzewo toListBST" [] (toListBST tree0)
        , -- szukanie w pustym drzewie zwraca Nothing
          assertEqual "BST: lookupBST na pustym" Nothing (lookupBST "x" tree0)
        , -- szukanie zapisanej zmiennej zwraca Just wartosc
          assertEqual "BST: lookupBST istniejacy klucz" (Just "44") (lookupBST "x" tree1)
        , -- szukanie zmiennej, ktorej nie ma w drzewie, zwraca Nothing
          assertEqual "BST: lookupBST brak klucza" Nothing (lookupBST "z" tree1)
        , -- po ponownym wstawieniu pod tym samym kluczem wartosc zostaje zaktualizowana
          assertEqual "BST: nadpisanie istniejacego klucza" (Just "100") (lookupBST "x" tree2)
        , -- przejscie in-order zwraca pary posortowane alfabetycznie wedlug nazw zmiennych
          assertEqual "BST: sortowanie alfabetyczne in-order"
            [("a", "12"), ("m", "99"), ("x", "100")]
            (toListBST tree2)
        , -- poprawna skladnia :let rozbija wpis na nazwe zmiennej i sparsowana komende
          assertEqual "BST parser :let poprawny"
            (Right ("zmienna", CmdAnalyze 284))
            (parseLetCommand " zmienna = analyze 284")
        , -- brak znaku '=' w poleceniu :let powinien zwrocic blad Left
          assertLeft "BST parser :let brak znaku =" (parseLetCommand "zmienna analyze 284")
        , -- pusta nazwa przed znakiem '=' powinna zwrocic blad Left
          assertLeft "BST parser :let pusta nazwa" (parseLetCommand " = analyze 284")
        , -- nazwa zmiennej ze spacja w srodku powinna zwrocic blad Left
          assertLeft "BST parser :let spacja w nazwie" (parseLetCommand "a b = analyze 284")
        ]

-- pomocnicza atrapa wyniku komendy, zeby przetestowac logike REPL bez odpalania pelnych obliczen
mockReport :: Command -> String
mockReport (CmdAnalyze n) = "analyze:" ++ show n
mockReport (CmdQuery _) = "query:ok"
mockReport (CmdVariant n) = "pythagorean:" ++ show n

-- symuluje jeden krok petli replLoop z pliku Main.hs
-- przyjmuje aktualny stan (flaga traceOn, drzewo zmiennych, lista wypisanych komunikatow) oraz jeden wiersz wejscia
stepRepl :: (Bool, BST String String, [String]) -> String -> (Bool, BST String String, [String])
stepRepl (traceOn, vars, out) line =
    case words line of
        [] -> (traceOn, vars, out)
        [":quit"] -> (traceOn, vars, out)
        [":help"] -> (traceOn, vars, out ++ ["Dostepne polecenia:"])
        -- przelaczenie flagi traceOn na True / False
        [":trace", "on"] -> (True, vars, out ++ ["[INFO] Sledzenie monady Audit: WLACZONE"])
        [":trace", "off"] -> (False, vars, out ++ ["[INFO] Sledzenie monady Audit: WYLACZONE"])
        -- wypisanie zawartosci drzewa BST
        [":vars"] ->
            let entries = case toListBST vars of
                    [] -> ["Brak zapisanych zmiennych."]
                    xs -> map (\(k, v) -> k ++ " = " ++ v) xs
            in (traceOn, vars, out ++ entries)
        (":vars" : _) -> (traceOn, vars, out ++ ["[BLAD] Uzycie: :vars"])
        -- odczyt pojedynczej zmiennej z drzewa BST
        [":show", varName] ->
            let msg = case lookupBST varName vars of
                    Just val -> varName ++ " = " ++ val
                    Nothing -> "[BLAD] Nie znaleziono zmiennej: " ++ varName
            in (traceOn, vars, out ++ [msg])
        (":show" : _) -> (traceOn, vars, out ++ ["[BLAD] Uzycie: :show <nazwa>"])
        -- zapis nowej zmiennej do drzewa BST
        (":let" : _) ->
            let rawAfterLet = drop 4 (dropWhile isSpace line)
            in case parseLetCommand rawAfterLet of
                Left err -> (traceOn, vars, out ++ ["[BLAD] " ++ err])
                Right (varName, cmd) ->
                    let reportText = mockReport cmd
                        updatedVars = insertBST varName reportText vars
                    in (traceOn, updatedVars, out ++ ["Wynik: " ++ reportText, "[INFO] Zapisano zmienna: " ++ varName])
        -- zwykle polecenie (analyze, pythagorean lub zapytanie)
        _ ->
            case parseCommand line of
                Left err -> (traceOn, vars, out ++ ["[BLAD] " ++ err])
                Right cmd -> (traceOn, vars, out ++ ["Wynik: " ++ mockReport cmd])

-- testuje przejscia stanow w petli REPL (wlaczanie trace, zapis przez :let, odczyt przez :vars i :show)
testMainLogic :: IO [Bool]
testMainLogic =
    let -- symulowana sesja uzytkownika krok po kroku
        commands =
            [ ":trace on"
            , ":let x = analyze 284"
            , ":vars"
            , ":show x"
            , ":show brak"
            , ":trace off"
            ]
        -- przepuszczamy wszystkie komendy przez stepRepl zaczynajac od stanu poczatkowego
        (finalTrace, finalVars, outputs) = foldl stepRepl (False, Empty, []) commands
    in sequence
        [ -- na koncu sesji traceOn powinno byc wylaczone (False)
          assertEqual "Main: koncowy stan traceOff" False finalTrace
        , -- zmienna "x" powinna pozostac w koncowym drzewie BST
          assertEqual "Main: zmienna zapisana w BST" (Just "analyze:284") (lookupBST "x" finalVars)
        , -- sprawdzamy, czy na wyjsciu pojawil sie komunikat o wlaczeniu sledzenia
          assertTrue "Main: komunikat wlaczenia trace"
            ("[INFO] Sledzenie monady Audit: WLACZONE" `elem` outputs)
        , -- sprawdzamy, czy :vars oraz :show wypisaly poprawna wartosc zmiennej x
          assertTrue "Main: wynik :vars i :show"
            ("x = analyze:284" `elem` outputs)
        , -- sprawdzamy, czy proba odczytu nieistniejacej zmiennej dala komunikat [BLAD]
          assertTrue "Main: obsluga nieistniejacej zmiennej"
            ("[BLAD] Nie znaleziono zmiennej: brak" `elem` outputs)
        ]

-- wczytuje plik EXAMPLES.txt z dysku i sprawdza, czy spelnia wymagania z instrukcji projektu
testExamplesFile :: IO [Bool]
testExamplesFile = do
    content <- readFile "EXAMPLES.txt"
    let -- odfiltrowujemy ewentualne puste linie z pliku
        cmdLines = filter (not . null . words) (lines content)
        -- przepuszczamy wszystkie linie z EXAMPLES.txt przez symulacje REPL
        (_, finalVars, outputs) = foldl stepRepl (False, Empty, []) cmdLines
        -- sprawdzamy, czy w wynikach pojawil sie co najmniej jeden blad skladni oraz zapis zmiennej
        hasErrorLine = any ("[BLAD]" `isPrefixOf`) outputs
        hasSavedVar = any ("[INFO] Zapisano zmienna:" `isPrefixOf`) outputs
    sequence
        [ -- regulamin wymaga minimum 6 polecen w pliku demonstracyjnym
          assertTrue "EXAMPLES.txt: zawiera co najmniej 6 polecen" (length cmdLines >= 6)
        , -- plik powinien zamykac sesje poleceniem :quit
          assertTrue "EXAMPLES.txt: konczy sie poleceniem :quit" ([":quit"] `elem` map words cmdLines)
        , -- musi zawierac przypadek blednej skladni zwracajacy [BLAD]
          assertTrue "EXAMPLES.txt: zawiera przypadek blednej skladni" hasErrorLine
        , -- sprawdzamy, czy w pliku uzyto polecenia :let zapisujacego zmienne
          assertTrue "EXAMPLES.txt: zapisuje zmienne przez :let" hasSavedVar
        , -- upewniamy sie, ze po wykonaniu pliku drzewo BST przechowuje zapisane zmienne
          assertTrue "EXAMPLES.txt: drzewo BST nie jest puste po wykonaniu" (not (null (toListBST finalVars)))
        ]

-- punkt wejscia skryptu testowego: uruchamia wszystkie grupy testow i zlicza wyniki
main :: IO ()
main = do
    -- wykonujemy kolejno wszystkie cztery zestawy testow i laczymy wyniki w jedna liste Bool
    results <- fmap concat (sequence [testAudit, testBST, testMainLogic, testExamplesFile])
    let passed = length (filter id results)
        total = length results
    putStrLn ("Podsumowanie: " ++ show passed ++ "/" ++ show total ++ " testow zakonczonych sukcesem.")
    -- jesli wszystkie testy zwrocily True, konczymy program sukcesem (kod 0), inaczej bledem (kod 1)
    if and results
        then exitSuccess
        else exitFailure