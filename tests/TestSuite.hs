module Main (main) where

import EngineTest (engineTests)
import QueryTest (queryTests)
import System.Exit (exitFailure, exitSuccess)
import TestWiktoria (wiktoriaTests)

-- wypisuje wynik pojedynczego testu z listy par (nazwa, Bool)
runBoolTest :: (String, Bool) -> IO Bool
runBoolTest (testName, True) = do
    putStrLn ("[OK]   " ++ testName)
    return True
runBoolTest (testName, False) = do
    putStrLn ("[FAIL] " ++ testName)
    return False

main :: IO ()
main = do
    putStrLn "=== Testy Engine (Pawel) ==="
    engineResults <- mapM runBoolTest engineTests
    putStrLn "=== Testy Query (Mateusz) ==="
    queryResults <- mapM runBoolTest queryTests
    putStrLn "=== Testy Audit, BST, Main i EXAMPLES (Wiktoria) ==="
    wiktoriaResults <- wiktoriaTests

    let allResults = engineResults ++ queryResults ++ wiktoriaResults
        passedCount = length (filter id allResults)
        totalCount = length allResults

    putStrLn ("Podsumowanie: " ++ show passedCount ++ "/" ++ show totalCount ++ " testow zakonczonych sukcesem.")
    if passedCount == totalCount
        then exitSuccess
        else exitFailure