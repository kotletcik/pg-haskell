module QueryTest
    ( queryTests
    ) where

import HaskLab.Audit (Reportable (..), evalAudit, runAudit)
import HaskLab.Query
    ( Aggregation (..)
    , Command (..)
    , FilterExpr (..)
    , Predicate (..)
    , Query (..)
    , QueryResult (..)
    , StreamKind (..)
    , StreamSource (..)
    , compileFilter
    , evalQuery
    , parseCommand
    , parseRpn
    )

-- sprawdza czy parser zwrocil blad (Left)
isParseError :: Either String a -> Bool
isParseError (Left _) = True
isParseError (Right _) = False

-- puszcza cale zapytanie od tekstu do wyniku
runQueryText :: String -> Either String QueryResult
runQueryText commandText = case parseCommand commandText of
    Right (CmdQuery parsedQuery) -> Right (evalAudit (evalQuery parsedQuery))
    Right _ -> Left "To nie jest zapytanie"
    Left errorMessage -> Left errorMessage

-- liczy ile logow zapisala monada Audit przy wykonaniu zapytania
countAuditLogs :: Query -> Int
countAuditLogs query =
    let (_, auditLogs) = runAudit (evalQuery query)
    in length auditLogs

variantDFilter :: FilterExpr
variantDFilter = And (Pred PBalanced) (Pred PNonMono)

queryTests :: [(String, Bool)]
queryTests =
    [ -- parsowanie komend
      ("parseCommand: analyze 28", parseCommand "analyze 28" == Right (CmdAnalyze 28))
    , ("parseCommand: pythagorean 30", parseCommand "pythagorean 30" == Right (CmdVariant 30))
    , ("parseCommand: zapytanie bez ONP", parseCommand "list take 3 nat" == Right (CmdQuery (Query AggList (StreamTake 3 KNat) AlwaysTrue)))
    , ("parseCommand: puste wejscie daje blad", isParseError (parseCommand ""))
    , ("parseCommand: analyze 0 daje blad", isParseError (parseCommand "analyze 0"))
    , ("parseCommand: pythagorean -5 daje blad", isParseError (parseCommand "pythagorean -5"))
    , ("parseCommand: ujemne take daje blad", isParseError (parseCommand "list take -3 primes"))

      -- parser ONP
    , ("parseRpn: AND zachowuje kolejnosc", parseRpn ["palindrome", "10", "mod", "4", "1", "AND"] [] == Right (And (Pred (PIsPalindrome 10)) (Pred (PModEq 4 1))))
    , ("parseRpn: NOT", parseRpn ["prime", "NOT"] [] == Right (Not (Pred PIsPrime)))
    , ("parseRpn: za malo argumentow dla AND", isParseError (parseRpn ["prime", "AND"] []))
    , ("parseRpn: za duzo elementow na stosie", isParseError (parseRpn ["prime", "prime"] []))
    , ("parseRpn: zla baza palindromu", isParseError (parseRpn ["palindrome", "1"] []))
    , ("parseRpn: modulo <= 0", isParseError (parseRpn ["mod", "0", "1"] []))

      -- kompilacja filtrow (wariant D)
    , ("compileFilter: balanced i nonmono dla 101", compileFilter variantDFilter 101 == True)
    , ("compileFilter: balanced i nonmono dla 111", compileFilter variantDFilter 111 == False)

      -- cale zapytania i Audit
    , ("evalQuery: list take 5 primes", runQueryText "list take 5 primes palindrome 10 mod 4 1 AND" == Right (ResList [5, 101, 181, 313, 353]))
    , ("evalQuery: sum upto 100 fib", runQueryText "sum upto 100 fib mod 2 0" == Right (ResSum 44))
    , ("evalQuery: count upto 10 nat prime", runQueryText "count upto 10 nat prime" == Right (ResCount 4))
    , ("evalQuery: pusty max daje Nothing", runQueryText "max upto 10 primes mod 4 0" == Right (ResMax Nothing))
    , ("toReport: pusty max wypisuje Brak wynikow", toReport (ResMax Nothing) == "Brak wynikow")
    , ("evalQuery: wariant D (balanced + nonmono)", runQueryText "list take 5 nat balanced nonmono AND" == Right (ResList [101, 121, 131, 141, 151]))
    , ("evalQuery: monada Audit zapisuje 2 logi", countAuditLogs (Query AggCount (StreamTake 3 KNat) AlwaysTrue) == 2)
    ]