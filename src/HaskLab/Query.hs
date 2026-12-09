module HaskLab.Query
    ( StreamKind (..)
    , StreamSource (..)
    , Predicate (..)
    , FilterExpr (..)
    , Aggregation (..)
    , Query (..)
    , QueryResult (..)
    , Command (..)
    , parseCommand
    , parseRpn
    , compileFilter
    , evalQuery
    , parseLetCommand
    , toListBST
    , lookupBST
    , insertBST
    , BST (..)
    ) where

import Data.Char (isSpace)

import qualified Data.List as L
import HaskLab.Audit (Audit, Reportable (..), tellAudit)
import HaskLab.Engine (balanced, fibonacci, isPalindromeBase, isPrime, nonmono, primes)
import Text.Read (readMaybe)

data StreamKind
    = KPrimes
    | KFib
    | KNat
    deriving (Show, Eq)

data StreamSource
    = StreamTake Int StreamKind
    | StreamTakeWhile Integer StreamKind
    deriving (Show, Eq)

data Predicate
    = PIsPrime
    | PIsPalindrome Integer
    | PModEq Integer Integer
    | PBalanced
    | PNonMono
    deriving (Show, Eq)

data FilterExpr
    = AlwaysTrue
    | Pred Predicate
    | Not FilterExpr
    | And FilterExpr FilterExpr
    | Or FilterExpr FilterExpr
    deriving (Show, Eq)

data Aggregation
    = AggList
    | AggCount
    | AggSum
    | AggMax
    deriving (Show, Eq)

data Query
    = Query Aggregation StreamSource FilterExpr
    deriving (Show, Eq)

data QueryResult
    = ResList [Integer]
    | ResCount Int
    | ResSum Integer
    | ResMax (Maybe Integer)
    deriving (Show, Eq)

data Command
    = CmdAnalyze Integer
    | CmdQuery Query
    | CmdVariant Integer
    deriving (Show, Eq)

-- formatowanie wyniku do wypisania w konsoli
instance Reportable QueryResult where
    toReport (ResList nums) = show nums
    toReport (ResCount count) = show count
    toReport (ResSum total) = show total
    toReport (ResMax (Just best)) = show best
    toReport (ResMax Nothing) = "Brak wynikow"

-- glowny parser komend wpisywanych w REPL
parseCommand :: String -> Either String Command
parseCommand input = case words input of
    [] -> Left "Puste polecenie."
    ["analyze", numStr] -> do
        num <- parseInteger numStr
        if num < 1
            then Left "Polecenie analyze wymaga liczby naturalnej (>= 1)."
            else Right (CmdAnalyze num)
    ("analyze" : _) -> Left "Uzycie: analyze <n>"
    ["pythagorean", numStr] -> do
        num <- parseInteger numStr
        if num < 1
            then Left "Polecenie pythagorean wymaga liczby naturalnej (>= 1)."
            else Right (CmdVariant num)
    ("pythagorean" : _) -> Left "Uzycie: pythagorean <n>"
    (aggStr : rest) -> do
        agg <- parseAgg aggStr
        (source, rpnTokens) <- parseSource rest
        filterExpr <- parseFilterTokens rpnTokens
        Right (CmdQuery (Query agg source filterExpr))

-- parsuje agregacje z tekstu
parseAgg :: String -> Either String Aggregation
parseAgg "list" = Right AggList
parseAgg "count" = Right AggCount
parseAgg "sum" = Right AggSum
parseAgg "max" = Right AggMax
parseAgg text = Left ("Nieznana agregacja: " ++ text)

-- wyciaga zrodlo strumienia i oddaje reszte tokenow do parsera ONP
parseSource :: [String] -> Either String (StreamSource, [String])
parseSource ("take" : countStr : kindStr : rest) = do
    count <- parseNonNegInt countStr
    kind <- parseStreamKind kindStr
    return (StreamTake count kind, rest)
parseSource ("upto" : limitStr : kindStr : rest) = do
    limit <- parseInteger limitStr
    kind <- parseStreamKind kindStr
    return (StreamTakeWhile limit kind, rest)
parseSource _ =
    Left "Uzycie: <list|count|sum|max> <take k s | upto lim s> [ONP]"

-- parsuje rodzaj strumienia z tekstu
parseStreamKind :: String -> Either String StreamKind
parseStreamKind "primes" = Right KPrimes
parseStreamKind "fib" = Right KFib
parseStreamKind "nat" = Right KNat
parseStreamKind text = Left ("Nieznany strumien: " ++ text)

-- parsuje tokeny ONP do filtra
parseFilterTokens :: [String] -> Either String FilterExpr
parseFilterTokens [] = Right AlwaysTrue
parseFilterTokens tokens = parseRpn tokens []

-- stosowy parser ONP, ze stosu najpierw schodzi prawy argument a potem lewy
parseRpn :: [String] -> [FilterExpr] -> Either String FilterExpr
parseRpn [] [result] = Right result
parseRpn [] _ = Left "Niepoprawne wyrazenie ONP (zla liczba operatorow lub operandow)."
parseRpn ("NOT" : tokens) (subExpr : stack) =
    parseRpn tokens (Not subExpr : stack)
parseRpn ("AND" : tokens) (rightExpr : leftExpr : stack) =
    parseRpn tokens (And leftExpr rightExpr : stack)
parseRpn ("OR" : tokens) (rightExpr : leftExpr : stack) =
    parseRpn tokens (Or leftExpr rightExpr : stack)
parseRpn (op : _) _ | op `elem` ["NOT", "AND", "OR"] =
    Left ("Za malo argumentow dla operatora: " ++ op)
parseRpn (token : tokens) stack =
    parseAtom token tokens stack

-- pojedyncze predykaty wrzucane na stos
parseAtom :: String -> [String] -> [FilterExpr] -> Either String FilterExpr
parseAtom "prime" tokens stack =
    parseRpn tokens (Pred PIsPrime : stack)
parseAtom "palindrome" (baseStr : rest) stack = do
    base <- parseInteger baseStr
    if base < 2
        then Left "Podstawa w palindrome musi byc >= 2."
        else parseRpn rest (Pred (PIsPalindrome base) : stack)
parseAtom "palindrome" [] _ =
    Left "Predykat palindrome wymaga 1 argumentu (podstawy)."
parseAtom "mod" (modStr : remStr : rest) stack = do
    modulus <- parseInteger modStr
    remainder <- parseInteger remStr
    if modulus <= 0
        then Left "Modulo musi byc liczba dodatnia (> 0)."
        else parseRpn rest (Pred (PModEq modulus remainder) : stack)
parseAtom "mod" _ _ =
    Left "Predykat mod wymaga 2 argumentow (modulo i reszty)."
parseAtom "balanced" tokens stack =
    parseRpn tokens (Pred PBalanced : stack)
parseAtom "nonmono" tokens stack =
    parseRpn tokens (Pred PNonMono : stack)
parseAtom token _ _ =
    Left ("Nieznany predykat: " ++ token)

-- parsowanie liczby calkowitej z tekstu
parseInteger :: String -> Either String Integer
parseInteger raw =
    case readMaybe raw of
        Just num -> Right num
        Nothing -> Left ("Niepoprawna liczba calkowita: " ++ raw)

-- parsowanie nieujemnej liczby calkowitej z tekstu
parseNonNegInt :: String -> Either String Int
parseNonNegInt raw =
    case readMaybe raw of
        Just num | num >= 0 -> Right num
        _ -> Left ("Wymagana nieujemna liczba calkowita: " ++ raw)

-- kompiluje drzewo raz do gotowej funkcji filtrujacej
compileFilter :: FilterExpr -> (Integer -> Bool)
compileFilter AlwaysTrue = const True
compileFilter (Pred predicate) = compilePred predicate
compileFilter (Not subExpr) = not . compileFilter subExpr
compileFilter (And leftExpr rightExpr) =
    let checkLeft = compileFilter leftExpr
        checkRight = compileFilter rightExpr
    in \num -> checkLeft num && checkRight num
compileFilter (Or leftExpr rightExpr) =
    let checkLeft = compileFilter leftExpr
        checkRight = compileFilter rightExpr
    in \num -> checkLeft num || checkRight num

-- kompiluje pojedynczy predykat do funkcji filtrujacej
compilePred :: Predicate -> (Integer -> Bool)
compilePred PIsPrime = isPrime
compilePred (PIsPalindrome base) = isPalindromeBase base
compilePred (PModEq modulus remainder) = \num -> num `mod` modulus == remainder
compilePred PBalanced = balanced
compilePred PNonMono = nonmono

-- wykonuje zapytanie, loguje kroki do Audit i liczy wynik
evalQuery :: Query -> Audit QueryResult
evalQuery (Query agg source expr) = do
    tellAudit ("Zrodlo: " ++ show source)
    tellAudit ("Filtr ONP: " ++ show expr)
    let matches = compileFilter expr
        filtered = case source of
            StreamTake count kind -> take count (filter matches (streamOf kind))
            StreamTakeWhile limit kind -> filter matches (takeWhile (<= limit) (streamOf kind))
    return (aggregate agg filtered)

-- zwraca nieskonczony strumien liczb dla wybranego rodzaju
streamOf :: StreamKind -> [Integer]
streamOf KPrimes = primes
streamOf KFib = fibonacci
streamOf KNat = [1 ..]

-- agreguje liste liczb do wyniku w zaleznosci od wybranej agregacji
aggregate :: Aggregation -> [Integer] -> QueryResult
aggregate AggList nums = ResList nums
aggregate AggCount nums = ResCount (L.foldl' (\acc _ -> acc + 1) 0 nums)
aggregate AggSum nums = ResSum (L.foldl' (+) 0 nums)
aggregate AggMax nums = ResMax (L.foldl' stepMax Nothing nums)
  where
    stepMax :: Maybe Integer -> Integer -> Maybe Integer
    stepMax Nothing num = Just num
    stepMax (Just curMax) num = let nextMax = max curMax num in nextMax `seq` Just nextMax



--------------------------------------------------------------------------
-- wlasne binarne drzewo poszukiwan: przechowuje klucz, wartosc oraz lewe i prawe poddrzewo
data BST k v
    = Empty
    | Node k v (BST k v) (BST k v)
    deriving (Show, Eq)

-- wstawia nowa zmienna do drzewa lub nadpisuje wartosc, jesli nazwa juz istnieje
insertBST :: Ord k => k -> v -> BST k v -> BST k v
insertBST key val Empty = Node key val Empty Empty
insertBST key val (Node k v left right)
    | key < k   = Node k v (insertBST key val left) right
    | key > k   = Node k v left (insertBST key val right)
    | otherwise = Node key val left right

-- szuka wartosci w drzewie po nazwie zmiennej
lookupBST :: Ord k => k -> BST k v -> Maybe v
lookupBST _ Empty = Nothing
lookupBST key (Node k v left right)
    | key < k   = lookupBST key left
    | key > k   = lookupBST key right
    | otherwise = Just v

-- przechodzi drzewo od lewej do prawej, zwracajac posortowana liste
toListBST :: BST k v -> [(k, v)]
toListBST Empty = []
toListBST (Node k v left right) =
    toListBST left ++ [(k, v)] ++ toListBST right

-- dzieli tekst po let na nazwe zmiennej oraz sparsowane polecenie po=
parseLetCommand :: String -> Either String (String, Command)
parseLetCommand rest =
    let trimmed = dropWhile isSpace rest
        (rawName, afterName) = break (== '=') trimmed
        -- usuwamy biale znaki z konca nazwy zmiennej
        varName = reverse (dropWhile isSpace (reverse rawName))
    in case afterName of
        ('=' : rawCmd)
            | null varName || any isSpace varName ->
                Left "Niepoprawna nazwa zmiennej. Uzycie: :let <nazwa> = <polecenie>"
            | otherwise -> do
                cmd <- parseCommand rawCmd
                Right (varName, cmd)
        _ ->
            Left "Brak znaku '='. Uzycie: :let <nazwa> = <polecenie>"