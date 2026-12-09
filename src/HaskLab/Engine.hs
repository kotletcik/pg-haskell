module HaskLab.Engine where
import qualified Data.List as L
import HaskLab.Audit (Audit, Reportable (..), tellAudit)

-- wszystkie dzielnik dodatnie, rosnaco, bez powtorek
-- szuka do pierwiastka z n
-- przyklad 12 = [1,2,3,4,6,12]
divisors :: Integer -> [Integer]
divisors n
    | n <= 0    = []
    | otherwise = small ++ reverse large
  where
    small = [d | d <- takeWhile (\x -> x * x <= n) [1..], n `mod` d == 0]
    large = [n `div` d | d <- small, d * d /= n]

-- wszystkie dzielnik dodatnie, rosnaco, bez powtorek mniejsze od n
-- przyklad 12 = [1,2,3,4,6]
properDivisors :: Integer -> [Integer]
properDivisors n = filter (< n) (divisors n)

-- suma properDivisors
-- przyklad dla 12 wychodzi 16
aliquotSum :: Integer -> Integer
aliquotSum n = sum (properDivisors n)

-- klasa liczby
data NumberClass = Deficient | Perfect | Abundant deriving (Show, Eq)

-- klasyfikuje liczbe
-- deficient, gdy suma dzielnikow wlasciwych n mniejsza od n
-- perfect, gdy suma dzielnikow wlasciwych n rowna od n
-- abundant, gdy suma dzielnikow wlasciwych n wieksza od n
classifyNumber :: Integer -> NumberClass
classifyNumber n = case compare (aliquotSum n) n of
    LT -> Deficient
    EQ -> Perfect
    GT -> Abundant

-- po prostu strumieniuje nam podana ilosc liczb pierwszych
-- pobieramy potrzebna liczbe liczb pierwszych za pomoca take
-- take 10 primes ==> [2,3,5,7,11,13,17,19,23,29]
primes :: [Integer]
primes = 2 : 3 : filter isPrimeByStream [5, 7 ..]
  where
    isPrimeByStream n =
        all (\p -> n `mod` p /= 0) (takeWhile (\p -> p * p <= n) primes)

-- sprawdza czy liczba jest pierwsza
-- dzielniki sprawdzamy tylko w postaci 6k-1 i 6k+1, do pierwiastka z n
-- dla 13 = True
-- dla 21 = false
isPrime :: Integer -> Bool
isPrime n
    | n < 2                    = False
    | n == 2 || n == 3         = True
    | even n || n `mod` 3 == 0 = False
    | otherwise                = go 5
  where
    go d
        | d * d > n                              = True
        | n `mod` d == 0 || n `mod` (d + 2) == 0 = False
        | otherwise                              = go (d + 6)

-- Rozkład liczby n na listę czynnikow pierwszych
-- para (czynnik, wykladnik)
-- przyklad 100 = [(2,2),(5,2)]
primeFactors :: Integer -> [(Integer, Integer)]
primeFactors n
    | n < 2     = []
    | otherwise = go n primes
  where
    go 1 _ = []
    go m (p:restPs)
        | p * p > m      = [(m, 1)]
        | m `mod` p == 0 = let (e, m') = stripFactor m p 0
                           in (p, e) : go m' restPs
        | otherwise      = go m restPs
    go _ [] = []

    stripFactor m p acc
        | m `mod` p == 0 = stripFactor (m `div` p) p (acc + 1)
        | otherwise      = (acc, m)

-- rozklada liczbe na poszczegolne cyfry
-- przyklad toDigitsBase 10 2345  = [2,3,4,5]
toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase b n
    | b < 2     = error "Podstawa systemu musi wynosic co najmniej 2"
    | n == 0    = [0]
    | otherwise = reverse (go n)
  where
    go 0 = []
    go m = let (q, r) = m `divMod` b in r : go q

-- sprawdza czy liczba jest palindromem w danym systemie
-- przyklad isPalindromeBase 10 15051 = True
isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase b n = let ds = toDigitsBase b n in ds == reverse ds


-- Sprawdzenie monotoniczności ciągu (niemalejący lub nierosnący)
-- isMonotonic [1,2,3,4] = True
-- isMonotonic [4,3,2,2] = True
-- isMonotonic [4,3,2,3] = False
isMonotonic :: Ord a => [a] -> Bool
isMonotonic xs = nonDecreasing xs || nonIncreasing xs
  where
    nonDecreasing ys = and (zipWith (<=) ys (drop 1 ys))
    nonIncreasing ys = and (zipWith (>=) ys (drop 1 ys))

-- nieskonczony strumien ciagu Fibonacciego, czyli kazdy wyraz to suma dwoch poprzednich
-- take 5 fibonacci = [1,1,2,3,5]
fibonacci :: [Integer]
fibonacci = 1 : 1 : zipWith (+) fibonacci (drop 1 fibonacci)

-- Dokładny całkowity pierwiastek kwadratowy floor(sqrt(n)) dla dowolnie dużych Integer
-- isqrt 51 = 7
isqrt :: Integer -> Integer
isqrt n
    | n < 0     = error "isqrt: argument ujemny"
    | n < 2     = n
    | otherwise = go n
  where
    go x = let next = (x + n `div` x) `div` 2
           in if next >= x then x else go next

-- nasz rekord dla profilu liczby, nie wiem jak to inaczej opisac, w kazdym razie dane o liczbie
data NumberProfile  = NumberProfile 
    { numberValue :: Integer, 
    numberClass :: NumberClass,
    primeFactorsPairs :: [(Integer, Integer)],
    palindrom10 :: Bool,
    palindrom2 :: Bool
    } deriving (Show, Eq)

-- analizuje liczbe i po kolei zapisuje do logu odpowiednie wartosci
-- zwraca gotowy numberprofile
-- numberValue = 2137, numberClass = Deficient, primeFactorsPairs = [(2137,1)], palindrom10 = False, palindrom2 = False}
analyzeNumber :: Integer -> Audit NumberProfile
analyzeNumber n = do
  tellAudit ("analizowana liczba " ++ show n)
  let numClass = (classifyNumber n)
  tellAudit ("klasa liczby " ++ show numClass)
  let primePairs = (primeFactors n)
  tellAudit ("czynniki pierwsze liczby " ++ show primePairs)
  let palin10 = (isPalindromeBase 10 n )
  tellAudit ("czy palindrom w systemie 10 " ++ show palin10)
  let palin2 = (isPalindromeBase 2 n )
  tellAudit ("czy palindrom w systemie 2 " ++ show palin2)
  return (NumberProfile n numClass primePairs palin10 palin2)

-- ladne wypisywanie
-- "Liczba 13 | Klasa: Deficient | Czynniki pierwsze i ich ilosc: [(13,1)] | Czy palindrom dziesietnie: False | Czy palindrom dwojkowo: False"
instance Reportable NumberProfile where
    toReport np =
      "Liczba " ++ show (numberValue np) ++ " | Klasa: " ++ show (numberClass np) ++ " | Czynniki pierwsze i ich ilosc: " ++ show (primeFactorsPairs np) 
      ++ " | Czy palindrom dziesietnie: " ++ show (palindrom10 np) ++ " | Czy palindrom dwojkowo: " ++ show (palindrom2 np) 

-- skladamy 3 fcje w jedna: rozbior na cyfr, sprawdzenie czy monotoniczna, zaprzeczenie
-- fcja sprawdza czy liczba jest niemonotoniczna
-- przyklad  nonmono 1331 = True
nonmono :: Integer -> Bool
nonmono n =
  (not . isMonotonic . toDigitsBase 10) n

-- funkcja sprawdza czy suma cyfr od lewej do srodka
-- jest rowna sumie cyfr od prawej do konca
-- przyklad 3737 = True, 3437 = False
balanced :: Integer -> Bool
balanced n 
  | left == right = True
  | otherwise = False
  where
    elements = toDigitsBase 10 n
    len = length elements
    -- dodajemy plus jeden dla take, bo dzielenie zaokragla w dol, a my musimy wziac 
    -- elementy od poczatkowego do srodkowego
    howManyTake = (len + 1) `div` 2
    -- elementy od srodkoweog do konca
    howManyDrop = len `div` 2
    -- tutaj pp wyznaczamy sumy dla przedzialu lewego i prawego
    left = (sum . take howManyTake) elements
    right = (sum . drop howManyDrop) elements


-- Generowanie wszystkich pierwotnych trójek pitagorejskich o obwodzie <= maxP
-- primitivePythagoreanTriples 40 == [(3,4,5),(5,12,13),(8,15,17)]
primitivePythagoreanTriples :: Integer -> [(Integer, Integer, Integer)]
primitivePythagoreanTriples maxP =
    [ (min a b, max a b, c)
    | m <- [2 .. isqrt (maxP `div` 2)]
    , n <- [1 .. m - 1]
    , odd (m - n)
    , gcd m n == 1
    , let a = m * m - n * n
    , let b = 2 * m * n
    , let c = m * m + n * n
    , a + b + c <= maxP ]

-- nasz typ rekordowy na wynik fcji
data PythagoreanThree  = PythagoreanThree 
    { primary :: Integer, 
    bestThree :: Maybe (Integer, Integer, Integer)
    } deriving (Show, Eq)

-- wybieramy trojke, ktora ma najwieksza obwod <= n
-- wywolujemy primitivePythagoreanTriples
-- sortujemy malejaco po obwodach wszystkich trojek
-- zwracamy nasz typ PythagoreanThree
pythagorean :: Integer -> Audit PythagoreanThree
pythagorean primary = do
    tellAudit ("Liczba, dla ktorej szukamy trojki: " ++ show primary)
    tellAudit ("Liczba znalezionych trojek: " ++ show (length threes))
    let foundThree = threeOrEmpty sorted
    tellAudit ("wszystkie trojki:" ++ show sorted)
    tellAudit ("znaleziona trojka: " ++ show foundThree) 
    return ( PythagoreanThree primary foundThree)
    
    where 
      threes = primitivePythagoreanTriples primary
      sumThreeElem (x, y, z) = x + y + z
      sorted = reverse (L.sortOn sumThreeElem threes)
      threeOrEmpty []      = Nothing
      threeOrEmpty (tab : _) = Just tab


-- wyswietlanie wyniku przez REPL
-- "13 -> (3,4,5)"
instance Reportable PythagoreanThree where
    toReport (PythagoreanThree primary bestThree) =
        show primary ++ " -> " ++ maybe ("nie ma trojki o obwodzie mniejszym/rownym " ++ show primary) show bestThree
