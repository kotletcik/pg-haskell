module HaskLab.Engine where
import qualified Data.List as L
import HaskLab.Audit (Audit, Reportable (..), tellAudit)

divisors :: Integer -> [Integer]
divisors n
    | n <= 0    = []
    | otherwise = small ++ reverse large
  where
    small = [d | d <- takeWhile (\x -> x * x <= n) [1..], n `mod` d == 0]
    large = [n `div` d | d <- small, d * d /= n]

properDivisors :: Integer -> [Integer]
properDivisors n = filter (< n) (divisors n)

aliquotSum :: Integer -> Integer
aliquotSum n = sum (properDivisors n)

data NumberClass = Deficient | Perfect | Abundant deriving (Show, Eq)

classifyNumber :: Integer -> NumberClass
classifyNumber n = case compare (aliquotSum n) n of
    LT -> Deficient
    EQ -> Perfect
    GT -> Abundant

isAbundant :: Integer -> Bool
isAbundant n = n > 0 && aliquotSum n > n

-- Wydajny, nieskończony strumień liczb pierwszych w czystym Prelude
primes :: [Integer]
primes = 2 : 3 : filter isPrimeByStream [5, 7 ..]
  where
    isPrimeByStream n =
        all (\p -> n `mod` p /= 0) (takeWhile (\p -> p * p <= n) primes)

-- Przykład: pierwsze 10 liczb pierwszych
-- take 10 primes ==> [2,3,5,7,11,13,17,19,23,29]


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

-- Rozkład liczby n na listę par (czynnik pierwszy, wykładnik)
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

-- Rozkład liczby n >= 0 na listę cyfr w systemie o podstawie b (od najbardziej znaczącej)
toDigitsBase :: Integer -> Integer -> [Integer]
toDigitsBase b n
    | b < 2     = error "Podstawa systemu musi wynosic co najmniej 2"
    | n == 0    = [0]
    | otherwise = reverse (go n)
  where
    go 0 = []
    go m = let (q, r) = m `divMod` b in r : go q

-- Czy liczba jest palindromem w systemie o podstawie b?
isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase b n = let ds = toDigitsBase b n in ds == reverse ds


-- Sprawdzenie monotoniczności ciągu (niemalejący lub nierosnący)
isMonotonic :: Ord a => [a] -> Bool
isMonotonic xs = nonDecreasing xs || nonIncreasing xs
  where
    nonDecreasing ys = and (zipWith (<=) ys (drop 1 ys))
    nonIncreasing ys = and (zipWith (>=) ys (drop 1 ys))

-- Użycie `drop 1` zamiast częściowego `tail` eliminuje ostrzeżenie -Wx-partial w GHC 9.8+
fibonacci :: [Integer]
fibonacci = 1 : 1 : zipWith (+) fibonacci (drop 1 fibonacci)

-- Nieskończony strumień kolejnych wierszy trójkąta Pascala (bez obliczania silni!):
pascalRows :: [[Integer]]
pascalRows = iterate nextRow [1]
  where
    nextRow row = zipWith (+) (0 : row) (row ++ [0])

-- take 5 pascalRows ==> [[1],[1,1],[1,2,1],[1,3,3,1],[1,4,6,4,1]]

-- Dokładny całkowity pierwiastek kwadratowy floor(sqrt(n)) dla dowolnie dużych Integer
isqrt :: Integer -> Integer
isqrt n
    | n < 0     = error "isqrt: argument ujemny"
    | n < 2     = n
    | otherwise = go n
  where
    go x = let next = (x + n `div` x) `div` 2
           in if next >= x then x else go next

-- Sprawdzenie, czy n jest dokładnym kwadratem liczby całkowitej (n = k^2):
isPerfectSquare :: Integer -> Bool
isPerfectSquare n
    | n < 0     = False
    | otherwise = let r = isqrt n in r * r == n

data NumberProfile  = NumberProfile 
    { numberValue :: Integer, 
    numberClass :: NumberClass,
    primeFactorsPairs :: [(Integer, Integer)],
    palindrom10 :: Bool,
    palindrom2 :: Bool
    } deriving (Show, Eq)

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

instance Reportable NumberProfile where
    toReport np =
      "Liczba " ++ show (numberValue np) ++ " | Klasa: " ++ show (numberClass np) ++ " | Czynniki pierwsze i ich ilosc: " ++ show (primeFactorsPairs np) 
      ++ " | Czy palindrom dziesietnie: " ++ show (palindrom10 np) ++ " | Czy palindrom dwojkowo: " ++ show (palindrom2 np) 

-- w nawiasach najpierw skladamy 3 fcje w jedna, a nastepnie podajemy do tej jednej duze
-- fcja sprawdza czy liczba jest niemonotoniczna
nonmono :: Integer -> Bool
nonmono n =
  (not . isMonotonic . toDigitsBase 10) n

-- funkcja sprawdza czy suma cyfr od lewej do srodka
-- jest rowna sumie cyfr od prawej do konca
-- zlozenie fcji tak jak wyzej
balanced :: Integer -> Bool
balanced n 
-- "|" if, ktory sprawdza czy suma lewej strony liczby jest rowna prawej
  | left == right = True
  | otherwise = False
  where
    -- elements to pp lista cyfr, z ktorych sklada sie nasza liczba
    elements = toDigitsBase 10 n
    len = length elements
    -- dodajemy plus jeden dla take, bo dzielenie zaokragla w dol, a my musimy wziac 
    -- elementy od poczatkowego do srodkowego
    howManyTake = (len + 1) `div` 2
    howManyDrop = len `div` 2
    -- tutaj pp wyznaczamy sumy dla przedzialu lewego i prawego
    left = (sum . take howManyTake) elements
    right = (sum . drop howManyDrop) elements


-- Generowanie wszystkich pierwotnych trójek pitagorejskich o obwodzie <= maxP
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

data PythagoreanThree  = PythagoreanThree 
    { inputValue :: Integer, 
    bestThree :: Maybe (Integer, Integer, Integer)
    } deriving (Show, Eq)

-- pomocnicza do sprawdzania czy trojka jest pusta, bo nie da sie sprawdzac tego w ifie
retThreeOrEmpty :: [a] -> Maybe a
retThreeOrEmpty []      = Nothing
retThreeOrEmpty (tab : _) = Just tab

pythagorean :: Integer -> Audit PythagoreanThree
pythagorean primary = do
    tellAudit ("Liczba, dla ktorej szukamy trojki: " ++ show primary)
    tellAudit ("Liczba znalezionych trojek: " ++ show (length pairs))
    let foundThree = retThreeOrEmpty (map snd sorted)
    tellAudit ("znaleziona trojka: " ++ show foundThree) 
    return ( PythagoreanThree primary foundThree)
    
    where 
      threes = primitivePythagoreanTriples primary
      pairs = [(x + y + z, (x, y, z)) | (x, y, z) <- threes]
      sorted = reverse (L.sort pairs)

instance Reportable PythagoreanThree where
    toReport (PythagoreanThree n Nothing) =
        show n ++ " -> brak pierwotnej trojki o obwodzie <= " ++ show n
    toReport (PythagoreanThree n (Just trojka)) =
        show n ++ " -> " ++ show trojka
