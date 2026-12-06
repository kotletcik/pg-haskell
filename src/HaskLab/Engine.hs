module HaskLab.Engine where
import HaskLab.Audit (Audit, Reportable (..), runAudit, tellAudit)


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
    go m ps@(p:restPs)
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