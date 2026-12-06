module HaskLab.Engine where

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

-- Sprawdzenie, czy liczba a tworzy parę zaprzyjaźnioną (zwraca Just b lub Nothing)
amicablePartner :: Integer -> Maybe Integer
amicablePartner a
    | a <= 1                               = Nothing
    | b /= a && b > 1 && aliquotSum b == a = Just b
    | otherwise                            = Nothing
  where
    b = aliquotSum a

-- Przykłady:
-- take 6 (filter isAbundant [1..]) ==> [12,18,20,24,30,36]
-- amicablePartner 220              ==> Just 284
-- amicablePartner 284              ==> Just 220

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
primeFactors :: Integer -> [(Integer, Int)]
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

-- Złożenie listy cyfr do liczby (schemat Hornera)
fromDigitsBase :: Integer -> [Integer] -> Integer
fromDigitsBase b = go 0
  where
    go acc []     = acc
    go acc (d:ds) = acc `seq` go (acc * b + d) ds

-- Czy liczba jest palindromem w systemie o podstawie b?
isPalindromeBase :: Integer -> Integer -> Bool
isPalindromeBase b n = let ds = toDigitsBase b n in ds == reverse ds

-- Kontrliczba (odwrócenie cyfr w systemie dziesiętnym; zera wiodące znikają automatycznie)
reverseNumber :: Integer -> Integer
reverseNumber = fromDigitsBase 10 . reverse . toDigitsBase 10

-- Wszystkie cykliczne rotacje listy (przydatne m.in. dla liczb pierwszych kołowych)
rotations :: [a] -> [[a]]
rotations xs = take (length xs) (iterate rotateOne xs)
  where
    rotateOne []     = []
    rotateOne (y:ys) = ys ++ [y]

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