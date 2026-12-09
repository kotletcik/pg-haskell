module EngineTest where
import HaskLab.Audit
import HaskLab.Engine


engineTests :: [(String, Bool)]
engineTests = [
    ("divisors 28 == [1,2,4,7,14,28]", divisors 28 == [1,2,4,7,14,28]),
    ("properDivisors 12 == [1,2,3,4,6]", properDivisors 12 == [1,2,3,4,6]),
    ("aliquotSum 12 == 16", aliquotSum 12 == 16),
    ("aliquotSum 284 == 220", aliquotSum 284 == 220),
    ("classifyNumber 8 == Deficient", classifyNumber 8 == Deficient),
    ("isPrime 2 == True", isPrime 2 == True),
    ("isPrime 91 == False", isPrime 91 == False),
    ("primeFactors 97 == [(97,1)]", primeFactors 97 == [(97,1)]),
    ("primeFactors 120 == [(2,3),(3,1),(5,1)]", primeFactors 120 == [(2,3),(3,1),(5,1)]),
    ("analyzeNumber 284", evalAudit (analyzeNumber 284) == NumberProfile 284 Deficient [(2,2),(71,1)] False False),
    ("take 5 primes", take 5 primes == [2,3,5,7,11]),
    ("take 7 fibonacci", take 7 fibonacci == [1,1,2,3,5,8,13]),
    ("toDigitsBase 10 253 == [2,5,3]", toDigitsBase 10 253 == [2,5,3]),
    ("toDigitsBase 2 5 == [1,0,1]", toDigitsBase 2 5 == [1,0,1]),
    ("isPalindromeBase 10 585 == True", isPalindromeBase 10 585 == True),
    ("isPalindromeBase 10 284 == False", isPalindromeBase 10 284 == False),
    ("nonmono 253 == True", nonmono 253 == True),
    ("nonmono 257 == False", nonmono 257 == False),
    ("balanced 211112 == True", balanced 211112 == True),
    ("balanced 213 == False", balanced 213 == False),
    ("pythagorean 12 -> (3,4,5)", evalAudit (pythagorean 12) == PythagoreanThree 12 (Just (3,4,5))),
    ("pythagorean 5 -> brak trojki", evalAudit (pythagorean 5) == PythagoreanThree 5 Nothing),
    ("pythagorean 13 -> (3,4,5)", evalAudit (pythagorean 13) == PythagoreanThree 13 (Just (3,4,5)))
    ]