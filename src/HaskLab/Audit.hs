module HaskLab.Audit
    ( Audit (..)
    , Reportable (..)
    , tellAudit
    , runAudit
    , evalAudit
    ) where

--a - wynik obliczen, string - zapis wykonanych krokow
data Audit a = Audit [String] a deriving (Show, Eq)

--zmienia tylko wynik, zostawia liste logow bez zmian
instance Functor Audit where
    fmap f (Audit logMsgs value) = Audit logMsgs (f value)

--pakuje wartosc z pusta lista logow (pure) i skleja logi przy laczeniu funkcji z wartoscia (<*>)
instance Applicative Audit where
    pure value = Audit [] value
    (Audit logF f) <*> (Audit logA a) = Audit (logF ++ logA) (f a)

--wyciaga wynik x i przekazuje go do funkcji f
instance Monad Audit where
    return = pure
    (Audit logA valueA) >>= functionB =
        let Audit logB valueB = functionB valueA
        --sklejenie dwoch list logow ze soba
        in Audit (logA ++ logB) valueB

--dodaje pojedynczy napis do listy logow, zwraca pusta krotke
tellAudit :: String -> Audit ()
tellAudit logMsg = Audit [logMsg] ()

--zwraca krotke wynik + liste logow
runAudit :: Audit a -> (a, [String])
runAudit (Audit logMsgs value) = (value, logMsgs)

--zwraca tylko wynik
evalAudit :: Audit a -> a
evalAudit (Audit _ value) = value

class Reportable a where
    toReport :: a -> String