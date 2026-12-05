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
  fmap f (Audit logs x) = Audit logs (f x)

--pakuje wartosc z pusta lista logow (pure) i skleja logi przy laczeniu funkcji z wartoscia (<*>)
instance Applicative Audit where
  pure = Audit []
  (Audit l1 f) <*> (Audit l2 x) = Audit (l1 ++ l2) (f x)

--wyciaga wynik x i przekazuje go do funkcji f
instance Monad Audit where
  return = pure
  (Audit l1 x) >>= f =
    let Audit l2 y = f x
    --sklejenie dwoch list logow ze soba
     in Audit (l1 ++ l2) y

--dodaje pojedynczy napis do listy logow, zwraca pusta krotke
tellAudit :: String -> Audit ()
tellAudit msg = Audit [msg] ()

--zwraca krotke wynik + liste logow
runAudit :: Audit a -> (a, [String])
runAudit (Audit logs x) = (x, logs)

--zwraca tylko wynik
evalAudit :: Audit a -> a
evalAudit (Audit _ x) = x

class Reportable a where
  toReport :: a -> String