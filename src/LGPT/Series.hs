{-# OPTIONS_GHC -Wall #-}
-- Formal power series as lazy infinite lists of Rational coefficients.
-- sinS, cosS, expS defined circularly -- works because of lazy evaluation.
module LGPT.Series
  ( Series
  , constS, addS, subS, mulS, negS, scaleS, divS
  , integS, diffS
  , sinS, cosS, expS, tanS, fibS
  , varS, powS
  , toSeries
  , evalSeriesAt
  , termsOf
  , prettySeries
  ) where

import LGPT.Symbolic (SymExpr (..))
import Data.Ratio    (numerator, denominator)
import Data.List     (foldl')
import Data.Function (fix)

newtype Series = Series [Rational]

unS :: Series -> [Rational]
unS (Series cs) = cs

-- Series under addition form a monoid - really nice also good for tests
-- mempty is the zero series, (<>) is pointwise addition
instance Semigroup Series where
  (<>) = addS

instance Monoid Series where
  mempty = constS 0

-- Num instance for writing i.e. sinS + cosS in tests.
-- abs and signum don't make sense for power series thus error
instance Num Series where
  (+)         = addS
  (*)         = mulS
  negate      = negS
  fromInteger = constS . fromInteger
  abs    = error "abs: not defined for power series"
  signum = error "signum: not defined for power series"

constS :: Rational -> Series
constS c = Series (c : repeat 0)

addS :: Series -> Series -> Series
addS (Series as) (Series bs) = Series (zipWith (+) as bs)

subS :: Series -> Series -> Series
subS (Series as) (Series bs) = Series (zipWith (-) as bs)

negS :: Series -> Series
negS (Series cs) = Series (map negate cs)

scaleS :: Rational -> Series -> Series
scaleS c (Series cs) = Series (map (c *) cs)

-- Cauchy product terminates lazily
-- realised 0 : delay (one output coefficient before recursion) which makes it productive
mulS :: Series -> Series -> Series
mulS (Series (a : as)) g =
  scaleS a g `addS` Series (0 : unS (mulS (Series as) g))
mulS (Series []) _ = constS 0

-- took ages to get right
-- initially did long division term by term in a list comprehension (didn't work since infinite lists)
-- Q is defined in terms of itself with a one-step delay making it productive
-- verified it by checking 1/(1-x) = [1,1,1,1,...]
divS :: Series -> Series -> Maybe Series
divS (Series (a : as)) (Series (b : bs))
  | b == 0    = Nothing
  | otherwise = Just q
  where
    q = Series $ (a / b) : unS (scaleS (1/b) (Series as `subS` mulS (Series bs) q))
divS _ _ = Nothing


diffS :: Series -> Series
diffS (Series (_ : as)) = Series (zipWith (*) (map fromInteger [1..]) as)
diffS (Series [])       = constS 0

integS :: Series -> Series
integS (Series as) = Series (0 : zipWith (/) as (map fromInteger [1..]))

-- got idea after fibs from lecture 
-- sin'=cos and cos'=-sin so sin=integral(cos) and cos=1-integral(sin).
-- integS produces the constant term before needing the rest of the infinite list
-- avoids infinite loop - really cool!
sinS :: Series
sinS = integS cosS

cosS :: Series
cosS = constS 1 `subS` integS sinS

-- could also write expS = constS 1 `addS` integS expS
-- using fix makes it clear that this is a fixed point
expS :: Series
expS = fix (\e -> constS 1 `addS` integS e)

-- Nothing is unreachable since cos(0)=1 but GHC requires it
tanS :: Series
tanS = case sinS `divS` cosS of
  Just s  -> s
  Nothing -> constS 0

-- same as fibs from lectures 
fibS :: Series
fibS = Series (0 : 1 : zipWith (+) (unS fibS) (drop 1 (unS fibS)))

varS :: Series
varS = Series (0 : 1 : repeat 0)

-- binary exponentiation since faster for large powers
powS :: Series -> Int -> Series
powS _  0 = constS 1
powS _  n | n < 0 = constS 0  -- negative exponents not meaningful here
powS s  1 = s
powS s  n
  | even n    = powS (mulS s s) (n `div` 2)
  | otherwise = mulS s (powS s (n - 1))

-- ln and negative powers aren't analytic at 0 so we can't expand them
toSeries :: SymExpr -> Maybe Series
toSeries (SConst c)  = Just (constS c)
toSeries (SVar _)    = Just varS
toSeries (SAdd a b)  = addS <$> toSeries a <*> toSeries b
toSeries (SMul a b)  = mulS <$> toSeries a <*> toSeries b
toSeries (SNeg e)    = negS <$> toSeries e
toSeries (SPow e n)
  | n >= 0           = (`powS` n) <$> toSeries e
  | otherwise        = Nothing
toSeries (SSin _)    = Just sinS
toSeries (SCos _)    = Just cosS
toSeries (SExp _)    = Just expS
toSeries (SLog _)    = Nothing

-- foldl' to avoid building up thunks for large nterms
evalSeriesAt :: Int -> Rational -> Series -> Rational
evalSeriesAt nterms xval (Series cs) =
  foldl' (+) 0 (zipWith (*) (take nterms cs) (iterate (* xval) 1))

termsOf :: Int -> Series -> [Rational]
termsOf n (Series cs) = take n cs

-- prints the first n nonzero terms of a series in a nice readable form
-- showRat is needed since Haskell's default Rational Show prints "p % q" not "p/q"
prettySeries :: Int -> Series -> String
prettySeries n s =
  let cs    = termsOf n s
      terms = [(k, c) | (k, c) <- zip [0 :: Int ..] cs, c /= 0]
  in case terms of
    [] -> "0"
    ((k0,c0) : rest) ->
      showFirst k0 c0
      ++ concatMap (uncurry showNext) rest
      ++ " + ..."
  where
    showFirst k c
      | c < 0     = "-" ++ termStr k (abs c)
      | otherwise  = termStr k c

    showNext k c
      | c < 0     = " - " ++ termStr k (abs c)
      | otherwise  = " + " ++ termStr k c

    termStr 0 c = showRat c
    termStr 1 c
      | c == 1    = "x"
      | otherwise = showRat c ++ "x"
    termStr k c
      | c == 1    = "x^" ++ show k
      | otherwise = showRat c ++ "x^" ++ show k

    showRat r
      | denominator r == 1 = show (numerator r)
      | otherwise           = show (numerator r) ++ "/" ++ show (denominator r)