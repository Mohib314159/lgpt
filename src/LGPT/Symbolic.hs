{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wall #-}
-- Symbolic expressions
-- Two simplification modes: 
-- simplify (polynomial normal form)
-- simplifyRules (rule-based, preserves trig/exp/log constructors)
module LGPT.Symbolic
  ( SymExpr (..)
  , simplify
  , simplifyRules
  , differentiate
  , diffWithSteps
  , integrate
  , findRoot
  , applyBindings
  , addSimp, mulSimp, powSimp, negSimp
  , mapExpr
  ) where

import Data.Ratio        (numerator, denominator)
import qualified Data.Map.Strict as Map
import Data.Map.Strict   (Map)
import Data.List         (sortBy)
import Data.Ord          (comparing, Down (..))
import Control.Monad.Writer (Writer, tell, runWriter)

data SymExpr
  = SConst Rational
  | SVar   String
  | SAdd   SymExpr SymExpr
  | SMul   SymExpr SymExpr
  | SPow   SymExpr Int
  | SNeg   SymExpr
  | SSin   SymExpr
  | SCos   SymExpr
  | SExp   SymExpr
  | SLog   SymExpr
  deriving (Eq, Ord)

type Monomial = Map String Int
type Poly     = Map Monomial Rational

constPoly :: Rational -> Poly
constPoly 0 = Map.empty
constPoly c = Map.singleton Map.empty c

varPoly :: String -> Poly
varPoly v = Map.singleton (Map.singleton v 1) 1

addPoly :: Poly -> Poly -> Poly
addPoly p q = Map.filter (/= 0) (Map.unionWith (+) p q)

negPoly :: Poly -> Poly
negPoly = Map.map negate

mulMono :: Monomial -> Monomial -> Monomial
mulMono = Map.unionWith (+)

mulPoly :: Poly -> Poly -> Poly
mulPoly p q = Map.filter (/= 0) $
  Map.fromListWith (+)
    [(mulMono m1 m2, c1 * c2) | (m1,c1) <- Map.toList p, (m2,c2) <- Map.toList q]

powPoly :: Poly -> Int -> Poly
powPoly _  0 = constPoly 1
powPoly p  1 = p
powPoly p  n = mulPoly p (powPoly p (n - 1))

-- represents every polynomial as Map (Map String Int) Rational
-- i.e. 3x^2*y becomes {{"x"->2,"y"->1} -> 3}.
-- collecting like terms is then just Map.unionWith (+) hence why initail attempt using Map SymExpr Rational had so many bugs 
-- SNeg (SNeg x) and x never merged, and SConst (-3) and SNeg (SConst 3) did not match
-- note that SSin and SCos aren't polynomials
-- act as plain variables here meaning can't use toPoly inside other functions 
toPoly :: SymExpr -> Poly
toPoly (SConst c)  = constPoly c
toPoly (SVar v)    = varPoly v
toPoly (SAdd a b)  = addPoly (toPoly a) (toPoly b)
toPoly (SMul a b)  = mulPoly (toPoly a) (toPoly b)
toPoly (SPow e n)
  | n >= 0         = powPoly (toPoly e) n
  | otherwise      = varPoly (show (SPow e n))
toPoly (SNeg e)    = negPoly (toPoly e)
toPoly e           = varPoly (show e)

fromPoly :: Poly -> SymExpr
fromPoly p
  | Map.null p = SConst 0
  | otherwise  =
      let terms = sortBy
            (comparing (\(m,_) -> (Down (monomialDegree m), Map.toAscList m)))
            (Map.toList p)
      in foldr1 SAdd (map termToExpr terms)
  where
    monomialDegree = sum . Map.elems

    termToExpr (mono, c)
      | Map.null mono = SConst c
      | c ==  1       = monoToExpr mono
      | c == -1       = SNeg (monoToExpr mono)
      | c >   0       = SMul (SConst c) (monoToExpr mono)
      | otherwise     = SNeg (SMul (SConst (negate c)) (monoToExpr mono))

    monoToExpr mono =
      foldr1 SMul (map varPow (sortBy (comparing fst) (Map.toList mono)))

    varPow (v, 1) = SVar v
    varPow (v, n) = SPow (SVar v) n

-- two simplification modes since using simplify inside broke second derivatives:
-- simplify calls toPoly which turns SSin (SVar "x") into SVar "sin(x)" then diff gives 0 for it
-- now simplify is only used for final output shown to user
-- simplifyRules is used now since SSin, SCos, SExp etc. unaffected so can be differentiated correctly 
simplify :: SymExpr -> SymExpr
simplify = fromPoly . toPoly

simplifyRules :: SymExpr -> SymExpr
simplifyRules = go (100 :: Int)
  where
    go 0 e = e
    go n e = let e' = mapExpr rules e
             in  if e' == e then e else go (n-1) e'

-- rewriting rules that simplifyRules uses
-- covers constant folding, identity elements (0+e, 1*e etc.), power laws, double negation, and merging coefficients
-- the notConst guard stops i.e. (2*2) matching the e1==e2 rule.
rules :: SymExpr -> SymExpr
rules (SAdd (SConst a) (SConst b))           = SConst (a + b)
rules (SMul (SConst a) (SConst b))           = SConst (a * b)
rules (SPow (SConst a) n)                    = SConst (a ^^ n)
rules (SNeg (SConst a))                      = SConst (negate a)
rules (SAdd (SConst 0) e)                    = e
rules (SAdd e          (SConst 0))           = e
rules (SMul (SConst 0) _)                    = SConst 0
rules (SMul _          (SConst 0))           = SConst 0
rules (SMul (SConst 1) e)                    = e
rules (SMul e          (SConst 1))           = e
rules (SPow _          0)                    = SConst 1
rules (SPow e          1)                    = e
rules (SPow (SPow e m) n)                    = SPow e (m * n)
rules (SNeg (SNeg e))                        = e
rules (SMul (SConst a) (SNeg e))             = SMul (SConst (negate a)) e
rules (SMul (SNeg e)   (SConst a))           = SMul (SConst (negate a)) e
rules (SMul (SConst a) (SMul (SConst b) e)) = SMul (SConst (a*b)) e
rules (SMul e1 e2)   | e1 == e2
                     && notConst e1          = SPow e1 2
rules (SMul e  (SNeg e')) | e == e'
                           && notConst e     = SNeg (SPow e 2)
rules (SMul (SNeg e) e')  | e == e'
                           && notConst e     = SNeg (SPow e 2)
rules e                                      = e

-- added this after rules kept matching on constants
notConst :: SymExpr -> Bool
notConst (SConst _) = False
notConst _          = True

instance Show SymExpr where
  show e@(SAdd _ _)       = showSum (flatTerms e)
  show (SConst r)
    | denominator r == 1  = show (numerator r)
    | otherwise           = show (numerator r) ++ "/" ++ show (denominator r)
  show (SVar v)           = v
  show (SMul (SConst c) e)
    | c == -1             = "-" ++ showFactor e
    | denominator c == 1  = show (numerator c) ++ showFactor e
    | otherwise           = show (SConst c) ++ showFactor e
  show (SMul e (SConst c))
    | c == -1             = "-" ++ showFactor e
    | denominator c == 1  = show (numerator c) ++ showFactor e
    | otherwise           = show (SConst c) ++ showFactor e
  show (SMul a b)         = showFactor a ++ showFactor b
  show (SPow e n)         = showBase e ++ "^" ++ show n
  show (SNeg e)           = "-" ++ showFactor e
  show (SSin e)           = "sin(" ++ show e ++ ")"
  show (SCos e)           = "cos(" ++ show e ++ ")"
  show (SExp e)           = "exp(" ++ show e ++ ")"
  show (SLog e)           = "ln(" ++ show e ++ ")"

flatTerms :: SymExpr -> [SymExpr]
flatTerms (SAdd a b) = flatTerms a ++ flatTerms b
flatTerms e          = [e]

showSum :: [SymExpr] -> String
showSum []     = "0"
showSum (t:ts) = showFirst t ++ concatMap showNext ts
  where
    showFirst e = case negPart e of
      Just pos -> "-" ++ showFactor pos
      Nothing  -> show e
    showNext e  = case negPart e of
      Just pos -> " - " ++ showFactor pos
      Nothing  -> " + " ++ show e

-- figures out whether a term should print with a leading minus
-- differentiation can produce minus sign in 4 ways
-- SNeg e is normal negation
-- SConst c | c < 0 is negative number 
-- SMul (SConst c) e | c < 0 is term with negative coefficient
-- SMul a (SNeg b)negation on right from the product rule
-- ensures output looks nice 
negPart :: SymExpr -> Maybe SymExpr
negPart (SNeg e)                          = Just e
negPart (SConst c)          | c < 0      = Just (SConst (negate c))
negPart (SMul (SConst c) e) | c < 0      = Just (SMul (SConst (negate c)) e)
negPart (SMul a (SNeg b))                 = Just (SMul a b)
negPart _                                 = Nothing

showFactor :: SymExpr -> String
showFactor e@(SAdd _ _) = "(" ++ show e ++ ")"
showFactor e             = show e

showBase :: SymExpr -> String
showBase e@(SVar _)   = show e
showBase e@(SConst _) = show e
showBase e@(SSin _)   = show e
showBase e@(SCos _)   = show e
showBase e@(SExp _)   = show e
showBase e@(SLog _)   = show e
showBase e             = "(" ++ show e ++ ")"

-- helpers
-- check for obvious reducible cases before simplifyRules runs
--  written as diff was producing i.e. 1*cos(x) + x*0 which looked ugly before any simplification
addSimp :: SymExpr -> SymExpr -> SymExpr
addSimp (SConst 0) e          = e
addSimp e          (SConst 0) = e
addSimp (SConst a) (SConst b) = SConst (a + b)
addSimp e1 e2                 = SAdd e1 e2
 
mulSimp :: SymExpr -> SymExpr -> SymExpr
mulSimp (SConst 0) _          = SConst 0
mulSimp _          (SConst 0) = SConst 0
mulSimp (SConst 1) e          = e
mulSimp e          (SConst 1) = e
mulSimp (SConst a) (SConst b) = SConst (a * b)
mulSimp e1 e2                 = SMul e1 e2
 
powSimp :: SymExpr -> Int -> SymExpr
powSimp _          0 = SConst 1
powSimp e          1 = e
powSimp (SConst a) n = SConst (a ^^ n)
powSimp e          n = SPow e n
 
negSimp :: SymExpr -> SymExpr
negSimp (SConst a) = SConst (negate a)
negSimp (SNeg e)   = e
negSimp e          = SNeg e

-- bottom-up traversal
mapExpr :: (SymExpr -> SymExpr) -> SymExpr -> SymExpr
mapExpr f e = f $ case e of
  SAdd a b -> SAdd (mapExpr f a) (mapExpr f b)
  SMul a b -> SMul (mapExpr f a) (mapExpr f b)
  SPow a n -> SPow (mapExpr f a) n
  SNeg a   -> SNeg (mapExpr f a)
  SSin a   -> SSin (mapExpr f a)
  SCos a   -> SCos (mapExpr f a)
  SExp a   -> SExp (mapExpr f a)
  SLog a   -> SLog (mapExpr f a)
  leaf     -> leaf

-- substitutes bound variables into an expression
-- bindings resolved only when used
-- if you write Let x = y+1 and then Let y = 2, x stays as y+1 until you use x somewhere and y is already bound by then
-- wanted to avoid infinite loops due to self referencing
applyBindings :: Map String SymExpr -> SymExpr -> SymExpr
applyBindings env e = Map.foldrWithKey subVar e env
  where
    subVar v val = mapExpr (\case
      SVar v' | v' == v -> val
      other             -> other)

-- uses simplifyRules instead of simply (mentioned above)
differentiate :: String -> SymExpr -> SymExpr
differentiate var = simplifyRules . diff var

diff :: String -> SymExpr -> SymExpr
diff _ (SConst _)   = SConst 0
diff var (SVar v)
  | v == var        = SConst 1
  | otherwise       = SConst 0
diff var (SAdd a b) = addSimp (diff var a) (diff var b)
diff var (SMul a b) = addSimp (mulSimp (diff var a) b)
                              (mulSimp a (diff var b))
diff var (SPow e n) = mulSimp (mulSimp (SConst (fromIntegral n)) (powSimp e (n-1)))
                              (diff var e)
diff var (SNeg e)   = negSimp (diff var e)
diff var (SSin e)   = mulSimp (SCos e) (diff var e)
diff var (SCos e)   = negSimp (mulSimp (SSin e) (diff var e))
diff var (SExp e)   = mulSimp (SExp e) (diff var e)
diff var (SLog e)   = mulSimp (powSimp e (-1)) (diff var e)

integrate :: String -> SymExpr -> Maybe SymExpr
integrate var e = fmap simplifyRules (integ var e)

integ :: String -> SymExpr -> Maybe SymExpr
integ var (SConst c)
  | c == 0              = Just $ SConst 0
  | otherwise           = Just $ mulSimp (SConst c) (SVar var)
integ var (SVar v)
  | v == var            = Just $ mulSimp (SConst (1/2)) (powSimp (SVar var) 2)
  -- integrating a different variable gives a product
  -- sorted alphabetically just to keep the output nice
  | otherwise           = Just $ SMul (SVar (min var v)) (SVar (max var v))
integ var (SAdd a b)    = do
  ra <- integ var a
  rb <- integ var b
  return (addSimp ra rb)
integ var (SNeg e)      = fmap negSimp (integ var e)
integ var (SMul (SConst c) e) = fmap (mulSimp (SConst c)) (integ var e)
integ var (SMul e (SConst c)) = fmap (mulSimp (SConst c)) (integ var e)
integ var (SPow (SVar v) n)
  -- n == -1 would need ln|x| (don't have)
  | v == var && n == -1 = Nothing
  | v == var            = Just $ mulSimp (SConst (1 / fromIntegral (n+1)))
                                 (powSimp (SVar var) (n+1))
  | otherwise           = Just $ SMul (SVar (min var v)) (SPow (SVar (max var v)) n)
integ var (SSin (SVar v))
  | v == var            = Just $ negSimp (SCos (SVar var))
  | otherwise           = Just $ mulSimp (SVar var) (SSin (SVar v))
integ var (SCos (SVar v))
  | v == var            = Just $ SSin (SVar var)
  | otherwise           = Just $ mulSimp (SVar var) (SCos (SVar v))
integ var (SExp (SVar v))
  | v == var            = Just $ SExp (SVar var)
  | otherwise           = Just $ mulSimp (SVar var) (SExp (SVar v))
integ _ _               = Nothing

evalDouble :: Map String Double -> SymExpr -> Maybe Double
evalDouble _   (SConst c)  = Just (fromRational c)
evalDouble env (SVar v)    = Map.lookup v env
evalDouble env (SAdd a b)  = (+)    <$> evalDouble env a <*> evalDouble env b
evalDouble env (SMul a b)  = (*)    <$> evalDouble env a <*> evalDouble env b
evalDouble env (SPow e n)  = (^^n)  <$> evalDouble env e
evalDouble env (SNeg e)    = negate <$> evalDouble env e
evalDouble env (SSin e)    = sin    <$> evalDouble env e
evalDouble env (SCos e)    = cos    <$> evalDouble env e
evalDouble env (SExp e)    = exp    <$> evalDouble env e
evalDouble env (SLog e)    = do
  v <- evalDouble env e
  if v > 0 then Just (log v) else Nothing

-- initially tried to track the step log by passing an explicit list through every recursive function call
-- switching to Writer was much cleaner since each case just calls tell and the log builds up automatically
diffWithSteps :: String -> SymExpr -> (SymExpr, [String])
diffWithSteps var e =
  let (result, steps) = runWriter (diffW var e)
  in  (simplifyRules result, steps)

diffW :: String -> SymExpr -> Writer [String] SymExpr
diffW var e = case e of
  SConst _ -> do
    tell ["Constant rule: d/d" ++ var ++ "(c) = 0"]
    return (SConst 0)
 
  SVar v
    | v == var  -> do
        tell ["Variable rule: d/d" ++ var ++ "(" ++ var ++ ") = 1"]
        return (SConst 1)
    | otherwise -> do
        tell ["Constant rule: " ++ v ++ " is constant w.r.t. " ++ var]
        return (SConst 0)
 
  SAdd a b -> do
    tell ["Sum rule: d(" ++ show a ++ " + " ++ show b ++ ")"]
    da <- diffW var a
    db <- diffW var b
    return (addSimp da db)
 
  SMul a b -> do
    tell ["Product rule: d(" ++ show a ++ " * " ++ show b ++ ") = f'g + fg'"]
    da <- diffW var a
    db <- diffW var b
    return (addSimp (mulSimp da b) (mulSimp a db))
 
  SPow ex n -> do
    tell ["Power rule: d(" ++ show ex ++ "^" ++ show n ++ ")"]
    de <- diffW var ex
    return (mulSimp (mulSimp (SConst (fromIntegral n)) (powSimp ex (n-1))) de)
 
  SNeg ex -> do
    tell ["Negation: d(-f) = -d(f)"]
    de <- diffW var ex
    return (negSimp de)
 
  SSin ex -> do
    tell ["Chain rule: d(sin(" ++ show ex ++ ")) = cos(" ++ show ex ++ ") * d(" ++ show ex ++ ")"]
    de <- diffW var ex
    return (mulSimp (SCos ex) de)
 
  SCos ex -> do
    tell ["Chain rule: d(cos(" ++ show ex ++ ")) = -sin(" ++ show ex ++ ") * d(" ++ show ex ++ ")"]
    de <- diffW var ex
    return (negSimp (mulSimp (SSin ex) de))
 
  SExp ex -> do
    tell ["Chain rule: d(exp(" ++ show ex ++ ")) = exp(" ++ show ex ++ ") * d(" ++ show ex ++ ")"]
    de <- diffW var ex
    return (mulSimp (SExp ex) de)
 
  SLog ex -> do
    tell ["Chain rule: d(ln(" ++ show ex ++ ")) = (1/" ++ show ex ++ ") * d(" ++ show ex ++ ")"]
    de <- diffW var ex
    return (mulSimp (powSimp ex (-1)) de)

-- Newton's method as a lazy infinite list of approximations
-- uses Double since you can't do Newton iterations in exact rationals for sin and exp
newtonSeq :: SymExpr -> String -> Double -> [Double]
newtonSeq f var  = iterate step 
  where
    f'       = differentiate var f
    evalAt x = evalDouble (Map.singleton var x)
    step x   = case (evalAt x f, evalAt x f') of
      (Just fx, Just fx') | abs fx' > 1e-15 -> x - fx / fx'
      _                                      -> x
-- finds the root of an expression using Newton's method
-- generates a sequence of guesses and pairs them up to see how much they change each step
findRoot :: SymExpr -> String -> Double -> Int -> Maybe (Double, Int)
findRoot f var x0 places =
  let tol        = 10 ** fromIntegral (negate places) :: Double
  -- cap at 101 iterations to avoid infinite loop if no root nearby
      xs         = take 101 (newtonSeq f var x0)
      pairs      = zip xs (drop 1 xs)
      converged  = dropWhile (\(a,b) -> abs (a-b) > tol) pairs
  in case converged of
       []          -> Nothing
       ((x,_) : _) ->
         let iters = length (takeWhile (\(a,b) -> abs (a-b) > tol) pairs) + 1
         in Just (x, iters)
