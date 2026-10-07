{-# OPTIONS_GHC -Wall #-}
-- The REPL. Uses StateT for memory so we don't have to thread it manually.
module LGPT.TUI (runREPL) where

import LGPT.Types
import LGPT.Symbolic
import LGPT.Series       (Series, sinS, cosS, expS, tanS, fibS,
                           mulS, diffS, toSeries, evalSeriesAt,
                           prettySeries)
import LGPT.Parser       (parseRequest)
import LGPT.Helpers      (prompt)
import LGPT.Numbers      (printLonghand)

import qualified Data.Map.Strict as Map
import Data.Ratio           (numerator, denominator)
import Data.Time            (getCurrentTime, utctDay, dayOfWeek,
                             addDays, diffDays)
import System.Exit          (exitSuccess)
import Text.Megaparsec      (parse)
import Control.Monad.State.Strict
import System.IO            (hSetBuffering, stdout, BufferMode (..))

type App a = StateT Memory IO a

runREPL :: IO ()
runREPL = do
  hSetBuffering stdout NoBuffering
  evalStateT loop initialMemory

-- used explicit recursion instead of forever as shows the loop structure clearly
loop :: App ()
loop = do
  lift $ putStr prompt
  input <- lift getLine
  case parse parseRequest "" input of
    Left  _   -> lift $ putStrLn "I don't understand that."
    Right req -> respond req >>= lift . putStrLn
  loop

respond :: Request -> App String

respond Hello = return "Hi there!"

respond WhatDayIsIt = do
  today <- lift (fmap utctDay getCurrentTime)
  return $ "Today is " ++ show (dayOfWeek today) ++ "."

respond WhatDayIsTomorrow = do
  today <- lift (fmap utctDay getCurrentTime)
  let tomorrow = addDays 1 today
  return $ "Tomorrow is " ++ show (dayOfWeek tomorrow) ++ "."

respond (HowLongAgo date) = do
  today <- lift (fmap utctDay getCurrentTime)
  let n = diffDays today date
  return $ show date ++ " was " ++ show n ++ " days ago."

respond (WhatIs expr) = do
  mem <- get
  case evalExpr (lastResult mem) expr of
    Left  err -> return err
    Right n   -> do
      modify (\m -> m { lastResult = Just n })
      return $ "The answer is " ++ showLonghand n ++ "."

respond (Remember name thing) = do
  modify (\m -> m { facts = Map.insert name thing (facts m) })
  return "Okay."

respond (TellMe name) = do
  mem <- get
  return $ case Map.lookup name (facts mem) of
    Just thing -> "Sure - " ++ name ++ " is " ++ thing ++ "."
    Nothing    -> "Sorry, I don't know anything about " ++ name ++ "."

respond (Simplify expr) = do
  mem <- get
  let expr' = applyBindings (variables mem) expr
  return $ "simplified: " ++ show (simplify expr')

respond (Differentiate expr var) = do
  mem <- get
  let expr' = applyBindings (variables mem) expr
  return $ "d/d" ++ var ++ "(" ++ show expr' ++ ") = "
        ++ show (differentiate var expr')

respond (DiffSteps expr var) = do
  mem <- get
  let expr' = applyBindings (variables mem) expr
      (result, steps) = diffWithSteps var expr'
      numbered = zipWith
        (\i s -> "  " ++ show (i :: Int) ++ ". " ++ s)
        [1..] steps
  return $ unlines $
    ["Differentiating " ++ show expr' ++ " w.r.t. " ++ var ++ ":"]
    ++ numbered
    ++ ["Result: " ++ show result]

respond (Integrate expr var) = do
  mem <- get
  let expr' = applyBindings (variables mem) expr
  return $ case integrate var expr' of
    Nothing -> "I can't integrate " ++ show expr'
            ++ " w.r.t. " ++ var
            ++ ". Try a polynomial, sin, cos, or exp."
    Just r  -> "Integral of " ++ show expr'
            ++ " w.r.t. " ++ var
            ++ " = " ++ show r ++ " + C"

respond (FindRoot expr var x0 places) = do
  mem <- get
  let expr' = applyBindings (variables mem) expr
  return $ case findRoot expr' var x0 places of
    Nothing ->
      "Newton's method didn't converge for " ++ show expr'
      ++ ". Try a different starting point."
    Just (root, iters) ->
      "Root of " ++ show expr' ++ " near " ++ show x0 ++ ":\n"
      ++ "  x = " ++ show root ++ "\n"
      ++ "  Converged in " ++ show iters ++ " iterations"

respond (SeriesFor name) =
  return $ case lookupSeries name of
    Nothing -> "I don't know the power series for \""
            ++ name ++ "\"."
    Just s  -> "Power series for " ++ name ++ ": "
            ++ prettySeries 12 s

respond (DiffSeries name) =
  return $ case lookupSeries name of
    Nothing -> "I don't know the series for \"" ++ name ++ "\"."
    Just s  -> "Derivative of " ++ name ++ " series: "
            ++ prettySeries 12 (diffS s)

respond (MultiplySeries n1 n2) =
  return $ case (lookupSeries n1, lookupSeries n2) of
    (Just s1, Just s2) ->
      "Product of " ++ n1 ++ " and " ++ n2 ++ " series: "
      ++ prettySeries 12 (mulS s1 s2)
    _ -> "I don't know one or both of those series."

respond (SeriesForExpr expr) =
  return $ case toSeries expr of
    Nothing -> "Can't convert " ++ show expr
            ++ " to a power series."
    Just s  -> "Power series for " ++ show expr ++ ": "
            ++ prettySeries 12 s

respond (EvalSeries expr xval nterms) =
  return $ case toSeries expr of
    Nothing -> "Can't convert " ++ show expr
            ++ " to a power series."
    Just s  ->
      let result = evalSeriesAt nterms xval s
          dec    = fromRational result :: Double
      in "Evaluating " ++ show expr
      ++ " at x=" ++ showRat xval
      ++ " using " ++ show nterms ++ " terms:\n"
      ++ showRat result ++ " ~= " ++ show dec

respond (LetVar var expr) = do
  modify (\m -> m { variables = Map.insert var expr (variables m) })
  return $ "Set " ++ var ++ " = " ++ show expr ++ "."

respond HelpCmd = return $ unlines
  [ "Available commands:"
  , "  Hello."
  , "  What day is it?"
  , "  What day is it tomorrow?"
  , "  How long ago was YYYY-MM-DD?"
  , "  What is <expr>?       e.g. two plus three times four"
  , "  Remember that <x> is <y>."
  , "  Tell me about <x>."
  , "  Let <var> = <expr>"
  , "  Simplify <expr>"
  , "  Differentiate <expr> wrt <var>"
  , "  Differentiate step by step <expr> wrt <var>"
  , "  Integrate <expr> wrt <var>"
  , "  Find root of <expr> near <x> wrt <var>"
  , "  Series for <expr>"
  , "  Evaluate <expr> at <n> using <k> terms"
  , "  What is the power series for sin/cos/exp/tan/fib?"
  , "  Differentiate the series for sin/cos/exp"
  , "  Multiply the series for sin and cos"
  , "  Help"
  , "  Quit"
  ]

respond Quit = do
  lift $ putStrLn "Goodbye!"
  lift exitSuccess

respond Unknown = return "I don't understand that."

-- left to right no precedence
-- That refers to the last result stored in memory
evalExpr :: Maybe Int -> Expr -> Either String Int
evalExpr _        (Lit n)   = Right n
evalExpr Nothing  That      = Left "I haven't evaluated anything yet."
evalExpr (Just n) That      = Right n
evalExpr prev     (Add a b) = (+) <$> evalExpr prev a <*> evalExpr prev b
evalExpr prev     (Sub a b) = (-) <$> evalExpr prev a <*> evalExpr prev b
evalExpr prev     (Mul a b) = (*) <$> evalExpr prev a <*> evalExpr prev b

-- can add many more series here later 
-- tan is derived via divS!
lookupSeries :: String -> Maybe Series
lookupSeries "sin" = Just sinS
lookupSeries "cos" = Just cosS
lookupSeries "exp" = Just expS
lookupSeries "tan" = Just tanS
lookupSeries "fib" = Just fibS
lookupSeries _     = Nothing

showLonghand :: Int -> String
showLonghand n
  | n >= 0 && n <= 1000000    = printLonghand n
  | n < 0 && abs n <= 1000000 = "negative " ++ printLonghand (abs n)
  | otherwise                  = show n

showRat :: Rational -> String
showRat r
  | denominator r == 1 = show (numerator r)
  | otherwise          = show (numerator r) ++ "/"
                      ++ show (denominator r)
