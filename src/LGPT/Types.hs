{-# OPTIONS_GHC -Wall #-}
-- Request types for the parser to return
module LGPT.Types
  ( Request (..)
  , Expr    (..)
  , Memory  (..)
  , initialMemory
  ) where

import LGPT.Symbolic  (SymExpr)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Time       (Day)

data Request
  = Hello
  | WhatDayIsIt
  | WhatDayIsTomorrow
  | HowLongAgo       Day
  | WhatIs           Expr
  | Remember         String String
  | TellMe           String
  | Simplify         SymExpr
  | Differentiate    SymExpr String
  | Integrate        SymExpr String
  | SeriesFor        String
  | DiffSeries       String
  | MultiplySeries   String String
  | SeriesForExpr    SymExpr
  | EvalSeries       SymExpr Rational Int
  | LetVar           String SymExpr
  | HelpCmd
  | DiffSteps        SymExpr String
  | FindRoot         SymExpr String Double Int
  | Quit
  | Unknown
  deriving (Eq, Show)

-- basic arithmetic with no precedence due to spec
-- left to right so "two plus three times four" = 20
data Expr
  = Lit  Int
  | Add  Expr Expr
  | Sub  Expr Expr
  | Mul  Expr Expr
  | That
  deriving (Eq, Show)

-- used record syntax 
-- makes the modify calls in TUI much cleaner
-- facts and variables are kept separate on purpose:
-- facts (from Remember) stores plain strings
-- variables (from Let) stores symbolic expressions
data Memory = Memory
  { facts      :: Map String String
  , lastResult :: Maybe Int
  , variables  :: Map String SymExpr
  } deriving (Show)

initialMemory :: Memory
initialMemory = Memory
  { facts      = Map.empty
  , lastResult = Nothing
  , variables  = Map.empty
  }
