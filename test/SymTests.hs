module SymTests (symTests) where

import Test.Tasty
import Test.Tasty.HUnit
import LGPT.Symbolic
import LGPT.Series

symTests :: TestTree
symTests = testGroup "Tests"
  [ simplifyTests
  , differentiateTests
  , integrateTests
  , seriesTests
  , toSeriesTests
  , divSeriesTests
  , numInstanceTests
  ]

x, y, z :: SymExpr
x = SVar "x"; y = SVar "y"; z = SVar "z"

n :: Integer -> SymExpr
n = SConst . fromInteger

simplifiesTo :: SymExpr -> String -> Assertion
simplifiesTo e expected = show (simplify e) @?= expected

diffEq :: String -> SymExpr -> String -> Assertion
diffEq var e expected = show (differentiate var e) @?= expected

integratesTo :: String -> SymExpr -> String -> Assertion
integratesTo var e expected =
  case integrate var e of
    Nothing -> assertFailure $ "Expected Just but got Nothing for: " ++ show e
    Just r  -> show r @?= expected

cantIntegrate :: String -> SymExpr -> Assertion
cantIntegrate var e =
  case integrate var e of
    Nothing -> return ()
    Just r  -> assertFailure $ "Expected Nothing but got: " ++ show r

simplifyTests :: TestTree
simplifyTests = testGroup "Simplify"
  [ testGroup "Adding zero"
    [ testCase "x + 0 = x"     $ simplifiesTo (SAdd x (n 0))               "x"
    , testCase "0 + x = x"     $ simplifiesTo (SAdd (n 0) x)               "x"
    , testCase "0 + 0 = 0"     $ simplifiesTo (SAdd (n 0) (n 0))           "0"
    , testCase "x + 0 + 0 = x" $ simplifiesTo (SAdd (SAdd x (n 0)) (n 0)) "x"
    ]
  , testGroup "Multiplying by 0 and 1"
    [ testCase "x * 1 = x" $ simplifiesTo (SMul x (n 1))     "x"
    , testCase "1 * x = x" $ simplifiesTo (SMul (n 1) x)     "x"
    , testCase "x * 0 = 0" $ simplifiesTo (SMul x (n 0))     "0"
    , testCase "0 * x = 0" $ simplifiesTo (SMul (n 0) x)     "0"
    ]
  , testGroup "Powers"
    [ testCase "x^0 = 1"          $ simplifiesTo (SPow x 0)                        "1"
    , testCase "x^1 = x"          $ simplifiesTo (SPow x 1)                        "x"
    , testCase "2^10 = 1024"      $ simplifiesTo (SPow (n 2) 10)                   "1024"
    , testCase "x^2 * x^3 = x^5" $ simplifiesTo (SMul (SPow x 2) (SPow x 3))      "x^5"
    , testCase "(x^2)^3 = x^6"   $ simplifiesTo (SPow (SPow x 2) 3)               "x^6"
    ]
  , testGroup "Constant folding"
    [ testCase "3 + 5 = 8"     $ simplifiesTo (SAdd (n 3) (n 5))           "8"
    , testCase "3 * 5 = 15"    $ simplifiesTo (SMul (n 3) (n 5))           "15"
    , testCase "100 - 37 = 63" $ simplifiesTo (SAdd (n 100) (SNeg (n 37))) "63"
    ]
  , testGroup "Like terms"
    [ testCase "x + x = 2x"   $ simplifiesTo (SAdd x x)                             "2x"
    , testCase "x - x = 0"    $ simplifiesTo (SAdd x (SNeg x))                      "0"
    , testCase "2x + 3x = 5x" $ simplifiesTo (SAdd (SMul (n 2) x) (SMul (n 3) x)) "5x"
    ]
  , testGroup "Multiple variables"
    [ testCase "x + y" $ simplifiesTo (SAdd x y) "x + y"
    -- mixed monomials sort before pure powers at the same degree
    -- so (x+y)^2 gives 2xy + x^2 + y^2 not x^2 + 2xy + y^2
    , testCase "(x+y)^2"    $ simplifiesTo (SPow (SAdd x y) 2) "2xy + x^2 + y^2"
    , testCase "(x+1)^2"    $ simplifiesTo (SPow (SAdd x (n 1)) 2) "x^2 + 2x + 1"
    , testCase "(x+1)(x-1)" $ simplifiesTo
        (SMul (SAdd x (n 1)) (SAdd x (SNeg (n 1)))) "x^2 - 1"
    ]
  , testGroup "Negation"
    [ testCase "--x = x"  $ simplifiesTo (SNeg (SNeg x))                          "x"
    , testCase "-(x+y)"   $ simplifiesTo (SNeg (SAdd x y))                        "-x - y"
    , testCase "-2x-y"    $ simplifiesTo (SAdd (SMul (n (-2)) x) (SNeg y))        "-2x - y"
    ]
  , testGroup "sin and cos simplify like polynomials"
    [ testCase "sin+sin = 2sin"  $ simplifiesTo (SAdd (SSin x) (SSin x))           "2sin(x)"
    , testCase "cos-cos = 0"     $ simplifiesTo (SAdd (SCos x) (SNeg (SCos x)))    "0"
    , testCase "sin*sin = sin^2" $ simplifiesTo (SMul (SSin x) (SSin x))           "sin(x)^2"
    ]
  , testGroup "Misc"
    [ testCase "10x+20y-5x-10y = 5x+10y" $ simplifiesTo
        (SAdd (SAdd (SAdd (SMul (n 10) x) (SMul (n 20) y))
          (SNeg (SMul (n 5) x))) (SNeg (SMul (n 10) y)))
        "5x + 10y"
    ]
  ]

differentiateTests :: TestTree
differentiateTests = testGroup "Differentiate"
  [ testGroup "Constants and variables"
    [ testCase "d/dx(0)"   $ diffEq "x" (n 0)    "0"
    , testCase "d/dx(1)"   $ diffEq "x" (n 1)    "0"
    , testCase "d/dx(x)"   $ diffEq "x" x        "1"
    , testCase "d/dx(y)"   $ diffEq "x" y        "0"
    ]
  , testGroup "Powers"
    [ testCase "d/dx(x^2) = 2x"   $ diffEq "x" (SPow x 2)       "2x"
    , testCase "d/dx(x^3) = 3x^2" $ diffEq "x" (SPow x 3)       "3x^2"
    , testCase "d/dx(5x) = 5"     $ diffEq "x" (SMul (n 5) x)   "5"
    ]
  , testGroup "Sum rule"
    [ testCase "d/dx(x^2+x)"   $ diffEq "x" (SAdd (SPow x 2) x)        "2x + 1"
    , testCase "d/dx(x^3-x)"   $ diffEq "x" (SAdd (SPow x 3) (SNeg x)) "3x^2 - 1"
    , testCase "d/dx(x+y) = 1" $ diffEq "x" (SAdd x y)                 "1"
    ]
  , testGroup "Product rule"
    [ testCase "d/dx(x^2*sin(x))" $ diffEq "x" (SMul (SPow x 2) (SSin x)) "2xsin(x) + x^2cos(x)"
    , testCase "d/dx(x*cos(x))"   $ diffEq "x" (SMul x (SCos x))           "cos(x) - xsin(x)"
    , testCase "d/dx(sin*cos)"    $ diffEq "x" (SMul (SSin x) (SCos x))    "cos(x)^2 - sin(x)^2"
    ]
  , testGroup "Trig"
    [ testCase "d/dx(sin) = cos"   $ diffEq "x" (SSin x)             "cos(x)"
    , testCase "d/dx(cos) = -sin"  $ diffEq "x" (SCos x)             "-sin(x)"
    , testCase "d/dx(2sin) = 2cos" $ diffEq "x" (SMul (n 2) (SSin x)) "2cos(x)"
    ]
  , testGroup "Exp and log"
    [ testCase "d/dx(exp) = exp"  $ diffEq "x" (SExp x) "exp(x)"
    , testCase "d/dx(ln) = x^-1" $ diffEq "x" (SLog x) "x^-1"
    ]
  , testGroup "Chain rule"
    [ testCase "d/dx(sin(x^2))" $ diffEq "x" (SSin (SPow x 2))       "cos(x^2)2x"
    , testCase "d/dx(exp(2x))"  $ diffEq "x" (SExp (SMul (n 2) x))   "2exp(2x)"
    , testCase "d/dx(cos(2x))"  $ diffEq "x" (SCos (SMul (n 2) x))   "-2sin(2x)"
    ]
  , testGroup "Second derivatives"
    [ testCase "d^2/dx^2(x^2) = 2" $
        show (differentiate "x" (differentiate "x" (SPow x 2))) @?= "2"
    , testCase "d^2/dx^2(sin) = -sin" $
        show (differentiate "x" (differentiate "x" (SSin x))) @?= "-sin(x)"
    , testCase "d^2/dx^2(exp) = exp" $
        show (differentiate "x" (differentiate "x" (SExp x))) @?= "exp(x)"
    ]
  , testGroup "Step by step"
    [ testCase "result matches differentiate" $
        fst (diffWithSteps "x" (SPow x 3)) @?= differentiate "x" (SPow x 3)
    , testCase "steps non-empty" $
        not (null (snd (diffWithSteps "x" (SAdd (SPow x 2) (SSin x))))) @?= True
    ]
  ]

integrateTests :: TestTree
integrateTests = testGroup "Integrate"
  [ testGroup "Constants and powers"
    [ testCase "1 dx = x"   $ integratesTo "x" (n 1)        "x"
    , testCase "5 dx = 5x"  $ integratesTo "x" (n 5)        "5x"
    , testCase "x dx"       $ integratesTo "x" x             "1/2x^2"
    , testCase "x^2 dx"     $ integratesTo "x" (SPow x 2)   "1/3x^3"
    , testCase "x^3 dx"     $ integratesTo "x" (SPow x 3)   "1/4x^4"
    ]
  , testGroup "Trig"
    [ testCase "sin = -cos"   $ integratesTo "x" (SSin x)             "-cos(x)"
    , testCase "cos = sin"    $ integratesTo "x" (SCos x)             "sin(x)"
    , testCase "2sin = -2cos" $ integratesTo "x" (SMul (n 2) (SSin x)) "-2cos(x)"
    ]
  , testGroup "Exponential"
    [ testCase "exp = exp" $ integratesTo "x" (SExp x) "exp(x)"
    ]
  , testGroup "can't integrate"
    [ testCase "sin(x)*cos(x)" $ cantIntegrate "x" (SMul (SSin x) (SCos x))
    , testCase "ln(x)"         $ cantIntegrate "x" (SLog x)
    , testCase "x^(-1)"        $ cantIntegrate "x" (SPow x (-1))
    ]
  , testGroup "diff after integrate should give back the original"
    [ testCase "x" $
        case integrate "x" x of
          Nothing -> assertFailure "failed"
          Just r  -> show (differentiate "x" r) @?= "x"
    , testCase "x^2" $
        case integrate "x" (SPow x 2) of
          Nothing -> assertFailure "failed"
          Just r  -> show (differentiate "x" r) @?= "x^2"
    , testCase "sin" $
        case integrate "x" (SSin x) of
          Nothing -> assertFailure "failed"
          Just r  -> show (differentiate "x" r) @?= "sin(x)"
    , testCase "cos" $
        case integrate "x" (SCos x) of
          Nothing -> assertFailure "failed"
          Just r  -> show (differentiate "x" r) @?= "cos(x)"
    , testCase "exp" $
        case integrate "x" (SExp x) of
          Nothing -> assertFailure "failed"
          Just r  -> show (differentiate "x" r) @?= "exp(x)"
    ]
  ]

seriesTests :: TestTree
seriesTests = testGroup "Series"
  [ testGroup "First few coefficients"
    [ testCase "sin first 10" $
        termsOf 10 sinS @?= [0, 1, 0, -1/6, 0, 1/120, 0, -1/5040, 0, 1/362880]
    , testCase "cos first 10" $
        termsOf 10 cosS @?= [1, 0, -1/2, 0, 1/24, 0, -1/720, 0, 1/40320, 0]
    , testCase "exp first 8"  $
        termsOf 8 expS @?= [1, 1, 1/2, 1/6, 1/24, 1/120, 1/720, 1/5040]
    ]
  , testGroup "Differentiating a series"
    [ testCase "diff sinS = cosS"    $ termsOf 10 (diffS sinS) @?= termsOf 10 cosS
    , testCase "diff cosS = -sinS"   $ termsOf 10 (diffS cosS) @?= map negate (termsOf 10 sinS)
    , testCase "diff expS = expS"    $ termsOf 10 (diffS expS) @?= termsOf 10 expS
    , testCase "diff twice sinS = -sinS" $ termsOf 8 (diffS (diffS sinS)) @?= map negate (termsOf 8 sinS)
    ]
  , testGroup "Arithmetic"
    [ testCase "sinS - sinS = 0"  $ termsOf 10 (subS sinS sinS) @?= replicate 10 0
    , testCase "scaleS 2 sinS"    $ termsOf 8  (scaleS 2 sinS)  @?= map (*2) (termsOf 8 sinS)
    ]
  , testGroup "Monoid"
    [ testCase "mempty <> sinS = sinS" $ termsOf 8 (mempty <> sinS) @?= termsOf 8 sinS
    , testCase "sinS <> mempty = sinS" $ termsOf 8 (sinS <> mempty) @?= termsOf 8 sinS
    ]
  , testGroup "fibS"
    [ testCase "first 8 terms" $ termsOf 8 fibS @?= [0, 1, 1, 2, 3, 5, 8, 13]
    ]
  , testGroup "sin^2 + cos^2 = 1"
    [ testCase "12 terms" $
        termsOf 12 (addS (mulS sinS sinS) (mulS cosS cosS)) @?= 1 : replicate 11 0
    ]
  ]

toSeriesTests :: TestTree
toSeriesTests = testGroup "toSeries"
  [ testCase "constant 5"  $ termsOf 5 <$> toSeries (SConst 5)       @?= Just [5,0,0,0,0]
  , testCase "x"           $ termsOf 5 <$> toSeries (SVar "x")       @?= Just [0,1,0,0,0]
  , testCase "x^2"         $ termsOf 5 <$> toSeries (SPow (SVar "x") 2) @?= Just [0,0,1,0,0]
  , testCase "sin first 6" $
      take 6 <$> (termsOf 12 <$> toSeries (SSin (SVar "x")))
      @?= Just [0,1,0,-1/6,0,1/120]
  , testCase "ln fails" $
      case toSeries (SLog (SVar "x")) of
        Nothing -> return ()
        Just _  -> assertFailure "Expected Nothing"
  , testCase "x^(-1) fails" $
      case toSeries (SPow (SVar "x") (-1)) of
        Nothing -> return ()
        Just _  -> assertFailure "Expected Nothing"
  ]

divSeriesTests :: TestTree
divSeriesTests = testGroup "divS"
  [ testCase "1/(1-x) = geometric series" $
      case constS 1 `divS` (constS 1 `subS` varS) of
        Nothing -> assertFailure "divS returned Nothing"
        Just s  -> termsOf 6 s @?= [1, 1, 1, 1, 1, 1]
  , testCase "dividing by zero gives Nothing" $
      case constS 1 `divS` constS 0 of
        Nothing -> return ()
        Just _  -> assertFailure "Should have returned Nothing"
  , testCase "tanS first 8" $ termsOf 8 tanS @?= [0, 1, 0, 1/3, 0, 2/15, 0, 17/315]
  ]

numInstanceTests :: TestTree
numInstanceTests = testGroup "Num instance"
  [ testCase "sinS + cosS via (+)" $ termsOf 8 (sinS + cosS) @?= termsOf 8 (addS sinS cosS)
  , testCase "sinS * cosS via (*)" $ termsOf 8 (sinS * cosS) @?= termsOf 8 (mulS sinS cosS)
  , testCase "fromInteger 1"       $ termsOf 5 (1 :: Series) @?= [1, 0, 0, 0, 0]
  ]