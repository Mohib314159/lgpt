{-# OPTIONS_GHC -Wall #-}
-- Parser for natural language commands.
module LGPT.Parser (parseRequest) where

import LGPT.Types
import LGPT.Symbolic (SymExpr (..))
import LGPT.Helpers  (Parser)
import LGPT.Numbers  (parseLonghand)

import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import Data.Time     (fromGregorian)
import Data.Char     (isSpace)
import Control.Monad (void)

lexeme :: Parser a -> Parser a
lexeme p = p <* space

-- had to add this after "Differentiate x^2 x" was being
-- parsed wrong: the x at the end was being consumed by the expression parser
--requiring "wrt" fixes it
keyword :: String -> Parser ()
keyword w = try $ do
  _ <- space
  _ <- string w
  notFollowedBy alphaNumChar
  _ <- space
  return ()

parseRequest :: Parser Request
parseRequest = choice
  [ try parseHello
  , try parseWhatDayIsTomorrow
  , try parseWhatDayIsIt
  , try parseHowLongAgo
  , try parseRemember
  , try parseTellMe
  , try parseDiffSeries
  , try parseMultiplySeries
  , try parseSeriesFor
  , try parseDiffSteps
  , try parseFindRoot
  , try parseLetVar
  , try parseHelp
  , try parseQuit
  , try parseSimplify
  , try parseSeriesForExpr
  , try parseEvalSeries
  , try parseIntegrate
  , try parseDifferentiate
  , try parseWhatIs
  , pure Unknown
  ]

parseHello :: Parser Request
parseHello = do
  -- accepting both Hello and Hi since both feel natural
  _ <- lexeme (string "Hello" <|> string "Hi")
  _ <- optional (char '!')
  _ <- optional (char '.')
  return Hello

parseWhatDayIsIt :: Parser Request
parseWhatDayIsIt = do
  keyword "What"; keyword "day"; keyword "is"; keyword "it"
  _ <- optional (char '?')
  return WhatDayIsIt

parseWhatDayIsTomorrow :: Parser Request
parseWhatDayIsTomorrow = do
  keyword "What"; keyword "day"; keyword "is"; keyword "it"
  keyword "tomorrow"
  _ <- optional (char '?')
  return WhatDayIsTomorrow

parseHowLongAgo :: Parser Request
parseHowLongAgo = do
  keyword "How"; keyword "long"; keyword "ago"; keyword "was"
  y <- lexeme L.decimal
  _ <- char '-'
  m <- lexeme L.decimal
  _ <- char '-'
  d <- lexeme L.decimal
  _ <- optional (char '?')
  return $ HowLongAgo (fromGregorian y m d)

-- left to right, no precedence from spec
-- tried doing precedence first but the spec says natural language
-- so two plus three times four = (2+3)*4 = 20 not 2+(3*4) = 14
parseExpr :: Parser Expr
parseExpr = do
  first <- parseTerm
  rest  <- many parseOp
  return $ foldl (\acc (op, e) -> op acc e) first rest
  where
    parseOp = do
      op <- (keyword "plus"  >> return Add)
         <|> (keyword "minus" >> return Sub)
         <|> (keyword "times" >> return Mul)
      e <- parseTerm
      return (op, e)

parseTerm :: Parser Expr
parseTerm =
  (keyword "that" >> return That)
  <|> (Lit <$> parseLonghand)

parseWhatIs :: Parser Request
parseWhatIs = do
  keyword "What"; keyword "is"
  e <- parseExpr
  _ <- optional (char '?')
  return $ WhatIs e

parseRemember :: Parser Request
parseRemember = do
  keyword "Remember"; keyword "that"
  name  <- manyTill anySingle (try (string " is "))
  thing <- manyTill anySingle
             (void (char '.') <|> void (char '?') <|> eof)
  return $ Remember (trim name) (trim thing)

parseTellMe :: Parser Request
parseTellMe = do
  keyword "Tell"; keyword "me"; keyword "about"
  name <- manyTill anySingle
            (void (char '?') <|> void (char '.') <|> eof)
  return $ TellMe (trim name)

parseSimplify :: Parser Request
parseSimplify = do
  _ <- try (keyword "Simplify") <|> keyword "simplify"
  e <- parseSymExpr
  _ <- optional (char '?')
  return $ Simplify e

parseDifferentiate :: Parser Request
parseDifferentiate = do
  _ <- try (keyword "Differentiate") <|> try (keyword "differentiate")
        <|> keyword "diff"
  e   <- parseSymExpr
  var <- parseVarSpec
  _   <- optional (char '?')
  return $ Differentiate e var

parseDiffSteps :: Parser Request
parseDiffSteps = do
  _ <- try (keyword "Differentiate") <|> keyword "differentiate"
  keyword "step"; keyword "by"; keyword "step"
  e   <- parseSymExpr
  var <- parseVarSpec
  _   <- optional (char '?')
  return $ DiffSteps e var

parseFindRoot :: Parser Request
parseFindRoot = do
  _ <- try (keyword "Find") <|> keyword "find"
  keyword "root"; keyword "of"
  e    <- parseSymExpr
  keyword "near"
  neg  <- optional (char '-')
  _    <- space
  num  <- lexeme L.decimal
  mfrac <- optional (char '.' >> some digitChar)
  var  <- parseVarSpec
  _    <- optional (char '?')
  let str  = show (num :: Integer) ++ maybe "" ("." ++) mfrac
      xval = case neg of Just _ -> negate (read str); Nothing -> read str
  return $ FindRoot e var xval 8

parseIntegrate :: Parser Request
parseIntegrate = do
  _ <- try (keyword "Integrate") <|> keyword "integrate"
  e   <- parseSymExpr
  var <- parseVarSpec
  _   <- optional (char '?')
  return $ Integrate e var

-- this kept breaking when I wrote "wrt" without the space check and wrtx was accepted 
parseVarSpec :: Parser String
parseVarSpec = do
  _ <- space
  _ <- try (string "with respect to") <|> string "wrt"
  _ <- space
  v <- some letterChar
  _ <- space
  if v `elem` ["sin","cos","exp","ln"]
    then fail "reserved word cannot be variable"
    else return v

parseSeriesFor :: Parser Request
parseSeriesFor = do
  keyword "What"; keyword "is"; keyword "the"
  keyword "power"; keyword "series"; keyword "for"
  name <- lexeme (some letterChar)
  _ <- optional (char '?')
  return $ SeriesFor name

parseDiffSeries :: Parser Request
parseDiffSeries = do
  _ <- try (keyword "Differentiate") <|> keyword "differentiate"
  keyword "the"; keyword "series"; keyword "for"
  name <- lexeme (some letterChar)
  _ <- optional (char '?')
  return $ DiffSeries name

parseMultiplySeries :: Parser Request
parseMultiplySeries = do
  _ <- try (keyword "Multiply") <|> keyword "multiply"
  keyword "the"; keyword "series"; keyword "for"
  n1 <- lexeme (some letterChar)
  keyword "and"
  n2 <- lexeme (some letterChar)
  _ <- optional (char '?')
  return $ MultiplySeries n1 n2

parseSeriesForExpr :: Parser Request
parseSeriesForExpr = do
  _ <- try (keyword "Series") <|> keyword "series"
  keyword "for"
  e <- parseSymExpr
  _ <- optional (char '?')
  return $ SeriesForExpr e

-- unsure if nterms should be Int or Integer here
-- went with decimal and fromInteger
parseEvalSeries :: Parser Request
parseEvalSeries = do
  _ <- try (keyword "Evaluate") <|> keyword "evaluate"
  e   <- parseSymExpr
  keyword "at"
  neg <- optional (char '-')
  _   <- space
  xn  <- lexeme L.decimal
  keyword "using"
  nt  <- lexeme L.decimal
  _   <- optional (keyword "terms")
  _   <- optional (char '?')
  let xval = case neg of
               Just _  -> negate (fromInteger xn)
               Nothing -> fromInteger xn
  return $ EvalSeries e xval (fromInteger nt)

parseLetVar :: Parser Request
parseLetVar = do
  _ <- try (keyword "Let") <|> keyword "let"
  var <- lexeme (some letterChar)
  void (lexeme (char '=')) <|> keyword "be"
  e   <- parseSymExpr
  _   <- optional (char '.')
  return $ LetVar var e

parseHelp :: Parser Request
parseHelp = do
  _ <- try (keyword "Help") <|> keyword "help"
  return HelpCmd

parseQuit :: Parser Request
parseQuit = do
  _ <- keyword "Quit" <|> keyword "quit"
    <|> keyword "Exit" <|> keyword "exit"
    <|> keyword "bye" <|> keyword "Bye"
  return Quit

-- symbolic expression parser below
-- precedence is parseSymAdd which calls parseSymMul which calls parseImplicitChain
-- this then calls parseSymPow which finally calls parseSymBase.
-- lower down = higher precedence. left recursion avoided with many+foldl.

parseSymExpr :: Parser SymExpr
parseSymExpr = parseSymAdd

parseSymAdd :: Parser SymExpr
parseSymAdd = do
  first <- parseSymMul
  rest  <- many $ try $ do
    _ <- space
    op <- (char '+' >> return SAdd)
       <|> (char '-' >> return (\a b -> SAdd a (SNeg b)))
    _ <- space
    e <- parseSymMul
    return (op, e)
    -- foldl to avoid left recursion (megaparsec can't handle)
  return $ foldl (\acc (op, e) -> op acc e) first rest

parseSymMul :: Parser SymExpr
parseSymMul = do
  first <- parseImplicitChain
  rest  <- many $ try $ do
    _ <- space
    _ <- char '*'
    _ <- space
    parseImplicitChain
  return $ foldl SMul first rest

parseImplicitChain :: Parser SymExpr
parseImplicitChain = do
  first <- parseSymPow
  rest  <- many $ try $ do
    _ <- lookAhead (satisfy isBaseStart)
    parseSymPow
  return $ foldl SMul first rest
  where
    -- only letters and open parens can start a new implicit factor
    -- digits go through parseImplicitMul instead
    isBaseStart c = c `elem` ['a'..'z']
                 || c `elem` ['A'..'Z']
                 || c == '('

parseSymPow :: Parser SymExpr
parseSymPow = do
  base <- parseSymBase
  mpow <- optional $ try $ char '^' >> L.decimal
  return $ case mpow of
    Nothing -> base
    Just n  -> SPow base (fromInteger n)

-- bottom of the expression parser 
-- one number, variable, function call, or parenthesised expression
parseSymBase :: Parser SymExpr
parseSymBase = choice
  [ try parseNeg
  , try parseParens
  , try parseSymFunc
  , try parseImplicitMul
  , try parseSymConst
  , parseSymVar
  ]

parseNeg :: Parser SymExpr
parseNeg = char '-' >> space >> (SNeg <$> parseSymBase)

parseParens :: Parser SymExpr
parseParens = do
  _ <- char '('
  _ <- space
  e <- parseSymExpr
  _ <- space
  _ <- char ')'
  return e

parseSymFunc :: Parser SymExpr
parseSymFunc = do
  name <- try (string "sin") <|> try (string "cos")
       <|> try (string "exp") <|> try (string "ln")
  _ <- char '('
  e <- parseSymExpr
  _ <- char ')'
  return $ case name of
    "sin" -> SSin e
    "cos" -> SCos e
    "exp" -> SExp e
    _     -> SLog e

-- handles 2x, 3sin(x) etc
-- lookAhead ensures a letter or paren follows
-- otherwise a number would get stuck here instead of parseSymConst
parseImplicitMul :: Parser SymExpr
parseImplicitMul = do
  c    <- L.decimal :: Parser Integer
  _    <- lookAhead (satisfy (\ch -> ch `elem` ['a'..'z']
                                  || ch `elem` ['A'..'Z']
                                  || ch == '('))
  SMul (SConst (fromInteger c)) <$> parseVarOrFuncWithPow

-- rhs of implicit multiplication: a variable, function or bracketed expression
-- might be raised to a power
parseVarOrFuncWithPow :: Parser SymExpr
parseVarOrFuncWithPow = do
  base <- try parseSymFunc <|> try parseParens <|> parseSymVar
  mpow <- optional $ try $ char '^' >> (L.decimal :: Parser Integer)
  return $ case mpow of
    Nothing -> base
    Just p  -> SPow base (fromInteger p)

parseSymConst :: Parser SymExpr
parseSymConst = do
  num <- try (L.float :: Parser Double)
      <|> (fromInteger <$> (L.decimal :: Parser Integer))
  _   <- space
  return $ SConst (toRational num)

parseSymVar :: Parser SymExpr
parseSymVar = do
  v <- (:) <$> letterChar <*> many alphaNumChar
  _ <- space
  if v `elem` ["sin","cos","exp","ln","with","respect","to","wrt",
                "at","using","terms","step","by","near","root"]
    then fail "reserved word"
    else return (SVar v)

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
