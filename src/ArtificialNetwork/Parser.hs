module ArtificialNetwork.Parser
  ( parseNetwork
  , lineP
  ) where

import           Data.Char                  (isSpace)
import           Data.Void                  (Void)
import           Text.Megaparsec
import           Text.Megaparsec.Char       (char)
import qualified Text.Megaparsec.Char.Lexer as L

import           ArtificialNetwork.Types

type Parser = Parsec Void String

-- | Parse a complete network definition.
--
--   Each non-blank line is parsed in isolation against the @<line>@ rule from
--   the grammar.  Blank lines and trailing newlines are tolerated.
parseNetwork :: String -> Either String Network
parseNetwork input = traverse parseOne numbered
  where
    numbered =
      [ (n, l)
      | (n, l) <- zip [1 :: Int ..] (lines input)
      , not (all isSpace l)
      ]

    parseOne (n, txt) =
      case parse (lineP <* eof) ("line " ++ show n) txt of
        Left  err -> Left (errorBundlePretty err)
        Right ins -> Right ins

--------------------------------------------------------------------------------
-- Lexing
--------------------------------------------------------------------------------

-- | Horizontal whitespace only; newlines are handled by 'parseNetwork'.
--   @\\r@ is included so that CRLF line endings (e.g. on Windows) leave no
--   stray carriage return for 'lineP' to choke on.
sc :: Parser ()
sc = L.space (skipSome (oneOf (" \t\r" :: String))) empty empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: String -> Parser String
symbol = L.symbol sc

integerP :: Parser Int
integerP = lexeme L.decimal

-- | @"I" <integer>@.  No whitespace is permitted between the @I@ and the digits.
insurerIdP :: Parser InsurerId
insurerIdP = lexeme (char 'I' *> L.decimal)

-- | @<integer> "%"@.  No whitespace is permitted between the digits and @%@.
percentP :: Parser Percent
percentP = lexeme (L.decimal <* char '%')

--------------------------------------------------------------------------------
-- Grammar
--------------------------------------------------------------------------------

conditionP :: Parser Condition
conditionP = choice
  [ LessThan    <$> (symbol "<" *> integerP)
  , GreaterThan <$> (symbol ">" *> integerP)
  , EqualsTo    <$> (symbol "=" *> integerP)
  , DependsOn   <$> insurerIdP
  ]

conditionsP :: Parser [Condition]
conditionsP = conditionP `sepBy1` symbol "and"

optionalConditionsP :: Parser [Condition]
optionalConditionsP = option [] (symbol "if" *> conditionsP)

-- | Parse a single @<line>@ of the grammar.  Does not consume newlines.
lineP :: Parser Insurer
lineP = do
  sc
  i  <- insurerIdP
  _  <- symbol ":"
  p  <- percentP
  cs <- optionalConditionsP
  pure (Insurer i p cs)
