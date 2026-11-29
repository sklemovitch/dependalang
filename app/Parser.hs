{-# LANGUAGE LambdaCase #-}
module Parser where

import Text.Megaparsec
import Text.Megaparsec.Char
import Data.Text hiding (isAscii)
import Data.Void
import Data.Maybe
import Semantics
import Data.Char (isAlpha, isAscii)

type Parser = Parsec Void Text
type LanguageTree = [Directive]
data Directive = Define Text Expression Expression | Assume Text Expression
type Symbol = Text
newtype LangList = LangList [Either Symbol LangList] deriving (Show)

pOpenBracket :: Parser Char
pOpenBracket = choice . Prelude.map single $ ['(', '{', '[']

openToClosedBracket :: Char -> Maybe Char
openToClosedBracket = \case
  '(' -> Just ')'
  '{' -> Just '}'
  '[' -> Just ']'
  _ -> Nothing

pSymbol :: Parser Text
pSymbol = takeWhile1P Nothing (liftA2 (&&) isAlpha isAscii) <* space

pList :: Parser LangList
pList = do
  bracket <- between space space pOpenBracket
  out <- many (fmap Right (try pList) <|> fmap Left pSymbol)
  _ <- between space space (single (fromJust $ openToClosedBracket bracket))
  return (LangList out)
