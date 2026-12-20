{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE MultiWayIf #-}
module Parser where

import Text.Megaparsec
import Text.Megaparsec.Char
import Data.Text (Text, singleton)
import Data.Void
import Data.Maybe
import Control.Monad
import Semantics
import Data.Char (isAlphaNum, isAscii)

type Parser = Parsec Void Text
type LanguageTree = [Directive]
data SyntaxFeature = SyntaxDefine | SyntaxAssume
data Directive = Define Text Expression Expression
  | Assume Text Expression deriving (Show)
type Symbol = Text

-- TODO: Add implication into the syntax (just forall with _ binding) for easier reading

pOpenBracket :: Parser Char
pOpenBracket = try (choice . Prelude.map single $ ['(', '{', '[']) <* space

openToClosedBracket :: Char -> Maybe Char
openToClosedBracket = \case
  '(' -> Just ')'
  '{' -> Just '}'
  '[' -> Just ']'
  _ -> Nothing

isKeyword :: Text -> Bool
isKeyword = flip elem ["define", "assume", "lambda", "forall", "->", "Type", "Kind", "_"]

isTypeConstructor :: Text -> Bool
isTypeConstructor = flip elem ["lambda", "forall"]

isSortP :: Text -> Bool
isSortP = flip elem ["Type", "Kind"]

pSymbol :: Parser Text
pSymbol = try (chunk "_" <|> 
  takeWhile1P Nothing 
    (\x -> all ($ x) [liftA2 (||) isAlphaNum (== '-'), isAscii]))
  <* space <?> "symbol"

satisfyWith :: String -> (a -> Bool) -> Parser a -> Parser a
satisfyWith expected predicate p = try $ p >>= \x -> x <$ guard (predicate x) <?> expected

pIdentifier :: Parser Text
pIdentifier = satisfyWith "identifier" 
  (liftA2 (||) (not . isKeyword) ("_" ==)) pSymbol

pNonemptyIdentifier :: Parser Text
pNonemptyIdentifier = satisfyWith "identifier" (not . isKeyword) pSymbol

betweenSpace :: Parser a -> Parser a
betweenSpace = between space space

pFromBracket :: Char -> Parser Text
pFromBracket bracket = (singleton <$> single (fromJust $ openToClosedBracket bracket)) <* space

pSyntaxFeature :: Parser SyntaxFeature
pSyntaxFeature = try $ choice [
  SyntaxAssume <$ chunk "assume",
  SyntaxDefine <$ chunk "define"] <* space

pBinder :: Parser (Text, Expression, Expression)
pBinder = (,,) <$> pIdentifier <*> pExpr <*> pExpr

uncurry3 :: (a -> b -> c -> d) -> (a, b, c) -> d
uncurry3 f (x, y, z) = f x y z

pLambda :: Parser Expression
pLambda = uncurry3 Abst <$> pBinder

pForall :: Parser Expression
pForall = uncurry3 Forall <$> pBinder

applExprs :: [Expression] -> Expression
applExprs = foldl1 Appl

asSort :: Text -> Maybe Expression
asSort "Type" = Just $ Srt Star
asSort "Kind" = Just $ Srt Square
asSort _      = Nothing

pSort :: Parser Expression
pSort = choice [
    Srt Star <$ chunk "Type",
    Srt Square <$ chunk "Kind"
  ] <* space

pExpr :: Parser Expression
pExpr = (Var <$> pNonemptyIdentifier) <|>
        pSort <|> try (do
  bracket <- pOpenBracket
  sym <- chunk "lambda " <* space <|> chunk "forall " <* space
  expr <- if  | sym == "lambda " -> pLambda
              | sym == "forall " -> pForall
              | otherwise -> undefined
  _ <- pFromBracket bracket
  return expr) <|> (do
    bracket <- pOpenBracket
    exprs <- some pExpr
    _ <- pFromBracket bracket
    return (applExprs exprs)) <?> "expression"

pDefine :: Parser Directive
pDefine = Define <$> pIdentifier <*> pExpr <*> pExpr

pAssume :: Parser Directive
pAssume = Assume <$> pIdentifier <*> pExpr

pDirective :: Parser Directive
pDirective = do
  bracket <- pOpenBracket
  feature <- pSyntaxFeature
  directive <- case feature of
    SyntaxDefine -> pDefine
    SyntaxAssume -> pAssume
  _ <- pFromBracket bracket
  return directive

pProgram :: Parser [Directive]
pProgram = many (betweenSpace pDirective)
