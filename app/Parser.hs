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
import Data.Char (isAlpha, isAscii)

type Parser = Parsec Void Text
type LanguageTree = [Directive]
data SyntaxFeature = SyntaxDefine | SyntaxAssume
data Binder = BinderLambda | BinderForall
data Directive = Define Text Expression Expression
  | Assume Text Expression deriving (Show)
type Symbol = Text
newtype LangList = LangList [Either Symbol LangList] deriving (Show)

-- TODO: Make code more maintainable by congregating areas where stuff needs to be changed at once
-- So gather up all the SyntaxFeature, Binders, Directives etc.
-- TODO: Cleanup unused code

pOpenBracket :: Parser Char
pOpenBracket = try (choice . Prelude.map single $ ['(', '{', '[']) <* space

openToClosedBracket :: Char -> Maybe Char
openToClosedBracket = \case
  '(' -> Just ')'
  '{' -> Just '}'
  '[' -> Just ']'
  _ -> Nothing

isKeyword :: Text -> Bool
isKeyword = flip elem ["define", "assume", "lambda", "forall", "Type", "Kind", "_"]

isTypeConstructor :: Text -> Bool
isTypeConstructor = flip elem ["lambda", "forall"]

isSortP :: Text -> Bool
isSortP = flip elem ["Type", "Kind"]

-- TODO: Allow a-z, A-Z, '-' and 0-9 in the syntax
pSymbol :: Parser Text
pSymbol = try (chunk "_" <|> 
  takeWhile1P Nothing 
    (\x -> all ($ x) [isAlpha, isAscii]))
  <* space <?> "symbol"

satisfyWith :: String -> (a -> Bool) -> Parser a -> Parser a
satisfyWith expected predicate p = try $ p >>= \x -> x <$ guard (predicate x) <?> expected

-- TODO: Currently with these satisfyWith parsers,
-- when trying to compose them with Alternative it has to reparse the symbol
-- when it doesn't match, causing the parser to do double work.
-- We still want to be able to have nicely composable errors while only parsing the symbol once.
-- Figure out a way to do this better.

pKeyword :: Parser Text
pKeyword = satisfyWith "keyword" isKeyword pSymbol

pIdentifier :: Parser Text
pIdentifier = satisfyWith "identifier" 
  (liftA2 (||) (not . isKeyword) ("_" ==)) pSymbol

pNonemptyIdentifier :: Parser Text
pNonemptyIdentifier = satisfyWith "identifier" (not . isKeyword) pSymbol

pTypeConstructor :: Parser Text
pTypeConstructor = satisfyWith "type constructor" isTypeConstructor pSymbol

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

pExprList :: Parser [Expression]
pExprList = many pExpr

applExprs :: Expression -> [Expression] -> Expression
applExprs = foldl Appl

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
        pSort <|> do
  bracket <- pOpenBracket
  sym <- pSymbol
  expr <- if  | sym == "lambda" -> pLambda
              | sym == "forall" -> pForall
              | isSortP sym      -> pure $ fromJust $ asSort sym
              | isKeyword sym   -> fail "unexpected keyword: expected lambda, forall or identifier"
              | otherwise       -> applExprs (Var sym) <$> pExprList
  _ <- pFromBracket bracket
  return expr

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

asExpr :: LangList -> Expression
asExpr _ = Srt Star

