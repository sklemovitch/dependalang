{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
module Main where
import Parser
import Semantics
import Text.Megaparsec
import Data.Text (pack, Text)
import Data.List
import Control.Monad
import Data.Bifunctor
import System.Environment (getArgs)
import System.Exit (exitFailure)

data DirectiveDerivation = DirDeriv Directive DerivationRecord
dirInterpret :: Telescope -> Directive -> Either TypingError (Telescope, DerivationRecord)
dirInterpret tele@(ctxt,env) (Assume def t) =
  let inferResult = typeInfer tele t in
    case inferResult of
      Left err -> Left err
      Right (record, _) -> Right ((ctxt, Def def (Primitive `HasType` t) : env), record)
dirInterpret tele@(ctxt,env) (Define def t b) =
  let bodyInferResult = typeInfer tele b in
      case bodyInferResult of
      Right (record, bType) -> if isDefEq tele bType t
        then Right ((ctxt, Def def (b `HasType` t) : env), record)
        else Left (UnexpectedType b t bType)
      Left err -> Left err

findDuplicate :: Eq a => [a] -> Maybe a
findDuplicate xs = fmap fst $ find snd $ zip xs (zipWith elem xs (drop 1 $ tails xs))

binderDir :: Directive -> Variable
binderDir (Define var _ _) = var
binderDir (Assume var _) = var

fork :: (a -> b) -> (a -> c) -> a -> (b,c)
fork f g a = (f a, g a)

inferFold :: [Directive] -> Either (Variable, TypingError) [DirectiveDerivation]
inferFold dirs = maybe (Right []) (Left <$> fork id RepeatDef)
  (findDuplicate (map binderDir dirs)) >> reverse . snd <$> foldM
  (\(tele, dirDerivs) dir -> (first (binderDir dir,))
    $ second (\x -> DirDeriv dir x : dirDerivs) <$> dirInterpret tele dir)
  (mempty, mempty) dirs

printDirDeriv :: DirectiveDerivation -> String
printDirDeriv (DirDeriv (Define def t b) record) = printDerivationRecord record <>
  "\n" <> show def <> " := " <> show (b `HasType` t)
printDirDeriv (DirDeriv (Assume def t) record) = printDerivationRecord record <>
  "\n" <> show def <> " :: " <> show t

printDirDerivTerm :: DirectiveDerivation -> String
printDirDerivTerm (DirDeriv (Define def t b) _) = "\n" <> show def <> " := " <> show (b `HasType` t)
printDirDerivTerm (DirDeriv (Assume def t) _) = "\n" <> show def <> " :: " <> show t

printDirDerivs :: [DirectiveDerivation] -> String
printDirDerivs dirDerivs = mconcat $ map printDirDeriv dirDerivs

filterDirDeriv :: DirectiveDerivation -> DirectiveDerivation
filterDirDeriv (DirDeriv dir record) = DirDeriv dir (filterDerivationRecord record)

data Mode = ModeFull | ModeFiltered | ModeDefinitions
data ArgResult = ArgResult FilePath Mode [Variable]

parseMode :: String -> Maybe Mode
parseMode "default" = Just ModeFiltered
parseMode "filtered" = Just ModeFiltered
parseMode "full" = Just ModeFull
parseMode "definitions" = Just ModeDefinitions
parseMode _ = Nothing

parseArgs :: [String] -> Maybe ArgResult
parseArgs (file : mode : terms) = do
  parsedMode <- parseMode mode
  return $ ArgResult file parsedMode (map pack terms)
parseArgs _ = Nothing

binderNameDirDeriv :: DirectiveDerivation -> Text
binderNameDirDeriv (DirDeriv (Define name _ _) _) = name
binderNameDirDeriv (DirDeriv (Assume name  _) _) = name

printDirDerivsOnMode :: Mode -> [DirectiveDerivation] -> String
printDirDerivsOnMode ModeFull = printDirDerivs
printDirDerivsOnMode ModeFiltered = printDirDerivs . map filterDirDeriv
printDirDerivsOnMode ModeDefinitions = mconcat . map printDirDerivTerm

printDerivationResults :: Mode -> [Variable] -> [DirectiveDerivation] -> String
printDerivationResults mode [] dirDerivs = printDirDerivsOnMode mode dirDerivs
printDerivationResults mode terms dirDerivs = printDirDerivsOnMode mode $ filter (\x -> binderNameDirDeriv x `elem` terms) dirDerivs

putDerivationResults :: Mode -> [Variable] -> [DirectiveDerivation] -> IO ()
putDerivationResults mode terms dirDerivs = putStrLn $ printDerivationResults mode terms dirDerivs

main :: IO ()
main = do
  args <- getArgs
  (ArgResult path mode terms) <-  maybe exitFailure return (parseArgs args)
  file <- readFile path
  let expr = parse pProgram "Expression" (pack file)
  case expr of
    Left err -> putStrLn $ errorBundlePretty err
    Right result -> let statements = inferFold result in
      case statements of
        Left err -> putStrLn $ (uncurry prettyPrintTypingError) err
        Right dirDerivs -> putDerivationResults mode terms dirDerivs
