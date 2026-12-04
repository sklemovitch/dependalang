{-# LANGUAGE OverloadedStrings #-}
module Main where
import Parser
import Semantics
import Text.Megaparsec
import Data.Text (pack)
import Control.Monad
import Data.Bifunctor
import Data.Tree
--TODO: Add a cli interface to select files to parse and how to format the end result
--TODO: Add implication into the syntax (just forall with _ binding) for easier reading

toDataTree :: StatementTree -> Tree String
toDataTree (StmtTree stmt children) =
  Node ("[" ++ show stmt ++ "]") (map asLeaves children)
  where
    asLeaves :: Either StatementTree AnnotatedStatement -> Tree String
    asLeaves = either toDataTree formatStatement
    formatStatement :: AnnotatedStatement -> Tree String
    formatStatement anntStmt = Node (show anntStmt) []

-- Pretty-print to stdout
-- TODO: Add a filter to remove (ReasonVar) and (ReasonSort elements
prettyPrintStmtTree :: StatementTree -> String
prettyPrintStmtTree = drawTree . toDataTree

prettyPrintDerivationRecord :: DerivationRecord -> String
prettyPrintDerivationRecord record = foldl (\str1 str2 -> str1 <> "\n" <> str2) "" $ map (either prettyPrintStmtTree show) record

-- TODO: Add errors for duplicate definition names
-- TODO: Add alternative to derivation records for primitive definitions
-- TODO: Add proper formatting for printing binding something to a name
-- TODO: Format as implication when a pi binder isn't used within its scope
dirInterpret :: Telescope -> Directive -> Either TypeError (Telescope, DerivationRecord)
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
      
inferFold :: [Directive] -> Either TypeError DerivationRecord
inferFold dirs = snd <$> foldM
  (\(tele, record) dir -> second (record <>) <$> dirInterpret tele dir) 
  (mempty, mempty) dirs

main :: IO ()
main = do
  file <- readFile "docs/addition-commut.dpl"  
  let expr = parse pProgram "Expression" (pack file)
  case expr of
    Left err -> putStrLn $ errorBundlePretty err
    Right result -> let statements = inferFold result in
      case statements of
        Left err -> print err
        Right derivation -> putStrLn $ prettyPrintDerivationRecord derivation
