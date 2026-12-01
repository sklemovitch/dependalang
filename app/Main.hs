{-# LANGUAGE OverloadedStrings #-}
module Main where
import Parser
import Text.Megaparsec
import Data.Text

main :: IO ()
main = do
  file <- readFile "docs/addition-commut.dpl"
  case parse pProgram "Expression" (pack file) of
    Left err -> putStrLn $ errorBundlePretty err
    Right result -> mapM_ print result
