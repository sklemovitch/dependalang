{-# LANGUAGE OverloadedStrings #-}
module Main where
import Parser
import Text.Megaparsec

main :: IO ()
main = parseTest pList "(Hi (My name is) Markiplier)"
