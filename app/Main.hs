{-# LANGUAGE LambdaCase #-}
module Main where
import Data.List

data Sort = Star | Square deriving (Eq)
type Variable = String
data Expression = Var Variable | Abst Variable Expression Expression | Pi Variable Expression Expression | Srt Sort deriving (Eq) 
data Statement = HasType Expression Expression deriving (Eq)
type Context = [Statement]
newtype StatementTree = StmtTree (Context, Environment, [Either StatementTree Statement])
type Telescope = (Context, Environment) 
type Judgement = (Telescope, Statement)
data Definition = Def Variable Statement deriving (Eq)
type Environment = [Definition]

sortRule :: Judgement
sortRule = (mempty, Srt Star `HasType` Srt Square)

variableIsInContext :: Context -> Variable -> Bool
variableIsInContext ctxt var = any (\case {
    Var name `HasType` _ -> name == var;
    _ -> False
  }) ctxt

varRule :: Judgement -> Variable -> Maybe Judgement
varRule ((ctxt, env), x `HasType` Srt _) varName
  | not (variableIsInContext ctxt varName) = Just ((stmt : ctxt, env), stmt)
  | otherwise                              = Nothing
  where stmt = Var varName `HasType` x
varRule _ _ = Nothing

weakRule :: Judgement -> Judgement -> Variable -> Maybe Judgement
weakRule (tele1@(ctxt1, env1), x `HasType` Srt _) (tele2, stmt) varName
  | tele1 == tele2 && 
    not (variableIsInContext ctxt1 varName) 
    = Just ((Var varName `HasType` x : ctxt1, env1), stmt)
  | otherwise = Nothing
weakRule _ _ _ = Nothing

main :: IO ()
main = putStrLn "Hello, Haskell!"
