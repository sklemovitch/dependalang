{-# LANGUAGE LambdaCase #-}
module Main where
import Data.Bifunctor (bimap)

data Sort = Star | Square deriving (Eq)
type Variable = String
-- TODO: Add expression Eq instance where expressions are equivalent up to beta equivalence
-- and replace the "deriving (Eq)"
data Expression = Var Variable
  | Abst Variable Expression Expression
  | Appl Expression Expression
  | Pi Variable Expression Expression
  | Srt Sort deriving (Eq)
data Statement = HasType Expression Expression deriving (Eq)
type Context = [Statement]
newtype StatementTree = StmtTree (Context, Environment, [Either StatementTree Statement])
type Telescope = (Context, Environment)
type Judgement = (Telescope, Statement)
data Definition = Def Variable Statement deriving (Eq)
type Environment = [Definition]

sortRule :: Judgement
sortRule = (mempty, Srt Star `HasType` Srt Square)

isVariableInContext :: Variable -> Context -> Bool
isVariableInContext var = any (\case {
    Var name `HasType` _ -> name == var;
    _ -> False
  })

isVariableInEnvironment :: Variable -> Environment -> Bool
isVariableInEnvironment var = any (\case {
    Def name _ -> name == var;
  })

isVariableInTelescope :: Variable -> Telescope -> Bool
isVariableInTelescope var = uncurry (||) .
  bimap (isVariableInContext var) (isVariableInEnvironment var)

varRule :: Judgement -> Variable -> Maybe Judgement
varRule (tele@(ctxt, env), x `HasType` Srt _) varName
  | not (isVariableInTelescope varName tele) = Just ((stmt : ctxt, env), stmt)
  | otherwise = Nothing
  where stmt = Var varName `HasType` x
varRule _ _ = Nothing

weakRule :: Judgement -> Judgement -> Variable -> Maybe Judgement
weakRule (tele1@(ctxt, env), a `HasType` Srt _) (tele2, stmt) varName
  | tele1 == tele2 &&
    not (isVariableInTelescope varName tele1)
    = Just ((Var varName `HasType` a : ctxt, env), stmt)
  | otherwise = Nothing
weakRule _ _ _ = Nothing

formRule :: Judgement -> Judgement -> Maybe Judgement
formRule
  (tele, a1 `HasType` Srt _)
  ((Var x `HasType` a2 : ctxt2, env2), b `HasType` s@(Srt _))
  | a1 == a2 &&
    tele == (ctxt2, env2) = Just (tele, Pi x a1 b `HasType` s)
  | otherwise = Nothing
formRule _ _ = Nothing

-- Note that, in lambda and pi abstractions,
-- a binding can shadow our variable and so we don't always substitute
substExpression :: Variable -> Expression -> Expression -> Expression
substExpression orig sub expr = 
  case expr of
    Var var
      | orig == var -> sub
      | otherwise   -> expr
    Abst binding a b
      | binding == orig -> expr
      | otherwise       -> Abst binding (subby a) (subby b)
    Appl a b -> Appl (subby a) (subby b)
    Pi binding a b
      | binding == orig -> expr
      | otherwise       -> Pi binding (subby a) (subby b)
    Srt _ -> expr
  where
    subby = substExpression orig sub

applRule :: Judgement -> Judgement -> Maybe Judgement
applRule (tele1, m `HasType` Pi x a1 b)
  (tele2, n `HasType` a2)
  | a1 == a2 &&
    tele1 == tele2 = Just (tele1, Appl m n `HasType` substExpression x n b)
  | otherwise = Nothing
applRule _ _ = Nothing

main :: IO ()
main = putStrLn "Hello, Haskell!"
