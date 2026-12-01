{-# LANGUAGE LambdaCase #-}

module Semantics where
import Data.Bifunctor (bimap)
import Data.Text (Text)

data Sort = Star | Square deriving (Eq, Show)
type Variable = Text
-- TODO: Add expression Eq instance where expressions are equivalent up to beta equivalence
-- and replace the "deriving (Eq)"
data Expression = Var Variable
  | Abst Variable Expression Expression
  | Appl Expression Expression
  | Forall Variable Expression Expression
  | Srt Sort
  | Primitive deriving (Eq, Show)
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
varRule (tele@(ctxt, env), a `HasType` Srt _) var
  | not (isVariableInTelescope var tele) = Just ((stmt : ctxt, env), stmt)
  | otherwise = Nothing
  where stmt = Var var `HasType` a
varRule _ _ = Nothing

weakRule :: Judgement -> Judgement -> Variable -> Maybe Judgement
weakRule (tele1@(ctxt, env), a `HasType` Srt _) (tele2, stmt) var
  | tele1 == tele2 &&
    not (isVariableInTelescope var tele1)
    = Just ((Var var `HasType` a : ctxt, env), stmt)
  | otherwise = Nothing
weakRule _ _ _ = Nothing

formRule :: Judgement -> Judgement -> Maybe Judgement
formRule
  (tele, a1 `HasType` Srt _)
  ((Var x `HasType` a2 : ctxt2, env2), b `HasType` s@(Srt _))
  | a1 == a2 &&
    tele == (ctxt2, env2) = Just (tele, Forall x a1 b `HasType` s)
  | otherwise = Nothing
formRule _ _ = Nothing

-- Note that, in lambda and pi abstractions,
-- a binding can shadow our variable and so we don't always substitute
substExpression :: Variable -> Expression -> Expression -> Expression
substExpression orig sub expr = 
  let subby = substExpression orig sub in
  case expr of
    Var var
      | orig == var -> sub
      | otherwise   -> expr
    Abst binding a b
      | binding == orig -> expr
      | otherwise       -> Abst binding (subby a) (subby b)
    Appl a b -> Appl (subby a) (subby b)
    Forall binding a b
      | binding == orig -> expr
      | otherwise       -> Forall binding (subby a) (subby b)
    Srt _ -> expr
    Primitive -> expr

applRule :: Judgement -> Judgement -> Maybe Judgement
applRule (tele1, m `HasType` Forall x a1 b)
  (tele2, n `HasType` a2)
  | a1 == a2 &&
    tele1 == tele2 = Just (tele1, Appl m n `HasType` substExpression x n b)
  | otherwise = Nothing
applRule _ _ = Nothing

abstRule :: Judgement -> Judgement -> Maybe Judgement
abstRule ((Var var1 `HasType` a1 : ctxt1, env1), expr `HasType` b1) (tele, Forall var2 a2 b2 `HasType` Srt _)
  | var1 == var2 &&
    a1 == a2 &&
    b1 == b2 &&
    tele == (ctxt1, env1) = Just (tele, Abst var1 a1 expr `HasType` Forall var1 a1 b1)
  | otherwise = Nothing
abstRule _ _ = Nothing

convRule :: Judgement -> Judgement -> Maybe Judgement
convRule (tele1, a `HasType` b1) (tele2, b2 `HasType` Srt _)
  | b1 == b2 &&
    tele1 == tele2 = Just (tele1, a `HasType` b2)
  | otherwise = Nothing
convRule _ _ = Nothing

defRule :: Judgement -> Judgement -> Variable -> Maybe Judgement
defRule ((emptyCtxt, env1), decl) (tele@(ctxt, env2), stmt) var
  | env1 == env2 &&
    emptyCtxt == mempty &&
    not (isVariableInTelescope var tele) = Just ((ctxt, Def var decl : env1), stmt)
  | otherwise = Nothing

primRule :: Judgement -> Judgement -> Variable -> Maybe Judgement
primRule ((emptyCtxt, env1), a `HasType` Srt _) (tele@(ctxt, env2), stmt) var
  | env1 == env2 &&
    emptyCtxt == mempty &&
    not (isVariableInTelescope var tele) = Just ((ctxt, Def var (Primitive `HasType` a) : env1), stmt)
  | otherwise = Nothing
primRule _ _ _ = Nothing

isDefInEnvironment :: Definition -> Environment -> Bool
isDefInEnvironment = elem

instRule :: Judgement -> Definition -> Maybe Judgement
instRule (tele@(_, env), Srt Star `HasType` Srt Square) def@(Def decl (_ `HasType` a))
  | isDefInEnvironment def env = Just (tele, Var decl `HasType` a)
  | otherwise = Nothing
instRule _ _ = Nothing

