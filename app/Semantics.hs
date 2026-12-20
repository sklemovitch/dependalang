{-# LANGUAGE LambdaCase #-}

module Semantics where
import Data.Bifunctor (bimap, first)
import Data.Text (Text, pack, unpack)
import Control.Applicative
import Data.List hiding (singleton)
import Data.Maybe
import Data.Function
import Data.Tree

data Sort = Star | Square deriving (Eq, Show)
type Variable = Text
data Expression = Var Variable
  | Abst Variable Expression Expression
  | Appl Expression Expression
  | Forall Variable Expression Expression
  | Srt Sort
  | Primitive deriving (Eq)
data Binder = Binder Variable Expression Expression
data Statement = HasType Expression Expression deriving (Eq)
type Context = [Statement]
-- The current assumption and a series of subtrees or derivations
data StatementReason = ReasonVar | ReasonAppl | ReasonAbst | ReasonForall | ReasonSort deriving (Show)
data AnnotatedStatement = AnntStmt Statement StatementReason
type DerivationRecord = [Either StatementTree AnnotatedStatement]
data StatementTree = StmtTree Statement DerivationRecord
type Telescope = (Context, Environment)
type Judgement = (Telescope, Statement)
data Definition = Def Variable Statement deriving (Eq, Show)
type Environment = [Definition]

-- TODO: Format as implication when a pi binder isn't used within its scope
-- TODO: Add smarter Appl printing when multiple terms are applied in a chain 
instance Show Expression where
  show x = let
        shouldParen :: Expression -> Bool
        shouldParen (Var _) = False
        shouldParen (Srt _) = False
        shouldParen _ = True in
    case x of
    Var v -> unpack v
    Abst v t b
      | shouldParen t -> "\\" <> unpack v <> ":(" <> show t <> ")." <> show b
      | otherwise -> "\\" <> unpack v <> ":" <> show t <> "." <> show b
    Appl a@(Appl _ _) b
      | shouldParen b -> show a <> " (" <> show b <> ")"
      | otherwise -> show a <> " " <> show b
    Appl a b
      | on (&&) shouldParen a b -> "(" <> show a <> ") (" <> show b <> ")"
      | shouldParen a -> "(" <> show a <> ") " <> show b
      | shouldParen b -> show a <> " (" <> show b <> ")"
      | otherwise -> show a <> " " <> show b
    Forall v t b
      | shouldParen t -> "∀" <> unpack v <> ":(" <> show t <> ")." <> show b
      | otherwise -> "∀" <> unpack v <> ":" <> show t <> "." <> show b
    Srt Star -> "Type"
    Srt Square -> "Kind"
    Primitive -> "Prim"
      where

instance Show Statement where
  show (x `HasType` t) = show x ++ " :: " ++ show t

instance Show AnnotatedStatement where
  show (AnntStmt stmt reason) = show stmt ++ " (" ++ show reason ++ ")"

isFilterableReason :: StatementReason -> Bool
isFilterableReason ReasonVar = True
isFilterableReason ReasonSort = True
isFilterableReason _ = False

isFilterableStmt :: AnnotatedStatement -> Bool
isFilterableStmt (AnntStmt _ reason) = isFilterableReason reason

isEmptyStmtTree :: StatementTree -> Bool
isEmptyStmtTree (StmtTree _ []) = True
isEmptyStmtTree _ = False

filterDerivationRecord :: DerivationRecord -> DerivationRecord
filterDerivationRecord record = filter (either (not . isEmptyStmtTree) (not . isFilterableStmt)) $ map (first filterStmtTree) record
  where filterStmtTree (StmtTree stmt innerRecord) = StmtTree stmt (filterDerivationRecord innerRecord)
 
-- Bool is whether or not to filter ReasonVar and ReasonSort
toDataTree :: StatementTree -> Tree String
toDataTree (StmtTree stmt children) =
  Node ("[" ++ show stmt ++ "]") (map asLeaves children)
  where
    asLeaves :: Either StatementTree AnnotatedStatement -> Tree String
    asLeaves = either toDataTree formatStatement
    formatStatement :: AnnotatedStatement -> Tree String
    formatStatement anntStmt = Node (show anntStmt) []

printStatementTree :: StatementTree -> String
printStatementTree = drawTree . toDataTree 

printDerivationRecord :: DerivationRecord -> String
printDerivationRecord record = foldl (\str1 str2 -> str1 <> "\n" <> str2) "" $ map (either printStatementTree show) record

extractStatementVar :: Statement -> Maybe Variable
extractStatementVar (Var var `HasType` _) = Just var
extractStatementVar _ = Nothing

extractContextVar :: Statement -> Variable
extractContextVar = fromJust . extractStatementVar

extractDefVar :: Definition -> Variable
extractDefVar (Def var _) = var

searchContext :: Context -> Variable -> Maybe Statement
searchContext ctxt var = find ((== var) . extractContextVar) ctxt

defIsVar :: Variable -> Definition -> Bool
defIsVar var1 (Def var2 _) = var1 == var2

getDefStmt :: Definition -> Statement
getDefStmt (Def _ stmt) = stmt

abstBinder :: Binder -> Expression
abstBinder (Binder binder ty body) = Abst binder ty body

forallBinder :: Binder -> Expression
forallBinder (Binder binder ty body) = Forall binder ty body

searchEnvironment :: Environment -> Variable -> Maybe Statement
searchEnvironment env var = getDefStmt <$> find (defIsVar var) env

searchTelescope :: Telescope -> Variable -> Either TypingError Statement
searchTelescope (ctxt, env) var = maybe (Left (UnboundVariable var)) Right 
  (searchContext ctxt var <|> searchEnvironment env var)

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

-- Note that, in lambda and pi abstractions,
-- a binding can shadow our variable and so we don't always substitute
-- New Function
substExpression :: Variable -> Expression -> Expression -> Expression
substExpression orig sub expr = 
  let subby = substExpression orig sub in
  case expr of
    Var var
      | orig == var -> sub
      | otherwise   -> expr
    Abst binding ty body
      -- We want to alpha convert expr such that its binding
      -- doesn't occur free in the sub
      | orig == binding -> Abst binding (subby ty) body
      | orig `isFreeIn` body && binding `isFreeIn` sub -> 
          subby (abstBinder (alphaConvert (Binder binding ty body) sub))
      | otherwise -> Abst binding (subby ty) (subby body)
    Appl a b -> Appl (subby a) (subby b)
    Forall binding ty body
      | orig == binding -> Forall binding (subby ty) body
      | orig `isFreeIn` body && binding `isFreeIn` sub -> 
          subby (forallBinder (alphaConvert (Binder binding ty body) sub))
      | otherwise -> Forall binding (subby ty) (subby body)
    Srt _ -> expr
    Primitive -> expr

findJust :: Foldable t => (a -> Bool) -> t a -> a
findJust f xs = fromJust $ find f xs
-- Takes a binder and a substituting expression
-- and alpha converts the subexpressions such that the new binding
-- doesn't occur in the substituting expression or current body
alphaConvert :: Binder -> Expression -> Binder
alphaConvert (Binder binding ty body) sub  =
    let goodBinding = freshInAll mempty [sub, body] binding
        newBody = substExpression binding (Var goodBinding) body
    in Binder goodBinding ty newBody

freshInAll :: Telescope -> [Expression] -> Variable -> Variable
freshInAll tele exprs var =
  let isFresh v = not $ freeInAll tele exprs v
      intText = map ((var <>) . pack . show ) ([1..] :: [Integer])
  in findJust isFresh intText

freeInAllExprs :: [Expression] -> Variable -> Bool
freeInAllExprs expr var = all (var `isFreeIn`) expr

freeInContext :: Context -> Variable -> Bool
freeInContext ctxt = freeInAllExprs $ map (Var . extractContextVar) ctxt

freeInEnvironment :: Environment -> Variable -> Bool
freeInEnvironment env = freeInAllExprs $ map (Var . extractDefVar) env

freeInTelescope :: Telescope -> Variable -> Bool
freeInTelescope (ctxt, env) = liftA2 (&&) (freeInContext ctxt) (freeInEnvironment env)

freeInAll :: Telescope -> [Expression] -> Variable -> Bool
freeInAll tele exprs = liftA2 (&&) (freeInAllExprs exprs) (freeInTelescope tele)

isFreeIn :: Variable -> Expression -> Bool
isFreeIn var expr =
  let findy = isFreeIn var
      freeInOne = on (||) findy in
  case expr of
    Var cand -> cand == var
    Abst binding a b
      | binding == var -> findy a
      | otherwise -> freeInOne a b
    Appl a b -> freeInOne a b
    Forall binding a b
      | binding == var -> findy a
      | otherwise -> freeInOne a b
    Srt _ -> False
    Primitive -> False

whnf :: Telescope -> Expression -> Expression
whnf tele (Appl f arg) = case whnf tele f of
  Abst x _ body -> whnf tele $ substExpression x arg body
  f'            -> Appl f' arg
whnf tele@(ctxt, env) v@(Var var) = case searchContext ctxt var of
  Just _ -> v
  Nothing -> case searchEnvironment env var of
    Just (Primitive `HasType` _) -> v
    Just (x `HasType` _) -> whnf tele x
    Nothing -> v
whnf _ expr = expr

whnfStmt :: Telescope -> Statement -> Statement
whnfStmt tele (a `HasType` b) = whnf tele a `HasType` whnf tele b

normalize :: Telescope -> Expression -> Expression
normalize tele@(ctxt, env) expr = case whnf tele expr of
  Var varName -> Var varName
  Abst x ty body -> Abst x (normalize tele ty) (normalize (Var x `HasType` ty : ctxt, env) body)
  Forall x ty body -> Forall x (normalize tele ty) (normalize (Var x `HasType` ty : ctxt, env) body)
  Appl x y -> Appl (normalize tele x) (normalize tele y)
  Srt s -> Srt s
  Primitive -> Primitive

isDefEq :: Telescope -> Expression -> Expression -> Bool
isDefEq tele expr1 expr2 = case (whnf tele expr1, whnf tele expr2) of 
  (Srt s1, Srt s2) -> s1 == s2
  (Var v1, Var v2) -> v1 == v2
  (Primitive, Primitive) -> True
  (Appl f1 arg1, Appl f2 arg2) -> isDefEq tele f1 f2 && isDefEq tele arg1 arg2
  (Abst x1 t1 b1, Abst x2 t2 b2) -> equalBinders tele (Binder x1 t1 b1) (Binder x2 t2 b2)
  (Forall x1 t1 b1, Forall x2 t2 b2) -> equalBinders tele (Binder x1 t1 b1) (Binder x2 t2 b2)
  _ -> False

equalBinders :: Telescope -> Binder -> Binder -> Bool
equalBinders tele@(ctxt, env) (Binder x1 t1 b1) (Binder x2 t2 b2) = isDefEq tele t1 t2 &&
    let fresh = freshInAll tele [b1, b2] x1 -- Choose x1 binding as a base for alpha conversion
        b1' = substExpression x1 (Var fresh) b1
        b2' = substExpression x2 (Var fresh) b2
    in isDefEq (Var fresh `HasType` t1 : ctxt, env) b1' b2'

isSort :: Telescope -> Expression -> Bool
isSort tele = liftA2 (||) (isDefEq tele (Srt Star)) (isDefEq tele (Srt Square))

inhabitableCheck :: Telescope -> Expression -> Either TypingError DerivationRecord
inhabitableCheck tele term = 
  if isSort tele term then Right [] else
    do
      (record, t) <- typeInfer tele term
      if isSort tele t then Right record else Left (NotOfSort t)

data TypingError =
  -- UnboundVariable var -> var is not bound in the telescope
  UnboundVariable Variable |
  -- UnexpectedType expr expectedType actualType ->
  -- expr was supposed to have expectedType, but it was actualType
  UnexpectedType Expression Expression Expression |
  -- ExpectedFunction expr -> expected expr to be in the
  -- the form Forall _ _ _ but was expr instead
  ExpectedFunction Expression |
  -- NotOfSort expr
  -- expr was supposed to be a sort but it's not
  NotOfSort Expression |
  -- Tried to infer the type of Kind
  KindInferred |
  -- RepeatDef var
  -- Attempted to define var even though it was already defined
  RepeatDef Variable
  deriving (Show)

prettyPrintTypingError :: Variable -> TypingError -> String
prettyPrintTypingError bind (UnboundVariable var) = show var ++ " is unbound\n in definition of " ++ show bind
prettyPrintTypingError bind (UnexpectedType expr expec actual) = show expr ++ 
  "\n is supposed to have type\n"
  ++ show expec ++
  "\n but has type\n"
  ++ show actual ++ "\n in definition of " ++ show bind
prettyPrintTypingError bind (ExpectedFunction expr) =
  show expr ++ "\n is supposed to be in the form Forall _ _ _ but isn't\n in definition of "
  ++ show bind
prettyPrintTypingError bind (NotOfSort expr) = show expr
  ++ "\n is supposed to be a sort\n in definition of " ++ show bind
prettyPrintTypingError bind KindInferred = 
  "Attempted to infer the type of kind\n in definition of " ++ show bind
prettyPrintTypingError _ (RepeatDef var) = "Attempted to define " ++ show var ++ " more than once"

type InferResult = Either TypingError (DerivationRecord, Expression)

-- typeInfer should have the following properties:
-- It always returns expressions in whnf
-- It always returns expressions which are inhabitable
-- It assumes its telescope is well formed
-- it always passes in a well formed telescope
typeInfer :: Telescope -> Expression -> InferResult
typeInfer tele@(ctxt, env) expr = case expr of
  Var var -> do
    stmt@(_ `HasType` t) <- whnfStmt tele <$> searchTelescope tele var
    return ([Right (AnntStmt stmt ReasonVar)], t)
  Abst x t b -> do
    let binderStatement = Var x `HasType` t
    record1 <- inhabitableCheck tele t
    (record2, bodyType) <- typeInfer (binderStatement : ctxt, env) b
    let abstType = Forall x t bodyType
    return (record1 <>
           [Left (StmtTree binderStatement record2)] <> 
           [Right (AnntStmt (expr `HasType` abstType) ReasonAbst)], abstType)
  Forall x t b -> do
    let binderStatement = Var x `HasType` t
    record1 <- inhabitableCheck tele t
    (record2, bodyType) <- typeInfer (binderStatement : ctxt, env) b
    return (record1 <>
            [Left (StmtTree binderStatement record2)] <>
            [Right (AnntStmt (expr `HasType` bodyType) ReasonForall)], bodyType)
  Appl expr1 expr2 -> do
    (record1, t1) <- typeInfer tele expr1
    (record2, t2) <- typeInfer tele expr2
    case t1 of
      Forall _ t2' _ -> if isDefEq tele t2 t2'
        then Right () else Left (UnexpectedType expr2 t2' t2)
      _ -> Left (ExpectedFunction t1)
    case t1 of
      Forall x _ t3 -> let endType = substExpression x expr2 t3 in Right (record1 <> record2 <>
        [Right (AnntStmt (expr `HasType` whnf tele endType) ReasonAppl)], whnf tele endType)
      _ -> undefined
  Srt Star -> Right ([Right (AnntStmt (expr `HasType` Srt Square) ReasonSort)], Srt Square)
  Srt Square -> Left KindInferred
  Primitive -> undefined

