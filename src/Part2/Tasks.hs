module Part2.Tasks where

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term
  = IntConstant {intValue :: Int} -- числовая константа
  | Variable {varName :: String} -- переменная
  | BinaryTerm {op :: BinaryOp, lhv :: Term, rhv :: Term} -- бинарная операция
  deriving (Show, Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
infixl 6 |+|

(|+|) :: Term -> Term -> Term
(|+|) = BinaryTerm Plus

infixl 6 |-|

(|-|) :: Term -> Term -> Term
(|-|) = BinaryTerm Minus

infixl 7 |*|

(|*|) :: Term -> Term -> Term
(|*|) = BinaryTerm Times

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar _ _ (IntConstant i) = IntConstant i
replaceVar varName replacement (Variable v) =
   if v == varName then replacement else Variable v
replaceVar varName replacement (BinaryTerm op l r) =
   let repl = replaceVar varName replacement in BinaryTerm op (repl l) (repl r)

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate t = maybe t IntConstant (tryEval t)
   where
      tryEval :: Term -> Maybe Int
      tryEval (IntConstant i) = Just i
      tryEval (Variable _) = Nothing
      tryEval (BinaryTerm operator lhv rhv) = let
         operation = case operator of
               Plus -> (+)
               Minus -> (-)
               Times -> (*)
         in operation <$> tryEval lhv <*> tryEval rhv
