module Part2.Tasks where

import Util(notImplementedYet)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
          | Variable    { varName :: String }        -- переменная
          | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
             deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
infixl 6 |+|, |-|
infixl 7 |*|
(|+|) :: Term -> Term -> Term
a |+| b = BinaryTerm Plus a b
(|-|) :: Term -> Term -> Term
a |-| b = BinaryTerm Minus a b
(|*|) :: Term -> Term -> Term
a |*| b = BinaryTerm Times a b

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement expression = go expression where
    go term@(IntConstant _) = term
    go term@(Variable x)
        | x == varName = replacement
        | otherwise    = term
    go (BinaryTerm op lhs rhs) = BinaryTerm op (go lhs) (go rhs)


-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate (IntConstant x)              = IntConstant x 
evaluate (Variable x)                 = Variable x
evaluate term@(BinaryTerm op lhs rhs) = case (evaluate lhs, evaluate rhs) of
    (IntConstant a, IntConstant b) -> case op of
        Plus  -> IntConstant (a + b)
        Minus -> IntConstant (a - b)
        Times -> IntConstant (a * b)
    _ -> term
