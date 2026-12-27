{-# LANGUAGE LambdaCase #-}

module Part2.Tasks where

import Data.Maybe (fromMaybe)

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
          | Variable    { varName :: String }        -- переменная
          | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
             deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
(|+|) = BinaryTerm Plus
infixl 6 |+|

(|-|) :: Term -> Term -> Term
(|-|) = BinaryTerm Minus
infixl 6 |-|

(|*|) :: Term -> Term -> Term
(|*|) = BinaryTerm Times
infixl 7 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar varName replacement = \case
    expression@(IntConstant _) -> expression
    expression@(Variable x)
        | x == varName -> replacement
        | otherwise -> expression
    BinaryTerm operation left right ->
        BinaryTerm operation
            (replaceVar varName replacement left)
            (replaceVar varName replacement right)

-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate term = fromMaybe term (IntConstant <$> tryEvaluate term)

tryEvaluate :: Term -> Maybe Int
tryEvaluate = \case
    IntConstant x -> Just x
    Variable _ -> Nothing
    BinaryTerm operation left right -> do
        l <- tryEvaluate left
        r <- tryEvaluate right
        return $ case operation of
            Plus -> l + r
            Minus -> l - r
            Times -> l * r
