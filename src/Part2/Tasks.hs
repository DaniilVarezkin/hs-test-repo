module Part2.Tasks where

data BinaryOp = Plus | Minus | Times deriving (Show, Eq)

data Term = IntConstant { intValue :: Int }          -- числовая константа
          | Variable    { varName :: String }        -- переменная
          | BinaryTerm  { op :: BinaryOp, lhv :: Term, rhv :: Term } -- бинарная операция
             deriving(Show,Eq)

-- Для бинарных операций необходима не только реализация, но и адекватные
-- ассоциативность и приоритет
(|+|) :: Term -> Term -> Term
(|+|) a b = BinaryTerm Plus a b
infixl 6 |+|

(|-|) :: Term -> Term -> Term
(|-|) a b = BinaryTerm Minus a b
infixl 6 |-|

(|*|) :: Term -> Term -> Term
(|*|) a b = BinaryTerm Times a b
infixl 7 |*|

-- Заменить переменную `varName` на `replacement`
-- во всём выражении `expression`
replaceVar :: String -> Term -> Term -> Term
replaceVar _ _ expression@(IntConstant _) = expression
replaceVar varName replacement (BinaryTerm op lhv rhv) 
   = BinaryTerm op (replaceVar varName replacement lhv) (replaceVar varName replacement rhv)
replaceVar varName replacement expression@(Variable name) 
   | varName == name = replacement
   | otherwise       = expression


-- Посчитать значение выражения `Term`
-- если оно состоит только из констант
evaluate :: Term -> Term
evaluate expression@(IntConstant _) = expression
evaluate expression@(Variable _) = expression
evaluate (BinaryTerm op lhv rhv) = evalBinary evaluatedLeft evaluatedRight
   where 
      getOp :: Num a => BinaryOp -> (a -> a -> a)
      getOp Plus  = (+)
      getOp Minus = (-)
      getOp Times = (*)

      evaluatedLeft = evaluate lhv
      evaluatedRight = evaluate rhv

      evalBinary :: Term -> Term -> Term
      evalBinary (IntConstant a) (IntConstant b) = IntConstant (getOp op a b)
      evalBinary a b = BinaryTerm op a b

