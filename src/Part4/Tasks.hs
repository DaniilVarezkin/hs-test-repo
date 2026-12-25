module Part4.Tasks where

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a
infixl 5 :<

list1 = ((REmpty :< 1) :< 2) :< 3

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
    reverse (reversed lst)
    where reversed REmpty = []
          reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist list = helper $ reverse list where 
    helper [] = REmpty
    helper (x:xs) = (helper xs) :< x

-- Реализуйте все представленные ниже классы (см. тесты)
instance Show a => Show (ReverseList a) where
    show lst = "[" ++ showEls lst ++ "]" where
        showEls REmpty          = ""
        showEls (REmpty :< x)   = show x
        showEls (xs :< x)       = (showEls xs) ++ "," ++ show x

instance Eq a => Eq (ReverseList a) where
    (==) REmpty REmpty  = True
    (==) REmpty _       = False
    (==) _      REmpty  = False
    (==) (xs1 :< x1) (xs2 :< x2) = x1 == x2 && xs1 == xs2
--  (/=) Тут в Eq уже есть реализация по умолчанию

instance Semigroup (ReverseList a) where
    (<>) REmpty lst2    = lst2
    (<>) lst1   REmpty  = lst1
    (<>) lst1   (xs2 :< x2)  = (lst1 <> xs2) :< x2

instance Monoid (ReverseList a) where
    mempty = REmpty

instance Functor ReverseList where
    fmap f REmpty       = REmpty 
    fmap f (xs :< x)    = fmap f xs :< f x 
instance Applicative ReverseList where
    pure a = REmpty :< a
    REmpty <*> _ = REmpty 
    (fs :< f) <*> lst = (fs <*> lst) <> fmap f lst

instance Monad ReverseList where
    (>>=) REmpty _      = REmpty
    (>>=) (xs :< x) f   = (xs >>= f) <> f x
