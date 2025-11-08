module Part4.Tasks where

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a
infixl 5 :<

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
    reverse (reversed lst)
    where reversed REmpty = []
          reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist l = reversed (reverse l)
    where
        reversed []      = REmpty
        reversed (h : t) = reversed t :< h

-- Реализуйте все представленные ниже классы (см. тесты)
instance Show a => Show (ReverseList a) where
    showsPrec p = showsPrec p . rlistToList
instance Eq a => Eq (ReverseList a) where
    REmpty == REmpty = True
    (t1 :< h1) == (t2 :< h2) = (h1 == h2) && (t1 == t2)
    _ == _ = False
    a /= b = not (a == b)
instance Semigroup (ReverseList a) where
  a <> REmpty = a
  a <> (t :< h) = (a <> t) :< h
instance Monoid (ReverseList a) where
  mempty = REmpty
instance Functor ReverseList where
  fmap _ REmpty = REmpty
  fmap f (t :< h) = fmap f t :< f h
instance Applicative ReverseList where
  pure = (REmpty :<)
  REmpty <*> _ = REmpty
  _ <*> REmpty = REmpty -- optimization
  (fs :< f) <*> a = (fs <*> a) <> fmap f a
instance Monad ReverseList where
  REmpty >>= _ = REmpty
  (t :< h) >>= f = (t >>= f) <> f h

