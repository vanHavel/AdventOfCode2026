module Try where

newtype RecA f = MkRecA (forall a . (f a -> a) -> a)

roll :: Functor f => f (RecA f) -> RecA f 
roll w = MkRecA (\g -> g (fmap (\(MkRecA h) -> h g) w))

unroll :: Functor f => RecA f -> f (RecA f)
unroll (MkRecA h) = h (fmap roll)