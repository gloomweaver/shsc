instance C Int where
    {-# INLINE op #-}
    op a = do
       a
      <> b
    -- last
instance D Int where
    -- empty
h s = let {-# NOINLINE r #-}
          r = s
      in r
v = ( a -- why
    , (,) b
    , \case { A->1; _ ->2 }, [x|x<-xs]
    )
w = f.g $ \x ->
         x
q = if a then b else if c
          then d
        else e
z = do { a
       ; b }
t :: forall a . Show a =>
     a
     -> (a~b) => b
{-
  Keeps
    its shape
-}
instance E Int where
    {-# SPECIALISE instance E Int #-}
instance F Int where
{-# INLINE k #-}
k = 1
