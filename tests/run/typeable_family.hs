{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

import Data.Typeable

data family Vec a

data family MVec s a

newtype instance Vec Int = VI Int

deriving instance Typeable Vec

deriving instance Typeable MVec

class (Typeable a) => D a where nm :: a -> String; nm = show . typeOf

instance D Int

instance (Typeable a) => D (Vec a)

main :: IO ()
main = putStrLn (nm (VI 3)) >> print (typeRep (Proxy :: Proxy MVec))
