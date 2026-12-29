{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeFamilies #-}

-- | Error messages written in types.
module GHC.TypeError (ErrorMessage (..), TypeError, Assert, Unsatisfiable, unsatisfiable) where

import Shsc.Base
