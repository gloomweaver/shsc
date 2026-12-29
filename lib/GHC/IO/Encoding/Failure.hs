-- | What happens to text that an encoding does not have.
module GHC.IO.Encoding.Failure (CodingFailureMode (..), codingFailureModeSuffix, isSurrogate, recoverDecode, recoverEncode) where

import Shsc.Codec
