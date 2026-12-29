-- | One byte for each character.
module GHC.IO.Encoding.Latin1 (latin1, mkLatin1, latin1_checked, mkLatin1_checked, ascii, mkAscii) where

import Shsc.Codec hiding (latin1)

latin1, latin1_checked, ascii :: TextEncoding
-- | Only the lowest eight bits of a character are written.
latin1 = mkLatin1 ErrorOnCodingFailure
-- | Fails for characters above 255.
latin1_checked = mkLatin1_checked ErrorOnCodingFailure
ascii = mkAscii ErrorOnCodingFailure
