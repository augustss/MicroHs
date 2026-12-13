module Error116() where
import Data.Coerce
import Data.Word

-- The constructors of Char and Word8 are not in scope
x :: Word8
x = coerce 'a'
