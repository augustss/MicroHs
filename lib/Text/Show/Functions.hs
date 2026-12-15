-- Copyright 2026 Lennart Augustsson
-- See LICENSE file for full license.
module Text.Show.Functions() where
import qualified Prelude()
import Text.Show

instance Show (a -> b) where
  showsPrec _ _ = showString "<function>"
