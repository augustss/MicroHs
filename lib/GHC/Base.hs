module GHC.Base(
  module Prelude,
  Int(I#), Int#,
  (+#), (-#), (*#), (==#), (/=#), (<#), (<=#), (>#), (>=#),
  isTrue#,
  Char(C#), Char#, chr#, ord#,
  build, augment,
  oneShot,
  ) where
import Prelude hiding (Int, Char)
import GHC.Exts
import GHC.Magic(oneShot)
