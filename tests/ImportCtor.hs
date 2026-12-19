-- A bare uppercase name in a positive import list names only a type/class,
-- not a data constructor (use Foo(Other) or pattern Other instead).
module ImportCtor(main) where

import HidePunAux (Other)
import Prelude (IO, print)

main :: IO ()
main = print Other
