-- A bare uppercase name that is not a type imports the constructor.
module ImportCtor(main) where

import HidePunAux (Other)
import Prelude (IO, print)

main :: IO ()
main = print Other
