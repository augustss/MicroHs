-- Hiding a bare punned name hides both the type and the constructor.
module HidePun(main) where

import HidePunAux hiding (Foo)
import qualified HidePunAux as TypeOnly hiding (Foo())
import Prelude (IO, Eq, Show, print)

data Foo = Foo deriving (Eq, Show)

main :: IO ()
main = print (Foo, Other, TypeOnly.Foo)
