-- Auxiliary module for HidePun/ImportCtor: a punned type+constructor.
module HidePunAux where

data Foo = Foo | Other deriving (Eq, Show)

mkFoo :: Foo
mkFoo = Foo
