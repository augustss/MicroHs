module GHC.Magic(
  inline,
  noinline,
  lazy,
  oneShot,
  ) where

inline :: a -> a
inline x = x

noinline :: a -> a
noinline x = x

lazy :: a -> a
lazy x = x

oneShot :: (a -> b) -> (a -> b)
oneShot f = f
