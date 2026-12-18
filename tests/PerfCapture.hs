-- Regression test for maximum-suffix fresh naming in
-- capture-avoiding substitution (MicroHs.Exp.substExp and
-- substExpMany): single-use lets inlined under shadowing
-- binders must not capture free occurrences in the inlined
-- expression.  Each result distinguishes correct renaming
-- from capture (noted next to it).
module PerfCapture(main) where

main :: IO ()
main = do
  -- x inlines under \a0; its definition mentions a0 free.
  -- Correct: (3 + 4) + 100 = 107.  Capture would give 204.
  let a0 = 3
      a1 = 4
      x = a0 + a1
  print ({- HLINT ignore "Avoid lambda" -} (\a0 -> x + a0) 100)
  -- Deeper: two shadowed single-use lets, each mentioning the
  -- outer a-vars (a0=3, a1=4, a2=20).  Correct:
  -- (3 + 4 + 20) + 100 + 200 = 327.  Capture would change
  -- the a0/a1 addends.
  let a2 = 20
      y = a0 + a1
      z = y + a2
  print ((\a0 -> (\a1 -> z + a0 + a1) 200) 100)
  -- Pattern-matching path (substExpMany): the prefix variable
  -- is substituted under a lambda binding the same name a0.
  print (go (1, 2))
  where
    go (p, q) = (\a0 -> p + q + a0) 30
