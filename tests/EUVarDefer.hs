-- Regression test: a constraint headed by an unsolved unification
-- variable must be deferred in solveMany, not crash the solver.
-- Here (c a) is headed by the EUVar c; the equality constraint
-- (c ~ Eq) resolves c by improvement, after which the deferred
-- goal re-solves as (Eq a).  Without the deferral this program
-- dies with "impossible: ... _a<n> Int" from getApp.
module EUVarDefer(main) where

sel :: (c a, c ~ Eq) => a -> a
sel x = x

main :: IO ()
main = print (sel (3 :: Int))
