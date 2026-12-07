-- Copyright 2026 Lennart Augustsson
-- See LICENSE file for full license.
--
-- The JIT compiler of the runtime, src/runtime/jit.c.
-- Mhs.Compile is the same compiler in Haskell.
module Mhs.CompileC(compile, compileIO) where
import qualified Prelude(); import MiniPrelude

primCompile :: forall a . a -> a
primCompile = _primitive "compile"

-- | Compile a function to machine code.
-- Returns a compiled version of the function.  It returns the value itself
-- if it is not a function, if it cannot be compiled, or if the runtime has
-- no JIT compiler for the machine.
-- The function is compiled when the result is evaluated, and it is evaluated first.
-- Running the program with @+RTS -dj@ prints the code of what is compiled.
compile :: forall a . a -> a
compile = primCompile

-- | Like 'compile', but the function is compiled when the action is run.
compileIO :: forall a . a -> IO a
compileIO f =
  let f' = compile f
  in  f' `seq` return f'
