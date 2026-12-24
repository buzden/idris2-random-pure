module CheckCorrectness

import Data.Bits
import Data.List

import System.Random.Pure.StdGen
import Control.Monad.Random
import Control.Monad.ModifyGen

%default total


run1 : Rand (Nat, Nat, Bool, Fin 32)
run1 = do
  x <- getRandom
  y <- getRandom
  z <- getRandom
  u <- getRandom
  pure (x, y, z, u)


run2 : RandomGen g => WithGen g (Nat, Nat, Bool, Fin 32)
run2 = do
  x <- getRandom
  y <- getRandom
  z <- getRandom
  u <- getRandom
  pure (x, y, z, u)


cmp : StdGen -> IO ()
cmp gen = do
  let r1 = runRandom gen run1
  let r2 = runWithGen gen run2
  if r1 == r2
     then putStrLn "OK"
     else putStrLn "Error: \{show r1} ~= \{show r2}"


main : IO ()
main = do
  cmp $ mkStdGen 1
  cmp $ mkStdGen 1325
  cmp $ mkStdGen 24
  cmp $ mkStdGen 65
  cmp $ mkStdGen 65474
  cmp $ mkStdGen 42356735413255

