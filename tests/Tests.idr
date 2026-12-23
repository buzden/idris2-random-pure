module Tests

import Test.Golden.RunnerHelper

main : IO ()
main = goldenRunner
  [ "Documentation"                 `atDir` "docs"
  , "Correctness"                   `atDir` "correctness"
  , "Distribution"                  `atDir` "distribution"
  ]
