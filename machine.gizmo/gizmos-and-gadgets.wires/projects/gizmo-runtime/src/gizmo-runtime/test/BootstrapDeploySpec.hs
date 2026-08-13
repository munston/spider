module Main where

import Control.Monad
import Data.List
import GizmoRuntime

main :: IO ()
main = do
  let rendered =
        renderDeployScript
          "C:\\workspace\\collection"
          "C:\\workspace\\collection\\machine.gizmo\\self.wires\\projects\\self\\wires"
          "C:\\workspace\\collection\\machine.gizmo\\self.wires\\bin"
          ["wires"]
          "top"
  assert "bootstrap deploy resolves the shared short build root" ("short-cabal-builddir.bat" `isInfixOf` rendered)
  assert "bootstrap Cabal receives the resolved builddir" ("--builddir=\"%CABAL_BUILD_DIR%\"" `isInfixOf` rendered)
  putStrLn "bootstrap deploy short path contract passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (error ("assertion failed: " ++ label))
