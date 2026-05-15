module Main (main) where

import           Test.Hspec                       (hspec)

import qualified ArtificialNetwork.ParserSpec
import qualified ArtificialNetwork.SolverSpec

main :: IO ()
main = hspec $ do
  ArtificialNetwork.ParserSpec.spec
  ArtificialNetwork.SolverSpec.spec
