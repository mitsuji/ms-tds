module Main (main) where

import Test.Hspec

import qualified MessageSpec
import qualified PrimitivesSpec

main :: IO ()
main = hspec $ do
  describe "Primitives" PrimitivesSpec.spec
  describe "Message" MessageSpec.spec
