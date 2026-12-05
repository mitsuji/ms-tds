module Main (main) where

import Test.Hspec

import qualified MessageSpec
import qualified PrimitivesSpec
import qualified TransportSpec

main :: IO ()
main = hspec $ do
  describe "Primitives" PrimitivesSpec.spec
  describe "Message" MessageSpec.spec
  describe "Transport" TransportSpec.spec
