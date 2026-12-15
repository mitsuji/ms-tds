module Main (main) where

import Test.Hspec

import qualified ClientSpec
import qualified CodePageSpec
import qualified ConvertSpec
import qualified DataStreamSpec
import qualified MessageSpec
import qualified PrimitivesSpec
import qualified Tds74Spec
import qualified TlsSpec
import qualified TokenSpec
import qualified TransportSpec

main :: IO ()
main = hspec $ do
  describe "Primitives" PrimitivesSpec.spec
  describe "DataStream" DataStreamSpec.spec
  describe "Code pages" CodePageSpec.spec
  describe "fromRawBytesEither" ConvertSpec.spec
  describe "Client messages" ClientSpec.spec
  describe "Message" MessageSpec.spec
  describe "Tokens and packets" TokenSpec.spec
  describe "TDS 7.2 - 7.4" Tds74Spec.spec
  describe "Transport" TransportSpec.spec
  describe "TLS" TlsSpec.spec
