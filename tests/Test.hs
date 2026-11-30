{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import Data.Serialize (Serialize, decode, encode)
import Network.Socket (tupleToHostAddress, tupleToHostAddress6)
import Network.Socks5.Lowlevel
import Network.Socks5.Types
import Test.Hspec

main :: IO ()
main = hspec $ do
    describe "Serialize round trip" $ do
        it "hello" $ roundTrip $ SocksHello [SocksMethodNone, SocksMethodUsernamePassword]
        it "hello response" $ roundTrip $ SocksHelloResponse SocksMethodUsernamePassword
        describe "request" $ addressRoundTrips $ \addr -> SocksRequest SocksCommandConnect addr 443
        describe "response" $ addressRoundTrips $ \addr -> SocksResponse SocksReplySuccess addr 443
        it "error response" $ roundTrip $ SocksResponse (SocksReplyError SocksErrorHostUnreachable) (SocksAddrIPV4 0) 0
        it "username/password" $ roundTrip $ SocksUsernamePassword $ SocksCredentials "user" "password"
        it "username/password success" $ roundTrip $ SocksUsernamePasswordResponse SocksAuthSuccess
        it "username/password failure" $ roundTrip $ SocksUsernamePasswordResponse $ SocksAuthFailure 1
    describe "show domain name" $ do
        it "ASCII" $ show (SocksAddrDomainName "example.com") `shouldBe` "SocksAddrDomainName(example.com)"
        it "valid UTF-8" $ show (SocksAddrDomainName $ utf8 "пример.рф") `shouldBe` "SocksAddrDomainName(пример.рф)"
        it "incomplete UTF-8 sequence at the end" $
            show (SocksAddrDomainName $ B.init $ utf8 "пример.рф") `shouldBe` "SocksAddrDomainName(пример.р\xFFFD)"

roundTrip :: (Serialize a, Eq a, Show a) => a -> Expectation
roundTrip msg = decode (encode msg) `shouldBe` Right msg

addressRoundTrips :: (Serialize a, Eq a, Show a) => (SocksHostAddress -> a) -> Spec
addressRoundTrips msg = do
    it "IPv4 address" $ roundTrip $ msg $ SocksAddrIPV4 $ tupleToHostAddress (127, 0, 0, 1)
    it "IPv6 address" $ roundTrip $ msg $ SocksAddrIPV6 $ tupleToHostAddress6 (0x2001, 0xdb8, 0, 0, 0, 0, 0, 1)
    it "domain name" $ roundTrip $ msg $ SocksAddrDomainName "example.com"

utf8 :: String -> ByteString
utf8 = B.toStrict . BB.toLazyByteString . BB.stringUtf8
