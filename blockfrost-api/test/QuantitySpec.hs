-- | Quantity (de)serialization
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module QuantitySpec
  where

import Blockfrost.Types.Shared.Quantity
import Data.Aeson (decode, eitherDecode, encode)
import Test.Hspec
import Test.Tasty.Hspec

spec_quantity :: Spec
spec_quantity = do
  it "decodes from a string and from a number" $ do
    eitherDecode "[\"72000000\", 72000000]"
    `shouldBe`
    Right [72_000_000 :: Quantity, 72_000_000]

  it "does not decode from a fraction" $ do
    (decode "1.5" :: Maybe Quantity) `shouldBe` Nothing

  it "encodes to a string" $ do
    encode (72_000_000 :: Quantity) `shouldBe` "\"72000000\""
