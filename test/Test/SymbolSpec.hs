{-# LANGUAGE BlockArguments   #-}
{-# LANGUAGE DataKinds        #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax    #-}

module Test.SymbolSpec where

import Control.Exception      (evaluate)
import Control.Exception.Base (TypeError)
import Data.Proxy             (Proxy (Proxy))
import Test.Hspec             (Spec, describe, it, shouldBe, shouldThrow)
import Test.Util              (exc)

import Test.SymbolDefs

spec ∷ Spec
spec = do
  describe "append" do
    it "solves KnownSymbol (\"ab\" ++ a) with appendSymbol" do
      append @"cd" `shouldBe` "abcd"

  describe "take₁" do
    it "solves KnownSymbol (Take n a) with takeSymbol" do
      take₁ @2 @"abcd" `shouldBe` "ab"

  describe "length₁" do
    it "solves KnownNat (Length a) with lengthSymbol" do
      length₁ @"abcd" `shouldBe` 4

  describe "take₂" do
    it "should not type check" do
      evaluate (take₂ @2 @"abcd") `shouldThrow` exc @TypeError

  describe "appendDrop₁" do
    it "rewrites the term with takeAppendDrop" do
      appendDrop₁ @3 `shouldBe` (Proxy ∷ Proxy "abcd")

  describe "appendDrop₂" do
    it "should not type check" do
      evaluate (appendDrop₂ @3) `shouldThrow` exc @TypeError

