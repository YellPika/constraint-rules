{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}

module Test.NatSpec where

import Control.Exception (evaluate)
import Control.Exception.Base (TypeError)
import Data.Constraint (withDict)
import Data.Proxy (Proxy (..))
import GHC.TypeNats (natVal)
import Test.Hspec (Spec, describe, it, shouldBe, shouldThrow)
import Test.Util (boolVal, exc)

import Test.NatDefs

spec ∷ Spec
spec = do
  describe "natPlus" do
    it "solves KnownNat (x + 5) with the default plusNat rule" do
      natPlus @10 `shouldBe` 15

  describe "natPlus₂" do
    it "solves KnownNat (m + n) for two symbolic operands" do
      natPlus₂ @2 @3 `shouldBe` 5

  describe "natTimes" do
    it "solves KnownNat (x * 5) with the default timesNat rule" do
      natTimes @4 `shouldBe` 20

  describe "natMinus" do
    it "solves KnownNat (x - 3) with the default minusNat rule" do
      natMinus @10 `shouldBe` 7

  describe "natDiv" do
    it "solves KnownNat (Div x 3) with the default divNat rule" do
      natDiv @10 `shouldBe` 3

  describe "natMod" do
    it "solves KnownNat (Mod x 3) with the default modNat rule" do
      natMod @10 `shouldBe` 1

  describe "natLcm" do
    it "solves KnownNat (Lcm x 6) with the default lcmNat rule" do
      natLcm @4 `shouldBe` 12

  describe "natGcd" do
    it "solves KnownNat (Gcd x 6) with the default gcdNat rule" do
      natGcd @4 `shouldBe` 2

  -- If is stuck on an abstract b, so the rewritten dictionary is forced instead.
  describe "natIf" do
    it "rewrites the true branch of KnownNat (If b m n)" do
      withDict (natIf @'True @7 @9) (natVal (Proxy @7)) `shouldBe` 7

    it "rewrites the false branch of KnownNat (If b m n)" do
      withDict (natIf @'False @7 @9) (natVal (Proxy @9)) `shouldBe` 9

  describe "natCmp" do
    it "solves KnownOrdering (CmpNat m n) as LT" do
      natCmp @3 @5 `shouldBe` LT

    it "solves KnownOrdering (CmpNat m n) as EQ" do
      natCmp @5 @5 `shouldBe` EQ

    it "solves KnownOrdering (CmpNat m n) as GT" do
      natCmp @7 @5 `shouldBe` GT

  describe "natLeq" do
    it "solves the true branch of KnownBool (x <=? 5) with ordCond and cmpNat" do
      boolVal (natLeq @3) `shouldBe` True

    it "solves the false branch of KnownBool (x <=? 5) with ordCond and cmpNat" do
      boolVal (natLeq @7) `shouldBe` False

  describe "natEq" do
    it "solves KnownBool (x == 5) with the default equalNat rule" do
      boolVal (natEq @5) `shouldBe` True

  describe "natEqSuppressed" do
    it "does not apply the default equalNat rule under NoIntro" do
      evaluate (natEqSuppressed @5 `seq` ()) `shouldThrow` exc @TypeError
