{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}

module Test.BoolSpec where

import Control.Exception (evaluate)
import Control.Exception.Base (TypeError)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldThrow)
import Test.Util (boolVal, exc)

import Test.BoolDefs

spec ∷ Spec
spec = do
  describe "andDefault" do
    it "solves KnownBool (b && c) with the default andBool rule" do
      boolVal (andDefault @'True @'False) `shouldBe` False

  describe "orDefault" do
    it "solves KnownBool (b || c) with the default orBool rule" do
      boolVal (orDefault @'False @'True) `shouldBe` True

  describe "notDefault" do
    it "solves KnownBool (Not b) with the default notBool rule" do
      boolVal (notDefault @'True) `shouldBe` False

  describe "equalDefault" do
    it "solves KnownBool (b == c) with the default equalBool rule" do
      boolVal (equalDefault @'True @'True) `shouldBe` True

  describe "notSuppressed" do
    it "does not apply the default notBool rule under NoIntro" do
      evaluate (notSuppressed @'True `seq` ()) `shouldThrow` exc @TypeError

  describe "notExplicit" do
    it "still applies an explicitly requested rule under NoIntro" do
      boolVal (notExplicit @'True) `shouldBe` False

  describe "ifBoolDefault" do
    it "rewrites the true branch of KnownBool (If b m n)" do
      boolVal (ifBoolDefault @'True @'True @'False) `shouldBe` True

    it "rewrites the false branch of KnownBool (If b m n)" do
      boolVal (ifBoolDefault @'False @'True @'False) `shouldBe` False

  describe "ordCondDefault" do
    it "selects the LT branch of KnownBool (OrdCond o b c d)" do
      boolVal (ordCondDefault @'LT @'True @'False @'False) `shouldBe` True

    it "selects the EQ branch of KnownBool (OrdCond o b c d)" do
      boolVal (ordCondDefault @'EQ @'False @'True @'False) `shouldBe` True

    it "selects the GT branch of KnownBool (OrdCond o b c d)" do
      boolVal (ordCondDefault @'GT @'False @'False @'True) `shouldBe` True

    it "does not select another branch for OrdCond" do
      boolVal (ordCondDefault @'LT @'False @'True @'True) `shouldBe` False

  describe "ifConstraintDefault" do
    it "derives the If b p q dictionary with the default ifConstraint rule" do
      evaluate (ifConstraintDefault @'True `seq` ()) `shouldReturn` ()
